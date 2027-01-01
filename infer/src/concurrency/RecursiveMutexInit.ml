(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

type key =
  | Global of (Mangled.t * Typ.template_spec_info * SourceFile.t option)
  | Field of Fieldname.t
[@@deriving compare]

module KeySet = Stdlib.Set.Make (struct
  type t = key [@@deriving compare]
end)

(** the mutexes initialised as recursive in a procedure, and its formals among them *)
type scan = {keys: KeySet.t; formals: int list}

let empty = {keys= KeySet.empty; formals= []}

let is_mutex_name name =
  List.mem ["pthread_mutex_t"; "_opaque_pthread_mutex_t"] (Typ.Name.name name) ~equal:String.equal


let is_mutex (typ : Typ.t) = match typ.desc with Tstruct name -> is_mutex_name name | _ -> false

let is_mutex_ptr (typ : Typ.t) = match typ.desc with Tptr (typ, _) -> is_mutex typ | _ -> false

(* the stores of [PTHREAD_RECURSIVE_MUTEX_INITIALIZER[_NP]] that make the mutex [m] recursive:
   [m.__kind = PTHREAD_MUTEX_RECURSIVE_NP] (glibc), [m.__sig = _PTHREAD_RECURSIVE_MUTEX_SIG_init]
   (Darwin) and [m.__private[0] = PTHREAD_MUTEX_RECURSIVE << 14] (bionic) *)
let mutex_of_recursive_initializer_store (lhs : Exp.t) (rhs : Exp.t) =
  let rec eval (exp : Exp.t) =
    match exp with
    | Const (Cint i) ->
        IntLit.to_int i
    | BinOp (BAnd, exp1, exp2) ->
        Option.map2 (eval exp1) (eval exp2) ~f:( land )
    | BinOp (Shiftlt, exp1, exp2) ->
        Option.map2 (eval exp1) (eval exp2) ~f:( lsl )
    | _ ->
        None
  in
  let is_int n exp = Option.exists (eval exp) ~f:(Int.equal n) in
  (* glibc keeps the kind inside the mutex union's [__data] member, so the initializer stores to
     [m.__data.__kind]. What gets locked is the union [m], not the member, so step back out of any
     union members the store went through. *)
  let rec enclosing_union_object (exp : Exp.t) =
    match exp with
    | Lfield ({exp= base}, _, {desc= Tstruct name}) when Typ.Name.is_union name ->
        enclosing_union_object base
    | _ ->
        exp
  in
  let mutex exp = Some (enclosing_union_object exp) in
  match lhs with
  | Lfield ({exp}, field, _) -> (
    match Fieldname.get_field_name field with
    | "__kind" when is_int 1 rhs ->
        mutex exp
    | "__sig" when is_int 0x32AAABA2 rhs ->
        mutex exp
    | _ ->
        None )
  | Lindex (Lfield ({exp}, field, _), index)
    when String.equal (Fieldname.get_field_name field) "__private"
         && is_int 0 index
         && is_int (1 lsl 14) rhs ->
      mutex exp
  | _ ->
      None


let is_recursive_type_arg ~attr_typ (kind : Exp.t) =
  match kind with
  | Const (Cint i) ->
      let darwin =
        match attr_typ.Typ.desc with
        | Tptr ({desc= Tstruct name}, _) ->
            String.equal (Typ.Name.name name) "_opaque_pthread_mutexattr_t"
        | _ ->
            false
      in
      IntLit.eq i (IntLit.of_int (if darwin then 2 else 1))
  | _ ->
      (* the type may be recursive *)
      true


let scan_cache : scan Procname.Cache.t = Procname.Cache.create ~name:"recursive_mutex_init"

let rec scan_proc_name ~visiting pname =
  if Procname.Set.mem pname visiting then empty
  else
    match Procname.Cache.lookup scan_cache pname with
    | Some scan ->
        scan
    | None ->
        let scan =
          Procdesc.load pname
          |> Option.value_map ~default:empty
               ~f:(scan_proc ~visiting:(Procname.Set.add pname visiting))
        in
        Procname.Cache.add scan_cache pname scan ;
        scan


and scan_proc ~visiting pdesc =
  let formals = Procdesc.get_pvar_formals pdesc in
  let is_formal pvar = List.exists formals ~f:(fun (formal, _) -> Pvar.equal formal pvar) in
  let loads, local_stores =
    Procdesc.fold_instrs pdesc ~init:(Ident.Map.empty, Pvar.Map.empty)
      ~f:(fun ((loads, local_stores) as acc) _ (instr : Sil.instr) ->
        match instr with
        | Load {id; e} ->
            (Ident.Map.add id e loads, local_stores)
        | Store {e1= Lvar pvar; e2} when not (Pvar.is_global pvar || is_formal pvar) ->
            ( loads
            , Pvar.Map.update pvar (fun stored -> Some (Option.is_none stored, e2)) local_stores )
        | _ ->
            acc )
  in
  (* the value of a local stored only once *)
  let local_value pvar =
    Pvar.Map.find_opt pvar local_stores
    |> Option.bind ~f:(fun (single, value) -> Option.some_if single value)
  in
  (* identifies the value loaded from an address with the address, or with the value of a local
     stored only once *)
  let rec normalize ?(seen = Pvar.Set.empty) (exp : Exp.t) : Exp.t =
    match exp with
    | Var id -> (
      match Ident.Map.find_opt id loads with
      | Some (Lvar pvar as address) when not (Pvar.Set.mem pvar seen) ->
          local_value pvar
          |> Option.value_map ~default:address ~f:(normalize ~seen:(Pvar.Set.add pvar seen))
      | Some address ->
          normalize ~seen address
      | None ->
          exp )
    | Cast (_, exp) ->
        normalize ~seen exp
    | Lfield (obj, field, typ) ->
        Lfield ({obj with exp= normalize ~seen obj.exp}, field, typ)
    | Lindex (array, index) ->
        Lindex (normalize ~seen array, index)
    | _ ->
        exp
  in
  let this_class = Procname.get_class_type_name (Procdesc.get_proc_name pdesc) in
  let mutexes, recursive_attrs, inits, copies, delegated_keys =
    Procdesc.fold_instrs pdesc ~init:(Exp.Set.empty, Exp.Set.empty, [], [], KeySet.empty)
      ~f:(fun
          ((mutexes, recursive_attrs, inits, copies, delegated_keys) as acc)
          _
          (instr : Sil.instr)
        ->
        match instr with
        | Store {e1; typ; e2} -> (
            let e1 = normalize e1 in
            match mutex_of_recursive_initializer_store e1 e2 with
            | Some mutex ->
                (Exp.Set.add mutex mutexes, recursive_attrs, inits, copies, delegated_keys)
            | None when is_mutex typ || is_mutex_ptr typ ->
                (* [is_mutex_ptr]: a wrapper may keep a pointer to the mutex it owns, as in
                   [mutex_ = &storage_], and lock through that pointer *)
                (mutexes, recursive_attrs, inits, (e1, normalize e2) :: copies, delegated_keys)
            | None ->
                acc )
        | Call (_, Const (Cfun callee), args, _, _) -> (
            let is_mutex_method =
              Procname.get_class_type_name callee |> Option.exists ~f:is_mutex_name
            in
            match (Procname.get_method callee, args) with
            | "pthread_mutexattr_settype", [(attr, attr_typ); (kind, _)]
              when is_recursive_type_arg ~attr_typ kind ->
                ( mutexes
                , Exp.Set.add (normalize attr) recursive_attrs
                , inits
                , copies
                , delegated_keys )
            | "pthread_mutex_init", [(mutex, _); (attr, _)] ->
                ( mutexes
                , recursive_attrs
                , (normalize mutex, normalize attr) :: inits
                , copies
                , delegated_keys )
            | _, [(dst, _); (src, _)] when is_mutex_method ->
                (* copy constructor or assignment *)
                ( mutexes
                , recursive_attrs
                , inits
                , (normalize dst, normalize src) :: copies
                , delegated_keys )
            | _ when List.exists args ~f:(fun (_, typ) -> is_mutex_ptr typ) ->
                let {formals} = scan_proc_name ~visiting callee in
                let mutexes =
                  List.foldi args ~init:mutexes ~f:(fun i mutexes (arg, _) ->
                      if List.mem formals i ~equal:Int.equal then
                        Exp.Set.add (normalize arg) mutexes
                      else mutexes )
                in
                (mutexes, recursive_attrs, inits, copies, delegated_keys)
            | _
              when Option.both this_class (Procname.get_class_type_name callee)
                   |> Option.exists ~f:(fun (c1, c2) -> Typ.Name.equal c1 c2) ->
                (* a constructor may delegate the initialisation to another method of its own
                   class, which reaches the mutex through [this] rather than being handed a
                   pointer to it. The keys are field names, so they mean the same thing in
                   either procedure *)
                let {keys} = scan_proc_name ~visiting callee in
                (mutexes, recursive_attrs, inits, copies, KeySet.union keys delegated_keys)
            | _ ->
                acc )
        | _ ->
            acc )
  in
  let mutexes =
    List.fold inits ~init:mutexes ~f:(fun mutexes (mutex, attr) ->
        if Exp.Set.mem attr recursive_attrs then Exp.Set.add mutex mutexes else mutexes )
  in
  let rec add_copies mutexes =
    let mutexes' =
      List.fold copies ~init:mutexes ~f:(fun mutexes (dst, src) ->
          if Exp.Set.mem src mutexes then Exp.Set.add dst mutexes else mutexes )
    in
    if Exp.Set.equal mutexes mutexes' then mutexes else add_copies mutexes'
  in
  Exp.Set.fold
    (fun mutex ({keys; formals= recursive_formals} as scan) ->
      match mutex with
      | Lvar pvar when Pvar.is_global pvar ->
          {scan with keys= KeySet.add (Global (AbstractAddress.global_key pvar)) keys}
      | Lvar pvar -> (
        match List.findi formals ~f:(fun _ (formal, _) -> Pvar.equal formal pvar) with
        | Some (i, _) ->
            {scan with formals= i :: recursive_formals}
        | None ->
            scan )
      | Lfield (_, field, _) ->
          {scan with keys= KeySet.add (Field field) keys}
      | _ ->
          scan )
    (add_copies mutexes) {empty with keys= delegated_keys}


let file_cache : KeySet.t SourceFile.Cache.t =
  SourceFile.Cache.create ~name:"recursive_mutex_init_files"


let keys_of_file file =
  match SourceFile.Cache.lookup file_cache file with
  | Some keys ->
      keys
  | None ->
      let keys =
        SourceFiles.proc_names_of_source file
        |> List.fold ~init:KeySet.empty ~f:(fun keys pname ->
            Procdesc.load pname
            |> Option.value_map ~default:keys ~f:(fun pdesc ->
                KeySet.union keys (scan_proc ~visiting:Procname.Set.empty pdesc).keys ) )
      in
      SourceFile.Cache.add file_cache file keys ;
      keys


let constructors tenv class_name =
  Tenv.lookup tenv class_name
  |> Option.value_map ~default:[] ~f:(fun {Struct.methods} ->
      List.filter_map methods ~f:(fun meth ->
          let pname = Struct.name_of_tenv_method meth in
          Option.some_if (Procname.is_constructor pname) pname ) )


(** {2 Constructors of the objects a lock is reached through}

    The searches above ask whether a mutex MAY have been made recursive. The one below credits the
    constructors of a class other than the one declaring the mutex, eg the wrapper holding the
    struct member the mutex is in, so it asks for a proof: every constructor of that class makes
    that very mutex recursive, on every path, with an attribute known to be recursive. A small
    forward must-analysis of each procedure provides it. *)

(** a by-value subobject of [this], by the fields leading to it, or the mutex a formal points to *)
module Target = struct
  type t = This of Fieldname.t list | Formal of int [@@deriving compare]

  let rec is_prefix ~prefix fields =
    match (prefix, fields) with
    | [], _ ->
        true
    | field :: prefix, field' :: fields ->
        Fieldname.equal field field' && is_prefix ~prefix fields
    | _ :: _, [] ->
        false


  (* writing one writes (part of) the other *)
  let overlap target target' =
    match (target, target') with
    | This fields, This fields' ->
        is_prefix ~prefix:fields fields' || is_prefix ~prefix:fields' fields
    | Formal i, Formal i' ->
        Int.equal i i'
    | _ ->
        false
end

module TargetSet = Stdlib.Set.Make (Target)

type proof =
  { recursive: TargetSet.t  (** made recursive on every path that returns *)
  ; touched: TargetSet.t  (** initialised, destroyed or overwritten somewhere, possibly in part *)
  }

let is_touched touched target = TargetSet.exists (Target.overlap target) touched

(* unlike [is_recursive_type_arg], a kind that is not a constant is not recursive *)
let is_proven_recursive_type_arg ~attr_typ (kind : Exp.t) =
  let rec strip_casts (exp : Exp.t) =
    match exp with Cast (_, exp) -> strip_casts exp | _ -> exp
  in
  match strip_casts kind with
  | Const (Cint _) as kind ->
      is_recursive_type_arg ~attr_typ kind
  | _ ->
      false


let has_this_formal pname =
  Attributes.load pname
  |> Option.exists ~f:(fun {ProcAttributes.formals} ->
      match formals with (name, _, _) :: _ -> Mangled.is_this name | [] -> false )


let proof_cache : proof option Procname.Cache.t =
  Procname.Cache.create ~name:"recursive_mutex_proof"


(* [None] when the procedure is unknown, so it may do anything *)
let rec proof_of_proc_name ~visiting pname =
  if Procname.Set.mem pname visiting then None
  else
    match Procname.Cache.lookup proof_cache pname with
    | Some proof ->
        proof
    | None ->
        let proof =
          Procdesc.load pname
          |> Option.filter ~f:Procdesc.is_defined
          |> Option.map ~f:(prove_proc ~visiting:(Procname.Set.add pname visiting))
        in
        Procname.Cache.add proof_cache pname proof ;
        proof


and prove_proc ~visiting pdesc =
  let formals = Procdesc.get_pvar_formals pdesc in
  let is_formal pvar = List.exists formals ~f:(fun (formal, _) -> Pvar.equal formal pvar) in
  let loads, written =
    Procdesc.fold_instrs pdesc ~init:(Ident.Map.empty, Pvar.Set.empty)
      ~f:(fun ((loads, written) as acc) _ (instr : Sil.instr) ->
        match instr with
        | Load {id; e} ->
            (Ident.Map.add id e loads, written)
        | Store {e1= Lvar pvar} ->
            (loads, Pvar.Set.add pvar written)
        | _ ->
            acc )
  in
  (* by value only: the fields are reached from [this] without loading a pointer on the way, and a
     formal counts only as the mutex pointer itself, when it is never assigned *)
  let rec target_of (exp : Exp.t) : Target.t option =
    match exp with
    | Cast (_, exp) ->
        target_of exp
    | Var id -> (
      match Ident.Map.find_opt id loads with
      | Some (Lvar pvar) when Pvar.is_this pvar ->
          Some (This [])
      | Some (Lvar pvar) when not (Pvar.Set.mem pvar written) ->
          List.findi formals ~f:(fun _ (formal, _) -> Pvar.equal formal pvar)
          |> Option.map ~f:(fun (i, _) -> Target.Formal i)
      | _ ->
          None )
    | Lfield ({exp}, field, _) -> (
      match target_of exp with Some (This fields) -> Some (This (fields @ [field])) | _ -> None )
    | _ ->
        None
  in
  let rec attr_of (exp : Exp.t) =
    match exp with
    | Cast (_, exp) ->
        attr_of exp
    | Lvar pvar when not (Pvar.is_global pvar || is_formal pvar) ->
        Some pvar
    | _ ->
        None
  in
  let touched = ref TargetSet.empty in
  let write ~recursive target (attrs, targets) =
    touched := TargetSet.add target !touched ;
    let targets = TargetSet.filter (fun target' -> not (Target.overlap target target')) targets in
    (attrs, if recursive then TargetSet.add target targets else targets)
  in
  (* a call on the object at [prefix] of [this]: what the callee does to its own [this] *)
  let apply_on_member ~prefix {recursive; touched= callee_touched} state =
    let on_member (target : Target.t) =
      match target with This fields -> Some (Target.This (prefix @ fields)) | Formal _ -> None
    in
    let apply ~recursive targets state =
      TargetSet.fold
        (fun target state ->
          Option.value_map (on_member target) ~default:state ~f:(fun target ->
              write ~recursive target state ) )
        targets state
    in
    apply ~recursive:false callee_touched state |> apply ~recursive:true recursive
  in
  let call callee args ((attrs, targets) as state) =
    let name = Procname.get_method callee in
    match (name, args) with
    | "pthread_mutexattr_settype", [(attr, attr_typ); (kind, _)] -> (
      match attr_of attr with
      | Some attr when is_proven_recursive_type_arg ~attr_typ kind ->
          (Pvar.Set.add attr attrs, targets)
      | Some attr ->
          (Pvar.Set.remove attr attrs, targets)
      | None ->
          state )
    | ("pthread_mutexattr_init" | "pthread_mutexattr_destroy"), (attr, _) :: _ ->
        Option.value_map (attr_of attr) ~default:state ~f:(fun attr ->
            (Pvar.Set.remove attr attrs, targets) )
    | "pthread_mutex_init", [(mutex, _); (attr, _)] ->
        let recursive = attr_of attr |> Option.exists ~f:(fun attr -> Pvar.Set.mem attr attrs) in
        Option.value_map (target_of mutex) ~default:state ~f:(fun target ->
            write ~recursive target state )
    | "pthread_mutex_destroy", [(mutex, _)] ->
        Option.value_map (target_of mutex) ~default:state ~f:(fun target ->
            write ~recursive:false target state )
    | _ when String.is_prefix name ~prefix:"pthread_mutex" ->
        (* locking, or an attribute other than the type *)
        state
    | _ ->
        let proof = lazy (proof_of_proc_name ~visiting callee) in
        List.foldi args ~init:state ~f:(fun i state (arg, typ) ->
            match target_of arg with
            | None ->
                state
            | Some target -> (
              match (target, Lazy.force proof) with
              | This prefix, Some proof when Int.equal i 0 && has_this_formal callee ->
                  apply_on_member ~prefix proof state
              | _, Some {recursive; touched} when is_mutex_ptr typ ->
                  if TargetSet.mem (Formal i) recursive then write ~recursive:true target state
                  else if TargetSet.mem (Formal i) touched then write ~recursive:false target state
                  else state
              | _, None when is_mutex_ptr typ ->
                  write ~recursive:false target state
              | This _, _ ->
                  (* part of this object handed to code whose effect on it is not known *)
                  write ~recursive:false target state
              | Formal _, _ ->
                  state ) )
  in
  let instr state (instr : Sil.instr) =
    match instr with
    | Call (_, Const (Cfun callee), args, _, _) ->
        call callee args state
    | Store {e1; typ; e2} -> (
      match mutex_of_recursive_initializer_store e1 e2 with
      | Some mutex ->
          Option.value_map (target_of mutex) ~default:state ~f:(fun target ->
              write ~recursive:true target state )
      | None -> (
          let kind_of_mutex =
            match e1 with
            | Lfield ({exp}, field, _)
              when List.mem ["__kind"; "__sig"] (Fieldname.get_field_name field) ~equal:String.equal
              ->
                Some exp
            | Lindex (Lfield ({exp}, field, _), _)
              when String.equal (Fieldname.get_field_name field) "__private" ->
                Some exp
            | _ ->
                None
          in
          match (kind_of_mutex, typ.desc) with
          | Some mutex, _ ->
              (* an initializer that is not recursive *)
              Option.value_map (target_of mutex) ~default:state ~f:(fun target ->
                  write ~recursive:false target state )
          | None, (Tstruct _ | Tarray _) ->
              Option.value_map (target_of e1) ~default:state ~f:(fun target ->
                  write ~recursive:false target state )
          | None, _ ->
              state ) )
    | _ ->
        state
  in
  let node_out node state =
    let instrs = Procdesc.Node.get_instrs node in
    if
      Instrs.exists instrs ~f:(function
        | Sil.Call (_, Const (Cfun callee), _, _, _) ->
            Attributes.is_no_return callee
        | _ ->
            false )
    then None
    else Some (Instrs.fold instrs ~init:state ~f:instr)
  in
  (* the states on entry to each node reached so far, met over its predecessors *)
  let meet (attrs, targets) (attrs', targets') =
    (Pvar.Set.inter attrs attrs', TargetSet.inter targets targets')
  in
  let equal (attrs, targets) (attrs', targets') =
    Pvar.Set.equal attrs attrs' && TargetSet.equal targets targets'
  in
  let start = Procdesc.get_start_node pdesc in
  let rec fixpoint entries = function
    | [] ->
        entries
    | node :: worklist -> (
      match node_out node (Procdesc.NodeMap.find node entries) with
      | None ->
          fixpoint entries worklist
      | Some out ->
          let entries, worklist =
            List.fold (Procdesc.Node.get_succs node) ~init:(entries, worklist)
              ~f:(fun (entries, worklist) succ ->
                match Procdesc.NodeMap.find_opt succ entries with
                | Some entry when equal (meet entry out) entry ->
                    (entries, worklist)
                | Some entry ->
                    (Procdesc.NodeMap.add succ (meet entry out) entries, succ :: worklist)
                | None ->
                    (Procdesc.NodeMap.add succ out entries, succ :: worklist) )
          in
          fixpoint entries worklist )
  in
  let entries =
    fixpoint (Procdesc.NodeMap.singleton start (Pvar.Set.empty, TargetSet.empty)) [start]
  in
  let recursive =
    Procdesc.NodeMap.find_opt (Procdesc.get_exit_node pdesc) entries
    |> Option.value_map ~default:TargetSet.empty ~f:snd
  in
  {recursive; touched= !touched}


(* the constructors that may build an object of the class: not deleted ones, and not implicit
   copies, which copy an object the others built. A constructor without attributes is defined and
   called in no captured code; it may be one a user wrote, so it is kept, and it proves nothing. *)
let building_constructors tenv class_name =
  List.filter (constructors tenv class_name) ~f:(fun pname ->
      match Attributes.load pname with
      | Some {ProcAttributes.is_cpp_deleted= true} ->
          false
      | Some {is_cpp_implicit= true; is_cpp_copy_ctor; is_cpp_move_ctor} ->
          not (is_cpp_copy_ctor || is_cpp_move_ctor)
      | _ ->
          true )


(* Is the mutex at the end of the by-value fields of [lock] made recursive by the constructors of
   an object it is in? An object counts only when its class is exactly known (a by-value member, or
   a global) and declares the field, as then its constructors are all that build it; and when no
   constructor of an object further out may write the mutex afterwards and leave it otherwise. *)
let is_initialised_by_owner tenv lock =
  let rec search (fields : (Typ.Name.t option * bool * Fieldname.t) list) =
    match fields with
    | [] ->
        false
    | (owner, exact, field) :: inner -> (
        let path = Target.This (List.map fields ~f:(fun (_, _, field) -> field)) in
        let constructors =
          lazy (Option.value_map owner ~default:[] ~f:(building_constructors tenv))
        in
        let proves pname =
          proof_of_proc_name ~visiting:Procname.Set.empty pname
          |> Option.exists ~f:(fun {recursive} -> TargetSet.mem path recursive)
        in
        let may_rewrite pname =
          match proof_of_proc_name ~visiting:Procname.Set.empty pname with
          | None ->
              true
          | Some {recursive; touched} ->
              is_touched touched path && not (TargetSet.mem path recursive)
        in
        match owner with
        | Some owner
          when exact
               && Typ.Name.equal owner (Fieldname.get_class_name field)
               && (not (List.is_empty (Lazy.force constructors)))
               && List.for_all (Lazy.force constructors) ~f:proves ->
            true
        | Some _ when not (List.exists (Lazy.force constructors) ~f:may_rewrite) ->
            search inner
        | _ ->
            false )
  in
  search (AbstractAddress.get_object_fields tenv lock)


let is_recursive tenv ~caller lock_type lock =
  match AbstractAddress.get_last_field_or_global lock with
  | Some field_or_global when is_mutex_name lock_type ->
      let key, initializers =
        match field_or_global with
        | First field ->
            (Field field, constructors tenv (Fieldname.get_class_name field))
        | Second global ->
            ( Global (AbstractAddress.global_key global)
            , Option.to_list (Pvar.get_initializer_pname global) )
      in
      List.exists initializers ~f:(fun pname ->
          KeySet.mem key (scan_proc_name ~visiting:Procname.Set.empty pname).keys )
      || Attributes.load caller
         |> Option.exists ~f:(fun {ProcAttributes.translation_unit} ->
             KeySet.mem key (keys_of_file translation_unit) )
      || is_initialised_by_owner tenv lock
  | _ ->
      false
