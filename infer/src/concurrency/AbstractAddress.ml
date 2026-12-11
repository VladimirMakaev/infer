(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd
module F = Format
module L = Logging
module MF = MarkupFormatter

type access = HilExp.t option MemoryAccess.t [@@deriving compare, equal]

let get_pointee_typ (typ : Typ.t) =
  match typ.desc with
  | Tptr (typ, _) ->
      Some typ
  | Tstruct name when Typ.is_unique_pointer typ || Typ.is_shared_pointer typ -> (
    match Typ.Name.get_template_spec_info name with
    | Some (Typ.Template {args= TType typ :: _}) ->
        Some typ
    | _ ->
        None )
  | _ ->
      None


let get_access_typ tenv prev_typ (access : access) =
  let lookup tn = Tenv.lookup tenv tn in
  match access with
  | FieldAccess field_name ->
      Struct.get_field_type_and_annotation ~lookup field_name prev_typ |> Option.map ~f:fst
  | ArrayAccess (typ, _) ->
      Some typ
  | TakeAddress ->
      Some (Typ.mk (Tptr (prev_typ, Pk_pointer)))
  | Dereference ->
      get_pointee_typ prev_typ


type access_list = access list [@@deriving compare, equal]

let get_path_typ tenv (base_typ, accesses) =
  let f acc access = match acc with Some typ -> get_access_typ tenv typ access | None -> None in
  List.fold accesses ~init:(Some base_typ) ~f


(* classes of the objects whose fields [accesses] access, starting from a value of type [typ] *)
let rec classes_of_objects tenv typ (accesses : access_list) =
  match accesses with
  | [] ->
      []
  | access :: rest -> (
      let classes =
        get_access_typ tenv typ access
        |> Option.value_map ~default:[] ~f:(fun typ -> classes_of_objects tenv typ rest)
      in
      match (typ.Typ.desc, access) with
      | Tstruct name, FieldAccess _ ->
          name :: classes
      | _ ->
          classes )


let normalise_access_list (accesses : access_list) =
  let exception NormalisationFailure in
  let rec normalise_access_list_inner (accesses : access_list) =
    match accesses with
    | [] ->
        []
    | TakeAddress :: Dereference :: rest ->
        normalise_access_list_inner rest
    | (TakeAddress as _addr) :: (FieldAccess _ as field) :: rest ->
        field :: normalise_access_list_inner rest
    | TakeAddress :: _ :: _ ->
        (* an address can only be dereferenced *)
        raise NormalisationFailure
    | access :: rest ->
        access :: normalise_access_list_inner rest
  in
  try Some (normalise_access_list_inner accesses) with NormalisationFailure -> None


let pp_with_base pp_base fmt (base, accesses) =
  let rec pp_rev_accesses fmt (accesses : access_list) =
    match (accesses, Language.get_language ()) with
    | _, Erlang ->
        L.internal_error "Erlang not supported@\n"
    | _, Hack ->
        L.internal_error "Hack not supported@\n"
    | _, Python ->
        L.internal_error "Python not supported@\n"
    | _, Rust ->
        L.internal_error "Rust not supported@\n"
    | _, Swift ->
        L.internal_error "Swift not supported@\n"
    | [], _ ->
        pp_base fmt base
    | ArrayAccess _ :: rest, _ ->
        F.fprintf fmt "%a[]" pp_rev_accesses rest
    | FieldAccess field_name :: Dereference :: rest, _ ->
        let op =
          match Language.get_language () with
          | Clang ->
              "->"
          | Java ->
              "."
          | CIL ->
              "."
          | Erlang ->
              L.die InternalError "Erlang not supported"
          | Hack ->
              L.die InternalError "Hack not supported"
          | Python ->
              L.die InternalError "Python not supported"
          | Rust ->
              L.die InternalError "Rust not supported"
          | Swift ->
              L.die InternalError "Swift not supported"
        in
        F.fprintf fmt "%a%s%a" pp_rev_accesses rest op Fieldname.pp field_name
    | FieldAccess field_name :: rest, _ ->
        (* Java is allowed here only because the frontend is broken and generates
           [FieldAccess] without a [Dereference] for static fields *)
        F.fprintf fmt "%a.%a" pp_rev_accesses rest Fieldname.pp field_name
    | Dereference :: rest, Clang ->
        F.fprintf fmt "*(%a)" pp_rev_accesses rest
    | TakeAddress :: rest, Clang ->
        F.fprintf fmt "&(%a)" pp_rev_accesses rest
    | Dereference :: rest, CIL ->
        F.fprintf fmt "*(%a)" pp_rev_accesses rest
    | TakeAddress :: rest, CIL ->
        F.fprintf fmt "&(%a)" pp_rev_accesses rest
    | access :: rest, Java ->
        L.internal_error "Asked to print %a in Java mode@\n"
          (MemoryAccess.pp (fun _ _ -> ()))
          access ;
        pp_rev_accesses fmt rest
  in
  pp_rev_accesses fmt (List.rev accesses)


let global_key pvar =
  ( Pvar.get_name pvar
  , Pvar.get_template_args pvar
  , if Pvar.is_static_global pvar then Pvar.get_translation_unit pvar else None )


(* A wrapper that ignores ProgramVar.Global_var translation_unit in comparison, except for static
 * variables, as we cannot add that ignore there due to issues with Siof
 * similar hack to D51588007 *)
module SVar = struct
  include Var

  let compare x y =
    match (x, y) with
    | ProgramVar x, ProgramVar y when Pvar.is_global x && Pvar.is_global y ->
        [%compare: Mangled.t * Typ.template_spec_info * SourceFile.t option] (global_key x)
          (global_key y)
    | ProgramVar x, _ when Pvar.is_global x ->
        -1
    | _, ProgramVar x when Pvar.is_global x ->
        1
    | _ ->
        Var.compare x y


  let equal x y =
    match (x, y) with
    | ProgramVar x, ProgramVar y when Pvar.is_global x && Pvar.is_global y ->
        [%equal: Mangled.t * Typ.template_spec_info * SourceFile.t option] (global_key x)
          (global_key y)
    | ProgramVar x, _ when Pvar.is_global x ->
        false
    | _, ProgramVar x when Pvar.is_global x ->
        false
    | _ ->
        Var.equal x y
end

(** var type used only for printing, not comparisons *)
module IgnoreVar = struct
  type t = Var.t

  let compare _x _y = 0

  let equal _x _y = true
end

type raw_path = (SVar.t * Typ.t) * access_list [@@deriving compare, equal]

(** path-like type using [MemoryAccess] steps instead of [AccessPath.access]. It does not ignore the
    root variable type (like the original [AccessPath.t]) but instead ignores the root variable for
    comparisons. *)
type unrooted_path = (IgnoreVar.t * Typ.t) * access_list [@@deriving compare, equal]

(** how far a hop moves the pointer it starts from, by a constant: bytes for arithmetic on a [char]
    or [void] pointer, else elements of the type pointed to *)
type displacement = Bytes of IntLit.t | Elements of Typ.t * IntLit.t [@@deriving compare, equal]

let pp_displacement fmt = function
  | Bytes n ->
      F.fprintf fmt "%a bytes" IntLit.pp n
  | Elements (typ, n) ->
      F.fprintf fmt "%a x %a" IntLit.pp n (Typ.pp_full Pp.text) typ


type t =
  | Global of {path: raw_path}  (** root var is included in comparison *)
  | Class of {typename: Typ.Name.t}  (** Java-only class object identified by typename *)
  | Parameter of {index: int; path: unrooted_path}
      (** method parameter represented by its 0-indexed position, root var is not used in comparison
      *)
  | Opaque of {path: unrooted_path}
      (** reached from a value the caller cannot name, eg returned by a call, root var is not used
          in comparison *)
  | Hop of {index: int; source: access_list; displacement: displacement; path: unrooted_path}
      (** an object reached from parameter [index] by [source], then by one step that accesses
          cannot spell: [container_of], ie moving the pointer back by [displacement], or a [void *]
          read as a pointer to a struct. [path] starts at that object, typed as it is used; its root
          var is not used in comparison *)
[@@deriving compare, equal]

let get_typ tenv = function
  | Class _ ->
      Some StdTyp.Java.pointer_to_java_lang_class
  | Global {path= (_, typ), accesses}
  | Parameter {path= (_, typ), accesses}
  | Opaque {path= (_, typ), accesses}
  | Hop {path= (_, typ), accesses} ->
      get_path_typ tenv (typ, accesses)


let append ~on_to:(base, accesses) (_, accesses') =
  match normalise_access_list (accesses @ accesses') with
  | Some accesses'' ->
      Some (base, accesses'')
  | None ->
      None


let address_of_field tenv t field =
  let path_of_field (base, accesses) =
    get_typ tenv t
    |> Option.bind ~f:(fun (typ : Typ.t) ->
        let extra =
          match typ.desc with
          | Tptr ({desc= Tstruct _}, _) ->
              Some
                [MemoryAccess.Dereference; MemoryAccess.FieldAccess field; MemoryAccess.TakeAddress]
          | Tstruct _ ->
              Some [MemoryAccess.FieldAccess field; MemoryAccess.TakeAddress]
          | _ ->
              None
        in
        Option.bind extra ~f:(fun extra ->
            normalise_access_list (accesses @ extra)
            |> Option.map ~f:(fun accesses -> (base, accesses)) ) )
  in
  match t with
  | Parameter param ->
      Option.map (path_of_field param.path) ~f:(fun path -> Parameter {param with path})
  | Global global ->
      Option.map (path_of_field global.path) ~f:(fun path -> Global {path})
  | Opaque opaque ->
      Option.map (path_of_field opaque.path) ~f:(fun path -> Opaque {path})
  | Hop hop ->
      Option.map (path_of_field hop.path) ~f:(fun path -> Hop {hop with path})
  | Class _ ->
      None


(* Remove initial prefix of synthetic java fields giving access to outer-class fields.
   This allows comparing as equal two paths generated by two different inner classes of the
   same outer class. *)
let rec inner_class_normalise tenv ((typ, (accesses : access_list)) as path) =
  match accesses with
  | (Dereference as access) :: (FieldAccess fieldname as access') :: rest
    when Fieldname.is_java_outer_instance fieldname -> (
    match get_access_typ tenv typ access with
    | Some typ' -> (
      match get_access_typ tenv typ' access' with
      | Some typ'' ->
          inner_class_normalise tenv (typ'', rest)
      | None ->
          path )
    | None ->
        path )
  | _ ->
      path


let equal_across_threads tenv t1 t2 =
  match (t1, t2) with
  | ( ( Parameter {path= (_, typ1), accesses1}
      | Opaque {path= (_, typ1), accesses1}
      | Hop {path= (_, typ1), accesses1} )
    , ( Parameter {path= (_, typ2), accesses2}
      | Opaque {path= (_, typ2), accesses2}
      | Hop {path= (_, typ2), accesses2} ) ) ->
      (* parameter position/names can be ignored across threads, if accesses and types modulo
         qualifiers are equal ([this] is [C const *] in const methods); so can the way a hop got to
         its object, which is then typed like a parameter *)
      let typ1, accesses1 = inner_class_normalise tenv (typ1, accesses1) in
      let typ2, accesses2 = inner_class_normalise tenv (typ2, accesses2) in
      Typ.equal_ignore_quals typ1 typ2 && equal_access_list accesses1 accesses2
  | _, _ ->
      (* globals and class objects must be identical across threads *)
      equal t1 t2


let root_object (typ, (accesses : access_list)) =
  match (typ.Typ.desc, accesses) with
  | Tptr ({desc= Tstruct name}, _), Dereference :: (FieldAccess _ :: _ as rest) ->
      Some (name, rest)
  | _ ->
      None


(* does the path reach an object of class [name] and then perform exactly [accesses] on it? The
   object must be the first of its class on the path: the next ones are usually linked to it, like
   the nodes of a list or a tree, and matching them too would report a deadlock between methods
   that lock such nodes in the same order. Returns whether getting to the object traverses a field,
   ie whether it may be an object OTHER than the root of the path: a prefix of dereferences only,
   as when a [T&] parameter is matched against the [this] of a method of [T], reaches the root
   itself *)
let reaches_object_through tenv (typ, (path_accesses : access_list)) (name, accesses) =
  let prefix_length = List.length path_accesses - List.length accesses in
  if prefix_length <= 0 then None
  else
    let prefix, suffix = List.split_n path_accesses prefix_length in
    if
      equal_access_list suffix accesses
      && (not (List.mem (classes_of_objects tenv typ prefix) name ~equal:Typ.Name.equal))
      && Option.bind (get_path_typ tenv (typ, prefix)) ~f:Typ.name
         |> Option.exists ~f:(Typ.Name.equal name)
    then Some (List.exists prefix ~f:(function MemoryAccess.FieldAccess _ -> true | _ -> false))
    else None


type alias_direction = SameObject | SecondUnderFirst | FirstUnderSecond

let may_alias_across_threads_direction tenv t1 t2 =
  if equal_across_threads tenv t1 t2 then Some SameObject
  else
    match (t1, t2) with
    | ( (Parameter {path= (_, typ1), accesses1} | Hop {path= (_, typ1), accesses1})
      , (Parameter {path= (_, typ2), accesses2} | Hop {path= (_, typ2), accesses2}) ) -> (
        let path1 = inner_class_normalise tenv (typ1, accesses1) in
        let path2 = inner_class_normalise tenv (typ2, accesses2) in
        let through_field direction = function
          | true ->
              Some direction
          | false ->
              (* no field was traversed, so the two roots are the same object *)
              Some SameObject
        in
        match Option.bind (root_object path2) ~f:(reaches_object_through tenv path1) with
        | Some reached ->
            through_field SecondUnderFirst reached
        | None ->
            Option.bind (root_object path1) ~f:(reaches_object_through tenv path2)
            |> Option.bind ~f:(through_field FirstUnderSecond) )
    | _, _ ->
        None


let may_alias_across_threads tenv t1 t2 =
  may_alias_across_threads_direction tenv t1 t2 |> Option.is_some


let normalise_across_threads tenv t =
  match t with
  | Parameter {path= (var, typ), accesses}
  | Opaque {path= (var, typ), accesses}
  | Hop {path= (var, typ), accesses} ->
      (* only the last field is kept, so any relation that preserves it stays within one key *)
      let _, accesses = inner_class_normalise tenv (typ, accesses) in
      let last_field =
        List.rev accesses
        |> List.find ~f:(fun (access : access) ->
            match access with FieldAccess _ -> true | _ -> false )
        |> Option.to_list
      in
      Parameter {index= 0; path= ((var, StdTyp.void), last_field)}
  | Global _ | Class _ ->
      t


let is_class_object = function Class _ -> true | _ -> false

let may_denote_distinct_objects =
  let has_array_access =
    List.exists ~f:(function MemoryAccess.ArrayAccess _ -> true | _ -> false)
  in
  function
  | Global {path= _, accesses} | Parameter {path= _, accesses} ->
      has_array_access accesses
  | Hop {source; path= _, accesses} ->
      (* a function of the parameter, like a path rooted at it *)
      has_array_access source || has_array_access accesses
  | Opaque _ ->
      true
  | Class _ ->
      false


let get_last_field_or_global = function
  | Global {path= (var, _), accesses}
  | Parameter {path= (var, _), accesses}
  | Opaque {path= (var, _), accesses}
  | Hop {path= (var, _), accesses} -> (
      let last_field =
        List.fold accesses ~init:None ~f:(fun last (access : access) ->
            match access with FieldAccess field -> Some field | _ -> last )
      in
      match (last_field, (var : Var.t)) with
      | Some field, _ ->
          Some (First field)
      | None, ProgramVar pvar when Pvar.is_global pvar ->
          Some (Second pvar)
      | None, _ ->
          None )
  | Class _ ->
      None


(** The object a reference-typed global was bound to, if its initialiser says so unambiguously.

    A C++ reference cannot be rebound, so the store in the initialiser of a reference-typed global
    names the object that reference denotes for the whole run. Without resolving it the reference
    variable becomes a lock of its own -- [G{(rb:std::mutex&)}] for [std::mutex& rb = b] -- which
    can never be equal to [G{&b}], so a lock order spelled through the reference is invisible and
    the inversion is not reported.

    A POINTER is deliberately left unresolved. [Typ.is_reference] holds only for
    [Pk_lvalue_reference] and [Pk_rvalue_reference], not for [Pk_pointer], and that is the whole
    distinction being relied on here: a pointer can be assigned again after its initialiser runs, so
    what it points to where the lock is taken does not follow from how it was initialised.

    Anything but a single store of one global's address gives up. Two stores of different objects,
    or a store of something this does not read, leave the address alone rather than pick one: a
    wrong resolution would merge two unrelated locks, which invents a deadlock. *)
let referent_cache : Pvar.t option Procname.Cache.t =
  Procname.Cache.create ~name:"starvation_reference_referent"


(** Read one procedure's instructions once: every load, and for each program variable the single
    expression stored to it. A variable stored twice with different expressions maps to [None],
    because naming one of the two would be a guess and a wrong one merges unrelated locks.

    Both binding sites use this. A reference GLOBAL is bound in its own initialiser procedure, one
    reference per procedure; a block-local reference is bound in the procedure that declares it,
    which declares many, so the result has to be read per variable rather than per procedure. *)
let read_bindings pname =
  Procdesc.load pname
  |> Option.map ~f:(fun pdesc ->
      Procdesc.fold_instrs pdesc ~init:(Ident.Map.empty, Pvar.Map.empty)
        ~f:(fun (loads, stores) _ (instr : Sil.instr) ->
          match instr with
          | Load {id; e} ->
              (Ident.Map.add id e loads, stores)
          | Store {e1= Lvar lhs; e2; typ} ->
              let merge = function
                | None ->
                    Some (Some (e2, typ))
                | Some (Some (previous, _)) as unchanged when Exp.equal previous e2 ->
                    unchanged
                | Some _ ->
                    Some None
              in
              (loads, Pvar.Map.update lhs merge stores)
          | _ ->
              (loads, stores) ) )


(** the variable whose address was stored, following one load.

    [std::mutex& r = other_ref] does not store an address directly: it LOADS the value of
    [other_ref] and stores that, so the stored expression is an identifier. Following the load back
    to the reference it came from, and resolving that in turn with [follow], is what lets a
    reference bound to another reference reach the mutex at the end of the chain. *)
let stored_referent ~loads ~follow stored =
  match (stored : (Exp.t * Typ.t) option) with
  | Some (Lvar referent, _) ->
      Some referent
  | Some (Var id, _) -> (
    match Ident.Map.find_opt id loads with
    | Some (Exp.Lvar loaded_from) ->
        follow loaded_from
    | _ ->
        None )
  | _ ->
      None


(* [Pvar.Map.find_opt] absent means no store at all and [Some None] means two conflicting ones;
   both must give up, so they are collapsed here. *)
let stored_in stores pvar = Pvar.Map.find_opt pvar stores |> Option.join

(* Taking the address of a variable and taking the address of a pointer variable produce the same
   [Lvar] in SIL, so the stored expression alone cannot tell [std::mutex& r = m] from
   [std::mutex* p = &m]. The store's type can: it is the type of [*e1], which is a reference for
   the first and [Pk_pointer] for the second. Only a reference may be followed -- a pointer can be
   assigned again after its initialiser, so what it points to where the lock is taken does not
   follow from how it was initialised. *)
let binding_is_reference stored =
  match (stored : (Exp.t * Typ.t) option) with
  | Some (_, typ) ->
      Typ.is_reference typ
  | None ->
      false


let rec referent_of_reference_global ~visiting pvar =
  if Pvar.Set.mem pvar visiting then None
  else
    let visiting = Pvar.Set.add pvar visiting in
    Pvar.get_initializer_pname pvar
    |> Option.bind ~f:(fun pname ->
        (* A cycle cannot arise from valid C++ here, since each initialiser reads a reference
           that is already bound, so the guard above is defensive only and caching its result
           costs at worst a report. Keying on the initialiser procedure is sound because it
           binds exactly this one reference. *)
        match Procname.Cache.lookup referent_cache pname with
        | Some referent ->
            referent
        | None ->
            let referent =
              read_bindings pname
              |> Option.bind ~f:(fun (loads, stores) ->
                  let stored = stored_in stores pvar in
                  (* gated here rather than at the call site so that every caller, including the
                     block-local chain below, inherits the pointer exclusion *)
                  if binding_is_reference stored then
                    stored_referent ~loads ~follow:(referent_of_reference_global ~visiting) stored
                  else None )
            in
            Procname.Cache.add referent_cache pname referent ;
            referent )


let referent_of_reference_global pvar = referent_of_reference_global ~visiting:Pvar.Set.empty pvar

let local_bindings_cache : Pvar.t Pvar.Map.t Procname.Cache.t =
  Procname.Cache.create ~name:"starvation_reference_local_bindings"


(** For every variable bound in [pname], the GLOBAL its chain of references ends at.

    One procedure declares many references, so unlike [referent_of_reference_global] this cannot
    cache a single answer per procedure: every reference in it would collide on that entry and take
    whichever was resolved first, silently merging unrelated locks. The whole map is built in one
    scan and cached instead, which also means a chain of block-local references resolves without
    re-reading the procedure. *)
let local_bindings pname =
  match Procname.Cache.lookup local_bindings_cache pname with
  | Some bindings ->
      bindings
  | None ->
      let bindings =
        read_bindings pname
        |> Option.value_map ~default:Pvar.Map.empty ~f:(fun (loads, stores) ->
            (* A global reached here may itself be a reference-typed global, which has its own
               binding in its own initialiser. Stopping at the first global would name THAT
               variable, and since its type is still a reference the later [resolve_reference]
               would resolve it again and append a second address-of, giving [&(&(t))], which
               matches nothing and silently drops the inversion. Following the chain to the end
               here means exactly one address-of is ever taken. [referent_of_reference_global]
               returns [None] for a global that is not a reference, which is what ends the loop
               and what keeps pointer globals excluded. *)
            let rec through_reference_globals ~visiting pvar =
              if Pvar.Set.mem pvar visiting then Some pvar
              else
                match referent_of_reference_global pvar with
                | Some referent ->
                    through_reference_globals ~visiting:(Pvar.Set.add pvar visiting) referent
                | None ->
                    Some pvar
            in
            let rec resolve ~visiting pvar =
              if Pvar.is_global pvar then through_reference_globals ~visiting:Pvar.Set.empty pvar
              else if Pvar.Set.mem pvar visiting then None
              else
                let visiting = Pvar.Set.add pvar visiting in
                stored_referent ~loads ~follow:(resolve ~visiting) (stored_in stores pvar)
                |> Option.bind ~f:(resolve ~visiting)
            in
            Pvar.Map.filter_map (fun pvar _ -> resolve ~visiting:Pvar.Set.empty pvar) stores )
      in
      Procname.Cache.add local_bindings_cache pname bindings ;
      bindings


(** the global a block-local reference is bound to, if its binding settles on one *)
let referent_of_local_reference pvar =
  Pvar.get_declaring_function pvar
  |> Option.bind ~f:(fun pname -> Pvar.Map.find_opt pvar (local_bindings pname))


(** Rewrite a lock taken through a reference-typed global into the same address the referent's own
    locks use, so the two compare equal.

    [rb] carrying accesses [accesses] denotes the referent, while a lock on [b] directly is its
    ADDRESS, [&b]. The rewritten path is therefore the referent with an address-of underneath the
    accesses already there. This list is outermost-first, so underneath means at the end. *)
let resolve_reference address =
  match address with
  | Global {path= (Var.ProgramVar pvar, typ), accesses} when Typ.is_reference typ ->
      referent_of_reference_global pvar
      |> Option.value_map ~default:address ~f:(fun referent ->
          let address_of : access = MemoryAccess.TakeAddress in
          (* [typ] is carried over rather than stripped to the pointee. Taking a lock on [b]
             directly reaches here as [&b] with base type [std::mutex&] -- the type of the
             argument, not of the object -- so the resolved path has to spell it the same way or
             the two addresses still compare unequal and nothing is gained. *)
          Global {path= ((Var.of_pvar referent, typ), accesses @ [address_of])} )
  | Global _ | Parameter _ | Opaque _ | Hop _ | Class _ ->
      address


(** a local pointer set by a hop: from the value of [source], moved back by [displacement] *)
type local_hop = {source: HilExp.AccessExpression.t; displacement: displacement}

type hops = {tenv: Tenv.t; local_hops: Pvar.t -> local_hop option}

let rec strip_casts (exp : HilExp.t) = match exp with Cast (_, exp) -> strip_casts exp | _ -> exp

(* A pointer whose type says nothing of what it points to. *)
let is_byte_pointee (typ : Typ.t) =
  match typ.desc with Tvoid | Tint (IChar | ISChar | IUChar) -> true | _ -> false


let is_byte_pointer (typ : Typ.t) =
  match typ.desc with Tptr (pointee, _) -> is_byte_pointee pointee | _ -> false


(** [source]: an expression read from a parameter or a global, whose value is a pointer of pointee
    type [from]; the pointer is then moved back by [displacement] ([arithmetic]) or read as is. *)
type hop_candidate =
  {source: HilExp.AccessExpression.t; from: Typ.t; displacement: displacement; arithmetic: bool}

(* [container_of(e, T, f)] is [(T * )((char * )e - offsetof(T, f))]: pointer arithmetic by a
   constant, whose outer cast the frontend may drop. A [void *] or [char *] is the other value whose
   pointee the code reads at another type. The type it is read at is not known here. Arithmetic by
   anything but an integer constant gives no candidate: the object it reaches cannot be told apart
   from another one. *)
let hop_candidate tenv (exp : HilExp.t) =
  match strip_casts exp with
  | BinaryOperator ((MinusPI | MinusA _), operand, Constant (Cint amount)) -> (
      let operand_typ =
        match (operand : HilExp.t) with
        | Cast (typ, _) ->
            Some typ
        | AccessExpression access ->
            HilExp.AccessExpression.get_typ access tenv
        | _ ->
            None
      in
      match (strip_casts operand, operand_typ) with
      | AccessExpression source, Some {desc= Tptr (from, _)} ->
          let displacement =
            if is_byte_pointee from then Bytes amount else Elements (from, amount)
          in
          Some {source; from; displacement; arithmetic= true}
      | _ ->
          None )
  | AccessExpression source -> (
    match HilExp.AccessExpression.get_typ source tenv with
    | Some {desc= Tptr (from, _)} when is_byte_pointee from ->
        Some {source; from; displacement= Bytes IntLit.zero; arithmetic= false}
    | _ ->
        None )
  | _ ->
      None


(* A candidate used at [used_at] reaches another object, or another type of object, when that is a
   struct other than the one it pointed to: subtracting from a pointer to the same struct moves
   along an array instead. *)
let hops_to ~(used_at : Typ.t) ~from =
  match used_at.desc with
  | Tptr (({desc= Tstruct _} as target), _) ->
      not (Typ.equal_ignore_quals from target)
  | _ ->
      false


type local_value =
  | Value of HilExp.AccessExpression.t
  | HopFrom of HilExp.AccessExpression.t * displacement

let local_value tenv formal_map (exp : HilExp.t) ~used_at =
  match hop_candidate tenv exp with
  | Some {source; from; displacement; arithmetic} when hops_to ~used_at ~from -> (
      let from_parameter =
        FormalMap.is_formal (HilExp.AccessExpression.get_base source) formal_map
      in
      match (source, arithmetic) with
      | HilExp.AccessExpression.Base (var, _), false ->
          (* a [void *] variable read at a pointer type is that variable at that type, which is
             also how the frontend spells an explicit cast of a load from it *)
          Some (Value (HilExp.AccessExpression.base (var, used_at)))
      | _ when from_parameter ->
          Some (HopFrom (source, displacement))
      | _, false ->
          (* a [void *] read from a global names its object by its path, as at a direct use *)
          Some (Value source)
      | _, true ->
          None )
  | _ -> (
    match strip_casts exp with
    | AccessExpression (HilExp.AccessExpression.Base (var, _)) when is_byte_pointer used_at ->
        (* kept as a [void *] or [char *], so that arithmetic on it later counts bytes *)
        Some (Value (HilExp.AccessExpression.base (var, used_at)))
    | AccessExpression access ->
        Some (Value access)
    | _ ->
        None )


(* Sizes and alignments under the LP64 data model, for C types whose layout follows from their
   declaration alone: no C++ class, no flexible array, and nothing the type environment leaves
   out. [None] whenever unsure, which only makes [offset_of] fail. *)
let rec size_and_align tenv ~depth (typ : Typ.t) =
  if depth > 8 then None
  else
    match typ.desc with
    | Tint (IChar | ISChar | IUChar | IBool) ->
        Some (1, 1)
    | Tint (IShort | IUShort) ->
        Some (2, 2)
    | Tint (IInt | IUInt) | Tfloat FFloat ->
        Some (4, 4)
    | Tint (ILong | IULong | ILongLong | IULongLong) | Tfloat FDouble | Tptr _ ->
        Some (8, 8)
    | Tint (I128 | IU128) ->
        Some (16, 16)
    | Tarray {elt; length= Some length} ->
        let open IOption.Let_syntax in
        let* size, align = size_and_align tenv ~depth:(depth + 1) elt in
        let+ length = IntLit.to_int length in
        (size * length, align)
    | Tstruct name ->
        layout tenv ~depth:(depth + 1) name |> Option.map ~f:(fun (_, size, align) -> (size, align))
    | Tfloat FLongDouble | Tarray _ | Tvoid | Tfun _ | TVar _ ->
        None


(* the offset of each field, the size and the alignment of a C struct or union *)
and layout tenv ~depth (name : Typ.Name.t) =
  let round_up n ~align = (n + align - 1) / align * align in
  let is_union = match name with CUnion _ -> true | _ -> false in
  match name with
  | (CStruct _ | CUnion _) when depth <= 8 -> (
    match Tenv.lookup tenv name with
    | Some ({fields; supers= []} : Struct.t) ->
        List.fold_until fields ~init:([], 0, 1)
          ~f:(fun (offsets, next, max_align) ({name= field; typ} : Struct.field) ->
            match size_and_align tenv ~depth typ with
            | None ->
                Stop None
            | Some (size, align) ->
                let offset = if is_union then 0 else round_up next ~align in
                let next = if is_union then Int.max next size else offset + size in
                Continue ((field, offset) :: offsets, next, Int.max max_align align) )
          ~finish:(fun (offsets, next, max_align) ->
            Some (offsets, round_up next ~align:max_align, max_align) )
    | _ ->
        None )
  | _ ->
      None


let offset_of tenv name field =
  layout tenv ~depth:0 name
  |> Option.bind ~f:(fun (offsets, _, _) -> List.Assoc.find offsets ~equal:Fieldname.equal field)


(* The hop moves back from [source], read from parameter [index] whose base is [root], to the
   struct [path] starts at. When [source] is the address of a member [m] of an object [x] whose type
   is that struct, and the hop moves back by the offset of [m], the object reached is [x] itself:
   name it by its own path, so that [x] stays apart from its siblings, eg [o->left] from
   [o->right], as a parameter path would. Any other hop from an address is not named: the offset
   could not be checked, eg in a packed struct, whose layout the type environment leaves out, and
   naming the object by its type alone would merge [x] with its siblings. *)
let mk_hop ~(tenv : Tenv.t option) ~index ~root ~(source : access_list) ~displacement
    ~(path : unrooted_path) =
  let (_, typ), accesses = path in
  let own_path =
    let open IOption.Let_syntax in
    let* tenv = tenv in
    let* target = match typ.desc with Tptr ({desc= Tstruct name}, _) -> Some name | _ -> None in
    match (List.rev source, displacement) with
    | TakeAddress :: FieldAccess member :: rev_object, Bytes amount
      when Typ.Name.equal (Fieldname.get_class_name member) target ->
        let* offset = offset_of tenv target member in
        let* () = Option.some_if (IntLit.eq amount (IntLit.of_int offset)) () in
        let+ accesses =
          normalise_access_list (List.rev rev_object @ (MemoryAccess.TakeAddress :: accesses))
        in
        Parameter {index; path= (root, accesses)}
    | _ ->
        None
  in
  match (own_path, List.last source) with
  | Some _, _ ->
      own_path
  | None, Some MemoryAccess.TakeAddress ->
      None
  | None, _ ->
      Some (Hop {index; source; displacement; path})


(* the hop from [source], with [path] from the object it reaches; only from a parameter *)
let hop_from ?tenv formal_map ({source; displacement} : local_hop) ~path =
  match HilExp.AccessExpression.to_accesses source with
  | HilExp.AccessExpression.Base ((Var.ProgramVar pvar, _) as base), accesses
    when not (Pvar.is_global pvar) -> (
    match (FormalMap.get_formal_index base formal_map, normalise_access_list accesses) with
    | Some index, Some source ->
        mk_hop ~tenv ~index ~root:base ~source ~displacement ~path
    | _ ->
        None )
  | _ ->
      None


let rec make ?hops formal_map (hilexp : HilExp.t) =
  let make_from_acc_exp acc_exp =
    match HilExp.AccessExpression.to_accesses acc_exp with
    | HilExp.AccessExpression.Base ((var, typ) as base), accesses -> (
      match normalise_access_list accesses with
      | Some accesses -> (
          let path = (base, accesses) in
          match var with
          | Var.LogicalVar _ ->
              (* ignore logical variables *)
              None
          | Var.ProgramVar pvar when Pvar.is_global pvar ->
              Some (Global {path})
          | Var.ProgramVar pvar -> (
            match FormalMap.get_formal_index base formal_map with
            | Some index ->
                Some (Parameter {index; path})
            | None -> (
              (* Not a formal, so there is no address for it and the acquisition used to be
                   dropped here. A block-local REFERENCE is still worth naming: it cannot be
                   rebound, so the single store in its own procedure settles what it denotes, and
                   when that is a global the lock is the global's own. The address is spelled the
                   way [resolve_reference] spells a resolved global -- the referent carrying the
                   reference type, with an address-of underneath the accesses -- so that locking
                   the global directly and locking it through this reference compare equal.

                   A local pointer that was last set by a hop from a parameter ([local_hops])
                   names that hop's object, typed as the pointer is read here.

                   Anything else stays dropped: a non-reference local has no address to speak of,
                   a pointer can be reassigned after its initialiser, and a reference bound to a
                   field or to another local never reaches a global. *)
              match Option.bind hops ~f:(fun ({local_hops} : hops) -> local_hops pvar) with
              | Some local_hop ->
                  let tenv = Option.map hops ~f:(fun ({tenv} : hops) -> tenv) in
                  hop_from ?tenv formal_map local_hop ~path
              | None ->
                  if Typ.is_reference typ then
                    referent_of_local_reference pvar
                    |> Option.map ~f:(fun referent ->
                        let address_of : access = MemoryAccess.TakeAddress in
                        Global {path= ((Var.of_pvar referent, typ), accesses @ [address_of])} )
                  else None ) ) )
      | _ ->
          None )
    | _ ->
        None
  in
  match hilexp with
  | AccessExpression access_exp ->
      make_from_acc_exp access_exp
  | Constant (Cclass class_id) ->
      (* this is a synchronized(CLASSNAME.class) or class object construct *)
      let typename = Ident.name_to_string class_id |> Typ.Name.Java.from_string in
      Some (Class {typename})
  | Cast (_, hilexp) | Exception hilexp | UnaryOperator (_, hilexp, _) ->
      make ?hops formal_map hilexp
  | BinaryOperator _ | Closure _ | Constant _ | Sizeof _ ->
      None


let pp fmt t =
  let pp_path fmt path =
    let pp_base fmt (var, typ) = F.fprintf fmt "(%a:%a)" Var.pp var (Typ.pp_full Pp.text) typ in
    pp_with_base pp_base fmt path
  in
  match t with
  | Global {path} ->
      F.fprintf fmt "G{%a}" pp_path path
  | Class {typename} ->
      F.fprintf fmt "C{%s}" (Typ.Name.name typename)
  | Parameter {index; path} ->
      F.fprintf fmt "P<%i>{%a}" index pp_path path
  | Opaque {path} ->
      F.fprintf fmt "O{%a}" pp_path path
  | Hop {index; source; displacement; path} ->
      let pp_parameter fmt () = F.fprintf fmt "#%i" index in
      F.fprintf fmt "H<%i>{%a - %a}{%a}" index (pp_with_base pp_parameter) ((), source)
        pp_displacement displacement pp_path path


let root_class = function
  | Class {typename} ->
      Some typename
  | Global {path= (_, {desc}), _}
  | Parameter {path= (_, {desc}), _}
  | Opaque {path= (_, {desc}), _}
  | Hop {path= (_, {desc}), _} -> (
    match desc with
    | Tstruct typename | Tptr ({desc= Tstruct typename}, _) ->
        Some typename
    | _ ->
        None )


let get_path_classes tenv t =
  let classes =
    match t with
    | Parameter {path= (_, typ), accesses}
    | Opaque {path= (_, typ), accesses}
    | Hop {path= (_, typ), accesses} ->
        classes_of_objects tenv typ accesses
    | Global _ | Class _ ->
        []
  in
  Option.to_list (root_class t) @ classes


let describe fmt t =
  let describe_path fmt path =
    let describe_base fmt (var, _) = Var.pp fmt var in
    pp_with_base describe_base fmt path
  in
  let describe_root fmt t =
    root_class t |> Option.iter ~f:(F.fprintf fmt " in %a" (MF.wrap_monospaced Typ.Name.pp))
  in
  let describe_class_object fmt typename = F.fprintf fmt "%s.class" (Typ.Name.name typename) in
  match t with
  | Class {typename} ->
      MF.wrap_monospaced describe_class_object fmt typename
  | Global {path} | Parameter {path} | Opaque {path} | Hop {path} ->
      F.fprintf fmt "%a%a" (MF.wrap_monospaced describe_path) path describe_root t


(** An actual whose object a callee may type: [root], a parameter or a global with no accesses, then
    [source] lead to a pointer as in [hop_candidate], and the callee's path says what it points to.
*)
type view = {root: t; source: access_list; from: Typ.t; displacement: displacement; arithmetic: bool}

(* [guarded.(i)] is the lock of the scoped guard passed at position [i], if any; [views.(i)] the
   view of the actual at position [i], if any, and [views] is empty when no actual has one; [tenv]
   is there when hops are named at all *)
type subst =
  { addresses: t option Array.t
  ; guarded: t option Array.t
  ; views: view option Array.t
  ; tenv: Tenv.t option }

let pp_subst fmt {addresses} =
  PrettyPrintable.pp_collection fmt ~pp_item:(Pp.option pp) (Array.to_list addresses)


(* the address of a local is not opaque: objects on the stack of the caller are not shared *)
let rec make_opaque (hilexp : HilExp.t) =
  match hilexp with
  | AccessExpression access_exp -> (
    match HilExp.AccessExpression.to_accesses access_exp with
    | HilExp.AccessExpression.Base base, accesses
      when not (List.mem accesses MemoryAccess.TakeAddress ~equal:equal_access) ->
        Some (Opaque {path= (base, accesses)})
    | _ ->
        None )
  | Cast (_, hilexp) ->
      make_opaque hilexp
  | _ ->
      None


let make_view tenv formal_map actual =
  let open IOption.Let_syntax in
  let* ({source; from; displacement; arithmetic} : hop_candidate) = hop_candidate tenv actual in
  match HilExp.AccessExpression.to_accesses source with
  | HilExp.AccessExpression.Base ((Var.ProgramVar pvar, _) as base), accesses ->
      let* root =
        if Pvar.is_global pvar then Some (Global {path= (base, [])})
        else
          let+ index = FormalMap.get_formal_index base formal_map in
          Parameter {index; path= (base, [])}
      in
      let+ source = normalise_access_list accesses in
      ({root; source; from; displacement; arithmetic} : view)
  | _ ->
      None


let make_subst ?(guard_lock = fun _ -> None) ?hops formal_map actuals =
  let views =
    match hops with
    | None ->
        [||]
    | Some ({tenv} : hops) ->
        (* allocated at the first actual that has a view, so a call with none allocates nothing *)
        List.foldi actuals ~init:[||] ~f:(fun i views actual ->
            match make_view tenv formal_map actual with
            | None ->
                views
            | Some _ as view ->
                let views =
                  if Array.is_empty views then Array.create ~len:(List.length actuals) None
                  else views
                in
                views.(i) <- view ;
                views )
  in
  { addresses=
      Array.of_list_map actuals ~f:(fun actual ->
          (* an actual is resolved here as well as at a direct acquisition, so that one mutex does
             not get two different addresses depending on whether it was locked here or passed to
             a callee that locks it *)
          match make ?hops formal_map actual |> Option.map ~f:resolve_reference with
          | None ->
              make_opaque actual
          | address ->
              address )
  ; guarded= Array.of_list_map actuals ~f:guard_lock
  ; views
  ; tenv= Option.map hops ~f:(fun ({tenv} : hops) -> tenv) }


let without_opaque subst =
  { subst with
    addresses=
      Array.map subst.addresses ~f:(function Some (Opaque _) -> None | address -> address) }


(* The callee's [callee_path] from its parameter, when the callee's type for that parameter shows
   that the view of the actual reaches a struct object of its own. *)
let apply_view ?tenv ({root; source; from; displacement; arithmetic} : view)
    ~callee_path:(((_, callee_typ), accesses) as callee_path) =
  if not (hops_to ~used_at:callee_typ ~from) then None
  else
    match (root, source, arithmetic) with
    | Parameter {index; path= (var, _), _}, [], false ->
        (* a [void *] parameter, read at the callee's type as a cast at the call would *)
        Some (Parameter {index; path= ((var, callee_typ), accesses)})
    | Global {path= (var, _), _}, [], false ->
        Some (Global {path= ((var, callee_typ), accesses)})
    | Parameter {index; path= base, _}, source, _ ->
        mk_hop ~tenv ~index ~root:base ~source ~displacement ~path:callee_path
    | _ ->
        None


let apply_subst_to_parameter (subst : subst) t =
  match t with
  | Parameter {index; path= (var, _), []} -> (
    try
      (* Special case for when the parameter is used without additional accesses, eg [x] as opposed to [x.f[].g]. *)
      match (subst.guarded.(index), subst.addresses.(index)) with
      | (Some _ as guarded_lock), _ ->
          guarded_lock
      | None, Some (Opaque {path= (_, typ), accesses}) ->
          (* print the parameter rather than the caller's temporary *)
          Some (Opaque {path= ((var, typ), accesses)})
      | None, address ->
          address
    with Invalid_argument _ -> None )
  | Parameter {index; path} -> (
    try
      (* Here we know that there are additional accesses on the parameter *)
      match subst.addresses.(index) with
      | None ->
          None
      | Some (Class _ as t') as c ->
          L.internal_error "Cannot dereference class object %a in path %a@." pp t' pp t ;
          c
      | Some (Parameter param) -> (
        match append ~on_to:param.path path with
        | Some path ->
            Some (Parameter {param with path})
        | None ->
            None )
      | Some (Global global) -> (
        match append ~on_to:global.path path with Some path -> Some (Global {path}) | None -> None )
      | Some (Opaque {path= (_, typ), accesses}) -> (
          let (var, _), _ = path in
          match append ~on_to:((var, typ), accesses) path with
          | Some path ->
              Some (Opaque {path})
          | None ->
              None )
      | Some (Hop ({path= _, []} as hop)) ->
          (* the pointer itself, so the callee's type says what it points to *)
          Some (Hop {hop with path})
      | Some (Hop hop) ->
          append ~on_to:hop.path path |> Option.map ~f:(fun path -> Hop {hop with path})
    with Invalid_argument _ -> None )
  | Global _ | Class _ | Opaque _ | Hop _ ->
      Some t


let apply_subst (subst : subst) t =
  match t with
  | Global _ | Class _ | Opaque _ ->
      Some t
  | Hop {index; source; displacement; path} -> (
    try
      (* the hop now starts from the actual: from a parameter of the caller it is still one hop,
         from another hop it would be two, and from anything else it cannot be named *)
      match subst.addresses.(index) with
      | Some (Parameter {index= caller_index; path= root, accesses}) ->
          normalise_access_list (accesses @ source)
          |> Option.bind ~f:(fun source ->
              mk_hop ~tenv:subst.tenv ~index:caller_index ~root ~source ~displacement ~path )
      | _ ->
          None
    with Invalid_argument _ -> None )
  | Parameter {index; path} -> (
    try
      let guarded = match path with _, [] -> subst.guarded.(index) | _ -> None in
      let view = if Array.is_empty subst.views then None else subst.views.(index) in
      match (guarded, Option.bind view ~f:(apply_view ?tenv:subst.tenv ~callee_path:path)) with
      | None, (Some _ as viewed) ->
          viewed
      | _ ->
          apply_subst_to_parameter subst t
    with Invalid_argument _ -> None )
