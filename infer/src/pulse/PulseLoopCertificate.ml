(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging
module Node = Procdesc.Node
module IdSet = Procdesc.IdSet
module IdMap = Procdesc.IdMap
module NodeSet = Procdesc.NodeSet

(** A loop whose remaining traversal is finite by construction of the procedure's own code, and
    whose body cannot change the facts that bound it. It is computed once per procedure from the
    captured CFG and its def-use; no loop metadata is needed. Only such a loop may continue past the
    ordinary widening/disjunct cut-off, and only inside [region]. *)

type form = Sentinel | Counted | NestedCounted

let pp_form fmt form =
  F.pp_print_string fmt
    (match form with Sentinel -> "sentinel" | Counted -> "counted" | NestedCounted -> "nested")


(** at most this many backedges in a certified component *)
let traversal_limit = 32

(** auxiliary states kept for one node and traversal count *)
let states_per_traversal = 2

(** auxiliary origins of one procedure *)
let origin_limit = 2

type component =
  { head: Node.id  (** canonical (outermost) head *)
  ; heads: IdSet.t  (** every head of the component, the inner one of a nested loop included *)
  ; backedge_sources: Node.id IdMap.t  (** source of each backedge -> its head *)
  ; region: IdSet.t  (** the component and its acyclic postlude *)
  ; form: form
  ; backedges: int  (** proved bound on the backedges taken inside the component *)
  ; defined_callees: Procname.Set.t  (** captured callees, all loop-free leaves *)
  ; weight: int  (** bound on auxiliary instruction executions of one origin *) }

type t = {components: component list; by_node: component IdMap.t  (** heads and sources *)}

let pp_component fmt {head; heads; region; form; backedges; weight; _} =
  F.fprintf fmt "head=%a form=%a heads=%d backedges=%d region=%d weight=%d" Node.pp_id head pp_form
    form (IdSet.cardinal heads) backedges (IdSet.cardinal region) weight


(** the component of which [node_id] is a head or a backedge source *)
let find (t : t) node_id = IdMap.find_opt node_id t.by_node

(** {2 SIL helpers} *)

(* Literals bounding a traversal fit every integer type but [bool] a rank or its comparison can be
   converted to, so that no conversion or wrap-around can make the bound unreachable. *)
let max_literal = 127

(** Strip the conversions that keep every value a certificate reasons about: those are integers in
    [0, max_literal], kept by a conversion to any integer type but [bool]. Any other conversion is
    kept, so that no pattern below matches through it. *)
let rec strip_cast (e : Exp.t) =
  match e with
  | Cast ({desc= Tint ikind}, e) when not (Typ.equal_ikind ikind IBool) ->
      strip_cast e
  | _ ->
      e


let int_const e = match strip_cast e with Exp.Const (Cint i) -> IntLit.to_int i | _ -> None

let rec access_root (e : Exp.t) =
  match e with
  | Lvar pvar ->
      Some pvar
  | Lfield ({exp}, _, _) ->
      access_root exp
  | Lindex (base, _) ->
      access_root base
  | _ ->
      None


(** [Lvar x] used as the root of a load/store address does not expose [x]; any other occurrence (a
    stored value, a call argument, an index, a closure) does. *)
let exposed_vars proc_desc =
  let add_all acc e = Sequence.fold (Exp.program_vars e) ~init:acc ~f:(Fn.flip Pvar.Set.add) in
  let rec add_address acc (e : Exp.t) =
    match e with
    | Lvar _ ->
        acc
    | Lfield ({exp}, _, _) ->
        add_address acc exp
    | Lindex (base, index) ->
        add_all (add_address acc base) index
    | e ->
        add_all acc e
  in
  Procdesc.fold_instrs proc_desc ~init:Pvar.Set.empty ~f:(fun acc _ (instr : Sil.instr) ->
      match instr with
      | Load {e} ->
          add_address acc e
      | Store {e1; e2} ->
          add_all (add_address acc e1) e2
      | Prune (e, _, _, _) ->
          add_all acc e
      | Call (_, e_fun, args, _, _) ->
          List.fold args ~init:(add_all acc e_fun) ~f:(fun acc (e, _) -> add_all acc e)
      | Metadata _ ->
          acc )


let instrs_of node = Instrs.fold (Node.get_instrs node) ~init:[] ~f:(Fn.flip List.cons) |> List.rev

(** Every cycle, entry, dominance and region fact below is about the normal AND the exceptional
    edges: an auxiliary state follows both. *)
let succs node = Node.get_succs node @ Node.get_exn node

let predecessors proc_desc =
  Procdesc.fold_nodes proc_desc ~init:Procdesc.NodeMap.empty ~f:(fun acc node ->
      List.fold (succs node) ~init:acc ~f:(fun acc succ ->
          Procdesc.NodeMap.update succ
            (fun preds -> Some (node :: Option.value preds ~default:[]))
            acc ) )


let back_edges proc_desc =
  let rec dfs visited back = function
    | [] ->
        back
    | (node, pred, ancestors) :: rest ->
        if NodeSet.mem node visited then
          if NodeSet.mem node ancestors then
            dfs visited
              (Option.value_map pred ~default:back ~f:(fun src -> (src, node) :: back))
              rest
          else dfs visited back rest
        else
          let ancestors = NodeSet.add node ancestors in
          let rest =
            List.fold (succs node) ~init:rest ~f:(fun acc succ ->
                (succ, Some node, ancestors) :: acc )
          in
          dfs (NodeSet.add node visited) back rest
  in
  dfs NodeSet.empty [] [(Procdesc.get_start_node proc_desc, None, NodeSet.empty)]


(** {2 The analysis context of one procedure} *)

type ctx =
  { proc_desc: Procdesc.t
  ; tenv: Tenv.t
  ; locals: Typ.t Pvar.Map.t  (** locals, formals excluded *)
  ; exposed: Pvar.Set.t
  ; preds: Node.t list Procdesc.NodeMap.t  (** over normal and exceptional edges *)
  ; all_loop_nodes: NodeSet.t
  ; stores_by_root: (Node.t * Sil.instr) list Pvar.Map.t  (** stores to [Lvar x]-rooted addresses *)
  ; callee_verdicts: (Procname.t, (bool, string) Result.t) Hashtbl.t }

let preds_of ctx node = Option.value (Procdesc.NodeMap.find_opt node ctx.preds) ~default:[]

let is_local ctx pvar = Pvar.Map.mem pvar ctx.locals && not (Pvar.is_global pvar)

let is_protected_local ctx pvar = is_local ctx pvar && not (Pvar.Set.mem pvar ctx.exposed)

exception Refuse of string

let refuse fmt = F.kasprintf (fun reason -> raise_notrace (Refuse reason)) fmt

(** {2 Accesses} *)

(** the declared type of the location that an address rooted at a local designates: the local's
    type, a declared field's type, an array's element type *)
let rec declared_type ctx (e : Exp.t) : Typ.t option =
  match e with
  | Lvar pvar ->
      Pvar.Map.find_opt pvar ctx.locals
  | Lfield ({exp}, field, _) -> (
    match declared_type ctx exp with
    | Some {desc= Tstruct name} ->
        Tenv.lookup ctx.tenv name
        |> Option.bind ~f:(fun ({fields} : Struct.t) ->
            List.find_map fields ~f:(fun ({name; typ} : Struct.field) ->
                Option.some_if (Fieldname.equal name field) typ ) )
    | _ ->
        None )
  | Lindex (base, _) -> (
    match declared_type ctx base with Some {desc= Tarray {elt}} -> Some elt | _ -> None )
  | _ ->
      None


let unsigned_of (ikind : Typ.ikind) : Typ.ikind =
  match ikind with
  | IChar | ISChar ->
      IUChar
  | IShort ->
      IUShort
  | IInt ->
      IUInt
  | ILong ->
      IULong
  | ILongLong ->
      IULongLong
  | I128 ->
      IU128
  | (IUChar | IUShort | IUInt | IULong | IULongLong | IU128 | IBool) as ikind ->
      ikind


(** Distinct locations are disjoint, and a store changes only its own location, only when it is
    accessed at its own storage: the frontend drops a cast between pointers, so [*(double * )&x]
    with an [int x] is an access to [x] at type [double], which covers more than [x]. *)
let check_access ctx ~what (e : Exp.t) (access : Typ.t) =
  let same_storage (declared : Typ.t) =
    Typ.equal_ignore_quals access declared
    ||
    match (access.desc, declared.desc) with
    | Tptr _, Tptr _ ->
        true
    | Tint ikind, Tint ikind' ->
        Typ.equal_ikind (unsigned_of ikind) (unsigned_of ikind')
    | _ ->
        false
  in
  match declared_type ctx e with
  | Some declared when same_storage declared ->
      ()
  | _ ->
      refuse "%s accessed at a type other than its declared one" what


(** {2 Calls (E4)} *)

(* a read of the capture that is not a dependency of the ordinary analysis *)
let attributes callee = Attributes.find (Procname.to_unique_id callee)

let is_scalar_or_pointer_to_scalar (typ : Typ.t) =
  match typ.desc with
  | Tint _ | Tfloat _ | Tvoid ->
      true
  | Tptr ({desc= Tint _ | Tfloat _ | Tvoid | Tptr _}, _) ->
      true
  | _ ->
      false


let is_object_argument (typ : Typ.t) =
  match typ.desc with
  | Tstruct _ ->
      (* an aggregate passed by value *)
      true
  | Tptr ({desc= Tstruct (CppClass _ | ObjcClass _ | ObjcProtocol _)}, _) ->
      (* an object receiver or reference *)
      true
  | _ ->
      false


let callee_has_cycle callee_desc = not (List.is_empty (back_edges callee_desc))

(** A captured callee's own calls must reach no captured body, directly or through a pointer, so
    that computing its summary can neither recurse nor depend on the order of analysis. *)
let callee_is_leaf callee_desc =
  Procdesc.fold_instrs callee_desc ~init:true ~f:(fun leaf _ (instr : Sil.instr) ->
      leaf
      &&
      match instr with
      | Call (_, Const (Cfun callee), _, _, _) ->
          (not (Procname.equal callee BuiltinDecl.__call_c_function_ptr))
          && (not (Procname.equal callee BuiltinDecl.__call_objc_block))
          && not
               (Option.exists (attributes callee) ~f:(fun {ProcAttributes.is_defined} ->
                    is_defined ) )
      | Call _ ->
          false
      | Load _ | Store _ | Prune _ | Metadata _ ->
          true )


let check_callee ctx callee =
  match Hashtbl.find ctx.callee_verdicts callee with
  | Some verdict ->
      verdict
  | None ->
      let caller = Procdesc.get_proc_name ctx.proc_desc in
      let verdict =
        match attributes callee with
        | Some {ProcAttributes.is_defined= true; formals; ret_type} -> (
            if
              not
                ( List.for_all formals ~f:(fun (_, typ, _) -> is_scalar_or_pointer_to_scalar typ)
                && is_scalar_or_pointer_to_scalar ret_type )
            then Error "captured callee with an aggregate signature"
            else
              match Procdesc.load callee with
              | None ->
                  Error "captured callee without a body"
              | Some callee_desc ->
                  if callee_has_cycle callee_desc then Error "cyclic captured callee"
                  else if (not (callee_is_leaf callee_desc)) || Procname.equal callee caller then
                    Error "captured callee is not a leaf"
                  else Ok true )
        | Some _ | None ->
            (* declared only: the ordinary model or unknown-call path; the protected frame is
               unreachable through any argument since it is never address-exposed *)
            Ok false
      in
      Hashtbl.set ctx.callee_verdicts ~key:callee ~data:verdict ;
      verdict


(** [Ok defined_callees] when every call of [node] has a supported effect frame *)
let check_calls ctx node =
  let caller = Procdesc.get_proc_name ctx.proc_desc in
  List.fold_result (instrs_of node) ~init:Procname.Set.empty ~f:(fun defined (instr : Sil.instr) ->
      match instr with
      | Call (_, Const (Cfun callee), args, _, flags) ->
          if flags.CallFlags.cf_virtual || flags.cf_interface || flags.cf_is_objc_block then
            Error "dynamic dispatch"
          else if BuiltinDecl.is_declared callee then Error "builtin call"
          else if not (Procname.is_c callee) then Error "method or non-C callee"
          else if Procname.equal callee caller then Error "recursive call"
          else if List.exists args ~f:(fun (_, typ) -> is_object_argument typ) then
            Error "aggregate or object argument"
          else
            Result.map (check_callee ctx callee) ~f:(fun is_defined ->
                if is_defined then Procname.Set.add callee defined else defined )
      | Call _ ->
          Error "indirect call"
      | Load _ | Store _ | Prune _ | Metadata _ ->
          Ok defined )


(** {2 Ranks, guards and tables (E2)} *)

type rank = {var: Pvar.t; start: int; increment: Node.t}

let rank_ikind_ok (ikind : Typ.ikind) =
  match ikind with
  | IChar | ISChar | IUChar | IBool ->
      false
  | IInt | IUInt | IShort | IUShort | ILong | IULong | ILongLong | IULongLong | I128 | IU128 ->
      true


(** the single backedge source must hold the only increment [i = i + 1] of a protected integer *)
let find_increment ctx source =
  let instrs = instrs_of source in
  let loads =
    List.filter_map instrs ~f:(fun (instr : Sil.instr) ->
        match instr with Load {id; e= Lvar pvar; typ} -> Some (id, pvar, typ) | _ -> None )
  in
  let increments =
    List.filter_map instrs ~f:(fun (instr : Sil.instr) ->
        match instr with
        | Store {e1= Lvar pvar; typ; e2} -> (
          match strip_cast e2 with
          | BinOp ((PlusA _ | PlusPI), Var id, one)
            when Option.equal Int.equal (int_const one) (Some 1) ->
              List.find_map loads ~f:(fun (id', pvar', load_typ) ->
                  Option.some_if (Ident.equal id id' && Pvar.equal pvar pvar') (pvar, typ, load_typ) )
          | _ ->
              None )
        | _ ->
            None )
  in
  match increments with
  | [(var, typ, load_typ)] -> (
      if not (is_protected_local ctx var) then refuse "rank not a protected local" ;
      match (Pvar.Map.find_opt var ctx.locals : Typ.t option) with
      | Some {desc= Tint ikind} when rank_ikind_ok ikind ->
          check_access ctx ~what:"rank" (Lvar var) load_typ ;
          check_access ctx ~what:"rank" (Lvar var) typ ;
          var
      | _ ->
          refuse "rank type" )
  | [] ->
      refuse "no unit increment on the backedge"
  | _ ->
      refuse "several increments on the backedge"


(** nodes dominating [node]'s single predecessor: the chain of single-predecessor nodes ending at
    it, nearest first, bounded *)
let dominating_chain ctx ~within pred =
  let rec walk acc n node =
    if n >= 64 || not (within node) then List.rev acc
    else
      match preds_of ctx node with
      | [p] ->
          walk (node :: acc) (n + 1) p
      | _ ->
          List.rev (node :: acc)
  in
  walk [] 0 pred


(** the last store to [Lvar var] along [chain] (nearest first) *)
let last_store_in_chain chain ~f =
  List.find_map chain ~f:(fun node -> List.find_map (List.rev (instrs_of node)) ~f)


let rank_start ctx chain var =
  match
    last_store_in_chain chain ~f:(fun (instr : Sil.instr) ->
        match instr with
        | Store {e1= Lvar pvar as e1; typ; e2} when Pvar.equal pvar var ->
            check_access ctx ~what:"rank" e1 typ ;
            Some e2
        | Store {e1} when Option.exists (access_root e1) ~f:(Pvar.equal var) ->
            (* a field or cell of the rank: a pointer to it cast to another type *)
            refuse "rank written through another type"
        | _ ->
            None )
  with
  | Some e2 -> (
    match int_const e2 with
    | Some start when start >= 0 && start <= max_literal ->
        start
    | _ ->
        refuse "unknown rank initialization" )
  | None ->
      refuse "rank initialization does not dominate the head"


type guard =
  | Below of int  (** exits once [rank >= bound] *)
  | Sentinel_at of {table: Pvar.t; field: Fieldname.t option}
      (** exits on a zero discriminator [table[rank].field] (the cell itself when [None]) *)

(** the exit at the head (or its single successor): a prune node leaving the loop whose condition
    tests this loop's rank *)
let find_guard ctx ~in_loop head rank_var =
  let exit_edge src =
    match List.partition_tf (Node.get_succs src) ~f:in_loop with
    | [_], [exit] ->
        Some (src, exit)
    | _ ->
        None
  in
  let src, exit =
    match exit_edge head with
    | Some edge ->
        edge
    | None -> (
      match Node.get_succs head with
      | [next] when in_loop next -> (
        match exit_edge next with Some edge -> edge | None -> refuse "no exit test at the head" )
      | _ ->
          refuse "no exit test at the head" )
  in
  let instrs = instrs_of src @ instrs_of exit in
  let def id =
    List.fold instrs ~init:None ~f:(fun found (instr : Sil.instr) ->
        match instr with
        | Load {id= id'; e; typ} when Ident.equal id id' ->
            Some (e, typ)
        | _ ->
            found )
  in
  let is_rank e =
    match strip_cast e with
    | Var id -> (
      match def id with
      | Some ((Lvar pvar as e), typ) when Pvar.equal pvar rank_var ->
          check_access ctx ~what:"rank" e typ ;
          true
      | _ ->
          false )
    | _ ->
        false
  in
  let cond =
    List.find_map (instrs_of exit) ~f:(fun (instr : Sil.instr) ->
        match instr with Prune (cond, _, _, _) -> Some cond | _ -> None )
  in
  let below op lhs rhs =
    match (op, int_const lhs, int_const rhs) with
    | Binop.Lt, None, Some k when is_rank lhs ->
        Some (Below k)
    | Binop.Le, None, Some k when is_rank lhs ->
        Some (Below (k + 1))
    | Binop.Ne, None, Some k when is_rank lhs ->
        Some (Below k)
    | Binop.Gt, Some k, None when is_rank rhs ->
        Some (Below k)
    | Binop.Ge, Some k, None when is_rank rhs ->
        Some (Below (k + 1))
    | _ ->
        None
  in
  let sentinel e =
    match strip_cast e with
    | Var id -> (
      match def id with
      | Some ((Lfield ({exp= Lindex (Lvar table, index)}, field, _) as e), typ) when is_rank index
        ->
          check_access ctx ~what:"discriminator" e typ ;
          Some (Sentinel_at {table; field= Some field})
      | Some ((Lindex (Lvar table, index) as e), typ) when is_rank index ->
          check_access ctx ~what:"discriminator" e typ ;
          Some (Sentinel_at {table; field= None})
      | _ ->
          None )
    | _ ->
        None
  in
  (* [exit] continues exactly when [cond] holds *)
  let guard =
    match Option.map cond ~f:strip_cast with
    | Some (UnOp (LNot, (BinOp (op, lhs, rhs) as e), _)) -> (
      match below op lhs rhs with Some _ as guard -> guard | None -> sentinel e )
    | Some (UnOp (LNot, e, _)) ->
        sentinel e
    | Some (BinOp (Eq, e, zero)) when Option.equal Int.equal (int_const zero) (Some 0) ->
        sentinel e
    | _ ->
        None
  in
  match guard with Some guard -> guard | None -> refuse "exit test is not bounded by the rank"


type slot = Nonzero | Zero | Unknown

let classify_slot (e : Exp.t) =
  match strip_cast e with
  | Const (Cstr _) | Lvar _ ->
      Nonzero
  | Const (Cint i) ->
      (* the frontend drops the width of a bit-field: [2] stored into a 1-bit field is 0, but an odd
         value is non-zero at every width *)
      if IntLit.iszero i then Zero else if Z.is_odd (IntLit.to_big_int i) then Nonzero else Unknown
  | _ ->
      Unknown


(* Distinct fields of a struct of scalars occupy disjoint storage, so writing one cannot change
   another; in a union they overlap. *)
let is_pod_record tenv (typ : Typ.t) =
  match typ.desc with
  | Tstruct (CStruct _ as name) | Tstruct (CppClass {is_union= false} as name) -> (
    match Tenv.lookup tenv name with
    | Some {fields; supers= []} ->
        List.for_all fields ~f:(fun ({typ} : Struct.field) ->
            match typ.desc with Tint _ | Tfloat _ | Tptr _ -> true | _ -> false )
    | _ ->
        false )
  | _ ->
      false


let table_layout ctx table =
  match (Pvar.Map.find_opt table ctx.locals : Typ.t option) with
  | Some {desc= Tarray {elt; length= Some length}} -> (
    match IntLit.to_int length with Some n -> (n, elt) | None -> refuse "table extent" )
  | _ ->
      refuse "table is not a fixed-extent local array"


let is_declared_field tenv (record : Typ.t) field =
  match record.desc with
  | Tstruct name -> (
    match Tenv.lookup tenv name with
    | Some {fields} ->
        List.exists fields ~f:(fun ({name} : Struct.field) -> Fieldname.equal name field)
    | None ->
        false )
  | _ ->
      false


let is_table_store table (e1 : Exp.t) = Option.exists (access_root e1) ~f:(Pvar.equal table)

type table_store =
  | Discriminator of Exp.t  (** the discriminator of [table[index]], or the cell itself *)
  | Payload  (** a declared field of the record other than its discriminator *)
  | Whole_record of Exp.t  (** the whole record [table[index]] *)
  | Whole_table

(** What a store rooted at the table writes. Distinct fields are taken to be disjoint because the
    heap is keyed by field name, which is true only of a field the record declares, accessed at its
    declared type: a store through a field of another type (a pointer to a cell cast to another
    record) or at a wider type may overwrite the discriminator, so it refuses, as does any address
    of another shape. *)
let classify_table_store ctx ~elt ~field (e1 : Exp.t) typ =
  check_access ctx ~what:"table" e1 typ ;
  match (field, e1) with
  | _, Lvar _ ->
      Whole_table
  | None, Lindex (Lvar _, index) ->
      Discriminator index
  | Some _, Lindex (Lvar _, index) ->
      Whole_record index
  | Some f, Lfield ({exp= Lindex (Lvar _, index)}, f', _) when is_declared_field ctx.tenv elt f' ->
      if Fieldname.equal f f' then Discriminator index else Payload
  | _ ->
      refuse "table written through a field of another type or an unrecognised address"


(** remaining body steps of a sentinel scan from [start] *)
let sentinel_steps ctx ~chain ~start table field =
  let length, elt = table_layout ctx table in
  ( match field with
  | Some f ->
      if not (is_pod_record ctx.tenv elt) then refuse "table record is not a POD record" ;
      if not (is_declared_field ctx.tenv elt f) then
        refuse "discriminator is not a field of the table's record"
  | None -> (
    match elt.desc with Tint _ | Tptr _ -> () | _ -> refuse "table cell is not a scalar" ) ) ;
  if not (is_protected_local ctx table) then refuse "table is address-exposed" ;
  let classify e1 typ = classify_table_store ctx ~elt ~field e1 typ in
  (* every initializer store is classified up front, so that one the scan below would skip still
     refuses *)
  List.iter chain ~f:(fun node ->
      List.iter (instrs_of node) ~f:(fun (instr : Sil.instr) ->
          match instr with
          | Store {e1; typ} when is_table_store table e1 ->
              ignore (classify e1 typ : table_store)
          | _ ->
              () ) ) ;
  let slot k =
    let at index value =
      match int_const index with
      | Some k' ->
          if Int.equal k k' then Some value else None
      | None ->
          Some Unknown
    in
    Option.value ~default:Unknown
      (last_store_in_chain chain ~f:(fun (instr : Sil.instr) ->
           match instr with
           | Store {e1; typ; e2} when is_table_store table e1 -> (
             match classify e1 typ with
             | Discriminator index ->
                 at index (classify_slot e2)
             | Whole_record index ->
                 (* its discriminator is not a known literal *)
                 at index Unknown
             | Whole_table ->
                 Some Unknown
             | Payload ->
                 None )
           | _ ->
               None ) )
  in
  let rec scan k =
    if k >= length then refuse "no sentinel within the table extent"
    else
      match slot k with
      | Zero ->
          if k > max_literal then refuse "sentinel slot %d out of range" k ;
          k - start
      | Nonzero ->
          scan (k + 1)
      | Unknown ->
          refuse "discriminator slot %d not literal-initialized before the head" k
  in
  if start >= length then refuse "rank starts outside the table" else scan start


(** {2 Protected frame (E3)} *)

(** stores in the component: to its ranks (only as checked), to local scalars/arrays/records at
    their declared types, or to a table's payload fields; never to the discriminator, a whole
    record, or through a pointer *)
let check_stores ctx ~nodes ~ranks ~(rank_stores : Sil.instr list) ~table =
  NodeSet.iter
    (fun node ->
      List.iter (instrs_of node) ~f:(fun (instr : Sil.instr) ->
          match instr with
          | Store {e1; typ} -> (
            match access_root e1 with
            | Some pvar when List.mem ranks pvar ~equal:Pvar.equal ->
                if not (List.mem rank_stores instr ~equal:phys_equal) then
                  refuse "rank written inside the component"
            | Some pvar when Option.exists table ~f:(fun (t, _) -> Pvar.equal t pvar) -> (
                let field = Option.bind table ~f:snd in
                let _, elt = table_layout ctx pvar in
                match classify_table_store ctx ~elt ~field e1 typ with
                | Payload ->
                    ()
                | Discriminator _ | Whole_record _ | Whole_table ->
                    refuse "discriminator or whole record written inside the component" )
            | Some pvar when is_local ctx pvar ->
                check_access ctx ~what:"local" e1 typ
            | _ ->
                refuse "store through a pointer or to non-local storage inside the component" )
          | _ ->
              () ) )
    nodes


(** the discriminator is written only by the initializer chain *)
let check_table_writes ctx ~chain table field =
  let in_chain node = List.exists chain ~f:(Node.equal node) in
  let _, elt = table_layout ctx table in
  Option.value (Pvar.Map.find_opt table ctx.stores_by_root) ~default:[]
  |> List.iter ~f:(fun (node, (instr : Sil.instr)) ->
      if not (in_chain node) then
        match instr with
        | Store {e1; typ} -> (
          match classify_table_store ctx ~elt ~field e1 typ with
          | Payload ->
              ()
          | Discriminator _ | Whole_record _ | Whole_table ->
              refuse "discriminator written outside its initializer" )
        | _ ->
            () )


(** {2 Components and regions} *)

type loop = {lhead: Node.t; lnodes: NodeSet.t; lsources: Node.t list}

let entered_only_through_head ctx {lhead; lnodes} =
  NodeSet.for_all
    (fun node ->
      Node.equal node lhead
      || List.for_all (preds_of ctx node) ~f:(fun pred -> NodeSet.mem pred lnodes) )
    lnodes


type simple =
  { rank: rank
  ; guard: guard
  ; steps: int
  ; chain: Node.t list
  ; rank_stores: Sil.instr list  (** the increment, and the init when inside an outer loop *) }

let certify_simple ctx ~within loop =
  if not (entered_only_through_head ctx loop) then refuse "irreducible loop entry" ;
  let source = match loop.lsources with [s] -> s | _ -> refuse "several backedges" in
  let var = find_increment ctx source in
  let in_loop node = NodeSet.mem node loop.lnodes in
  let pred =
    match List.filter (preds_of ctx loop.lhead) ~f:(fun p -> not (in_loop p)) with
    | [p] ->
        p
    | _ ->
        refuse "several entries into the head"
  in
  let chain = dominating_chain ctx ~within pred in
  let start = rank_start ctx chain var in
  let increment_store =
    List.find_exn
      (List.rev (instrs_of source))
      ~f:(fun (instr : Sil.instr) ->
        match instr with Store {e1= Lvar pvar} -> Pvar.equal pvar var | _ -> false )
  in
  let init_store =
    last_store_in_chain chain ~f:(fun (instr : Sil.instr) ->
        match instr with Store {e1= Lvar pvar} when Pvar.equal pvar var -> Some instr | _ -> None )
  in
  let guard = find_guard ctx ~in_loop loop.lhead var in
  let steps =
    match guard with
    | Below bound ->
        if bound < start || bound > max_literal then refuse "bound %d out of range" bound ;
        bound - start
    | Sentinel_at {table; field} ->
        check_table_writes ctx ~chain table field ;
        sentinel_steps ctx ~chain ~start table field
  in
  { rank= {var; start; increment= source}
  ; guard
  ; steps
  ; chain
  ; rank_stores= increment_store :: Option.to_list init_store }


let instr_count nodes = NodeSet.fold (fun node n -> n + Instrs.count (Node.get_instrs node)) nodes 0

(** the component's postlude: nodes reached from its exits without entering another cycle or an
    unsupported call *)
let postlude ctx lnodes =
  let rec bfs region defined = function
    | [] ->
        (region, defined)
    | node :: rest -> (
        if NodeSet.mem node region || NodeSet.mem node ctx.all_loop_nodes then
          bfs region defined rest
        else
          match check_calls ctx node with
          | Ok callees ->
              bfs (NodeSet.add node region) (Procname.Set.union callees defined) (succs node @ rest)
          | Error reason ->
              if Config.pulse_test_observability then
                L.progress "[loop-certificate] postlude stops before node %a: %s@." Node.pp_id
                  (Node.get_id node) reason ;
              bfs region defined rest )
  in
  let exits =
    NodeSet.fold
      (fun node acc -> List.filter (succs node) ~f:(fun succ -> not (NodeSet.mem succ lnodes)) @ acc)
      lnodes []
  in
  let region, defined = bfs lnodes Procname.Set.empty exits in
  (NodeSet.diff region lnodes, defined)


let certify_component ctx ~heads_inside outer =
  let within _ = true in
  let form, backedges, loops_of_component, ranks, rank_stores, table =
    match heads_inside with
    | [] ->
        let simple = certify_simple ctx ~within outer in
        let form, table =
          match simple.guard with
          | Below _ ->
              (Counted, None)
          | Sentinel_at {table; field} ->
              (Sentinel, Some (table, field))
        in
        (form, simple.steps, [outer], [simple.rank.var], simple.rank_stores, table)
    | [inner] ->
        let simple_outer = certify_simple ctx ~within outer in
        let simple_inner =
          certify_simple ctx ~within:(fun node -> NodeSet.mem node outer.lnodes) inner
        in
        ( match (simple_outer.guard, simple_inner.guard) with
        | Below _, Below _ ->
            ()
        | _ ->
            refuse "nested component is not counted" ) ;
        if Pvar.equal simple_outer.rank.var simple_inner.rank.var then refuse "shared rank" ;
        if not (List.exists simple_inner.chain ~f:(fun node -> NodeSet.mem node outer.lnodes)) then
          refuse "inner rank not reset by the outer body" ;
        ( NestedCounted
        , (simple_outer.steps * simple_inner.steps) + simple_outer.steps
        , [outer; inner]
        , [simple_outer.rank.var; simple_inner.rank.var]
        , simple_outer.rank_stores @ simple_inner.rank_stores
        , None )
    | _ ->
        refuse "more than one nested loop"
  in
  if backedges > traversal_limit then
    refuse "%d backedges exceed the traversal ceiling %d" backedges traversal_limit ;
  check_stores ctx ~nodes:outer.lnodes ~ranks ~rank_stores ~table ;
  let defined =
    NodeSet.fold
      (fun node defined ->
        match check_calls ctx node with
        | Ok callees ->
            Procname.Set.union callees defined
        | Error reason ->
            refuse "%s at node %a" reason Node.pp_id (Node.get_id node) )
      outer.lnodes Procname.Set.empty
  in
  let post, post_defined = postlude ctx outer.lnodes in
  let to_ids nodes =
    NodeSet.fold (fun node ids -> IdSet.add (Node.get_id node) ids) nodes IdSet.empty
  in
  let weight =
    (* at most [states_per_traversal] states per node and backedge count, each forking at most
       once more inside a node *)
    2 * states_per_traversal * (backedges + 1) * (instr_count outer.lnodes + instr_count post)
  in
  let backedge_sources =
    List.fold loops_of_component ~init:IdMap.empty ~f:(fun acc {lhead; lsources} ->
        List.fold lsources ~init:acc ~f:(fun acc source ->
            IdMap.add (Node.get_id source) (Node.get_id lhead) acc ) )
  in
  { head= Node.get_id outer.lhead
  ; heads= IdSet.of_list (List.map loops_of_component ~f:(fun {lhead} -> Node.get_id lhead))
  ; backedge_sources
  ; region= IdSet.union (to_ids outer.lnodes) (to_ids post)
  ; form
  ; backedges
  ; defined_callees= Procname.Set.union defined post_defined
  ; weight }


(** cheap pre-filter: a store [x = x + 1] of a local; procedures without one have no candidate *)
let has_unit_increment proc_desc =
  Procdesc.fold_instrs proc_desc ~init:false ~f:(fun found _ (instr : Sil.instr) ->
      found
      ||
      match instr with
      | Store {e1= Lvar pvar; e2} -> (
        match strip_cast e2 with
        | BinOp ((PlusA _ | PlusPI), Var _, one) ->
            Option.equal Int.equal (int_const one) (Some 1) && not (Pvar.is_global pvar)
        | _ ->
            false )
      | _ ->
          false )


let stores_by_root proc_desc =
  Procdesc.fold_instrs proc_desc ~init:Pvar.Map.empty ~f:(fun acc node (instr : Sil.instr) ->
      match instr with
      | Store {e1} -> (
        match access_root e1 with
        | Some pvar ->
            Pvar.Map.update pvar
              (fun stores -> Some ((node, instr) :: Option.value stores ~default:[]))
              acc
        | None ->
            acc )
      | _ ->
          acc )


let loops_of ctx =
  let by_head =
    List.fold (back_edges ctx.proc_desc) ~init:Procdesc.NodeMap.empty ~f:(fun acc (source, head) ->
        Procdesc.NodeMap.update head
          (fun sources -> Some (source :: Option.value sources ~default:[]))
          acc )
  in
  Procdesc.NodeMap.fold
    (fun lhead lsources acc ->
      (* the natural loop: everything that reaches a backedge source without crossing the head *)
      let rec up lnodes = function
        | [] ->
            lnodes
        | node :: rest when NodeSet.mem node lnodes ->
            up lnodes rest
        | node :: rest ->
            up (NodeSet.add node lnodes) (preds_of ctx node @ rest)
      in
      {lhead; lnodes= up (NodeSet.singleton lhead) lsources; lsources} :: acc )
    by_head []


let compute_uncached tenv proc_desc =
  let pname = Procdesc.get_proc_name proc_desc in
  let ctx =
    { proc_desc
    ; tenv
    ; locals=
        List.fold (Procdesc.get_locals proc_desc) ~init:Pvar.Map.empty
          ~f:(fun acc {ProcAttributes.name; typ} -> Pvar.Map.add (Pvar.mk name pname) typ acc )
    ; exposed= exposed_vars proc_desc
    ; preds= predecessors proc_desc
    ; all_loop_nodes= NodeSet.empty
    ; stores_by_root= stores_by_root proc_desc
    ; callee_verdicts= Hashtbl.Poly.create () }
  in
  let loops = loops_of ctx in
  let ctx =
    { ctx with
      all_loop_nodes=
        List.fold loops ~init:NodeSet.empty ~f:(fun acc l -> NodeSet.union acc l.lnodes) }
  in
  (* the loops whose head lies in each loop, in one pass over the loop bodies *)
  let by_head =
    List.fold loops ~init:Procdesc.NodeMap.empty ~f:(fun acc l ->
        Procdesc.NodeMap.add l.lhead l acc )
  in
  let inner_loops l =
    NodeSet.fold
      (fun node acc ->
        if Node.equal node l.lhead then acc
        else
          match Procdesc.NodeMap.find_opt node by_head with
          | Some inner ->
              inner :: acc
          | None ->
              acc )
      l.lnodes []
  in
  let nested =
    List.fold loops ~init:NodeSet.empty ~f:(fun acc l ->
        List.fold (inner_loops l) ~init:acc ~f:(fun acc inner -> NodeSet.add inner.lhead acc) )
  in
  let outermost = List.filter loops ~f:(fun l -> not (NodeSet.mem l.lhead nested)) in
  let components =
    List.filter_map outermost ~f:(fun loop ->
        match certify_component ctx ~heads_inside:(inner_loops loop) loop with
        | component ->
            if Config.pulse_test_observability then
              L.progress "[loop-certificate] %a eligible %a@." Procname.pp pname pp_component
                component ;
            Some component
        | exception Refuse reason ->
            if Config.pulse_test_observability then
              L.progress "[loop-certificate] %a refused head=%a: %s@." Procname.pp pname Node.pp_id
                (Node.get_id loop.lhead) reason ;
            None )
  in
  let by_node =
    List.fold components ~init:IdMap.empty ~f:(fun acc component ->
        let acc = IdSet.fold (fun head acc -> IdMap.add head component acc) component.heads acc in
        IdMap.fold
          (fun source _ acc -> IdMap.add source component acc)
          component.backedge_sources acc )
  in
  {components; by_node}


(* One descriptor per captured procedure for the whole analysis: the CFG it is computed from does
   not change, and a procedure is analysed once per specialization. *)
let cache = DLS.new_key (fun () -> Procname.Hash.create 128)

(** cheap pre-filter, a single pass over the instructions: C, C++ or Objective-C code with an
    increment [x = x + 1] of a local *)
let is_candidate proc_desc =
  let pname = Procdesc.get_proc_name proc_desc in
  Procname.is_clang pname
  && ( has_unit_increment proc_desc
     ||
     ( if Config.pulse_test_observability && not (List.is_empty (back_edges proc_desc)) then
         L.progress "[loop-certificate] %a refused: no unit increment of a local@." Procname.pp
           pname ;
       false ) )


(** the certificate of a candidate procedure; computed once per procedure, and only for one whose
    ordinary analysis did discard a state at a loop head *)
let compute tenv proc_desc : t =
  let pname = Procdesc.get_proc_name proc_desc in
  let cache = DLS.get cache in
  match Procname.Hash.find_opt cache pname with
  | Some t ->
      t
  | None ->
      let t = compute_uncached tenv proc_desc in
      Procname.Hash.replace cache pname t ;
      t
