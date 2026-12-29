(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging
open PulseBasicInterface
open PulseDomainInterface

let epoch_field = PulseOperations.ModeledField.container_keys_epoch

let backing_array_field = PulseOperations.ModeledField.backing_array

(* Models and unknown calls cannot reach the non-disjunctive state, so they record a change of keys
   here, and [collect_keys_changed] turns it into the [changes_keys] flag of the call, and into
   [changes_hidden_keys] when the change is of a container that a global reaches, which the callers
   need not see. The values are saved and restored around the analyses of callees on demand. *)
let keys_changed = AnalysisGlobalState.make_dls ~init:(fun () -> false)

let hidden_keys_changed = AnalysisGlobalState.make_dls ~init:(fun () -> false)

let note_keys_changed ?(hidden = false) () =
  DLS.set keys_changed true ;
  if hidden then DLS.set hidden_keys_changed true


let collect_keys_changed f =
  let saved = DLS.get keys_changed in
  let saved_hidden = DLS.get hidden_keys_changed in
  let restore () =
    DLS.set keys_changed saved ;
    DLS.set hidden_keys_changed saved_hidden
  in
  DLS.set keys_changed false ;
  DLS.set hidden_keys_changed false ;
  let result = try f () with exn -> IExn.reraise_after exn ~f:restore in
  let changed = DLS.get keys_changed in
  let hidden = DLS.get hidden_keys_changed in
  restore () ;
  (result, changed, hidden)


(* Whether a state of the procedure may hold an epoch: the models that read or write one and the
   summaries of the callees that held one say so. Until then there is nothing to renew, so neither
   the join points nor the heap need to be looked at. *)
let epochs_seen = AnalysisGlobalState.make_dls ~init:(fun () -> false)

let note_epochs_seen () = DLS.set epochs_seen true

let has_seen_epochs () = DLS.get epochs_seen

let is_local_storage astate addr =
  Stack.exists
    (fun var value ->
      Var.is_pvar var
      && (not (Var.is_global var))
      && AbstractValue.equal (ValueOrigin.value value) addr )
    astate


let renew_cell path location hist cell astate =
  Memory.add_edge path cell Dereference (AbstractValue.mk_fresh (), hist) location astate


let renew_in path location hist addrs astate =
  AbstractValue.Set.fold
    (fun addr astate ->
      match Memory.find_edge_opt addr (FieldAccess epoch_field) astate with
      | Some cell ->
          renew_cell path location hist cell astate
      | None ->
          astate )
    addrs astate


let post_heap astate = (astate.AbductiveDomain.post :> BaseDomain.t).heap

let has_materialised_epoch astate =
  UnsafeMemory.exists
    (fun _ edges -> Option.is_some (UnsafeMemory.Edges.find_opt (FieldAccess epoch_field) edges))
    (post_heap astate)


let global_roots astate =
  Stack.fold
    (fun var value roots -> if Var.is_global var then ValueOrigin.value value :: roots else roots)
    astate []


(** the addresses given to opaque code, which may have kept them: those marked by [mark_escaped],
    here or in a callee, and those Pulse marks with an [UnknownEffect] *)
let escaped_roots astate =
  UnsafeAttributes.fold
    (fun addr attrs roots ->
      if
        Attributes.is_escaped_to_opaque attrs
        || Option.is_some (Attributes.get_unknown_effect attrs)
      then addr :: roots
      else roots )
    (astate.AbductiveDomain.post :> BaseDomain.t).attrs []


(** what opaque code reaches without being given it *)
let opaque_roots astate = global_roots astate @ escaped_roots astate

let is_container astate addr =
  Option.is_some (Memory.find_edge_opt addr (FieldAccess backing_array_field) astate)


(** the containers of the post whose epoch is materialised, with the cell of the epoch *)
let containers_with_epoch astate =
  UnsafeMemory.fold
    (fun container edges acc ->
      match UnsafeMemory.Edges.find_opt (FieldAccess backing_array_field) edges with
      | Some (field_cell, _) -> (
          let epoch_cell =
            let open IOption.Let_syntax in
            let* arr, _ = Memory.find_edge_opt field_cell Dereference astate in
            Memory.find_edge_opt arr (FieldAccess epoch_field) astate
          in
          match epoch_cell with Some cell -> (container, cell) :: acc | None -> acc )
      | None ->
          acc )
    (post_heap astate) []


(** Only the path condition can prove two containers distinct: the separation of the heap makes any
    two cells of the pre distinct, which two formals that alias are not. The test [&a == &b] of the
    program is in the path condition. *)
let provably_distinct astate c1 c2 =
  AbductiveDomain.cannot_be_equal_by_local_storage astate c1 c2
  || Formula.prune_binop ~negated:false Eq (AbstractValueOperand c1) (AbstractValueOperand c2)
       astate.AbductiveDomain.path_condition
     |> SatUnsat.sat |> Option.is_none


let renew_aliases path location hist ~changed astate =
  List.fold (containers_with_epoch astate) ~init:astate ~f:(fun astate (container, cell) ->
      if
        List.exists changed ~f:(fun changed ->
            (not (AbstractValue.equal changed container))
            && not (provably_distinct astate container changed) )
      then renew_cell path location hist cell astate
      else astate )


(** renew the epochs reachable from [roots], and those of the containers that may alias one of the
    containers reached *)
let renew_from_roots path location hist roots astate =
  let reachable =
    AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq roots) astate `Post
  in
  let astate = renew_in path location hist reachable astate in
  let changed = AbstractValue.Set.filter (is_container astate) reachable in
  renew_aliases path location hist ~changed:(AbstractValue.Set.elements changed) astate


let renew_reachable path location hist ~roots astate =
  if has_seen_epochs () && has_materialised_epoch astate then
    renew_from_roots path location hist (roots @ opaque_roots astate) astate
  else astate


let renew_all path location hist astate =
  UnsafeMemory.fold
    (fun _ edges cells ->
      match UnsafeMemory.Edges.find_opt (FieldAccess epoch_field) edges with
      | Some cell ->
          cell :: cells
      | None ->
          cells )
    (post_heap astate) []
  |> List.fold ~init:astate ~f:(fun astate cell -> renew_cell path location hist cell astate)


(** renew the epochs of the containers that are not variables of the procedure: what a formal or a
    global, seen or not, can designate *)
let renew_non_local path location hist astate =
  if has_seen_epochs () then
    List.fold (containers_with_epoch astate) ~init:astate ~f:(fun astate (container, cell) ->
        if is_local_storage astate container then astate
        else renew_cell path location hist cell astate )
  else astate


(** whether a global reaches one of [addrs] *)
let reached_by_globals astate addrs =
  match global_roots astate with
  | [] ->
      false
  | globals ->
      let repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
      let reached =
        AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq globals) astate `Post
        |> AbstractValue.Set.map repr
      in
      List.exists addrs ~f:(fun addr -> AbstractValue.Set.mem (repr addr) reached)


(** Whether the callers of the procedure can name the object at [addr]: one they gave it, reachable
    from a formal (including [this]) in the pre or the post, or one embedded in a variable of the
    procedure, which they cannot see but which dies with it. An object that an opaque getter
    returned or the procedure allocated is not anchored. *)
let is_anchored astate addr =
  let repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
  let addr = repr addr in
  let same v = AbstractValue.equal (repr v) addr in
  let rec embedded depth v =
    same v
    || depth < 8
       && Memory.fold_edges v astate ~init:false ~f:(fun found (access, (dest, _)) ->
           found
           ||
           match (access : Access.t) with
           | FieldAccess _ | ArrayAccess _ ->
               embedded (depth + 1) dest
           | _ ->
               false )
  in
  Stack.exists
    (fun var value ->
      Var.is_pvar var && (not (Var.is_global var)) && embedded 0 (ValueOrigin.value value) )
    astate
  ||
  let formals =
    Stack.fold ~pre_or_post:`Pre
      (fun var value roots -> if Var.is_global var then roots else ValueOrigin.value value :: roots)
      astate []
  in
  let reaches pre_or_post =
    AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq formals) astate pre_or_post
    |> AbstractValue.Set.exists same
  in
  reaches `Pre || reaches `Post


(** whether the callers may know the object at [addr] under another name without seeing the change:
    a global reaches it, or nothing they gave the procedure does *)
let is_hidden astate addr = reached_by_globals astate [addr] || not (is_anchored astate addr)

(** A change of the keys of [container]: the callers see it unless the container is a variable of
    the procedure, and it is hidden from them when they need not have seen the container, such as
    one that a global or an opaque getter gives. *)
let note_change_of astate container =
  if not (is_local_storage astate container) then
    note_keys_changed ~hidden:(is_hidden astate container) ()


(** {2 Types} *)

let strip_template_args name = String.lsplit2 name ~on:'<' |> Option.value_map ~f:fst ~default:name

let is_std_qualified name =
  match List.rev (QualifiedCppName.to_rev_list name) with "std" :: _ -> true | _ -> false


let is_std_class_among names (name : Typ.Name.t) =
  match name with
  | CppClass {name} -> (
      is_std_qualified name
      &&
      match QualifiedCppName.extract_last name with
      | Some (last, _) ->
          List.mem names (strip_template_args last) ~equal:String.equal
      | None ->
          false )
  | _ ->
      false


let is_associative_name =
  is_std_class_among
    [ "map"
    ; "multimap"
    ; "set"
    ; "multiset"
    ; "unordered_map"
    ; "unordered_multimap"
    ; "unordered_set"
    ; "unordered_multiset" ]


let is_scalar (typ : Typ.t) = match typ.desc with Tint _ | Tfloat _ | Tptr _ -> true | _ -> false

(** the function objects of the standard library that change nothing: [std::identity] and
    [std::owner_less], and the others when every type they are instantiated with is a scalar, as on
    a class type they call the operators of the class, and the transparent ones ([std::less<>])
    those of whatever they are given *)
let is_pure_std_function_object (name : Typ.Name.t) =
  is_std_class_among ["identity"; "owner_less"] name
  || is_std_class_among
       [ "less"
       ; "greater"
       ; "less_equal"
       ; "greater_equal"
       ; "equal_to"
       ; "not_equal_to"
       ; "hash"
       ; "plus"
       ; "minus"
       ; "multiplies"
       ; "divides"
       ; "modulus"
       ; "negate"
       ; "logical_and"
       ; "logical_or"
       ; "logical_not"
       ; "bit_and"
       ; "bit_or"
       ; "bit_xor"
       ; "bit_not" ]
       name
     &&
     match name with
     | CppClass {template_spec_info= Template {args}} ->
         (not (List.is_empty args))
         && List.for_all args ~f:(function Typ.TType typ -> is_scalar typ | _ -> true)
     | _ ->
         false


(** the functions of the standard library that only return a reference to what they are given; not
    methods, such as [std::future::get], which may run a deferred task *)
let is_std_identity pname =
  (match (pname : Procname.t) with ObjC_Cpp _ -> false | _ -> true)
  && List.mem
       [ "move"
       ; "forward"
       ; "move_if_noexcept"
       ; "addressof"
       ; "as_const"
       ; "launder"
       ; "declval"
       ; "ref"
       ; "cref"
       ; "get" ]
       (Procname.get_method pname) ~equal:String.equal


(** the builtins, except those that call code of the program *)
let is_plain_builtin pname =
  BuiltinDecl.is_declared pname
  && not
       (List.mem ~equal:Procname.equal
          [ BuiltinDecl.__call_c_function_ptr
          ; BuiltinDecl.__call_objc_block
          ; BuiltinDecl.__infer_ptr_to_member_call
          ; BuiltinDecl.dispatch_sync ]
          pname )


let is_pointer_to_mutable_associative (typ : Typ.t) =
  match typ.desc with
  | Tptr ({desc= Tstruct name; quals}, _) ->
      (not (Typ.is_const quals)) && is_associative_name name
  | _ ->
      false


let is_pointer (typ : Typ.t) = match typ.desc with Tptr _ -> true | _ -> false

(* the answers of [may_reach_container] for the classes the procedure asked about *)
let reach_cache = AnalysisGlobalState.make_dls ~init:(fun () -> Typ.Name.Hash.create 8)

(* whether the procedure comes from a C++ translation unit, where a pointer to [void] may designate a
   container *)
let in_cpp_dls = DLS.new_key (fun () -> false)

let () =
  if Config.is_checker_enabled Pulse then
    AnalysisGlobalState.register_dls_with_proc_desc_and_tenv in_cpp_dls ~init:(fun proc_desc _ ->
        let source = (Procdesc.get_attributes proc_desc).ProcAttributes.translation_unit in
        let extension = SourceFile.to_string source |> Filename.split_extension |> snd in
        not (Option.exists extension ~f:(List.mem ["c"; "i"; "m"] ~equal:String.equal)) )


let in_cpp () = Language.curr_language_is Clang && DLS.get in_cpp_dls

(** whether a value of this type may reach a standard associative container, through the fields of
    the classes it points to: a C++ class that the type environment does not have may, and so does a
    pointer to [void] in C++ code *)
let may_reach_container tenv (typ : Typ.t) =
  let visited = Typ.Name.Hash.create 8 in
  let rec of_typ depth (typ : Typ.t) =
    match typ.desc with
    | Tptr (typ, _) | Tarray {elt= typ} ->
        of_typ depth typ
    | Tstruct name ->
        of_struct depth name
    | Tvoid | TVar _ ->
        DLS.get in_cpp_dls
    | Tint _ | Tfloat _ | Tfun _ ->
        false
  and of_struct depth name =
    if is_associative_name name then true
    else if Typ.Name.Hash.mem visited name then false
    else if depth > 4 then true
    else (
      Typ.Name.Hash.add visited name () ;
      match Tenv.lookup tenv name with
      | None ->
          Typ.Name.is_class name && not (Typ.Name.is_objc_class name)
      | Some {fields; supers} ->
          List.exists fields ~f:(fun (field : Struct.field) -> of_typ (depth + 1) field.typ)
          || List.exists supers ~f:(of_struct (depth + 1)) )
  in
  match typ.desc with
  | Tptr ({desc= Tstruct name}, _) -> (
      let cache = DLS.get reach_cache in
      match Typ.Name.Hash.find_opt cache name with
      | Some answer ->
          answer
      | None ->
          let answer = of_typ 0 typ in
          Typ.Name.Hash.replace cache name answer ;
          answer )
  | _ ->
      of_typ 0 typ


let pointer_actuals astate actuals =
  List.filter_map actuals ~f:(fun ((value, _), (typ : Typ.t)) ->
      match typ.desc with
      | Tptr (pointee, _) when not (PulseArithmetic.is_known_zero astate value) ->
          Some (value, typ, pointee)
      | _ ->
          None )


(** Whether a change that opaque code, or a callee, makes through [actuals] is hidden from the
    callers: one of the pointer arguments that may reach a container is not anchored, or a global
    reaches it (see [is_hidden]). *)
let change_through_is_hidden tenv astate actuals =
  List.exists (pointer_actuals astate actuals) ~f:(fun (value, typ, _) ->
      may_reach_container tenv typ && is_hidden astate value )


(** a callee changed the keys of containers that its arguments reach *)
let note_callee_change tenv astate ~actuals =
  note_keys_changed ~hidden:(change_through_is_hidden tenv astate actuals) ()


(** The addresses that opaque code may keep from the pointer arguments of a call, computed before
    the call havocs what they reach, as the havoc replaces the edges that lead to them: the objects
    of a container type reached through declared fields, materialised or not, everything that an
    edge no declared field names (type erasure, such as the closure of a [std::function]) or storage
    of no known type leads to, and the containers already materialised. An argument whose type may
    reach a container is kept too, for what it reaches later. *)
let escape_targets tenv actuals astate =
  let reachable value = AbductiveDomain.reachable_addresses_from (Seq.return value) astate `Post in
  let marked = ref AbstractValue.Set.empty in
  let mark value = marked := AbstractValue.Set.add value !marked in
  let mark_reachable value = marked := AbstractValue.Set.union (reachable value) !marked in
  let visited = ref AbstractValue.Set.empty in
  let rec walk depth addr (typ : Typ.t) =
    if depth > 8 then mark_reachable addr
    else
      match typ.desc with
      | Tstruct name when is_associative_name name ->
          mark addr
      | Tstruct _ when AbstractValue.Set.mem addr !visited ->
          ()
      | Tstruct name -> (
          visited := AbstractValue.Set.add addr !visited ;
          match Tenv.lookup tenv name with
          | None ->
              mark_reachable addr
          | Some _ ->
              Memory.fold_edges addr astate ~init:() ~f:(fun () (access, (dest, _)) ->
                  match (access : Access.t) with
                  | FieldAccess field -> (
                    match Tenv.resolve_field_info tenv name field with
                    | Some {typ= field_typ} ->
                        walk (depth + 1) dest field_typ
                    | None ->
                        mark_reachable dest )
                  | _ ->
                      mark_reachable dest ) )
      | Tptr (pointee, _) ->
          Memory.find_edge_opt addr Dereference astate
          |> Option.iter ~f:(fun (value, _) -> walk (depth + 1) value pointee)
      | Tvoid | TVar _ | Tarray _ ->
          mark_reachable addr
      | Tint _ | Tfloat _ | Tfun _ ->
          ()
  in
  List.iter (pointer_actuals astate actuals) ~f:(fun (value, typ, pointee) ->
      if may_reach_container tenv typ then mark value ;
      walk 0 value pointee ;
      AbstractValue.Set.iter
        (fun addr -> if is_container astate addr then mark addr)
        (reachable value) ) ;
  !marked


(** mark the addresses that [escape_targets] gave, after the call *)
let mark_escaped escaped astate =
  AbstractValue.Set.fold
    (fun addr astate -> AddressAttributes.add_one addr EscapedToOpaque astate)
    escaped astate


(** An opaque call, or one whose callee may be another method than the one analysed: the keys of
    every container that its arguments, the globals or what escaped before reach may change, so
    their epochs are renewed. Also returns what the call may keep, to mark after it with
    [mark_escaped], and whether the change is hidden from the callers. *)
let opaque_call tenv path location hist actuals astate =
  let hidden = change_through_is_hidden tenv astate actuals in
  let escaped = escape_targets tenv actuals astate in
  let astate =
    renew_reachable path location hist
      ~roots:(List.map actuals ~f:(fun ((value, _), _) -> value))
      astate
  in
  (astate, escaped, hidden)


(** the call operators of an argument that the callee can call, inherited ones included:
    [`Calls ops] for an object of a class that has some, [`Unresolved] for a function pointer,
    [`Pure] for a function object of the standard library that changes nothing *)
let callable tenv (typ : Typ.t) =
  let rec operators depth name =
    match Tenv.lookup tenv name with
    | Some {Struct.methods; supers} ->
        let own =
          List.filter_map methods ~f:(fun {Struct.name= pname} ->
              Option.some_if (String.equal (Procname.get_method pname) "operator()") pname )
        in
        if (not (List.is_empty own)) || depth > 4 then own
        else List.concat_map supers ~f:(operators (depth + 1))
    | None ->
        []
  in
  match typ.desc with
  | Tptr ({desc= Tfun _}, _) ->
      `Unresolved
  | Tptr ({desc= Tstruct name}, _) when is_pure_std_function_object name ->
      `Pure
  | Tptr ({desc= Tstruct name}, _) -> (
    match operators 0 name with [] -> `NotCallable | ops -> `Calls ops )
  | _ ->
      `NotCallable


(** {2 Renewal at the join points of the changes}

    The epoch of a container is an SSA variable whose definitions are the calls that may change its
    keys. Where definitions from different paths meet, an SSA phi would merge them into a new value,
    so the epoch is renewed at the iterated join points of the definitions (the nodes where the
    dominance of a definition ends, closed under the same step), on every disjunct that enters the
    node. A join point that a definition dominates needs no renewal. The placement is static: at a
    node visited again, the interpreter executes only the new disjuncts, so a renewal decided from
    the joined states would never renew the disjuncts that skipped a loop.

    The definitions are found syntactically, as the access expressions that the calls name. Such an
    expression can read a location that holds another value at the join, or none there, such as a
    pointer assigned in the loop: a read of a location is replaced by the values that the
    assignments of the procedure store there, a superset of its reaching definitions, and a location
    other than a local keeps its value at the join too. A container that a changing call names
    through no such expression, such as one returned by another call, or through a location that the
    procedure can write without naming it (a variable whose address goes elsewhere, a field that
    another assignment or a call may write), makes the phi renew every epoch, and so does an
    expression that names no value at the join, except a local container that does not exist there.
    A callee that changes the keys of a container that a global reaches renews every container not
    local to the procedure. *)

(** an access expression, resolved through the loads of the node *)
type access_expr = Addr of Pvar.t | Deref of access_expr | Field of access_expr * Fieldname.t
[@@deriving compare, equal]

let rec pp_access_expr fmt = function
  | Addr pvar ->
      F.fprintf fmt "&%a" Pvar.pp_value pvar
  | Deref expr ->
      F.fprintf fmt "*(%a)" pp_access_expr expr
  | Field (expr, field) ->
      F.fprintf fmt "%a.%a" pp_access_expr expr Fieldname.pp field


module AccessExpr = struct
  type t = access_expr [@@deriving compare]

  let pp = pp_access_expr
end

module AccessExprSet = PrettyPrintable.MakePPSet (AccessExpr)
module AccessExprMap = PrettyPrintable.MakePPMap (AccessExpr)

type target =
  | Container of access_expr  (** the container that the expression designates *)
  | Reach of access_expr  (** the containers that the value of the expression reaches *)
  | Opaque  (** the containers that opaque code reaches without being given them *)
  | NonLocal  (** every container that is not a variable of the procedure *)
  | All
[@@deriving compare, equal]

let pp_target fmt = function
  | Container expr ->
      pp_access_expr fmt expr
  | Reach expr ->
      F.fprintf fmt "reach(%a)" pp_access_expr expr
  | Opaque ->
      F.pp_print_string fmt "<opaque>"
  | NonLocal ->
      F.pp_print_string fmt "<non-local>"
  | All ->
      F.pp_print_string fmt "<all>"


let rec access_expr_of_exp ids (e : Exp.t) =
  match e with
  | Lvar pvar ->
      Some (Addr pvar)
  | Var id ->
      Ident.Map.find_opt id ids
  | Lfield ({exp}, field, _) ->
      Option.map (access_expr_of_exp ids exp) ~f:(fun expr -> Field (expr, field))
  | Cast (_, e) ->
      access_expr_of_exp ids e
  | _ ->
      None


let rec root_pvar = function Addr pvar -> pvar | Deref expr | Field (expr, _) -> root_pvar expr

(** the variable whose storage the expression designates, with no dereference *)
let rec storage_root = function
  | Addr pvar ->
      Some pvar
  | Field (expr, _) ->
      storage_root expr
  | Deref _ ->
      None


(** the addresses that the address [location] is computed from, [location] included: a call given
    one of them can write [location] *)
let rec address_prefixes location =
  location
  :: (match location with Addr _ -> [] | Field (inner, _) | Deref inner -> address_prefixes inner)


(** whether two locations outside the variables of the procedure may be the same: a field is only
    the same field of another object, and what a pointer designates may be anything *)
let may_alias location other =
  match (location, other) with
  | Field (_, field), Field (_, other_field) ->
      Fieldname.equal field other_field
  | Addr pvar, Addr other_pvar ->
      Pvar.equal pvar other_pvar
  | Field _, Addr _ | Addr _, Field _ ->
      false
  | Deref _, _ | _, Deref _ ->
      true


let read_only_methods =
  [ "find"
  ; "contains"
  ; "count"
  ; "begin"
  ; "end"
  ; "cbegin"
  ; "cend"
  ; "rbegin"
  ; "rend"
  ; "crbegin"
  ; "crend"
  ; "size"
  ; "empty"
  ; "max_size"
  ; "lower_bound"
  ; "upper_bound"
  ; "equal_range"
  ; "at"
  ; "key_comp"
  ; "value_comp"
  ; "hash_function"
  ; "key_eq"
  ; "get_allocator"
  ; "bucket_count"
  ; "max_bucket_count"
  ; "bucket_size"
  ; "bucket"
  ; "load_factor"
  ; "max_load_factor"
  ; "rehash"
  ; "reserve" ]


(** the containers whose keys the call may change: for a method of a standard associative container
    that is not read-only, constructors included, its receiver and the containers it takes by
    non-const reference; for another library function with a summary, and for any other callee, what
    its summary says, or, with no summary, what opaque code reaches and what its pointer arguments
    that may reach a container reach, and every container not local to the procedure when a change
    is of a container a global reaches; for a library function with no summary, the containers it
    takes by non-const reference, unless it is given a callable that may change keys or, for an
    algorithm, an object that may reach a container, whose operators it may call. A virtual call
    whose receiver may have another dynamic type ([virtual_unknown]) counts as a call without a
    summary, as an override that the analysis cannot see may run. An argument that resolves to no
    access expression is a container that the analysis cannot name. *)
let call_targets {InterproceduralAnalysis.tenv; analyze_dependency} ids ~virtual_unknown callee
    (args : (Exp.t * Typ.t) list) =
  let resolved e ~f = Option.value_map (access_expr_of_exp ids e) ~default:All ~f in
  let container e = resolved e ~f:(fun expr -> Container expr) in
  let containers () =
    List.filter_map args ~f:(fun (e, typ) ->
        Option.some_if (is_pointer_to_mutable_associative typ) (container e) )
  in
  let pointers () =
    List.filter_map args ~f:(fun (e, typ) ->
        if is_pointer_to_mutable_associative typ then Some (container e)
        else if is_pointer typ && may_reach_container tenv typ then
          Some (resolved e ~f:(fun expr -> Reach expr))
        else None )
  in
  let change_of pname =
    match analyze_dependency pname with
    | Ok summary ->
        let non_disj = summary.PulseSummary.main.non_disj in
        if NonDisjDomain.Summary.changes_hidden_keys non_disj then `Hidden
        else if NonDisjDomain.Summary.changes_keys non_disj then `Visible
        else `NoChange
    | Error _ ->
        `Unknown
  in
  let targets_of_change = function
    | `NoChange ->
        []
    | `Visible | `Unknown ->
        Opaque :: pointers ()
    | `Hidden ->
        NonLocal :: Opaque :: pointers ()
  in
  match callee with
  | Some (Procname.ObjC_Cpp {Procname.ObjC_Cpp.class_name; method_name} as pname)
    when is_associative_name class_name ->
      if List.mem read_only_methods method_name ~equal:String.equal || Procname.is_destructor pname
      then []
      else
        (* the receiver, and the other containers taken by non-const reference ([swap], [merge]) *)
        List.mapi args ~f:(fun i (e, typ) ->
            if Int.equal i 0 then Some (container e)
            else Option.some_if (is_pointer_to_mutable_associative typ) (container e) )
        |> List.filter_opt
  | Some pname when is_plain_builtin pname ->
      []
  | Some pname when virtual_unknown ->
      targets_of_change (match change_of pname with `Hidden -> `Hidden | _ -> `Unknown)
  | Some pname when is_std_qualified (Procname.get_qualifiers pname) -> (
    match change_of pname with
    | (`NoChange | `Visible | `Hidden) as change ->
        targets_of_change change
    | `Unknown when is_std_identity pname ->
        []
    | `Unknown ->
        let calls_back_a_change =
          List.exists args ~f:(fun (_, typ) ->
              match callable tenv typ with
              | `NotCallable | `Pure ->
                  false
              | `Unresolved ->
                  true
              | `Calls ops ->
                  List.exists ops ~f:(fun op ->
                      match change_of op with `NoChange -> false | _ -> true ) )
        in
        (* an algorithm calls the operators of the objects it is given, such as [operator<] *)
        let gives_an_object_reaching_a_container () =
          (match pname with Procname.ObjC_Cpp _ -> false | _ -> true)
          && List.exists args ~f:(fun (_, typ) ->
              is_pointer typ
              && (not (is_pointer_to_mutable_associative typ))
              && (match callable tenv typ with `NotCallable -> true | _ -> false)
              && may_reach_container tenv typ )
        in
        if calls_back_a_change || gives_an_object_reaching_a_container () then Opaque :: pointers ()
        else containers () )
  | Some pname ->
      targets_of_change (change_of pname)
  | None ->
      Opaque :: pointers ()


(** {2 The values the procedure stores} *)

(** what the assignments of the procedure store, and what can write a location without naming it *)
type definitions =
  { values: (AccessExprSet.t * bool) AccessExprMap.t
        (** the values stored at a location, and whether some stored value has no access expression
        *)
  ; stored_locations: AccessExprSet.t  (** the locations with an access expression written *)
  ; unnamed_field_stores: Fieldname.Set.t
        (** the fields written at a location with no access expression, as [a[i].f] *)
  ; unnamed_store: bool  (** a write at another location with no access expression, as [a[i]] *)
  ; writing_call: bool
        (** a call that may write memory it is not given, through a global or another pointer to it
        *)
  ; address_taken: Pvar.Set.t
        (** the variables whose address goes elsewhere than a load or store *)
  ; call_arguments: AccessExprSet.t  (** the arguments of the calls of the procedure *)
  ; formals: Pvar.Set.t
  ; memo: AccessExprSet.t option AccessExprMap.t ref
  ; steps: int ref }

(** the most destinations an expression is resolved to: beyond, every epoch is renewed *)
let max_destinations = 16

(** the most steps the resolution of the procedure takes: beyond, every epoch is renewed *)
let max_resolution_steps = 4096

(** whether the procedure can write [location], outside its variables, without naming it there *)
let written_unnamed definitions location =
  definitions.writing_call || definitions.unnamed_store
  || ( match location with
    | Field (_, field) ->
        Fieldname.Set.mem field definitions.unnamed_field_stores
    | Deref _ ->
        not (Fieldname.Set.is_empty definitions.unnamed_field_stores)
    | Addr _ ->
        false )
  || AccessExprSet.exists
       (fun other ->
         (not (equal_access_expr other location))
         && ( match storage_root other with
           | None ->
               true
           | Some pvar ->
               Pvar.is_global pvar || Pvar.Set.mem pvar definitions.address_taken )
         && may_alias location other )
       definitions.stored_locations
  || List.exists (address_prefixes location) ~f:(fun prefix ->
      AccessExprSet.mem prefix definitions.call_arguments )


(** What reading [location] can give at the change: [`Unnamed] when the procedure can write it
    without naming it, otherwise [`Values (keeps_value_at_join, values)]. A local variable whose
    address goes nowhere holds what the procedure stores there, and keeps its value at the join only
    when it is a formal or nothing is stored there; any other location keeps it too. *)
let stored_at definitions location =
  let stored ~keeps_value =
    match AccessExprMap.find_opt location definitions.values with
    | None ->
        `Values (true, AccessExprSet.empty)
    | Some (_, true) ->
        `Unnamed
    | Some (values, false) ->
        `Values (keeps_value, values)
  in
  match storage_root location with
  | Some pvar when Pvar.Set.mem pvar definitions.address_taken ->
      `Unnamed
  | Some pvar when not (Pvar.is_global pvar) ->
      stored ~keeps_value:(Pvar.Set.mem pvar definitions.formals)
  | _ when written_unnamed definitions location ->
      `Unnamed
  | _ ->
      stored ~keeps_value:true


exception Unresolvable

(** The destinations of an expression at the change: a read of a location is replaced by the values
    that the procedure stores there, and kept when the location keeps its value at the join. [None]
    when a destination cannot be named, or when there are too many. A location read again while its
    own values are being computed stands for its value at the join, and such a result is not
    remembered. *)
let resolve definitions expr =
  let check destinations =
    if AccessExprSet.cardinal destinations > max_destinations then raise Unresolvable
    else destinations
  in
  let rec go expanding expr =
    match AccessExprMap.find_opt expr !(definitions.memo) with
    | Some (Some destinations) ->
        (destinations, false)
    | Some None ->
        raise Unresolvable
    | None -> (
      match go_uncached expanding expr with
      | destinations, cut ->
          if not cut then
            definitions.memo := AccessExprMap.add expr (Some destinations) !(definitions.memo) ;
          (destinations, cut)
      | exception Unresolvable ->
          definitions.memo := AccessExprMap.add expr None !(definitions.memo) ;
          raise Unresolvable )
  and go_uncached expanding expr =
    incr definitions.steps ;
    if !(definitions.steps) > max_resolution_steps then raise Unresolvable ;
    match expr with
    | Addr _ ->
        (AccessExprSet.singleton expr, false)
    | Field (inner, field) ->
        let inners, cut = go expanding inner in
        (AccessExprSet.map (fun inner -> Field (inner, field)) inners, cut)
    | Deref inner ->
        let locations, cut = go expanding inner in
        AccessExprSet.fold
          (fun location (acc, cut) ->
            let read = Deref location in
            if AccessExprSet.mem location expanding then (check (AccessExprSet.add read acc), true)
            else
              match stored_at definitions location with
              | `Unnamed ->
                  raise Unresolvable
              | `Values (keeps_value, values) ->
                  let acc = if keeps_value then check (AccessExprSet.add read acc) else acc in
                  let expanding = AccessExprSet.add location expanding in
                  AccessExprSet.fold
                    (fun value (acc, cut) ->
                      let destinations, cut' = go expanding value in
                      (check (AccessExprSet.union acc destinations), cut || cut') )
                    values (acc, cut) )
          locations (AccessExprSet.empty, cut)
  in
  match go AccessExprSet.empty expr with
  | destinations, _ ->
      Some (AccessExprSet.elements destinations)
  | exception Unresolvable ->
      None


let resolve_target definitions target =
  match target with
  | Container expr ->
      Option.value_map (resolve definitions expr) ~default:[All]
        ~f:(List.map ~f:(fun expr -> Container expr))
  | Reach expr ->
      Option.value_map (resolve definitions expr) ~default:[All]
        ~f:
          (List.map ~f:(fun expr ->
               match storage_root expr with
               | Some pvar when not (Pvar.is_global pvar) ->
                   (* the address of a local object: the calls given it may have changed what it
                      holds *)
                   All
               | _ ->
                   Reach expr ) )
  | Opaque | NonLocal | All ->
      [target]


(** reverse postorder of the nodes reachable from the start node, along normal and exceptional edges
*)
let reverse_postorder proc_desc =
  let succs node = Procdesc.Node.get_succs node @ Procdesc.Node.get_exn node in
  let visited = Procdesc.NodeHash.create 64 in
  let order = ref [] in
  let rec visit node =
    if not (Procdesc.NodeHash.mem visited node) then (
      Procdesc.NodeHash.add visited node () ;
      List.iter (succs node) ~f:visit ;
      order := node :: !order )
  in
  visit (Procdesc.get_start_node proc_desc) ;
  (!order, succs)


(** the iterated join points of a set of nodes, from the dominators of Cooper, Harvey and Kennedy:
    [ends.(n)] are the nodes where the dominance of [n] ends, the successors of the nodes [n]
    dominates that [n] does not strictly dominate *)
let make_iterated_join_points proc_desc =
  let order, succs = reverse_postorder proc_desc in
  let index = Procdesc.NodeHash.create 64 in
  List.iteri order ~f:(fun i node -> Procdesc.NodeHash.replace index node i) ;
  let nodes = Array.of_list order in
  let n_nodes = Array.length nodes in
  let preds = Array.create ~len:n_nodes [] in
  Array.iteri nodes ~f:(fun i node ->
      List.iter (succs node) ~f:(fun succ ->
          Procdesc.NodeHash.find_opt index succ
          |> Option.iter ~f:(fun j -> preds.(j) <- i :: preds.(j)) ) ) ;
  let idom = Array.create ~len:n_nodes (-1) in
  if n_nodes > 0 then idom.(0) <- 0 ;
  let rec intersect a b =
    if Int.equal a b then a else if a > b then intersect idom.(a) b else intersect a idom.(b)
  in
  let changed = ref true in
  while !changed do
    changed := false ;
    for i = 1 to n_nodes - 1 do
      match List.filter preds.(i) ~f:(fun p -> idom.(p) >= 0) with
      | [] ->
          ()
      | first :: rest ->
          let new_idom = List.fold rest ~init:first ~f:intersect in
          if not (Int.equal idom.(i) new_idom) then (
            idom.(i) <- new_idom ;
            changed := true )
    done
  done ;
  let ends = Array.create ~len:n_nodes IInt.Set.empty in
  Array.iteri preds ~f:(fun b ps ->
      if List.length ps >= 2 then
        List.iter ps ~f:(fun p ->
            let runner = ref p in
            while (not (Int.equal !runner idom.(b))) && !runner >= 0 do
              ends.(!runner) <- IInt.Set.add b ends.(!runner) ;
              runner := if Int.equal idom.(!runner) !runner then -1 else idom.(!runner)
            done ) ) ;
  fun defs ->
    let rec loop worklist placed =
      match worklist with
      | [] ->
          placed
      | x :: worklist ->
          let worklist, placed =
            IInt.Set.fold
              (fun y (worklist, placed) ->
                if IInt.Set.mem y placed then (worklist, placed)
                else (y :: worklist, IInt.Set.add y placed) )
              ends.(x) (worklist, placed)
          in
          loop worklist placed
    in
    loop (List.filter_map defs ~f:(Procdesc.NodeHash.find_opt index)) IInt.Set.empty
    |> IInt.Set.elements
    |> List.map ~f:(fun i -> nodes.(i))


(** the root of an lvalue that names a location within a variable *)
let rec lvalue_root (e : Exp.t) =
  match e with Lvar pvar -> Some pvar | Lfield ({exp}, _, _) -> lvalue_root exp | _ -> None


let add_program_vars (e : Exp.t) pvars =
  Sequence.fold (Exp.program_vars e) ~init:pvars ~f:(fun pvars pvar -> Pvar.Set.add pvar pvars)


type join_points = {targets: target list Procdesc.NodeHash.t; formals: Pvar.Set.t}

(** the nodes where to renew epochs, with the targets to renew there *)
let compute_join_points analysis_data proc_desc =
  let calls = ref [] in
  let values = ref AccessExprMap.empty in
  let stored_locations = ref AccessExprSet.empty in
  let unnamed_field_stores = ref Fieldname.Set.empty in
  let unnamed_store = ref false in
  let writing_call = ref false in
  let address_taken = ref Pvar.Set.empty in
  let call_arguments = ref AccessExprSet.empty in
  let record_store ids (e1 : Exp.t) e2 =
    match access_expr_of_exp ids e1 with
    | Some location ->
        let value = access_expr_of_exp ids e2 in
        values :=
          AccessExprMap.update location
            (fun previous ->
              let stored, unnamed = Option.value previous ~default:(AccessExprSet.empty, false) in
              Some
                ( Option.value_map value ~default:stored ~f:(fun value ->
                      AccessExprSet.add value stored )
                , unnamed || Option.is_none value ) )
            !values ;
        stored_locations := AccessExprSet.add location !stored_locations
    | None -> (
      match e1 with
      | Lfield (_, field, _) ->
          unnamed_field_stores := Fieldname.Set.add field !unnamed_field_stores
      | _ ->
          unnamed_store := true )
  in
  (* the callees that write no memory but what they are given: the builtins, the methods of the
     containers, which write their own fields, and the functions that only return what they are
     given *)
  let writes_only_arguments callee =
    match callee with
    | Some (Procname.ObjC_Cpp {Procname.ObjC_Cpp.class_name}) when is_associative_name class_name ->
        true
    | Some pname ->
        is_plain_builtin pname
        || (is_std_qualified (Procname.get_qualifiers pname) && is_std_identity pname)
    | None ->
        false
  in
  (* a virtual call whose receiver is not an object of exactly its static type, as named by a
     variable or a field, may run an override that the analysis does not see *)
  let virtual_unknown (call_flags : CallFlags.t) callee (args : (Exp.t * Typ.t) list) =
    call_flags.cf_virtual
    && Option.exists callee ~f:Procname.is_cpp_method
    &&
    match args with
    | ((Lvar _ | Lfield _), _) :: _ ->
        false
    | (Lindex (Var _, _), _) :: _ ->
        true
    | (Lindex _, _) :: _ ->
        false
    | _ ->
        true
  in
  Procdesc.iter_nodes
    (fun node ->
      let ids = ref Ident.Map.empty in
      Instrs.iter (Procdesc.Node.get_instrs node) ~f:(fun (instr : Sil.instr) ->
          match instr with
          | Load {id; e} ->
              Option.iter (access_expr_of_exp !ids e) ~f:(fun expr ->
                  ids := Ident.Map.add id (Deref expr) !ids ) ;
              if Option.is_none (lvalue_root e) then
                address_taken := add_program_vars e !address_taken
          | Store {e1; e2} ->
              record_store !ids e1 e2 ;
              if Option.is_none (lvalue_root e1) then
                address_taken := add_program_vars e1 !address_taken ;
              address_taken := add_program_vars e2 !address_taken
          | Call (_, callee_exp, args, _, call_flags) ->
              List.iter args ~f:(fun (e, _) ->
                  address_taken := add_program_vars e !address_taken ;
                  Option.iter (access_expr_of_exp !ids e) ~f:(fun arg ->
                      call_arguments := AccessExprSet.add arg !call_arguments ) ) ;
              let callee = match callee_exp with Const (Cfun pname) -> Some pname | _ -> None in
              if not (writes_only_arguments callee) then writing_call := true ;
              let virtual_unknown = virtual_unknown call_flags callee args in
              List.iter (call_targets analysis_data !ids ~virtual_unknown callee args)
                ~f:(fun target -> calls := (target, node) :: !calls )
          | _ ->
              () ) )
    proc_desc ;
  let formals = Procdesc.get_pvar_formals proc_desc |> List.map ~f:fst |> Pvar.Set.of_list in
  let definitions =
    { values= !values
    ; stored_locations= !stored_locations
    ; unnamed_field_stores= !unnamed_field_stores
    ; unnamed_store= !unnamed_store
    ; writing_call= !writing_call
    ; address_taken= !address_taken
    ; call_arguments= !call_arguments
    ; formals
    ; memo= ref AccessExprMap.empty
    ; steps= ref 0 }
  in
  let resolved = ref [] in
  let defs =
    List.concat_map !calls ~f:(fun (target, node) ->
        let targets =
          match List.Assoc.find !resolved ~equal:equal_target target with
          | Some targets ->
              targets
          | None ->
              let targets = resolve_target definitions target in
              resolved := (target, targets) :: !resolved ;
              targets
        in
        List.map targets ~f:(fun target -> (target, node)) )
  in
  let targets = Procdesc.NodeHash.create 16 in
  if not (List.is_empty defs) then (
    let iterated_join_points = make_iterated_join_points proc_desc in
    List.map defs ~f:fst
    |> List.dedup_and_sort ~compare:compare_target
    |> List.iter ~f:(fun target ->
        let def_nodes =
          List.filter_map defs ~f:(fun (t, node) -> Option.some_if (equal_target t target) node)
        in
        List.iter (iterated_join_points def_nodes) ~f:(fun node ->
            let node_targets =
              Procdesc.NodeHash.find_opt targets node |> Option.value ~default:[]
            in
            Procdesc.NodeHash.replace targets node (target :: node_targets) ) ) ;
    if Config.write_html then
      Procdesc.NodeHash.iter
        (fun node targets ->
          L.d_printfln "keys epoch renewed at node %a for %a" Procdesc.Node.pp_id
            (Procdesc.Node.get_id node) (Pp.seq pp_target) targets )
        targets ) ;
  {targets; formals}


let join_points_dls = DLS.new_key (fun () -> ref None)

let () =
  if Config.is_checker_enabled Pulse then
    AnalysisGlobalState.register_dls_with_proc_desc_and_tenv join_points_dls ~init:(fun _ _ ->
        ref None )


let get_join_points analysis_data proc_desc =
  let join_points = DLS.get join_points_dls in
  match !join_points with
  | Some join_points ->
      join_points
  | None ->
      let computed = compute_join_points analysis_data proc_desc in
      join_points := Some computed ;
      computed


let is_first_instr node (instr : Sil.instr) =
  let instrs = Procdesc.Node.get_instrs node in
  if Instrs.is_empty instrs then match instr with Metadata Skip -> true | _ -> false
  else phys_equal instr (Instrs.nth_exn instrs 0)


let eval_access_expr astate expr =
  let rec eval = function
    | Addr pvar ->
        Stack.find_opt (Var.of_pvar pvar) astate |> Option.map ~f:ValueOrigin.value
    | Deref expr ->
        Option.bind (eval expr) ~f:(fun v ->
            Memory.find_edge_opt v Dereference astate |> Option.map ~f:fst )
    | Field (expr, field) ->
        Option.bind (eval expr) ~f:(fun v ->
            Memory.find_edge_opt v (FieldAccess field) astate |> Option.map ~f:fst )
  in
  eval expr


let renew_at_join_point analysis_data path proc_desc node instr astate =
  if Language.curr_language_is Clang && has_seen_epochs () && is_first_instr node instr then
    let {targets; formals} = get_join_points analysis_data proc_desc in
    match Procdesc.NodeHash.find_opt targets node with
    | Some targets when has_materialised_epoch astate ->
        let location = Procdesc.Node.get_loc node in
        let hist = ValueHistory.epoch in
        (* a destination that names no value here: none when it is a local container, which does
           not exist on this path; otherwise any container that its root can designate *)
        let unnamed target expr =
          let pvar = root_pvar expr in
          match target with
          | Container _ when Option.is_some (storage_root expr) && not (Pvar.is_global pvar) ->
              `Nothing
          | _ when Pvar.is_global pvar || Pvar.Set.mem pvar formals ->
              `NonLocal
          | _ ->
              `Everything
        in
        let everything, non_local, roots =
          List.fold targets ~init:(false, false, [])
            ~f:(fun (everything, non_local, roots) -> function
            | All ->
                (true, non_local, roots)
            | NonLocal ->
                (everything, true, roots)
            | Opaque ->
                (everything, non_local, opaque_roots astate @ roots)
            | (Container expr | Reach expr) as target -> (
              match eval_access_expr astate expr with
              | Some value ->
                  (everything, non_local, value :: roots)
              | None -> (
                match unnamed target expr with
                | `Nothing ->
                    (everything, non_local, roots)
                | `NonLocal ->
                    (everything, true, roots)
                | `Everything ->
                    (true, non_local, roots) ) ) )
        in
        if everything then renew_all path location hist astate
        else
          let astate = if non_local then renew_non_local path location hist astate else astate in
          renew_from_roots path location hist roots astate
    | _ ->
        astate
  else astate
