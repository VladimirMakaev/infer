(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module IRAttributes = Attributes
open PulseBasicInterface
open PulseDomainInterface
open PulseOperationResult.Import
open PulseModelsImport
module Collection = PulseModelsGenericArrayBackedCollection
module GenericMapCollection = PulseModelsCpp.GenericMapCollection

(* Models of [std::deque] and of the node-based containers ([std::list], [std::map], [std::set],
   [std::unordered_map], ...) of libc++ and libstdc++, and of their iterators.

   The elements of a container are the cells of its backing array so that [clear()] can invalidate
   all the elements known to the analysis. An iterator stores the address of its element, or the
   past-the-end value of the container, in [node_field], and the backing array of the container in
   [Collection.field]. Insertions do not invalidate the elements of the node-based containers; the
   invalidation of the iterators of an unordered container by rehashing is not modelled.

   [std::deque] iterators also store the current [token_field] of the container: insertions into a
   deque invalidate the token, that is all the iterators, but no element (insertions in the middle of
   a deque also invalidate references, which is not modelled).

   [begin()] and [find()] return the end iterator only when the container is known to be empty so
   that a lookup is not reported for lack of a comparison with [end()]. *)

let node_field = Fieldname.make PulseOperations.pulse_model_type "__infer_node"

let token_field = Fieldname.make PulseOperations.pulse_model_type "__infer_iterators_token"

(* Whether a key is in an associative container is the term [__infer_contains_key(epoch, key)],
   for [contains()], for [count()] when the keys are unique, and for [find()], whose iterator keeps
   the term in [key_presence_field]. The epoch is a field of the container that every change of its
   keys replaces with a fresh value, so the term relates two lookups of the same key only when
   nothing in between can have inserted or erased it. Comparing the iterator of [find()] with
   [end()] then assumes whether the term is zero: an assumption rather than a pruned condition,
   since a condition on the pre would make an unguarded lookup latent in the callers. The epoch is
   a ghost field, which writing changes nothing the program can observe. *)
let keys_epoch_field = PulseOperations.ModeledField.container_keys_epoch

let key_presence_field = Fieldname.make PulseOperations.pulse_model_type "__infer_key_presence"

let key_presence_access = Access.FieldAccess key_presence_field

let contains_key_function = Formula.Procname (Procname.from_string_c_fun "__infer_contains_key")

(* like the name matchers of [ProcnameDispatcher], ignore the template arguments that the frontend
   appends to some names *)
let strip_template_args name = String.lsplit2 name ~on:'<' |> Option.value_map ~f:fst ~default:name

let is_std_name name ~last =
  match QualifiedCppName.to_rev_list name with
  | name_last :: qualifiers -> (
      String.equal (strip_template_args name_last) last
      &&
      match List.rev qualifiers with
      | "std" :: inline_namespaces ->
          List.for_all inline_namespaces ~f:(String.is_prefix ~prefix:"__")
      | _ ->
          false )
  | [] ->
      false


(** [arg] is [std::<function_object><key_typ>] *)
let is_std_function_object function_object (key_typ : Typ.t) (arg : Typ.template_arg) =
  match arg with
  | TType {desc= Tstruct (CppClass {name; template_spec_info= Template {args= [TType typ]}})} ->
      is_std_name name ~last:function_object && Typ.equal_desc typ.desc key_typ.desc
  | _ ->
      false


(** The epoch is kept, and lookups are related, only for the containers whose keys must compare the
    same way at every lookup: scalar keys, compared by [std::less<K>], or hashed by [std::hash<K>]
    and compared by [std::equal_to<K>]. These compare the values of the keys, and take nothing but
    the key type, so that no lookup by another type can reach a different comparison. A custom or
    transparent comparator, or a class key, keeps the former models, with no epoch at all. SIL
    lowers an enumeration to [int], so an enumeration key is taken for its value too, even though
    [std::less] and [std::equal_to] would call comparison operators the program defines for it. *)
let has_tracked_keys (name : Typ.Name.t) =
  match name with
  | CppClass {name; template_spec_info= Template {args= TType key_typ :: args}}
    when Typ.is_int key_typ || Typ.is_pointer key_typ -> (
      let is_std = is_std_function_object in
      match QualifiedCppName.extract_last name with
      | Some (last, _) when is_std_name name ~last:(strip_template_args last) -> (
        match (strip_template_args last, args) with
        (* the mapped type comes first in the maps *)
        | ("map" | "multimap"), _ :: compare :: _ | ("set" | "multiset"), compare :: _ ->
            is_std "less" key_typ compare
        | ("unordered_map" | "unordered_multimap"), _ :: hash :: equal :: _
        | ("unordered_set" | "unordered_multiset"), hash :: equal :: _ ->
            is_std "hash" key_typ hash && is_std "equal_to" key_typ equal
        | _ ->
            false )
      | _ ->
          false )
  | _ ->
      false


let tracks_keys callee_procname =
  Procname.get_class_type_name callee_procname |> Option.exists ~f:has_tracked_keys


(** a lookup relates to the other lookups of the same key: a method of a container with tracked keys
    that is not a template, as the overloads for the transparent comparators are *)
let relates_lookups callee_procname =
  match callee_procname with
  | Procname.ObjC_Cpp {Procname.ObjC_Cpp.template_args= NoTemplate; class_name} ->
      has_tracked_keys class_name
  | _ ->
      false


let desc class_name name = Printf.sprintf "std::%s::%s()" class_name name

let has_token (container : Invalidation.std_container) =
  match container with Deque -> true | _ -> false


let load_field path location obj field astate =
  PulseOperations.eval_deref_access path Read location obj (FieldAccess field) astate


let store_field path location event obj field (value, hist) astate =
  PulseOperations.write_deref_field path location ~ref:obj field
    ~obj:(value, Hist.add_event event hist)
    astate


let ordered_map_cache_field =
  Fieldname.make PulseOperations.pulse_model_type "__infer_ordered_map_cache"


let ordered_map_complete_field =
  Fieldname.make PulseOperations.pulse_model_type "__infer_ordered_map_complete"


(* Keep node identity for later key erasure, but forget membership/cardinality proofs affected by
   an unsupported mutation. Insertion cannot make an already-present key disappear. *)
let forget_ordered_map_cache ?(insertion = false) path location this astate =
  match
    Memory.find_edge_opt (fst this) (FieldAccess ordered_map_cache_field) astate
    |> Option.bind ~f:(fun cell -> Memory.find_edge_opt (fst cell) Dereference astate)
  with
  | None ->
      Ok astate
  | Some cache ->
      let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
      let astate =
        Memory.add_edge path cache (FieldAccess ordered_map_complete_field)
          (zero, snd cache)
          location astate
      in
      Ok
        (Memory.fold_edges (fst cache) astate ~init:astate ~f:(fun astate (access, value) ->
             match access with
             | FieldAccess field
               when String.is_prefix (Fieldname.get_field_name field)
                      ~prefix:"__infer_ordered_map_lookup_valid_" ->
                 Memory.add_edge path cache access (zero, snd value) location astate
             | FieldAccess field
               when String.is_prefix (Fieldname.get_field_name field)
                      ~prefix:"__infer_ordered_map_present_" ->
                 if
                   insertion
                   && Option.exists
                        (PulseArithmetic.as_constant_q astate (fst value))
                        ~f:(fun q -> not (Q.equal q Q.zero))
                 then astate
                 else
                   Memory.add_edge path cache access
                     (AbstractValue.mk_fresh (), snd value)
                     location astate
             | _ ->
                 astate ) )


let end_function = Formula.Procname (Procname.from_string_c_fun "__infer_end_of_collection")

(* The past-the-end value of a container is a function of its backing array rather than a cell of
   it: comparing an element, abduced in the pre, with a value of the pre would be an assumption on
   the heap of the caller that makes all the paths after a loop over a container parameter latent,
   and a cell added in the post only would hide the writes through the elements from impurity. *)
let eval_end path location container astate =
  let=* astate, arr = Collection.eval path Read location container astate in
  let end_value = AbstractValue.mk_fresh () in
  let++ astate =
    PulseArithmetic.and_equal (AbstractValueOperand end_value)
      (FunctionApplicationOperand {f= end_function; actuals= [fst arr]})
      astate
  in
  (AddressAttributes.mark_as_end_of_collection end_value astate, (end_value, snd arr))


let fresh_element path location container astate =
  Collection.element path location container (AbstractValue.mk_fresh ()) astate


let set_size_positive path location event container astate =
  let size = AbstractValue.mk_fresh () in
  let=* astate =
    PulseOperations.write_deref_field path location ~ref:container Collection.size_field
      ~obj:(size, Hist.single_event event)
      astate
  in
  PulseArithmetic.and_positive size astate


(** the value of a key passed by reference to a lookup that [relates_lookups], when the key has
    exactly the key type of the container. The value of a scalar identifies it, unlike an object,
    which could change between two lookups at the same address. *)
let scalar_key_value path location callee_procname ({FuncArg.arg_payload; typ} : _ FuncArg.t) astate
    =
  let is_key_type (arg_typ : Typ.t) =
    match Procname.get_class_type_name callee_procname with
    | Some (CppClass {template_spec_info= Template {args= TType key_typ :: _}}) ->
        Typ.equal_desc key_typ.desc arg_typ.desc
    | _ ->
        false
  in
  match typ.Typ.desc with
  | Tptr (key_typ, (Pk_lvalue_reference | Pk_rvalue_reference))
    when is_key_type key_typ && relates_lookups callee_procname ->
      let+ astate, (key, _) =
        PulseOperations.eval_access path Read location arg_payload Dereference astate
      in
      (astate, Some key)
  | _ ->
      Ok (astate, None)


(** whether the scalar [key] is in [this] at the current epoch of its keys: zero exactly when it is
    not. No bound is added: a bound makes the term a restricted variable, and a pre heap holding
    one, as when the term is zero like a null pointer of the pre, would make the issues latent. *)
let key_presence path location callee_procname this key astate =
  let=* astate, key = scalar_key_value path location callee_procname key astate in
  match key with
  | None ->
      Sat (Ok (astate, None))
  | Some key ->
      let=* astate, arr = Collection.eval path Read location this astate in
      let=* astate, (epoch, _) = load_field path location arr keys_epoch_field astate in
      let=* astate, (size, _) = Collection.to_internal_size_deref path Read location this astate in
      let presence = AbstractValue.mk_fresh () in
      let** astate =
        PulseArithmetic.and_equal (AbstractValueOperand presence)
          (FunctionApplicationOperand {f= contains_key_function; actuals= [epoch; key]})
          astate
      in
      let++ astate =
        if PulseArithmetic.is_known_zero astate size then
          PulseArithmetic.and_eq_int presence IntLit.zero astate
        else Sat (Ok astate)
      in
      (astate, Some presence)


(** start a new epoch of the keys of [this], in which nothing is known of the presence of a key. The
    epoch is kept with the keys, in the backing array of the container, which every iterator into
    the container keeps too. *)
let new_keys_epoch path location hist this astate =
  let* astate, arr = Collection.eval path Read location this astate in
  PulseOperations.write_deref_field path location ~ref:arr keys_epoch_field
    ~obj:(AbstractValue.mk_fresh (), hist)
    astate


(** start a new epoch of the keys held in the backing array [arr] of an iterator, checking nothing
    of it, as the iteration that needs it checks the iterator itself *)
let new_keys_epoch_of_array path location hist arr astate =
  let astate, cell = Memory.eval_edge arr (FieldAccess keys_epoch_field) astate in
  Memory.add_edge path cell Dereference (AbstractValue.mk_fresh (), hist) location astate


(** the value [store_field] gave to [field] of [obj], if any: unlike [load_field], this adds nothing
    to the pre *)
let stored_field_value astate (obj, _) field =
  Memory.find_edge_opt obj (FieldAccess field) astate
  |> Option.bind ~f:(fun (cell, _) -> Memory.find_edge_opt cell Dereference astate)
  |> Option.map ~f:fst


(** An iterator that names another element than the one [find()] returned must not keep the presence
    of its key. Removing the field would not do when the iterator belongs to a caller, as when a
    callee steps or reassigns it by reference: the caller would keep its own. The field of such an
    iterator is pointed at a fresh cell holding nothing instead, an edge of the post that the
    callers apply too, when the iterator is [keyed], one of an associative container. *)
let forget_key_presence ~keyed path location iter astate =
  if
    Option.is_some (Memory.find_edge_opt (fst iter) key_presence_access astate)
    || (keyed && Memory.exists_edge ~pre_or_post:`Pre (fst iter) astate ~f:(fun _ -> true))
  then
    Memory.add_edge path iter key_presence_access
      (AbstractValue.mk_fresh (), snd iter)
      location astate
  else astate


let set_key_presence ~keyed path location event iter presence astate =
  match presence with
  | Some presence ->
      store_field path location event iter key_presence_field (presence, snd iter) astate
  | None ->
      Ok (forget_key_presence ~keyed path location iter astate)


(** the iterators made here are returned, so none from the pre is reassigned *)
let make_iterator ?presence ~has_token path location event container iter elem astate =
  let* astate, arr = Collection.eval path Read location container astate in
  let* astate = store_field path location event iter Collection.field arr astate in
  let* astate = store_field path location event iter node_field elem astate in
  let* astate = set_key_presence ~keyed:false path location event iter presence astate in
  if has_token then
    let* astate, token = load_field path location container token_field astate in
    store_field path location event iter token_field token astate
  else Ok astate


let copy_iterator ~has_token ~keyed path location event ~src ~dst astate =
  let fields = Collection.field :: node_field :: (if has_token then [token_field] else []) in
  let* astate =
    PulseResult.list_fold fields ~init:astate ~f:(fun astate field ->
        let* astate, value = load_field path location src field astate in
        store_field path location event dst field value astate )
  in
  let presence = stored_field_value astate src key_presence_field in
  set_key_presence ~keyed path location event dst presence astate


(** check that [iter] is valid, and that it is not the end iterator unless [allow_end], then return
    its element and the backing array of its container.

    [elem_storage_only] is for the operations that do not look at the value of the element the
    iterator currently names: stepping reads the node links, or the deque's own position, so an
    occupant destroyed in place leaves the iterator usable and the step is not a use of it. The
    storage still has to be there, which is what keeps erasing the element, clearing the container
    and freeing it reportable. Dereferencing and erasing do look at the element, and keep the
    ordinary check. *)
let check_iterator ?(elem_storage_only = false) ~has_token ~allow_end path location iter astate =
  let* astate, elem = load_field path location iter node_field astate in
  let* astate =
    if allow_end then Ok astate else Collection.Iterator.check_not_end location elem astate
  in
  let* astate =
    if has_token then
      let* astate, token = load_field path location iter token_field astate in
      PulseOperations.check_addr_access path NoAccess location token astate
    else Ok astate
  in
  let* astate =
    PulseOperations.check_addr_access path
      ?must_be_valid_reason:(if elem_storage_only then Some Invalidation.CppStorageOnly else None)
      NoAccess location elem astate
  in
  (* [clear()] invalidates the backing array, hence the iterators obtained before *)
  let* astate, arr = load_field path location iter Collection.field astate in
  let+ astate = PulseOperations.check_addr_access path NoAccess location arr astate in
  (astate, elem, arr)


(* the fields of the element are invalidated too, e.g. the mapped value of a map entry *)
let invalidate_element path location cause elem astate =
  let rec invalidate_fields (visited, astate) addr =
    Memory.fold_edges (fst addr) astate ~init:(visited, astate)
      ~f:(fun (visited, astate) (access, field_addr) ->
        match (access : Access.t) with
        | FieldAccess _ when not (AbstractValue.Set.mem (fst field_addr) visited) ->
            let astate =
              PulseOperations.invalidate path
                (MemoryAccess {pointer= addr; access; hist_obj_default= snd field_addr})
                location cause field_addr astate
            in
            invalidate_fields (AbstractValue.Set.add (fst field_addr) visited, astate) field_addr
        | _ ->
            (visited, astate) )
  in
  let astate = PulseOperations.invalidate path UntraceableAccess location cause elem astate in
  invalidate_fields (AbstractValue.Set.singleton (fst elem), astate) elem |> snd


(** whether an iterator class of the containers modelled here is one of an associative container,
    the only ones that can name the element of a key *)
let is_keyed_iterator name =
  not
    (List.mem
       [ "__deque_iterator"
       ; "__list_const_iterator"
       ; "__list_iterator"
       ; "_Deque_iterator"
       ; "_List_const_iterator"
       ; "_List_iterator" ]
       (strip_template_args name) ~equal:String.equal )


let is_keyed_iterator_typ (typ : Typ.t) =
  match typ.desc with
  | Tptr ({desc= Tstruct (CppClass {name})}, _) ->
      QualifiedCppName.extract_last name
      |> Option.exists ~f:(fun (last, _) -> is_keyed_iterator last)
  | _ ->
      false


module Iterator = struct
  let constructor this other ~has_token ~keyed ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let event = Hist.call_event path location desc in
    let<+> astate =
      copy_iterator ~has_token ~keyed path location event ~src:other ~dst:this astate
    in
    astate


  let operator_assign this other ~has_token ~keyed ~desc : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<+> astate =
      copy_iterator ~has_token ~keyed path location event ~src:other ~dst:this astate
    in
    PulseOperations.write_id ret_id (fst this, Hist.add_event event (snd this)) astate


  let operator_star iter ~has_token ~keyed:_ ~desc : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<+> astate, (elem, hist), _ =
      check_iterator ~has_token ~allow_end:false path location iter astate
    in
    PulseOperations.write_id ret_id (elem, Hist.add_event event hist) astate


  (** An iteration can erase keys through its iterators on paths that depend on the elements, which
      the analysis cannot tell apart, and wherever the iterators come from: cached before a lookup,
      from a const view of a container that the program changes through another name, or from a
      callee. Stepping a [keyed] iterator, and comparing two (see [operator_compare]), which every
      iteration does on all its paths, therefore start a new epoch of the keys it iterates over. *)
  let step ~has_token ~keyed step path location event iter astate =
    let allow_end = match step with `PlusPlus -> false | `MinusMinus -> true in
    let* astate, _, arr =
      check_iterator ~elem_storage_only:true ~has_token ~allow_end path location iter astate
    in
    let* astate, elem =
      Collection.eval_element path location arr (AbstractValue.mk_fresh ()) astate
    in
    let+ astate = store_field path location event iter node_field elem astate in
    let astate =
      if keyed && not (PulseOperations.KeysEpoch.at_least 1) then
        new_keys_epoch_of_array path location (snd iter) arr astate
      else astate
    in
    forget_key_presence ~keyed path location iter astate


  let operator_step step_ iter ~has_token ~keyed ~desc : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<+> astate = step ~has_token ~keyed step_ path location event iter astate in
    PulseOperations.write_id ret_id (fst iter, Hist.add_event event (snd iter)) astate


  (** [it++] and [it--] return a copy of the iterator before the step *)
  let operator_step_postfix step_ iter ret_iter ~has_token ~keyed ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let event = Hist.call_event path location desc in
    let<+> astate =
      let* astate =
        copy_iterator ~has_token ~keyed path location event ~src:iter ~dst:ret_iter astate
      in
      step ~has_token ~keyed step_ path location event iter astate
    in
    astate


  (** the presence of the key of [found], an iterator from [find()], when [other] is the [end()] of
      the same container *)
  let presence_against_end astate ~found ~other elem_other =
    let open IOption.Let_syntax in
    let* () = Option.some_if (AddressAttributes.is_end_of_collection elem_other astate) () in
    let* presence = stored_field_value astate found key_presence_field in
    let* found_array = stored_field_value astate found Collection.field in
    let* other_array = stored_field_value astate other Collection.field in
    let same_container =
      PulseArithmetic.prune_binop ~negated:false Ne (AbstractValueOperand found_array)
        (AbstractValueOperand other_array) astate
      |> SatUnsat.sat |> Option.is_none
    in
    Option.some_if same_container presence


  (** a comparison that is not the check of the iterator of [find()] against [end()] is a step of an
      iteration (see [step]) *)
  let operator_compare comparison ~desc (lhs : _ FuncArg.t) (rhs : _ FuncArg.t) : model_no_non_disj
      =
   fun ({path; location} as model_data) astate ->
    let iter_lhs = lhs.arg_payload and iter_rhs = rhs.arg_payload in
    let<*> astate, (elem_lhs, _) = load_field path location iter_lhs node_field astate in
    let<*> astate, (elem_rhs, _) = load_field path location iter_rhs node_field astate in
    let presence =
      Option.first_some
        (presence_against_end astate ~found:iter_lhs ~other:iter_rhs elem_rhs)
        (presence_against_end astate ~found:iter_rhs ~other:iter_lhs elem_lhs)
    in
    let<*> astate =
      if Option.is_some presence || PulseOperations.KeysEpoch.at_least 1 then Ok astate
      else
        PulseResult.list_fold [lhs; rhs] ~init:astate ~f:(fun astate {FuncArg.arg_payload; typ} ->
            if is_keyed_iterator_typ typ then
              let+ astate, arr = load_field path location arg_payload Collection.field astate in
              new_keys_epoch_of_array path location (snd arg_payload) arr astate
            else Ok astate )
    in
    let assume ~equal astate =
      match presence with
      | None ->
          Sat (Ok astate)
      | Some presence when equal ->
          PulseArithmetic.and_eq_int presence IntLit.zero astate
      | Some presence ->
          PulseArithmetic.and_not_equal (AbstractValueOperand presence)
            (ConstOperand (Cint IntLit.zero)) astate
    in
    Collection.Iterator.compare_values ~assume comparison ~desc elem_lhs elem_rhs model_data astate
end

(* The containers whose elements have positions. Only for these does naming a cell mean anything:
   an associative container has no [front()], [back()] or pop for a named cell to meet, and giving
   it one would make two iterators from [begin()] the same object, which [erase] would then relate
   to each other. *)
let is_sequence_container : Invalidation.std_container -> bool = function
  | Deque | List ->
      true
  | Map
  | Multimap
  | Multiset
  | Set
  | UnorderedMap
  | UnorderedMultimap
  | UnorderedMultiset
  | UnorderedSet ->
      false


(** a change of the keys of [this] (SCRATCH PROTOTYPE: V2 flags it for the summary when callers can
    see [this]; V4 renews the epochs of the containers that may be [this] too) *)
let mutate_keys path location hist this astate =
  if
    PulseOperations.KeysEpoch.at_least 2
    && not (PulseOperations.KeysEpoch.is_local_storage astate (fst this))
  then PulseOperations.KeysEpoch.note_changed () ;
  let+ astate = new_keys_epoch path location hist this astate in
  PulseOperations.KeysEpoch.renew_aliases path location hist ~mutated:[fst this] astate


(** inserting or erasing keys of a container that [tracks_keys] starts a new epoch of its keys *)
let change_keys callee_procname path location hist this astate =
  if tracks_keys callee_procname then mutate_keys path location hist this astate else Ok astate


(** An iterator into a container that the program may change reaches every key, and the program can
    erase one through it on paths that depend on the elements, which the analysis cannot tell apart.
    A call that returns one through a non-const receiver therefore starts a new epoch of the keys
    once [model] is done, and so after [find()] has related its own key: were only the paths that
    erase to end the epoch, an issue reachable after such an iteration would be latent at best.
    Through a const receiver the call starts no epoch, but stepping or comparing the iterators does
    (see [Iterator.step]). *)
let then_new_keys_epoch_if_mutable (this : _ FuncArg.t) (model : model_no_non_disj) :
    model_no_non_disj =
 fun ({path; location; callee_procname} as model_data) astate ->
  let results = model model_data astate in
  let is_const_receiver =
    match this.typ.Typ.desc with Tptr ({quals}, _) -> Typ.is_const quals | _ -> false
  in
  if
    is_const_receiver || (not (tracks_keys callee_procname)) || PulseOperations.KeysEpoch.at_least 1
  then results
  else
    let hist = Hist.single_call path location (Procname.to_simplified_string callee_procname) in
    List.map results ~f:(fun result ->
        PulseResult.bind result ~f:(function
          | ExecutionDomain.ContinueProgram astate ->
              new_keys_epoch path location hist this.arg_payload astate
              |> PulseResult.map ~f:ExecutionDomain.continue
          | exec_state ->
              Ok exec_state ) )


(* Which cell of the backing array an accessor names. The ends of a sequence container are the
   cells at [0] and at [size - 1], so a reference taken from one end and the pop that removes that
   same end meet on one address, while a reference from the other end does not. An accessor with
   no positional meaning, such as the top of a priority queue, keeps naming a fresh cell. *)
type end_of_container = Front | Back | Unspecified

let index_of_end which path location this astate =
  match which with
  | Unspecified ->
      Sat (Ok (astate, AbstractValue.mk_fresh ()))
  | Front ->
      let index = AbstractValue.mk_fresh () in
      let++ astate = PulseArithmetic.and_eq_int index IntLit.zero astate in
      (astate, index)
  | Back ->
      let index = AbstractValue.mk_fresh () in
      let=* astate, (size, _) = Collection.to_internal_size_deref path Read location this astate in
      let++ astate, index =
        PulseArithmetic.eval_binop index (MinusA None) (AbstractValueOperand size)
          (ConstOperand (Cint IntLit.one)) astate
      in
      (astate, index)


(** make [iter] an iterator into [container], over the past-the-end value if the container is known
    to be empty and over the cell named by [which] otherwise. [begin()] names the cell at [0], the
    same one [front()] names, so a reference taken through it and the pop that removes the front
    meet on one address; an iterator with no positional meaning, such as the one [find()] returns,
    keeps naming a fresh cell. *)
let bind_iterator ?presence ~which ~has_token path location event container iter astate =
  let=* astate, (size, _) = Collection.to_internal_size_deref path Read location container astate in
  let** astate, elem =
    if PulseArithmetic.is_known_zero astate size then eval_end path location container astate
    else
      let** astate, index = index_of_end which path location container astate in
      Sat (Collection.element path location container index astate)
  in
  Sat (make_iterator ?presence ~has_token path location event container iter elem astate)


let begin_or_find ~which this iter container ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let event = Hist.call_event path location desc in
  let which = if is_sequence_container container then which else Unspecified in
  let<++> astate =
    bind_iterator ~which ~has_token:(has_token container) path location event this iter astate
  in
  astate


(** [find()] of a scalar key: its iterator keeps whether the key is present *)
let find_key this key iter container ~desc : model_no_non_disj =
 fun {path; location; callee_procname} astate ->
  let event = Hist.call_event path location desc in
  let<++> astate =
    let** astate, presence = key_presence path location callee_procname this key astate in
    bind_iterator ?presence ~which:Unspecified ~has_token:(has_token container) path location event
      this iter astate
  in
  astate


let end_ this iter container ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let event = Hist.call_event path location desc in
  let<++> astate =
    let** astate, end_value = eval_end path location this astate in
    Sat
      (make_iterator ~has_token:(has_token container) path location event this iter end_value astate)
  in
  astate


(** [erase] has just invalidated the cell its iterator named. The backing array has to be forgotten
    only when that cell is the one [front()] and [begin()] name: erasing it leaves them naming an
    invalidated address, which is not what the container holds afterwards. Erasing any other cell
    leaves the ends where they were, and keeping the array there is what lets a reference taken from
    an end still meet the pop that removes it. An associative container names no cell by position
    and its elements keep their identity, so it always keeps its array. *)
let forget_array_if_front_erased path location this container elem ~desc astate =
  if not (is_sequence_container container) then Sat (Ok astate)
  else
    let** astate, front_index = index_of_end Front path location this astate in
    let=* astate, front_cell = Collection.element path location this front_index astate in
    if AbstractValue.equal (fst elem) (fst front_cell) then
      Sat
        (PulseOperations.havoc_deref_field path location this Collection.field
           (Hist.single_call path location desc)
           astate )
    else Sat (Ok astate)


let erase this pos ret_iter container ~desc : model_no_non_disj =
 fun {path; location; callee_procname} astate ->
  let event = Hist.call_event path location desc in
  let has_token = has_token container in
  let<++> astate =
    let=* astate = forget_ordered_map_cache path location this astate in
    let=* astate =
      change_keys callee_procname path location (Hist.single_event event) this astate
    in
    let=* astate, elem, _ = check_iterator ~has_token ~allow_end:false path location pos astate in
    let astate = invalidate_element path location (StdContainer (container, Erase)) elem astate in
    let** astate = forget_array_if_front_erased path location this container elem ~desc astate in
    let** astate = Collection.decrease_size path location this ~desc astate in
    let=* astate, (size, _) = Collection.to_internal_size_deref path Read location this astate in
    let** astate, next =
      if PulseArithmetic.is_known_zero astate size then eval_end path location this astate
      else Sat (fresh_element path location this astate)
    in
    Sat (make_iterator ~has_token path location event this ret_iter next astate)
  in
  astate


let clear this container ~desc : model_no_non_disj =
 fun {path; location; callee_procname} astate ->
  let cause = Invalidation.StdContainer (container, Clear) in
  let<++> astate =
    let=* astate =
      change_keys callee_procname path location (Hist.single_call path location desc) this astate
    in
    let=* astate, arr = Collection.eval path NoAccess location this astate in
    let astate =
      Memory.fold_edges (fst arr) astate ~init:astate ~f:(fun astate (access, elem) ->
          match (access : Access.t) with
          (* an element equal to [end()] is the past-the-end value, which [end()] keeps returning *)
          | ArrayAccess _ when not (AddressAttributes.is_end_of_collection (fst elem) astate) ->
              invalidate_element path location cause elem astate
          | _ ->
              astate )
      |> PulseOperations.invalidate_deref_access path location cause this Collection.access
    in
    let=* astate =
      PulseOperations.havoc_deref_field path location this Collection.field
        (Hist.single_call path location desc)
        astate
    in
    Collection.assign_size_constant path location this ~constant:IntLit.zero ~desc astate
  in
  astate


(** [count()] and [contains()] return 0 when the container is known to be empty. [contains()], and
    [count()] when the keys are unique, return whether a scalar key of the key type is present. *)
let count ~desc ~returns_presence this key : model_no_non_disj =
 fun {path; location; callee_procname; ret= ret_id, _} astate ->
  let hist = Hist.single_call path location desc in
  let<++> astate =
    let** astate, presence =
      if returns_presence then key_presence path location callee_procname this key astate
      else Sat (Ok (astate, None))
    in
    match presence with
    | Some presence ->
        Sat (Ok (PulseOperations.write_id ret_id (presence, hist) astate))
    | None ->
        let ret_val = AbstractValue.mk_fresh () in
        let=* astate, (size, _) =
          Collection.to_internal_size_deref path Read location this astate
        in
        let astate = PulseOperations.write_id ret_id (ret_val, hist) astate in
        if PulseArithmetic.is_known_zero astate size then
          PulseArithmetic.and_eq_int ret_val IntLit.zero astate
        else PulseArithmetic.and_nonnegative ret_val astate
  in
  astate


(* Assume rather than prune a symbolic size, since pruning a size from the caller would make its
   later issues latent. Undefined empty accessors can keep a known-zero path; throwing [at()]
   retains its existing precondition handling. *)
let assume_non_empty ?(keep_known_empty = false) path location this astate =
  let=* astate, (size, _) = Collection.to_internal_size_deref path Read location this astate in
  if keep_known_empty && PulseArithmetic.is_known_zero astate size then Sat (Ok astate)
  else PulseArithmetic.and_positive size astate


(** [front()] and [back()] *)
let element_reference ?(which = Unspecified) ~desc this : model_no_non_disj =
 fun {path; location; ret= ret_id, _} astate ->
  let event = Hist.call_event path location desc in
  let<++> astate =
    let** astate = assume_non_empty ~keep_known_empty:true path location this astate in
    let** astate, index = index_of_end which path location this astate in
    let=+ astate, (elem, hist) = Collection.element path location this index astate in
    Ok (PulseOperations.write_id ret_id (elem, Hist.add_event event hist) astate)
  in
  astate


(** [pop_front()] and [pop_back()] of the sequence containers.

    The element at the popped end is invalidated, the container forgets its backing array and
    shrinks. A known-empty pop leaves the state intact so it does not hide unrelated later errors or
    create a negative size. Naming the end rather than the whole array is what keeps this precise in
    both directions: a reference taken from the end that goes is the same cell the pop destroys and
    is reported, while a reference from the other end is a different cell and is not. The two
    coincide only when the container is known to hold one element, which is when they really are the
    same object. Forgetting the array afterwards leaves the surviving elements reachable from the
    caller's references but not from the container, so the next [front()] names a cell of the new
    array instead of one that has shifted.

    Without a model the implementation is analysed instead, and a second pop on a list then reports
    a use-after-lifetime: unlinking a node writes the node's successor through the node's own back
    link, which is the sentinel when the node is the first one, but the two cannot be related, so
    the sentinel keeps pointing at the node the pop goes on to destroy. *)
let pop ~which container_f this container ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let hist = Hist.single_call path location desc in
  let cause = Invalidation.StdContainer (container, container_f) in
  let<++> astate =
    let=* astate, (size, _) = Collection.to_internal_size_deref path Read location this astate in
    if PulseArithmetic.is_known_zero astate size then Sat (Ok astate)
    else
      let** astate = PulseArithmetic.and_positive size astate in
      let** astate, index = index_of_end which path location this astate in
      let=* astate, elem = Collection.element path location this index astate in
      let astate = invalidate_element path location cause elem astate in
      let=* astate =
        PulseOperations.havoc_deref_field path location this Collection.field hist astate
      in
      Collection.decrease_size path location this ~desc astate
  in
  astate


(** [operator[]] and [at()] of maps return a reference to the mapped value of an element;
    [operator[]] inserts an element if needed *)
let mapped_value_reference ~inserts ~desc this : model_no_non_disj =
 fun {path; location; callee_procname; ret= ret_id, _} astate ->
  let event = Hist.call_event path location desc in
  let<++> astate =
    let=* astate =
      if inserts then
        change_keys callee_procname path location (Hist.single_event event) this astate
      else Ok astate
    in
    let=* astate, elem = fresh_element path location this astate in
    let=* astate, (value, hist) =
      match Procname.get_class_type_name callee_procname with
      | Some (CppClass {template_spec_info= Template {args= TType key_t :: TType value_t :: _}}) ->
          PulseOperations.eval_access path Read location elem
            (GenericMapCollection.pair_second_access key_t value_t)
            astate
      | _ ->
          Ok (astate, elem)
    in
    let astate =
      PulseOperations.write_id ret_id (value, Hist.add_event event hist) astate
      |> Decompiler.add_call_source value (Call callee_procname) [(this, StdTyp.void)]
    in
    if inserts then set_size_positive path location event this astate
    else assume_non_empty path location this astate
  in
  astate


(* the user-facing iterator classes of the modelled containers of libc++ and libstdc++, in [std] *)
let iterators =
  [ "__deque_iterator"
  ; "__hash_const_iterator"
  ; "__hash_map_const_iterator"
  ; "__hash_map_iterator"
  ; "__list_const_iterator"
  ; "__list_iterator"
  ; "__map_const_iterator"
  ; "__map_iterator"
  ; "__tree_const_iterator"
  ; "_Deque_iterator"
  ; "_List_const_iterator"
  ; "_List_iterator"
  ; "_Rb_tree_const_iterator"
  ; "_Rb_tree_iterator" ]


(* the iterator classes of the unordered containers of libstdc++, in [std::__detail] *)
let detail_iterators = ["_Node_const_iterator"; "_Node_iterator"]

let containers : (string * Invalidation.std_container) list =
  [ ("deque", Deque)
  ; ("list", List)
  ; ("map", Map)
  ; ("multimap", Multimap)
  ; ("multiset", Multiset)
  ; ("set", Set)
  ; ("unordered_map", UnorderedMap)
  ; ("unordered_multimap", UnorderedMultimap)
  ; ("unordered_multiset", UnorderedMultiset)
  ; ("unordered_set", UnorderedSet) ]


(* the containers whose element is a [std::pair] of a key and a mapped value *)
let is_map_like : Invalidation.std_container -> bool = function
  | Map | Multimap | UnorderedMap | UnorderedMultimap ->
      true
  | Deque | List | Multiset | Set | UnorderedMultiset | UnorderedSet ->
      false


let has_unique_keys : Invalidation.std_container -> bool = function
  | Map | Set | UnorderedMap | UnorderedSet ->
      true
  | Deque | List | Multimap | Multiset | UnorderedMultimap | UnorderedMultiset ->
      false


let is_iterator name =
  let name = strip_template_args name in
  List.mem iterators name ~equal:String.equal || List.mem detail_iterators name ~equal:String.equal


let container_of_name name =
  List.Assoc.find containers ~equal:String.equal (strip_template_args name)


let class_name (name : Typ.Name.t) =
  match name with
  | CppClass {name} ->
      QualifiedCppName.extract_last name
      |> Option.map ~f:(fun (last, _) -> strip_template_args last)
  | _ ->
      None


let callee_class_name callee_procname =
  Procname.get_class_type_name callee_procname |> Option.bind ~f:class_name


(** the iterator returned by a call whose last argument is [ret], directly or as the [first] field
    of a [std::pair] *)
let returned_iterator path location event (ret : _ FuncArg.t option) astate =
  let is_iterator_typ (typ : Typ.t) =
    match typ.desc with
    | Tstruct name ->
        Option.exists (class_name name) ~f:is_iterator
    | _ ->
        false
  in
  match ret with
  | Some {arg_payload= ret; typ= {desc= Tptr (typ, _)}} when is_iterator_typ typ ->
      Some (Ok (astate, ret))
  | Some
      { arg_payload= ret
      ; typ=
          { desc=
              Tptr
                ( { desc=
                      Tstruct
                        (CppClass {template_spec_info= Template {args= TType iter_typ :: _}} as pair)
                  }
                , _ ) } }
    when Option.exists (class_name pair) ~f:(String.equal "pair") && is_iterator_typ iter_typ ->
      Some
        (let* astate =
           PulseOperations.write_deref_field path location ~ref:ret (Fieldname.make pair "second")
             ~obj:(AbstractValue.mk_fresh (), Hist.single_event event)
             astate
         in
         PulseOperations.eval_access path Read location ret
           (FieldAccess (Fieldname.make pair "first"))
           astate )
  | _ ->
      None


(** [equal_range] returns the pair of iterators that delimits the elements with a given key. Both
    halves are iterators into the container, and both have to be bound to it: the mapped value of a
    map entry is assigned through exactly such an iterator, and without this the value stored is
    reachable from nothing. *)
let equal_range this (ret : _ FuncArg.t) container ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let event = Hist.call_event path location desc in
  let<++> astate =
    match ret with
    | {arg_payload= pair; typ= {desc= Tptr ({desc= Tstruct (CppClass _ as pair_name)}, _)}}
      when Option.exists (class_name pair_name) ~f:(String.equal "pair") ->
        let has_token = has_token container in
        let bind_half field astate =
          let=* astate, iter =
            PulseOperations.eval_access path Read location pair
              (FieldAccess (Fieldname.make pair_name field))
              astate
          in
          bind_iterator ~which:Unspecified ~has_token path location event this iter astate
        in
        let** astate = bind_half "first" astate in
        bind_half "second" astate
    | _ ->
        Sat (Ok astate)
  in
  astate


(** the base iterator a [std::reverse_iterator] is built on, which both standard libraries keep in a
    member called [current] *)
let reverse_iterator_current path location (ret : _ FuncArg.t) astate =
  match ret with
  | {arg_payload= rev; typ= {desc= Tptr ({desc= Tstruct (CppClass _ as rev_name)}, _)}}
    when Option.exists (class_name rev_name) ~f:(String.equal "reverse_iterator") ->
      Some
        (PulseOperations.eval_access path Read location rev
           (FieldAccess (Fieldname.make rev_name "current"))
           astate )
  | _ ->
      None


(** [rbegin] and [rend] return a [std::reverse_iterator] over [end()] and over [begin()]
    respectively. Only that base iterator needs binding: the library's own [operator*] copies it,
    steps it back and dereferences it, and those three are modelled already, so reverse iteration
    needs no model of its own. Without this the base is produced by the containers' internal trees
    and arrays, which are not modelled, and a value stored through a reverse iterator is reachable
    from nothing. *)
let reverse_begin_or_end ~over_end this ret container ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let event = Hist.call_event path location desc in
  let has_token = has_token container in
  let<++> astate =
    match reverse_iterator_current path location ret astate with
    | None ->
        Sat (Ok astate)
    | Some current ->
        let=* astate, iter = current in
        if over_end then
          let** astate, end_value = eval_end path location this astate in
          Sat (make_iterator ~has_token path location event this iter end_value astate)
        else bind_iterator ~which:Unspecified ~has_token path location event this iter astate
  in
  astate


(** insertions into a [std::deque] invalidate all its iterators; references to its elements are not
    invalidated, which is only right for insertions at either end *)
let deque_insertion deque_f ~ret ~desc this args : model_no_non_disj =
 fun {path; location; ret= ret_id, _} astate ->
  let event = Hist.call_event path location desc in
  let<++> astate =
    let astate =
      PulseOperations.invalidate_deref_access path location
        (StdContainer (Deque, deque_f))
        this (FieldAccess token_field) astate
    in
    let=* astate =
      PulseOperations.havoc_deref_field path location this token_field (Hist.single_event event)
        astate
    in
    let** astate = set_size_positive path location event this astate in
    match ret with
    | `Reference ->
        let=+ astate, (elem, hist) = fresh_element path location this astate in
        Ok (PulseOperations.write_id ret_id (elem, Hist.add_event event hist) astate)
    | `Iterator -> (
      match returned_iterator path location event (List.last args) astate with
      | Some result ->
          let=* astate, ret_iter = result in
          let=* astate, elem = fresh_element path location this astate in
          Sat (make_iterator ~has_token:true path location event this ret_iter elem astate)
      | None ->
          Sat (Ok astate) )
    | `Nothing ->
        Sat (Ok astate)
  in
  astate


(** The types an element of the container is made of: the key and the mapped value of a map-like
    container, whose element is a pair, the element type itself for every other container. *)
let element_component_types container callee_procname =
  match Procname.get_class_type_name callee_procname with
  | Some (CppClass {template_spec_info= Template {args= TType key_t :: rest}}) -> (
    match rest with
    | Typ.TType value_t :: _ when is_map_like container ->
        [key_t; value_t]
    | _ ->
        [key_t] )
  | _ ->
      []


(** Whether destroying the container reclaims everything its elements hold: every part of an element
    that can hold memory is an object whose destructor runs, and at least one of them does
    something. A raw pointer frees nothing when it dies -- that is exactly the leak the destructor
    model is there to find -- so one anywhere in the element answers no; an integer holds nothing
    either way. *)
let elements_reclaim_what_they_hold tenv container callee_procname =
  let components = element_component_types container callee_procname in
  let destroys (typ : Typ.t) =
    match typ.desc with
    | Tstruct class_name ->
        PulseModelsCpp.has_destructor_effects tenv class_name
    | _ ->
        false
  in
  let holds_nothing (typ : Typ.t) = match typ.desc with Tptr _ | Tstruct _ -> false | _ -> true in
  List.exists components ~f:destroys
  && List.for_all components ~f:(fun typ -> destroys typ || holds_nothing typ)


(** Destroying a container destroys its elements, and the destructor of an element is what reclaims
    whatever that element holds: a [std::unique_ptr], a [std::string], a JSON value that frees a
    pointer held in a union by its type tag. This model cannot run those destructors, there being no
    bound on the number of elements, but it must not claim the opposite either. Invalidating the
    elements while leaving the allocation on what they hold does claim it: the memory loses its last
    root when the container dies and is reported leaked, a leak the program does not have. An
    unmodelled destructor never reported one: the unknown effect of such a call deallocates
    everything reachable from the container, an unknown callee being free to release it. Take that
    effect here too, for a container whose elements reclaim what they hold, and record it as an
    unknown effect so that a caller applies it to what IT can reach. That last part is what the
    common case needs: a container is usually destroyed inside the destructor of whatever holds it,
    where none of its elements are known yet. A container of raw pointers reclaims nothing and gets
    none of this, so it still reports the leak, which is what invalidating the elements is for. *)
let reclaim_destroyed_elements tenv container callee_procname path location ~desc array astate =
  if not (elements_reclaim_what_they_hold tenv container callee_procname) then astate
  else
    let hist = Hist.single_call path location desc in
    AbductiveDomain.apply_unknown_effect hist (fst array) astate
    |> AddressAttributes.add_all (fst array)
         (Attributes.singleton (Attribute.UnknownEffect (CallEvent.Call callee_procname, hist)))


(** A node-based container owns its elements, so destroying it invalidates them. Without this a
    value tied to an element stays reachable for ever, and a local container holding the only owner
    of an allocation no longer looks like a leak. [std::vector] has had this since its [~vector]
    model; this brings the node-based containers to the same footing. *)
let destructor this container ~desc : model_no_non_disj =
 fun {path; location; callee_procname; analysis_data= {tenv}} astate ->
  let cause = Invalidation.StdContainer (container, Destructor) in
  let<+> astate, array = Collection.eval path NoAccess location this astate in
  let addresses =
    AbductiveDomain.reachable_addresses_from
      ~edge_filter:(function Access.FieldAccess _ | ArrayAccess _ -> true | Dereference -> false)
      (Seq.return (fst array))
      astate `Post
  in
  (* invalidate first: the unknown effect havocs the edges to the elements, but a use-after-death
     is reported against the element address an iterator already holds, which keeps its
     invalidation *)
  let astate =
    AbstractValue.Set.fold
      (fun addr astate ->
        PulseOperations.invalidate path UntraceableAccess location cause (addr, snd array) astate )
      addresses astate
  in
  reclaim_destroyed_elements tenv container callee_procname path location ~desc array astate


(** What one argument of an insertion stores, read through its reference: a scalar directly, both
    halves of a pair, since an entry of a map-like container is a pair and EITHER half can be an
    owner, and any other object as a whole. [const Key] makes the key object const, not whatever it
    points to, so a [std::map<Owner*, int>] owns through its key. *)
let inserted_owners_of_arg path location (arg : _ FuncArg.t) astate =
  let is_scalar typ = Typ.is_int typ || Typ.is_pointer typ in
  match arg with
  | { FuncArg.arg_payload
    ; typ= {Typ.desc= Tptr (value_typ, (Pk_lvalue_reference | Pk_rvalue_reference))} }
    when is_scalar value_typ ->
      let+ astate, v =
        PulseOperations.eval_access path Read location arg_payload Dereference astate
      in
      (astate, [v])
  | { FuncArg.arg_payload
    ; typ=
        { Typ.desc=
            Tptr
              ( {desc= Tstruct (CppClass _ as pair_name)}
              , (Pk_lvalue_reference | Pk_rvalue_reference) ) } }
    when Option.exists (class_name pair_name) ~f:(String.equal "pair") ->
      let read_half astate half =
        let* astate, field =
          PulseOperations.eval_access path Read location arg_payload
            (FieldAccess (Fieldname.make pair_name half))
            astate
        in
        PulseOperations.eval_access path Read location field Dereference astate
      in
      let* astate, first = read_half astate "first" in
      let+ astate, second = read_half astate "second" in
      (astate, [first; second])
  | { FuncArg.arg_payload
    ; typ= {Typ.desc= Tptr ({desc= Tstruct _}, (Pk_lvalue_reference | Pk_rvalue_reference))} } ->
      (* An object the model cannot take apart: [std::unique_ptr] and the other owning wrappers,
         which is what a map of owners is emplaced from. Tie the object itself -- its address,
         since that is what its fields hang off, unlike a scalar, whose value is behind the
         reference -- so that what it owns stays reachable from the container. Dropping it instead
         leaves that memory reachable from nothing and reports it leaked in the caller, which an
         unmodelled insertion never did: the unknown effect of the call lets the callee take
         ownership. A model that summarises the call and silently forgets a retained owner is
         strictly less sound than having no model at all. *)
      Ok (astate, [arg_payload])
  | _ ->
      Ok (astate, [])


(** What an insertion stores: every argument before the slot the return value is written to. The key
    of a map-like container is inserted as its own argument, so it is read here too. Without this an
    inserted value is reachable from nothing and an owner handed to the container looks leaked in
    its caller. The container's destructor is what reclaims it when the container dies. *)
let inserted_owners path location args astate =
  let inserted = match List.rev args with [value] -> [value] | _ret :: rest -> rest | [] -> [] in
  PulseResult.list_fold (List.rev inserted) ~init:(astate, []) ~f:(fun (astate, owners) arg ->
      let+ astate, more = inserted_owners_of_arg path location arg astate in
      (astate, owners @ more) )


(** what an insertion stores stays reachable from the container. Each owner gets an element of its
    own rather than sharing one: the model only has to keep them reachable, and the halves of a map
    entry are separate owners. *)
let write_inserted_into path location this elem args astate =
  let* astate, inserted = inserted_owners path location args astate in
  match inserted with
  | [] ->
      Ok astate
  | first :: rest ->
      let* astate = PulseOperations.write_deref path location ~ref:elem ~obj:first astate in
      PulseResult.list_fold rest ~init:astate ~f:(fun astate v ->
          let* astate, elem = fresh_element path location this astate in
          PulseOperations.write_deref path location ~ref:elem ~obj:v astate )


(** insertions into a node-based container invalidate nothing; one that returns an iterator inserts
    an element, or finds an equal one *)
let node_insertion ~desc this args : model_no_non_disj =
 fun {path; location; callee_procname} astate ->
  let event = Hist.call_event path location desc in
  let<++> astate =
    let=* astate = forget_ordered_map_cache ~insertion:true path location this astate in
    let=* astate =
      change_keys callee_procname path location (Hist.single_event event) this astate
    in
    match returned_iterator path location event (List.last args) astate with
    | Some result ->
        let=* astate, ret_iter = result in
        let=* astate, elem = fresh_element path location this astate in
        let=* astate = write_inserted_into path location this elem args astate in
        let=* astate =
          make_iterator ~has_token:false path location event this ret_iter elem astate
        in
        set_size_positive path location event this astate
    | None ->
        let=* astate, elem = fresh_element path location this astate in
        let=* astate = write_inserted_into path location this elem args astate in
        let=* astate =
          PulseOperations.havoc_deref_field path location this Collection.size_field
            (Hist.single_event event) astate
        in
        Sat (Ok astate)
  in
  astate


let callee_desc callee_procname class_name =
  desc class_name (strip_template_args (Procname.get_method callee_procname))


let on_iterator model : model_no_non_disj =
 fun ({callee_procname} as model_data) astate ->
  let iterator = callee_class_name callee_procname |> Option.value ~default:"" in
  model
    ~has_token:(List.mem ["__deque_iterator"; "_Deque_iterator"] iterator ~equal:String.equal)
    ~keyed:(is_keyed_iterator iterator)
    ~desc:(callee_desc callee_procname iterator)
    model_data astate


let on_container model : model_no_non_disj =
 fun ({callee_procname} as model_data) astate ->
  let class_name = callee_class_name callee_procname |> Option.value ~default:"" in
  match container_of_name class_name with
  | Some container ->
      model container ~desc:(callee_desc callee_procname class_name) model_data astate
  | None ->
      Logging.die InternalError "%a is not a method of a modelled container" Procname.pp
        callee_procname


module OrderedMap = struct
  let complete_field = ordered_map_complete_field

  let key_field prefix key =
    Fieldname.make PulseOperations.pulse_model_type (prefix ^ IntLit.to_string key)


  let node_key key = key_field "__infer_ordered_map_node_" key

  let present_key key = key_field "__infer_ordered_map_present_" key

  let lookup_valid_key key = key_field "__infer_ordered_map_lookup_valid_" key

  let is_std_type last = function
    | {Typ.desc= Tstruct (CppClass {name})} ->
        String.is_prefix (QualifiedCppName.to_qual_string name) ~prefix:"std::"
        && Option.exists (QualifiedCppName.extract_last name) ~f:(fun (name, _) ->
            String.equal (strip_template_args name) last )
    | _ ->
        false


  (* No equivalence of user-defined comparators, or constructor callbacks, is assumed. *)
  let supports callee =
    match Procname.get_class_type_name callee with
    | Some
        (CppClass
           { template_spec_info=
               Template {args= [TType key; TType value; TType compare; TType allocator]} } ) ->
        let compares_keys =
          match compare.Typ.desc with
          | Tstruct (CppClass {template_spec_info= Template {args= [TType compared]}}) ->
              Typ.equal compared key
          | _ ->
              false
        in
        let allocates_values =
          match allocator.Typ.desc with
          | Tstruct (CppClass {template_spec_info= Template {args= [TType pair]}}) -> (
              is_std_type "pair" pair
              &&
              match pair.Typ.desc with
              | Tstruct
                  (CppClass
                     {template_spec_info= Template {args= [TType alloc_key; TType alloc_value]}} )
                ->
                  Typ.equal alloc_key (Typ.set_to_const key) && Typ.equal alloc_value value
              | _ ->
                  false )
          | _ ->
              false
        in
        Typ.is_int key
        && (Typ.is_int value || Typ.is_pointer value)
        && is_std_type "less" compare && compares_keys && is_std_type "allocator" allocator
        && allocates_values
    | _ ->
        false


  let edge astate addr field = Memory.find_edge_opt (fst addr) (FieldAccess field) astate

  let cache this astate =
    edge astate this ordered_map_cache_field
    |> Option.bind ~f:(fun cell -> Memory.find_edge_opt (fst cell) Dereference astate)


  let flag astate cache field =
    edge astate cache field
    |> Option.bind ~f:(fun (v, _) -> PulseArithmetic.as_constant_q astate v)
    |> Option.map ~f:(fun q -> not (Q.equal q Q.zero))


  let write_flag path location cache field flag astate =
    let astate, value =
      PulseArithmetic.absval_of_int astate (IntLit.of_int (if flag then 1 else 0))
    in
    Memory.add_edge path cache (FieldAccess field) (value, snd cache) location astate


  let key_value path location (key : _ FuncArg.t) astate =
    let* astate, (value, _) =
      if Typ.is_pointer key.typ then
        PulseOperations.eval_access path Read location key.arg_payload Dereference astate
      else Ok (astate, key.arg_payload)
    in
    let constant =
      PulseArithmetic.as_constant_q astate value
      |> Option.bind ~f:(fun q ->
          Option.some_if (Z.equal (Q.den q) Z.one) (IntLit.of_big_int (Q.num q)) )
    in
    Ok (astate, constant)


  let is_empty path location this astate =
    let+ astate, (size, _) = Collection.to_internal_size_deref path Read location this astate in
    (astate, PulseArithmetic.is_known_zero astate size)


  let presence path location this key astate =
    let* astate, empty = is_empty path location this astate in
    let known =
      match cache this astate with
      | None ->
          Option.some_if empty false
      | Some cache -> (
        match edge astate cache (node_key key) with
        | Some (node, _)
          when AddressAttributes.is_end_of_collection node astate
               && Option.value (flag astate cache (lookup_valid_key key)) ~default:false ->
            Some false
        | _ -> (
          match flag astate cache (present_key key) with
          | Some _ as known ->
              known
          | None ->
              Option.some_if
                (empty || Option.value (flag astate cache complete_field) ~default:false)
                false ) )
    in
    Ok (astate, known)


  let ensure_cache path location event this astate =
    match cache this astate with
    | Some cache ->
        Ok (astate, cache)
    | None ->
        let* astate, empty = is_empty path location this astate in
        let cache = (AbstractValue.mk_fresh (), Hist.single_event event) in
        (* This is analysis-only lookup state, not an observable write to a user's map. *)
        let astate, cell = Memory.eval_edge this (FieldAccess ordered_map_cache_field) astate in
        let astate =
          AbductiveDomain.set_post_edges (fst cell)
            (UnsafeMemory.Edges.add Dereference cache UnsafeMemory.Edges.empty)
            astate
          |> AddressAttributes.initialize (fst cell)
        in
        Ok (write_flag path location cache complete_field empty astate, cache)


  let existing_node this key astate =
    cache this astate |> Option.bind ~f:(fun c -> edge astate c (node_key key))


  let live_node this key astate =
    existing_node this key astate
    |> Option.filter ~f:(fun (node, _) ->
        (not (AddressAttributes.is_end_of_collection node astate))
        && AddressAttributes.find_opt `Post node astate
           |> Option.bind ~f:Attributes.get_invalid
           |> Option.is_none )


  let value_reference path location callee elem astate =
    match Procname.get_class_type_name callee with
    | Some (CppClass {template_spec_info= Template {args= TType key_t :: TType value_t :: _}}) ->
        PulseOperations.eval_access path Read location elem
          (GenericMapCollection.pair_second_access key_t value_t)
          astate
    | _ ->
        Ok (astate, elem)


  let new_node path location event callee this key ~initialize astate =
    let=* astate, cache = ensure_cache path location event this astate in
    let=* astate, elem = fresh_element path location this astate in
    (* The cache is only lookup evidence. Nodes remain owned by the collection after that
       evidence is forgotten, so clear() still invalidates previously returned references. *)
    let astate = Memory.add_edge path cache (FieldAccess (node_key key)) elem location astate in
    let astate = write_flag path location cache (present_key key) true astate in
    let=* astate, value = value_reference path location callee elem astate in
    let=* astate =
      if initialize then
        let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
        PulseOperations.write_deref path location ~ref:value ~obj:(zero, snd elem) astate
      else Ok astate
    in
    let** astate, endpoint = eval_end path location this astate in
    let++ astate =
      PulseArithmetic.and_not_equal
        (AbstractValueOperand (fst elem))
        (AbstractValueOperand (fst endpoint))
        astate
    in
    (astate, elem)


  let mapped_reference ~inserts this (key : _ FuncArg.t) : model_no_non_disj =
   fun ({path; location; callee_procname; ret= ret_id, _} as model_data) astate ->
    let desc = callee_desc callee_procname "map" in
    let event = Hist.call_event path location desc in
    let<*> astate, constant = key_value path location key astate in
    match constant with
    | None ->
        let<*> astate, unknown_key =
          if Typ.is_pointer key.typ then
            PulseOperations.eval_access path Read location key.arg_payload Dereference astate
          else Ok (astate, key.arg_payload)
        in
        (* Return the actual cached reference when keys match. Acquiring a reference is not a
           write; the caller's subsequent store must update the corresponding cached value. *)
        let targets =
          match cache this astate with
          | None ->
              []
          | Some cache ->
              Memory.fold_edges (fst cache) astate ~init:[] ~f:(fun targets (access, elem) ->
                  match access with
                  | FieldAccess field
                    when String.is_prefix (Fieldname.get_field_name field)
                           ~prefix:"__infer_ordered_map_node_"
                         && (not (AddressAttributes.is_end_of_collection (fst elem) astate))
                         && Option.is_none
                              ( AddressAttributes.find_opt `Post (fst elem) astate
                              |> Option.bind ~f:Attributes.get_invalid ) ->
                      let text =
                        String.chop_prefix_exn (Fieldname.get_field_name field)
                          ~prefix:"__infer_ordered_map_node_"
                      in
                      let constant = IntLit.of_big_int (Z.of_string text) in
                      if Option.value (flag astate cache (present_key constant)) ~default:false then
                        (constant, elem) :: targets
                      else targets
                  | _ ->
                      targets )
        in
        let matches =
          List.concat_map targets ~f:(fun (constant, elem) ->
              let<**> astate =
                PulseArithmetic.and_equal
                  (AbstractValueOperand (fst unknown_key))
                  (ConstOperand (Cint constant)) astate
              in
              let<+> astate, (value, hist) =
                value_reference path location callee_procname elem astate
              in
              PulseOperations.write_id ret_id (value, Hist.add_event event hist) astate
              |> Decompiler.add_call_source value (Call callee_procname) [(this, StdTyp.void)] )
        in
        let fallback =
          let<**> astate =
            List.fold targets ~init:(Sat (Ok astate)) ~f:(fun result (constant, _) ->
                let** astate = result in
                PulseArithmetic.and_not_equal
                  (AbstractValueOperand (fst unknown_key))
                  (ConstOperand (Cint constant)) astate )
          in
          let<*> astate =
            if inserts then forget_ordered_map_cache ~insertion:true path location this astate
            else Ok astate
          in
          mapped_value_reference ~inserts ~desc this model_data astate
        in
        matches @ fallback
    | Some key -> (
        let<*> astate, known = presence path location this key astate in
        (* a key known to be present is not inserted again *)
        let<*> astate =
          if inserts && not (Option.equal Bool.equal known (Some true)) then
            change_keys callee_procname path location (Hist.single_event event) this astate
          else Ok astate
        in
        let finish known existing astate =
          let<**> astate, elem =
            match existing with
            | Some elem ->
                Sat (Ok (astate, elem))
            | None ->
                new_node path location event callee_procname this key
                  ~initialize:(inserts && Option.equal Bool.equal known (Some false))
                  astate
          in
          let astate =
            match cache this astate with
            | Some cache when inserts ->
                write_flag path location cache (present_key key) true astate
            | _ ->
                astate
          in
          let<**> astate =
            if not inserts then Sat (Ok astate)
            else if Option.equal Bool.equal known (Some false) then
              Collection.increase_size path location this ~desc astate
            else if Option.equal Bool.equal known (Some true) then Sat (Ok astate)
            else set_size_positive path location event this astate
          in
          let<+> astate, (value, hist) =
            value_reference path location callee_procname elem astate
          in
          PulseOperations.write_id ret_id (value, Hist.add_event event hist) astate
          |> Decompiler.add_call_source value (Call callee_procname) [(this, StdTyp.void)]
        in
        match (live_node this key astate, known) with
        | Some probe, None ->
            (* A prior unknown find may have returned end(). Keep the saved iterator's identity
               on the hit path, and create a different, initialized node on the miss path. *)
            let<**> astate, endpoint = eval_end path location this astate in
            let hit =
              let<**> astate =
                PulseArithmetic.and_not_equal
                  (AbstractValueOperand (fst probe))
                  (AbstractValueOperand (fst endpoint))
                  astate
              in
              finish (Some true) (Some probe) astate
            in
            let miss =
              let<**> astate =
                PulseArithmetic.and_equal
                  (AbstractValueOperand (fst probe))
                  (AbstractValueOperand (fst endpoint))
                  astate
              in
              finish (Some false) None astate
            in
            hit @ miss
        | Some elem, Some true ->
            finish known (Some elem) astate
        | _ ->
            finish known None astate )


  let find this key_arg iter : model_no_non_disj =
   fun ({path; location; callee_procname} as model_data) astate ->
    let desc = callee_desc callee_procname "map" in
    let event = Hist.call_event path location desc in
    let<*> astate, constant = key_value path location key_arg astate in
    match constant with
    | None ->
        find_key this key_arg iter Map ~desc model_data astate
    | Some key ->
        let<**> astate, presence_term =
          key_presence path location callee_procname this key_arg astate
        in
        let<*> astate, known = presence path location this key astate in
        let<**> astate, elem =
          if Option.equal Bool.equal known (Some false) then eval_end path location this astate
          else
            Sat
              ( match live_node this key astate with
              | Some elem ->
                  Ok (astate, elem)
              | None ->
                  let* astate, elem = fresh_element path location this astate in
                  let+ astate, cache = ensure_cache path location event this astate in
                  (* A successful lookup gives a node identity, not an insertion or a proof of
                     closed-world membership/cardinality on an input map. *)
                  ( Memory.add_edge path cache (FieldAccess (node_key key)) elem location astate
                    |> write_flag path location cache (lookup_valid_key key) true
                  , elem ) )
        in
        let<+> astate =
          make_iterator ?presence:presence_term ~has_token:false path location event this iter elem
            astate
        in
        astate


  let erase (this : _ FuncArg.t) (key : _ FuncArg.t) : model_no_non_disj =
   fun ({path; location; callee_procname; ret= ret_id, _} as model_data) astate ->
    let desc = callee_desc callee_procname "map" in
    let<*> astate =
      change_keys callee_procname path location
        (Hist.single_call path location desc)
        this.arg_payload astate
    in
    let<*> astate, constant = key_value path location key astate in
    match constant with
    | None ->
        let<*> astate, empty = is_empty path location this.arg_payload astate in
        if empty then Basic.return_int ~desc 0L model_data astate
        else
          let<*> astate = forget_ordered_map_cache path location this.arg_payload astate in
          Basic.skipped_known_call [this; key] model_data astate
    | Some key ->
        let<*> astate, known = presence path location this.arg_payload key astate in
        let astate =
          match live_node this.arg_payload key astate with
          | Some elem ->
              invalidate_element path location (StdContainer (Map, Erase)) elem astate
          | None ->
              astate
        in
        let astate =
          match cache this.arg_payload astate with
          | Some cache ->
              write_flag path location cache (present_key key) false astate
          | None ->
              astate
        in
        let<**> astate =
          match known with
          | Some true ->
              Collection.decrease_size path location this.arg_payload ~desc astate
          | Some false ->
              Sat (Ok astate)
          | None ->
              Sat
                (PulseOperations.havoc_deref_field path location this.arg_payload
                   Collection.size_field
                   (Hist.single_call path location desc)
                   astate )
        in
        let astate, count =
          match known with
          | Some present ->
              PulseArithmetic.absval_of_int astate (IntLit.of_int (if present then 1 else 0))
          | None ->
              (astate, AbstractValue.mk_fresh ())
        in
        Basic.ok_continue
          (PulseOperations.write_id ret_id (count, Hist.single_call path location desc) astate)


  let clear this : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    let astate =
      match cache this astate with
      | None ->
          astate
      | Some cache ->
          Memory.fold_edges (fst cache) astate ~init:astate ~f:(fun astate (access, elem) ->
              match access with
              | FieldAccess field
                when String.is_prefix (Fieldname.get_field_name field)
                       ~prefix:"__infer_ordered_map_node_"
                     && not (AddressAttributes.is_end_of_collection (fst elem) astate) ->
                  invalidate_element path location (StdContainer (Map, Clear)) elem astate
              | _ ->
                  astate )
    in
    let<*> astate = forget_ordered_map_cache path location this astate in
    clear this Map ~desc:"std::map::clear()" model_data astate
end

(** a constructor whose body is translated, eg from headers under the project root, runs instead of
    the model: the other translated methods read the fields that it sets. The size is then unknown,
    as these methods do not maintain it. *)
let is_move_constructor callee_procname =
  List.nth (IRAttributes.load_formal_types callee_procname) 1
  |> Option.exists ~f:Typ.is_rvalue_reference


(** a node container moved from another one takes over its elements, as [std::vector]'s constructor
    already does, and leaves the source empty. Without the transfer a container returned by value,
    or one holding another, loses what its elements own and the owner looks leaked in the caller;
    without emptying the source, destroying the moved-from container invalidates the elements the
    destination now owns. *)
let move_constructor ~desc this other : model_no_non_disj =
 fun {path; location; callee_procname} astate ->
  let<*> astate =
    let hist = Hist.single_call path location desc in
    let* astate = change_keys callee_procname path location hist this astate in
    change_keys callee_procname path location hist other astate
  in
  let<*> astate, other_array =
    PulseOperations.eval_deref_access path Read location other (FieldAccess Collection.field) astate
  in
  let<*> astate, other_size = Collection.to_internal_size_deref path Read location other astate in
  let<*> astate =
    PulseOperations.write_deref_field path location ~ref:this Collection.size_field ~obj:other_size
      astate
  in
  let<*> astate =
    PulseOperations.write_deref_field path location ~ref:this Collection.field
      ~obj:(fst other_array, Hist.add_call path location desc (snd other_array))
      astate
  in
  (* the elements belong to [this] now: leave [other] empty, as [std::vector] does, so that
     destroying it does not invalidate what [this] holds *)
  let<*> astate =
    PulseOperations.havoc_deref_field path location other Collection.field
      (Hist.single_call path location desc)
      astate
  in
  let<++> astate =
    Collection.assign_size_constant path location other ~constant:IntLit.zero ~desc astate
  in
  astate


let model_error_result error non_disj =
  ([PulseResult.map error ~f:ExecutionDomain.continue], non_disj)


let is_translated callee_procname =
  Option.exists (IRAttributes.load callee_procname) ~f:(fun {ProcAttributes.is_defined} ->
      is_defined )


(** a container constructed where another one lived does not hold the keys of that one *)
let default_constructor ({FuncArg.arg_payload= this; typ} : _ FuncArg.t) : model =
 fun ({analysis_data; path; location; callee_procname; ret} as model_data) astate non_disj ->
  let is_translated = is_translated callee_procname in
  let new_epoch =
    change_keys callee_procname path location
      (Hist.single_call path location "constructor")
      this astate
  in
  match new_epoch with
  | (Recoverable _ | FatalError _) as error ->
      model_error_result error non_disj
  | Ok astate when is_translated ->
      let astates, non_disj, _, _ =
        PulseCallOperations.call analysis_data path location callee_procname ~ret
          ~actuals:[(this, typ)]
          ~formals_opt:None ResolvedCall CallFlags.default astate non_disj
      in
      (astates, non_disj)
  | Ok astate ->
      ( on_container (fun _ ~desc -> Collection.default_constructor ~desc this) model_data astate
      , non_disj )


(** the arguments that the translated callee takes by non-const reference to a container that
    [tracks_keys], such as the other container of [swap()] and [merge()], or the source of a move
    assignment; [args] are the arguments from the formal at [first_formal] on *)
let is_mutable_tracked_container (typ : Typ.t) =
  match typ.desc with
  | Tptr ({desc= Tstruct name; quals}, _) ->
      (not (Typ.is_const quals)) && has_tracked_keys name
  | _ ->
      false


let mutable_tracked_containers ~first_formal callee_procname args =
  let formals = IRAttributes.load_formal_types callee_procname in
  List.filteri args ~f:(fun i _ ->
      List.nth formals (first_formal + i) |> Option.exists ~f:is_mutable_tracked_container )


(** [merge()] moves keys out of its argument, which can be a container of another type than [this]
    and track its keys when [this] does not *)
let takes_mutable_tracked_container callee_procname =
  List.tl (IRAttributes.load_formal_types callee_procname)
  |> Option.exists ~f:(List.exists ~f:is_mutable_tracked_container)


(** A translated call that can insert or erase keys and has no model of its own applies its summary
    as it would without a model, after a new epoch of the keys of the containers in [changed]: the
    library's body changes the library's own fields and never the epoch. The new epoch is not left
    to the models the body reaches, as the summary need not keep every path of the body that does.
*)
let call_in_new_epochs changed actuals : model =
 fun {analysis_data; path; location; callee_procname; ret; call_flags} astate non_disj ->
  let hist = Hist.single_call path location (Procname.to_simplified_string callee_procname) in
  match
    PulseResult.list_fold changed ~init:astate ~f:(fun astate {FuncArg.arg_payload} ->
        new_keys_epoch path location hist arg_payload astate )
  with
  | (Recoverable _ | FatalError _) as error ->
      model_error_result error non_disj
  | Ok astate ->
      let actuals = List.map actuals ~f:(fun {FuncArg.arg_payload; typ} -> (arg_payload, typ)) in
      let formals_opt =
        Option.map (IRAttributes.load callee_procname) ~f:ProcAttributes.get_pvar_formals
      in
      let astates, non_disj, _, _ =
        PulseCallOperations.call analysis_data path location callee_procname ~ret ~actuals
          ~formals_opt ResolvedCall call_flags astate non_disj
      in
      (astates, non_disj)


(** the methods without a model of their own that can insert or erase keys, such as [erase(key)] or
    [swap()], change the keys of [this], and of the containers they take by non-const reference *)
let change_keys_then_call (this : _ FuncArg.t) args : model =
 fun ({callee_procname} as model_data) astate non_disj ->
  call_in_new_epochs
    ( (if tracks_keys callee_procname then [this] else [])
    @ mutable_tracked_containers ~first_formal:1 callee_procname args )
    (this :: args) model_data astate non_disj


(** [std::erase_if] erases keys of its container, through the container's [erase] *)
let erase_if_then_call container args : model =
 fun ({callee_procname} as model_data) astate non_disj ->
  call_in_new_epochs
    (mutable_tracked_containers ~first_formal:0 callee_procname [container])
    (container :: args) model_data astate non_disj


let matchers : matcher list =
  let open ProcnameDispatcher.Call in
  let detail () = -"std" &:: "__detail" in
  let iterator_typs () =
    List.map iterators ~f:(fun iterator -> -"std" &:: iterator)
    @ List.map detail_iterators ~f:(fun iterator -> detail () &:: iterator)
  in
  let is_iterator _ name = is_iterator name in
  let is_container ?(f = fun _ -> true) _ name = Option.exists (container_of_name name) ~f in
  let is_container_move_constructor (_, procname) name =
    is_container () name && is_move_constructor procname
  in
  let ordered_map_method name =
    -"std"
    &::+ (fun (_, procname) name ->
    String.equal (strip_template_args name) "map" && OrderedMap.supports procname )
    &:: name
  in
  let ordered_map_matchers =
    [ ordered_map_method "operator[]" <>$ capt_arg_payload $+ capt_arg
      $--> OrderedMap.mapped_reference ~inserts:true
    ; ( ordered_map_method "find" <>$ capt_arg $+ capt_arg $+ capt_arg_payload
      $--> fun this key iter ->
      then_new_keys_epoch_if_mutable this (OrderedMap.find this.FuncArg.arg_payload key iter) )
    ; ordered_map_method "erase" <>$ capt_arg $+ capt_arg $--> OrderedMap.erase
    ; ordered_map_method "clear" <>$ capt_arg_payload $--> OrderedMap.clear ]
  in
  let iterator_matchers ~in_detail =
    let namespace () = if in_detail then detail () else -"std" in
    let iterator_method name = namespace () &::+ is_iterator &:: name in
    [ ( namespace () &::+ is_iterator &::+ is_iterator $ capt_arg_payload
      $+ capt_arg_payload_of_typ_exists (iterator_typs ())
      $--> fun this other -> on_iterator (Iterator.constructor this other) )
    ; ( iterator_method "operator=" <>$ capt_arg_payload $+ capt_arg_payload
      $--> fun this other -> on_iterator (Iterator.operator_assign this other) )
    ; ( iterator_method "operator*" <>$ capt_arg_payload
      $--> fun iter -> on_iterator (Iterator.operator_star iter) )
    ; ( iterator_method "operator->" <>$ capt_arg_payload
      $--> fun iter -> on_iterator (Iterator.operator_star iter) )
    ; ( iterator_method "operator++" <>$ capt_arg_payload
      $--> fun iter -> on_iterator (Iterator.operator_step `PlusPlus iter) )
    ; ( iterator_method "operator++" <>$ capt_arg_payload $+ any_arg $+ capt_arg_payload
      $--> fun iter ret_iter -> on_iterator (Iterator.operator_step_postfix `PlusPlus iter ret_iter)
      )
    ; ( iterator_method "operator--" <>$ capt_arg_payload
      $--> fun iter -> on_iterator (Iterator.operator_step `MinusMinus iter) )
    ; ( iterator_method "operator--" <>$ capt_arg_payload $+ any_arg $+ capt_arg_payload
      $--> fun iter ret_iter ->
      on_iterator (Iterator.operator_step_postfix `MinusMinus iter ret_iter) ) ]
  in
  (* the iterators of the unordered containers of libstdc++ are compared as their base class *)
  let comparison_matchers =
    let compared_typs () = (detail () &:: "_Node_iterator_base") :: iterator_typs () in
    List.concat_map
      [-"std"; detail ()]
      ~f:(fun namespace ->
        [ namespace &:: "operator=="
          $ capt_arg_of_typ_exists (compared_typs ())
          $+ capt_arg_of_typ_exists (compared_typs ())
          $--> Iterator.operator_compare `Equal ~desc:"iterator operator=="
        ; namespace &:: "operator!="
          $ capt_arg_of_typ_exists (compared_typs ())
          $+ capt_arg_of_typ_exists (compared_typs ())
          $--> Iterator.operator_compare `NotEqual ~desc:"iterator operator!=" ] )
  in
  let container_method ?f name = -"std" &::+ is_container ?f &:: name in
  let returns_iterator name model =
    container_method name <>$ capt_arg
    $+ capt_arg_payload_of_typ_exists (iterator_typs ())
    $--> fun this iter ->
    then_new_keys_epoch_if_mutable this (on_container (model this.FuncArg.arg_payload iter))
  in
  let is_node_based : Invalidation.std_container -> bool = function Deque -> false | _ -> true in
  (* the element of these is the value itself, so a one-argument [emplace] is an [insert]; the
     associative containers build a pair instead, and a multi-argument [emplace] builds the element
     from all of them, so neither is matched below *)
  let is_set_like : Invalidation.std_container -> bool = function
    | Multiset | Set | UnorderedMultiset | UnorderedSet ->
        true
    | Deque | List | Map | Multimap | UnorderedMap | UnorderedMultimap ->
        false
  in
  let container_matchers =
    [ returns_iterator "begin" (begin_or_find ~which:Front)
    ; returns_iterator "cbegin" (begin_or_find ~which:Front)
    ; returns_iterator "end" end_
    ; returns_iterator "cend" end_
      (* every container that has reverse iterators at all gets them: leaving one unmodelled
         would be a gap of exactly the kind this fixes, and the containers without them, the
         unordered ones, simply never match *)
    ]
    @ List.concat_map
        [("rbegin", true); ("crbegin", true); ("rend", false); ("crend", false)]
        ~f:(fun (method_name, over_end) ->
          [ ( container_method method_name <>$ capt_arg $+ capt_arg
            $--> fun this ret ->
            then_new_keys_epoch_if_mutable this
              (on_container (reverse_begin_or_end ~over_end this.FuncArg.arg_payload ret)) ) ] )
    @ [ ( container_method "erase" <>$ capt_arg_payload
        $+ capt_arg_payload_of_typ_exists (iterator_typs ())
        $+ capt_arg_payload
        $--> fun this pos ret_iter -> on_container (erase this pos ret_iter) )
      ; ( container_method ~f:is_node_based "insert"
        $ capt_arg_payload
        $++$--> fun this args -> on_container (fun _ ~desc -> node_insertion ~desc this args) )
      ; ( container_method ~f:is_map_like "emplace"
        $ capt_arg_payload
        $++$--> fun this args -> on_container (fun _ ~desc -> node_insertion ~desc this args) )
      ; ( container_method ~f:is_map_like "try_emplace"
        $ capt_arg_payload
        $++$--> fun this args -> on_container (fun _ ~desc -> node_insertion ~desc this args) )
      ; ( container_method ~f:is_map_like "insert_or_assign"
        $ capt_arg_payload
        $++$--> fun this args -> on_container (fun _ ~desc -> node_insertion ~desc this args) )
        (* the hint is an iterator, so it contributes no owner of its own *)
      ; ( container_method ~f:is_map_like "emplace_hint"
        $ capt_arg_payload
        $++$--> fun this args -> on_container (fun _ ~desc -> node_insertion ~desc this args) )
      ; ( container_method ~f:is_set_like "emplace"
        $ capt_arg_payload $+ capt_arg $+ capt_arg
        $--> fun this value ret ->
        on_container (fun _ ~desc -> node_insertion ~desc this [value; ret]) )
      ; ( container_method ~f:is_set_like "emplace_hint"
        $ capt_arg_payload $+ capt_arg $+ capt_arg $+ capt_arg
        $--> fun this hint value ret ->
        on_container (fun _ ~desc -> node_insertion ~desc this [hint; value; ret]) )
      ; (container_method "clear" <>$ capt_arg_payload $--> fun this -> on_container (clear this))
      ; ( container_method "empty" <>$ capt_arg_payload
        $--> fun this -> on_container (fun _ ~desc -> Collection.empty ~desc this) )
      ; ( container_method "size" <>$ capt_arg_payload
        $--> fun this -> on_container (fun _ ~desc -> Collection.size ~desc this) ) ]
  in
  let is_associative container = not (is_sequence_container container) in
  (* the elements of the set-like containers are const, so nothing can be stored through an
     iterator to one and [equal_range] on them cannot lose a value the way it does on a map *)
  let lookup_matchers =
    (* [lower_bound] and [upper_bound] return an iterator to an element of the container, as
       [find] does, so they take the same model. Without one the returned iterator is unrelated
       to the container, and a value stored through it is reachable from nothing. *)
    ( container_method ~f:is_associative "find"
    $ capt_arg $+ capt_arg
    $+ capt_arg_payload_of_typ_exists (iterator_typs ())
    $--> fun this key iter ->
    then_new_keys_epoch_if_mutable this (on_container (find_key this.FuncArg.arg_payload key iter))
    )
    :: List.map ["lower_bound"; "upper_bound"] ~f:(fun method_name ->
        container_method ~f:is_associative method_name
        $ capt_arg $+ any_arg
        $+ capt_arg_payload_of_typ_exists (iterator_typs ())
        $--> fun this iter ->
        then_new_keys_epoch_if_mutable this
          (on_container (begin_or_find ~which:Unspecified this.FuncArg.arg_payload iter)) )
    @ [ ( container_method ~f:is_map_like "equal_range"
        $ capt_arg $+ any_arg $+ capt_arg
        $--> fun this ret ->
        then_new_keys_epoch_if_mutable this
          (on_container (equal_range this.FuncArg.arg_payload ret)) ) ]
    @ [ ( container_method ~f:is_associative "count"
        $ capt_arg_payload $+ capt_arg
        $--> fun this key ->
        on_container (fun container ~desc ->
            count ~desc ~returns_presence:(has_unique_keys container) this key ) )
      ; ( container_method ~f:is_associative "contains"
        $ capt_arg_payload $+ capt_arg
        $--> fun this key ->
        on_container (fun _ ~desc -> count ~desc ~returns_presence:true this key) ) ]
  in
  (* the calls that can insert or erase keys and that no model above matches, e.g. [erase(key)],
     [swap()] or the assignments, when their bodies are translated: an unknown call already havocs
     the epoch along with everything else the container reaches *)
  let changing_keys_matchers =
    let translated_method ?(changes_argument = fun _ -> false) name =
      -"std"
      &::+ (fun (_, procname) _ ->
      (tracks_keys procname || changes_argument procname) && is_translated procname )
      &:: name
    in
    ( -"std"
    &::+ (fun (_, procname) name ->
    String.equal (strip_template_args name) "erase_if" && is_translated procname )
    $ capt_arg $++$--> erase_if_then_call )
    :: ( translated_method ~changes_argument:takes_mutable_tracked_container "merge"
       $ capt_arg $++$--> change_keys_then_call )
    :: List.map ["erase"; "swap"; "operator="; "extract"; "emplace"; "emplace_hint"; "insert_range"]
         ~f:(fun method_name ->
           translated_method method_name $ capt_arg $++$--> change_keys_then_call )
  in
  let front_back_matchers =
    [ ( container_method ~f:is_sequence_container "front"
      <>$ capt_arg_payload
      $--> fun this -> on_container (fun _ ~desc -> element_reference ~which:Front ~desc this) )
    ; ( container_method ~f:is_sequence_container "back"
      <>$ capt_arg_payload
      $--> fun this -> on_container (fun _ ~desc -> element_reference ~which:Back ~desc this) ) ]
    @ List.map
        [("pop_front", Front, Invalidation.PopFront); ("pop_back", Back, Invalidation.PopBack)]
        ~f:(fun (method_name, which, container_f) ->
          container_method ~f:is_sequence_container method_name
          <>$ capt_arg_payload
          $--> fun this -> on_container (pop ~which container_f this) )
  in
  (* the adapters keep their elements in an underlying container and have no iterators of their
     own, so they are not in [containers]; their element accessors still have to return a
     reference into the adapter, or a pointer stored through one is unreachable *)
  let adapter_matchers =
    List.concat_map
      [("stack", ["top"]); ("queue", ["front"; "back"]); ("priority_queue", ["top"])]
      ~f:(fun (adapter, accessors) ->
        List.map accessors ~f:(fun accessor ->
            -"std" &:: adapter &:: accessor <>$ capt_arg_payload
            $--> fun this -> element_reference ~desc:(desc adapter accessor) this ) )
  in
  let is_map : Invalidation.std_container -> bool = function
    | Map | UnorderedMap ->
        true
    | _ ->
        false
  in
  let map_matchers =
    [ ( container_method ~f:is_map "operator[]"
      <>$ capt_arg_payload $+ any_arg
      $--> fun this -> on_container (fun _ ~desc -> mapped_value_reference ~inserts:true ~desc this)
      )
    ; ( container_method ~f:is_map "at" <>$ capt_arg_payload $+ any_arg
      $--> fun this ->
      on_container (fun _ ~desc -> mapped_value_reference ~inserts:false ~desc this) ) ]
  in
  let deque_desc = desc "deque" in
  let deque_matchers =
    [ -"std" &:: "deque" &:: "operator[]" <>$ capt_arg_payload $+ capt_arg_payload
      $--> PulseModelsCpp.Vector.at ~desc:(deque_desc "operator[]")
    ; -"std" &:: "deque" &:: "at" <>$ capt_arg_payload $+ capt_arg_payload
      $--> PulseModelsCpp.Vector.at ~desc:(deque_desc "at")
    ; -"std" &:: "deque" &:: "push_back" <>$ capt_arg_payload
      $++$--> deque_insertion PushBack ~ret:`Nothing ~desc:(deque_desc "push_back")
    ; -"std" &:: "deque" &:: "push_front" <>$ capt_arg_payload
      $++$--> deque_insertion PushFront ~ret:`Nothing ~desc:(deque_desc "push_front")
    ; -"std" &:: "deque" &:: "emplace_back" $ capt_arg_payload
      $++$--> deque_insertion EmplaceBack ~ret:`Reference ~desc:(deque_desc "emplace_back")
    ; -"std" &:: "deque" &:: "emplace_front" $ capt_arg_payload
      $++$--> deque_insertion EmplaceFront ~ret:`Reference ~desc:(deque_desc "emplace_front")
    ; -"std" &:: "deque" &:: "insert" $ capt_arg_payload
      $++$--> deque_insertion Insert ~ret:`Iterator ~desc:(deque_desc "insert")
    ; -"std" &:: "deque" &:: "emplace" $ capt_arg_payload
      $++$--> deque_insertion Emplace ~ret:`Iterator ~desc:(deque_desc "emplace") ]
  in
  let destructor_matchers =
    List.map containers ~f:(fun (container, _) ->
        -"std" &:: container &:: "~" ^ container <>$ capt_arg_payload
        $--> fun this -> on_container (destructor this) )
  in
  ordered_map_matchers
  @ iterator_matchers ~in_detail:false
  @ iterator_matchers ~in_detail:true @ comparison_matchers @ container_matchers @ lookup_matchers
  @ front_back_matchers @ map_matchers @ deque_matchers @ adapter_matchers @ destructor_matchers
  |> List.map ~f:(ProcnameDispatcher.Call.map_matcher ~f:lift_model)
  |> Fn.flip List.append changing_keys_matchers
  |> List.cons (-"std" &::+ is_container &::+ is_container <>$ capt_arg $--> default_constructor)
  |> List.cons
       ( -"std" &::+ is_container &::+ is_container_move_constructor <>$ capt_arg_payload
       $+ capt_arg_payload_of_typ (-"std" &::+ is_container)
       $+...$--> (fun this other ->
       move_constructor ~desc:"std::container::container(container&&)" this other )
       |> ProcnameDispatcher.Call.map_matcher ~f:lift_model )
  |> List.map ~f:(ProcnameDispatcher.Call.contramap_arg_payload ~f:ValueOrigin.addr_hist)
