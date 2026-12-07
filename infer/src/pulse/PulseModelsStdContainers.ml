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

(* Whether the model's [Collection.size_field] can be trusted to say that the container is empty:
   1 when the models that last changed the container all kept the size exact ([clear()], the default
   constructor, insertions and removals), 0 once anything else may have changed its elements, as a
   member function or a [std] function without a model may, e.g. [splice], [swap], [merge] or a move
   assignment (see [forget_size_validity]). Nothing else is known otherwise, e.g. for a container of
   the precondition. *)
let size_valid_field = PulseOperations.ModeledField.container_size_valid

(* An iterator obtained from a container over one of its elements records, in a fresh snapshot
   record, that element, the size the container had and the validity of that size. The element exists
   only if the size was positive, which is assumed, when the size was valid, on the branch where the
   iterator, still naming that same element, compares unequal to [end()] (see
   [Iterator.operator_compare]). Any other way of making the iterator name an element replaces the
   record, and copying the iterator copies it, so the record always describes the acquisition the
   iterator currently comes from. *)
let snapshot_field = Fieldname.make PulseOperations.pulse_model_type "__infer_iterator_snapshot"

let snapshot_node_field =
  Fieldname.make PulseOperations.pulse_model_type "__infer_iterator_snapshot_node"


let snapshot_size_field =
  Fieldname.make PulseOperations.pulse_model_type "__infer_iterator_snapshot_size"


let snapshot_valid_field =
  Fieldname.make PulseOperations.pulse_model_type "__infer_iterator_snapshot_valid"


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


let write_size_validity path location event container ~valid astate =
  let astate, value =
    PulseArithmetic.absval_of_int astate (if valid then IntLit.one else IntLit.zero)
  in
  store_field path location event container size_valid_field (value, Hist.single_event event) astate


(** [snapshot] is the snapshot record of [iter], if any: a fresh value otherwise, as what [iter]
    named before says nothing about [elem] *)
let make_iterator ?snapshot ~has_token path location event container iter elem astate =
  let* astate, arr = Collection.eval path Read location container astate in
  let* astate = store_field path location event iter Collection.field arr astate in
  let* astate = store_field path location event iter node_field elem astate in
  let snapshot =
    match snapshot with
    | Some record ->
        record
    | None ->
        (AbstractValue.mk_fresh (), Hist.single_event event)
  in
  let* astate = store_field path location event iter snapshot_field snapshot astate in
  if has_token then
    let* astate, token = load_field path location container token_field astate in
    store_field path location event iter token_field token astate
  else Ok astate


(** the value stored in [field] of [obj], without materializing one when there is none *)
let find_field obj field astate =
  Memory.find_edge_opt (fst obj) (FieldAccess field) astate
  |> Option.bind ~f:(fun cell -> Memory.find_edge_opt (fst cell) Dereference astate)


(** the snapshot record is copied even when [src] has none here, as for a parameter, so that the
    summary of an assignment carries the caller's record over instead of leaving [dst] its old one
*)
let copy_iterator ~has_token path location event ~src ~dst astate =
  let fields =
    Collection.field :: node_field :: snapshot_field :: (if has_token then [token_field] else [])
  in
  PulseResult.list_fold fields ~init:astate ~f:(fun astate field ->
      let* astate, value = load_field path location src field astate in
      store_field path location event dst field value astate )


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


module Iterator = struct
  let constructor this other ~has_token ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let event = Hist.call_event path location desc in
    let<+> astate = copy_iterator ~has_token path location event ~src:other ~dst:this astate in
    astate


  let operator_assign this other ~has_token ~desc : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<+> astate = copy_iterator ~has_token path location event ~src:other ~dst:this astate in
    PulseOperations.write_id ret_id (fst this, Hist.add_event event (snd this)) astate


  let operator_star iter ~has_token ~desc : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<+> astate, (elem, hist), _ =
      check_iterator ~has_token ~allow_end:false path location iter astate
    in
    PulseOperations.write_id ret_id (elem, Hist.add_event event hist) astate


  let step ~has_token step path location event iter astate =
    let allow_end = match step with `PlusPlus -> false | `MinusMinus -> true in
    let* astate, _, arr =
      check_iterator ~elem_storage_only:true ~has_token ~allow_end path location iter astate
    in
    let* astate, elem =
      Collection.eval_element path location arr (AbstractValue.mk_fresh ()) astate
    in
    store_field path location event iter node_field elem astate


  let operator_step step_ iter ~has_token ~desc : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<+> astate = step ~has_token step_ path location event iter astate in
    PulseOperations.write_id ret_id (fst iter, Hist.add_event event (snd iter)) astate


  (** [it++] and [it--] return a copy of the iterator before the step *)
  let operator_step_postfix step_ iter ret_iter ~has_token ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let event = Hist.call_event path location desc in
    let<+> astate =
      let* astate = copy_iterator ~has_token path location event ~src:iter ~dst:ret_iter astate in
      step ~has_token step_ path location event iter astate
    in
    astate


  (** An iterator obtained from an empty container is its past-the-end iterator, which insertions
      and [clear()] leave in place. So while an iterator still names the element of its snapshot,
      finding it unequal to the past-the-end value of the same backing array means that the
      container was not empty when the iterator was obtained: the size in the snapshot is positive
      if it was valid then, i.e. at least the snapshot's validity, 0 or 1. Applied in a caller whose
      container is known to be empty, for instance just cleared, a summary path that went through
      such a branch, typically into the body of a loop over the container, is then infeasible rather
      than producing an element the container cannot hold. *)
  let operator_compare comparison ~desc iter_lhs iter_rhs : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    let<*> astate, (elem_lhs, _) = load_field path location iter_lhs node_field astate in
    let<*> astate, (elem_rhs, _) = load_field path location iter_rhs node_field astate in
    (* the size and validity of the snapshot of [iter] when [iter] still names the element of its
       snapshot and [other] is the past-the-end iterator of the same backing array *)
    let snapshot_against_end iter elem other other_elem =
      let field_value obj field = Option.map (find_field obj field astate) ~f:fst in
      let has_value obj field v =
        Option.exists (field_value obj field) ~f:(AbstractValue.equal v)
      in
      if
        AddressAttributes.is_end_of_collection other_elem astate
        && Option.exists (field_value iter Collection.field) ~f:(has_value other Collection.field)
      then
        Option.bind (find_field iter snapshot_field astate) ~f:(fun record ->
            if has_value record snapshot_node_field elem then
              Option.both
                (field_value record snapshot_size_field)
                (field_value record snapshot_valid_field)
            else None )
      else None
    in
    let on_not_equal =
      match
        Option.first_some
          (snapshot_against_end iter_lhs elem_lhs iter_rhs elem_rhs)
          (snapshot_against_end iter_rhs elem_rhs iter_lhs elem_lhs)
      with
      | Some (size, valid) ->
          (* [valid <= valid * size]: an exact size is at least 1, an inexact one stays free, even
             below 0 as an erase from a stale size of 0 leaves it *)
          fun astate ->
            let** astate, product =
              PulseArithmetic.eval_binop_absval (AbstractValue.mk_fresh ()) (Mult None) valid size
                astate
            in
            PulseArithmetic.and_less_equal (AbstractValueOperand valid)
              (AbstractValueOperand product) astate
      | None ->
          fun astate -> Sat (Ok astate)
    in
    Collection.Iterator.compare_values ~on_not_equal comparison ~desc elem_lhs elem_rhs model_data
      astate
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


(** a fresh snapshot record of the element [elem] of [container], its [size] and the validity of
    that size *)
let new_snapshot path location event container elem size astate =
  let* astate, valid = load_field path location container size_valid_field astate in
  let record = (AbstractValue.mk_fresh (), Hist.single_event event) in
  let* astate = store_field path location event record snapshot_node_field elem astate in
  let* astate = store_field path location event record snapshot_size_field size astate in
  let+ astate = store_field path location event record snapshot_valid_field valid astate in
  (astate, record)


(** make [iter] an iterator into [container], over the past-the-end value if the container is known
    to be empty and over the cell named by [which] otherwise. [begin()] names the cell at [0], the
    same one [front()] names, so a reference taken through it and the pop that removes the front
    meet on one address; an iterator with no positional meaning, such as the one [find()] returns,
    keeps naming a fresh cell. An iterator over an element also takes a snapshot of that element and
    of the size of the container, see [snapshot_node_field]. *)
let bind_iterator ~which ~has_token path location event container iter astate =
  let=* astate, size = Collection.to_internal_size_deref path Read location container astate in
  if PulseArithmetic.is_known_zero astate (fst size) then
    let** astate, end_value = eval_end path location container astate in
    Sat (make_iterator ~has_token path location event container iter end_value astate)
  else
    let** astate, index = index_of_end which path location container astate in
    let=* astate, elem = Collection.element path location container index astate in
    let=* astate, snapshot = new_snapshot path location event container elem size astate in
    Sat (make_iterator ~snapshot ~has_token path location event container iter elem astate)


let begin_or_find ~which this iter container ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let event = Hist.call_event path location desc in
  let which = if is_sequence_container container then which else Unspecified in
  let<++> astate =
    bind_iterator ~which ~has_token:(has_token container) path location event this iter astate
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
 fun {path; location} astate ->
  let event = Hist.call_event path location desc in
  let has_token = has_token container in
  let<++> astate =
    let=* astate = forget_ordered_map_cache path location this astate in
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
 fun {path; location} astate ->
  let cause = Invalidation.StdContainer (container, Clear) in
  let<++> astate =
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
    let** astate =
      Collection.assign_size_constant path location this ~constant:IntLit.zero ~desc astate
    in
    Sat
      (write_size_validity path location
         (Hist.call_event path location desc)
         this ~valid:true astate )
  in
  astate


(** [count()] and [contains()] return 0 when the container is known to be empty *)
let count ~desc this : model_no_non_disj =
 fun {path; location; ret= ret_id, _} astate ->
  let ret_val = AbstractValue.mk_fresh () in
  let<++> astate =
    let=* astate, (size, _) = Collection.to_internal_size_deref path Read location this astate in
    let astate =
      PulseOperations.write_id ret_id (ret_val, Hist.single_call path location desc) astate
    in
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


(* like the name matchers of [ProcnameDispatcher], ignore the template arguments that the frontend
   appends to some names *)
let strip_template_args name = String.lsplit2 name ~on:'<' |> Option.value_map ~f:fst ~default:name

(** {2 Code the program wrote that a model skips}

    A model of an operation of a [std] class does not run the comparator or the hasher it calls, nor
    the constructors and destructors of the elements, and any of these can be code the program
    wrote. That code can change any container it reaches: one a comparator points to, one an element
    was built from or holds, one passed to the operation. The size of such a container is then not
    exact. Which containers are reached is decided as for an unknown call: what the arguments of the
    operation reach, its object included but not the object itself, whose size the model maintains,
    and a caller redoes the same on what it reaches from these values
    ([Attribute.ReachedBySkippedCode]). Code reached only through a global is not followed, as for
    an unknown call. *)

(** whether a key of type [typ] is compared and hashed by [std::less], [std::hash] and the like
    without running code the program wrote *)
let is_plain_operand (typ : Typ.t) =
  match typ.desc with
  | Tint _ | Tfloat _ | Tptr _ ->
      true
  | Tstruct (CppClass {name}) -> (
    match (QualifiedCppName.to_list name, QualifiedCppName.extract_last name) with
    | "std" :: _, Some (last, _) ->
        String.equal (strip_template_args last) "basic_string"
    | _ ->
        false )
  | _ ->
      false


let type_args (template_spec_info : Typ.template_spec_info) =
  match template_spec_info with
  | Template {args} ->
      List.filter_map args ~f:(function Typ.TType typ -> Some typ | _ -> None)
  | NoTemplate ->
      []


(** whether constructing, copying, destroying or calling a value of [typ], or comparing or hashing
    it through the standard function objects, can run code the program wrote: a constructor,
    destructor, assignment or call operator it declares, or one of a part of it *)
let rec type_runs_user_code tenv ~visited (typ : Typ.t) =
  match typ.desc with
  | Tint _ | Tfloat _ | Tvoid | Tfun _ | Tptr _ ->
      false
  | Tarray {elt} ->
      type_runs_user_code tenv ~visited elt
  | TVar _ ->
      true
  | Tstruct name ->
      class_runs_user_code tenv ~visited name


and class_runs_user_code tenv ~visited (name : Typ.Name.t) =
  if Typ.Name.Set.mem name visited then false
  else
    let visited = Typ.Name.Set.add name visited in
    let std_last =
      match name with
      | CppClass {name= qualified} -> (
        match (QualifiedCppName.to_list qualified, QualifiedCppName.extract_last qualified) with
        | "std" :: _, Some (last, _) ->
            Some (strip_template_args last)
        | _ ->
            None )
      | _ ->
          None
    in
    match (std_last, name) with
    | Some last, CppClass {template_spec_info} -> (
        let args = type_args template_spec_info in
        match last with
        | "allocator" | "basic_string" | "char_traits" ->
            false
        | "equal_to" | "greater" | "greater_equal" | "hash" | "less" | "less_equal" | "not_equal_to"
          ->
            (* [std::less<>] compares whatever it is given *)
            List.is_empty args || not (List.for_all args ~f:is_plain_operand)
        | "any" | "function" | "move_only_function" | "packaged_task" ->
            true
        | _ ->
            List.exists args ~f:(type_runs_user_code tenv ~visited) )
    | _ -> (
      match Tenv.lookup tenv name with
      | None ->
          true
      | Some {Struct.fields; supers; methods} ->
          let is_user_written callee =
            Option.value_map (IRAttributes.load callee) ~default:true
              ~f:(fun {ProcAttributes.is_cpp_implicit} -> not is_cpp_implicit )
          in
          List.exists methods ~f:(fun {Struct.name= callee} ->
              ( Procname.is_constructor callee || Procname.is_destructor callee
              || Procname.is_cpp_assignment_operator callee
              || Procname.is_cpp_call_operator callee )
              && is_user_written callee )
          || List.exists supers ~f:(class_runs_user_code tenv ~visited)
          || List.exists fields ~f:(fun ({typ} : Struct.field) ->
              type_runs_user_code tenv ~visited typ ) )


let user_code_cache : bool Typ.Name.Hash.t = Typ.Name.Hash.create 64

let runs_user_code tenv (typ : Typ.t) =
  match typ.desc with
  | Tstruct name -> (
    match Typ.Name.Hash.find_opt user_code_cache name with
    | Some runs ->
        runs
    | None ->
        let runs = class_runs_user_code tenv ~visited:Typ.Name.Set.empty name in
        Typ.Name.Hash.replace user_code_cache name runs ;
        runs )
  | _ ->
      type_runs_user_code tenv ~visited:Typ.Name.Set.empty typ


(* the members that run nothing of the elements, the comparator or the hasher *)
let accessors =
  [ "back"
  ; "begin"
  ; "bucket_count"
  ; "capacity"
  ; "cbegin"
  ; "cend"
  ; "crbegin"
  ; "crend"
  ; "data"
  ; "empty"
  ; "end"
  ; "front"
  ; "get"
  ; "get_allocator"
  ; "get_deleter"
  ; "has_value"
  ; "hash_function"
  ; "key_comp"
  ; "key_eq"
  ; "load_factor"
  ; "max_size"
  ; "operator*"
  ; "operator->"
  ; "operator_bool"
  ; "owner_before"
  ; "rbegin"
  ; "rend"
  ; "size"
  ; "top"
  ; "unique"
  ; "use_count"
  ; "value"
  ; "value_comp" ]


(* the classes whose [at] and [operator[]] index a position rather than look up a key *)
let positional_classes = ["array"; "basic_string"; "deque"; "vector"]

(* the smart pointers, whose models run the destructor of what they release *)
let destroying_owners = ["shared_ptr"; "unique_ptr"; "weak_ptr"]

(** whether the model of [callee] may skip code the program wrote: a member of a [std] class
    template instantiated with a type whose code can run, other than an accessor, a member of an
    iterator or one of a smart pointer *)
let skips_user_code tenv callee =
  match Procname.get_class_type_name callee with
  | Some (CppClass {name; template_spec_info}) -> (
    match (QualifiedCppName.to_list name, QualifiedCppName.extract_last name) with
    | "std" :: _, Some (last, _) ->
        let class_name = strip_template_args last in
        let method_name = Procname.get_method callee in
        (not (String.is_substring class_name ~substring:"iter"))
        && (not (List.mem destroying_owners class_name ~equal:String.equal))
        && (not (List.mem accessors method_name ~equal:String.equal))
        && (not
              ( List.mem positional_classes class_name ~equal:String.equal
              && List.mem ["at"; "operator[]"] method_name ~equal:String.equal ) )
        && List.exists (type_args template_spec_info) ~f:(runs_user_code tenv)
    | _ ->
        false )
  | _ ->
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
let write_owners_into path location this elem owners astate =
  match owners with
  | [] ->
      Ok astate
  | first :: rest ->
      let* astate = PulseOperations.write_deref path location ~ref:elem ~obj:first astate in
      PulseResult.list_fold rest ~init:astate ~f:(fun astate v ->
          let* astate, elem = fresh_element path location this astate in
          PulseOperations.write_deref path location ~ref:elem ~obj:v astate )


let write_inserted_into path location this elem args astate =
  let* astate, inserted = inserted_owners path location args astate in
  write_owners_into path location this elem inserted astate


let element_runs_user_code tenv callee_procname =
  List.exists (element_component_types Deque callee_procname) ~f:(runs_user_code tenv)


(** An element built by code the program wrote can keep what it was built from, and its destructor
    can reach that later, e.g. from [clear()]: keep it reachable from the deque then, as a
    node-based container does for what it stores (see [untrust_reached_by_skipped_code]). *)
let keep_constructor_args tenv callee_procname path location this elem args astate =
  if not (element_runs_user_code tenv callee_procname) then Ok astate
  else
    let* astate, owners =
      PulseResult.list_fold args ~init:(astate, []) ~f:(fun (astate, owners) arg ->
          let+ astate, more = inserted_owners_of_arg path location arg astate in
          (astate, owners @ more) )
    in
    write_owners_into path location this elem owners astate


(** insertions into a [std::deque] invalidate all its iterators; references to its elements are not
    invalidated, which is only right for insertions at either end *)
let deque_insertion deque_f ~ret ~desc this args : model_no_non_disj =
 fun {path; location; ret= ret_id, _; callee_procname; analysis_data= {tenv}} astate ->
  let event = Hist.call_event path location desc in
  let keep = keep_constructor_args tenv callee_procname path location this in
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
        let=* astate, (elem, hist) = fresh_element path location this astate in
        let=+ astate = keep (elem, hist) args astate in
        Ok (PulseOperations.write_id ret_id (elem, Hist.add_event event hist) astate)
    | `Iterator -> (
      match returned_iterator path location event (List.last args) astate with
      | Some result ->
          let=* astate, ret_iter = result in
          let=* astate, elem = fresh_element path location this astate in
          let=* astate = keep elem (List.drop_last_exn args) astate in
          Sat (make_iterator ~has_token:true path location event this ret_iter elem astate)
      | None ->
          Sat (Ok astate) )
    | `Nothing ->
        if not (element_runs_user_code tenv callee_procname) then Sat (Ok astate)
        else
          let=* astate, elem = fresh_element path location this astate in
          Sat (keep elem args astate)
  in
  astate


(** insertions into a node-based container invalidate nothing; one that returns an iterator inserts
    an element, or finds an equal one *)
let node_insertion ~desc this args : model_no_non_disj =
 fun {path; location} astate ->
  let event = Hist.call_event path location desc in
  let<++> astate =
    let=* astate = forget_ordered_map_cache ~insertion:true path location this astate in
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


  let find this key iter : model_no_non_disj =
   fun ({path; location; callee_procname} as model_data) astate ->
    let desc = callee_desc callee_procname "map" in
    let event = Hist.call_event path location desc in
    let<*> astate, constant = key_value path location key astate in
    match constant with
    | None ->
        begin_or_find ~which:Unspecified this iter Map ~desc model_data astate
    | Some key ->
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
        let<+> astate = make_iterator ~has_token:false path location event this iter elem astate in
        astate


  let erase (this : _ FuncArg.t) (key : _ FuncArg.t) : model_no_non_disj =
   fun ({path; location; callee_procname; ret= ret_id, _} as model_data) astate ->
    let desc = callee_desc callee_procname "map" in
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

let is_modelled_container_name name =
  List.exists containers ~f:(fun (container, _) ->
      String.is_prefix name ~prefix:container
      && ( Int.equal (String.length name) (String.length container)
         || Char.equal name.[String.length container] '<' ) )


(** whether [typ] is a non-const pointer or reference to one of [containers]; allocates nothing
    unless it names a class whose last component is one of them *)
let is_mutable_container_pointer (typ : Typ.t) =
  match typ.desc with
  | Tptr ({desc= Tstruct (CppClass {name}); quals}, _) when not (Typ.is_const quals) -> (
    match QualifiedCppName.extract_last name with
    | Some (last, _) when is_modelled_container_name last -> (
      match QualifiedCppName.to_list name with "std" :: _ -> true | _ -> false )
    | _ ->
        false )
  | _ ->
      false


(** A call that no model handles can change a container it receives: a member function of one of
    [containers], or any function of namespace [std], taking the container by non-const pointer or
    reference, e.g. [splice], [swap], [merge], a move assignment, [std::swap] or the insertion
    iterators. A translated body maintains the real fields of the container, not the model's size,
    so the size stops being valid for every such container argument. An unknown call already havocs
    the validity with the other fields of its arguments. *)
let forget_size_validity path location callee_pname (actuals : ValueOrigin.t FuncArg.t list) astate
    =
  if
    (not (List.exists actuals ~f:(fun {FuncArg.typ} -> is_mutable_container_pointer typ)))
    (* casts, which change nothing *)
    || Procname.is_std_move callee_pname
    || Procname.is_std_forward callee_pname
    || not
         ( match QualifiedCppName.to_list (Procname.get_qualifiers callee_pname) with
         | "std" :: _ ->
             true
         | _ ->
             false )
  then astate
  else
    (* as for an unknown call, the callee's own parameter types say what it may change: the
       argument's type can lack the [const] of the parameter it binds to *)
    let attributes = IRAttributes.load callee_pname in
    let may_change index =
      match attributes with
      | None ->
          true
      | Some {ProcAttributes.formals; is_cpp_const_member_fun} -> (
          (not (Int.equal index 0 && is_cpp_const_member_fun))
          &&
          match List.nth formals index with
          | Some (_, formal_typ, _) ->
              not (Typ.is_ptr_to_const formal_typ)
          | None ->
              true )
    in
    let event = Hist.call_event path location (Procname.to_simplified_string callee_pname) in
    List.foldi actuals ~init:astate ~f:(fun index astate {FuncArg.arg_payload; typ} ->
        if not (is_mutable_container_pointer typ && may_change index) then astate
        else
          let container = ValueOrigin.addr_hist arg_payload in
          match write_size_validity path location event container ~valid:false astate with
          | Ok astate ->
              astate
          | Recoverable _ | FatalError _ ->
              (* the call itself reports an invalid container *)
              astate )


(** A container built without a model, from a comparator, a hasher or an element to copy, keeps that
    state, and its comparator or the destructors of its elements reach what that state reaches
    whenever a model later skips them. Keep a copy of each such argument reachable from the
    container after the call, so that [untrust_reached_by_skipped_code] finds what it reaches. *)
let keep_constructor_state tenv path location callee (actuals : ValueOrigin.t FuncArg.t list) astate
    =
  match (Procname.get_class_type_name callee, actuals) with
  | Some (CppClass {name}), this :: (_ :: _ as args)
    when Procname.is_constructor callee
         &&
         match (QualifiedCppName.to_list name, QualifiedCppName.extract_last name) with
         | "std" :: _, Some (last, _) ->
             Option.is_some (container_of_name last)
         | _ ->
             false ->
      let this = ValueOrigin.addr_hist this.FuncArg.arg_payload in
      List.foldi args ~init:astate ~f:(fun index astate {FuncArg.arg_payload; typ} ->
          match typ.desc with
          | Tptr (pointee, _) when runs_user_code tenv pointee -> (
            match
              PulseOperations.shallow_copy path location (ValueOrigin.addr_hist arg_payload) astate
            with
            | Ok (astate, copy) ->
                let field =
                  Fieldname.make PulseOperations.pulse_model_type
                    (Printf.sprintf "__infer_callback_state_%d" index)
                in
                Memory.add_edge path this (FieldAccess field) copy location astate
            | Recoverable _ | FatalError _ ->
                astate )
          | _ ->
              astate )
  | _ ->
      astate


(** Before the model of [callee] runs: mark not exact the containers that code the program wrote,
    skipped by the model, may reach from the arguments [actuals], the object itself excepted, and
    record on these values that a caller has to do the same (see above). *)
let untrust_reached_by_skipped_code tenv path location callee
    (actuals : ValueOrigin.t FuncArg.t list) astate =
  if not (skips_user_code tenv callee) then astate
  else
    let astate0 = astate in
    let pre_values =
      lazy
        (let roots =
           AbductiveDomain.Stack.fold ~pre_or_post:`Pre
             (fun _ vo roots -> Seq.cons (ValueOrigin.value vo) roots)
             astate0 Seq.empty
         in
         AbductiveDomain.reachable_addresses_from roots astate0 `Pre )
    in
    let is_value astate v =
      Option.is_none (PulseArithmetic.as_constant_q astate v)
      && not (Formula.is_known_non_pointer astate.AbductiveDomain.path_condition v)
    in
    (* a caller applies the attribute of [root] before the edges added below it here, so it does
       not reach through them: also mark the values of the precondition at their ends, as an
       unknown call does for its effects *)
    let mark_values_linked_below root reachable astate =
      let reachable_in_pre =
        AbductiveDomain.reachable_addresses_from (Seq.return root) astate0 `Pre
      in
      let is_pre_edge src access dest =
        AbductiveDomain.Memory.exists_edge ~pre_or_post:`Pre src astate0
          ~f:(fun (access', (dest', _)) ->
            Access.equal access access' && AbstractValue.equal dest dest' )
      in
      AbstractValue.Set.fold
        (fun src astate ->
          AbductiveDomain.Memory.fold_edges src astate0 ~init:astate
            ~f:(fun astate (access, (dest, _)) ->
              if
                AbstractValue.Set.mem dest reachable_in_pre
                || (not (AbstractValue.Set.mem dest (Lazy.force pre_values)))
                || is_pre_edge src access dest
                || not (is_value astate dest)
              then astate
              else AddressAttributes.add_one dest (Attribute.ReachedBySkippedCode true) astate ) )
        reachable astate
    in
    let untrust ~including_self ((root, _) as root_hist) astate =
      if not (is_value astate root) then astate
      else
        let reachable = AbductiveDomain.reachable_addresses_from (Seq.return root) astate0 `Post in
        PulseOperations.untrust_container_sizes_reachable_from path location ~reachable
          ~including_self root_hist astate
        |> AddressAttributes.add_one root (Attribute.ReachedBySkippedCode including_self)
        |> mark_values_linked_below root reachable
    in
    let has_this =
      match IRAttributes.load callee with
      | Some attributes ->
          Option.is_some (ProcAttributes.get_this attributes)
      | None -> (
        match (callee : Procname.t) with
        | ObjC_Cpp {kind= CPPMethod _ | CPPConstructor _ | CPPDestructor _} ->
            true
        | _ ->
            false )
    in
    let this, args =
      match actuals with this :: args when has_this -> (Some this, args) | _ -> (None, actuals)
    in
    let astate =
      Option.value_map this ~default:astate ~f:(fun {FuncArg.arg_payload} ->
          untrust ~including_self:false (ValueOrigin.addr_hist arg_payload) astate )
    in
    let event = Hist.call_event path location (Procname.to_simplified_string callee) in
    List.fold args ~init:astate ~f:(fun astate {FuncArg.arg_payload; typ} ->
        match typ.desc with
        | Tptr _ | Tstruct _ -> (
            let arg = ValueOrigin.addr_hist arg_payload in
            let astate = untrust ~including_self:true arg astate in
            (* a container passed itself is reached even before its size is tracked here *)
            if not (is_mutable_container_pointer typ) then astate
            else
              match write_size_validity path location event arg ~valid:false astate with
              | Ok astate ->
                  astate
              | Recoverable _ | FatalError _ ->
                  astate )
        | _ ->
            astate )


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
  let<*> astate, other_array =
    PulseOperations.eval_deref_access path Read location other (FieldAccess Collection.field) astate
  in
  let<*> astate, other_size = Collection.to_internal_size_deref path Read location other astate in
  let<*> astate =
    PulseOperations.write_deref_field path location ~ref:this Collection.size_field ~obj:other_size
      astate
  in
  let event = Hist.call_event path location desc in
  (* the size is [other]'s, and as valid as it was there *)
  let<*> astate, other_valid = load_field path location other size_valid_field astate in
  let<*> astate = store_field path location event this size_valid_field other_valid astate in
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
  (* the overload that also takes an allocator moves the elements one by one when the two
     allocators differ, leaving [other] as it was, so the 0 is trusted only for the other one *)
  let with_allocator = List.length (IRAttributes.load_formal_types callee_procname) > 2 in
  let<++> astate =
    let** astate =
      Collection.assign_size_constant path location other ~constant:IntLit.zero ~desc astate
    in
    Sat (write_size_validity path location event other ~valid:(not with_allocator) astate)
  in
  astate


let default_constructor ({FuncArg.arg_payload= this; typ} : _ FuncArg.t) : model =
 fun ({analysis_data; path; location; callee_procname; ret} as model_data) astate non_disj ->
  let is_translated =
    Option.exists (IRAttributes.load callee_procname) ~f:(fun {ProcAttributes.is_defined} ->
        is_defined )
  in
  if is_translated then
    let astates, non_disj, _, _ =
      PulseCallOperations.call analysis_data path location callee_procname ~ret
        ~actuals:[(this, typ)]
        ~formals_opt:None ResolvedCall CallFlags.default astate non_disj
    in
    (astates, non_disj)
  else
    ( on_container
        (fun _ ~desc ({path; location} as model_data) astate ->
          let event = Hist.call_event path location desc in
          let<*> astate = write_size_validity path location event this ~valid:true astate in
          Collection.default_constructor ~desc this model_data astate )
        model_data astate
    , non_disj )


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
    ; ordered_map_method "find" <>$ capt_arg_payload $+ capt_arg $+ capt_arg_payload
      $--> OrderedMap.find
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
          $ capt_arg_payload_of_typ_exists (compared_typs ())
          $+ capt_arg_payload_of_typ_exists (compared_typs ())
          $--> Iterator.operator_compare `Equal ~desc:"iterator operator=="
        ; namespace &:: "operator!="
          $ capt_arg_payload_of_typ_exists (compared_typs ())
          $+ capt_arg_payload_of_typ_exists (compared_typs ())
          $--> Iterator.operator_compare `NotEqual ~desc:"iterator operator!=" ] )
  in
  let container_method ?f name = -"std" &::+ is_container ?f &:: name in
  let returns_iterator name model =
    container_method name <>$ capt_arg_payload
    $+ capt_arg_payload_of_typ_exists (iterator_typs ())
    $--> fun this iter -> on_container (model this iter)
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
    @ List.concat_map ["rbegin"; "crbegin"] ~f:(fun method_name ->
        [ ( container_method method_name <>$ capt_arg_payload $+ capt_arg
          $--> fun this ret -> on_container (reverse_begin_or_end ~over_end:true this ret) ) ] )
    @ List.concat_map ["rend"; "crend"] ~f:(fun method_name ->
        [ ( container_method method_name <>$ capt_arg_payload $+ capt_arg
          $--> fun this ret -> on_container (reverse_begin_or_end ~over_end:false this ret) ) ] )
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
    List.map ["find"; "lower_bound"; "upper_bound"] ~f:(fun method_name ->
        container_method ~f:is_associative method_name
        $ capt_arg_payload $+ any_arg
        $+ capt_arg_payload_of_typ_exists (iterator_typs ())
        $--> fun this iter -> on_container (begin_or_find ~which:Unspecified this iter) )
    @ [ ( container_method ~f:is_map_like "equal_range"
        $ capt_arg_payload $+ any_arg $+ capt_arg
        $--> fun this ret -> on_container (equal_range this ret) ) ]
    @ [ ( container_method ~f:is_associative "count"
        $ capt_arg_payload $+ any_arg
        $--> fun this -> on_container (fun _ ~desc -> count ~desc this) )
      ; ( container_method ~f:is_associative "contains"
        $ capt_arg_payload $+ any_arg
        $--> fun this -> on_container (fun _ ~desc -> count ~desc this) ) ]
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
  |> List.cons (-"std" &::+ is_container &::+ is_container <>$ capt_arg $--> default_constructor)
  |> List.cons
       ( -"std" &::+ is_container &::+ is_container_move_constructor <>$ capt_arg_payload
       $+ capt_arg_payload_of_typ (-"std" &::+ is_container)
       $+...$--> (fun this other ->
       move_constructor ~desc:"std::container::container(container&&)" this other )
       |> ProcnameDispatcher.Call.map_matcher ~f:lift_model )
  |> List.map ~f:(ProcnameDispatcher.Call.contramap_arg_payload ~f:ValueOrigin.addr_hist)
