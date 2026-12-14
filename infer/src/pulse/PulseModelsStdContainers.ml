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


(* The facts a map's cache keeps, in two parts that can each be forgotten in one write, including by
   a callee: what proves a key present (and the node it names), and what proves a key absent (a
   miss, an erasure, or knowing every key of the map). *)
let ordered_map_presence_field =
  Fieldname.make PulseOperations.pulse_model_type "__infer_ordered_map_presence"


let ordered_map_absence_field =
  Fieldname.make PulseOperations.pulse_model_type "__infer_ordered_map_absence"


let ordered_map_complete_field =
  Fieldname.make PulseOperations.pulse_model_type "__infer_ordered_map_complete"


let ordered_map_node_prefix = "__infer_ordered_map_node_"

let ordered_map_retired_prefix = "__infer_ordered_map_retired_"

let ordered_map_cache this astate =
  Memory.find_edge_opt (fst this) (FieldAccess ordered_map_cache_field) astate
  |> Option.bind ~f:(fun cell -> Memory.find_edge_opt (fst cell) Dereference astate)


(* The cache of [this], or one with nothing known about any key. This is analysis-only lookup state,
   not an observable write to a user's map. The cache of a map in the pre comes from the pre as
   well, so what a callee does to it reaches its callers edge by edge: an insertion or an erasure
   of one key there leaves what the callers know about the other keys alone. *)
let materialize_ordered_map_cache this astate =
  let astate, cell = Memory.eval_edge this (FieldAccess ordered_map_cache_field) astate in
  Memory.eval_edge cell Dereference (AddressAttributes.initialize (fst cell) astate)


(* An edge of the cache, or of one of its parts. It is model bookkeeping, not a write to the map:
   it records no [WrittenTo], so a lookup in an input map does not make its caller impure. *)
let set_ordered_map_edge (obj, _) field value astate =
  let edges =
    Memory.fold_edges obj astate ~init:UnsafeMemory.Edges.empty ~f:(fun edges (access, value) ->
        UnsafeMemory.Edges.add access value edges )
    |> UnsafeMemory.Edges.add (FieldAccess field) value
  in
  AbductiveDomain.set_post_edges obj edges astate


let write_ordered_map_flag obj field flag astate =
  let astate, value =
    PulseArithmetic.absval_of_int astate (if flag then IntLit.one else IntLit.zero)
  in
  set_ordered_map_edge obj field (value, snd obj) astate


(* Give [this] a new cache, which knows only whether the map is known to be empty. *)
let install_ordered_map_cache event this ~complete astate =
  let cache = (AbstractValue.mk_fresh (), Hist.single_event event) in
  let astate, cell = Memory.eval_edge this (FieldAccess ordered_map_cache_field) astate in
  let astate =
    AbductiveDomain.set_post_edges (fst cell)
      (UnsafeMemory.Edges.add Dereference cache UnsafeMemory.Edges.empty)
      astate
    |> AddressAttributes.initialize (fst cell)
  in
  let absence = (AbstractValue.mk_fresh (), snd cache) in
  let astate =
    set_ordered_map_edge cache ordered_map_absence_field absence astate
    |> write_ordered_map_flag absence ordered_map_complete_field complete
  in
  (astate, cache)


(* An insertion of a key not known here may have added any key: forget what proved keys absent. A
   removal of an element not known here may have removed any key: forget what proved keys present,
   and that the cache knew every key, which would make a key that is still there absent. Explicit
   absences still hold. Nodes keep their identity, so a later erasure or clear() still invalidates
   them. *)
let forget_ordered_map_cache ?(insertion = false) _path _location this astate =
  match ordered_map_cache this astate with
  | None ->
      Ok astate
  | Some cache ->
      let fresh = (AbstractValue.mk_fresh (), snd cache) in
      if insertion then Ok (set_ordered_map_edge cache ordered_map_absence_field fresh astate)
      else
        let astate = set_ordered_map_edge cache ordered_map_presence_field fresh astate in
        let astate, absence =
          Memory.eval_edge cache (FieldAccess ordered_map_absence_field) astate
        in
        Ok (write_ordered_map_flag absence ordered_map_complete_field false astate)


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


let make_iterator ~has_token path location event container iter elem astate =
  let* astate, arr = Collection.eval path Read location container astate in
  let* astate = store_field path location event iter Collection.field arr astate in
  let* astate = store_field path location event iter node_field elem astate in
  if has_token then
    let* astate, token = load_field path location container token_field astate in
    store_field path location event iter token_field token astate
  else Ok astate


let copy_iterator ~has_token path location event ~src ~dst astate =
  let fields = Collection.field :: node_field :: (if has_token then [token_field] else []) in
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


  let operator_compare comparison ~desc iter_lhs iter_rhs : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    let<*> astate, (elem_lhs, _) = load_field path location iter_lhs node_field astate in
    let<*> astate, (elem_rhs, _) = load_field path location iter_rhs node_field astate in
    Collection.Iterator.compare_values comparison ~desc elem_lhs elem_rhs model_data astate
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


(** make [iter] an iterator into [container], over the past-the-end value if the container is known
    to be empty and over the cell named by [which] otherwise. [begin()] names the cell at [0], the
    same one [front()] names, so a reference taken through it and the pop that removes the front
    meet on one address; an iterator with no positional meaning, such as the one [find()] returns,
    keeps naming a fresh cell. *)
let bind_iterator ~which ~has_token path location event container iter astate =
  let=* astate, (size, _) = Collection.to_internal_size_deref path Read location container astate in
  let** astate, elem =
    if PulseArithmetic.is_known_zero astate size then eval_end path location container astate
    else
      let** astate, index = index_of_end which path location container astate in
      Sat (Collection.element path location container index astate)
  in
  Sat (make_iterator ~has_token path location event container iter elem astate)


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


let erase ?(forget = true) this pos ret_iter container ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let event = Hist.call_event path location desc in
  let has_token = has_token container in
  let<++> astate =
    let=* astate =
      if forget then forget_ordered_map_cache path location this astate else Ok astate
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
    Collection.assign_size_constant path location this ~constant:IntLit.zero ~desc astate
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
    an element, or finds an equal one. [forget] is false when the caller has already said which key
    the insertion adds. *)
let node_insertion ?(forget = true) ~desc this args : model_no_non_disj =
 fun {path; location} astate ->
  let event = Hist.call_event path location desc in
  let<++> astate =
    let=* astate =
      if forget then forget_ordered_map_cache ~insertion:true path location this astate
      else Ok astate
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


(** The keys of a [std::map] or a [std::unordered_map] of integers. Each constant key can get a
    node, the element it names, and the facts known about it: whether it is in the map, and whether
    the last lookup of it still answers. A lookup of a key the map is known to have gives its node,
    so what was stored in the mapped value is what the lookup reads, and a lookup of a key the map
    is known not to have gives the end iterator. Anything else stays unknown: an input map, a
    symbolic key, the contents of a mapped value nothing has stored. *)
module KeyedMap = struct
  let key_field prefix key =
    Fieldname.make PulseOperations.pulse_model_type (prefix ^ IntLit.to_string key)


  let node_key key = key_field ordered_map_node_prefix key

  (* an earlier node of the key, which an erasure still invalidates *)
  let retired_key key = key_field ordered_map_retired_prefix key

  (* in the presence part *)
  let present_key key = key_field "__infer_ordered_map_present_" key

  (* in the absence part *)
  let absent_key key = key_field "__infer_ordered_map_absent_" key

  (* in both parts: a lookup of the key recorded its node, and since then no removal (presence part)
     or insertion (absence part) of a key not known here happened *)
  let lookup_valid_key key = key_field "__infer_ordered_map_lookup_valid_" key

  let presence_part = ordered_map_presence_field

  let absence_part = ordered_map_absence_field

  let is_std_type last = function
    | {Typ.desc= Tstruct (CppClass {name})} ->
        String.is_prefix (QualifiedCppName.to_qual_string name) ~prefix:"std::"
        && Option.exists (QualifiedCppName.extract_last name) ~f:(fun (name, _) ->
            String.equal (strip_template_args name) last )
    | _ ->
        false


  (* [std::less<Key>], [std::hash<Key>], [std::equal_to<Key>]: a conversion to another type could
     make different keys equivalent *)
  let is_std_functor_of last key typ =
    is_std_type last typ
    &&
    match typ.Typ.desc with
    | Tstruct (CppClass {template_spec_info= Template {args= [TType compared]}}) ->
        Typ.equal compared key
    | _ ->
        false


  let allocates_pairs_of key value allocator =
    is_std_type "allocator" allocator
    &&
    match allocator.Typ.desc with
    | Tstruct (CppClass {template_spec_info= Template {args= [TType pair]}}) -> (
        is_std_type "pair" pair
        &&
        match pair.Typ.desc with
        | Tstruct
            (CppClass {template_spec_info= Template {args= [TType alloc_key; TType alloc_value]}})
          ->
            Typ.equal alloc_key (Typ.set_to_const key) && Typ.equal alloc_value value
        | _ ->
            false )
    | _ ->
        false


  (* A mapped value of class type is only an address: its own models and methods decide what it
     holds. *)
  let is_supported_value value =
    Typ.is_int value || Typ.is_pointer value
    || match value.Typ.desc with Tstruct (CppClass _) -> true | _ -> false


  let map_class callee = callee_class_name callee |> Option.value ~default:"map"

  let container callee : Invalidation.std_container =
    match container_of_name (map_class callee) with Some UnorderedMap -> UnorderedMap | _ -> Map


  let desc callee = callee_desc callee (map_class callee)

  (* No equivalence of user-defined comparators, hashes or equalities, or constructor callbacks, is
     assumed. *)
  let supports callee =
    match Procname.get_class_type_name callee with
    | Some (CppClass {template_spec_info= Template {args}}) -> (
      match (map_class callee, args) with
      | "map", [TType key; TType value; TType compare; TType allocator] ->
          Typ.is_int key && is_supported_value value
          && is_std_functor_of "less" key compare
          && allocates_pairs_of key value allocator
      | "unordered_map", [TType key; TType value; TType hash; TType equal; TType allocator] ->
          Typ.is_int key && is_supported_value value && is_std_functor_of "hash" key hash
          && is_std_functor_of "equal_to" key equal
          && allocates_pairs_of key value allocator
      | _ ->
          false )
    | _ ->
        false


  let mapped_type callee =
    match Procname.get_class_type_name callee with
    | Some (CppClass {template_spec_info= Template {args= _ :: TType value :: _}}) ->
        Some value
    | _ ->
        None


  (* a new element of a map of scalars is value-initialized, which is what [operator[]] reads back *)
  let initializes_value callee =
    Option.exists (mapped_type callee) ~f:(fun value -> Typ.is_int value || Typ.is_pointer value)


  let edge astate addr field = Memory.find_edge_opt (fst addr) (FieldAccess field) astate

  let cache this astate = ordered_map_cache this astate

  let flag astate obj field =
    edge astate obj field
    |> Option.bind ~f:(fun (v, _) -> PulseArithmetic.as_constant_q astate v)
    |> Option.map ~f:(fun q -> not (Q.equal q Q.zero))


  (* a flag of a part of the cache, unset when the part is not known here *)
  let is_set astate cache part field =
    edge astate cache part
    |> Option.bind ~f:(fun part -> flag astate part field)
    |> Option.value ~default:false


  let write_flag _path _location cache part field value astate =
    let astate, part = Memory.eval_edge cache (FieldAccess part) astate in
    write_ordered_map_flag part field value astate


  (* the values of an integer type; [char] may be signed or unsigned *)
  let int_range (ikind : Typ.ikind) =
    let bits n ~signed =
      if signed then
        let half = Z.shift_left Z.one (n - 1) in
        (Z.neg half, Z.pred half)
      else (Z.zero, Z.pred (Z.shift_left Z.one n))
    in
    match ikind with
    | IBool ->
        (Z.zero, Z.one)
    | IChar ->
        (Z.zero, Z.of_int 127)
    | ISChar ->
        bits 8 ~signed:true
    | IUChar ->
        bits 8 ~signed:false
    | IShort ->
        bits 16 ~signed:true
    | IUShort ->
        bits 16 ~signed:false
    | IInt ->
        bits 32 ~signed:true
    | IUInt ->
        bits 32 ~signed:false
    | ILong | ILongLong ->
        bits 64 ~signed:true
    | IULong | IULongLong ->
        bits 64 ~signed:false
    | I128 ->
        bits 128 ~signed:true
    | IU128 ->
        bits 128 ~signed:false


  (* converting [z] to [typ] leaves it unchanged *)
  let representable (typ : Typ.t) z =
    match typ.desc with
    | Tint ikind ->
        let low, high = int_range ikind in
        Z.geq z low && Z.leq z high
    | _ ->
        false


  let key_type callee =
    match Procname.get_class_type_name callee with
    | Some (CppClass {template_spec_info= Template {args= TType key :: _}}) ->
        Some key
    | _ ->
        None


  (* The key as a constant of the key type. An argument converted to the key type, by the call or
     inside the library, keeps its value only when it is a value of that type. *)
  let key_value callee path location (key : _ FuncArg.t) astate =
    let* astate, (value, _) =
      if Typ.is_pointer key.typ then
        PulseOperations.eval_access path Read location key.arg_payload Dereference astate
      else Ok (astate, key.arg_payload)
    in
    let constant =
      PulseArithmetic.as_constant_q astate value
      |> Option.bind ~f:(fun q ->
          Option.some_if
            ( Z.equal (Q.den q) Z.one
            && Option.exists (key_type callee) ~f:(fun typ -> representable typ (Q.num q)) )
            (IntLit.of_big_int (Q.num q)) )
    in
    Ok (astate, constant)


  let is_empty path location this astate =
    let+ astate, (size, _) = Collection.to_internal_size_deref path Read location this astate in
    (astate, PulseArithmetic.is_known_zero astate size)


  let existing_node this key astate =
    cache this astate |> Option.bind ~f:(fun c -> edge astate c (node_key key))


  let is_live_node astate node =
    (not (AddressAttributes.is_end_of_collection node astate))
    && AddressAttributes.find_opt `Post node astate
       |> Option.bind ~f:Attributes.get_invalid
       |> Option.is_none


  let live_node this key astate =
    existing_node this key astate |> Option.filter ~f:(fun (node, _) -> is_live_node astate node)


  (* An empty map has no key, whatever the cache says: a map emptied by a callee, or moved from,
     keeps the cache of what it held. *)
  let presence path location this key astate =
    let* astate, empty = is_empty path location this astate in
    let known =
      if empty then Some false
      else
        match cache this astate with
        | None ->
            None
        | Some cache ->
            let missed =
              Option.exists (existing_node this key astate) ~f:(fun (node, _) ->
                  AddressAttributes.is_end_of_collection node astate )
              && is_set astate cache absence_part (lookup_valid_key key)
            in
            if is_set astate cache absence_part (absent_key key) || missed then Some false
            else if is_set astate cache presence_part (present_key key) then Some true
            else Option.some_if (is_set astate cache absence_part ordered_map_complete_field) false
    in
    Ok (astate, known)


  let ensure_cache path location this astate =
    match cache this astate with
    | Some cache ->
        Ok (astate, cache)
    | None ->
        let+ astate, empty = is_empty path location this astate in
        let astate, cache = materialize_ordered_map_cache this astate in
        let astate =
          if empty then
            write_flag path location cache absence_part ordered_map_complete_field true astate
          else astate
        in
        (astate, cache)


  let known_not_end path location this node astate =
    match eval_end path location this astate with
    | Sat (Ok (astate, endpoint)) | Sat (Recoverable ((astate, endpoint), _)) -> (
      match
        PulseArithmetic.and_equal (AbstractValueOperand node)
          (AbstractValueOperand (fst endpoint))
          astate
      with
      | Unsat _ ->
          true
      | Sat _ ->
          false )
    | Sat (FatalError _) | Unsat _ ->
        false


  (** What the node recorded for [key] says. It is the key's element when it is not the end
      iterator, as long as no removal of a key not known here happened since the key was found.
      Otherwise it answers only while no insertion or removal happened since the lookup that
      recorded it: an insertion may have added the key, a removal removed it. *)
  let recorded_node path location this key astate =
    match (cache this astate, live_node this key astate) with
    | Some cache, Some node ->
        let found_valid =
          is_set astate cache presence_part (present_key key)
          || is_set astate cache presence_part (lookup_valid_key key)
        in
        if found_valid && known_not_end path location this (fst node) astate then `Hit node
        else if
          is_set astate cache presence_part (lookup_valid_key key)
          && is_set astate cache absence_part (lookup_valid_key key)
        then `Current node
        else `Stale node
    | _ ->
        `None


  let value_reference path location callee elem astate =
    match Procname.get_class_type_name callee with
    | Some (CppClass {template_spec_info= Template {args= TType key_t :: TType value_t :: _}}) ->
        PulseOperations.eval_access path Read location elem
          (GenericMapCollection.pair_second_access key_t value_t)
          astate
    | _ ->
        Ok (astate, elem)


  (* the cache of [this] is its caller's: read from the pre, and not replaced here *)
  let is_callers_cache this astate =
    match Memory.find_edge_opt (fst this) (FieldAccess ordered_map_cache_field) astate with
    | None ->
        false
    | Some (cell, _) ->
        let in_pre =
          Memory.fold_edges ~pre_or_post:`Pre cell astate ~init:None
            ~f:(fun found (access, (value, _)) ->
              match (access : Access.t) with Dereference -> Some value | _ -> found )
        in
        let in_post = Memory.find_edge_opt cell Dereference astate |> Option.map ~f:fst in
        Option.is_some in_pre && Option.equal AbstractValue.equal in_pre in_post


  (** The caller's node of [key] when the cache is the caller's and no node of the key is known
      here: what is read or written through it reaches the caller's saved iterators and references,
      and an erasure invalidates it. *)
  let callers_node path location callee this key astate =
    match cache this astate with
    | Some cache
      when is_callers_cache this astate && Option.is_none (edge astate cache (node_key key)) ->
        let astate, node = Memory.eval_edge cache (FieldAccess (node_key key)) astate in
        let astate =
          match value_reference path location callee node astate with
          | Ok (astate, _) | Recoverable ((astate, _), _) ->
              astate
          | FatalError _ ->
              astate
        in
        Some (astate, node)
    | _ ->
        None


  (* The retired node of [key] may be the element [elem] names: what is written through the
     reference to [elem] may change it, so its mapped value becomes unknown. *)
  let forget_retired_value path location callee this key elem ~desc astate =
    match
      cache this astate |> Option.bind ~f:(fun cache -> edge astate cache (retired_key key))
    with
    | Some retired
      when is_live_node astate (fst retired) && not (AbstractValue.equal (fst retired) (fst elem))
      ->
        let+ astate, value = value_reference path location callee retired astate in
        AbductiveDomain.apply_unknown_effect
          (Hist.single_call path location desc)
          (fst value) astate
    | _ ->
        Ok astate


  (* [key] is not in the map *)
  let forget_erased_key path location cache key astate =
    write_flag path location cache presence_part (present_key key) false astate
    |> write_flag path location cache presence_part (lookup_valid_key key) false
    |> write_flag path location cache absence_part (absent_key key) true


  (* the map has [key]: what proved it absent, and a miss recorded before, no longer hold *)
  let mark_present path location this key astate =
    let+ astate, cache = ensure_cache path location this astate in
    write_flag path location cache presence_part (present_key key) true astate
    |> write_flag path location cache absence_part (absent_key key) false
    |> write_flag path location cache absence_part (lookup_valid_key key) false


  (* a lookup of [key] found [elem]; [retire] is the node it replaces *)
  let record_lookup path location this key elem ~retire astate =
    let+ astate, cache = ensure_cache path location this astate in
    let astate =
      match retire with
      | Some old ->
          set_ordered_map_edge cache (retired_key key) old astate
      | None ->
          astate
    in
    set_ordered_map_edge cache (node_key key) elem astate
    |> write_flag path location cache presence_part (lookup_valid_key key) true
    |> write_flag path location cache absence_part (lookup_valid_key key) true


  let new_node path location callee this key ~initialize astate =
    let=* astate, cache = ensure_cache path location this astate in
    let=* astate, elem = fresh_element path location this astate in
    (* The cache is only lookup evidence. Nodes remain owned by the collection after that
       evidence is forgotten, so clear() still invalidates previously returned references. *)
    let astate = set_ordered_map_edge cache (node_key key) elem astate in
    let=* astate = mark_present path location this key astate in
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


  (** Give [k], on every path, the node of [key] once the map has it: the recorded node when it is
      the key's element; otherwise a new node, value-initialized when [initialize] and the key is
      known to have been missing. A node an earlier lookup recorded is the element if that lookup
      found the key, so both cases are kept. *)
  let with_inserted_node ~initialize ~desc path location event callee this key astate ~k =
    let<*> astate, known = presence path location this key astate in
    let finish known existing astate =
      let<**> astate, elem =
        match existing with
        | Some elem ->
            Sat (Ok (astate, elem))
        | None ->
            new_node path location callee this key
              ~initialize:
                ( initialize
                && Option.equal Bool.equal known (Some false)
                && initializes_value callee )
              astate
      in
      let<*> astate = mark_present path location this key astate in
      let<**> astate =
        if Option.equal Bool.equal known (Some false) then
          Collection.increase_size path location this ~desc astate
        else if Option.equal Bool.equal known (Some true) then Sat (Ok astate)
        else set_size_positive path location event this astate
      in
      let<*> astate = forget_retired_value path location callee this key elem ~desc astate in
      k elem astate
    in
    match (known, recorded_node path location this key astate) with
    | Some false, _ ->
        finish known None astate
    | _, `Hit node ->
        finish (Some true) (Some node) astate
    | _, ((`Current node | `Stale node) as recorded) ->
        let<**> astate, endpoint = eval_end path location this astate in
        let hit =
          let<**> astate =
            PulseArithmetic.and_not_equal
              (AbstractValueOperand (fst node))
              (AbstractValueOperand (fst endpoint))
              astate
          in
          finish (Some true) (Some node) astate
        in
        let miss =
          let<**> astate =
            PulseArithmetic.and_equal
              (AbstractValueOperand (fst node))
              (AbstractValueOperand (fst endpoint))
              astate
          in
          let known =
            match (known, recorded) with
            | Some true, _ ->
                Some true
            | _, `Current _ ->
                Some false
            | _, `Stale _ ->
                None
          in
          finish known None astate
        in
        hit @ miss
    | _, `None -> (
        let<*> astate, _ = ensure_cache path location this astate in
        match callers_node path location callee this key astate with
        | Some (astate, node) ->
            finish known (Some node) astate
        | None ->
            finish known None astate )


  (* the most nodes a reference for a symbolic key is split on, one path each *)
  let max_aliased_nodes = 1

  (** A reference to the mapped value of a key that is no constant of the key type: of a node whose
      key it may equal, or of an element no node names. With [max_aliased_nodes] such nodes at most,
      each gets a path; with more, their mapped values become unknown instead, so that the paths of
      the caller are not crowded out. The nodes of a caller are such nodes too when the cache is the
      caller's: they get an unknown effect. [inserts] is for [operator[]], which inserts the key
      when it is missing. *)
  let symbolic_reference ~inserts this (key : _ FuncArg.t) : model_no_non_disj =
   fun ({path; location; callee_procname; ret= ret_id, _} as model_data) astate ->
    let desc = desc callee_procname in
    let event = Hist.call_event path location desc in
    let hist = Hist.single_call path location desc in
    let<*> astate, unknown_key =
      if Typ.is_pointer key.typ then
        PulseOperations.eval_access path Read location key.arg_payload Dereference astate
      else Ok (astate, key.arg_payload)
    in
    (* the caller's cache, if the map is the caller's, gets materialized: its nodes are aliases *)
    let<*> astate, _ = ensure_cache path location this astate in
    (* a constant that converting to the key type may change can be equal to any key *)
    let converted = Option.is_some (PulseArithmetic.as_constant_q astate (fst unknown_key)) in
    let equal_key constant =
      PulseArithmetic.and_equal
        (AbstractValueOperand (fst unknown_key))
        (ConstOperand (Cint constant)) astate
    in
    let candidates =
      match cache this astate with
      | None ->
          []
      | Some cache ->
          Memory.fold_edges (fst cache) astate ~init:[] ~f:(fun candidates (access, elem) ->
              match access with
              | FieldAccess field
                when String.is_prefix (Fieldname.get_field_name field)
                       ~prefix:ordered_map_node_prefix
                     && is_live_node astate (fst elem) -> (
                  let text =
                    String.chop_prefix_exn (Fieldname.get_field_name field)
                      ~prefix:ordered_map_node_prefix
                  in
                  let constant = IntLit.of_big_int (Z.of_string text) in
                  match equal_key constant with
                  | Sat _ ->
                      (constant, elem) :: candidates
                  | Unsat _ when converted ->
                      (constant, elem) :: candidates
                  | Unsat _ ->
                      candidates )
              | _ ->
                  candidates )
    in
    let astate =
      match cache this astate with
      | Some cache when is_callers_cache this astate ->
          AddressAttributes.add_one (fst cache)
            (UnknownEffect (CallEvent.Call callee_procname, hist))
            astate
      | _ ->
          astate
    in
    let return_value astate (value, value_hist) =
      PulseOperations.write_id ret_id (value, Hist.add_event event value_hist) astate
      |> Decompiler.add_call_source value (Call callee_procname) [(this, StdTyp.void)]
    in
    let unnamed_element astate =
      (* the key may be any key, including one known absent, here or in a caller *)
      let<*> astate =
        if inserts then
          let* astate, _ = ensure_cache path location this astate in
          forget_ordered_map_cache ~insertion:true path location this astate
        else Ok astate
      in
      mapped_value_reference ~inserts ~desc this model_data astate
    in
    if (not converted) && List.length candidates <= max_aliased_nodes then
      let matches =
        List.concat_map candidates ~f:(fun (constant, elem) ->
            let<**> astate =
              PulseArithmetic.and_equal
                (AbstractValueOperand (fst unknown_key))
                (ConstOperand (Cint constant)) astate
            in
            let<+> astate, value = value_reference path location callee_procname elem astate in
            return_value astate value )
      in
      let others =
        let<**> astate =
          List.fold candidates ~init:(Sat (Ok astate)) ~f:(fun result (constant, _) ->
              let** astate = result in
              PulseArithmetic.and_not_equal
                (AbstractValueOperand (fst unknown_key))
                (ConstOperand (Cint constant)) astate )
        in
        unnamed_element astate
      in
      matches @ others
    else
      let<*> astate =
        PulseResult.list_fold candidates ~init:astate ~f:(fun astate (_, elem) ->
            let+ astate, value = value_reference path location callee_procname elem astate in
            AbductiveDomain.apply_unknown_effect hist (fst value) astate )
      in
      unnamed_element astate


  let mapped_reference this (key : _ FuncArg.t) : model_no_non_disj =
   fun ({path; location; callee_procname; ret= ret_id, _} as model_data) astate ->
    let desc = desc callee_procname in
    let event = Hist.call_event path location desc in
    let<*> astate, constant = key_value callee_procname path location key astate in
    match constant with
    | None ->
        symbolic_reference ~inserts:true this key model_data astate
    | Some key ->
        with_inserted_node ~initialize:true ~desc path location event callee_procname this key
          astate ~k:(fun elem astate ->
            let<+> astate, (value, hist) =
              value_reference path location callee_procname elem astate
            in
            PulseOperations.write_id ret_id (value, Hist.add_event event hist) astate
            |> Decompiler.add_call_source value (Call callee_procname) [(this, StdTyp.void)] )


  (** [at()] of a key known to be there is a reference to the mapped value of its node, or of the
      caller's node when the cache is the caller's. Otherwise the reference is to an element no node
      names, and a node of the key that may be that element gets an unknown mapped value. *)
  let at this (key : _ FuncArg.t) : model_no_non_disj =
   fun ({path; location; callee_procname; ret= ret_id, _} as model_data) astate ->
    let desc = desc callee_procname in
    let event = Hist.call_event path location desc in
    let reference constant node astate =
      (* at() returns only when the key is there, as the generic model assumes *)
      let<**> astate = assume_non_empty path location this astate in
      let<*> astate =
        forget_retired_value path location callee_procname this constant node ~desc astate
      in
      let<+> astate, (value, hist) = value_reference path location callee_procname node astate in
      PulseOperations.write_id ret_id (value, Hist.add_event event hist) astate
      |> Decompiler.add_call_source value (Call callee_procname) [(this, StdTyp.void)]
    in
    let unknown astate = mapped_value_reference ~inserts:false ~desc this model_data astate in
    let<*> astate, constant = key_value callee_procname path location key astate in
    match constant with
    | None ->
        symbolic_reference ~inserts:false this key model_data astate
    | Some key -> (
        let<*> astate, known = presence path location this key astate in
        match (known, recorded_node path location this key astate) with
        | (Some true | None), `Hit node ->
            reference key node astate
        | (Some true | None), `None -> (
            let<*> astate, _ = ensure_cache path location this astate in
            match callers_node path location callee_procname this key astate with
            | Some (astate, node) ->
                reference key node astate
            | None ->
                unknown astate )
        | _, (`Current node | `Stale node) ->
            let<*> astate, value = value_reference path location callee_procname node astate in
            unknown
              (AbductiveDomain.apply_unknown_effect
                 (Hist.single_call path location desc)
                 (fst value) astate )
        | _ ->
            unknown astate )


  let find this key iter : model_no_non_disj =
   fun ({path; location; callee_procname} as model_data) astate ->
    let desc = desc callee_procname in
    let event = Hist.call_event path location desc in
    let<*> astate, constant = key_value callee_procname path location key astate in
    match constant with
    | None ->
        begin_or_find ~which:Unspecified this iter (container callee_procname) ~desc model_data
          astate
    | Some key ->
        let<*> astate, known = presence path location this key astate in
        let<**> astate, elem =
          if Option.equal Bool.equal known (Some false) then eval_end path location this astate
          else
            (* A lookup gives a node identity, not an insertion or a proof of closed-world
               membership/cardinality on an input map. *)
            let fresh ~retire astate =
              let=* astate, elem = fresh_element path location this astate in
              let=* astate, _ = ensure_cache path location this astate in
              (* the caller's node of the key may be the same element: it is retired, so that an
                 erasure still invalidates it *)
              let astate, retire =
                match retire with
                | Some _ ->
                    (astate, retire)
                | None -> (
                  match callers_node path location callee_procname this key astate with
                  | Some (astate, node) ->
                      (astate, Some node)
                  | None ->
                      (astate, None) )
              in
              let=* astate = record_lookup path location this key elem ~retire astate in
              if Option.equal Bool.equal known (Some true) then
                let** astate, endpoint = eval_end path location this astate in
                let++ astate =
                  PulseArithmetic.and_not_equal
                    (AbstractValueOperand (fst elem))
                    (AbstractValueOperand (fst endpoint))
                    astate
                in
                (astate, elem)
              else Sat (Ok (astate, elem))
            in
            match (known, recorded_node path location this key astate) with
            | _, `Hit node | None, `Current node ->
                Sat (Ok (astate, node))
            | _, (`Current old | `Stale old) ->
                fresh ~retire:(Some old) astate
            | _, `None ->
                fresh ~retire:None astate
        in
        let<+> astate = make_iterator ~has_token:false path location event this iter elem astate in
        astate


  (** [count()] and [contains()]: 1 for a constant key the map is known to have, 0 for one it is
      known not to have. The node of the last lookup is the end iterator exactly when the key is
      missing, as long as nothing was inserted or removed since. *)
  let count_key this (key : _ FuncArg.t) : model_no_non_disj =
   fun ({path; location; callee_procname; ret= ret_id, _} as model_data) astate ->
    let desc = desc callee_procname in
    let return present astate =
      let astate, value =
        PulseArithmetic.absval_of_int astate (if present then IntLit.one else IntLit.zero)
      in
      PulseOperations.write_id ret_id (value, Hist.single_call path location desc) astate
    in
    let<*> astate, constant = key_value callee_procname path location key astate in
    match constant with
    | None ->
        count ~desc this model_data astate
    | Some key -> (
        let<*> astate, known = presence path location this key astate in
        match (known, recorded_node path location this key astate) with
        | Some present, _ ->
            Basic.ok_continue (return present astate)
        | None, `Hit _ ->
            Basic.ok_continue (return true astate)
        | None, `Current probe ->
            let<**> astate, endpoint = eval_end path location this astate in
            let compare_probe equal astate =
              (if equal then PulseArithmetic.and_equal else PulseArithmetic.and_not_equal)
                (AbstractValueOperand (fst probe))
                (AbstractValueOperand (fst endpoint))
                astate
            in
            let found =
              let<++> astate = compare_probe false astate in
              return true astate
            in
            let missing =
              let<++> astate = compare_probe true astate in
              return false astate
            in
            found @ missing
        | None, (`Stale _ | `None) ->
            count ~desc this model_data astate )


  (* the key of an insertion: its first argument, or its second after a hint *)
  let inserted_key callee_procname path location (args : _ FuncArg.t list) astate =
    let pointee (arg : _ FuncArg.t) =
      match arg.typ.desc with Tptr (pointee, _) -> pointee | _ -> arg.typ
    in
    let is_hint arg =
      match (pointee arg).desc with
      | Tstruct name ->
          Option.exists (class_name name) ~f:is_iterator
      | _ ->
          false
    in
    let key_and_rest =
      match args with
      | key :: rest when Typ.is_int (pointee key) ->
          Some (key, rest)
      | hint :: key :: rest when is_hint hint && Typ.is_int (pointee key) ->
          Some (key, rest)
      | _ ->
          None
    in
    match key_and_rest with
    | None ->
        Ok (astate, None)
    | Some (key, rest) ->
        let+ astate, constant = key_value callee_procname path location key astate in
        (astate, Option.map constant ~f:(fun constant -> (constant, rest)))


  (** [emplace()], [try_emplace()], [insert()] and [emplace_hint()]: the map has the key afterwards,
      whether it was inserted or there already. An insertion of a key not known here may have added
      any key. *)
  let insertion this args : model_no_non_disj =
   fun ({path; location; callee_procname} as model_data) astate ->
    let desc = desc callee_procname in
    let<*> astate, key = inserted_key callee_procname path location args astate in
    let<*> astate =
      match key with
      | Some (key, _) ->
          mark_present path location this key astate
      | None ->
          let* astate, _ = ensure_cache path location this astate in
          forget_ordered_map_cache ~insertion:true path location this astate
    in
    node_insertion ~forget:false ~desc this args model_data astate


  (* any of the nodes may be the one a symbolic key names *)
  let forget_mapped_values path location callee this ~desc astate =
    match cache this astate with
    | None ->
        Ok astate
    | Some cache ->
        let hist = Hist.single_call path location desc in
        let nodes =
          Memory.fold_edges (fst cache) astate ~init:[] ~f:(fun nodes (access, elem) ->
              match access with
              | FieldAccess field
                when String.is_prefix (Fieldname.get_field_name field)
                       ~prefix:ordered_map_node_prefix
                     && is_live_node astate (fst elem) ->
                  elem :: nodes
              | _ ->
                  nodes )
        in
        PulseResult.list_fold nodes ~init:astate ~f:(fun astate elem ->
            let+ astate, value = value_reference path location callee elem astate in
            AbductiveDomain.apply_unknown_effect hist (fst value) astate )


  (** what [insert_or_assign()] stores in the mapped value of the node: a scalar, or nullptr in a
      smart pointer; any other value makes the mapped value unknown *)
  let assign_mapped_value path location callee ~desc elem (obj : _ FuncArg.t) astate =
    let=* astate, value = value_reference path location callee elem astate in
    let havoc astate =
      Sat
        (Ok
           (AbductiveDomain.apply_unknown_effect
              (Hist.single_call path location desc)
              (fst value) astate ) )
    in
    let is_scalar typ = Typ.is_int typ || Typ.is_pointer typ in
    match (mapped_type callee, obj.typ.desc) with
    | Some mapped, Tptr (stored_typ, _) when is_scalar mapped && is_scalar stored_typ ->
        let=* astate, ((stored_value, _) as stored) =
          PulseOperations.eval_access path Read location obj.arg_payload Dereference astate
        in
        (* the value converted to the mapped type: unchanged for a value of the same type, or for
           a constant the mapped type represents; anything else is not followed *)
        let unchanged =
          match (mapped.Typ.desc, stored_typ.Typ.desc) with
          | Tptr _, Tptr _ ->
              true
          | Tptr _, Tint _ ->
              PulseArithmetic.is_known_zero astate stored_value
          | Tint mapped_kind, Tint stored_kind ->
              Typ.equal_ikind mapped_kind stored_kind
              || Option.exists (PulseArithmetic.as_constant_q astate stored_value) ~f:(fun q ->
                  Z.equal (Q.den q) Z.one && representable mapped (Q.num q) )
          | _ ->
              false
        in
        if unchanged then
          Sat (PulseOperations.write_deref path location ~ref:value ~obj:stored astate)
        else havoc astate
    | Some mapped, Tptr (stored_typ, _)
      when (is_std_type "shared_ptr" mapped || is_std_type "unique_ptr" mapped)
           && Typ.is_int stored_typ ->
        let=* astate, (stored, _) =
          PulseOperations.eval_access path Read location obj.arg_payload Dereference astate
        in
        if PulseArithmetic.is_known_zero astate stored then
          PulseModelsSmartPointers.assign_value_nullptr path location value ~desc astate
        else havoc astate
    | _ ->
        havoc astate


  (** [insert_or_assign()] assigns the mapped value of the key's node, which a saved iterator or
      reference to it sees *)
  let insert_or_assign this args : model_no_non_disj =
   fun ({path; location; callee_procname} as model_data) astate ->
    let desc = desc callee_procname in
    let event = Hist.call_event path location desc in
    let<*> astate, key = inserted_key callee_procname path location args astate in
    match key with
    | Some (key, obj :: _) ->
        with_inserted_node ~initialize:false ~desc path location event callee_procname this key
          astate ~k:(fun elem astate ->
            let<**> astate =
              assign_mapped_value path location callee_procname ~desc elem obj astate
            in
            node_insertion ~forget:false ~desc this args model_data astate )
    | _ ->
        let<*> astate, cache = ensure_cache path location this astate in
        let<*> astate = forget_mapped_values path location callee_procname this ~desc astate in
        (* the caller's nodes may name the key too *)
        let astate =
          if is_callers_cache this astate then
            AddressAttributes.add_one (fst cache)
              (UnknownEffect (CallEvent.Call callee_procname, Hist.single_call path location desc))
              astate
          else astate
        in
        node_insertion ~desc this args model_data astate


  (** [erase(iterator)] of the node of a key erases that key. The key of any other element is not
      known here: what proved keys present is forgotten. *)
  let erase_at this pos ret_iter : model_no_non_disj =
   fun ({path; location; callee_procname} as model_data) astate ->
    let<*> astate, cache = ensure_cache path location this astate in
    let<*> astate, (elem, _) = load_field path location pos node_field astate in
    let is_elem node =
      match
        PulseArithmetic.and_not_equal (AbstractValueOperand node) (AbstractValueOperand elem) astate
      with
      | Unsat _ ->
          true
      | Sat _ ->
          false
    in
    let erased_key =
      Memory.fold_edges (fst cache) astate ~init:None ~f:(fun found (access, (node, _)) ->
          match (found, access) with
          | None, FieldAccess field
            when String.is_prefix (Fieldname.get_field_name field) ~prefix:ordered_map_node_prefix
                 && is_live_node astate node && is_elem node ->
              String.chop_prefix (Fieldname.get_field_name field) ~prefix:ordered_map_node_prefix
              |> Option.map ~f:(fun text -> IntLit.of_big_int (Z.of_string text))
          | _ ->
              found )
    in
    let<*> astate =
      match erased_key with
      | Some key ->
          Ok (forget_erased_key path location cache key astate)
      | None ->
          forget_ordered_map_cache path location this astate
    in
    erase ~forget:false this pos ret_iter (container callee_procname) ~desc:(desc callee_procname)
      model_data astate


  let erase (this : _ FuncArg.t) (key : _ FuncArg.t) : model_no_non_disj =
   fun ({path; location; callee_procname; ret= ret_id, _} as model_data) astate ->
    let desc = desc callee_procname in
    let<*> astate, constant = key_value callee_procname path location key astate in
    match constant with
    | None ->
        let<*> astate, empty = is_empty path location this.arg_payload astate in
        if empty then Basic.return_int ~desc 0L model_data astate
        else
          let<*> astate = forget_ordered_map_cache path location this.arg_payload astate in
          Basic.skipped_known_call [this; key] model_data astate
    | Some key ->
        let<*> astate, known = presence path location this.arg_payload key astate in
        let<*> astate, cache = ensure_cache path location this.arg_payload astate in
        (* the nodes of the key known here, or the caller's node when the cache is the caller's *)
        let astate, nodes =
          match
            List.filter_map [node_key key; retired_key key] ~f:(fun field -> edge astate cache field)
          with
          | [] -> (
            match callers_node path location callee_procname this.arg_payload key astate with
            | Some (astate, node) ->
                (astate, [node])
            | None ->
                (astate, []) )
          | nodes ->
              (astate, nodes)
        in
        (* a node of a key the map does not have is no element of it *)
        let astate =
          if Option.equal Bool.equal known (Some false) then astate
          else
            List.fold nodes ~init:astate ~f:(fun astate node ->
                if is_live_node astate (fst node) then
                  invalidate_element path location
                    (StdContainer (container callee_procname, Erase))
                    node astate
                else astate )
        in
        let astate = forget_erased_key path location cache key astate in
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


  (* the map is empty and known to be, in callers too *)
  let clear this : model_no_non_disj =
   fun ({path; location; callee_procname} as model_data) astate ->
    let container = container callee_procname in
    let desc = desc callee_procname in
    let is_node field =
      let name = Fieldname.get_field_name field in
      String.is_prefix name ~prefix:ordered_map_node_prefix
      || String.is_prefix name ~prefix:ordered_map_retired_prefix
    in
    let astate =
      match cache this astate with
      | None ->
          astate
      | Some cache ->
          Memory.fold_edges (fst cache) astate ~init:astate ~f:(fun astate (access, elem) ->
              match access with
              | FieldAccess field
                when is_node field && not (AddressAttributes.is_end_of_collection (fst elem) astate)
                ->
                  invalidate_element path location (StdContainer (container, Clear)) elem astate
              | _ ->
                  astate )
    in
    let astate, _ =
      install_ordered_map_cache (Hist.call_event path location desc) this ~complete:true astate
    in
    clear this container ~desc model_data astate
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
 fun {path; location} astate ->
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
  (* the keys and their nodes went with the elements *)
  let astate =
    if Option.is_some (ordered_map_cache other astate) then
      install_ordered_map_cache (Hist.call_event path location desc) other ~complete:true astate
      |> fst
    else astate
  in
  let<++> astate =
    Collection.assign_size_constant path location other ~constant:IntLit.zero ~desc astate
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
    ( on_container (fun _ ~desc -> Collection.default_constructor ~desc this) model_data astate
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
  let keyed_map_method name =
    -"std"
    &::+ (fun (_, procname) name ->
    List.mem ["map"; "unordered_map"] (strip_template_args name) ~equal:String.equal
    && KeyedMap.supports procname )
    &:: name
  in
  let keyed_map_matchers =
    [ keyed_map_method "operator[]" <>$ capt_arg_payload $+ capt_arg $--> KeyedMap.mapped_reference
    ; keyed_map_method "at" <>$ capt_arg_payload $+ capt_arg $--> KeyedMap.at
    ; keyed_map_method "find" <>$ capt_arg_payload $+ capt_arg $+ capt_arg_payload
      $--> KeyedMap.find
    ; keyed_map_method "count" <>$ capt_arg_payload $+ capt_arg $--> KeyedMap.count_key
    ; keyed_map_method "contains" <>$ capt_arg_payload $+ capt_arg $--> KeyedMap.count_key
    ; keyed_map_method "insert_or_assign" $ capt_arg_payload $++$--> KeyedMap.insert_or_assign ]
    @ List.map ["emplace"; "try_emplace"; "insert"; "emplace_hint"] ~f:(fun name ->
        keyed_map_method name $ capt_arg_payload $++$--> KeyedMap.insertion )
    @ [ keyed_map_method "erase" <>$ capt_arg_payload
        $+ capt_arg_payload_of_typ_exists (iterator_typs ())
        $+ capt_arg_payload $--> KeyedMap.erase_at
      ; keyed_map_method "erase" <>$ capt_arg $+ capt_arg $--> KeyedMap.erase
      ; keyed_map_method "clear" <>$ capt_arg_payload $--> KeyedMap.clear ]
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
  keyed_map_matchers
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
