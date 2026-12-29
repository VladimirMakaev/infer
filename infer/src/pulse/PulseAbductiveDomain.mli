(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
open PulseBasicInterface
module BaseDomain = PulseBaseDomain
module Decompiler = PulseDecompiler
module DecompilerExpr = PulseDecompilerExpr
module PathContext = PulsePathContext

(** {2 Abductive, value-normalizing layer on top of [BaseDomain]}

    The operations in this module take care of two things that are important for the safety of
    domain operations:

    1. Propagate operations on the current state to the pre-condition when necessary. This is the
    "abductive" part of the domain and follows the principles of biabduction as laid out in
    *Compositional Shape Analysis by Means of Bi-Abduction*, JACM, 2011,
    https://doi.org/10.1145/2049697.2049700. Simply put, a read from a memory location that is
    reachable from the precondition for the first time is taken to mean that this memory location
    had better been allocated since the beginning of the function for the operation to be safe,
    hence we "abduce" that this was the case and add it to the pre-condition (unless we already know
    that address to be invalid of course).

    2. Normalize values ([AbstractValue.t]) in and out of the state according to their canonical
    representatives as per the current path condition. The idea is that one can ask about any
    abstract value and functions in this API will normalize it as needed first before querying the
    abstract state, and normalize any value found in the abstract state as needed too. For example,
    values in the raw map corresponding to the memory are not necessarily normalized at all times
    but the API allows one to pretend they are by normalizing them on the fly. On the other hand,
    *keys* in the memory map are always normalized so values must be normalized before being looked
    up in the map and this module takes care of that transparently too. See also [PulseCanonValue].
*)

(** signature common to the "normal" [Domain], representing the post at the current program point,
    and the inverted [PreDomain], representing the inferred pre-condition*)
module type BaseDomainSig = sig
  (* private because the lattice is not the same for preconditions and postconditions so we don't
     want to confuse them *)
  type t = private BaseDomain.t [@@deriving compare, equal, yojson_of]
end

(** The post abstract state at each program point, or current state. *)
module PostDomain : BaseDomainSig

(** The inferred pre-condition at each program point, biabduction style.

    NOTE: [PreDomain] and [Domain] theoretically differ in that [PreDomain] should be the inverted
    lattice of [Domain], but since we never actually join states or check implication the two
    collapse into one. * *)
module PreDomain : BaseDomainSig

(** pre/post on a single program path *)
type t = private
  { post: PostDomain.t  (** state at the current program point*)
  ; pre: PreDomain.t  (** inferred procedure pre-condition leading to the current program point *)
  ; path_condition: Formula.t
        (** arithmetic facts true along the path (holding for both [pre] and [post] since abstract
            values are immutable) *)
  ; decompiler: Decompiler.t
  ; topl: PulseTopl.state
        (** state at of the Topl monitor at the current program point, when Topl is enabled *)
  ; tree_borrows: PulseTreeBorrows.state
        (** state of the Tree Borrows checker at the current program point, when it is enabled *)
  ; need_dynamic_type_specialization: AbstractValue.Set.t
        (** a set of abstract values that are used as receiver of method calls in the instructions
            reached so far *)
  ; transitive_info: TransitiveInfo.t  (** record transitive information inter-procedurally *)
  ; recursive_calls: PulseMutualRecursion.Set.t
  ; loop_invariant_under_inference: loop_invariant_under_inference Procdesc.IdMap.t
        (** for pulse eternal: infinite loop detection *)
  ; unknown_values: bool  (** did we generate at least one unknown abstract value on this path? *)
  ; skipped_calls: SkippedCalls.t  (** metadata: procedure calls for which no summary was found *)
  }

and loop_invariant_under_inference = {previous_astate_at_header: t list; astate_entry: t}
[@@deriving equal]

val leq : lhs:t -> rhs:t -> bool

val pp : Format.formatter -> t -> unit

val get_tree_borrows : t -> PulseTreeBorrows.state

val set_tree_borrows : PulseTreeBorrows.state -> t -> t

val mk_initial : Tenv.t -> ProcAttributes.t -> t

val are_same_values_as_pre_formals :
  Procdesc.t -> (AbstractValue.t * ValueHistory.t) list -> t -> bool

val mk_join_state :
     pre:PulseBaseStack.t * PulseBaseMemory.t * PulseBaseAddressAttributes.t
  -> post:PulseBaseStack.t * PulseBaseMemory.t * PulseBaseAddressAttributes.t
  -> Formula.t
  -> Decompiler.t
  -> need_dynamic_type_specialization:AbstractValue.Set.t
  -> PulseTopl.state
  -> TransitiveInfo.t
  -> PulseMutualRecursion.Set.t
  -> unknown_values:bool
  -> SkippedCalls.t
  -> t

(** Safe version of {!PulseBaseStack} *)
module Stack : sig
  val add : Var.t -> PulseBaseStack.value -> t -> t

  val remove_vars : Var.t list -> t -> t

  val fold :
    ?pre_or_post:[`Pre | `Post] -> (Var.t -> PulseBaseStack.value -> 'a -> 'a) -> t -> 'a -> 'a
  (** [pre_or_post] defaults to [`Post] *)

  val find_opt : ?pre_or_post:[`Pre | `Post] -> Var.t -> t -> PulseBaseStack.value option

  val eval : ValueHistory.t -> Var.t -> t -> t * ValueOrigin.t
  (** return the value of the variable in the stack or create a fresh one if needed *)

  val mem : [`Pre | `Post] -> Var.t -> t -> bool

  val exists : (Var.t -> PulseBaseStack.value -> bool) -> t -> bool

  val keys : t -> Var.t list

  val fold_merge :
       [`Pre | `Post]
    -> t
    -> t
    -> init:'acc
    -> f:
         (   'acc
          -> Var.t
          -> PulseBaseStack.value option
          -> PulseBaseStack.value option
          -> 'acc * PulseBaseStack.value option )
    -> 'acc * PulseBaseStack.t
end

(** Safe version of {!PulseBaseMemory} *)
module Memory : sig
  val add_edge :
       PathContext.t
    -> AbstractValue.t * ValueHistory.t
    -> PulseAccess.t
    -> AbstractValue.t * ValueHistory.t
    -> Location.t
    -> t
    -> t

  val eval_edge :
    AbstractValue.t * ValueHistory.t -> PulseAccess.t -> t -> t * (AbstractValue.t * ValueHistory.t)
  (** [eval_edge (addr,hist) access astate] follows the edge [addr --access--> .] in memory and
      returns what it points to or creates a fresh value if that edge didn't exist. *)

  val fold_edges :
       ?pre_or_post:[`Pre | `Post]
    -> AbstractValue.t
    -> (t, PulseAccess.t * (AbstractValue.t * ValueHistory.t), _) Container.fold
  (** [pre_or_post] defaults to [`Post] *)

  val find_edge_opt :
    AbstractValue.t -> PulseAccess.t -> t -> (AbstractValue.t * ValueHistory.t) option

  val exists_edge :
       ?pre_or_post:[`Pre | `Post]
    -> AbstractValue.t
    -> t
    -> f:(PulseAccess.t * (AbstractValue.t * ValueHistory.t) -> bool)
    -> bool
  (** [pre_or_post] defaults to [`Post] *)

  val fold_merge_edges :
       [`Pre | `Post]
    -> t * (AbstractValue.t * ValueHistory.t) option
    -> t * (AbstractValue.t * ValueHistory.t) option
    -> init:'acc
    -> f:
         (   'acc
          -> Access.t
          -> PulseBaseMemory.Edges.value option
          -> PulseBaseMemory.Edges.value option
          -> 'acc * PulseBaseMemory.Edges.value option )
    -> 'acc * PulseBaseMemory.value
  (** merge the stacks of the given astates into one and set the stack of the first abstract state
      to be the merged stack*)

  val dealias_post : t -> t
  (** Replace aliased locations (equal destinations of any two pointers) with fresh values. Which
      value gets replaced is arbitrary. For example, schematically, this turns [x|->z * y |->z] into
      [x|->z * y |->z'], with [z'] a fresh abstract value. This is used for abstraction. *)
end

val is_read_from_pre_cell : t -> AbstractValue.t * ValueHistory.t -> bool
(** whether the history of the value names a cell of the pre-condition that holds this value *)

(** Safe version of {!PulseBaseAddressAttributes} *)
module AddressAttributes : sig
  val abduce_one : AbstractValue.t -> Attribute.t -> t -> t
  (** add the attribute to the pre, if the address is in pre *)

  val abduce_all : AbstractValue.t -> Attributes.t -> t -> t
  (** [abduce_one] on each attribute in the set *)

  val add_one : AbstractValue.t -> Attribute.t -> t -> t
  (** add the attribute only to the post *)

  val add_all : AbstractValue.t -> Attributes.t -> t -> t
  (** [add_one] on each attribute in the set *)

  val find_opt : [`Pre | `Post] -> AbstractValue.t -> t -> Attributes.t option

  val forget_last_lookup_presence : AbstractValue.t -> t -> t
  (** Clear only the post lookup's membership proof, preserving its key fingerprints. *)

  val check_valid :
       PathContext.t
    -> ?must_be_valid_reason:Invalidation.must_be_valid_reason
    -> Trace.t
    -> AbstractValue.t
    -> t
    -> (t, Invalidation.t * Trace.t) result

  val check_non_null :
       PathContext.t
    -> Trace.t
    -> CallEvent.t
    -> int
    -> AbstractValue.t
    -> t
    -> (t, Invalidation.t * Trace.t) result
  (** like [check_valid] but only null values, rather than all invalid ones, are errors; abduces
      [MustBeNonNull] *)

  val check_initialized :
    PathContext.t -> Trace.t -> AbstractValue.t -> t -> (t, Attribute.UninitializedTyp.t) result

  val add_taint_sink : PathContext.t -> TaintItem.t -> Trace.t -> AbstractValue.t -> t -> t

  val invalidate : AbstractValue.t * ValueHistory.t -> Invalidation.t -> Location.t -> t -> t

  val begin_cpp_lifetime : AbstractValue.t -> t -> t
  (** Remove only a post-state invalidation that ended a lifetime in storage that is still there --
      [CppDelete] or [CppDestructedInPlace] -- when the caller has proved same-storage transparent
      replacement. This does not renew the object's owned pointees. *)

  val remove_cpp_lifetime_begun : AbstractValue.t -> t -> t
  (** forget that a new lifetime began in the storage at this address, because something has since
      ended one there. [invalidate] does this for an invalidation of this procedure's own; applying
      a summary has to do it for a callee's. *)

  val initialize : AbstractValue.t -> t -> t
  (** Remove "Uninitialized" attribute of the given address *)

  val uninitialize : AbstractValue.t -> Attribute.UninitializedTyp.t -> t -> t
  (** the value at the given address becomes uninitialized *)

  val set_uninitialized :
       Tenv.t
    -> PathContext.t
    -> [ `LocalDecl of Pvar.t * (AbstractValue.t * ValueHistory.t) option
         (** the second optional parameter is for the address of the variable *)
       | `Malloc of AbstractValue.t * ValueHistory.t
         (** the address parameter is a newly allocated address *) ]
    -> Typ.t
    -> Location.t
    -> t
    -> t
  (** Add "Uninitialized" attributes when a variable is declared or a memory is allocated by malloc.
  *)

  val absent_from_container : AbstractValue.t -> t -> t

  val is_absent_from_container : AbstractValue.t -> t -> bool

  val always_reachable : AbstractValue.t -> t -> t

  val allocate : Attribute.allocator -> AbstractValue.t -> Location.t -> t -> t

  val java_resource_release : AbstractValue.t -> t -> t

  val await_awaitable : AbstractValue.t -> t -> t

  val remove_hack_builder : AbstractValue.t -> t -> t [@@warning "-unused-value-declaration"]

  val set_hack_builder : AbstractValue.t -> Attribute.Builder.t -> t -> t

  val get_hack_builder : AbstractValue.t -> t -> Attribute.Builder.t option
  [@@warning "-unused-value-declaration"]

  val get_unawaited_awaitable : AbstractValue.t -> t -> Trace.t option

  val is_java_resource_released : AbstractValue.t -> t -> bool

  val csharp_resource_release : AbstractValue.t -> t -> t

  val is_csharp_resource_released : AbstractValue.t -> t -> bool

  val in_reported_retain_cycle : AbstractValue.t -> t -> t

  val is_in_reported_retain_cycle : AbstractValue.t -> t -> bool

  val add_dict_contain_const_keys : AbstractValue.t -> t -> t

  val remove_dict_contain_const_keys : AbstractValue.t -> t -> t

  val is_dict_contain_const_keys : AbstractValue.t -> t -> bool

  val add_dict_read_const_key : Timestamp.t -> Trace.t -> AbstractValue.t -> Fieldname.t -> t -> t

  val add_static_type : Tenv.t -> Typ.name -> AbstractValue.t -> Location.t -> t -> t

  val remove_allocation_attr : AbstractValue.t -> t -> t

  val remove_taint_attrs : AbstractValue.t -> t -> t

  val get_allocation_attr : AbstractValue.t -> t -> (Attribute.allocator * Trace.t) option

  val get_static_type : AbstractValue.t -> t -> Typ.Name.t option

  val get_closure_proc_name : AbstractValue.t -> t -> Procname.t option

  val get_copied_into : AbstractValue.t -> t -> Attribute.CopiedInto.t option

  val get_copied_return :
    AbstractValue.t -> t -> (AbstractValue.t * bool * Attribute.CopyOrigin.t * Location.t) option

  val remove_copied_return : AbstractValue.t -> t -> t

  val get_source_origin_of_copy : AbstractValue.t -> t -> AbstractValue.t option

  val get_taint_sources_and_sanitizers :
    AbstractValue.t -> t -> Attribute.TaintedSet.t * Attribute.TaintSanitizedSet.t

  val add_tainted : AbstractValue.t -> Attribute.TaintedSet.t -> t -> t

  val get_propagate_taint_from :
    AbstractValue.t -> t -> (Attribute.taint_propagation_reason * Attribute.taint_in list) option

  val is_end_of_collection : AbstractValue.t -> t -> bool

  val mark_as_end_of_collection : AbstractValue.t -> t -> t

  val is_std_vector_reserved : AbstractValue.t -> t -> bool

  val get_last_lookup : AbstractValue.t -> t -> AbstractValue.t option

  val std_vector_reserve : AbstractValue.t -> t -> t

  val add_copied_return :
       AbstractValue.t
    -> source:AbstractValue.t
    -> is_const_ref:bool
    -> Attribute.CopyOrigin.t
    -> Location.t
    -> t
    -> t

  val get_config_usage : AbstractValue.t -> t -> Attribute.ConfigUsage.t option

  val get_valid_returned_from_unknown : AbstractValue.t -> t -> AbstractValue.t list option

  val get_written_to : AbstractValue.t -> t -> (Timestamp.t * Trace.t) option

  val is_copied_from_unmovable_source : AbstractValue.t -> t -> bool

  val is_std_moved : AbstractValue.t -> t -> bool

  val get_address_of_stack_variable :
    AbstractValue.t -> t -> (Var.t * Location.t * ValueHistory.t) option

  val has_unknown_effect : AbstractValue.t -> t -> bool

  val is_uninitialized : AbstractValue.t -> t -> bool

  val is_global_initializer_called : AbstractValue.t -> t -> bool

  val is_hack_constinit_called : AbstractValue.t -> t -> bool
end

val should_havoc_if_unknown : unit -> [> `ShouldHavoc | `ShouldOnlyHavocResources]

val apply_unknown_effect :
     ?havoc_filter:(AbstractValue.t -> PulseAccess.t -> AbstractValue.t * ValueHistory.t -> bool)
  -> ValueHistory.t
  -> AbstractValue.t
  -> t
  -> t
(** do as much as possible to assume "the best" happened at that location: deallocate and initialize
    everything reachable from the address, then havoc all the edges starting from the address
    passing [havoc_filter] (by default everything passes the filter) *)

val transfer_ownership : AbstractValue.t -> t -> t
(** release this procedure from the obligation to free anything reachable from the address, and do
    nothing else. The dual of [apply_unknown_effect] for a callee that adopts what it is given
    without necessarily touching it: no havoc, no initialisation, no write *)

val overwrite_contents :
     ?havoc_filter:(AbstractValue.t -> bool)
  -> ?keep_allocations_within:Tenv.t * Typ.t
  -> ValueHistory.t
  -> AbstractValue.t
  -> t
  -> t
(** mark the address and the addresses reachable from it through field and array accesses with
    [ContentsOverwritten] and initialize them, and give fresh values to the cells at these addresses
    that pass [havoc_filter]; the addresses reachable from the old values of these cells lose their
    allocation attributes, except that [keep_allocations_within] names a type the caller writes
    every byte of, and then the cells that type accounts for keep theirs -- the destination may be a
    wider object than the copy, and what lies outside the type was not written. A field name carries
    the struct that owns it, so a write aimed at the WIDER object rather than at the object of that
    type fails to match at the root and keeps nothing at all, not even the part the copy covered. An
    object marked by [mark_copied_unseen] keeps nothing. *)

val mark_copied_unseen : AbstractValue.t -> t -> t
(** record that the values in the cells reachable from this address were read out by a copy whose
    destination got unknown contents, so nothing says where they went; a later [overwrite_contents]
    with [keep_allocations_within] drops their allocations rather than keeping them *)

val is_local : Var.t -> t -> bool

val is_known_equal : t -> AbstractValue.t -> AbstractValue.t -> bool
(** the state already proves that the two values are equal *)

val is_derived_from_another_address : t -> AbstractValue.t -> bool
(** whether [v] was computed by pointer arithmetic from a base address that is not [v] itself, and
    so names a location inside whatever object that base points into. A round trip that adds an
    offset and removes it again gets back to [v], so it does not count. *)

val cannot_be_equal_to_local_address : t -> AbstractValue.t -> AbstractValue.t -> bool

val is_address_of_local : t -> AbstractValue.t -> bool
(** the two values are distinct and one of them is the address of a local variable of the current
    function, so they cannot be equal: the values of the precondition are older than the local, and
    the values created since then, e.g. by unknown calls, are assumed not to be its address *)

val cannot_be_equal_by_local_storage : t -> AbstractValue.t -> AbstractValue.t -> bool
(** [cannot_be_equal_to_local_address], or the two values are distinct, neither is a computed
    address, and one of them is reached from the address of a local variable through declared fields
    while the other is reached in the same way from the address of another local variable only, or
    from the storage of a global or of a formal, or from the object that a formal still points to
    since the call *)

val find_post_cell_opt : AbstractValue.t -> t -> BaseDomain.cell option

val fold_all :
     ?var_filter:(Var.t -> bool)
  -> init:'accum
  -> finish:('accum -> 'final)
  -> f:(Var.t -> 'accum -> AbstractValue.t -> Access.t list -> ('accum, 'final) Continue_or_stop.t)
  -> ?f_revisit:(Var.t -> 'accum -> AbstractValue.t -> Access.t list -> 'accum)
  -> t
  -> [`Post | `Pre]
  -> 'final

val reachable_addresses_from :
     ?edge_filter:(Access.t -> bool)
  -> AbstractValue.t Seq.t
  -> t
  -> [`Pre | `Post]
  -> AbstractValue.Set.t
(** Compute the set of abstract addresses that are reachable from given abstract addresses. *)

val get_unreachable_attributes : t -> AbstractValue.t list
(** collect the addresses that have attributes but are unreachable in the current post-condition *)

val finalize_all_hack_builders : t -> t

val mark_potential_leaks : Location.t -> dead_roots:Var.t list -> t -> t

val add_recursive_call :
  Location.t -> Procname.t -> (AbstractValue.t * ValueHistory.t) list -> t -> t

val add_recursive_calls : PulseMutualRecursion.Set.t -> t -> t

val add_skipped_call : Procname.t -> Trace.t -> t -> t

val add_skipped_calls : SkippedCalls.t -> t -> t

val add_missed_captures : Typ.Name.Set.t -> t -> t

val declare_unknown_values : t -> t

val set_path_condition : Formula.t -> t -> t

val forget_function_applications_equal_to : AbstractValue.t -> t -> t
(** unknown functions are assumed to return the same value when called with the same arguments; once
    the caller releases the value, eg by freeing it or closing it, later calls can return it again
    as a new resource *)

val is_object_rewrite_procname : Procname.t -> bool
(** constructors, destructors and copy assignments: they rewrite the object they are called on *)

val is_rewritten_for_callers : Attributes.t -> bool
(** the attributes of a cell of a procedure's post make it written for the procedure's callers,
    whatever its edges: its object was rebuilt (a new lifetime, overwritten contents, an unknown
    constructor, destructor or assignment of it, a model's change of it) or an unknown call wrote it
    ([UnknownEffect] with [WrittenTo]). The other arguments of an unknown constructor, destructor or
    assignment and the object of a call that has a const version have [UnknownEffect] alone: callers
    keep their results of skipped calls on them. *)

val reachable_storage_from : t -> AbstractValue.t Seq.t -> AbstractValue.Set.t
(** the storage of objects: their addresses and what their field and array edges reach, neither what
    their pointers point to nor what the fields of Pulse's models lead to *)

val forget_pure_calls_on_storage : written:AbstractValue.Set.t Lazy.t -> t -> t
(** an executed write changes the cells [written]: forget the earlier results of the skipped calls
    whose arguments' storage (see {!reachable_storage_from}) contains one of them, since the same
    calls may now return something else. [written] is computed only when there are such results, and
    only for C-family languages. A result obtained in the state at the start of the procedure, whose
    storage nothing has rewritten since, is kept for callers, see
    {!Formula.forget_function_applications_with_actual}. [Memory.add_edge] and [set_post_cell] call
    it for the cell they write. *)

val record_entry_results_on_storage : written:AbstractValue.Set.t Lazy.t -> t -> t
(** for an unknown call that writes the cells [written], which keeps the results of skipped calls on
    them but which callers take for a write: tag those results so that callers do not take them as
    current, and record them also as obtained in the state at the start of the procedure, when
    nothing has written their storage since for callers, so that callers can use them in their own
    current state (see {!Formula.forget_function_applications_with_actual} with [keep_current]) *)

val rewrite_object : before:t -> AbstractValue.t -> t -> t
(** the object at the address is rebuilt or changed by something that is not a store: forget the
    results of skipped calls on its whole storage in [before] and mark it [ObjectRewritten] for
    callers *)

val storage_is_unmodified_since_pre : t -> AbstractValue.t -> bool
(** the storage of the value holds what it held at the start of the procedure as callers see writes:
    no cell of it is rewritten for them (see {!is_rewritten_for_callers}), nor [WrittenTo] with an
    edge, but those of Pulse's models, holding a new value *)

val get_loop_invariant_under_inference :
  Procdesc.Node.id -> t -> loop_invariant_under_inference option

val add_loop_invariant_under_inference : Procdesc.Node.id -> t -> t

val set_loop_invariant_under_inference : Procdesc.Node.id -> entry:t -> t -> t

val record_transitive_access : Location.t -> t -> t

val record_call_resolution :
     caller:Procdesc.t
  -> Location.t
  -> TransitiveInfo.Callees.call_kind
  -> TransitiveInfo.Callees.resolution
  -> t
  -> t

val add_need_dynamic_type_specialization : AbstractValue.t -> t -> t

val map_decompiler : t -> f:(Decompiler.t -> Decompiler.t) -> t

val add_block_source : AbstractValue.t -> string -> t -> t

val set_post_edges : AbstractValue.t -> PulseBaseMemory.Edges.t -> t -> t
(** directly set the edges for the given address, bypassing abduction altogether *)

val set_post_cell :
  PathContext.t -> AbstractValue.t * ValueHistory.t -> BaseDomain.cell -> Location.t -> t -> t
(** directly set the edges and attributes for the given address, bypassing abduction altogether *)

val fold_pointer_targets :
     ?filter_name:(Typ.name -> bool)
  -> ?filter_field:(Fieldname.t -> bool)
  -> ?abduce:bool
  -> Tenv.t
  -> PathContext.t
  -> [ `LocalDecl of Pvar.t * (AbstractValue.t * ValueHistory.t) option
     | `Malloc of AbstractValue.t * ValueHistory.t ]
  -> Typ.t
  -> Location.t
  -> f:(AbstractValue.t * ValueHistory.t -> t -> t)
  -> t
  -> t
(** Call the provided [f] on each address in memory corresponding to a field in the struct (or
    primitive value) starting at the provided address. Also deals with nested struct values. Each
    address is reused if already present, or created in the heap (or stack if the address comes from
    a [`LocalDecl]) before calling [f]. A struct whose name fails [filter_name] and a field that
    fails [filter_field] are skipped with everything below them. With [abduce], a missing field is
    evaluated as a read would ([Memory.eval_edge]) instead of created in the post only, so a callee
    reaches the caller's cells rather than replacing the caller's subobject. *)

val initialize_array_after_store :
     ?initialize_backing:bool
  -> tenv:Tenv.t
  -> element_typ:Typ.t
  -> get_struct_name:(unit -> Typ.Name.t option)
  -> AbstractValue.t
  -> AbstractValue.t
  -> t
  -> t
(** Preserve closed scalar-array defaults after known stores; retain coarse effects elsewhere.
    [initialize_backing=false] limits the effect to the guarded existing named field. *)

val incorporate_new_eqs :
     Formula.new_eqs
  -> t
  -> ( t
     , [> `PotentialInvalidAccess of
          t * AbstractValue.t * (Trace.t * Invalidation.must_be_valid_reason option) ] )
     result
     SatUnsat.t
(** Check that the new equalities discovered are compatible with the current pre and post heaps,
    e.g. [x = 0] is not compatible with [x] being allocated, and [x = y] is not compatible with [x]
    and [y] being allocated separately. In those cases, the result is [Unsat]. *)

val incorporate_new_eqs_on_val : Formula.new_eqs -> AbstractValue.t -> AbstractValue.t
(** Similar to [incorporate_new_eqs], but apply to an abstract value. *)

module Summary : sig
  (** private type to make sure {!of_post} is always called when creating summaries and that it is
      not called twice *)
  type summary = private t [@@deriving compare, equal, yojson_of]

  val add_need_dynamic_type_specialization : AbstractValue.t -> summary -> summary

  val of_post :
       ProcAttributes.t
    -> Location.t
    -> t
    -> ( summary
       , [> `JavaResourceLeak of summary * t * JavaClassName.t * Trace.t * Location.t
         | `UnawaitedAwaitable of summary * t * Trace.t * Location.t
         | `HackUnfinishedBuilder of summary * t * Trace.t * Location.t * HackClassName.t
         | `CSharpResourceLeak of summary * t * CSharpClassName.t * Trace.t * Location.t
         | `MemoryLeak of summary * t * Attribute.allocator * Trace.t * Location.t
         | `PotentialInvalidAccessSummary of
           summary * t * DecompilerExpr.t * (Trace.t * Invalidation.must_be_valid_reason option) ]
       )
       result
       SatUnsat.t
  (** Trim the state down to just the procedure's interface (formals and globals), and simplify and
      normalize the state. *)

  val leq : lhs:summary -> rhs:summary -> bool

  val pp : F.formatter -> summary -> unit

  val get_pre : summary -> BaseDomain.t

  val get_post : summary -> BaseDomain.t

  val get_path_condition : summary -> Formula.t

  val get_topl : summary -> PulseTopl.state

  val get_tree_borrows : summary -> PulseTreeBorrows.state

  val heap_paths_that_need_dynamic_type_specialization :
    summary -> AbstractValue.t Specialization.HeapPath.Map.t

  val get_recursive_calls : summary -> PulseMutualRecursion.Set.t

  val contains_unknown_values : summary -> bool

  val get_skipped_calls : summary -> SkippedCalls.t

  val is_heap_allocated : summary -> AbstractValue.t -> bool
  (** whether the abstract value provided has edges in the pre or post heap *)

  val get_must_be_valid :
       AbstractValue.t
    -> summary
    -> (Timestamp.t * Trace.t * Invalidation.must_be_valid_reason option) option

  val remove_all_must_not_be_tainted : ?kinds:TaintConfig.Kind.Set.t -> summary -> summary

  val remove_all_must_be_initialized : summary -> summary

  val remove_must_be_initialized_of_fields : Pvar.t -> f:(Fieldname.t -> bool) -> summary -> summary
  (** the fields [fld] such that [f fld] of the object that the formal [pvar] points to in the
      precondition no longer need to be initialized *)

  val pre_heap_has_assumptions : summary -> bool
  (** whether the pre heap encodes some assumptions about values: either a value is restricted (>=
      0) or there is sharing in the heap. Both represent implicit assumptions that the program must
      have made. Sharing of a value that a condition makes equal to a constant is not an assumption:
      the cells are equal to the same constant, and summary creation makes the conditions on that
      value as latent as the conditions on each of the cells. *)

  val reads_global : f:(Pvar.t -> bool) -> summary -> bool
  (** whether the pre reads the contents of a global variable that satisfies [f] *)

  val unsafe_from_join : t -> summary

  type t = summary [@@deriving compare, equal, yojson_of]

  val get_transitive_info : t -> TransitiveInfo.t
end

val add_event_to_value_origin :
  ?written:bool -> PathContext.t -> Location.t -> ValueHistory.event -> ValueOrigin.t -> t -> t
(** [written] (default [true]) records a write to the memory cell holding the value, if any *)

val transfer_transitive_info_to_caller : Procname.t -> Location.t -> Summary.t -> t -> t

module Topl : sig
  val small_step : Tenv.t -> Location.t -> PulseTopl.event -> t -> t

  val large_step :
       call_location:Location.t
    -> callee_proc_name:Procname.t
    -> substitution:(AbstractValue.t * ValueHistory.t) AbstractValue.Map.t
    -> callee_summary:PulseTopl.state
    -> callee_is_manifest:bool
    -> t
    -> t

  val report_errors : Procdesc.t -> Errlog.t -> pulse_is_manifest:bool -> Summary.t -> unit
end

(** see {!PulseCanonValue} *)
module CanonValue : sig
  include PulseCanonValue.S with type astate = t

  val downcast : t -> AbstractValue.t
end
