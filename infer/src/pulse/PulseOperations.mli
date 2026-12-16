(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface
open PulseOperationResult.Import

type t = AbductiveDomain.t

val check_addr_access :
     PathContext.t
  -> ?must_be_valid_reason:Invalidation.must_be_valid_reason
  -> ?origin:ValueOrigin.t
  -> ?volatile_access:bool
  -> access_mode
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> t
  -> t AccessResult.t
(** Check that the [address] is not known to be invalid. [origin], when the caller has one, only
    names the address in the report: see {!PulseAbductiveDecompiler.find_from_origin}.
    [volatile_access] marks an access through a volatile-qualified lvalue: a memory-mapped register
    rather than ordinary program memory. Such an access does not report a dereference of a NON-ZERO
    constant address, which is how a device register is legitimately addressed. A null dereference
    still reports. *)

val check_non_null :
     PathContext.t
  -> Location.t
  -> CallEvent.t
  -> int
  -> AbstractValue.t * ValueHistory.t
  -> t
  -> t AccessResult.t
(** Check that the [address] passed to the parameter at the given 1-based position of the callee is
    not known to be null *)

module Closures : sig
  val check_captured_addresses :
    PathContext.t -> Location.t -> AbstractValue.t -> t -> t AccessResult.t
  (** assert the validity of the addresses captured by the lambda *)
end

val pulse_model_type : Typ.name
(** Struct type name of "__infer_pulse_model" *)

val invalidate_string_contents_proofs : AbductiveDomain.t -> AbductiveDomain.t

module ModeledField : sig
  val string_length : Fieldname.t
  (** Modeled field for string length *)

  val internal_string : Fieldname.t
  (** Modeled field for internal string *)

  val string_contents_unknown : Fieldname.t
  (** Model-only uncertainty after character references escape. *)

  val vector_search_index : Fieldname.t

  val internal_ref_count : Fieldname.t
  (** Modeled field for reference_counting *)

  val shared_ptr_count : Fieldname.t
  (** Modeled field of a [std::shared_ptr] pointing to its reference count *)

  val delegated_release : Fieldname.t
  (** Modeled field for resource release delegation *)

  val swift_optional_marker : Fieldname.t
  (** Validity marker for a Swift [Optional<T>]. *)

  val swift_optional_value : Fieldname.t
  (** Payload of a Swift [Optional<T>]. *)

  val swift_event_handler : Fieldname.t
  (** Strong field a setter-style retain-cycle model attaches to a receiver to point at a
      `setEventHandler`-style callback block (e.g. [DispatchSourceProtocol.setEventHandler]). *)

  val swift_cancel_handler : Fieldname.t
  (** Strong field a setter-style retain-cycle model attaches to a receiver to point at a
      `setCancelHandler`-style callback block (e.g. [DispatchSourceProtocol.setCancelHandler]). *)

  val objc_attached_block : Fieldname.t
  (** Strong field a setter-style retain-cycle model attaches to an ObjC receiver to point at a
      block the receiver retains internally (e.g. [-[NSOperationQueue addOperationWithBlock:]]). *)

  val weak_ptr_pointer : Fieldname.t
  (** Pointer to the object observed by a [std::weak_ptr] *)

  val weak_ptr_count : Fieldname.t
  (** Pointer to the reference count of the object observed by a [std::weak_ptr], shared with the
      [std::shared_ptr]s owning the object *)
end

val conservatively_initialize_args : AbstractValue.t list -> t -> t
(** Set all reachable values from the given list as initialized conservatively. *)

val remove_allocation_attr_transitively : AbstractValue.t list -> t -> t
(** Remove allocation attribute (if any) on all reachable values from the given list. *)

val forget_file_descriptors_passed_by_value : (AbstractValue.t * Typ.t) list -> t -> t
(** Remove the allocation attribute of the file descriptors among the given non-pointer arguments,
    for calls that can take ownership of them. *)

val eval :
     PathContext.t
  -> ?volatile_access:bool
  -> access_mode
  -> Location.t
  -> Exp.t
  -> t
  -> (t * (AbstractValue.t * ValueHistory.t)) PulseOperationResult.t
(** Use the stack and heap to evaluate the given expression down to an abstract address representing
    its value.

    Return an error state if it traverses some known invalid address or if the end destination is
    known to be invalid. *)

val eval_to_value_origin :
     PathContext.t
  -> ?volatile_access:bool
  -> access_mode
  -> Location.t
  -> Exp.t
  -> t
  -> (t * ValueOrigin.t) PulseOperationResult.t

val eval_var : PathContext.t -> Location.t -> Pvar.t -> t -> t * (AbstractValue.t * ValueHistory.t)
(** Similar to eval but for pvar only. Always succeeds. *)

val eval_ident : Ident.t -> t -> t * (AbstractValue.t * ValueHistory.t)

val va_args_global : int -> Pvar.t
(** [va_args_global n] is the global through which the [n]th variadic argument of a call to a C
    variadic function is passed to the callee's [va_arg] *)

val prune :
     Procdesc.t
  -> PathContext.t
  -> Location.t
  -> condition:Exp.t
  -> t
  -> (t * ValueHistory.t) AccessResult.t SatUnsat.t list
(** one result per case of [condition] *)

val eval_deref :
     PathContext.t
  -> ?must_be_valid_reason:Invalidation.must_be_valid_reason
  -> Location.t
  -> Exp.t
  -> t
  -> (t * (AbstractValue.t * ValueHistory.t)) AccessResult.t SatUnsat.t
(** Like [eval] but evaluates [*exp]. *)

val eval_deref_to_value_origin :
     PathContext.t
  -> ?must_be_valid_reason:Invalidation.must_be_valid_reason
  -> ?volatile_access:bool
  -> Location.t
  -> Exp.t
  -> t
  -> (t * ValueOrigin.t) AccessResult.t SatUnsat.t

val eval_access :
     PathContext.t
  -> ?must_be_valid_reason:Invalidation.must_be_valid_reason
  -> access_mode
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> Access.t
  -> t
  -> (t * (AbstractValue.t * ValueHistory.t)) AccessResult.t
(** Like [eval] but starts from an address instead of an expression, checks that it is valid, and if
    so dereferences it according to the access. *)

val eval_access_to_value_origin :
     PathContext.t
  -> ?must_be_valid_reason:Invalidation.must_be_valid_reason
  -> ?volatile_access:bool
  -> access_mode
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> Access.t
  -> t
  -> (t * ValueOrigin.t) AccessResult.t

val eval_deref_access :
     PathContext.t
  -> ?must_be_valid_reason:Invalidation.must_be_valid_reason
  -> access_mode
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> Access.t
  -> t
  -> (t * (AbstractValue.t * ValueHistory.t)) AccessResult.t
(** Like [eval_access] but does additional dereference. *)

val eval_proc_name :
  PathContext.t -> Location.t -> Exp.t -> t -> (t * Procname.t option) AccessResult.t SatUnsat.t

val hack_propagates_type_on_load :
  Tenv.t -> PathContext.t -> Location.t -> Exp.t -> AbstractValue.t -> t -> t

val add_static_type_objc_swift_class : Tenv.t -> Typ.t -> AbstractValue.t -> Location.t -> t -> t

val havoc_id : Ident.t -> ValueHistory.t -> t -> t

val havoc_deref_field :
     PathContext.t
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> Fieldname.t
  -> ValueHistory.t
  -> t
  -> t AccessResult.t
(** Havoc dereferenced field address. *)

val union_copies :
     Tenv.t
  -> t
  -> src:AbstractValue.t
  -> src_exp:Exp.t
  -> (Fieldname.t list * Typ.Name.t) list
  -> (Access.t list * (AbstractValue.t * ValueHistory.t)) list
(** what a copy of the object at [src], the value of the argument [src_exp], copies of its unions,
    given by their fields from [src] and their types, as the copy and move constructors and
    assignments that the compiler defines for a union do: the cells, with their accesses from [src],
    and their values. Infer models each member as a field of its own, so these are only the cells
    written after every write to bytes they share: to the other members, through the address of an
    enclosing object, or through a type the union does not have; none if one of these writes left no
    date, eg an unknown effect without one, if an equation relates an address of the objects
    involved to another one (pointer arithmetic, bitwise operations), or if the objects that contain
    [src] are not known. Only the constants 0 and 1 and the symbolic values of pointer cells are
    copied, and never what may own memory (allocations, values of the callers) nor bit-fields. The
    work is bounded, whatever the size of the rest of the state. *)

val write_union_copies :
     PathContext.t
  -> Location.t
  -> dst:AbstractValue.t * ValueHistory.t
  -> (Access.t list * (AbstractValue.t * ValueHistory.t)) list
  -> t
  -> t
(** write the result of [union_copies] into the cells of the object at [dst], once the call that
    copies them has been applied: dated after it, ie after its unknown effects *)

val realloc_pvar :
  Tenv.t -> PathContext.t -> set_uninitialized:bool -> Pvar.t -> Typ.t -> Location.t -> t -> t

val write_id : Ident.t -> AbstractValue.t * ValueHistory.t -> t -> t
(** does not record the value origin, unlike [write_load_id], so only use for return values *)

val write_id_indexed_return :
     proc_desc:Procdesc.t
  -> record_name:Typ.Name.t
  -> element_typ:Typ.t
  -> base:AbstractValue.t * ValueHistory.t
  -> Ident.t
  -> AbstractValue.t * ValueHistory.t
  -> t
  -> t
(** Preserve a capture-certified scalar indexed-return origin for the actual store only. *)

val write_load_id : Ident.t -> ValueOrigin.t -> t -> t

val read_id : Ident.t -> t -> (AbstractValue.t * ValueHistory.t) option

val write_field :
     PathContext.t
  -> Location.t
  -> ref:AbstractValue.t * ValueHistory.t
  -> Fieldname.t
  -> obj:AbstractValue.t * ValueHistory.t
  -> t
  -> t AccessResult.t
(** write the edge [ref --.field--> obj] *)

val write_deref_field :
     PathContext.t
  -> Location.t
  -> ref:AbstractValue.t * ValueHistory.t
  -> Fieldname.t
  -> obj:AbstractValue.t * ValueHistory.t
  -> t
  -> t AccessResult.t
(** write the edge [ref --.field--> _ --*--> obj] *)

val write_arr_index :
     PathContext.t
  -> Location.t
  -> ref:AbstractValue.t * ValueHistory.t
  -> index:AbstractValue.t
  -> obj:AbstractValue.t * ValueHistory.t
  -> t
  -> t AccessResult.t
(** write the edge [ref[index]--> obj] *)

val write_deref :
     PathContext.t
  -> ?must_be_valid_reason:Invalidation.must_be_valid_reason
  -> ?volatile_access:bool
  -> Location.t
  -> ref:AbstractValue.t * ValueHistory.t
  -> obj:AbstractValue.t * ValueHistory.t
  -> t
  -> t AccessResult.t
(** write the edge [ref --*--> obj] *)

val write_deref_with_origin :
     tenv:Tenv.t
  -> proc_desc:Procdesc.t
  -> element_typ:Typ.t
  -> PathContext.t
  -> ?volatile_access:bool
  -> Location.t
  -> ref:ValueOrigin.t
  -> obj:AbstractValue.t * ValueHistory.t
  -> t
  -> t AccessResult.t
(** Like [write_deref], preserving indexed stores' backing-location initialization effect. *)

(** the way that was used to get to the invalidated address in the state; this is used to record the
    invalidation point in its history in addition to inside the [Invalid] attribute *)
type invalidation_access =
  | MemoryAccess of
      {pointer: AbstractValue.t * ValueHistory.t; access: Access.t; hist_obj_default: ValueHistory.t}
      (** the value was read from the heap following the [access] edge at address [pointer] *)
  | StackAddress of Var.t * ValueHistory.t  (** the value was read from the stack *)
  | UntraceableAccess  (** we don't know where the value came from; avoid using if possible *)

val invalidate :
     PathContext.t
  -> invalidation_access
  -> Location.t
  -> Invalidation.t
  -> AbstractValue.t * ValueHistory.t
  -> t
  -> t
(** record that the address is invalid *)

val check_and_invalidate :
     PathContext.t
  -> invalidation_access
  -> Location.t
  -> Invalidation.t
  -> AbstractValue.t * ValueHistory.t
  -> t
  -> t AccessResult.t
(** check that the address is currently valid then record that the address is now invalid *)

val always_reachable : AbstractValue.t -> t -> t

val allocate : Attribute.allocator -> Location.t -> AbstractValue.t -> t -> t

val is_allocated : AbstractValue.t -> t -> bool

val get_unawaited_awaitable : AbstractValue.t -> t -> Trace.t option

val java_resource_release : recursive:bool -> AbstractValue.t -> t -> t
(** releases the resource of the argument, and recursively calls itself on the delegated resource if
    [recursive==true] *)

val csharp_resource_release : recursive:bool -> AbstractValue.t -> t -> t
(** releases the resource of the argument, and recursively calls itself on the delegated resource if
    [recursive==true] *)

val add_dict_contain_const_keys : AbstractValue.t -> t -> t

val abduce_must_be_awaited : AbstractValue.t -> t -> t

val remove_dict_contain_const_keys : AbstractValue.t -> t -> t

val add_dict_read_const_key :
     Timestamp.t
  -> Trace.t
  -> AbstractValue.t
  -> Fieldname.t
  -> t
  -> (t, AccessResult.error) PulseResult.t

val remove_allocation_attr : AbstractValue.t -> t -> t

val invalidate_access :
     PathContext.t
  -> Location.t
  -> Invalidation.t
  -> AbstractValue.t * ValueHistory.t
  -> Access.t
  -> t
  -> t
(** record that what the address points via the access to is invalid *)

val invalidate_deref_access :
     PathContext.t
  -> Location.t
  -> Invalidation.t
  -> AbstractValue.t * ValueHistory.t
  -> Access.t
  -> t
  -> t
(** Like [invalidate_access] but invalidates dereferenced address. *)

val invalidate_array_elements :
     PathContext.t
  -> Location.t
  -> Invalidation.t
  -> AbstractValue.t * ValueHistory.t
  -> t
  -> t AccessResult.t
(** record that all the array elements that address points to is invalid *)

val shallow_copy :
     ?ask_specialization:bool
  -> PathContext.t
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> t
  -> (t * (AbstractValue.t * ValueHistory.t)) AccessResult.t
(** returns the address of a new cell with the same edges as the original *)

val deep_copy :
     ?depth_max:int
  -> PathContext.t
  -> Location.t
  -> AbstractValue.t * ValueHistory.t
  -> t
  -> (t * (AbstractValue.t * ValueHistory.t)) AccessResult.t
(** returns the address of a new cell with the copied edges from the original. The content is deeply
    copied up until [max_depth] edges deep in memory. The deepest copied value is then shallow
    copied. If no [max_depth] is specified, then there is no shallow copy and everything is deeply
    copied until there is no more edge to follow *)

val get_dynamic_type_unreachable_values : Var.t list -> t -> (Var.t * Typ.t) list
(** Given a list of variables, computes the unreachable values if the variables were removed from
    the stack, then return the dynamic types of those values if they are available *)

val remove_vars : Var.t list -> Location.t -> t -> t SatUnsat.t

val check_address_escape :
     Location.t
  -> Procdesc.t
  -> PathContext.t
  -> AbstractValue.t
  -> ValueHistory.t
  -> t
  -> t AccessResult.t

type call_kind = ClosureCall of (Exp.t * CapturedVar.t) list | VarCall of Ident.t | ResolvedCall

val get_captured_actuals :
     Procname.t
  -> PathContext.t
  -> Location.t
  -> call_kind
  -> captured_formals:CapturedVar.t list
  -> actuals:((AbstractValue.t * ValueHistory.t) * Typ.t) list
  -> t
  -> (t * ((AbstractValue.t * ValueHistory.t) * Typ.t) list) AccessResult.t SatUnsat.t

val check_used_as_branch_cond :
     AbstractValue.t * ValueHistory.t
  -> pname_using_config:Procname.t
  -> branch_location:Location.t
  -> location:Location.t
  -> Trace.t
  -> AbductiveDomain.t
  -> AbductiveDomain.t AccessResult.t
(** Check and report config usage issue on the abstract value that is used as branch condition. If
    it is not certain that tha abstract value is a config, it adds [UsedAsBranchCond] attribute. *)

val cleanup_attribute_store :
     Procdesc.t
  -> PathContext.t
  -> Location.t
  -> t
  -> lhs_exp:Exp.t
  -> rhs_exp:Exp.t
  -> t AccessResult.t sat_unsat_t
(** When we find the store defer_ref = ref, where defer_ref has the cleanup attribute, we remove the
    allocation attribute from ref. This is because the cleanup attribute is often used to defer
    freeing variables, so we avoid false positives. *)
