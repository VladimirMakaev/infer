(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val is_container_read : Tenv.t -> Procname.t -> bool

val is_container_write : Tenv.t -> Procname.t -> bool
(** return Some (access) if this procedure accesses the contents of a container (e.g., Map.get) *)

val has_return_annot : (Annot.Item.t -> bool) -> Procname.t -> bool

val is_functional : Procname.t -> bool

val acquires_ownership : Procname.t -> Tenv.t -> bool

val is_box : Procname.t -> bool
(** return true if the given procname boxes a primitive type into a reference type *)

val is_thread_confined_method : Tenv.t -> Procname.t -> bool
(** Methods in [@ThreadConfined] classes and methods annotated with [@ThreadConfined] are assumed to
    all run on the same thread. For the moment we won't warn on accesses resulting from use of such
    methods at all. In future we should account for races between these methods and methods from
    completely different classes that don't necessarily run on the same thread as the confined
    object. *)

val is_confined_by_contract : Tenv.t -> Procname.t -> bool
(** the framework contract for this method guarantees it is called back on a single thread, so it
    cannot run concurrently with itself. Like [@ThreadConfined], this does not say two instances on
    two threads cannot share state, and it leaves a confined method racing with unconfined ones. *)

val should_analyze_proc : Tenv.t -> Procname.t -> bool
(** return true if we should compute a summary for the procedure. if this returns false, we won't
    analyze the procedure or report any warnings on it. note: in the future, we will want to analyze
    the procedures in all of these cases in order to find more bugs. this is just a temporary
    measure to avoid obvious false positives *)

val get_guard_destructor_lock_count : Procname.t -> int
(** the number of locks released by a guard destructor: one per mutex of a [std::scoped_lock] *)

val get_current_class_and_threadsafe_superclasses :
  Tenv.t -> Procname.t -> (Typ.name * Typ.name list) option

val is_thread_safe_method : Procname.t -> Tenv.t -> bool
(** returns true if method or overriden method in superclass is [@ThreadSafe],
    [@ThreadSafe(enableChecks = true)], or is defined as an alias of [@ThreadSafe] in a .inferconfig
    file. *)

val is_marked_thread_safe : Procname.t -> Tenv.t -> bool

val is_safe_access : 'a MemoryAccess.t -> HilExp.AccessExpression.t -> Tenv.t -> bool
(** check if an access to a field is thread-confined, or whether the field is volatile *)

val is_continuation_state_access : 'a MemoryAccess.t -> HilExp.AccessExpression.t -> Tenv.t -> bool
(** check if an access is to a Kotlin coroutine's compiler-generated state machine, whose
    resumptions are serialised. Only the slot itself is confined: an access made through one is
    still an access to the program's own state, and callers should keep walking into it. *)

type resumption_arm =
  { prune: Procdesc.Node.id
        (** the prune node of an arm by which kotlinc's state machine for this method resumes it
            after a suspension point *)
  ; suspension: Procdesc.Node.id  (** the node of the call the arm resumes after *)
  ; never_taken: bool  (** the call cannot suspend, so the arm is never taken *) }

type kotlin_resumptions =
  { arms: resumption_arm list
  ; mutex_sites: (Procdesc.Node.id * Fieldname.t) list
        (** the nodes locking, unlocking or testing a [tryLock] of a coroutine mutex, by the field
            of the receiver holding it *) }

val kotlin_resumptions : Tenv.t -> Procdesc.t -> kotlin_resumptions
(** the resumption arms of kotlinc's state machine for this method, with no arm unless every arm
    qualifies: on the method's own continuation, verified as kotlinc's dispatch (the call's own
    result is tested against the suspension marker and that branch returns it, and the arm only
    restores locals before joining code the call reaches directly), and the call is the coroutine
    mutex's [lock], cannot suspend, or is a genuine suspension not given the receiver or a mutex
    outside the class. Cutting a taken arm is only sound if the locks held at its call are retained:
    the caller checks that on the analysis. *)

val coroutine_mutex_sites_of : Tenv.t -> Procdesc.t -> (Procdesc.Node.id * Fieldname.t) list
(** [mutex_sites] for a method of a class kotlinc compiled that is not such a state machine *)

val is_coroutine_mutex_call : Procname.t -> bool
(** a method of kotlinx.coroutines' [Mutex] *)

val is_pinned_mutex : Tenv.t -> Fieldname.t -> bool
(** whether no code of the field's class but the holder's can release that coroutine mutex while it
    is held: a private field of a class kotlinc compiled, the class creates it, it never escapes,
    and only procedures that lock it unlock it *)

val is_private_kotlin_field : ?primitive_var:bool -> Tenv.t -> Fieldname.t -> bool
(** whether only the code of the field's class, which kotlinc compiled, can access the field: a
    backing field that is not [@JvmField], and final, or with [~primitive_var] primitive *)

val is_exclusive_container : Tenv.t -> Fieldname.t -> bool
(** whether the collection the field holds belongs to one object of the field's class: a private
    field only its constructors assign, a [java.util] collection each allocates, never escaping *)

val is_kotlin_captured_local_cell_access :
  'a MemoryAccess.t -> HilExp.AccessExpression.t -> Tenv.t -> bool
(** check if an access is to the [kotlin.jvm.internal.Ref$*] cell holding a local [var] that a
    generated continuation captured. The cell is a local variable, not program state, and the
    plain-lambda lowering of the same source passes it as a parameter where it is not reported. *)

val should_flag_interface_call : Tenv.t -> HilExp.t list -> CallFlags.t -> Procname.t -> bool
(** should an interface call be flagged as potentially non-thread safe? *)

val is_synchronized_container : Procname.t -> HilExp.AccessExpression.t -> Tenv.t -> bool
(** is a call on an access expression to a method of a synchronized container? *)

val is_initializer : Tenv.t -> Procname.t -> bool
(** should the given procedure be treated as a constructor/initializer? *)

val num_required_capabilities : touches_locks:bool -> Procname.t -> int
(** the number of capabilities that a clang function requires its callers to hold
    ([requires_capability] or [release_capability]), plus guard-typed value/reference formals only
    when the procedure's own summary has [touches_locks=false]. Pointer formals earn no credit. *)

val is_synchronized_container_constructor : Tenv.t -> Procname.t -> HilExp.t list -> bool

val is_converter_to_synchronized_container : Tenv.t -> Procname.t -> HilExp.t list -> bool
(** is the given [procname] a method that wraps a container into a thread-safe wrapper? *)

val get_litho_explanation : Tenv.t -> Procname.t -> string option
(** Get report explanation specific to Litho class methods, if applicable *)

val class_is_ignored_by_racerd : Typ.Name.t -> bool
(** Is RacerD configured to ignore the given class? *)

val proc_is_ignored_by_racerd : Procname.t -> bool
(** Is RacerD configured to ignore the callee's class? *)

val is_kotlin_coroutine_generated : Typ.Name.t -> bool
(** Is a (Java) class generated by a Kotlin coroutine *)
