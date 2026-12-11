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

(** A call that may give a value to another thread: [Thread.start] runs the thread, a submission to
    an [ExecutorService] runs the task and returns a [Future] for it, [Executor.execute] runs the
    task, and putting an element on a blocking queue gives the element to whoever takes it, where
    [offer] and [tryTransfer] return whether they did. What the caller did before the call happens
    before what the other thread does with the value. Whether the thread or executor runs code on
    another thread at all is up to the caller to establish. *)
type hand_off =
  | Starts of HilExp.t
  | Submits of HilExp.t
  | Executes of HilExp.t
  | Gives of HilExp.t
  | Offers of HilExp.t

val thread_hand_off : Tenv.t -> Procname.t -> HilExp.t list -> hand_off option

val completes_task : Tenv.t -> Procname.t -> HilExp.t list -> HilExp.t option
(** the [Thread] or [Future] that a call returns from normally only once its thread or task has
    finished: [Thread.join()] and [Future.get], with or without a timeout *)

val is_pool_factory : Tenv.t -> Procname.t -> HilExp.t list -> bool
(** a call to an [Executors] factory of a pool that runs every task it accepts on a thread of its
    own *)

val pool_class : Typ.Name.t
(** the class recorded for the pools that an [Executors] factory returns *)

val is_pool_class : Typ.Name.t -> bool

val is_pool_constructor : Procname.t -> bool
(** a constructor of [ThreadPoolExecutor] or [ScheduledThreadPoolExecutor] that keeps the default
    rejection policy, which throws instead of running a rejected task in the calling thread *)

val sets_rejection_policy : Tenv.t -> Procname.t -> HilExp.t list -> bool

val may_be_modelled : Procname.t -> bool
(** whether the name of the procedure is one that the matchers above may match *)

val may_hand_off_or_complete : Tenv.t -> Procname.t -> bool
(** whether a call to the procedure may be one of the above, or builds a pool *)

val is_lambda_factory_name : Procname.t -> bool
(** whether the name is that of the factory the Java frontend generates for a lambda *)

val is_thread_constructor : Procname.t -> bool

val is_generated_for_java_lambda : Procname.t -> bool
(** a synthetic method that the Java frontend generates to implement a lambda or method reference *)

val is_final_field : Tenv.t -> Fieldname.t -> bool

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
