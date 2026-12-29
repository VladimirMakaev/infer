(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module SatUnsat = PulseSatUnsat
module Atom = PulseFormulaAtom
module Formula = PulseFormulaPhi
module Var = PulseFormulaVar

(** Linear Arithmetic *)
module LinArith : sig
  (** linear combination of variables, eg [2·x + 3/4·y + 12] *)
  type t [@@deriving compare, yojson_of, equal]
end

module Term : sig
  type t =
    | Const of Q.t
    | String of string
    | Var of Var.t
    | Procname of Procname.t
    | FunctionApplication of {f: t; actuals: t list}
    | Linear of LinArith.t
    | Add of t * t
    | Minus of t
    | LessThan of t * t
    | LessEqual of t * t
    | Equal of t * t
    | NotEqual of t * t
    | Mult of t * t
    | DivI of t * t
    | DivF of t * t
    | And of t * t
    | Or of t * t
    | Not of t
    | Mod of t * t
    | BitAnd of t * t
    | BitOr of t * t
    | BitNot of t
    | BitShiftLeft of t * t
    | BitShiftRight of t * t
    | BitXor of t * t
    | StringConcat of t * t
    | IsInstanceOf of {var: Var.t; typ: Typ.t; nullable: bool}
    | IsInt of t * Typ.ikind
    | Opaque of t
  [@@deriving compare, equal, yojson_of]

  module Set : Stdlib.Set.S
end

type t =
  { conditions: int Atom.Map.t
        (** collection of conditions that have been assumed (via [PRUNE] CFG nodes) along the path.
            Note that these conditions are *not* normalized w.r.t. [phi]: [phi] already contains
            them so normalization w.r.t. [phi] would make them trivially true most of the time. *)
  ; phi: Formula.t
        (** the arithmetic constraints of the current symbolic state; true in both the pre and post
            since abstract values [Var.t] have immutable semantics *)
  ; phi_no_prunes: Formula.t
        (** same as [phi] but conditional information from [prune_*] functions is not included; used
            for the termination analysis *) }
[@@deriving compare, equal, yojson_of]

type path_stamp = {path_cond: int Atom.Map.t} [@@deriving compare, equal]

val extract_path_stamp : t -> path_stamp

val pp_path_stamp : F.formatter -> path_stamp -> unit

(** {2 Arithmetic solver}

    Build formulas from SIL and tries to decide if they are (mostly un-)satisfiable. *)

val pp : F.formatter -> t -> unit

val pp_with_pp_var : (F.formatter -> Var.t -> unit) -> F.formatter -> t -> unit
[@@warning "-unused-value-declaration"]
(** only used for unit tests *)

type function_symbol = Unknown of Var.t | Procname of Procname.t [@@deriving compare, equal]

type operand =
  | AbstractValueOperand of Var.t
  | ConstOperand of Const.t
  | FunctionApplicationOperand of {f: function_symbol; actuals: Var.t list}
[@@deriving compare, equal]

val pp_operand : F.formatter -> operand -> unit

(** {3 Build formulas} *)

(** some operations will return a set of new facts discovered that are relevant to communicate to
    the memory domain *)
type new_eq =
  | EqZero of Var.t  (** [v=0] *)
  | Equal of Var.t * Var.t  (** [v_old = v_new]: [v_old] is to be replaced with [v_new] *)

val pp_new_eq : F.formatter -> new_eq -> unit

type new_eqs = new_eq RevList.t

val ttrue : t

val and_equal : operand -> operand -> t -> (t * new_eqs) SatUnsat.t

val and_equal_vars : Var.t -> Var.t -> t -> (t * new_eqs) SatUnsat.t
(** [and_equal_vars v1 v2 phi] is
    [and_equal (AbstractValueOperand v1) (AbstractValueOperand v2) phi] *)

val and_not_equal : operand -> operand -> t -> (t * new_eqs) SatUnsat.t

val and_equal_instanceof : Var.t -> Var.t -> Typ.t -> nullable:bool -> t -> (t * new_eqs) SatUnsat.t

type dynamic_type_data = {typ: Typ.t; source_file: SourceFile.t option}

val get_dynamic_type : Var.t -> t -> dynamic_type_data option

val and_dynamic_type : Var.t -> Typ.t -> ?source_file:SourceFile.t -> t -> (t * new_eqs) SatUnsat.t

val add_dynamic_type_unsafe : Var.t -> Typ.t -> ?source_file:SourceFile.t -> Location.t -> t -> t

val copy_type_constraints : Var.t -> Var.t -> t -> t

val and_less_equal : operand -> operand -> t -> (t * new_eqs) SatUnsat.t

val and_less_than : operand -> operand -> t -> (t * new_eqs) SatUnsat.t

val and_equal_unop : Var.t -> Unop.t -> operand -> t -> (t * new_eqs) SatUnsat.t

val and_equal_binop : Var.t -> Binop.t -> operand -> operand -> t -> (t * new_eqs) SatUnsat.t

val and_equal_string_concat : Var.t -> operand -> operand -> t -> (t * new_eqs) SatUnsat.t

val and_is_int : Var.t -> Typ.ikind -> t -> (t * new_eqs) SatUnsat.t

val prune_binop :
  ?depth:int -> negated:bool -> Binop.t -> operand -> operand -> t -> (t * new_eqs) SatUnsat.t

(** {3 Operations} *)

val simplify :
  precondition_vocabulary:Var.Set.t -> keep:Var.Set.t -> t -> (t * Var.Set.t * new_eqs) SatUnsat.t

val is_known_zero : t -> Var.t -> bool

val occurs_in_linear_equation_rhs : t -> Var.t -> bool
(** whether [v] occurs on the right-hand side of some linear equation. Equations are normalised with
    the simplest, and so the oldest, variable on the left, which means an address computed from
    others ends up on the right and the opaque base it was computed from ends up on the left. So
    this holds of computed addresses and not of the bases they came from, which is the opposite of
    what the names of the two sides suggest. *)

val as_constant_q : t -> Var.t -> Q.t option

val as_constant_string : t -> Var.t -> string option

val is_known_non_pointer : t -> Var.t -> bool

val get_constant_condition_depth : t -> Var.t -> int option
(** the smallest call depth of the conditions of the form [a·v+b=c] (for constants [a], [b], and
    [c]) if any, i.e. of the conditions that make [v] equal to a constant on their own (see
    [is_manifest]) *)

val raise_depth_of_conditions_on : Var.t -> depth:int -> t -> t
(** [raise_depth_of_conditions_on v ~depth phi] makes the conditions that mention [v] come from a
    call depth of at least [depth] (see [is_manifest]) *)

val is_manifest : is_allocated:(Var.t -> bool) -> t -> bool
(** Some types or errors detected by Pulse require that the state be *manifest*, which corresponds
    to the fact that the error can happen in *any reasonable* calling context (see below). If not,
    the error is flagged as *latent* and not reported until it becomes manifest.

    A state is *manifest* when its path condition (here meaning the conjunction of conditions
    encountered in [if] statements, loop conditions, etc., i.e. anything in a {!IR.Sil.Prune} node)
    is either a) empty or b) comprised only of facts of the form [p>0] or [p≠0] where [p] is known
    to be allocated. The latter condition captures the idea that addresses being valid pointers in
    memory should not deter us from reporting any error that we find on that program path as it is
    somewhat the happy/expected case (also, the fact [p] is allocated already implies [p≠0]). The
    unhappy/unexpected case here would be to report errors that require a pointer to be invalid or
    null in the precondition; we do not want to report such errors until we see that there exists a
    calling context in which the pointer is indeed invalid or null! But, to reiterate, we do want to
    report errors that only have valid pointers in their precondition. Similarly, ignore conditions
    of the form [x≠y] where [x] and [y] are already different according to the heap (because they
    are separate memory allocations).

    In addition, only conditions in callees of the current procedure may cause a path to become
    latent, i.e. direct tests in the current function do not make an issue latent. The rationale for
    this is that, if the current function branches on a particular condition, it must have some
    reason to believe both paths are possible in its calling contexts, hence should not exhibit a
    bug under these conditions. This is different from conditions arising from tests in callees,
    which may be written more defensively than the current function. (NOTE: this doesn't apply to
    Erlang)

    Some equalities might be represented implicitly in the precondition, see the documentation of
    {!PulseArithmetic.is_manifest}. *)

val get_var_repr : t -> Var.t -> Var.t
(** get the canonical representative for the variable according to the equality relation *)

(** the path condition of a callee as conjoined to its caller's at a call *)
type callee_import

val callee_import :
     is_converted:(Var.t -> bool)
  -> classify_actuals:(Var.t list -> [`Entry | `Current])
  -> subst:(Var.t * 'metadata) Var.Map.t
  -> t
  -> callee:t
  -> callee_import
(** the callee's path condition [callee] for the caller's [t], as [subst] maps the values of the
    callee to the caller's so far. [is_converted] holds of the caller's values that went through an
    integer conversion that Pulse evaluates as the identity: the callee's ranges do not hold of
    them. A result [v = g(x1, ..., xN)] of a skipped call of the callee that it kept across an
    unknown call that wrote its storage, [v = g@kept(x1, ..., xN)], is dropped: it may be from
    before that call; another gets the phase that [classify_actuals] gives the variables of its
    arguments: [`Entry] if it holds in the state at the start of the callee, which is the current
    state of the caller, e.g. when the callee did not write the arguments' storage, [`Current] if it
    holds after the callee's writes; [v = g@pre(x1, ..., xN)] is an [`Entry] result
    [v = g(x1, ..., xN)]. *)

val and_callee_formula :
     default:'metadata
  -> subst:(Var.t * 'metadata) Var.Map.t
  -> t
  -> callee_import
  -> ((Var.t * 'metadata) Var.Map.t * t * new_eqs) SatUnsat.t
(** conjoin the path condition of the callee, translated by [subst], to the caller's but the results
    of the callee's skipped calls and the facts on them, see {!and_callee_function_applications} *)

val and_callee_function_applications :
     entry:bool
  -> default:'metadata
  -> subst:(Var.t * 'metadata) Var.Map.t
  -> t
  -> callee_import
  -> ((Var.t * 'metadata) Var.Map.t * t * new_eqs) SatUnsat.t
(** conjoin the results of the skipped calls of the callee translated by [subst]: with [entry], its
    [`Entry] results, without, its [`Current] ones; then the callee's other facts on these results,
    those on dropped ones after the [`Current] ones. Callers conjoin the first before applying the
    callee's writes and the second after. *)

val implies_conditions_up_to :
     subst:Var.t Var.Map.t
  -> t
  -> implies:t
  -> (unit, [> `Contradiction of SatUnsat.unsat_info | `NotImplied of Formula.t * Atom.t]) result

val compatible_conditions : t -> t -> (unit, [> `Contradiction of SatUnsat.unsat_info]) result

val fold_variables : (t, Var.t, 'acc) Container.fold
(** note: each variable mentioned in the formula is visited at least once, possibly more *)

val absval_of_int : t -> IntLit.t -> t * Var.t
(** Get or create an abstract value ([Var.t] is [AbstractValue.t]) associated with a constant
    {!IR.IntLit.t}. The idea is that clients will record in the abstract state that the returned [t]
    is equal to the given integer. If the same integer is queried later on then this module will
    return the same abstract variable. *)

val absval_of_string : t -> string -> t * Var.t

type term

val explain_as_term : t -> Var.t -> term option

val pp_term : (F.formatter -> Var.t -> unit) -> F.formatter -> term -> unit

val pp_conditions_explained : (F.formatter -> Var.t -> unit) -> F.formatter -> t -> unit

val pp_formula_explained : (F.formatter -> Var.t -> unit) -> F.formatter -> t -> unit

val forget_function_applications_equal_to : Var.t -> t -> t
(** forget that [v] is the result of applying some unknown function to some arguments, so that
    applying the same function to the same arguments again does not yield [v] *)

val end_of_collection_procname : Procname.t
(** the function models apply to the backing array of a container to get its past-the-end value *)

val hack_static_class_procname : Procname.t
(** the function that models apply to a Hack value to get its class object *)

val memo_actuals : t -> Var.Set.t
(** the variables of the arguments of the results of skipped calls [v = g(x1, ..., xN)] in the
    formula; the functions above are not skipped calls *)

val forget_function_applications_with_actual :
  ?keep_current:bool -> ?keep_pre:(Var.t list -> bool) -> t -> f:(Var.t -> bool) -> t
(** forget the results of skipped calls [v = g(x1, ..., xN)] where [f] holds of a variable of some
    [xi], so that the same call made again yields a new value. If [keep_pre] holds of the variables
    of the [xi], meaning that the call was made on the state at the start of the procedure, record
    [v = g@pre(x1, ..., xN)] instead, for callers to equate with their own results of [g]. With
    [keep_current], for a write the procedure does not take for one (an unknown call), record
    [v = g@pre(x1, ..., xN)] the same but keep [v = g(x1, ..., xN)], tagged
    [v = g@kept(x1, ..., xN)] for callers, which take it for a write; forgetting the result forgets
    its tag. Returns the formula itself when nothing changes. *)

val join : t -> t -> t
