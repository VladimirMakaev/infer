(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

(** What a Pulse model may make Pulse run: procedures that appear in no SIL [Call] of the caller,
    e.g. the destructor that [delete p] runs through the builtin [__delete]. Also what it may hand
    to unknown code.

    A model declares this at its matcher ({!PulseModelsImport.with_cap}). The declaration is
    computed from the call site alone (callee, argument expressions and static types), so a static
    walk of a procedure body can read it with no abstract state ({!PulseModels.static_effect}). The
    engine reads the same declaration when it selects the model, and checks every procedure the
    model runs, and every summary it asks for, against it. *)

type arg = int [@@deriving compare, equal]

(** a family of procedures a model may run, as the model itself resolves them *)
type family =
  | Self  (** the translated body of the procedure the model matched *)
  | Destructor of Typ.Name.t  (** [Tenv.find_cpp_destructor] of that class *)
  | Constructors of Typ.Name.t  (** any of [Tenv.find_cpp_constructor] of that class *)
  | CallOperator of Typ.Name.t  (** any [operator()] method of that class *)
  | Function of Procname.t  (** one procedure named statically *)
  | Unresolved of string  (** anything: resolved from the abstract state, e.g. a dynamic type *)
[@@deriving compare, equal]

type escape =
  | HandsToUnknown of arg list
      (** the model treats these arguments as passed to unknown code (havoc, unknown effect) *)
  | Stores of {value: arg; into: arg}
      (** the value of [value] stays reachable from [into], possibly with no edge in the state *)
[@@deriving compare, equal]

type t =
  { calls: family list
  ; escapes: escape list option
        (** [None]: not declared; a consumer must assume any argument that can hold an address may
            be stored or handed to unknown code *) }
[@@deriving compare, equal]

val pp : F.formatter -> t -> unit

val undeclared : t
(** a matcher that declares nothing: it runs no procedure; its escapes are unknown *)

val opaque : string -> t
(** the model may run anything (e.g. it dispatches on a dynamic type) *)

val calls : family list -> t

val with_escapes : escape list -> t -> t

val union : t list -> t
(** the declarations of nested annotations on one selected model; [undeclared] for none *)

val lifetime_of_arg_classes : Tenv.t -> (Exp.t * Typ.t) list -> family list
(** [Constructors] and [Destructor] of every class that the static types of the arguments reach
    through pointers, references and template arguments: an over-approximation of what the models of
    C++ object lifetimes run (delete, std::optional, vector elements) *)

val callable : Tenv.t -> Exp.t * Typ.t -> family
(** what calling this argument runs, when the call site tells: a function named statically, or the
    [operator()] of a lambda (a final class); [Unresolved] otherwise *)

val expansion : Tenv.t -> callee:Procname.t -> t -> Procname.Set.t option
(** the procedures a model declared [t] for [callee] may run; [None]: anything *)

val covers : Tenv.t -> callee:Procname.t -> t -> Procname.t -> bool

val violation : model:Procname.t -> string -> unit
(** a model did something its declaration does not allow: fails under [--debug-exceptions] (every
    test run), logs once otherwise; the analysis itself is unchanged *)

(** The declaration of the model that is running, entered by the engine from the selected matcher.
    Every check made on behalf of a model reads it, whatever capability the model holds. Only the
    engine enters frames. *)
module Running : sig
  val with_procedure : f:(unit -> 'a) -> 'a
  [@@alert
    model_dispatch
      "Only the engine enters a procedure frame (Pulse.checker): a model in it would run outside \
       the declaration it was selected with."]
  (** a procedure's own analysis: no model of a caller is running in it *)

  val with_model : Tenv.t -> callee:Procname.t -> t Lazy.t -> f:(unit -> 'a) -> 'a
  [@@alert
    model_dispatch
      "Only the engine enters a model frame, with the declaration of the matcher it selected."]
  (** around the run of the model the engine selected *)

  val check_dispatch : Procname.t -> unit
  (** a procedure run with a capability: allowed only by the declaration of the running model; with
      no model running it is a capability used outside its model *)

  val check_capability_summary_request : Procname.t -> unit
  (** the same for a summary asked for with a capability *)

  val check_summary_request : Procname.t -> unit
  (** any summary request of the analysis: free in the procedure's own analysis, checked while a
      model runs *)

  val summary_request_without_capability : Procname.t -> unit
  (** a model asked for a summary through its model data's [analysis_data], not a capability *)

  val check_unknown_call : unit -> unit
  (** checked only when the running model's escapes are declared *)

  val depth : unit -> int
  (** the number of frames entered, for tests *)
end

val reported_violations : unit -> string list
(** the violations logged so far (without [--debug-exceptions]), for tests *)
