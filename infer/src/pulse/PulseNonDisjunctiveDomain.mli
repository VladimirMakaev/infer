(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
open PulseBasicInterface
module AbductiveDomain = PulseAbductiveDomain
module BaseMemory = PulseBaseMemory
module DecompilerExpr = PulseDecompilerExpr
module ExecutionDomain = PulseExecutionDomain
module PathContext = PulsePathContext

type copy_spec_t =
  | Copied of
      { source_typ: Typ.t option
      ; source_opt: DecompilerExpr.source_expr option
      ; node: Procdesc.Node.t
      ; location: Location.t (* the location to report the issue *)
      ; copied_location: (Procname.t * Location.t) option
            (* [copied_location] has a value when the copied location is different to where to
               report: e.g. this is the case for returning copied values. *)
      ; heap: BaseMemory.t
      ; from: Attribute.CopyOrigin.t
      ; timestamp: Timestamp.t }
  | Modified of
      { source_typ: Typ.t option
      ; source_opt: DecompilerExpr.source_expr option
      ; node: Procdesc.Node.t
      ; location: Location.t
      ; copied_location: (Procname.t * Location.t) option
      ; from: Attribute.CopyOrigin.t
      ; copied_timestamp: Timestamp.t }

type parameter_spec_t =
  | Unmodified of {typ: Typ.t; location: Location.t; heap: BaseMemory.t}
  | Modified

include AbstractDomain.WithBottomTop

val exec :
     t
  -> exec_instr:
       ((ExecutionDomain.t * PathContext.t) * t -> (ExecutionDomain.t * PathContext.t) list * t)
  -> t

val join_to_astate :
  (AbductiveDomain.t * PathContext.t) AbstractDomain.Types.bottom_lifted -> t -> t

val astate_is_bottom : t -> bool

val for_disjunct_exec_instr : t -> t

val has_dropped_disjuncts : t -> bool
(** the analysis abandoned states in this procedure, so what it did not see is not evidence of
    absence *)

val pp_with_kind : Pp.print_kind -> F.formatter -> t -> unit

type summary

val make_summary : ProcAttributes.t -> Location.t -> t -> summary

module Summary : sig
  type t = summary [@@deriving yojson_of]

  val bottom : t

  val pp : F.formatter -> t -> unit

  val join : t -> t -> t

  val get_transitive_info_if_not_top : t -> TransitiveInfo.t option

  val has_dropped_disjuncts : t -> bool

  val get_pre_post : t -> AbductiveDomain.Summary.t AbstractDomain.Types.bottom_lifted

  val set_move_operation_copies : bool -> t -> t

  val move_operation_copies : t -> bool
  (** the procedure is a move operation whose body copies rather than moves *)
end

val add_var :
     Attribute.CopiedInto.t
  -> copy_addr:AbstractValue.t
  -> source_addr_opt:AbstractValue.t option
  -> copy_spec_t
  -> t
  -> t

val remove_var : Var.t -> t -> t

val has_intermediate_copies : t -> bool

val mark_intermediates_with_shared_source :
  (Exp.t * AbstractValue.t option) list -> AbductiveDomain.t -> t -> t
(** Do not report intermediate copies whose source object is also used by another argument of the
    same call. Addresses are evaluated in the state before applying the callee. *)

val is_part_of_variable : DecompilerExpr.source_expr option -> bool
(** the source is a part of a variable, e.g. a field of a local, rather than a whole one *)

type field_source_copy

val field_source_copies : t -> field_source_copy list
(** the copies into a field or an intermediate whose source is a part of a variable *)

val field_source_copy_source : field_source_copy -> AbstractValue.t

val keep_overwritten_copy : field_source_copy -> AbductiveDomain.t -> t -> t
(** an assignment is about to give the source of this copy a new value on this path: keep the copy
    as it is now if this path's [LiveCopies] of the source list it, so that a later copy of the same
    source into a field of the same name does not hide it *)

(** One precondition of a callee known to read only what its preconditions show: the values of its
    formals in it, and the heap it accessed. *)
type callee_footprint

val callee_footprint_of_pre :
     Pvar.t list
  -> escapes:(int * Fieldname.t list) list
  -> PulseBaseDomain.t
  -> callee_footprint option
(** the footprint of the precondition of one of the callee's summaries, given its formals and the
    parts of what they point to that its body hands to the functions it calls (formal index, fields
    from the formal's object); [None] when the precondition names a global *)

val record_source_uses :
     Location.t
  -> Timestamp.t
  -> Exp.t
  -> (Exp.t * Typ.t) list
  -> field_source_copy list
  -> reads:(int * AbstractValue.t) list
  -> integer_reads:AbstractValue.t list
  -> footprints:callee_footprint list option Lazy.t
  -> AbductiveDomain.t
  -> t
  -> t
(** Record the call as a use of the value each of these copies copied, at each of its sites that
    this path's [LiveCopies] of the source lists, when the call may read it through the addresses
    [reads] (argument index and address, evaluated in the state before applying the callee): an
    address that reaches the source or is a part of it, narrowed by [footprints] when given to what
    they touch from the matching formals. The values of integer arguments ([integer_reads]) may be
    addresses too: they count by what they reach, never narrowed. *)

val record_suspension : Location.t -> Timestamp.t -> t -> t
(** Note that the procedure suspends here, so anything it only borrows may hold a different value
    when it resumes. *)

val mark_intermediate_with_moved_source : Var.t -> t -> t
(** Do not report the intermediate copy held by this variable: the object its source was copied from
    is moved from after the copy, so moving at the copy would empty the source before the later move
    reads it. *)

val add_field : Fieldname.t -> source_addr_opt:AbstractValue.t option -> copy_spec_t -> t -> t

val add_parameter : Var.t -> parameter_spec_t -> t -> t

val checked_via_destructor : Var.t -> t -> t

val mark_copies_into_var_as_modified : Var.t -> t -> t
(** the copies into the variable are modified, e.g. it is assigned to *)

val get_unmodified_copy_vars : t -> Var.t list
(** Variables with a copy snapshot that can still require a modification witness. *)

val mark_copy_as_modified :
     ?reached_end:bool
  -> ?copy_addr:AbstractValue.t
  -> ?get_repr:(AbstractValue.t -> AbstractValue.t)
  -> is_modified:(BaseMemory.t -> Timestamp.t -> bool)
  -> copied_into:Attribute.CopiedInto.t
  -> source_addr_opt:AbstractValue.t option
  -> t
  -> t

val mark_parameter_as_modified :
  is_modified:(BaseMemory.t -> Timestamp.t -> bool) -> var:Var.t -> t -> t

(** The control-flow order of one procedure, as the unnecessary-copy checker needs it to tell a
    later use of a copy's source from a use on another path. Built once per procedure; its parts are
    computed on first use. *)
module CopyOrder : sig
  type t

  val make : Procdesc.t -> t
end

val get_copied :
     ref_formals:(Pvar.t * Typ.t) list
  -> ptr_formals:(Pvar.t * Typ.t) list
  -> ref_captures:Pvar.t list
  -> copy_order:CopyOrder.t
  -> t
  -> ( Attribute.CopiedInto.t
     * Typ.t option
     * DecompilerExpr.source_expr option
     * Procdesc.Node.t
     * Location.t
     * (Procname.t * Location.t) option
     * Attribute.CopyOrigin.t )
     list

val get_const_refable_parameters : t -> (Var.t * Typ.t * Location.t) list

val is_checked_via_destructor : Var.t -> t -> bool

val set_captured_variables : Exp.t -> t -> t

val record_closure_store :
     Location.t
  -> Timestamp.t
  -> rhs_addr:AbstractValue.t
  -> is_escape:(unit -> bool)
  -> AbductiveDomain.t
  -> t
  -> t

val record_closure_load : src:AbstractValue.t -> dst:AbstractValue.t -> AbductiveDomain.t -> t -> t

val record_closure_call :
     Location.t
  -> Timestamp.t
  -> callee:Procname.t option
  -> actuals:AbstractValue.t list
  -> has_new_unknown_effect:(AbstractValue.t -> bool)
  -> AbductiveDomain.t
  -> t
  -> t

val set_locked : t -> t

val is_locked : t -> bool

val set_load : Location.t -> Timestamp.t -> Ident.t -> Var.t -> t -> t

val set_store : Location.t -> Timestamp.t -> Pvar.t -> t -> t

val get_loaded_locations : Var.t -> t -> Location.t list

val set_passed_to : Location.t -> Timestamp.t -> Exp.t -> (Exp.t * Typ.t) list -> t -> t

val is_lifetime_extended : Var.t -> t -> bool

val remember_dropped_disjuncts : (ExecutionDomain.t * PathContext.t) list -> t -> t

val bottom_keeping_dropped_disjuncts : t -> t

val top_keeping_dropped_disjuncts : t -> t
(** [top], but recording dropped disjuncts only if the argument does: having only exited disjuncts
    after a call to a function that does not return is not a reason to treat that call as unknown
    with [--pulse-force-continue] *)

val add_specialized_direct_callee : Procname.t -> Specialization.Pulse.t -> Location.t -> t -> t

val apply_summary :
     callee_pname:Procname.t
  -> call_loc:Location.t
  -> skip_transitive_accesses:bool
  -> t
  -> summary
  -> t

val bind : 'a list * t -> f:('a -> t -> 'b list * t) -> 'b list * t
(** {[
      bind ([astate1; astate2; ...; astateN], non_disj) f =
          (astates1 \@ astate2 \@ ... \@ astatesN, non_disj1 U non_disj2 U ... U non_disjN)
      with
        (astates1, non_disj1) = f astate1 non_disj
        (astates2, non_disj2) = f astate2 non_disj
        ...
        (astatesN, non_disjN) = f astateN non_disj
    ]} *)
