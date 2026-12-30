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

val acquire_lock : DecompilerExpr.source_expr -> t -> t
(** the object (a guard, or the mutex itself) takes a lock *)

val release_lock : Timestamp.t -> DecompilerExpr.source_expr -> t -> t
(** the object releases the locks it and its fields hold, if any *)

val unlock : Timestamp.t -> DecompilerExpr.source_expr -> t -> t
(** an unlock through the object: it releases the lock it holds; when it holds none, e.g. it is
    another name for the mutex, any held lock may be released *)

val may_release_locks :
     Timestamp.t
  -> roots:DecompilerExpr.source_expr list
  -> may_reach:(DecompilerExpr.source_expr -> bool)
  -> t
  -> t
(** a call that receives these objects may release the held locks whose holders they are or reach,
    and take them again: the copies made before are snapshots, the later ones stay protected. So may
    the other held locks that [may_reach] says the callee can reach some other way. *)

val may_release_any_lock : Timestamp.t -> t -> t
(** a call may release any held lock and take it again *)

val holds_lock : DecompilerExpr.source_expr -> t -> bool

val transfer_lock : from:DecompilerExpr.source_expr -> to_:DecompilerExpr.source_expr -> t -> t
(** a guard takes over the lock another one holds, if any *)

val protect_copy : Var.t -> t -> t
(** the copy in the variable is taken from shared state that the locks held now may protect: it is a
    snapshot when it is read after one of them is released *)

val is_lock_held : t -> bool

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
