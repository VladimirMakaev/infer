(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open AbsLoc
module Dom = BufferOverrunDomain
module PO = BufferOverrunProofObligations

module ModelEnv : sig
  type model_env =
    { pname: Procname.t (* the name of the builtin *)
    ; caller_pname: Procname.t option (* caller of the builtin *)
    ; node_hash: int
    ; location: Location.t
    ; tenv: Tenv.t
    ; integer_type_widths: IntegerWidths.t
    ; get_summary: BufferOverrunAnalysisSummary.get_summary }

  val mk_model_env :
       Procname.t
    -> ?caller_pname:Procname.t
    -> node_hash:int
    -> Location.t
    -> Tenv.t
    -> IntegerWidths.t
    -> BufferOverrunAnalysisSummary.get_summary
    -> model_env
  (** Make model environment. caller_pname is relevant only when the model environment is used to
      process builtins. *)
end

module Exec : sig
  val load_locs :
       represents_multiple_values:bool
    -> modeled_range:Dom.ModeledRange.t option
    -> Ident.t
    -> Typ.t
    -> PowLoc.t
    -> Dom.Mem.t
    -> Dom.Mem.t
  (** [load_locs id typ locs mem] loads the contents of the memory locations [locs] (which have type
      [typ]) into the identifier [id].

      If [locs] represents a single location, also create an aliasing relation between this location
      and [id]. This is useful, e.g., to constrain also the location when the identifier is
      constrained. *)

  val decl_local : ModelEnv.model_env -> Dom.Mem.t * int -> Loc.t * Typ.t -> Dom.Mem.t * int

  val init_c_array_fields :
       ModelEnv.model_env
    -> Itv.SymbolPath.partial option
    -> Typ.t
    -> PowLoc.t
    -> ?dyn_length:Exp.t
    -> Dom.Mem.t
    -> Dom.Mem.t

  val set_dyn_length : ModelEnv.model_env -> Typ.t -> PowLoc.t -> Itv.t -> Dom.Mem.t -> Dom.Mem.t

  val decl_string :
    ModelEnv.model_env -> do_alloc:bool -> PowLoc.t -> string -> Dom.Mem.t -> Dom.Mem.t

  val set_c_strlen : tgt:Dom.Val.t -> src:Dom.Val.t -> Dom.Mem.t -> Dom.Mem.t

  val copy_array_contents :
    Tenv.t -> Typ.t -> strong:bool -> dst:PowLoc.t -> src:PowLoc.t -> Dom.Mem.t -> Dom.Mem.t
  (** [copy_array_contents tenv elt_typ ~strong ~dst ~src mem] copies the elements of type [elt_typ]
      of the arrays [src], and their C string length, to the arrays [dst]. With [strong], all the
      arrays that [dst] represents are overwritten, so a single [dst] array is updated strongly. *)

  val forget_c_strlen : PowLoc.t -> Dom.Mem.t -> Dom.Mem.t

  val forget_container_emptiness : location:Location.t -> PowLoc.t -> Dom.Mem.t -> Dom.Mem.t
  (** Forget the length of the C strings at the given locations, e.g. after a write of raw bytes *)
end

(** A std::vector points to the storage of its elements, where a model called on the name of the
    vector, a local or a field, finds them; a model called through a pointer or a reference finds
    them on the vector itself. When a summary is imported, a size that the callee wrote through a
    parameter is also set in the storage that the name of the caller's vector reads, if the size is
    proven ([BufferOverrunAnalysis]). The size in a storage that the vector constructor allocated in
    a procedure is current from a construction with a literal size, or none, until anything that the
    models do not follow may have changed it; then it stays stale. The pseudo-field
    [BufferOverrunField.cpp_vector_size_stale] of the storage is zero while it is current. A global
    pseudo-variable is bound in the memory, and so in the summary, of a procedure that may change
    what its parameters reach in such a way: the procedure is unproven. *)
module VectorNames : sig
  val is_std_vector_elem : Fieldname.t -> bool

  val is_literal : Exp.t -> bool
  (** An integer constant, possibly cast *)

  val one_location : PowLoc.t -> Loc.t option
  (** The location, when the set is one known location that can be updated strongly *)

  val is_constructed_storage : pname:Procname.t -> Loc.t -> bool
  (** A storage that the vector constructor allocated in procedure [pname] *)

  val find : pname:Procname.t -> Dom.Mem.t -> Loc.t -> Loc.t option
  (** The storage of a vector, when it is one storage allocated in procedure [pname] *)

  val is_current : Dom.Mem.t -> Loc.t -> bool

  val set_current : pname:Procname.t -> Loc.t -> Dom.Mem.t -> Dom.Mem.t
  (** The storage, allocated in [pname], was just constructed with a literal size *)

  val set_stale : Loc.t -> Dom.Mem.t -> Dom.Mem.t

  val is_unproven : _ Dom.Mem.t0 -> bool

  val set_unproven : Dom.Mem.t -> Dom.Mem.t

  val forget_unknown_changes :
    pname:Procname.t -> is_formal:(Pvar.t -> bool) -> LocSet.t -> Dom.Mem.t -> Dom.Mem.t
  (** After an unknown callee whose arguments reach these locations: the storages allocated in
      [pname] that they reach are stale, and [pname] is unproven if they reach a formal or a
      captured variable, or what one points to. *)

  val forget_unproven_call : pname:Procname.t -> writable:bool -> Dom.Mem.t -> Dom.Mem.t
  (** After a call whose effects are not proven, e.g. a virtual call, the call of an unproven
      callee, or a call that may run a closure: every storage allocated in [pname] is stale, and
      [pname] is unproven if [writable], the call receiving what the callee may change through. *)

  val forget_escaped :
       pname:Procname.t
    -> is_formal:(Pvar.t -> bool)
    -> PowLoc.t
    -> Dom.Val.t
    -> Dom.Mem.t
    -> Dom.Mem.t
  (** After storing the value in these locations: if one is a global, the storages allocated in
      [pname] of the vectors the value points to are stale, and [pname] is unproven if the value
      points to a formal or to what a formal points to. *)
end

module Check : sig
  val array_access :
       ?report_symbolic:bool
    -> arr:Dom.Val.t
    -> idx:Dom.Val.t
    -> is_plus:bool
    -> last_included:bool
    -> latest_prune:Dom.LatestPrune.t
    -> Location.t
    -> PO.ConditionSet.checked_t
    -> PO.ConditionSet.checked_t

  val lindex :
       ?report_symbolic:bool
    -> IntegerWidths.t
    -> array_exp:Exp.t
    -> index_exp:Exp.t
    -> last_included:bool
    -> Dom.Mem.t
    -> Location.t
    -> PO.ConditionSet.checked_t
    -> PO.ConditionSet.checked_t

  val array_access_byte :
       arr:Dom.Val.t
    -> idx:Dom.Val.t
    -> is_plus:bool
    -> last_included:bool
    -> latest_prune:Dom.LatestPrune.t
    -> Location.t
    -> PO.ConditionSet.checked_t
    -> PO.ConditionSet.checked_t

  val lindex_byte :
       IntegerWidths.t
    -> array_exp:Exp.t
    -> byte_index_exp:Exp.t
    -> last_included:bool
    -> Dom.Mem.t
    -> Location.t
    -> PO.ConditionSet.checked_t
    -> PO.ConditionSet.checked_t

  val binary_operation :
       IntegerWidths.t
    -> Procname.t
    -> Binop.t
    -> lhs:Dom.Val.t
    -> rhs:Dom.Val.t
    -> latest_prune:Dom.LatestPrune.t
    -> Location.t
    -> PO.ConditionSet.checked_t
    -> PO.ConditionSet.checked_t
end

type get_formals = Procname.t -> (Pvar.t * Typ.t) list option

module ReplaceCallee : sig
  (** Replaced proc name with its modified parameters.

      [is_args_ref] represents that the arguments are given as references to variables, e.g., when
      [int i = 5;], the function of [std::make_shared<C>(i);] in C++ is translated to
      [std::make_shared<C>(&i, tgt)] in Sil where [tgt] is the variable for the target object,
      rather than [std::make_shared<C>(i, tgt)] (note that the type of [&i] is [int&]).

      The [is_args_ref] value is used to evaluate argments correctly after replacing the callee. For
      example, when we replace [std::make_shared<C>(&i, tgt)] to the constructor call of [C], i.e.
      [C(tgt, i)], the arguments' order and types are slightly different, so which should be handled
      correctly later in the instantiation phase. *)
  type replaced = {pname: Procname.t; args: (Exp.t * Typ.t) list; is_args_ref: bool}

  val replace_make_shared : Tenv.t -> get_formals -> Procname.t -> (Exp.t * Typ.t) list -> replaced
end

val clear_cache : unit -> unit

val set_cache_lru_limit : lru_limit:int option -> unit
