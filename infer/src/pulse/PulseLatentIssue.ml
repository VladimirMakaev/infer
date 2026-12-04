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
module Decompiler = PulseAbductiveDecompiler
module DecompilerExpr = PulseDecompilerExpr
module Diagnostic = PulseDiagnostic
module L = Logging

(* skip reporting for constant dereference (eg null dereference) if the source of the null value is
   not on the path of the access, otherwise the report will probably be too confusing: the actual
   source of the null value can be obscured as any value equal to 0 (or the constant) can be
   selected as the candidate for the trace, even if it has nothing to do with the error besides
   being equal to the value being dereferenced *)
let is_constant_deref_without_invalidation (invalidation : Invalidation.t) access_trace =
  let res =
    match invalidation with
    | ConstantDereference _ | ComparedToNullInThisProcedure _ ->
        not
          (Trace.exists access_trace ~f:(function
            | Invalidated (trace_invalidation, _, _)
              when Invalidation.is_same_type trace_invalidation invalidation ->
                true
            | _ ->
                false ))
    | CFree
    | CppDelete
    | CppDeleteArray
    | EndIterator
    | FClose _
    | GoneOutOfScope _
    | HandedOverToStream _
    | OptionalEmpty
    | OutOfBounds _
    | StdVector _
    | StdString _
    | CppMap _
    | StdContainer _
    | CppDestructedInPlace ->
        false
  in
  if res then
    L.d_printfln "no invalidation in acces trace %a"
      (Trace.pp ~pp_immediate:(fun fmt -> F.fprintf fmt "immediate"))
      access_trace ;
  res


(* Can the caller supply the value this history belongs to? Yes if it was read from a cell of the
   callee's pre-condition (the cell ids [hist_map] maps to caller histories), or if it is the initial
   value of a formal or of a captured variable, which have no cell id; also through arithmetic.
   Histories of values returned by calls are not looked into: their caller part is the one that
   carries the cell ids. *)
let rec is_from_pre hist_map (hist : ValueHistory.t) =
  match hist with
  | Epoch ->
      false
  | FromCellIds (ids, hist) ->
      CellId.Set.exists (fun id -> CellId.Map.mem id hist_map) ids || is_from_pre hist_map hist
  | Sequence ((FormalDeclared _ | Capture _), _) ->
      true
  | Sequence (_, hist) ->
      is_from_pre hist_map hist
  | BinaryOp (_, hist1, hist2) ->
      is_from_pre hist_map hist1 || is_from_pre hist_map hist2
  | Multiplex hists ->
      List.exists hists ~f:(is_from_pre hist_map)
  | UnknownCall {actuals} ->
      List.exists actuals ~f:(is_from_pre hist_map)


(* All the null values of a path share one address (see [PulseOperations.null_invalidation_of_history]),
   so a pointer can be null on a path, eg after a test in a callee, and get its invalidation from a
   null constant that has nothing to do with it. In the procedure where this happens the error is
   dropped, as the access trace contains no invalidation: see [is_constant_deref_without_invalidation].
   The pointer is said to borrow its null when, moreover, the caller cannot supply it: then the
   caller value bound to the shared null is not the pointer either, and its history must not be added
   to the trace as the source of the null. *)
let is_borrowed_null_access hist_map {Diagnostic.invalidation; access_trace; _} =
  ( match (invalidation : Invalidation.t) with
    | ConstantDereference i ->
        IntLit.iszero i
    | ComparedToNullInThisProcedure _ ->
        true
    | _ ->
        false )
  && is_constant_deref_without_invalidation invalidation access_trace
  && not (is_from_pre hist_map (Trace.get_outer_history access_trace))


let add_call_to_access_to_invalid_address ~is_borrowed_null (call_event, location)
    (call_subst, hist_map) astate invalid_access =
  let expr_callee = invalid_access.Diagnostic.invalid_address in
  L.d_printfln "adding call to invalid address %a" DecompilerExpr.pp_with_abstract_value expr_callee ;
  let expr_caller, default_caller_history =
    match
      let open IOption.Let_syntax in
      let* () = Option.some_if (not is_borrowed_null) () in
      let* addr_callee = DecompilerExpr.abstract_value_of_expr expr_callee in
      AbstractValue.Map.find_opt addr_callee call_subst
    with
    | None ->
        (* the abstract value doesn't make sense in the caller: forget about it; for a borrowed null,
           the caller value is only equal to the null, it is not the pointer *)
        (DecompilerExpr.reset_abstract_value expr_callee, ValueHistory.epoch)
    | Some (invalid_address, caller_history) ->
        (Decompiler.find invalid_address astate, caller_history)
  in
  let access_trace =
    let hist_map = if is_borrowed_null then CellId.Map.empty else hist_map in
    Trace.add_call call_event location hist_map ~default_caller_history
      invalid_access.Diagnostic.access_trace
  in
  {invalid_access with Diagnostic.access_trace; invalid_address= expr_caller}


type t =
  | AccessToInvalidAddress of Diagnostic.access_to_invalid_address
  | ErlangError of Diagnostic.ErlangError.t
[@@deriving compare, equal, yojson_of]

let to_diagnostic = function
  | AccessToInvalidAddress access_to_invalid_address ->
      Diagnostic.AccessToInvalidAddress access_to_invalid_address
  | ErlangError erlang_error ->
      Diagnostic.ErlangError erlang_error


let pp fmt latent_issue = Diagnostic.pp fmt (to_diagnostic latent_issue)

let add_call_to_calling_context call_and_loc = function
  | AccessToInvalidAddress access ->
      AccessToInvalidAddress {access with calling_context= call_and_loc :: access.calling_context}
  | ErlangError (Badarg {calling_context; location}) ->
      ErlangError (Badarg {calling_context= call_and_loc :: calling_context; location})
  | ErlangError (Badgenerator {calling_context; location}) ->
      ErlangError (Badgenerator {calling_context= call_and_loc :: calling_context; location})
  | ErlangError (Badkey {calling_context; location}) ->
      ErlangError (Badkey {calling_context= call_and_loc :: calling_context; location})
  | ErlangError (Badmap {calling_context; location}) ->
      ErlangError (Badmap {calling_context= call_and_loc :: calling_context; location})
  | ErlangError (Badmatch {calling_context; location}) ->
      ErlangError (Badmatch {calling_context= call_and_loc :: calling_context; location})
  | ErlangError (Badrecord {calling_context; location}) ->
      ErlangError (Badrecord {calling_context= call_and_loc :: calling_context; location})
  | ErlangError (Badreturn {calling_context; location}) ->
      ErlangError (Badreturn {calling_context= call_and_loc :: calling_context; location})
  | ErlangError (Case_clause {calling_context; location}) ->
      ErlangError (Case_clause {calling_context= call_and_loc :: calling_context; location})
  | ErlangError (Else_clause {calling_context; location}) ->
      ErlangError (Else_clause {calling_context= call_and_loc :: calling_context; location})
  | ErlangError (Function_clause {calling_context; location}) ->
      ErlangError (Function_clause {calling_context= call_and_loc :: calling_context; location})
  | ErlangError (If_clause {calling_context; location}) ->
      ErlangError (If_clause {calling_context= call_and_loc :: calling_context; location})
  | ErlangError (Try_clause {calling_context; location}) ->
      ErlangError (Try_clause {calling_context= call_and_loc :: calling_context; location})


let is_borrowed_null hist_map = function
  | AccessToInvalidAddress invalid_access ->
      is_borrowed_null_access hist_map invalid_access
  | ErlangError _ ->
      false


let add_call ~is_borrowed_null call_and_loc call_substs astate latent_issue =
  let latent_issue =
    match latent_issue with
    | AccessToInvalidAddress invalid_access ->
        let invalid_access =
          add_call_to_access_to_invalid_address ~is_borrowed_null call_and_loc call_substs astate
            invalid_access
        in
        AccessToInvalidAddress invalid_access
    | _ ->
        latent_issue
  in
  add_call_to_calling_context call_and_loc latent_issue


(* require a summary because we don't want to stop reporting because some non-abducible condition is
   not true as calling context cannot possibly influence such conditions *)
let should_report (astate : AbductiveDomain.Summary.t) (diagnostic : Diagnostic.t) =
  match diagnostic with
  | AssertionError _
  | ConfigUsage _
  | ConstRefableParameter _
  | DynamicTypeMismatch _
  | FatalOnNullableReturn _
  | HackCannotInstantiateAbstractClass _
  | MissingNullabilityAnnotation _
  | MutualRecursionCycle _
  | ReadUninitialized _
  | ReadonlySharedPtrParameter _
  | ResourceLeak _
  | RetainCycle _
  | StackVariableAddressEscape _
  | TaintFlow _
  | InfiniteLoopError _
  | TransitiveAccess _
  | UninitMethod _
  | UnnecessaryCopy _ ->
      (* these issues are reported regardless of the calling context, not sure if that's the right
         decision yet *)
      `ReportNow
  | AccessToInvalidAddress latent ->
      if PulseArithmetic.is_manifest astate then `ReportNow
      else `DelayReport (AccessToInvalidAddress latent)
  | ErlangError latent ->
      if PulseArithmetic.is_manifest astate then `ReportNow else `DelayReport (ErlangError latent)
