(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

let location = Location.none (SourceFile.create __FILE__)

let char_ptr = Typ.mk (Tptr (Typ.mk (Tint IChar), Pk_pointer))

let proc_attrs name formals =
  let proc_name = Procname.from_string_c_fun name in
  let formals =
    List.map formals ~f:(fun formal -> (Mangled.from_string formal, char_ptr, Annot.Item.empty))
  in
  {(ProcAttributes.default location.file proc_name) with formals; loc= location}


let callee = proc_attrs "first_element" ["buf"; "other"]

let caller = proc_attrs "caller" ["data"]

let ok_exn what = function
  | Sat (Ok x) ->
      x
  | Sat (Recoverable _ | FatalError _) ->
      Logging.die InternalError "%s: error" what
  | Unsat _ ->
      Logging.die InternalError "%s: unsat" what


(** run [f] as the analysis of the procedure [proc_attrs] *)
let in_procedure proc_attrs f =
  let global_state = AnalysisGlobalState.save () in
  PulseContext.set_tenv_global_for_testing (Tenv.create ()) ;
  PulseContext.set_proc_desc_for_testing (Procdesc.from_proc_attributes proc_attrs) ;
  Exn.protect ~f ~finally:(fun () -> AnalysisGlobalState.restore global_state)


(** the value of the formal [name]: reading it puts it in the pre *)
let read_formal proc_attrs name astate =
  let pvar = Pvar.mk (Mangled.from_string name) proc_attrs.ProcAttributes.proc_name in
  let address =
    AbductiveDomain.Stack.find_opt (Var.of_pvar pvar) astate
    |> Option.value_exn |> ValueOrigin.addr_hist
  in
  AbductiveDomain.Memory.eval_edge address Dereference astate


(** the address of the element at [index] of [data] as the models of [std::string],
    [std::string_view] and [std::span] compute it: an array access edge from [data] whose target is
    [data] plus [index] *)
let element_address data index astate =
  let astate, (element, _) =
    AbductiveDomain.Memory.eval_edge data (ArrayAccess (StdTyp.void, index)) astate
  in
  PulseArithmetic.eval_binop element PlusPI
    (AbstractValueOperand (fst data))
    (AbstractValueOperand index) astate
  |> ok_exn "eval_binop" |> fst


let first_element data astate =
  let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
  element_address data zero astate


(** make the target of the edge [access] from [data] be [data] itself *)
let loop_back data access astate =
  let astate, (cell, _) = AbductiveDomain.Memory.eval_edge data access astate in
  PulseArithmetic.prune_binop ~negated:false Eq (AbstractValueOperand cell)
    (AbstractValueOperand (fst data))
    astate
  |> ok_exn "prune"


let summary_of proc_attrs astate =
  match AbductiveDomain.Summary.of_post proc_attrs location astate with
  | Sat (Ok summary) ->
      summary
  | Sat (Error _) ->
      Logging.die InternalError "of_post: error"
  | Unsat _ ->
      Logging.die InternalError "of_post: unsat"


(** the summary of [callee] after [f] runs on the value of its formal [buf] *)
let callee_summary f =
  in_procedure callee
  @@ fun () ->
  let astate = AbductiveDomain.mk_initial (Tenv.create ()) callee in
  let astate, buf = read_formal callee "buf" astate in
  f buf astate |> summary_of callee


(** the summary of [caller], which passes the value of its formal [data] to [callee] *)
let caller_summary callee_summary =
  in_procedure caller
  @@ fun () ->
  let astate = AbductiveDomain.mk_initial (Tenv.create ()) caller in
  let astate, data = read_formal caller "data" astate in
  let analysis_data : unit Absint.InterproceduralAnalysis.t =
    { proc_desc= Procdesc.from_proc_attributes caller
    ; tenv= Tenv.create ()
    ; err_log= Absint.Errlog.empty ()
    ; analyze_dependency= (fun ?specialization:_ _ -> Error Absint.AnalysisResult.UnknownProcedure)
    ; add_errlog= (fun _ _ -> ()) }
  in
  let formal name = (Pvar.mk (Mangled.from_string name) callee.proc_name, char_ptr) in
  let result, _contradiction =
    PulseInterproc.apply_summary analysis_data PathContext.initial
      ~callee_proc_name:callee.proc_name location ~callee_summary ~captured_formals:[]
      ~captured_actuals:[]
      ~formals:[formal "buf"; formal "other"]
      ~actuals:[(data, char_ptr); ((AbstractValue.mk_fresh (), ValueHistory.epoch), char_ptr)]
      astate
  in
  let astate, _, _, _ = ok_exn "apply_summary" result in
  summary_of caller astate


(** whether the pre of [summary] has an edge [access] from a value to that same value *)
let pre_has_loop summary ~f =
  UnsafeMemory.exists
    (fun src edges ->
      UnsafeMemory.Edges.exists edges ~f:(fun (access, (dst, _)) ->
          AbstractValue.equal src dst && f access ) )
    (AbductiveDomain.Summary.get_pre summary).heap


let is_array_access : Access.t -> bool = function ArrayAccess _ -> true | _ -> false

let check_pointer_arithmetic summary =
  assert (pre_has_loop summary ~f:is_array_access) ;
  assert (not (AbductiveDomain.Summary.pre_heap_has_assumptions summary)) ;
  assert (PulseArithmetic.is_manifest summary)


let check_assumption summary =
  assert (pre_has_loop summary ~f:(fun _ -> true)) ;
  assert (AbductiveDomain.Summary.pre_heap_has_assumptions summary)


let first_element_summary () = callee_summary (fun buf astate -> first_element buf astate)

let%test_unit "the address of the first element of a buffer is not an assumption" =
  check_pointer_arithmetic (first_element_summary ())


let%test_unit "nor is it in the caller, after applying the summary of the callee" =
  check_pointer_arithmetic (caller_summary (first_element_summary ()))


let%test_unit "an index proved zero by a condition is the first element too" =
  let summary =
    callee_summary (fun buf astate ->
        let index = AbstractValue.mk_fresh () in
        PulseArithmetic.prune_eq_zero index astate |> ok_exn "prune" |> element_address buf index )
  in
  assert (pre_has_loop summary ~f:is_array_access) ;
  assert (not (AbductiveDomain.Summary.pre_heap_has_assumptions summary))


let symbolic_index_loop buf astate =
  loop_back buf (ArrayAccess (StdTyp.void, AbstractValue.mk_fresh ())) astate


let dereference_loop buf astate = loop_back buf Dereference astate

let field_loop buf astate =
  loop_back buf (FieldAccess (Fieldname.make (Typ.Name.C.from_string "node") "next")) astate


let%test_unit "a loop at a symbolic index is an assumption" =
  let summary = callee_summary symbolic_index_loop in
  check_assumption summary ;
  check_assumption (caller_summary summary)


let%test_unit "a dereference that loops back is an assumption" =
  let summary = callee_summary dereference_loop in
  check_assumption summary ;
  check_assumption (caller_summary summary)


let%test_unit "a field that loops back is an assumption" =
  let summary = callee_summary field_loop in
  check_assumption summary ;
  check_assumption (caller_summary summary)


let%test_unit "the first element does not hide another path to the buffer" =
  let summary =
    callee_summary (fun buf astate ->
        let astate = first_element buf astate in
        let astate, other = read_formal callee "other" astate in
        PulseArithmetic.prune_binop ~negated:false Eq
          (AbstractValueOperand (fst other))
          (AbstractValueOperand (fst buf))
          astate
        |> ok_exn "prune" )
  in
  assert (pre_has_loop summary ~f:is_array_access) ;
  assert (AbductiveDomain.Summary.pre_heap_has_assumptions summary)
