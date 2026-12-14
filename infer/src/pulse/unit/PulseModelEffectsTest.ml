(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module Effects = PulseModelEffects

let cpp_class ?(args = []) qualifiers =
  let template_spec_info : Typ.template_spec_info =
    if List.is_empty args then NoTemplate
    else Template {mangled= None; args= List.map args ~f:(fun typ -> Typ.TType typ)}
  in
  Typ.CppClass {name= QualifiedCppName.of_list qualifiers; template_spec_info; is_union= false}


let cpp_method class_name method_name kind =
  Procname.ObjC_Cpp (Procname.ObjC_Cpp.make class_name method_name kind NoTemplate [])


let guard = cpp_class ["Guard"]

let guard_destructor = cpp_method guard "~Guard" (CPPDestructor None)

let guard_constructor = cpp_method guard "Guard" (CPPConstructor None)

let unrelated = Procname.from_string_c_fun "unrelated"

(** a class with a destructor and a constructor, so its destruction is not trivial *)
let tenv () =
  let tenv = Tenv.create () in
  ignore
    (Tenv.mk_struct tenv
       ~fields:[Struct.mk_field (Fieldname.make guard "p") (Typ.mk_ptr StdTyp.int)]
       ~methods:[Struct.mk_tenv_method guard_destructor; Struct.mk_tenv_method guard_constructor]
       guard ) ;
  tenv


let var () = Exp.Var (Ident.create_fresh Ident.knormal)

let static ?(flags = CallFlags.default) tenv callee args =
  PulseModels.static_effect tenv callee args flags


let model tenv callee args =
  match static tenv callee args with
  | `Model effects ->
      effects
  | `NoModel | `Unresolved _ ->
      assert false


let placeholder () =
  PulseValueOrigin.unknown
    (PulseAbstractValue.throwaway_context PulseAbstractValue.mk_fresh, PulseValueHistory.epoch)


let func_arg typ = {FuncArg.exp= var (); typ; arg_payload= placeholder ()}

let%test_unit "delete declares the destructor of the static pointee class" =
  let tenv = tenv () in
  let effects = model tenv BuiltinDecl.__delete [(var (), Typ.mk_ptr (Typ.mk_struct guard))] in
  assert (Effects.covers tenv ~callee:BuiltinDecl.__delete effects guard_destructor) ;
  assert (not (Effects.covers tenv ~callee:BuiltinDecl.__delete effects unrelated))


let%test_unit "std::vector<T>::clear declares the destructor of T" =
  let tenv = tenv () in
  let vector = cpp_class ["std"; "vector"] ~args:[Typ.mk_struct guard] in
  let clear = cpp_method vector "clear" (CPPMethod None) in
  let effects = model tenv clear [(var (), Typ.mk_ptr (Typ.mk_struct vector))] in
  assert (Effects.covers tenv ~callee:clear effects guard_destructor) ;
  assert (not (Effects.covers tenv ~callee:clear effects unrelated))


let wrapped = Procname.from_string_c_fun "wrapped_model"

(* a matcher declaring [~Guard], whose model is wrapped after [with_cap]; [on_select] runs in the
   wrapper's mapping function, i.e. during the selection *)
let wrapped_dispatch ?(on_select = fun () -> ()) ?(body = fun _cap -> ()) () =
  let declaration _ _ _ = Effects.calls [Effects.Function guard_destructor] in
  let matcher =
    let open Absint.ProcnameDispatcher.Call in
    -"wrapped_model" <>$ capt_arg
    $--> (fun _arg cap _data _astate non_disj ->
    body cap ;
    ([], non_disj) )
    |> PulseModelsImport.with_cap declaration
    |> map_matcher ~f:(fun model ->
        on_select () ;
        fun data astate non_disj -> model data astate non_disj )
  in
  let dispatch = Absint.ProcnameDispatcher.Call.make_dispatcher [matcher] in
  fun tenv -> dispatch (tenv, wrapped) wrapped [func_arg StdTyp.int]


let covers_guard_only tenv declarations =
  let effects = PulseModels.declared_effects tenv wrapped [] declarations in
  Effects.covers tenv ~callee:wrapped effects guard_destructor
  && not (Effects.covers tenv ~callee:wrapped effects unrelated)


let%test_unit "the declaration survives a wrapper applied after it (e.g. test observability)" =
  let tenv = tenv () in
  let selected, declarations =
    PulseModelsImport.Declared.collect ~f:(fun () -> wrapped_dispatch () tenv)
  in
  assert (Option.is_some selected) ;
  assert (covers_guard_only tenv declarations)


let%test_unit "a selection made during another one leaves the outer declaration" =
  let tenv = tenv () in
  let on_select () =
    ignore (static tenv unrelated []) ;
    (* an exception in a nested selection leaves the outer one as it was too *)
    try ignore (PulseModelsImport.Declared.collect ~f:(fun () -> raise Exit)) with Exit -> ()
  in
  let selected, declarations =
    PulseModelsImport.Declared.collect ~f:(fun () -> wrapped_dispatch ~on_select () tenv)
  in
  assert (Option.is_some selected) ;
  assert (covers_guard_only tenv declarations)


let%test_unit "a function named statically is followed, a loaded pointer is unresolved" =
  let tenv = tenv () in
  let init = Procname.from_string_c_fun "init" in
  let pthread_once = Procname.from_string_c_fun "pthread_once" in
  let fn_ptr = Typ.mk_ptr (Typ.mk (Tfun None)) in
  let static =
    model tenv pthread_once [(var (), Typ.mk_ptr StdTyp.int); (Exp.Const (Cfun init), fn_ptr)]
  in
  assert (Effects.covers tenv ~callee:pthread_once static init) ;
  assert (not (Effects.covers tenv ~callee:pthread_once static unrelated)) ;
  let loaded = model tenv BuiltinDecl.__call_c_function_ptr [(var (), fn_ptr)] in
  assert (Effects.covers tenv ~callee:BuiltinDecl.__call_c_function_ptr loaded unrelated)


let%test_unit "a matcher that declares nothing allows nothing; no model, no declaration" =
  let tenv = tenv () in
  let malloc = Procname.from_string_c_fun "malloc" in
  let effects = model tenv malloc [(var (), StdTyp.uint)] in
  assert (Effects.equal effects Effects.undeclared) ;
  assert (not (Effects.covers tenv ~callee:malloc effects unrelated)) ;
  match static tenv unrelated [] with `NoModel -> () | `Model _ | `Unresolved _ -> assert false


let is_unresolved = function `Unresolved _ -> true | `NoModel | `Model _ -> false

(* [receiver.get()] is a SIL call of [Base::get]; Pulse resolves it to [Derived::get], whose model
   (e.g. a nullable-return regex) runs [Derived::get]. The query of the SIL call must cover that:
   see [virtual_call_to_modelled_override_ok] in the cpp/pulse tests. *)
let%test_unit "a virtual call is unresolved: it covers the model of the override" =
  let tenv = tenv () in
  let base = cpp_class ["Base"] in
  let base_get = cpp_method base "get" (CPPMethod None) in
  let receiver = [(var (), Typ.mk_ptr (Typ.mk_struct base))] in
  assert (
    is_unresolved (static ~flags:{CallFlags.default with cf_virtual= true} tenv base_get receiver) ) ;
  (* the same call made statically has no model: it runs [Base::get] itself *)
  match static tenv base_get receiver with
  | `NoModel ->
      ()
  | `Model _ | `Unresolved _ ->
      assert false


let%test_unit "calls whose arguments the engine rewrites are unresolved" =
  let tenv = tenv () in
  (* Hack: variadic arguments are repacked into a vector, static methods resolved by inheritance *)
  let hack = Procname.make_hack ~class_name:None ~function_name:"variadic" ~arity:(Some 3) in
  assert (is_unresolved (static tenv hack [(var (), StdTyp.int); (var (), StdTyp.int)])) ;
  (* Objective-C dispatch: the engine calls the block among the arguments instead *)
  let dispatch_async = Procname.from_string_c_fun "dispatch_async" in
  assert (is_unresolved (static tenv dispatch_async [(var (), StdTyp.int); (var (), StdTyp.int)]))


let%test_unit "frames are restored after an exception in a nested procedure" =
  let tenv = tenv () in
  let depth = Effects.Running.depth () in
  ( try
      (Effects.Running.with_model [@alert "-model_dispatch"]) tenv ~callee:unrelated
        (lazy Effects.undeclared)
        ~f:(fun () ->
          (Effects.Running.with_procedure [@alert "-model_dispatch"]) ~f:(fun () ->
              assert (Int.equal (Effects.Running.depth ()) (depth + 2)) ;
              raise Exit ) )
    with Exit -> () ) ;
  assert (Int.equal (Effects.Running.depth ()) depth)


let attributes = ProcAttributes.default (SourceFile.invalid "PulseModelEffectsTest") unrelated

let analysis_data tenv : PulseSummary.t Absint.InterproceduralAnalysis.t =
  { proc_desc= Procdesc.from_proc_attributes attributes
  ; tenv
  ; err_log= Absint.Errlog.empty ()
  ; analyze_dependency= (fun ?specialization:_ _ -> Error Absint.AnalysisResult.UnknownProcedure)
  ; add_errlog= (fun _ _ -> ()) }


let no_dispatch _ _ _ _ _ _ _ _ non_disj _ = ([], non_disj)

(* run [model] as the engine runs a selected model, under [frame] *)
let run tenv ~frame model =
  let data =
    (PulseModelsImport.model_data [@alert "-model_dispatch"]) (analysis_data tenv) no_dispatch
      ~path:PulsePathContext.initial ~callee_procname:wrapped ~location:Location.dummy
      ~ret:(Ident.create_fresh Ident.knormal, StdTyp.void)
      ~call_flags:CallFlags.default
  in
  let astate = PulseAbductiveDomain.mk_initial tenv attributes in
  frame (fun () -> ignore (model data astate PulseNonDisjunctiveDomain.bottom))


let reported substring =
  List.exists (Effects.reported_violations ()) ~f:(fun msg -> String.is_substring msg ~substring)


(* review r2: a model asked for a summary through its model data, with no capability *)
let%test_unit "a summary asked for through the model data is a violation" =
  let tenv = tenv () in
  let frame f =
    (Effects.Running.with_model [@alert "-model_dispatch"]) tenv ~callee:wrapped
      (lazy Effects.undeclared)
      ~f
  in
  run tenv ~frame (fun (data : PulseModelsImport.model_data) _astate non_disj ->
      ignore (data.analysis_data.analyze_dependency guard_constructor) ;
      ([], non_disj) ) ;
  assert (reported "without a capability")


(* review r2: a capability used under a procedure frame entered by the model itself *)
let%test_unit "a capability used outside the model's frame is a violation" =
  let tenv = tenv () in
  let body cap = ignore (PulseModelsImport.Cap.analyze_dependency cap guard_destructor) in
  let model = Option.value_exn (wrapped_dispatch ~body () tenv) in
  let frame f = (Effects.Running.with_procedure [@alert "-model_dispatch"]) ~f in
  run tenv ~frame model ;
  assert (reported "code outside a model the engine selected")


let%test_unit "Self covers the matched callee only" =
  let tenv = tenv () in
  let effects = Effects.calls [Self] in
  assert (Effects.covers tenv ~callee:unrelated effects unrelated) ;
  assert (not (Effects.covers tenv ~callee:unrelated effects guard_destructor))
