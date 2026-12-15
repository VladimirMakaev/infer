(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd

let get_java_class_initializer_summary_of {InterproceduralAnalysis.proc_desc; analyze_dependency} =
  let procname = Procdesc.get_proc_name proc_desc in
  match procname with
  | Procname.Java _ ->
      Procname.get_class_type_name procname
      |> Option.map ~f:(fun tname -> Procname.Java (Procname.Java.get_class_initializer tname))
      |> Option.bind ~f:(fun proc_name -> analyze_dependency proc_name |> AnalysisResult.to_option)
  | _ ->
      None


let get_java_constructor_summaries_of {InterproceduralAnalysis.proc_desc; tenv; analyze_dependency}
    =
  let methods =
    let procname = Procdesc.get_proc_name proc_desc in
    Procname.get_class_type_name procname
    (* retrieve its definition *)
    |> Option.bind ~f:(Tenv.lookup tenv)
    (* get the list of methods in the class *)
    |> Option.value_map ~default:[] ~f:(fun (tstruct : Struct.t) -> tstruct.methods)
  in
  let methods = List.map ~f:(fun ({name} : Struct.tenv_method) -> name) methods in
  (* keep only the constructors *)
  let res =
    List.filter
      ~f:Procname.(function Java jname -> Java.is_constructor jname | _ -> false)
      methods
  in
  (* get the summaries of the constructors *)
  List.filter_map ~f:(fun proc_name -> analyze_dependency proc_name |> AnalysisResult.to_option) res


let this_capturing_closures proc_desc =
  let formals = Procdesc.get_pvar_formals proc_desc in
  let this_captured_by_ref ((exp : Exp.t), {CapturedVar.pvar; capture_mode}) =
    match exp with
    | Lvar this_pvar when Pvar.is_this pvar && CapturedVar.is_captured_by_ref capture_mode ->
        List.Assoc.find formals ~equal:Pvar.equal this_pvar
        |> Option.map ~f:(fun typ -> (this_pvar, typ))
    | _ ->
        None
  in
  let mentioned exps escaped =
    List.fold exps ~init:escaped ~f:(fun escaped exp ->
        Sequence.fold (Exp.program_vars exp) ~init:escaped ~f:(fun escaped pvar ->
            Pvar.Set.add pvar escaped ) )
  in
  (* a closure keeps the [this] of its literal only if the literal is its one store and it is
     otherwise only the receiver of the methods of its lambda: any other mention, eg its address
     passed on, a copy, a placement new or a capture by another closure, could replace it *)
  let literals, escaped =
    Procdesc.fold_instrs proc_desc ~init:(Pvar.Map.empty, Pvar.Set.empty)
      ~f:(fun (literals, escaped) _ (instr : Sil.instr) ->
        match instr with
        | Store {e1= Lvar closure; e2= Closure {name; captured_vars} as literal}
          when Procname.is_cpp_lambda name -> (
            let escaped = mentioned [literal] escaped in
            match List.find_map captured_vars ~f:this_captured_by_ref with
            | Some this when not (Pvar.Map.mem closure literals) ->
                (Pvar.Map.add closure this literals, escaped)
            | _ ->
                (literals, Pvar.Set.add closure escaped) )
        | Call (_, Const (Cfun callee), (Lvar _, _) :: rest, _, _) when Procname.is_lambda callee ->
            (* a method of a closure, eg its call operator or its destructor, on its receiver *)
            (literals, mentioned (List.map rest ~f:fst) escaped)
        | Metadata _ ->
            (literals, escaped)
        | _ ->
            (literals, mentioned (Sil.exps_of_instr instr) escaped) )
  in
  Pvar.Map.filter (fun closure _ -> not (Pvar.Set.mem closure escaped)) literals


let substitute_lambda_receiver closures callee (actuals : HilExp.t list) =
  (* calling a coroutine only creates its frame: the body runs when the coroutine is resumed,
     which may be anywhere, eg under a lock taken after the call *)
  let is_coroutine () =
    Attributes.load callee
    |> Option.exists ~f:(fun ({is_cpp_coroutine} : ProcAttributes.t) -> is_cpp_coroutine)
  in
  match actuals with
  | AccessExpression (AddressOf (Base (ProgramVar closure, _))) :: rest
    when Procname.is_cpp_lambda callee ->
      Pvar.Map.find_opt closure (Lazy.force closures)
      |> Option.filter ~f:(fun _ -> not (is_coroutine ()))
      |> Option.map ~f:(fun (this_pvar, typ) ->
          HilExp.AccessExpression (HilExp.AccessExpression.base (Var.of_pvar this_pvar, typ))
          :: rest )
  | _ ->
      None
