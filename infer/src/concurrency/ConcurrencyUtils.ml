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


type write_effect =
  | Unknown
  | Writes of {fields: Fieldname.Set.t; through_pointer: bool}
      (** the fields stored to by name, and whether a value that may be or hold a pointer is stored
          through a pointer (so into a field of any name) *)

let no_writes = Writes {fields= Fieldname.Set.empty; through_pointer= false}

let join_write_effects writes1 writes2 =
  match (writes1, writes2) with
  | Unknown, _ | _, Unknown ->
      Unknown
  | Writes w1, Writes w2 ->
      Writes
        { fields= Fieldname.Set.union w1.fields w2.fields
        ; through_pointer= w1.through_pointer || w2.through_pointer }


let rec write_effect_of ~depth ~visiting callee =
  match Procdesc.load callee with
  | Some proc_desc when depth > 0 && not (Procname.Set.mem callee visiting) ->
      let visiting = Procname.Set.add callee visiting in
      Procdesc.fold_instrs proc_desc ~init:no_writes ~f:(fun writes _ (instr : Sil.instr) ->
          match writes with
          | Unknown ->
              Unknown
          | Writes _ ->
              join_write_effects writes (write_effect_of_instr ~depth ~visiting instr) )
  | _ ->
      Unknown


and write_effect_of_instr ~depth ~visiting (instr : Sil.instr) =
  let may_hold_pointer (typ : Typ.t) =
    match typ.desc with Tint _ | Tfloat _ -> false | _ -> true
  in
  match instr with
  | Load _ | Prune _ | Metadata _ | Store {e1= Lvar _} ->
      (* a store to a variable writes no field *)
      no_writes
  | Store {e1= Lfield (_, field, _); typ} ->
      Writes
        { fields= Fieldname.Set.singleton field
        ; through_pointer= (match typ.desc with Tstruct _ | Tarray _ -> true | _ -> false) }
  | Store {typ} ->
      Writes {fields= Fieldname.Set.empty; through_pointer= may_hold_pointer typ}
  | Call (_, Const (Cfun callee), _, _, _) when BuiltinDecl.is_declared callee ->
      no_writes
  | Call (_, Const (Cfun callee), _, _, _) ->
      write_effect_of ~depth:(depth - 1) ~visiting callee
  | Call _ ->
      Unknown


(* one answer per lambda for the whole analysis: its body and its callees' do not change *)
let lambda_write_effects : write_effect Procname.Hash.t = Procname.Hash.create 16

let lambda_write_effect callee =
  match Procname.Hash.find_opt lambda_write_effects callee with
  | Some writes ->
      writes
  | None ->
      let writes = write_effect_of ~depth:3 ~visiting:Procname.Set.empty callee in
      Procname.Hash.replace lambda_write_effects callee writes ;
      writes


let substitute_lambda_receiver closures callee (actuals : HilExp.t list) =
  match actuals with
  | AccessExpression (AddressOf (Base (ProgramVar closure, _))) :: rest
    when Procname.is_cpp_lambda callee -> (
    match Pvar.Map.find_opt closure (Lazy.force closures) with
    | Some (this_pvar, typ) ->
        HilExp.AccessExpression (HilExp.AccessExpression.base (Var.of_pvar this_pvar, typ)) :: rest
    | None ->
        actuals )
  | _ ->
      actuals
