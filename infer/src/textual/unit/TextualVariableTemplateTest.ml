(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A specialization of a C++ variable template is a global of its name and its template arguments:
   [pointer<1.0>] and [pointer<2.0>] are two globals. Their Textual names keep them apart, and the
   reader rebuilds each one's SIL identity: its plain name, its template arguments (with the
   template's mangled name) and the name of its initializer. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let source = SourceFile.create ~check_abs_path:false "dir/vt.cpp"

let textual_sourcefile = Textual.SourceFile.create "vt.sil"

let loc = Location.none source

let int_ptr = Typ.mk_ptr StdTyp.int

(* [template <double V> inline int* pointer;] specialized at [V = value] *)
let pointer value =
  let args = [Typ.TStructuralValue {typ= Typ.mk (Tfloat FDouble); value= "double:" ^ value}] in
  Pvar.mk_global
    ~template_args:(Template {mangled= Some "_Z7pointerILd3ff0000000000000EE"; args})
    (Mangled.from_string "structural_value::pointer")


let one, two = (pointer "1.0", pointer "2.0")

let f = Procname.from_string_c_fun "variable_specializations_ok"

(* [pointer<1.0> = nullptr; pointer<2.0> = nullptr;] *)
let sil_program () =
  let cfg = Cfg.create () in
  let attrs =
    {(ProcAttributes.default source f) with is_defined= true; ret_type= StdTyp.void; loc}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let store pvar = Sil.Store {e1= Lvar pvar; typ= int_ptr; e2= Exp.null; loc} in
  let start = Procdesc.create_node pdesc loc Start_node [] in
  let body = Procdesc.create_node pdesc loc (Stmt_node MethodBody) [store one; store two] in
  let exit = Procdesc.create_node pdesc loc Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  cfg


let pp_errors errors =
  List.iter errors ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)


let capture text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let stored_globals cfg =
  let pdesc = Procname.Hash.find cfg f in
  Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _ instr ->
      match instr with Sil.Store {e1= Lvar pvar} -> pvar :: acc | _ -> acc )
  |> List.rev


let describe pvar =
  F.asprintf "%a, initializer %a" (Pvar.pp Pp.text) pvar (Pp.option Procname.pp)
    (Pvar.get_initializer_pname pvar)


let%expect_test "two specializations of a variable template stay two globals" =
  let cfg = sil_program () in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"vt.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"global" || String.is_substring line ~substring:"store &" )
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      List.iter2_exn [one; two] (stored_globals back) ~f:(fun native round_trip ->
          if Pvar.equal native round_trip then printf "identical: %s@\n" (describe native)
          else printf "DIFFERS: native %s; round trip %s@\n" (describe native) (describe round_trip) ) ;
      printf "distinct after the round trip: %b@\n"
        (match stored_globals back with [a; b] -> not (Pvar.equal a b) | _ -> false) ) ;
  [%expect
    {|
    global `structural_value::pointer<StructuralValue(double,double:1::0)>`: .plain_name = "structural_value::pointer" .template_args = "<float<double>: \"double:1.0\">" .template_mangled = "_Z7pointerILd3ff0000000000000EE" *int
    global `structural_value::pointer<StructuralValue(double,double:2::0)>`: .plain_name = "structural_value::pointer" .template_args = "<float<double>: \"double:2.0\">" .template_mangled = "_Z7pointerILd3ff0000000000000EE" *int
    store &`structural_value::pointer<StructuralValue(double,double:1::0)>` <- null:*int @?
    store &`structural_value::pointer<StructuralValue(double,double:2::0)>` <- null:*int @?
    identical: &#GB<>$structural_value::pointer<StructuralValue(double,double:1.0)>, initializer [Some __infer_globals_initializer_structural_value::pointer<StructuralValue(double,double:1.0)>]
    identical: &#GB<>$structural_value::pointer<StructuralValue(double,double:2.0)>, initializer [Some __infer_globals_initializer_structural_value::pointer<StructuralValue(double,double:2.0)>]
    distinct after the round trip: true
    |}]
