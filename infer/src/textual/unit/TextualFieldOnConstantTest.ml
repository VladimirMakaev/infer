(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C field access through a constant pointer, [((struct item* )0)->value] or the offsetof idiom
   [&((struct item* )0)->node], is captured as a field of the constant [0]. Printed [0.item.value],
   it lexed as the float [0.] followed by [item], a syntax error that rejected the whole file. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "field_const.sil"

let loc = Location.dummy

let item = Typ.Name.C.from_qual_name (QualifiedCppName.of_qual_string "item")

let field_of_zero name typ =
  Exp.Lfield ({exp= Exp.zero; is_implicit= false}, Fieldname.make item name, typ)


(* int value_of_null_item() { return ((struct item* )0)->value; } and
   long node_offset() { return (unsigned long)&((struct item* )0)->node; } *)
let sil_program tenv =
  Tenv.mk_struct tenv
    ~fields:
      [ Struct.mk_field (Fieldname.make item "value") StdTyp.int
      ; Struct.mk_field (Fieldname.make item "node") StdTyp.int ]
    item
  |> ignore ;
  let cfg = Cfg.create () in
  let add name ret_type instrs =
    let pname = Procname.from_string_c_fun name in
    let attrs = {(ProcAttributes.default sourcefile pname) with is_defined= true; ret_type} in
    let pdesc = Cfg.create_proc_desc cfg attrs in
    let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
    let start = node Start_node [] in
    let body = node (Stmt_node MethodBody) (instrs pname) in
    let exit = node Exit_node [] in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
    Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]
  in
  let ret pname e typ = Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar pname); typ; e2= e; loc} in
  let n0 = Ident.create Ident.knormal 0 in
  add "value_of_null_item" StdTyp.int (fun pname ->
      [ Sil.Load {id= n0; e= field_of_zero "value" (Typ.mk_struct item); typ= StdTyp.int; loc}
      ; ret pname (Exp.Var n0) StdTyp.int ] ) ;
  let ulong = Typ.mk (Tint IULong) in
  add "node_offset" ulong (fun pname ->
      [ret pname (Exp.Cast (ulong, field_of_zero "node" (Typ.mk_struct item))) ulong] ) ;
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


let%expect_test "a field of a constant pointer prints so that it reads back" =
  let tenv = Tenv.create () in
  let cfg = sil_program tenv in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"field_const.sil" tenv cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_substring ~substring:"item.")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      (* every field access of the captured program reads back, base and field unchanged *)
      let fields cfg =
        Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
            Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _ instr ->
                Sil.exps_of_instr instr
                |> List.fold ~init:acc ~f:(fun acc e ->
                    let rec collect acc (e : Exp.t) =
                      match e with
                      | Lfield ({exp}, f, _) ->
                          collect (F.asprintf "%a.%a" Exp.pp exp Fieldname.pp f :: acc) exp
                      | Cast (_, e) | UnOp (_, e, _) ->
                          collect acc e
                      | BinOp (_, e1, e2) | Lindex (e1, e2) ->
                          collect (collect acc e1) e2
                      | _ ->
                          acc
                    in
                    collect acc e ) ) )
        |> List.sort ~compare:String.compare
      in
      printf "captured fields: %s@\nread back:       %s@\n"
        (String.concat ~sep:" " (fields cfg))
        (String.concat ~sep:" " (fields back)) ) ;
  [%expect
    {|
    n0:int = load 0 .item.value @?
    ret __sil_cast(<int<unsigned long>>, 0 .item.node) @?
    captured fields: 0.node 0.value
    read back:       0.node 0.value
    |}]


let%expect_test "only a constant base is taken as an address" =
  (* control: an integer variable is still not a pointer to a struct *)
  ( match
      capture
        {|
.source_language = "C"

type item = {value: int}

define f(i: int) : int {
  #entry:
      n0:int = load &i
      n1:int = load n0.item.value
      ret n1
}
|}
    with
  | Ok _ ->
      print_endline "ACCEPTED"
  | Error errs ->
      pp_errors errs ) ;
  [%expect
    {| Textual: Type Error: expression n0 has type int, while a pointer of struct type was expected in field_const.sil at line 9, column 6 |}]
