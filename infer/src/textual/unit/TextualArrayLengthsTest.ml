(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* SIL array lengths survive the conversion of captured SIL to Textual and back: [typ[4]] has 4
   elements, [typ[]] an unknown number, and [typ[3][2]] is 2 arrays of [typ[3]]. A zero-length
   array ([int data[0]]) and a flexible array member ([int data[]]) stay apart. The arrays are
   built as the C frontend builds them, with the size of their element as their stride: Textual
   has no syntax for it, and a C array read back gets the size its element has on LP64 targets,
   except for an array of structs, whose layout Textual does not carry. *)

open! IStd
module F = Format

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "arrays.sil"

let pname = Procname.from_string_c_fun "arrays"

let int = StdTyp.int

(* an array of [length] elements of [elt], whose size is [stride] bytes *)
let arr ?length ~stride elt =
  Typ.mk_array ?length:(Option.map length ~f:IntLit.of_int) ~stride:(IntLit.of_int stride) elt


(* struct flex { int n; int zero[0]; int nested[2][3]; int flexible[]; }, 28 bytes *)
let flex = Typ.CStruct (QualifiedCppName.of_list ["flex"])

let locals =
  [ ("sized", arr ~length:4 ~stride:4 int)
  ; ("unsized", arr ~stride:4 int)
  ; ("nested", arr ~length:2 ~stride:12 (arr ~length:3 ~stride:4 int))
  ; ("zero", arr ~length:0 ~stride:4 int)
  ; ("chars", arr ~length:16 ~stride:1 (Typ.mk (Tint IChar)))
  ; ("pointers", arr ~length:2 ~stride:8 (Typ.mk_ptr int))
  ; ("shorts", arr ~length:3 ~stride:2 (Typ.mk (Tint IShort)))
  ; ("longs", arr ~length:3 ~stride:8 (Typ.mk (Tint ILong)))
  ; ("doubles", arr ~length:3 ~stride:8 (Typ.mk (Tfloat FDouble)))
  ; ("long_doubles", arr ~length:3 ~stride:16 (Typ.mk (Tfloat FLongDouble)))
  ; ("structs", arr ~length:2 ~stride:28 (Typ.mk_struct flex)) ]


let fields =
  [ ("n", int)
  ; ("zero", arr ~length:0 ~stride:4 int)
  ; ("nested", arr ~length:2 ~stride:12 (arr ~length:3 ~stride:4 int))
  ; ("flexible", arr ~stride:4 int) ]


let var_data name typ : ProcAttributes.var_data =
  { name= Mangled.from_string name
  ; typ
  ; modify_in_block= false
  ; is_constexpr= false
  ; is_declared_unused= false
  ; is_empty_pod_reference_only= false
  ; is_structured_binding= false
  ; has_cleanup_attribute= false
  ; tmp_id= None }


(* [void arrays(struct flex* f)] with the locals above and an empty body *)
let make () =
  Ident.NameGenerator.reset () ;
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv ~source_file:sourcefile
    ~fields:(List.map fields ~f:(fun (name, typ) -> Struct.mk_field (Fieldname.make flex name) typ))
    flex
  |> ignore ;
  let cfg = Cfg.create () in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; formals= [(Mangled.from_string "f", Typ.mk_ptr (Typ.mk_struct flex), Annot.Item.empty)]
    ; locals= List.map locals ~f:(fun (name, typ) -> var_data name typ)
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind = Procdesc.create_node pdesc Location.dummy kind [] in
  let start = node Start_node in
  let body = node (Stmt_node MethodBody) in
  let exit = node Exit_node in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  (tenv, cfg)


let to_textual (tenv, cfg) =
  TextualOfSil.to_string ~lang:C ~sil_source_file:sourcefile ~filename:"arrays.sil" tenv cfg
  |> Option.value_exn ~message:"no textual"


let errors_to_strings errs = List.map errs ~f:(TextualParser.error_to_string textual_sourcefile)

let to_sil text =
  let result =
    let open IResult.Let_syntax in
    let* module_ =
      TextualParser.parse_string textual_sourcefile text |> Result.map_error ~f:errors_to_strings
    in
    let* module_ =
      TextualParser.TextualFile.verify textual_sourcefile module_
      |> Result.map_error ~f:(fun (_, errs) -> errors_to_strings errs)
    in
    TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
    |> Result.map_error ~f:(fun (_, errs) -> errors_to_strings errs)
  in
  match result with
  | Ok (({cfg; tenv} : TextualParser.TextualFile.sil), _) ->
      Ok (tenv, cfg)
  | Error errs ->
      Error errs


let pp_typ = Typ.pp_full Pp.text

let compare_typ name typ typ' =
  if Typ.equal typ typ' then F.printf "%s: same@\n" name
  else F.printf "%s: %a came back as %a@\n" name pp_typ typ pp_typ typ'


let print_matching_lines ~f text =
  String.split_lines text |> List.filter ~f
  |> List.iter ~f:(fun l -> print_endline (String.strip l))


let%expect_test "Textual prints the length of each array" =
  let text = to_textual (make ()) in
  print_matching_lines text ~f:(fun l ->
      String.is_substring l ~substring:"local" || String.is_prefix l ~prefix:"type flex" ) ;
  [%expect
    {|
    type flex = {n: int; zero: int[0]; nested: int[3][2]; flexible: int[]}
    local sized: int[4], unsized: int[], nested: int[3][2], zero: int[0], chars: int<char>[16], pointers: (*int)[2], shorts: int<short>[3], longs: int<long>[3], doubles: float<double>[3], long_doubles: float<long double>[3], structs: flex[2]
    |}]


let%expect_test "sized, unsized, nested and zero-length locals read back with their lengths" =
  let ((_, cfg) as sil) = make () in
  match to_sil (to_textual sil) with
  | Error errs ->
      List.iter errs ~f:print_endline
  | Ok (_, cfg') ->
      let locals_of cfg =
        (Procdesc.get_attributes (Procname.Hash.find cfg pname)).locals
        |> List.map ~f:(fun ({name; typ} : ProcAttributes.var_data) ->
            (Mangled.to_string name, typ) )
      in
      List.iter2_exn (locals_of cfg) (locals_of cfg') ~f:(fun (name, typ) (_, typ') ->
          compare_typ name typ typ' ) ;
      [%expect
        {|
        sized: same
        unsized: same
        nested: same
        zero: same
        chars: same
        pointers: same
        shorts: same
        longs: same
        doubles: same
        long_doubles: same
        structs: flex[2*28] came back as flex[2*_]
        |}]


let%expect_test "a zero-length array and a flexible array member stay apart" =
  let ((tenv, _) as sil) = make () in
  match to_sil (to_textual sil) with
  | Error errs ->
      List.iter errs ~f:print_endline
  | Ok (tenv', _) ->
      let fields_of tenv =
        (Tenv.lookup tenv flex |> Option.value_exn).fields
        |> List.map ~f:(fun ({name; typ} : Struct.field) -> (Fieldname.get_field_name name, typ))
      in
      List.iter2_exn (fields_of tenv) (fields_of tenv') ~f:(fun (name, typ) (_, typ') ->
          compare_typ name typ typ' ) ;
      [%expect
        {|
        n: same
        zero: same
        nested: same
        flexible: same
        |}]


(* a length that is not a non-negative machine integer is a syntax error, not a silent [typ[]] *)
let%expect_test "an invalid array length is rejected" =
  List.iter ["int[-1]"; "int[99999999999999999999999]"] ~f:(fun typ ->
      let text =
        F.asprintf
          ".source_language = \"C\"@\n\
           define f() : void {@\n\
          \  local a: %s@\n\
          \  #b0:@\n\
          \      ret null@\n\
           }@\n"
          typ
      in
      match TextualParser.parse_string textual_sourcefile text with
      | Ok _ ->
          F.printf "%s: accepted@\n" typ
      | Error errs ->
          List.iter (errors_to_strings errs) ~f:(fun e -> F.printf "%s: %s@\n" typ e) ) ;
  [%expect
    {|
    int[-1]: arrays.sil, line 3, column 15: SIL syntax error: invalid array length -1

    int[99999999999999999999999]: arrays.sil, line 3, column 15: SIL syntax error: invalid array length 99999999999999999999999
    |}]
