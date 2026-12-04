(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Every SIL integer and float kind survives the conversion of captured SIL to Textual and back:
   the parameters, the loaded values and the casts keep their signedness and width. *)

open! IStd
module F = Format

let sourcefile = SourceFile.invalid __FILE__

let int_kinds : Typ.ikind list =
  [ IChar
  ; ISChar
  ; IUChar
  ; IBool
  ; IInt
  ; IUInt
  ; IShort
  ; IUShort
  ; ILong
  ; IULong
  ; ILongLong
  ; IULongLong
  ; I128
  ; IU128 ]


let float_kinds : (string * Typ.fkind) list =
  [("float", FFloat); ("double", FDouble); ("long double", FLongDouble)]


let kinds =
  List.map int_kinds ~f:(fun k -> (Typ.ikind_to_string k, Typ.mk (Tint k)))
  @ List.map float_kinds ~f:(fun (name, k) -> (name, Typ.mk (Tfloat k)))


let formal_name name = "x_" ^ String.tr ~target:' ' ~replacement:'_' name

let pname = Procname.from_string_c_fun "kinds"

(* [kinds(x_char, x_signed_char, ...)] loads each parameter and stores it back cast to unsigned
   char (an integer) or to double (a float) *)
let make_cfg () =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  let formals = List.map kinds ~f:(fun (name, typ) -> (formal_name name, typ)) in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let instrs =
    List.concat_map formals ~f:(fun (name, typ) ->
        let id = Ident.create_fresh Ident.knormal in
        let lvar = Exp.Lvar (Pvar.mk (Mangled.from_string name) pname) in
        let cast_to = Typ.mk (if Typ.is_int typ then Tint IUChar else Tfloat FDouble) in
        [ Sil.Load {id; e= lvar; typ; loc= Location.dummy}
        ; Sil.Store {e1= lvar; typ; e2= Exp.Cast (cast_to, Var id); loc= Location.dummy} ] )
  in
  let node kind instrs = Procdesc.create_node pdesc Location.dummy kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  cfg


let to_textual cfg =
  TextualOfSil.to_string ~lang:C ~filename:"kinds.sil" (Tenv.create ()) cfg
  |> Option.value_exn ~message:"no textual"


let to_sil text =
  let textual_sourcefile = Textual.SourceFile.create "kinds.sil" in
  let result =
    let open IResult.Let_syntax in
    let* module_ =
      TextualParser.parse_string textual_sourcefile text
      |> Result.map_error ~f:(List.map ~f:(TextualParser.error_to_string textual_sourcefile))
    in
    let* module_ =
      TextualParser.TextualFile.verify textual_sourcefile module_
      |> Result.map_error ~f:(fun (_, errs) ->
          List.map errs ~f:(TextualParser.error_to_string textual_sourcefile) )
    in
    TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
    |> Result.map_error ~f:(fun (_, errs) ->
        List.map errs ~f:(TextualParser.error_to_string textual_sourcefile) )
  in
  match result with
  | Ok (({cfg} : TextualParser.TextualFile.sil), _) ->
      cfg
  | Error errs ->
      List.iter errs ~f:print_endline ;
      Stdlib.failwith "the Textual text was rejected"


let instrs_of pdesc =
  Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _node instr -> instr :: acc) |> List.rev


let%expect_test "every SIL kind round-trips through Textual" =
  let cfg = make_cfg () in
  let text = to_textual cfg in
  let cfg' = to_sil text in
  ignore ([%expect.output] : string) ;
  let pdesc = Procname.Hash.find cfg pname in
  let pdesc' = Procname.Hash.find cfg' pname in
  let formals = (Procdesc.get_attributes pdesc).formals in
  let formals' = (Procdesc.get_attributes pdesc').formals in
  List.iter2_exn formals formals' ~f:(fun (name, typ, _) (_, typ', _) ->
      if Typ.equal typ typ' then F.printf "%a: same@\n" Mangled.pp name
      else
        F.printf "%a: %a came back as %a@\n" Mangled.pp name (Typ.pp_full Pp.text) typ
          (Typ.pp_full Pp.text) typ' ) ;
  [%expect
    {|
    x_char: same
    x_signed_char: same
    x_unsigned_char: same
    x__Bool: same
    x_int: same
    x_unsigned_int: same
    x_short: same
    x_unsigned_short: same
    x_long: same
    x_unsigned_long: same
    x_long_long: same
    x_unsigned_long_long: same
    x___int128_t: same
    x___uint128_t: same
    x_float: same
    x_double: same
    x_long_double: same
    |}] ;
  (* the loads and the casts keep their kinds too *)
  let typs_of_instrs pdesc =
    List.filter_map (instrs_of pdesc) ~f:(function
      | Sil.Load {typ} ->
          Some (F.asprintf "load %a" (Typ.pp_full Pp.text) typ)
      | Sil.Store {e2= Cast (typ, _)} ->
          Some (F.asprintf "cast %a" (Typ.pp_full Pp.text) typ)
      | _ ->
          None )
  in
  let before = typs_of_instrs pdesc in
  let after = typs_of_instrs pdesc' in
  F.printf "instructions: %d before, %d after, same types: %b@\n" (List.length before)
    (List.length after)
    (List.equal String.equal before after) ;
  [%expect {| instructions: 34 before, 34 after, same types: true |}]


let%expect_test "the Textual text names each kind" =
  let text = to_textual (make_cfg ()) in
  String.split_lines text
  |> List.filter_map ~f:(fun line ->
      match String.substr_index line ~pattern:"kinds(" with
      | Some i when String.is_prefix line ~prefix:"define" ->
          Some ("define " ^ String.drop_prefix line i)
      | _ when String.is_substring line ~substring:"x_long_long" ->
          Some line
      | _ when String.is_substring line ~substring:"x_double" ->
          Some line
      | _ ->
          None )
  |> List.iter ~f:print_endline ;
  [%expect
    {|
    define kinds(x_char: int<char>, x_signed_char: int<signed char>, x_unsigned_char: int<unsigned char>, x__Bool: int<bool>, x_int: int, x_unsigned_int: int<unsigned int>, x_short: int<short>, x_unsigned_short: int<unsigned short>, x_long: int<long>, x_unsigned_long: int<unsigned long>, x_long_long: int<long long>, x_unsigned_long_long: int<unsigned long long>, x___int128_t: int<__int128>, x___uint128_t: int<unsigned __int128>, x_float: float, x_double: float<double>, x_long_double: float<long double>) : void {
          n10:int<long long> = load &x_long_long @?
          store &x_long_long <- __sil_cast(<int<unsigned char>>, n10):int<long long> @?
          n15:float<double> = load &x_double @?
          store &x_double <- __sil_cast(<float<double>>, n15):float<double> @?
    |}]
