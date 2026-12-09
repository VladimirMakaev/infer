(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The specialization of a C++ union template ([U<int>], or [U<>] of a variadic one) stays a union
   through Textual. Clang names it a [CppClass] with [is_union] (CType_decl.get_record_typename),
   while a plain C++ union is a [CUnion]. A specialization's Textual name does not say it is a union,
   so its declaration does, as a C union's does ([.kind = "union"]). *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "union_template.sil"

let loc = Location.dummy

let cpp_class ?(is_union = false) ?template name : Typ.Name.t =
  CppClass
    { name= QualifiedCppName.of_qual_string name
    ; template_spec_info= Option.value template ~default:Typ.NoTemplate
    ; is_union }


let add_proc cfg pname ~formals =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind = Procdesc.create_node pdesc loc kind [] in
  let start = node Start_node in
  let exit = node Exit_node in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[exit] ~exn:[]


let describe_name (name : Typ.Name.t) =
  match name with
  | CppClass {name; template_spec_info; is_union} ->
      F.asprintf "%a (%s, %s)" QualifiedCppName.pp name
        ( match template_spec_info with
        | NoTemplate ->
            "not a template"
        | Template {args} ->
            F.sprintf "specialization, %d arguments" (List.length args) )
        (if is_union then "union" else "not a union")
  | CUnion name ->
      F.asprintf "%a (C union)" QualifiedCppName.pp name
  | name ->
      F.asprintf "%a (other)" Typ.Name.pp name


let rec describe_typ (typ : Typ.t) =
  match typ.desc with
  | Tptr (typ, _) ->
      describe_typ typ ^ " *"
  | Tstruct name ->
      describe_name name
  | _ ->
      F.asprintf "%a" (Typ.pp_full Pp.text) typ


(* SIL -> Textual -> SIL: print the type declarations, then the types of the formals read back and
   the type environment's names read back *)
let round_trip ~classes cfg =
  let tenv = Tenv.create () in
  List.iter classes ~f:(fun name ->
      Tenv.mk_struct tenv ~source_file:sourcefile
        ~fields:[Struct.mk_field (Fieldname.make name "f") StdTyp.int]
        name
      |> ignore ) ;
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:sourcefile ~filename:"union_template.sil" tenv
      cfg
    |> Option.value_exn
  in
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"type ")
  |> List.iter ~f:(fun line ->
      print_endline
        (String.substr_replace_all line
           ~pattern:".source_file = \"DUMMY from src/base/Location.ml\" " ~with_:"" ) ) ;
  print_endline "-- after the round trip" ;
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string textual_sourcefile text in
    let* module_ =
      TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
    in
    TextualParser.TextualFile.textual_to_sil textual_sourcefile module_ |> Result.map_error ~f:snd
  with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)
  | Ok (({cfg= cfg'; tenv= tenv'} : TextualParser.TextualFile.sil), _) ->
      Cfg.fold_sorted cfg' ~init:() ~f:(fun () pdesc ->
          let attrs = Procdesc.get_attributes pdesc in
          List.iter attrs.formals ~f:(fun (name, typ, _) ->
              printf "formal %a: %s@\n" Mangled.pp name (describe_typ typ) ) ) ;
      Tenv.fold tenv' ~init:[] ~f:(fun name _ acc -> describe_name name :: acc)
      |> List.sort ~compare:String.compare
      |> List.iter ~f:(printf "tenv %s@\n")


let%expect_test "a union template specialization stays a union, with or without arguments" =
  let cfg = Cfg.create () in
  let spec ?mangled args = Typ.Template {mangled; args} in
  (* [template <typename T> union U { T f; }], specialized as [U<int>] *)
  let u =
    cpp_class "ns::U" ~is_union:true ~template:(spec ~mangled:"N2ns1UIiEE" [TType StdTyp.int])
  in
  (* [template <typename... T> union E { int f; }], specialized as [E<>] *)
  let e = cpp_class "ns::E" ~is_union:true ~template:(spec []) in
  (* a union specialization the tenv does not have: the module declares it anyway, empty *)
  let v = cpp_class "ns::V" ~is_union:true ~template:(spec [TInt Int64.one]) in
  (* controls: a struct specialization, and a plain C++ union *)
  let s = cpp_class "ns::S" ~template:(spec ~mangled:"N2ns1SIiEE" [TType StdTyp.int]) in
  let c : Typ.Name.t = CUnion (QualifiedCppName.of_qual_string "ns::C") in
  add_proc cfg
    (Procname.from_string_c_fun "use")
    ~formals:
      (List.map
         [("u", u); ("e", e); ("v", v); ("s", s); ("c", c)]
         ~f:(fun (n, name) -> (n, Typ.mk_ptr (Typ.mk_struct name))) ) ;
  round_trip ~classes:[u; e; s; c] cfg ;
  [%expect
    {|
    type ns::C = .kind = "union" {f: int}
    type ns::E = .template_args = "<>" .kind = "union" {f: int}
    type ns::S<int> = .mangled = "N2ns1SIiEE" {f: int}
    type ns::U<int> = .mangled = "N2ns1UIiEE" .kind = "union" {f: int}
    type ns::V<1> = .kind = "union" {}
    -- after the round trip
    formal u: ns::U (specialization, 1 arguments, union) *
    formal e: ns::E (specialization, 0 arguments, union) *
    formal v: ns::V (specialization, 1 arguments, union) *
    formal s: ns::S (specialization, 1 arguments, not a union) *
    formal c: ns::C (C union) *
    tenv ns::C (C union)
    tenv ns::E (specialization, 0 arguments, union)
    tenv ns::S (specialization, 1 arguments, not a union)
    tenv ns::U (specialization, 1 arguments, union)
    tenv ns::V (specialization, 1 arguments, union)
    |}]
