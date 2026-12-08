(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C++ class template specialization without template arguments ([S<>] of a variadic template,
   which clang names [Template {mangled; args= []}]: CType_decl.get_record_typename) keeps its
   template information through Textual. Its Textual name has no arguments, so its declaration
   says it is one ([.template_args = "<>"]), with its mangled name ([.mangled]) when it has one. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "empty_template.sil"

let loc = Location.dummy

let cpp_class ?template name : Typ.Name.t =
  CppClass
    { name= QualifiedCppName.of_qual_string name
    ; template_spec_info= Option.value template ~default:Typ.NoTemplate
    ; is_union= false }


let empty_spec ?mangled name = cpp_class name ~template:(Template {mangled; args= []})

let add_proc cfg pname ~formals ~locals =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; locals=
        List.map locals ~f:(fun (name, typ) ->
            ProcAttributes.default_var_data (Pvar.mk (Mangled.from_string name) pname) typ )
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
  | CppClass {name; template_spec_info= NoTemplate} ->
      F.asprintf "%a (not a template)" QualifiedCppName.pp name
  | CppClass {name; template_spec_info= Template {mangled; args}} ->
      F.asprintf "%a (specialization, %d arguments, mangled %s)" QualifiedCppName.pp name
        (List.length args)
        (Option.value mangled ~default:"none")
  | name ->
      F.asprintf "%a (not a C++ class)" Typ.Name.pp name


let rec describe_typ (typ : Typ.t) =
  match typ.desc with
  | Tptr (typ, _) ->
      describe_typ typ ^ " *"
  | Tstruct name ->
      describe_name name
  | _ ->
      F.asprintf "%a" (Typ.pp_full Pp.text) typ


(* SIL -> Textual -> SIL: print the type declarations, then whether each class and procedure
   comes back under the same name, and the classes of the formals and locals read back *)
let round_trip ~classes cfg =
  let tenv = Tenv.create () in
  List.iter classes ~f:(fun name ->
      Tenv.mk_struct tenv ~source_file:sourcefile
        ~fields:[Struct.mk_field (Fieldname.make name "f") StdTyp.int]
        name
      |> ignore ) ;
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:sourcefile ~filename:"empty_template.sil" tenv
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
      List.iter classes ~f:(fun name ->
          printf "class %s: %s@\n" (describe_name name)
            (if Option.is_some (Tenv.lookup tenv' name) then "same class" else "LOST") ) ;
      Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc ->
          let pname = Procdesc.get_proc_name pdesc in
          printf "%a: %s@\n" Procname.pp_unique_id pname
            (if Option.is_some (Procname.Hash.find_opt cfg' pname) then "same procname" else "LOST") ) ;
      Cfg.fold_sorted cfg' ~init:() ~f:(fun () pdesc ->
          let attrs = Procdesc.get_attributes pdesc in
          printf "%a@\n" Procname.pp_unique_id attrs.proc_name ;
          ( match attrs.proc_name with
          | ObjC_Cpp {class_name} ->
              printf "  class %s@\n" (describe_name class_name)
          | _ ->
              () ) ;
          List.iter attrs.formals ~f:(fun (name, typ, _) ->
              printf "  formal %a: %s@\n" Mangled.pp name (describe_typ typ) ) ;
          List.iter attrs.locals ~f:(fun ({name; typ} : ProcAttributes.var_data) ->
              printf "  local %a: %s@\n" Mangled.pp name (describe_typ typ) ) )


let%expect_test "a specialization without arguments stays one, with its methods and variables" =
  let cfg = Cfg.create () in
  (* [template <typename... T> struct C0 { void m0(); }], specialized as [ns::C0<>] *)
  let c0 = empty_spec "ns::C0" ~mangled:"N2ns2C0IJEEE" in
  let m0 =
    Procname.ObjC_Cpp
      (Procname.ObjC_Cpp.make c0 "m0" (CPPMethod (Some "_ZN2ns2C0IJEE2m0Ev")) NoTemplate [])
  in
  add_proc cfg m0
    ~formals:[("this", Typ.mk_ptr (Typ.mk_struct c0))]
    ~locals:[("x", Typ.mk_struct c0)] ;
  (* a specialization without a mangled name, which the tenv does not have: the module declares it
     anyway, empty *)
  let d = empty_spec "ns::D" in
  (* controls: a class that is not a template, and a specialization with an argument *)
  let p = cpp_class "ns::P" in
  let x = cpp_class "X" ~template:(Template {mangled= Some "1XIiE"; args= [TType StdTyp.int]}) in
  add_proc cfg
    (Procname.from_string_c_fun "use")
    ~formals:[("d", Typ.mk_ptr (Typ.mk_struct d)); ("x", Typ.mk_ptr (Typ.mk_struct x))]
    ~locals:[("p", Typ.mk_struct p)] ;
  round_trip ~classes:[c0; p; x] cfg ;
  [%expect
    {|
    type X<int> = .mangled = "1XIiE" {f: int}
    type ns::C0 = .template_args = "<>" .mangled = "N2ns2C0IJEEE" {f: int}
    type ns::D = .template_args = "<>" {}
    type ns::P = {f: int}
    -- after the round trip
    class ns::C0 (specialization, 0 arguments, mangled N2ns2C0IJEEE): same class
    class ns::P (not a template): same class
    class X (specialization, 1 arguments, mangled 1XIiE): same class
    use: same procname
    class ns::C0<>::m0(_ZN2ns2C0IJEE2m0Ev): same procname
    use
      formal d: ns::D (specialization, 0 arguments, mangled none) *
      formal x: X (specialization, 1 arguments, mangled 1XIiE) *
      local p: ns::P (not a template)
    class ns::C0<>::m0(_ZN2ns2C0IJEE2m0Ev)
      class ns::C0 (specialization, 0 arguments, mangled N2ns2C0IJEEE)
      formal this: ns::C0 (specialization, 0 arguments, mangled N2ns2C0IJEEE) *
      local x: ns::C0 (specialization, 0 arguments, mangled N2ns2C0IJEEE)
    |}]
