(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Java and clang frontends list the fields a class inherits with its own fields, each with the
   class that declares it: a Java class whose field hides an inherited one, or a C++ class with two
   bases that each have a field of the same name, lists two fields of the same name. Textual writes
   an inherited field with its class, [Base.f: int], so both survive the round trip, and reads an
   access [n0.Sub.f] as the field [Sub] declares itself. *)

open! IStd
module F = Format

let pp_field fmt fieldname =
  F.fprintf fmt "%a.%s" Typ.Name.pp
    (Fieldname.get_class_name fieldname)
    (Fieldname.get_field_name fieldname)


let print_struct_fields tenv =
  Tenv.fold tenv ~init:[] ~f:(fun name (str : Struct.t) acc ->
      if str.dummy then acc else (name, str) :: acc )
  |> List.sort ~compare:(fun (n1, _) (n2, _) -> Typ.Name.compare n1 n2)
  |> List.iter ~f:(fun (name, (str : Struct.t)) ->
      F.printf "%a fields: %a@\n" Typ.Name.pp name (Pp.seq ~sep:", " pp_field)
        (List.map str.fields ~f:(fun (field : Struct.field) -> field.name)) )


let print_field_loads cfg =
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Load {e= Lfield (_, fieldname, _)} ->
              F.printf "%a loads %a@\n" Procname.pp (Procdesc.get_proc_name pdesc) pp_field
                fieldname
          | _ ->
              () )
        pdesc )


let read_back ?(print_structs = false) text =
  let sourcefile = Textual.SourceFile.create "fields.sil" in
  match
    let open IResult.Let_syntax in
    let* (module_ : Textual.Module.t) = TextualParser.parse_string sourcefile text in
    if print_structs then
      List.iter module_.decls ~f:(function
        | Textual.Module.Struct struct_ ->
            F.printf "%a@\n" Textual.Struct.pp struct_
        | _ ->
            () ) ;
    let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
    TextualParser.TextualFile.textual_to_sil sourcefile module_ |> Result.map_error ~f:snd
  with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) )
  | Ok ({tenv; cfg}, _) ->
      print_struct_fields tenv ;
      print_field_loads cfg


let%expect_test "a Java field that hides an inherited one" =
  read_back ~print_structs:true
    {|
.source_language = "java"

type SuperFld = {f: int; g: int}

type SubFld extends SuperFld = {SuperFld.f: int; f: int; SuperFld.g: int}

define SubFld.get(this: *SubFld) : int {
  #b0:
      n0:*SubFld = load &this
      n1:int = load n0.SubFld.f
      n2:int = load n0.SuperFld.f
      n3:int = load n0.SubFld.g
      ret n1
}
|} ;
  [%expect
    {|
    SuperFld = {f: int; g: int}
    SubFld extends SuperFld = {SuperFld.f: int; f: int; SuperFld.g: int}
    class SubFld fields: class SubFld.f, class SuperFld.f, class SuperFld.g
    class SuperFld fields: class SuperFld.f, class SuperFld.g
    int SubFld.get() loads class SubFld.f
    int SubFld.get() loads class SuperFld.f
    int SubFld.get() loads class SuperFld.g
    |}]


let%expect_test "a field declared twice by the same class is still an error" =
  read_back
    {|
.source_language = "java"

type SuperFld = {f: int}

type SubFld extends SuperFld = {f: int; f: int}

type Other extends SuperFld = {SuperFld.f: int; SuperFld.f: int}
|} ;
  [%expect
    {|
    SIL: Consistency Error: field SuperFld.f is declared twice in type Other in fields.sil at line 8, column 57
    SIL: Consistency Error: field f is declared twice in type SubFld in fields.sil at line 6, column 40
    |}]


(* A C++ class with two bases that each have a field [x], as the class of an overloaded set of
   lambdas inherits each lambda's captured field, read through each base. (A struct declared only
   from the type of a local is in TextualStructSourceFileTest.) *)
let%expect_test "a C++ struct with two bases with a field of the same name" =
  let file = SourceFile.create ~check_abs_path:false "fields.cpp" in
  let tenv = Tenv.create () in
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "use" in
  let class_name name =
    Typ.Name.Cpp.from_qual_name NoTemplate ~is_union:false (QualifiedCppName.of_qual_string name)
  in
  let a = class_name "A" and b = class_name "B" and both = class_name "Both" in
  let field cls = Fieldname.make cls "x" in
  let mk_class ?(supers = []) name fields =
    Tenv.mk_struct tenv ~supers
      ~fields:(List.map fields ~f:(fun f -> Struct.mk_field f StdTyp.int))
      ~source_file:file name
    |> ignore
  in
  mk_class a [field a] ;
  mk_class b [field b] ;
  mk_class ~supers:[a; b] both [field a; field b] ;
  let local = Mangled.from_string "o" in
  let load cls =
    Sil.Load
      { id= Ident.create_fresh Ident.knormal
      ; e=
          Exp.Lfield
            ( {exp= Exp.Lvar (Pvar.mk local pname); is_implicit= false}
            , field cls
            , Typ.mk_struct both )
      ; typ= StdTyp.int
      ; loc= Location.none file }
  in
  let attrs =
    { (ProcAttributes.default file pname) with
      is_defined= true
    ; ret_type= StdTyp.void
    ; loc= Location.none file
    ; locals=
        [ { ProcAttributes.name= local
          ; typ= Typ.mk_struct both
          ; modify_in_block= false
          ; is_constexpr= false
          ; is_declared_unused= false
          ; is_empty_pod_reference_only= false
          ; is_structured_binding= false
          ; has_cleanup_attribute= false
          ; tmp_id= None } ] }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc (Location.none file) kind instrs in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let body = node (Stmt_node MethodBody) [load a; load b] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:file ~filename:"fields.sil" tenv cfg
    |> Option.value_exn
  in
  String.split_lines text
  |> List.iter ~f:(fun line ->
      if String.is_prefix line ~prefix:"type Both" then F.printf "%s@\n" line ) ;
  read_back text ;
  [%expect
    {|
    type Both extends A, B = {A.x: int; B.x: int}
    struct A fields: struct A.x
    struct B fields: struct B.x
    struct Both fields: struct A.x, struct B.x
    use loads struct A.x
    use loads struct B.x
    |}]
