(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* RacerD and starvation read two facts of a procedure that are not part of its type: whether a
   Java method is [synchronized] (its body holds the lock of its receiver), and its access (they do
   not report on a private method, and look for the callers of a protected C++ method). They are
   written as [.synchronized] and [.access = "private"] on the procedure and read back. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let loc = Location.none sourcefile

let class_c = Typ.Name.Java.from_string "C"

let this_typ = Typ.mk_ptr (Typ.mk_struct class_c)

let java name =
  Procname.make_java ~class_name:class_c ~return_type:(Some StdTyp.void) ~method_name:name
    ~parameters:[] ~kind:Non_Static


(* name, access, synchronized *)
let methods =
  [ ("defaultAccess", ProcAttributes.Default, false)
  ; ("publicMethod", ProcAttributes.Public, false)
  ; ("privateMethod", ProcAttributes.Private, false)
  ; ("protectedMethod", ProcAttributes.Protected, false)
  ; ("syncPublic", ProcAttributes.Public, true)
  ; ("syncPrivate", ProcAttributes.Private, true) ]


let add_proc cfg (name, access, is_java_synchronized_method) =
  let pname = java name in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; loc
    ; access
    ; is_java_synchronized_method
    ; formals= [(Mangled.from_string "this", this_typ, Annot.Item.empty)]
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind = Procdesc.create_node pdesc loc kind [] in
  let start = node Start_node in
  let exit = node Exit_node in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[exit] ~exn:[]


let pp_access fmt (access : ProcAttributes.access) =
  F.pp_print_string fmt
    ( match access with
    | Default ->
        "default"
    | Public ->
        "public"
    | Private ->
        "private"
    | Protected ->
        "protected" )


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let%expect_test "the access and the synchronized flag of Java methods are written and read back" =
  let cfg = Cfg.create () in
  List.iter methods ~f:(add_proc cfg) ;
  let text =
    TextualOfSil.to_string ~lang:Java ~filename:"C.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"define")
  |> List.iter ~f:print_endline ;
  let textual_file = Textual.SourceFile.create "C.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      List.iter methods ~f:(fun (name, access, sync) ->
          match Procname.Hash.find_opt back (java name) with
          | None ->
              printf "%s: not read back@\n" name
          | Some pdesc ->
              let attrs = Procdesc.get_attributes pdesc in
              printf "%s: %a%s%s@\n" name pp_access attrs.access
                (if attrs.is_java_synchronized_method then " synchronized" else "")
                ( if
                    ProcAttributes.equal_access access attrs.access
                    && Bool.equal sync attrs.is_java_synchronized_method
                  then ""
                  else " (differs from the capture)" ) ) ) ;
  [%expect
    {|
    define .synchronized .access = "public" C.syncPublic(this: *C) : void {
    define .synchronized .access = "private" C.syncPrivate(this: *C) : void {
    define .access = "public" C.publicMethod(this: *C) : void {
    define .access = "protected" C.protectedMethod(this: *C) : void {
    define .access = "private" C.privateMethod(this: *C) : void {
    define C.defaultAccess(this: *C) : void {
    defaultAccess: default
    publicMethod: public
    privateMethod: private
    protectedMethod: protected
    syncPublic: public synchronized
    syncPrivate: private synchronized
    |}]


let%expect_test "a procedure without the attributes has the default access and is not synchronized"
    =
  let textual_file = Textual.SourceFile.create "D.sil" in
  ( match
      capture textual_file
        {|
.source_language = "java"

type D = {}

define D.m(this: *D) : void {
  #b0:
      ret null
}
|}
    with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      Cfg.iter_sorted back ~f:(fun pdesc ->
          let attrs = Procdesc.get_attributes pdesc in
          printf "%a: %a%s@\n" Procname.pp (Procdesc.get_proc_name pdesc) pp_access attrs.access
            (if attrs.is_java_synchronized_method then " synchronized" else "") ) ) ;
  [%expect {| void D.m(): default |}]


(* class A { public: int pub(); protected: int prot(); private: int priv(); }; *)
let class_a =
  Typ.CppClass
    {name= QualifiedCppName.of_list ["A"]; template_spec_info= NoTemplate; is_union= false}


let cpp_method name mangled =
  Procname.ObjC_Cpp (Procname.ObjC_Cpp.make class_a name (CPPMethod (Some mangled)) NoTemplate [])


let cpp_methods =
  [ (cpp_method "pub" "_ZN1A3pubEv", ProcAttributes.Public)
  ; (cpp_method "prot" "_ZN1A4protEv", ProcAttributes.Protected)
  ; (cpp_method "priv" "_ZN1A4privEv", ProcAttributes.Private) ]


let%expect_test "the access of C++ methods is written and read back" =
  let cfg = Cfg.create () in
  let cpp_sourcefile = SourceFile.create ~check_abs_path:false "A.cpp" in
  let cpp_loc = Location.none cpp_sourcefile in
  List.iter cpp_methods ~f:(fun (pname, access) ->
      let attrs =
        { (ProcAttributes.default cpp_sourcefile pname) with
          is_defined= true
        ; loc= cpp_loc
        ; access
        ; clang_method_kind= CPP_INSTANCE
        ; formals=
            [(Mangled.from_string "this", Typ.mk_ptr (Typ.mk_struct class_a), Annot.Item.empty)]
        ; ret_type= StdTyp.void }
      in
      let pdesc = Cfg.create_proc_desc cfg attrs in
      let node kind = Procdesc.create_node pdesc cpp_loc kind [] in
      let start = node Start_node in
      let exit = node Exit_node in
      Procdesc.set_start_node pdesc start ;
      Procdesc.set_exit_node pdesc exit ;
      Procdesc.node_set_succs pdesc start ~normal:[exit] ~exn:[] ) ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"A.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"define")
  |> List.iter ~f:print_endline ;
  let textual_file = Textual.SourceFile.create "A.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      List.iter cpp_methods ~f:(fun (pname, access) ->
          match Procname.Hash.find_opt back pname with
          | None ->
              printf "%a: not read back@\n" Procname.pp pname
          | Some pdesc ->
              let read = (Procdesc.get_attributes pdesc).access in
              printf "%a: %a%s@\n" Procname.pp pname pp_access read
                ( if ProcAttributes.equal_access access read then ""
                  else " (differs from the capture)" ) ) ) ;
  [%expect
    {|
    define .plain_name = "prot" .access = "protected" A.`prot(_ZN1A4protEv)`(this: *A) : void {
    define .plain_name = "priv" .access = "private" A.`priv(_ZN1A4privEv)`(this: *A) : void {
    define .plain_name = "pub" .access = "public" A.`pub(_ZN1A3pubEv)`(this: *A) : void {
    A::pub: public
    A::prot: protected
    A::priv: private
    |}]
