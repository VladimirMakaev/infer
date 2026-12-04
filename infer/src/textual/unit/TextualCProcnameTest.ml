(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C or C++ procedure keeps its identity through Textual: its class and kind, and the mangled part
   of its name, which tells overloads apart and the static functions and [main]s of different
   files. The Textual name is the procedure's unique id and [.plain_name] its source name. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "procnames.sil"

let loc = Location.dummy

let next_ident = ref 0

let fresh () =
  let id = Ident.create Ident.knormal !next_ident in
  incr next_ident ;
  id


let new_cfg () =
  next_ident := 0 ;
  Cfg.create ()


let add_proc ?(locals = []) cfg pname ~formals ~ret_type instrs =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; locals=
        List.map locals ~f:(fun (name, typ) ->
            { ProcAttributes.name= Mangled.from_string name
            ; typ
            ; modify_in_block= false
            ; is_constexpr= false
            ; is_declared_unused= false
            ; is_empty_pod_reference_only= false
            ; is_structured_binding= false
            ; has_cleanup_attribute= false
            ; tmp_id= None } )
    ; ret_type }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let store e1 e2 typ = Sil.Store {e1; typ; e2; loc}

let ret_store pname e typ = store (Exp.Lvar (Pvar.get_ret_pvar pname)) e typ

let call pname callee args =
  let ret = fresh () in
  [ Sil.Call ((ret, StdTyp.int), Exp.Const (Cfun callee), args, loc, CallFlags.default)
  ; ret_store pname (Exp.Var ret) StdTyp.int ]


let to_textual ~filename cfg =
  Ident.NameGenerator.reset () ;
  TextualOfSil.to_string ~lang:C ~filename (Tenv.create ()) cfg |> Option.value_exn


let pp_errors errors =
  List.iter errors ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)


let text_to_sil text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let procnames cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc -> Procdesc.get_proc_name pdesc :: acc) |> List.rev


(* print the [define] lines, then each native procname with what the round trip gives *)
let round_trip ?(filename = "procnames.sil") cfg =
  let text = to_textual ~filename cfg in
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"define ")
  |> List.iter ~f:(fun line ->
      print_endline
        (String.substr_replace_first line
           ~pattern:".source_file = \"DUMMY from src/base/Location.ml\" " ~with_:"" ) ) ;
  print_endline "-- after the round trip" ;
  match text_to_sil text with
  | Error errs ->
      pp_errors errs ;
      None
  | Ok cfg' ->
      let after = procnames cfg' in
      List.iter (procnames cfg) ~f:(fun pname ->
          if List.mem after pname ~equal:Procname.equal then
            printf "%a: same procname@\n" Procname.pp_unique_id pname
          else printf "%a: LOST@\n" Procname.pp_unique_id pname ) ;
      List.iter after ~f:(fun pname ->
          if not (List.mem (procnames cfg) pname ~equal:Procname.equal) then
            printf "new: %a@\n" Procname.pp_unique_id pname ) ;
      Some cfg'


let class_a =
  Typ.CppClass
    {name= QualifiedCppName.of_list ["A"]; template_spec_info= NoTemplate; is_union= false}


let ptr_a = Typ.mk_ptr (Typ.mk_struct class_a)

let this_a = ("this", ptr_a)

let%expect_test
    "C++ overloads, constructors and destructors keep their class, kind and mangled name" =
  let cfg = new_cfg () in
  (* a procname's parameters: its formals but [this], each the class of a pointer to a class or
     [None] *)
  let method_ ?(formals = [this_a]) ~parameters ~kind name =
    let pname =
      Procname.ObjC_Cpp (Procname.ObjC_Cpp.make class_a name kind NoTemplate parameters)
    in
    add_proc cfg pname ~formals ~ret_type:StdTyp.int [ret_store pname Exp.one StdTyp.int]
  in
  method_ "over"
    ~formals:[this_a; ("x", StdTyp.int)]
    ~parameters:[None] ~kind:(CPPMethod (Some "_ZN1A4overEi")) ;
  method_ "over"
    ~formals:[this_a; ("p", ptr_a)]
    ~parameters:[Some class_a] ~kind:(CPPMethod (Some "_ZN1A4overEPS_")) ;
  (* a static method whose first formal is a pointer to its class: not a [this] *)
  method_ "make"
    ~formals:[("p", ptr_a)]
    ~parameters:[Some class_a] ~kind:(CPPMethod (Some "_ZN1A4makeEPS_")) ;
  method_ "A" ~parameters:[] ~kind:(CPPConstructor (Some "_ZN1AC1Ev")) ;
  method_ "~A" ~parameters:[] ~kind:(CPPDestructor (Some "_ZN1AD1Ev")) ;
  method_ "__infer_inner_destructor_~A" ~parameters:[] ~kind:(CPPDestructor (Some "_ZN1AD1Ev")) ;
  method_ "operator~" ~parameters:[] ~kind:(CPPMethod (Some "_ZN1AcoEv")) ;
  ( match round_trip cfg with
  | Some cfg' ->
      (* the static method has no [this] *)
      print_endline "-- method kinds" ;
      Cfg.fold_sorted cfg' ~init:() ~f:(fun () pdesc ->
          printf "%s: %s@\n"
            (Procname.get_method (Procdesc.get_proc_name pdesc))
            (ClangMethodKind.to_string (Procdesc.get_attributes pdesc).clang_method_kind) )
  | None ->
      () ) ;
  [%expect
    {|
    define .plain_name = "~A" A.`~A(_ZN1AD1Ev)`(this: *A) : int {
    define .plain_name = "__infer_inner_destructor_~A" A.`__infer_inner_destructor_~A(_ZN1AD1Ev)`(this: *A) : int {
    define .plain_name = "A" A.`A{_ZN1AC1Ev}`(this: *A) : int {
    define .plain_name = "operator~" A.`operator~(_ZN1AcoEv)`(this: *A) : int {
    define .plain_name = "over" A.`over(_ZN1A4overEi)`(this: *A, x: int) : int {
    define .plain_name = "over" A.`over(class A)(_ZN1A4overEPS_)`(this: *A, p: *A) : int {
    define .plain_name = "make" A.`make(class A)(_ZN1A4makeEPS_)`(p: *A) : int {
    -- after the round trip
    class A::make(class A)(_ZN1A4makeEPS_): same procname
    class A::over(class A)(_ZN1A4overEPS_): same procname
    class A::over(_ZN1A4overEi): same procname
    class A::operator~(_ZN1AcoEv): same procname
    class A::A{_ZN1AC1Ev}: same procname
    class A::__infer_inner_destructor_~A(_ZN1AD1Ev): same procname
    class A::~A(_ZN1AD1Ev): same procname
    -- method kinds
    make: CPP_CLASS
    over: CPP_INSTANCE
    over: CPP_INSTANCE
    operator~: CPP_INSTANCE
    A: CPP_INSTANCE
    __infer_inner_destructor_~A: CPP_INSTANCE
    ~A: CPP_INSTANCE
    |}]


(* clang names a static function, and [main], with the CRC of its file *)
let c_fun_in_file name crc =
  Procname.C (Procname.C.c (QualifiedCppName.of_list [name]) ~mangled:crc NoTemplate)


let%expect_test "a static C function keeps its file in its name" =
  let cfg = new_cfg () in
  let helper = c_fun_in_file "helper" "17481639949383509282" in
  let user = Procname.from_string_c_fun "user" in
  add_proc cfg helper ~formals:[] ~ret_type:StdTyp.int [ret_store helper Exp.one StdTyp.int] ;
  add_proc cfg user ~formals:[] ~ret_type:StdTyp.int (call user helper []) ;
  round_trip cfg |> ignore ;
  [%expect
    {|
    define user() : int {
    define .plain_name = "helper" `helper{17481639949383509282}`() : int {
    -- after the round trip
    helper{17481639949383509282}: same procname
    user: same procname
    |}]


let%expect_test "the mains of two programs keep their files in their names" =
  (* each program of a build defines its own [main], with the same static helper: read back, they
     must stay apart, as in the native capture *)
  let program file crc =
    let cfg = new_cfg () in
    let main = c_fun_in_file "main" crc and helper = c_fun_in_file "helper" crc in
    add_proc cfg helper ~formals:[] ~ret_type:StdTyp.int [ret_store helper Exp.one StdTyp.int] ;
    add_proc cfg main ~formals:[] ~ret_type:StdTyp.int (call main helper []) ;
    printf "-- %s@\n" file ;
    round_trip ~filename:file cfg |> ignore
  in
  program "one.sil" "0c7a07f588a1df40ca5d9dc7633e77a4" ;
  program "two.sil" "5b1f1c8a3d0e9f7a6c2b4d8e0f1a3c5e" ;
  [%expect
    {|
    -- one.sil
    define .plain_name = "main" `main{0c7a07f588a1df40ca5d9dc7633e77a4}`() : int {
    define .plain_name = "helper" `helper{0c7a07f588a1df40ca5d9dc7633e77a4}`() : int {
    -- after the round trip
    helper{0c7a07f588a1df40ca5d9dc7633e77a4}: same procname
    main{0c7a07f588a1df40ca5d9dc7633e77a4}: same procname
    -- two.sil
    define .plain_name = "main" `main{5b1f1c8a3d0e9f7a6c2b4d8e0f1a3c5e}`() : int {
    define .plain_name = "helper" `helper{5b1f1c8a3d0e9f7a6c2b4d8e0f1a3c5e}`() : int {
    -- after the round trip
    helper{5b1f1c8a3d0e9f7a6c2b4d8e0f1a3c5e}: same procname
    main{5b1f1c8a3d0e9f7a6c2b4d8e0f1a3c5e}: same procname
    |}]


(* the types of [cfg]'s procedures after the round trip: the tenv's names and each procedure's
   formals *)
let round_trip_types cfg =
  let text = to_textual ~filename:"types.sil" cfg in
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string textual_sourcefile text in
    let* module_ =
      TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
    in
    TextualParser.TextualFile.textual_to_sil textual_sourcefile module_ |> Result.map_error ~f:snd
  with
  | Error errs ->
      pp_errors errs
  | Ok (({cfg; tenv} : TextualParser.TextualFile.sil), _) ->
      Tenv.fold tenv ~init:[] ~f:(fun name _ acc -> name :: acc)
      |> List.sort ~compare:Typ.Name.compare
      |> List.iter ~f:(fun name -> printf "type %a@\n" Typ.Name.pp name) ;
      Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc ->
          let pp_formal fmt (_, (typ : Typ.t), _) =
            match typ.desc with
            | Tptr ({desc= Tstruct name}, _) ->
                F.fprintf fmt "%a*" Typ.Name.pp name
            | _ ->
                Typ.pp_full Pp.text fmt typ
          in
          printf "%a(%a)@\n" Procname.pp (Procdesc.get_proc_name pdesc) (Pp.comma_seq pp_formal)
            (Procdesc.get_attributes pdesc).formals )


let class_s =
  Typ.CppClass
    {name= QualifiedCppName.of_list ["S"]; template_spec_info= NoTemplate; is_union= false}


let%expect_test "the structs of a C++ translation unit are C++ classes" =
  (* clang names every record of a C++ file a C++ class, also one without methods ([S]); the method
     of [A] makes the module a C++ one *)
  let cfg = new_cfg () in
  let get =
    Procname.ObjC_Cpp
      (Procname.ObjC_Cpp.make class_a "get" (CPPMethod (Some "_ZN1A3getEP1S")) NoTemplate
         [Some class_s] )
  in
  add_proc cfg get
    ~formals:[this_a; ("s", Typ.mk_ptr (Typ.mk_struct class_s))]
    ~ret_type:StdTyp.int
    [ret_store get Exp.one StdTyp.int] ;
  round_trip_types cfg ;
  [%expect {|
    type class A
    type class S
    A::get(class A*,class S*)
    |}]


let%expect_test "the structs of a C translation unit stay C structs" =
  let cfg = new_cfg () in
  let struct_s = Typ.CStruct (QualifiedCppName.of_list ["S"]) in
  let f = Procname.from_string_c_fun "f" in
  add_proc cfg f
    ~formals:[("s", Typ.mk_ptr (Typ.mk_struct struct_s))]
    ~ret_type:StdTyp.int
    [ret_store f Exp.one StdTyp.int] ;
  round_trip_types cfg ;
  [%expect {|
    type struct S
    f(struct S*)
    |}]
