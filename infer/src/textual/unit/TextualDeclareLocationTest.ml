(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* clang gives a procedure the file declares but does not define the location of its declaration,
   in a macro expansion or in another file (a header) as the case may be. Its [declare] is written
   with that location, as a definition is, and reads back with it. A callee the module has no
   procedure for has no location to write and reads back with none, as a Java native method does;
   a hand-written module keeps reading a declaration at the position of its name. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let file = SourceFile.create ~check_abs_path:false "f.c"

let header = SourceFile.create ~check_abs_path:false "f.h"

let macros = SourceFile.create ~check_abs_path:false "m.h"

let fn = Procname.from_string_c_fun

let pp_loc fmt ({file; line; col; macro_file_opt; macro_line} : Location.t) =
  F.fprintf fmt "%a:%d:%d%s" SourceFile.pp file line col
    ( match macro_file_opt with
    | Some macro_file ->
        F.asprintf " (macro %a:%d)" SourceFile.pp macro_file macro_line
    | None ->
        "" )


(* the declared procedures: one at a plain location, one in a macro expansion, one in a header *)
let declared =
  [ (fn "plain", {(Location.none file) with line= 7; col= 5})
  ; (fn "in_macro", {Location.file; line= 9; col= 3; macro_file_opt= Some macros; macro_line= 12})
  ; (fn "in_header", {(Location.none header) with line= 2; col= 1}) ]


(* [caller] calls the declared procedures and [unknown], which the module has no procedure for *)
let unknown = fn "unknown"

let sil_program () =
  let cfg = Cfg.create () in
  let caller_loc = {(Location.none file) with line= 20; col= 1} in
  let caller = fn "caller" in
  let pdesc =
    Cfg.create_proc_desc cfg
      {(ProcAttributes.default file caller) with is_defined= true; loc= caller_loc}
  in
  let call callee =
    Sil.Call
      ( (Ident.create_fresh Ident.knormal, StdTyp.void)
      , Exp.Const (Cfun callee)
      , []
      , caller_loc
      , CallFlags.default )
  in
  let node kind instrs = Procdesc.create_node pdesc caller_loc kind instrs in
  let start = node Start_node [] in
  let body =
    node (Stmt_node MethodBody) (List.map (List.map declared ~f:fst @ [unknown]) ~f:call)
  in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  List.iter declared ~f:(fun (pname, loc) ->
      Cfg.create_proc_desc cfg {(ProcAttributes.default file pname) with loc} |> ignore ) ;
  cfg


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let print_locations textual_file text pnames =
  match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok cfg ->
      List.iter pnames ~f:(fun pname ->
          match Procname.Hash.find_opt cfg pname with
          | Some pdesc ->
              printf "%a: %a@\n" Procname.pp pname pp_loc (Procdesc.get_attributes pdesc).loc
          | None ->
              printf "%a: no procedure@\n" Procname.pp pname )


let%expect_test "a declared procedure is written with clang's location and reads back with it" =
  let cfg = sil_program () in
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:file ~filename:"f.sil" (Tenv.create ()) cfg
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_prefix line ~prefix:"declare")
  |> List.iter ~f:print_endline ;
  print_locations (Textual.SourceFile.create "f.sil") text (List.map declared ~f:fst @ [unknown]) ;
  [%expect
    {|
    declare .source_file = "f.h" in_header() : void @[2:1]
    declare in_macro() : void @[9:3@0:12]
    declare plain() : void @[7:5]
    declare unknown() : void
    plain: f.c:7:5
    in_macro: f.c:9:3 (macro m.h:12)
    in_header: f.h:2:1
    unknown: f.c:-1:-1
    |}]


(* clang keeps a destructor the file declares but does not define, here an Objective-C [dealloc], as
   attributes only, without a procedure: the module declares it from them, with their location *)
let%expect_test "a bodiless destructor is written with clang's location and reads back with it" =
  let nsobject = Typ.Name.Objc.from_string "NSObject" in
  let dealloc = Procname.make_objc_dealloc nsobject in
  let self = (Mangled.from_string "self", Typ.mk_ptr (Typ.mk_struct nsobject), Annot.Item.empty) in
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv ~source_file:file ~methods:[Struct.mk_tenv_method dealloc] nsobject |> ignore ;
  TextualOfSil.record_bodiless_method
    { (ProcAttributes.default file dealloc) with
      formals= [self]
    ; clang_method_kind= OBJC_INSTANCE
    ; loc= {(Location.none file) with line= 7; col= 1} } ;
  (* [user] names the class, which the module so declares *)
  let cfg = Cfg.create () in
  let user_loc = {(Location.none file) with line= 20; col= 1} in
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default file (fn "user")) with
        is_defined= true
      ; formals= [(Mangled.from_string "o", snd3 self, Annot.Item.empty)]
      ; loc= user_loc }
  in
  let start = Procdesc.create_node pdesc user_loc Start_node [] in
  let exit = Procdesc.create_node pdesc user_loc Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[exit] ~exn:[] ;
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:file ~filename:"f.sil" tenv cfg
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_prefix line ~prefix:"declare")
  |> List.iter ~f:print_endline ;
  print_locations (Textual.SourceFile.create "f.sil") text [dealloc] ;
  [%expect
    {|
    declare .plain_name = "dealloc" NSObject.`dealloc[instance]`(self: *NSObject) : void @[7:1]
    NSObject.dealloc: f.c:7:1
    |}]


(* clang may record a constructor as a bodiless member and then instantiate it: the module defines it,
   and declares it again only to keep the order of its class's members (here [f], which the class
   lists after it, is declared first). That declaration is its definition's, with the definition's
   location and file, which the bodiless member does not add a second time. *)
let%expect_test "a defined constructor declared again for its class's order names its file once" =
  let cls =
    Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:false (QualifiedCppName.of_qual_string "A")
  in
  let meth name kind = Procname.ObjC_Cpp (Procname.ObjC_Cpp.make cls name kind Typ.NoTemplate []) in
  let ctor = meth "A" (CPPConstructor (Some "1")) in
  let f = meth "f" (CPPMethod (Some "2")) in
  let this = (Mangled.from_string "this", Typ.mk_ptr (Typ.mk_struct cls), Annot.Item.empty) in
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv ~source_file:header
    ~methods:[Struct.mk_tenv_method ctor; Struct.mk_tenv_method f]
    cls
  |> ignore ;
  let ctor_loc = {(Location.none header) with line= 3; col= 3} in
  TextualOfSil.record_bodiless_method
    {(ProcAttributes.default header ctor) with formals= [this]; loc= ctor_loc} ;
  let cfg = Cfg.create () in
  let pdesc =
    Cfg.create_proc_desc cfg
      {(ProcAttributes.default file ctor) with is_defined= true; formals= [this]; loc= ctor_loc}
  in
  let start = Procdesc.create_node pdesc ctor_loc Start_node [] in
  let exit = Procdesc.create_node pdesc ctor_loc Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[exit] ~exn:[] ;
  Cfg.create_proc_desc cfg
    { (ProcAttributes.default file f) with
      formals= [this]
    ; loc= {(Location.none header) with line= 4; col= 3} }
  |> ignore ;
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:file ~filename:"f.sil" tenv cfg
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_prefix line ~prefix:"declare")
  |> List.iter ~f:print_endline ;
  print_locations (Textual.SourceFile.create "f.sil") text [ctor; f] ;
  [%expect
    {|
    declare .source_file = "f.h" .plain_name = "A" A.`A{1}`(*A) : void @[3:3]
    declare .source_file = "f.h" .plain_name = "f" A.`f(2)`(this: *A) : void @[4:3]
    A::A: f.h:3:3
    A::f: f.h:4:3
    |}]


let%expect_test "a hand-written declaration reads at the position of its name" =
  let text =
    {|
       .source_language = "C"

       declare f(int) : void

       define g() : void {
         #entry:
           n0 = f(1)
           ret null
       }
    |}
  in
  print_locations (Textual.SourceFile.create "hand.sil") text [fn "f"] ;
  [%expect {| f: hand.sil:4:15 |}]
