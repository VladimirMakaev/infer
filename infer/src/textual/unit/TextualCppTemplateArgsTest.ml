(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C++ class template specialization keeps its template arguments through Textual, written as
   the arguments of its type name ([X<int, 3>]) with its mangled name on its declaration
   ([.mangled]), and a function or method template keeps its own ([.template_args]). *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "templates.sil"

let loc = Location.dummy

let add_proc ?(instrs = []) cfg pname ~formals =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type= StdTyp.int }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body =
    node (Stmt_node MethodBody)
      ( instrs
      @ [Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar pname); typ= StdTyp.int; e2= Exp.one; loc}] )
  in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let cpp_class ?(args = []) ?mangled name : Typ.Name.t =
  CppClass
    { name= QualifiedCppName.of_qual_string name
    ; template_spec_info= (if List.is_empty args then NoTemplate else Template {mangled; args})
    ; is_union= false }


(* every class [classes] names is declared in the tenv, with an [int f] field *)
let tenv_of classes =
  let tenv = Tenv.create () in
  List.iter classes ~f:(fun name ->
      Tenv.mk_struct tenv ~source_file:sourcefile
        ~fields:[Struct.mk_field (Fieldname.make name "f") StdTyp.int]
        name
      |> ignore ) ;
  tenv


(* SIL -> Textual -> SIL: print the type and procedure declarations, then whether each class and
   procedure comes back the same *)
let round_trip ~classes cfg =
  Ident.NameGenerator.reset () ;
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:sourcefile ~filename:"templates.sil"
      (tenv_of classes) cfg
    |> Option.value_exn
  in
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"type " || String.is_prefix line ~prefix:"define " )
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
  | Ok (({cfg= cfg'; tenv} : TextualParser.TextualFile.sil), _) ->
      List.iter classes ~f:(fun name ->
          printf "%a: %s@\n" Typ.Name.pp name
            (if Option.is_some (Tenv.lookup tenv name) then "same class" else "LOST") ) ;
      let after = Cfg.fold_sorted cfg' ~init:[] ~f:(fun acc p -> Procdesc.get_proc_name p :: acc) in
      Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc ->
          let pname = Procdesc.get_proc_name pdesc in
          printf "%a: %s@\n" Procname.pp_unique_id pname
            (if List.mem after pname ~equal:Procname.equal then "same procname" else "LOST") ) ;
      (* the callees of the calls, read back *)
      let callees cfg =
        Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
            Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _ (instr : Sil.instr) ->
                match instr with
                | Call (_, Const (Cfun callee), _, _, _) ->
                    callee :: acc
                | _ ->
                    acc ) )
      in
      let after = callees cfg' in
      List.iter (callees cfg) ~f:(fun callee ->
          printf "call to %a: %s@\n" Procname.pp_unique_id callee
            (if List.mem after callee ~equal:Procname.equal then "same callee" else "LOST") )


let%expect_test "X<3> and X<7> stay two classes, each with its own method" =
  let cfg = Cfg.create () in
  let x n = cpp_class "X" ~args:[TInt (Int64.of_int n)] ~mangled:(F.sprintf "1XILi%dEE" n) in
  let method_ cls mangled =
    let pname =
      Procname.ObjC_Cpp
        (Procname.ObjC_Cpp.make cls "isZero" (CPPMethod (Some mangled)) NoTemplate [])
    in
    add_proc cfg pname ~formals:[("this", Typ.mk_ptr (Typ.mk_struct cls))]
  in
  method_ (x 3) "_ZN1XILi3EE6isZeroEv" ;
  method_ (x 7) "_ZN1XILi7EE6isZeroEv" ;
  (* a call to each, which names its class's arguments in the call *)
  let user = Procname.from_string_c_fun "use_both" in
  let call ret cls n mangled =
    let callee =
      Procname.ObjC_Cpp
        (Procname.ObjC_Cpp.make cls "isZero" (CPPMethod (Some mangled)) NoTemplate [])
    in
    let id = Ident.create Ident.knormal n in
    [ Sil.Load
        { id
        ; e= Exp.Lvar (Pvar.mk (Mangled.from_string (F.sprintf "p%d" n)) user)
        ; typ= Typ.mk_ptr (Typ.mk_struct cls)
        ; loc }
    ; Sil.Call
        ( (Ident.create Ident.knormal ret, StdTyp.int)
        , Exp.Const (Cfun callee)
        , [(Exp.Var id, Typ.mk_ptr (Typ.mk_struct cls))]
        , loc
        , CallFlags.default ) ]
  in
  add_proc cfg user
    ~formals:[("p3", Typ.mk_ptr (Typ.mk_struct (x 3))); ("p7", Typ.mk_ptr (Typ.mk_struct (x 7)))]
    ~instrs:(call 10 (x 3) 3 "_ZN1XILi3EE6isZeroEv" @ call 11 (x 7) 7 "_ZN1XILi7EE6isZeroEv") ;
  round_trip ~classes:[x 3; x 7] cfg ;
  [%expect
    {|
    type X<3> = .mangled = "1XILi3EE" {f: int}
    type X<7> = .mangled = "1XILi7EE" {f: int}
    define .plain_name = "isZero" X<7>.`isZero(_ZN1XILi7EE6isZeroEv)`(this: *X<7>) : int {
    define .plain_name = "isZero" X<3>.`isZero(_ZN1XILi3EE6isZeroEv)`(this: *X<3>) : int {
    define use_both(p3: *X<3>, p7: *X<7>) : int {
    -- after the round trip
    class X<3>: same class
    class X<7>: same class
    use_both: same procname
    class X<3>::isZero(_ZN1XILi3EE6isZeroEv): same procname
    class X<7>::isZero(_ZN1XILi7EE6isZeroEv): same procname
    call to class X<7>::isZero(_ZN1XILi7EE6isZeroEv): same callee
    call to class X<3>::isZero(_ZN1XILi3EE6isZeroEv): same callee
    |}]


let%expect_test "nested, pointer, const, non-type and opaque template arguments" =
  let cfg = Cfg.create () in
  let a = cpp_class "A" in
  let vec_int = cpp_class "std::vector" ~args:[TType StdTyp.int] ~mangled:"vi" in
  let vec_vec = cpp_class "std::vector" ~args:[TType (Typ.mk_struct vec_int)] ~mangled:"vvi" in
  let odd =
    cpp_class "Odd"
      ~args:
        [ TType (Typ.mk_ptr (Typ.mk_struct a))
        ; TType (Typ.mk ~quals:(Typ.mk_type_quals ~is_const:true ()) (Tint IChar))
        ; TInt (-2L)
        ; TNull
        ; TNullPtr
        ; TOpaque ]
      ~mangled:"odd"
  in
  let user name cls mangled =
    add_proc cfg
      (Procname.C (Procname.C.c (QualifiedCppName.of_qual_string name) ~mangled NoTemplate))
      ~formals:[("p", Typ.mk_ptr (Typ.mk_struct cls))]
  in
  (* a method of [A] makes the module a C++ one, whose classes are C++ classes *)
  let a_get =
    Procname.ObjC_Cpp
      (Procname.ObjC_Cpp.make a "get" (CPPMethod (Some "_ZN1A3getEv")) NoTemplate [])
  in
  add_proc cfg a_get ~formals:[("this", Typ.mk_ptr (Typ.mk_struct a))] ;
  user "uses_vec_vec" vec_vec "_Z12uses_vec_vec" ;
  user "uses_odd" odd "_Z8uses_odd" ;
  round_trip ~classes:[a; vec_int; vec_vec; odd] cfg ;
  [%expect
    {|
    type A = {f: int}
    type Odd<*A,.constant int<char>,-2,null,nullptr,?> = .mangled = "odd" {
    type std::vector<int> = .mangled = "vi" {f: int}
    type std::vector<std::vector<int>> = .mangled = "vvi" {f: int}
    define .plain_name = "get" A.`get(_ZN1A3getEv)`(this: *A) : int {
    define .plain_name = "uses_vec_vec" `uses_vec_vec{_Z12uses_vec_vec}`(p: *std::vector<std::vector<int>>) : int {
    define .plain_name = "uses_odd" `uses_odd{_Z8uses_odd}`(p: *Odd<*A,.constant int<char>,-2,null,nullptr,?>) : int {
    -- after the round trip
    class A: same class
    class std::vector<int>: same class
    class std::vector<std::vector<int>>: same class
    class Odd<A*,char const ,-2,null,NullPtr,Opaque>: same class
    uses_odd{_Z8uses_odd}: same procname
    uses_vec_vec{_Z12uses_vec_vec}: same procname
    class A::get(_ZN1A3getEv): same procname
    |}]


let%expect_test "a function template keeps its template arguments" =
  let cfg = Cfg.create () in
  let f n =
    Procname.C
      (Procname.C.c
         (QualifiedCppName.of_qual_string "f")
         ~mangled:(F.sprintf "_Z1fILi%dEEiv" n)
         (Template {mangled= Some (F.sprintf "_Z1fILi%dEEiv" n); args= [TInt (Int64.of_int n)]}) )
  in
  add_proc cfg (f 1) ~formals:[] ;
  add_proc cfg (f 2) ~formals:[] ;
  round_trip ~classes:[] cfg ;
  [%expect
    {|
    define .plain_name = "f" .template_args = "<2>" `f{_Z1fILi2EEiv}`() : int {
    define .plain_name = "f" .template_args = "<1>" `f{_Z1fILi1EEiv}`() : int {
    -- after the round trip
    f{_Z1fILi1EEiv}: same procname
    f{_Z1fILi2EEiv}: same procname
    |}]


(* [<-] is the token of a store: a negative first argument is written after a blank, [X< -1>] *)
let%expect_test "a negative first template argument, alone and in a const argument" =
  let cfg = Cfg.create () in
  let s = cpp_class "S" ~args:[TInt (-1L)] ~mangled:"1SILin1EE" in
  let const_s = Typ.mk ~quals:(Typ.mk_type_quals ~is_const:true ()) (Tstruct s) in
  let wrap = cpp_class "Wrap" ~args:[TType const_s] ~mangled:"4WrapIK1SILin1EEE" in
  let method_ cls mangled =
    let pname =
      Procname.ObjC_Cpp (Procname.ObjC_Cpp.make cls "get" (CPPMethod (Some mangled)) NoTemplate [])
    in
    add_proc cfg pname ~formals:[("this", Typ.mk_ptr (Typ.mk_struct cls))]
  in
  method_ s "_ZN1SILin1EE3getEv" ;
  method_ wrap "_ZN4WrapIK1SILin1EEE3getEv" ;
  add_proc cfg
    (Procname.C
       (Procname.C.c
          (QualifiedCppName.of_qual_string "f")
          ~mangled:"_Z1fILin1EEiv"
          (Template {mangled= Some "_Z1fILin1EEiv"; args= [TInt (-1L); TType StdTyp.int]}) ) )
    ~formals:[] ;
  round_trip ~classes:[s; wrap] cfg ;
  [%expect
    {|
    type S< -1> = .mangled = "1SILin1EE" {f: int}
    type Wrap<.constant S< -1>> = .mangled = "4WrapIK1SILin1EEE" {f: int}
    define .plain_name = "get" Wrap<.constant S< -1>>.`get(_ZN4WrapIK1SILin1EEE3getEv)`(this: *Wrap<.constant S< -1>>) : int {
    define .plain_name = "get" S< -1>.`get(_ZN1SILin1EE3getEv)`(this: *S< -1>) : int {
    define .plain_name = "f" .template_args = "< -1,int>" `f{_Z1fILin1EEiv}`() : int {
    -- after the round trip
    class S<-1>: same class
    class Wrap<S<-1> const >: same class
    f{_Z1fILin1EEiv}: same procname
    class S<-1>::get(_ZN1SILin1EE3getEv): same procname
    class Wrap<S<-1> const >::get(_ZN4WrapIK1SILin1EEE3getEv): same procname
    |}]


let%expect_test "X<-1> written without a blank reads as a template argument" =
  let sourcefile = Textual.SourceFile.create "negative.sil" in
  ( match
      TextualParser.parse_string sourcefile
        {|
.source_language = "C"

type S<-1> = {f: int}

define g(p: *S<-1>, q: *Wrap<.constant S<-1>,-2>) : int {
  local x: int
  #b0:
    store &x <- -1:int
    n0:int = load &x
    ret n0
}
|}
    with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) )
  | Ok module_ ->
      print_string (F.asprintf "%a" (Textual.Module.pp ~show_location:false) module_) ) ;
  [%expect
    {|
    .source_language = "C"

    type S< -1> = {f: int}

    define g(p: *S< -1>, q: *Wrap<.constant S< -1>,-2>) : int {
      local x: int
      #b0:
          store &x <- -1:int
          n0:int = load &x
          ret n0

    }
    |}]
