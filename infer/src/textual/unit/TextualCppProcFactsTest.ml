(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend records facts of a C++ procedure that its type does not say: whether it is
   implicit, a copy or move constructor, a copy assignment, virtual, deleted, a const member,
   constexpr, an empty user constructor, a coroutine, and its access. Pulse copies the fields of a class one by
   one in an implicit copy or move constructor, liveness reads implicit procedures, RacerD and
   starvation the access, Pulse treats the locals of a coroutine as living across its suspension
   points. Each fact that is not the default is an attribute of the procedure, on its
   definition and on its declaration, and is read back; [.copy_ctor], [.move_ctor] and
   [.copy_assignment] are printed but not applied yet (Pulse would need whether a class is trivially
   copyable, which Textual does not carry). *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.create ~check_abs_path:false "A.cpp"

let loc = Location.none sourcefile

(* class A *)
let class_a =
  Typ.CppClass
    {name= QualifiedCppName.of_list ["A"]; template_spec_info= NoTemplate; is_union= false}


let this_typ = Typ.mk_ptr (Typ.mk_struct class_a)

let cpp_method name =
  Procname.ObjC_Cpp
    (Procname.ObjC_Cpp.make class_a name
       (CPPMethod (Some (F.sprintf "_ZN1A%d%sEv" (String.length name) name)))
       NoTemplate [] )


(* the facts this test sets, by name *)
type facts =
  { implicit: bool
  ; copy_ctor: bool
  ; move_ctor: bool
  ; copy_assignment: bool
  ; virtual_: bool
  ; deleted: bool
  ; const_member: bool
  ; ret_constexpr: bool
  ; empty_user_ctor: bool
  ; coroutine: bool
  ; access: ProcAttributes.access }

let none =
  { implicit= false
  ; copy_ctor= false
  ; move_ctor= false
  ; copy_assignment= false
  ; virtual_= false
  ; deleted= false
  ; const_member= false
  ; ret_constexpr= false
  ; empty_user_ctor= false
  ; coroutine= false
  ; access= Default }


(* the facts the reader applies: all but the copy and move ones *)
let applied facts = {facts with copy_ctor= false; move_ctor= false; copy_assignment= false}

let facts_of (attrs : ProcAttributes.t) =
  { implicit= attrs.is_cpp_implicit
  ; copy_ctor= attrs.is_cpp_copy_ctor
  ; move_ctor= attrs.is_cpp_move_ctor
  ; copy_assignment= attrs.is_cpp_copy_assignment
  ; virtual_= attrs.is_cpp_virtual
  ; deleted= attrs.is_cpp_deleted
  ; const_member= attrs.is_cpp_const_member_fun
  ; ret_constexpr= attrs.is_ret_constexpr
  ; empty_user_ctor= attrs.is_cpp_empty_user_ctor
  ; coroutine= attrs.is_cpp_coroutine
  ; access= attrs.access }


let pp_facts fmt facts =
  let names =
    List.filter_map
      [ (facts.implicit, "implicit")
      ; (facts.copy_ctor, "copy_ctor")
      ; (facts.move_ctor, "move_ctor")
      ; (facts.copy_assignment, "copy_assignment")
      ; (facts.virtual_, "virtual")
      ; (facts.deleted, "deleted")
      ; (facts.const_member, "const_member")
      ; (facts.ret_constexpr, "ret_constexpr")
      ; (facts.empty_user_ctor, "empty_user_ctor")
      ; (facts.coroutine, "coroutine") ]
      ~f:(fun (has, name) -> Option.some_if has name)
    @
    match facts.access with
    | Default ->
        []
    | Public ->
        ["public"]
    | Private ->
        ["private"]
    | Protected ->
        ["protected"]
  in
  F.pp_print_string fmt (if List.is_empty names then "(none)" else String.concat ~sep:" " names)


let with_facts (attrs : ProcAttributes.t) f =
  { attrs with
    is_cpp_implicit= f.implicit
  ; is_cpp_copy_ctor= f.copy_ctor
  ; is_cpp_move_ctor= f.move_ctor
  ; is_cpp_copy_assignment= f.copy_assignment
  ; is_cpp_virtual= f.virtual_
  ; is_cpp_deleted= f.deleted
  ; is_cpp_const_member_fun= f.const_member
  ; is_ret_constexpr= f.ret_constexpr
  ; is_cpp_empty_user_ctor= f.empty_user_ctor
  ; is_cpp_coroutine= f.coroutine
  ; access= f.access }


(* defined methods, each with the facts of one kind of C++ method; [plain] has none and calls the
   two declared methods *)
let defined =
  [ ("copy", {none with implicit= true; copy_ctor= true; access= Public})
  ; ("move", {none with move_ctor= true})
  ; ("assign", {none with copy_assignment= true; access= Protected})
  ; ("get", {none with virtual_= true; const_member= true; ret_constexpr= true})
  ; ("make", {none with empty_user_ctor= true})
  ; ("gone", {none with deleted= true; access= Private})
  ; ("resume", {none with coroutine= true})
  ; ("plain", none) ]


(* methods without a body, called by [plain]: one declared with facts, one without; a declaration
   that says no more than its call site stays a declaration, as before *)
let declared =
  [("ext_move", {none with implicit= true; move_ctor= true; access= Public}); ("ext", none)]


let add_proc cfg ~is_defined (name, facts) =
  let pname = cpp_method name in
  let attrs =
    with_facts
      { (ProcAttributes.default sourcefile pname) with
        is_defined
      ; loc
      ; clang_method_kind= CPP_INSTANCE
      ; formals=
          (if is_defined then [(Mangled.from_string "this", this_typ, Annot.Item.empty)] else [])
      ; ret_type= StdTyp.void }
      facts
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  if is_defined then (
    let calls =
      if String.equal name "plain" then
        List.map declared ~f:(fun (callee, _) ->
            Sil.Call
              ( (Ident.create_fresh Ident.knormal, StdTyp.void)
              , Exp.Const (Cfun (cpp_method callee))
              , []
              , loc
              , CallFlags.default ) )
      else []
    in
    let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
    let start = node Start_node [] in
    let body = node (Stmt_node MethodBody) calls in
    let exit = node Exit_node [] in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
    Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] )


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let%expect_test
    "the facts of C++ procedures are written on definitions and declarations and read back" =
  let cfg = Cfg.create () in
  List.iter defined ~f:(add_proc cfg ~is_defined:true) ;
  List.iter declared ~f:(add_proc cfg ~is_defined:false) ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"A.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"define" || String.is_prefix line ~prefix:"declare" )
  |> List.iter ~f:print_endline ;
  let textual_file = Textual.SourceFile.create "A.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      List.iter (defined @ declared) ~f:(fun (name, facts) ->
          match Procname.Hash.find_opt back (cpp_method name) with
          | None ->
              printf "%s: no procedure read back@\n" name
          | Some pdesc ->
              let read = facts_of (Procdesc.get_attributes pdesc) in
              printf "%s: %a%s@\n" name pp_facts read
                (if Poly.equal read (applied facts) then "" else " (differs from the capture)") ) ) ;
  [%expect
    {|
    declare .plain_name = "ext" A.`ext(_ZN1A3extEv)`() : void
    declare .plain_name = "ext_move" .implicit .move_ctor .access = "public" A.`ext_move(_ZN1A8ext_moveEv)`() : void
    define .plain_name = "resume" .coroutine A.`resume(_ZN1A6resumeEv)`(this: *A) : void {
    define .plain_name = "assign" .copy_assignment .access = "protected" A.`assign(_ZN1A6assignEv)`(this: *A) : void {
    define .plain_name = "plain" A.`plain(_ZN1A5plainEv)`(this: *A) : void {
    define .plain_name = "move" .move_ctor A.`move(_ZN1A4moveEv)`(this: *A) : void {
    define .plain_name = "make" .empty_user_ctor A.`make(_ZN1A4makeEv)`(this: *A) : void {
    define .plain_name = "gone" .deleted .access = "private" A.`gone(_ZN1A4goneEv)`(this: *A) : void {
    define .plain_name = "copy" .implicit .copy_ctor .access = "public" A.`copy(_ZN1A4copyEv)`(this: *A) : void {
    define .plain_name = "get" .virtual .const_member .ret_constexpr A.`get(_ZN1A3getEv)`(this: *A) : void {
    copy: implicit public
    move: (none)
    assign: protected
    get: virtual const_member ret_constexpr
    make: empty_user_ctor
    gone: deleted private
    resume: coroutine
    plain: (none)
    ext_move: implicit public
    ext: (none)
    |}]
