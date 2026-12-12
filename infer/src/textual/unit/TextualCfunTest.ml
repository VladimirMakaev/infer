(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The address of a C function, the SIL constant [Cfun f], is written [__sil_cfun("f")] and read
   back as the same constant. The verifier did not know [__sil_cfun] and rejected every procedure
   taking a function's address, as the initializer of [struct ops o = {.release = obj_free}]
   does. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "cfun.sil"

let loc = Location.dummy

let ops = Typ.Name.C.from_qual_name (QualifiedCppName.of_qual_string "ops")

let fun_ptr = Typ.mk_ptr (Typ.mk (Tfun None))

let release = Procname.from_string_c_fun "release"

let register = Procname.from_string_c_fun "register_callback"

let add_proc cfg pname ?(locals = []) ~ret_type instrs =
  let attrs = {(ProcAttributes.default sourcefile pname) with is_defined= true; locals; ret_type} in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


(* void release(void) {}  void f() { struct ops o; o.release = release; register_callback(release); } *)
let sil_program tenv =
  Tenv.mk_struct tenv ~fields:[Struct.mk_field (Fieldname.make ops "release") fun_ptr] ops |> ignore ;
  let cfg = Cfg.create () in
  add_proc cfg release ~ret_type:StdTyp.void [] ;
  let f = Procname.from_string_c_fun "f" in
  let o : ProcAttributes.var_data =
    { name= Mangled.from_string "o"
    ; typ= Typ.mk_struct ops
    ; modify_in_block= false
    ; is_constexpr= false
    ; is_declared_unused= false
    ; is_empty_pod_reference_only= false
    ; is_structured_binding= false
    ; has_cleanup_attribute= false
    ; tmp_id= None }
  in
  let o_release =
    Exp.Lfield
      ( {exp= Lvar (Pvar.mk (Mangled.from_string "o") f); is_implicit= false}
      , Fieldname.make ops "release"
      , Typ.mk_struct ops )
  in
  add_proc cfg f ~locals:[o] ~ret_type:StdTyp.void
    [ Sil.Store {e1= o_release; typ= fun_ptr; e2= Const (Cfun release); loc}
    ; Sil.Call
        ( (Ident.create_fresh Ident.knormal, StdTyp.void)
        , Const (Cfun register)
        , [(Const (Cfun release), fun_ptr)]
        , loc
        , CallFlags.default ) ] ;
  cfg


let pp_errors errors =
  List.iter errors ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)


let capture text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


(* the function constants of the stores and the call arguments of [f] *)
let fun_constants cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _node -> function
        | Sil.Store {e2= Const (Cfun _) as e} ->
            e :: acc
        | Sil.Call (_, _, args, _, _) ->
            List.filter_map args ~f:(function (Exp.Const (Cfun _) as e), _ -> Some e | _ -> None)
            @ acc
        | _ ->
            acc ) )
  |> List.rev


let%expect_test "the address of a C function verifies and reads back as the same constant" =
  let tenv = Tenv.create () in
  let cfg = sil_program tenv in
  let text = TextualOfSil.to_string ~lang:C ~filename:"cfun.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_substring ~substring:"__sil_cfun")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      let back = fun_constants back in
      List.iter back ~f:(fun e -> printf "read back: %a@\n" Exp.pp e) ;
      printf "same constants as captured: %b@\n" (List.equal Exp.equal back (fun_constants cfg)) ) ;
  [%expect
    {|
    store &o.ops.release <- __sil_cfun("release"):*(fun _ -> _) @?
    n8 = register_callback(__sil_cfun("release")) @?
    read back: _fun_release
    read back: _fun_release
    same constants as captured: true
    |}]


let verify text =
  match capture text with Error errs -> pp_errors errs | Ok _ -> print_endline "ACCEPTED"


let%expect_test "__sil_cfun takes the function's name" =
  verify
    {|
.source_language = "C"

define f() : *(fun _ -> _) {
  #entry:
      ret __sil_cfun(1)
}
|} ;
  [%expect
    {| Textual: Type Error: procname __sil_cfun should be user-declared or a builtin in cfun.sil at line 6, column 10 |}]


let%expect_test "the address of a function is not a struct" =
  verify
    {|
.source_language = "C"

type S = {x: int}

declare g() : void

define f() : void {
  local s: S
  #entry:
      store &s <- __sil_cfun("g"):S
      ret null
}
|} ;
  [%expect
    {| Textual: Type Error: expression __sil_cfun("g") has type *(fun _ -> _), while a subtype of S was expected in cfun.sil at line 11, column 18 |}]


(* static void obj_free(void) {}  void g() { register_callback(obj_free); }: a static function's
   procname carries the CRC of its file, [obj_free{crc}] *)
let%expect_test "the address of a static C function reads back as its procname" =
  let obj_free =
    Procname.C
      (Procname.C.c
         (QualifiedCppName.of_qual_string "obj_free")
         ~mangled:"1a57012866dcca30" NoTemplate )
  in
  let cfg = Cfg.create () in
  add_proc cfg obj_free ~ret_type:StdTyp.void [] ;
  add_proc cfg (Procname.from_string_c_fun "g") ~ret_type:StdTyp.void
    [ Sil.Call
        ( (Ident.create_fresh Ident.knormal, StdTyp.void)
        , Const (Cfun register)
        , [(Const (Cfun obj_free), fun_ptr)]
        , loc
        , CallFlags.default ) ] ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"cfun.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_substring ~substring:"__sil_cfun")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      List.iter (fun_constants back) ~f:(function
        | Exp.Const (Cfun pname) ->
            printf "read back: %s, the same procname as captured: %b@\n"
              (Procname.to_unique_id pname) (Procname.equal pname obj_free)
        | _ ->
            () ) ) ;
  [%expect
    {|
    n9 = register_callback(__sil_cfun("obj_free{1a57012866dcca30}")) @?
    read back: obj_free{1a57012866dcca30}, the same procname as captured: true
    |}]


(* A function the module names by a constant is declared like any other: [__sil_cfun("hook")]
   only names it. Declaring it [hook() : void] used to replace the declaration of its call site
   when the constant came later, as the false branch of [if (hook) hook(fd, a, b);] testing a weak
   function does, and the call was then rejected for its number of arguments, its caller captured
   as a declaration. A function only named by a constant, such as a callback, has the declaration
   its procdesc gives it. *)

let long = Typ.mk (Tint ILong)

let add_declared cfg pname ~formals ~ret_type =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= false
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type }
  in
  Cfg.create_proc_desc cfg attrs |> ignore


let int_arg n typ = (Exp.Const (Cint (IntLit.of_int n)), typ)

let print_declarations text =
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"declare")
  |> List.iter ~f:print_endline


let export cfg = TextualOfSil.to_string ~lang:C ~filename:"cfun.sil" (Tenv.create ()) cfg

let print_and_verify = function
  | None ->
      print_endline "no textual"
  | Some text ->
      print_declarations text ;
      verify text


(* void hook(int fd, long expected, long next) __attribute__((weak));
   void tag() { hook(1, 2, 3); if (!hook) ...; } *)
let%expect_test "a function tested after its call keeps the declaration of its call site" =
  let hook = Procname.from_string_c_fun "hook" in
  let cfg = Cfg.create () in
  add_declared cfg hook
    ~formals:[("fd", StdTyp.int); ("expected", long); ("next", long)]
    ~ret_type:StdTyp.void ;
  add_proc cfg
    (Procname.from_string_c_fun "tag")
    ~ret_type:StdTyp.void
    [ Sil.Call
        ( (Ident.create_fresh Ident.knormal, StdTyp.void)
        , Const (Cfun hook)
        , [int_arg 1 StdTyp.int; int_arg 2 long; int_arg 3 long]
        , loc
        , CallFlags.default )
    ; Sil.Prune (UnOp (LNot, Const (Cfun hook), None), loc, true, Ik_if) ] ;
  let text = export cfg in
  ignore ([%expect.output] : string) ;
  print_and_verify text ;
  [%expect
    {|
    declare hook(fd: int, expected: int<long>, next: int<long>) : void
    ACCEPTED
    |}]


(* int ext_callback(int* p, long n);  void g() { register_callback(ext_callback); } *)
let%expect_test "a function only named by a constant has its own declaration" =
  let ext_callback = Procname.from_string_c_fun "ext_callback" in
  let cfg = Cfg.create () in
  add_declared cfg ext_callback
    ~formals:[("p", Typ.mk_ptr StdTyp.int); ("n", long)]
    ~ret_type:StdTyp.int ;
  add_declared cfg register ~formals:[("cb", fun_ptr)] ~ret_type:StdTyp.void ;
  add_proc cfg (Procname.from_string_c_fun "g") ~ret_type:StdTyp.void
    [ Sil.Call
        ( (Ident.create_fresh Ident.knormal, StdTyp.void)
        , Const (Cfun register)
        , [(Const (Cfun ext_callback), fun_ptr)]
        , loc
        , CallFlags.default ) ] ;
  let text = export cfg in
  ignore ([%expect.output] : string) ;
  print_and_verify text ;
  [%expect
    {|
    declare ext_callback(p: *int, n: int<long>) : int
    declare register_callback(cb: *(fun _ -> _)) : void
    ACCEPTED
    |}]


(* the call of a function declared with fewer formals than it is given is still rejected *)
let%expect_test "a call with more arguments than its callee's formals is rejected" =
  verify
    {|
.source_language = "C"

declare hook(int) : void

define tag() : void {
  #entry:
      n0 = hook(1, 2, 3)
      prune __sil_lnot(__sil_cfun("hook"))
      ret null
}
|} ;
  [%expect
    {| SIL: Consistency Error: function hook called with 3 arguments while declared with 1 parameters in cfun.sil at line 8, column 6 |}]
