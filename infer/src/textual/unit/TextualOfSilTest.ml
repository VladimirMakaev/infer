(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Textual conversion of captured SIL (TextualOfSil) must not abort the capture that asked for
   it. A procedure it cannot express is printed as a declaration; any other conversion error drops
   the file's Textual copy; interrupts, timeouts, resource exhaustion and exits still stop infer. *)

open! IStd
module F = Format

let sourcefile = SourceFile.invalid __FILE__

let add_proc cfg pname ~formals ~ret_type instrs =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc Location.dummy kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let java_method name =
  Procname.make_java ~class_name:(Typ.Name.Java.from_string "C") ~return_type:(Some StdTyp.void)
    ~method_name:name ~parameters:[] ~kind:Static


let convert ~lang cfg = TextualOfSil.to_string ~lang ~filename:"C.sil" (Tenv.create ()) cfg

let print_conversion result =
  match result with
  | None ->
      print_endline "no textual"
  | Some text ->
      String.split_lines text
      |> List.filter ~f:(fun line ->
          (not (String.is_prefix line ~prefix:"//")) && not (String.is_empty (String.strip line)) )
      |> List.iter ~f:print_endline


let%expect_test "a procedure with an unsupported construct is printed as a declaration" =
  let cfg = Cfg.create () in
  (* a call through a function pointer: Textual has no form for a call to a non-constant callee *)
  let indirect_call =
    Sil.Call
      ( (Ident.create_fresh Ident.knormal, StdTyp.void)
      , Exp.Var (Ident.create_fresh Ident.knormal)
      , []
      , Location.dummy
      , CallFlags.default )
  in
  add_proc cfg (java_method "indirect") ~formals:[] ~ret_type:StdTyp.void [indirect_call] ;
  add_proc cfg (java_method "plain") ~formals:[] ~ret_type:StdTyp.void [] ;
  let result = convert ~lang:Java cfg in
  (* the conversion logs the errors it recovers from, with a backtrace that depends on line
     numbers; that output is not what is tested, so it is discarded *)
  ignore ([%expect.output] : string) ;
  print_conversion result ;
  [%expect
    {|
    .source_language = "java" @?
    .source_file = "DUMMY from src/textual/unit/TextualOfSilTest.ml" @?
    declare .static C.indirect() : void
    define .source_file = "DUMMY from src/base/Location.ml" .static C.plain() : void {
      #node_2: @?
          ret null @?
    } @?
    |}]


let%expect_test "any other conversion error drops the file's textual instead of raising" =
  (* parameters are not supported in Hack mode: the conversion raises a user error, which is not
     the per-procedure [Unsupported] case *)
  let cfg = Cfg.create () in
  add_proc cfg (Procname.from_string_c_fun "f")
    ~formals:[("x", StdTyp.int)]
    ~ret_type:StdTyp.void [] ;
  let result = convert ~lang:Hack cfg in
  ignore ([%expect.output] : string) ;
  print_conversion result ;
  [%expect {| no textual |}]


let%expect_test "only conversion errors are recovered from" =
  let show name exn =
    F.printf "%s: %s@\n" name
      (if TextualOfSil.is_conversion_error exn then "recovered" else "escapes")
  in
  show "Failure" (Failure "x") ;
  show "Invalid_argument" (Invalid_argument "x") ;
  show "Not_found" Stdlib.Not_found ;
  show "Not_found_s" (Not_found_s (Sexp.Atom "x")) ;
  show "Assert_failure" (Assert_failure ("x", 1, 2)) ;
  show "Match_failure" (Match_failure ("x", 1, 2)) ;
  show "internal error" (Die.InferInternalError "x") ;
  show "external error" (Die.InferExternalError "x") ;
  show "user error" (Die.InferUserError "x") ;
  show "Textual transform error" (Textual.TextualTransformError []) ;
  show "Sys.Break" Stdlib.Sys.Break ;
  show "Out_of_memory" Out_of_memory ;
  show "Stack_overflow" Stack_overflow ;
  show "exit" (Die.InferExit 0) ;
  show "timeout" (Timer.Timeout 1.) ;
  show "total timeout" (Timer.TotalTimeout 1.) ;
  show "procname already locked"
    (RestartSchedulerException.ProcnameAlreadyLocked {dependency_filenames= []}) ;
  show "missing dependency" MissingDependencyException.MissingDependencyException ;
  [%expect
    {|
    Failure: recovered
    Invalid_argument: recovered
    Not_found: recovered
    Not_found_s: recovered
    Assert_failure: recovered
    Match_failure: recovered
    internal error: recovered
    external error: recovered
    user error: recovered
    Textual transform error: recovered
    Sys.Break: escapes
    Out_of_memory: escapes
    Stack_overflow: escapes
    exit: escapes
    timeout: escapes
    total timeout: escapes
    procname already locked: escapes
    missing dependency: escapes
    |}]
