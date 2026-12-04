(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A Java method's Textual name carries its parameter types (Textual has no overloading) and its
   receiver is its first formal. Reading the Textual back gives the native Java procname: the
   method name without that suffix, [<init>] for constructors, and no receiver among the
   parameters. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let loc = Location.none sourcefile

let class_c = Typ.Name.Java.from_string "C"

let this_formal = ("this", Typ.mk_ptr (Typ.mk_struct class_c))

let string_typ = Typ.mk_ptr (Typ.mk_struct (Typ.Name.Java.from_string "java.lang.String"))

(* as the Java frontend makes them: a constructor has no return type *)
let java ?(kind = Procname.Java.Non_Static) ~ret name parameters =
  let return_type = if String.equal name "<init>" then None else Some ret in
  Procname.make_java ~class_name:class_c ~return_type ~method_name:name ~parameters ~kind


let add_proc ?(ret_type = StdTyp.void) cfg pname ~formals instrs =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; loc
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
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


(* the procnames of the procedures, and the callees of their calls *)
let print_procnames cfg =
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      F.printf "%a@\n" Procname.pp_unique_id (Procdesc.get_proc_name pdesc) ;
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Call (_, Const (Cfun callee), _, _, _) ->
              F.printf "  calls %a@\n" Procname.pp_unique_id callee
          | _ ->
              () )
        pdesc ) ;
  F.print_flush ()


let read_back textual_file text =
  match TextualParser.parse_string textual_file text with
  | Error _ ->
      print_endline "syntax error"
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            print_endline
              ("rejected: " ^ String.strip (TextualParser.error_to_string textual_file err)) )
    | Ok {sil= {cfg}} ->
        print_procnames cfg )


let round_trip cfg =
  print_procnames cfg ;
  print_endline "-- after the round trip" ;
  match TextualOfSil.to_string ~lang:Java ~filename:"C.sil" (Tenv.create ()) cfg with
  | None ->
      print_endline "no textual"
  | Some text ->
      read_back (Textual.SourceFile.create "C.sil") text


let%expect_test "Java methods come back with their native procnames" =
  let cfg = Cfg.create () in
  let init = java ~ret:StdTyp.void "<init>" [StdTyp.int] in
  let m_int = java ~ret:StdTyp.int "m" [StdTyp.int] in
  let m_string = java ~ret:StdTyp.int "m" [string_typ] in
  let static_array =
    java ~kind:Static ~ret:StdTyp.void "s" [Typ.mk_ptr (Typ.mk_array StdTyp.int)]
  in
  let caller = java ~ret:StdTyp.void "caller" [] in
  add_proc cfg init ~formals:[this_formal; ("x", StdTyp.int)] [] ;
  add_proc cfg m_int ~ret_type:StdTyp.int ~formals:[this_formal; ("x", StdTyp.int)] [] ;
  add_proc cfg m_string ~ret_type:StdTyp.int ~formals:[this_formal; ("s", string_typ)] [] ;
  add_proc cfg static_array ~formals:[("a", Typ.mk_ptr (Typ.mk_array StdTyp.int))] [] ;
  let this = Ident.create Ident.knormal 0 in
  add_proc cfg caller ~formals:[this_formal]
    [ Sil.Load
        { id= this
        ; e= Exp.Lvar (Pvar.mk (Mangled.from_string "this") caller)
        ; typ= snd this_formal
        ; loc }
    ; Sil.Call
        ( (Ident.create Ident.knormal 1, StdTyp.int)
        , Exp.Const (Cfun m_int)
        , [(Exp.Var this, snd this_formal); (Exp.one, StdTyp.int)]
        , loc
        , {CallFlags.default with cf_virtual= true} ) ] ;
  round_trip cfg ;
  [%expect
    {|
    C.<init>(int)
    C.caller():void
      calls C.m(int):int
    C.m(int):int
    C.m(java.lang.String):int
    C.s(int[]):void
    -- after the round trip
    C.<init>(int)
    C.caller():void
      calls C.m(int):int
    C.m(int):int
    C.m(java.lang.String):int
    C.s(int[]):void
    |}]


let%expect_test "a method named like a mangled name keeps its name" =
  (* alone in its class: [m_I()] and [m(int)] both print as [C.m_I], a collision of the mangling *)
  let cfg = Cfg.create () in
  add_proc cfg (java ~ret:StdTyp.void "m_I" []) ~formals:[this_formal] [] ;
  round_trip cfg ;
  [%expect {|
    C.m_I():void
    -- after the round trip
    C.m_I():void
    |}]


let%expect_test "Java Textual of another shape keeps its procnames" =
  (* a top-level function whose first formal is named [this], and a method whose name looks
     mangled but does not end with the suffix of its parameter types *)
  read_back
    (Textual.SourceFile.create "other.sil")
    {|
.source_language = "java"

type A = {}

define f(this: *A) : *A {
  #b0:
      n0:*A = load &this
      ret n0
}

define .static A.g_I(x: float) : void {
  #b0:
      ret null
}
|} ;
  [%expect {|
    $TOPLEVEL$CLASS$.f(A):A
    A.g_I(float):void
    |}]
