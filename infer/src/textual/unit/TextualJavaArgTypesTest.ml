(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Java frontend types each argument of a call by its own expression, not by the callee's
   formal: [s.replace('.', '/')] passes two [int] constants to [char] formals (the JVM has no
   smaller constants), and an [ArrayList] passed where a [List] is taken keeps its class. The
   models match on these types: Inferbo's [String.replace] model takes two [int] arguments. Read
   back, every argument took its formal's type unless the export wrote its own after it. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let loc = Location.none sourcefile

let class_c = Typ.Name.Java.from_string "C"

let ptr name = Typ.mk_ptr (Typ.mk_struct (Typ.Name.Java.from_string name))

let string_typ = ptr "java.lang.String"

let list_typ = ptr "java.util.List"

let array_list_typ = ptr "java.util.ArrayList"

let replace =
  Procname.make_java
    ~class_name:(Typ.Name.Java.from_string "java.lang.String")
    ~return_type:(Some string_typ) ~method_name:"replace"
    ~parameters:[StdTyp.Java.char; StdTyp.Java.char]
    ~kind:Non_Static


let take =
  Procname.make_java ~class_name:class_c ~return_type:(Some StdTyp.void) ~method_name:"take"
    ~parameters:[list_typ] ~kind:Static


let add_proc cfg name ~formals instrs =
  let pname =
    Procname.make_java ~class_name:class_c ~return_type:(Some StdTyp.void) ~method_name:name
      ~parameters:(List.map formals ~f:snd) ~kind:Static
  in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; loc
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) (instrs pname) in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let id n = Ident.create Ident.knormal n

let load pname n name typ =
  Sil.Load {id= id n; e= Exp.Lvar (Pvar.mk (Mangled.from_string name) pname); typ; loc}


let call ?(virtual_ = false) ret callee args =
  Sil.Call
    ( (id ret, StdTyp.void)
    , Exp.Const (Cfun callee)
    , args
    , loc
    , {CallFlags.default with cf_virtual= virtual_} )


(* static void replace_constants_bad(String s) { s.replace('.', '/'); }
   static void replace_chars_ok(String s, char a, char b) { s.replace(a, b); }
   static void take_subclass_bad(ArrayList l) { take(l); }
   static void take_list_ok(List l) { take(l); } *)
let program () =
  let cfg = Cfg.create () in
  let int n = Exp.int (IntLit.of_int n) in
  add_proc cfg "replace_constants_bad"
    ~formals:[("s", string_typ)]
    (fun pname ->
      [ load pname 0 "s" string_typ
      ; call ~virtual_:true 1 replace
          [(Exp.Var (id 0), string_typ); (int 46, StdTyp.int); (int 47, StdTyp.int)] ] ) ;
  add_proc cfg "replace_chars_ok"
    ~formals:[("s", string_typ); ("a", StdTyp.Java.char); ("b", StdTyp.Java.char)]
    (fun pname ->
      [ load pname 0 "s" string_typ
      ; load pname 1 "a" StdTyp.Java.char
      ; load pname 2 "b" StdTyp.Java.char
      ; call ~virtual_:true 3 replace
          [ (Exp.Var (id 0), string_typ)
          ; (Exp.Var (id 1), StdTyp.Java.char)
          ; (Exp.Var (id 2), StdTyp.Java.char) ] ] ) ;
  add_proc cfg "take_subclass_bad"
    ~formals:[("l", array_list_typ)]
    (fun pname -> [load pname 0 "l" array_list_typ; call 1 take [(Exp.Var (id 0), array_list_typ)]]) ;
  add_proc cfg "take_list_ok"
    ~formals:[("l", list_typ)]
    (fun pname -> [load pname 0 "l" list_typ; call 1 take [(Exp.Var (id 0), list_typ)]]) ;
  cfg


(* what the models read: each call's callee and the types of its arguments *)
let print_calls cfg =
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Call (_, Const (Cfun callee), args, _, _) ->
              F.printf "%s: %s(%a)@\n"
                (Procname.get_method (Procdesc.get_proc_name pdesc))
                (Procname.get_method callee)
                (Pp.comma_seq (fun fmt (_, typ) -> Typ.pp_full Pp.text fmt typ))
                args
          | _ ->
              () )
        pdesc ) ;
  F.print_flush ()


let%expect_test "each argument of a Java call reads back with its native type" =
  let cfg = program () in
  print_calls cfg ;
  let text =
    TextualOfSil.to_string ~lang:Java ~filename:"C.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  print_endline "-- written" ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      List.exists ["replace"; "take"] ~f:(fun substring -> String.is_substring line ~substring)
      && not (String.is_prefix line ~prefix:"define") )
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  print_endline "-- read back" ;
  let textual_file = Textual.SourceFile.create "C.sil" in
  ( match TextualParser.parse_string textual_file text with
  | Error _ ->
      print_endline "syntax error"
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            print_endline ("rejected: " ^ TextualParser.error_to_string textual_file err) )
    | Ok {sil= {cfg}; declared} ->
        List.iter declared ~f:(fun ((proc : Textual.ProcDesc.t), _) ->
            F.printf "declared: %a@\n" Textual.QualifiedProcName.pp proc.procdecl.qualified_name ) ;
        print_calls cfg ) ) ;
  [%expect
    {|
    replace_chars_ok: replace(java.lang.String*,unsigned short,unsigned short)
    replace_constants_bad: replace(java.lang.String*,int,int)
    take_list_ok: take(java.util.List*)
    take_subclass_bad: take(java.util.ArrayList*)
    -- written
    declare .static C.take_java::util::List(*java::util::List) : void
    declare java::lang::String.replace_S_S(*java::lang::String, int<unsigned short>, int<unsigned short>) : *java::lang::String
    n1 = C.take_java::util::List(n0 : *java::util::ArrayList) @?
    n1 = C.take_java::util::List(n0) @?
    n1 = n0.java::lang::String.replace_S_S(46 : int, 47 : int) @?
    n3 = n0.java::lang::String.replace_S_S(n1, n2) @?
    -- read back
    replace_chars_ok: replace(java.lang.String*,unsigned short,unsigned short)
    replace_constants_bad: replace(java.lang.String*,int,int)
    take_list_ok: take(java.util.List*)
    take_subclass_bad: take(java.util.ArrayList*)
    |}]
