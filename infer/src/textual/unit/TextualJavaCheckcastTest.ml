(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A Java checkcast is SIL's [__cast(e, sizeof(T))] builtin, whose result is typed [bool] although
   it is the checked object. It was written as a call to a declared [__cast] returning [int<bool>],
   so using the result as a [T] was a type error, and its type argument is one only builtins take.
   It is written [__sil_checkcast(e, <T>)], typed [*T], and read back as the native call. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let loc = Location.none sourcefile

let class_c = Typ.Name.Java.from_string "C"

let object_typ = Typ.mk_ptr (Typ.mk_struct (Typ.Name.Java.from_string "java.lang.Object"))

let string_struct = Typ.mk_struct (Typ.Name.Java.from_string "java.lang.String")

let string_typ = Typ.mk_ptr string_struct

let string_array = Typ.mk_array string_typ

let java ~ret name parameters =
  Procname.make_java ~class_name:class_c ~return_type:(Some ret) ~method_name:name ~parameters
    ~kind:Static


let add_proc cfg pname ~ret_type ~formals instrs =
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


let sizeof typ subtype =
  Exp.Sizeof {typ; nbytes= None; dynamic_length= None; subtype; nullable= false}


(* [name(Object o) { return (T) o; }], or [o instanceof T] with [~builtin:__instanceof] *)
let add_cast cfg ?(builtin = BuiltinDecl.__cast) ?(subtype = Subtype.subtypes_cast) name ~typ
    ~ret_type =
  let pname = java ~ret:ret_type name [object_typ] in
  let o = Ident.create Ident.knormal 0 in
  let n = Ident.create Ident.knormal 1 in
  add_proc cfg pname ~ret_type
    ~formals:[("o", object_typ)]
    [ Sil.Load {id= o; e= Exp.Lvar (Pvar.mk (Mangled.from_string "o") pname); typ= object_typ; loc}
    ; Sil.Call
        ( (n, StdTyp.boolean)
        , Exp.Const (Cfun builtin)
        , [(Exp.Var o, object_typ); (sizeof typ subtype, StdTyp.void)]
        , loc
        , CallFlags.default )
    ; Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar pname); typ= ret_type; e2= Var n; loc} ]


(* String toString(Object o) { return (String) o; }
   String[] toArray(Object o) { return (String[]) o; }
   boolean isString(Object o) { return o instanceof String; } *)
let program () =
  let cfg = Cfg.create () in
  add_cast cfg "toString" ~typ:string_struct ~ret_type:string_typ ;
  add_cast cfg "toArray" ~typ:string_array ~ret_type:(Typ.mk_ptr string_array) ;
  add_cast cfg "isString" ~builtin:BuiltinDecl.__instanceof ~subtype:Subtype.subtypes_instof
    ~typ:string_struct ~ret_type:StdTyp.boolean ;
  cfg


(* what the checkers read: the builtin, its type argument, the subtype test and the result type *)
let print_calls cfg =
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      F.printf "%a@\n" Procname.pp_unique_id (Procdesc.get_proc_name pdesc) ;
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Call ((_, ret_typ), Const (Cfun callee), [_; (Sizeof {typ; subtype; nullable}, _)], _, _)
            ->
              F.printf "  calls %a(_, sizeof(%a)) : %a, cast subtype: %b, nullable: %b@\n"
                Procname.pp callee (Typ.pp_full Pp.text) typ (Typ.pp_full Pp.text) ret_typ
                (Subtype.equal subtype Subtype.subtypes_cast)
                nullable
          | Call ((_, ret_typ), Const (Cfun callee), _, _, _) ->
              F.printf "  calls %a : %a@\n" Procname.pp callee (Typ.pp_full Pp.text) ret_typ
          | _ ->
              () )
        pdesc ) ;
  F.print_flush ()


let%expect_test "a Java checkcast verifies and reads back as the native __cast" =
  let cfg = program () in
  print_calls cfg ;
  let text =
    TextualOfSil.to_string ~lang:Java ~filename:"C.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  print_endline "-- written" ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      List.exists ["__cast"; "checkcast"; "instanceof"] ~f:(fun substring ->
          String.is_substring line ~substring ) )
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
            print_endline
              ("rejected: " ^ String.strip (TextualParser.error_to_string textual_file err)) )
    | Ok {sil= {cfg}; declared} ->
        List.iter declared ~f:(fun ((proc : Textual.ProcDesc.t), errs) ->
            F.printf "declared: %a@\n" Textual.QualifiedProcName.pp proc.procdecl.qualified_name ;
            List.iter errs ~f:(fun err ->
                print_endline ("  " ^ String.strip (TextualParser.error_to_string textual_file err)) ) ) ;
        print_calls cfg ) ) ;
  [%expect
    {|
    C.isString(java.lang.Object):boolean
      calls __instanceof(_, sizeof(java.lang.String)) : _Bool, cast subtype: false, nullable: false
    C.toArray(java.lang.Object):java.lang.String[]
      calls __cast(_, sizeof(java.lang.String*[_*_])) : _Bool, cast subtype: true, nullable: false
    C.toString(java.lang.Object):java.lang.String
      calls __cast(_, sizeof(java.lang.String)) : _Bool, cast subtype: true, nullable: false
    -- written
    n1 = __sil_checkcast(n0, <java::lang::String>) @?
    n1 = __sil_checkcast(n0, <(*java::lang::String)[]>) @?
    n1 = __sil_instanceof(n0, <java::lang::String>) @?
    -- read back
    C.isString(java.lang.Object):boolean
      calls __instanceof(_, sizeof(java.lang.String)) : _Bool, cast subtype: false, nullable: false
    C.toArray(java.lang.Object):java.lang.String[]
      calls __cast(_, sizeof(java.lang.String*[_*_])) : _Bool, cast subtype: true, nullable: false
    C.toString(java.lang.Object):java.lang.String
      calls __cast(_, sizeof(java.lang.String)) : _Bool, cast subtype: true, nullable: false
    |}]


(* [__sil_checkcast] takes an expression and a type *)
let%expect_test "__sil_checkcast needs a type argument" =
  let text =
    {|
.source_language = "java"
type C = {}
define C.f(o: *java::lang::Object) : *java::lang::String {
  #entry:
    n0:*java::lang::Object = load &o
    n1 = __sil_checkcast(n0, n0)
    ret n1
}
|}
  in
  let textual_file = Textual.SourceFile.create "C.sil" in
  ( match TextualParser.parse_string textual_file text with
  | Error _ ->
      print_endline "syntax error"
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            print_endline
              ("rejected: " ^ String.strip (TextualParser.error_to_string textual_file err)) )
    | Ok {declared} ->
        List.iter declared ~f:(fun ((proc : Textual.ProcDesc.t), errs) ->
            F.printf "declared: %a@\n" Textual.QualifiedProcName.pp proc.procdecl.qualified_name ;
            List.iter errs ~f:(fun err ->
                print_endline ("  " ^ String.strip (TextualParser.error_to_string textual_file err)) ) )
    ) ) ;
  [%expect
    {|
      Textual: Type Error: expression n0 has type *java::lang::Object, while the type of all types was expected in C.sil at line 7, column 4
      Textual: Type Error: ident n1 is read before being written in C.sil at line 8, column 4
    declared: C.f
    |}]
