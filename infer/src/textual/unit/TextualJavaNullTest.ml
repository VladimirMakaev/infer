(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Java [null] is a zero that SIL marks as a pointer ([IntLit.null]): it was written [0], which the
   verifier rejects where an object is expected, and read back as a plain zero, which is no longer a
   null literal for the checkers. A Java [instanceof] is SIL's [__instanceof] builtin: it was
   written as a call to a declared [__instanceof] with a type argument, which only builtins take. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let loc = Location.none sourcefile

let class_c = Typ.Name.Java.from_string "C"

let object_typ = Typ.mk_ptr (Typ.mk_struct (Typ.Name.Java.from_string "java.lang.Object"))

let string_struct = Typ.mk_struct (Typ.Name.Java.from_string "java.lang.String")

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


let return_var pname = Exp.Lvar (Pvar.get_ret_pvar pname)

let load_o pname id =
  Sil.Load {id; e= Exp.Lvar (Pvar.mk (Mangled.from_string "o") pname); typ= object_typ; loc}


(* Object returnNull() { return null; }
   boolean isNull(Object o) { return o == null; }
   boolean isString(Object o) { return o instanceof String; } *)
let program () =
  let cfg = Cfg.create () in
  let return_null = java ~ret:object_typ "returnNull" [] in
  add_proc cfg return_null ~ret_type:object_typ ~formals:[]
    [Sil.Store {e1= return_var return_null; typ= object_typ; e2= Exp.null; loc}] ;
  let is_null = java ~ret:StdTyp.boolean "isNull" [object_typ] in
  let o = Ident.create Ident.knormal 0 in
  add_proc cfg is_null ~ret_type:StdTyp.boolean
    ~formals:[("o", object_typ)]
    [ load_o is_null o
    ; Sil.Store
        {e1= return_var is_null; typ= StdTyp.boolean; e2= Exp.BinOp (Eq, Var o, Exp.null); loc} ] ;
  let is_string = java ~ret:StdTyp.boolean "isString" [object_typ] in
  let test = Ident.create Ident.knormal 1 in
  let sizeof =
    Exp.Sizeof
      { typ= string_struct
      ; nbytes= None
      ; dynamic_length= None
      ; subtype= Subtype.subtypes_instof
      ; nullable= false }
  in
  add_proc cfg is_string ~ret_type:StdTyp.boolean
    ~formals:[("o", object_typ)]
    [ load_o is_string o
    ; Sil.Call
        ( (test, StdTyp.boolean)
        , Exp.Const (Cfun BuiltinDecl.__instanceof)
        , [(Exp.Var o, object_typ); (sizeof, StdTyp.void)]
        , loc
        , CallFlags.default )
    ; Sil.Store {e1= return_var is_string; typ= StdTyp.boolean; e2= Var test; loc} ] ;
  cfg


let rec null_literals (e : Exp.t) =
  match e with
  | Const (Cint i) when IntLit.iszero i ->
      [Exp.is_null_literal e]
  | BinOp (_, e1, e2) ->
      null_literals e1 @ null_literals e2
  | _ ->
      []


(* what the checkers read: whether each zero is a null literal, and the instanceof calls *)
let print_facts cfg =
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      F.printf "%a@\n" Procname.pp_unique_id (Procdesc.get_proc_name pdesc) ;
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Store {e1= Lvar pvar; e2} when Pvar.is_return pvar ->
              List.iter (null_literals e2) ~f:(fun b ->
                  F.printf "  returns a zero, a null literal: %b@\n" b )
          | Call ((_, ret_typ), Const (Cfun callee), [_; (Sizeof {typ; subtype; nullable}, _)], _, _)
            ->
              F.printf "  calls %a(_, sizeof(%a)) : %a, instanceof subtype: %b, nullable: %b@\n"
                Procname.pp callee (Typ.pp_full Pp.text) typ (Typ.pp_full Pp.text) ret_typ
                (Subtype.equal subtype Subtype.subtypes_instof)
                nullable
          | _ ->
              () )
        pdesc ) ;
  F.print_flush ()


let%expect_test "Java null and instanceof verify and read back as the native SIL" =
  let cfg = program () in
  print_facts cfg ;
  let text =
    TextualOfSil.to_string ~lang:Java ~filename:"C.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  print_endline "-- written" ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      List.exists ["ret "; "instanceof"] ~f:(fun substring -> String.is_substring line ~substring) )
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
        List.iter declared ~f:(fun ((proc : Textual.ProcDesc.t), errs) ->
            F.printf "declared: %a@\n" Textual.QualifiedProcName.pp proc.procdecl.qualified_name ;
            List.iter errs ~f:(fun err ->
                print_endline ("  " ^ TextualParser.error_to_string textual_file err) ) ) ;
        print_facts cfg ) ) ;
  [%expect
    {|
    C.isNull(java.lang.Object):boolean
      returns a zero, a null literal: true
    C.isString(java.lang.Object):boolean
      calls __instanceof(_, sizeof(java.lang.String)) : _Bool, instanceof subtype: true, nullable: false
    C.returnNull():java.lang.Object
      returns a zero, a null literal: true
    -- written
    ret null @?
    n1 = __sil_instanceof(n0, <java::lang::String>) @?
    ret n1 @?
    ret __sil_eq(n0, null) @?
    -- read back
    C.isNull(java.lang.Object):boolean
      returns a zero, a null literal: true
    C.isString(java.lang.Object):boolean
      calls __instanceof(_, sizeof(java.lang.String)) : _Bool, instanceof subtype: true, nullable: false
    C.returnNull():java.lang.Object
      returns a zero, a null literal: true
    |}]
