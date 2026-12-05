(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* clang captures a C null pointer constant ([NULL], [(T* )0]) as a zero that SIL marks as a
   pointer ([IntLit.null]); Pulse records that a pointer was compared to null only for that
   literal. It was written [0] and read back as a plain zero, so after the round trip [p == NULL]
   was no longer a comparison to null. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "c_null.sil"

let loc = Location.dummy

let item = Typ.Name.C.from_qual_name (QualifiedCppName.of_qual_string "item")

let item_ptr = Typ.mk_ptr (Typ.mk_struct item)

let char_ptr = Typ.mk_ptr StdTyp.char

let c_fun = Procname.from_string_c_fun

let add_proc ?(is_clang_variadic = false) ?body cfg pname ~formals ~ret_type =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= Option.is_some body
    ; is_clang_variadic
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  Option.iter body ~f:(fun body ->
      let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
      let start = node Start_node [] in
      let exit = node Exit_node [] in
      Procdesc.set_start_node pdesc start ;
      Procdesc.set_exit_node pdesc exit ;
      let nodes = List.map (body pname) ~f:(fun (kind, instrs) -> node kind instrs) in
      Procdesc.node_set_succs pdesc start ~normal:[List.hd_exn nodes] ~exn:[] ;
      (* a single block, or a branch on a prune pair *)
      match nodes with
      | [body] ->
          Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]
      | [entry; then_; else_] ->
          Procdesc.node_set_succs pdesc entry ~normal:[then_; else_] ~exn:[] ;
          Procdesc.node_set_succs pdesc then_ ~normal:[exit] ~exn:[] ;
          Procdesc.node_set_succs pdesc else_ ~normal:[exit] ~exn:[]
      | _ ->
          assert false )


let ret pname e typ = Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar pname); typ; e2= e; loc}

let call ret_id ret callee args =
  Sil.Call
    ((Ident.create Ident.knormal ret_id, ret), Exp.Const (Cfun callee), args, loc, CallFlags.default)


(* int* return_null(void) { return NULL; }
   void is_null(char* p) { if (p == NULL) {...} else {...} }
   int null_to_param(void) { return takes_ptr(NULL); }
   int null_to_variadic(void) { return log_all(1, NULL); }
   unsigned long node_offset(void) { return (unsigned long)&((struct item* )0)->node; } *)
let sil_program tenv =
  Tenv.mk_struct tenv ~fields:[Struct.mk_field (Fieldname.make item "node") StdTyp.int] item
  |> ignore ;
  let cfg = Cfg.create () in
  let int_ptr = Typ.mk_ptr StdTyp.int in
  add_proc cfg (c_fun "return_null") ~formals:[] ~ret_type:int_ptr ~body:(fun pname ->
      [(Procdesc.Node.Stmt_node MethodBody, [ret pname Exp.null int_ptr])] ) ;
  let n0 = Ident.create Ident.knormal 0 in
  let p_is_null = Exp.BinOp (Eq, Var n0, Cast (char_ptr, Exp.null)) in
  add_proc cfg (c_fun "is_null")
    ~formals:[("p", char_ptr)]
    ~ret_type:StdTyp.void
    ~body:(fun pname ->
      let prune cond branch =
        let kind : Procdesc.Node.prune_node_kind =
          if branch then PruneNodeKind_TrueBranch else PruneNodeKind_FalseBranch
        in
        (Procdesc.Node.Prune_node (branch, Ik_if, kind), [Sil.Prune (cond, loc, branch, Ik_if)])
      in
      [ ( Stmt_node MethodBody
        , [Sil.Load {id= n0; e= Lvar (Pvar.mk (Mangled.from_string "p") pname); typ= char_ptr; loc}]
        )
      ; prune p_is_null true
      ; prune (Exp.UnOp (LNot, p_is_null, None)) false ] ) ;
  let takes_ptr = c_fun "takes_ptr" in
  add_proc cfg takes_ptr ~formals:[("p", char_ptr)] ~ret_type:StdTyp.int ;
  add_proc cfg (c_fun "null_to_param") ~formals:[] ~ret_type:StdTyp.int ~body:(fun pname ->
      [ ( Stmt_node MethodBody
        , [ call 1 StdTyp.int takes_ptr [(Exp.null, char_ptr)]
          ; ret pname (Var (Ident.create Ident.knormal 1)) StdTyp.int ] ) ] ) ;
  let log_all = c_fun "log_all" in
  add_proc cfg log_all ~is_clang_variadic:true ~formals:[("n", StdTyp.int)] ~ret_type:StdTyp.int ;
  add_proc cfg (c_fun "null_to_variadic") ~formals:[] ~ret_type:StdTyp.int ~body:(fun pname ->
      [ ( Stmt_node MethodBody
        , [ call 2 StdTyp.int log_all [(Exp.one, StdTyp.int); (Exp.null, char_ptr)]
          ; ret pname (Var (Ident.create Ident.knormal 2)) StdTyp.int ] ) ] ) ;
  let ulong = Typ.mk (Tint IULong) in
  add_proc cfg (c_fun "node_offset") ~formals:[] ~ret_type:ulong ~body:(fun pname ->
      let node_of_null =
        Exp.Lfield
          ({exp= Exp.null; is_implicit= false}, Fieldname.make item "node", Typ.mk_struct item)
      in
      [(Stmt_node MethodBody, [ret pname (Exp.Cast (ulong, node_of_null)) ulong])] ) ;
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


(* what Pulse reads: whether each zero of each procedure is the null literal *)
let print_zeros cfg =
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      let zeros =
        Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _ instr ->
            Sil.exps_of_instr instr
            |> List.fold ~init:acc ~f:(fun acc e ->
                let rec collect acc (e : Exp.t) =
                  match e with
                  | Const (Cint i) when IntLit.iszero i ->
                      Exp.is_null_literal e :: acc
                  | Lfield ({exp}, _, _) | Cast (_, exp) | UnOp (_, exp, _) ->
                      collect acc exp
                  | BinOp (_, e1, e2) | Lindex (e1, e2) ->
                      collect (collect acc e1) e2
                  | _ ->
                      acc
                in
                collect acc e ) )
      in
      if not (List.is_empty zeros) then
        printf "%a: null literals %a@\n" Procname.pp (Procdesc.get_proc_name pdesc)
          (Pp.seq ~sep:" " (fun fmt b -> F.pp_print_bool fmt b))
          (List.rev zeros) )


let%expect_test "a C null pointer constant is written null and reads back as the null literal" =
  let tenv = Tenv.create () in
  let cfg = sil_program tenv in
  let text = TextualOfSil.to_string ~lang:C ~filename:"c_null.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  print_zeros cfg ;
  print_endline "-- written" ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_substring line ~substring:"null"
      && not (String.is_prefix (String.strip line) ~prefix:"define") )
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  print_endline "-- read back" ;
  (match capture text with Error errs -> pp_errors errs | Ok back -> print_zeros back) ;
  [%expect
    {|
    is_null: null literals true true
    node_offset: null literals true
    null_to_param: null literals true
    null_to_variadic: null literals true
    return_null: null literals true
    -- written
    ret null @?
    n2 = log_all(1, null) @?
    n1 = takes_ptr(null) @?
    ret __sil_cast(<int<unsigned long>>, null.item.node) @?
    prune __sil_eq(n0, __sil_cast(<*int<char>>, null)) @?
    ret null @?
    prune .false __sil_lnot(__sil_eq(n0, __sil_cast(<*int<char>>, null))) @?
    ret null @?
    -- read back
    is_null: null literals true true
    node_offset: null literals true
    null_to_param: null literals true
    null_to_variadic: null literals true
    return_null: null literals true
    |}]
