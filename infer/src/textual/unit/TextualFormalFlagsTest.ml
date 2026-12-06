(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend passes a class argument taken by value as a reference to a copy, so the type
   of a formal does not tell [Node&] from a by-value [Node]: the procedure's [reference_formals]
   do, and Pulse reads them (a by-value class parameter has an exact dynamic type, copies passed by
   value, smart pointer constructors). Its [const_formals] list the formals that point to a const
   value. Both must read back from Textual, for a defined procedure and for a declared one. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "formals.cpp"

let loc = Location.none sourcefile

let node_class =
  Typ.Name.Cpp.from_qual_name NoTemplate ~is_union:false (QualifiedCppName.of_list ["Node"])


let node_ref = Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference (Typ.mk_struct node_class)

let method_ name =
  Procname.ObjC_Cpp (Procname.ObjC_Cpp.make node_class name (CPPMethod (Some name)) NoTemplate [])


(* [void Node::name(Node& r, Node v, const int* c, int&& m)] *)
let attributes ~is_defined pname =
  { (ProcAttributes.default sourcefile pname) with
    is_defined
  ; ret_type= StdTyp.void
  ; loc
  ; clang_method_kind= CPP_INSTANCE
  ; formals=
      [ (Mangled.this, Typ.mk_ptr (Typ.mk_struct node_class), Annot.Item.empty)
      ; (Mangled.from_string "r", node_ref, Annot.Item.empty)
      ; (Mangled.from_string "v", node_ref, Annot.Item.empty)
      ; ( Mangled.from_string "c"
        , Typ.mk_ptr (Typ.mk ~quals:(Typ.mk_type_quals ~is_const:true ()) (Tint IInt))
        , Annot.Item.empty )
      ; ( Mangled.from_string "m"
        , Typ.mk_ptr ~ptr_kind:Pk_rvalue_reference StdTyp.int
        , Annot.Item.empty ) ]
  ; reference_formals= [1; 4]
  ; const_formals= [3] }


let pp_indices = Pp.comma_seq F.pp_print_int

let%expect_test "reference and const formals read back, for a defined and a declared procedure" =
  let cfg = Cfg.create () in
  let defined = method_ "defined" in
  let declared = method_ "declared" in
  let pdesc = Cfg.create_proc_desc cfg (attributes ~is_defined:true defined) in
  let start = Procdesc.create_node pdesc loc Start_node [] in
  let exit = Procdesc.create_node pdesc loc Exit_node [] in
  let body = Procdesc.create_node pdesc loc (Stmt_node MethodBody) [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  Cfg.create_proc_desc cfg (attributes ~is_defined:false declared) |> ignore ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"formals.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"define" || String.is_prefix line ~prefix:"declare" )
  |> List.iter ~f:(fun line ->
      (* the procedure's own name and its formal types, without the other attributes *)
      match String.lsplit2 line ~on:'(' with
      | Some (head, rest) ->
          F.printf "%s ...(%s@\n" (String.prefix head 7)
            (String.rsplit2 rest ~on:')' |> Option.value_map ~default:rest ~f:fst)
      | None ->
          () ) ;
  let textual_file = Textual.SourceFile.create "formals.sil" in
  ( match
      let open IResult.Let_syntax in
      let* module_ = TextualParser.parse_string textual_file text in
      let* module_ =
        TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd
      in
      TextualParser.TextualFile.textual_to_sil textual_file module_ |> Result.map_error ~f:snd
    with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string textual_file err)) )
  | Ok ({cfg= back}, _) ->
      Cfg.iter_sorted back ~f:(fun pdesc ->
          let attrs = Procdesc.get_attributes pdesc in
          F.printf "%s: reference_formals [%a], const_formals [%a]@\n"
            (Procname.get_method (Procdesc.get_proc_name pdesc))
            pp_indices attrs.reference_formals pp_indices attrs.const_formals ) ) ;
  [%expect
    {|
    declare ...(declared)`(this: *Node, r: .lvalue_reference *Node, v: .by_value .lvalue_reference *Node, c: .const_pointee *.constant int, m: .rvalue_reference *int
    define  ...(defined)`(this: *Node, r: .lvalue_reference *Node, v: .by_value .lvalue_reference *Node, c: .const_pointee *.constant int, m: .rvalue_reference *int
    declared: reference_formals [1,4], const_formals [3]
    defined: reference_formals [1,4], const_formals [3]
    |}]


(* in a C module every declaration gets a procdesc without a body, as clang records every callee,
   except one naming a SIL builtin, which has none natively; a builtin declared [.noreturn] keeps its
   own. Elsewhere, a declaration without facts is not translated, as before. *)
let%expect_test "a C declaration gets a procdesc, a builtin only when it is noreturn" =
  let read text =
    let textual_file = Textual.SourceFile.create "declarations.sil" in
    match
      let open IResult.Let_syntax in
      let* module_ = TextualParser.parse_string textual_file text in
      let* module_ =
        TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd
      in
      TextualParser.TextualFile.textual_to_sil textual_file module_ |> Result.map_error ~f:snd
    with
    | Error errs ->
        List.iter errs ~f:(fun err ->
            F.printf "%s@\n" (String.strip (TextualParser.error_to_string textual_file err)) )
    | Ok ({cfg}, _) ->
        F.printf "procdescs:" ;
        Cfg.iter_sorted cfg ~f:(fun pdesc ->
            F.printf " %s%s"
              (Procname.get_method (Procdesc.get_proc_name pdesc))
              (if (Procdesc.get_attributes pdesc).is_no_return then "(noreturn)" else "") ) ;
        F.printf "@\n"
  in
  read {|
.source_language = "java"
type node = {val: int}
declare cons(int) : node
|} ;
  read
    {|
.source_language = "c"
declare plain(*int) : void
declare flagged(.const_pointee *int) : void
declare __infer_assume(int) : void
|} ;
  read {|
.source_language = "c"
declare .noreturn exit(int) : void
|} ;
  [%expect {|
    procdescs:
    procdescs: flagged plain
    procdescs: exit(noreturn)
    |}]


(* a call site declares its callee with the types of its arguments: [take] gets a plain pointer
   for its [Node&&], and the receiver of [size] is a reference. [take] is declared with the kind of
   its own formal; the receiver keeps the call site's type, the type of the argument in the native
   calls, marked [.by_value] since it is not a reference formal *)
let%expect_test "a callee is declared with the pointer kinds of its own formals" =
  let cfg = Cfg.create () in
  let caller = method_ "caller" in
  let take = method_ "take" in
  let size = method_ "size" in
  let this_typ = Typ.mk_ptr (Typ.mk_struct node_class) in
  let node_rref = Typ.mk_ptr ~ptr_kind:Pk_rvalue_reference (Typ.mk_struct node_class) in
  let callee pname formals ~reference_formals =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile pname) with
        ret_type= StdTyp.void
      ; loc
      ; clang_method_kind= CPP_INSTANCE
      ; formals=
          List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
      ; reference_formals }
    |> ignore
  in
  callee take [("this", this_typ); ("other", node_rref)] ~reference_formals:[1] ;
  callee size [("this", this_typ)] ~reference_formals:[] ;
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile caller) with
        is_defined= true
      ; ret_type= StdTyp.void
      ; loc
      ; clang_method_kind= CPP_INSTANCE
      ; formals=
          [ (Mangled.this, this_typ, Annot.Item.empty)
          ; (Mangled.from_string "r", node_ref, Annot.Item.empty) ]
      ; reference_formals= [1] }
  in
  let id n = Ident.create Ident.knormal n in
  let load n name typ =
    Sil.Load {id= id n; e= Exp.Lvar (Pvar.mk (Mangled.from_string name) caller); typ; loc}
  in
  let call n callee args =
    Sil.Call ((id n, StdTyp.void), Exp.Const (Cfun callee), args, loc, CallFlags.default)
  in
  let start = Procdesc.create_node pdesc loc Start_node [] in
  let exit = Procdesc.create_node pdesc loc Exit_node [] in
  let body =
    Procdesc.create_node pdesc loc (Stmt_node MethodBody)
      [ load 1 "this" this_typ
      ; load 2 "r" node_ref
      ; call 3 take [(Exp.Var (id 1), this_typ); (Exp.Var (id 2), this_typ)]
      ; call 4 size [(Exp.Var (id 2), node_ref)] ]
  in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"kinds.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_prefix line ~prefix:"declare")
  |> List.iter ~f:(fun line ->
      (* the procedure's method name and its formal types *)
      match String.substr_index line ~pattern:"`(" with
      | Some i ->
          let head = String.prefix line i and rest = String.drop_prefix line (i + 2) in
          let name =
            String.rsplit2 head ~on:'`'
            |> Option.value_map ~default:head ~f:snd
            |> String.lsplit2 ~on:'('
            |> Option.value_map ~default:head ~f:fst
          in
          F.printf "%s(%s@\n" name
            (String.rsplit2 rest ~on:')' |> Option.value_map ~default:rest ~f:fst)
      | None ->
          () ) ;
  [%expect
    {|
    size(this: .by_value .lvalue_reference *Node
    take(this: *Node, other: .rvalue_reference *Node
    |}]
