(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Two places where clang's SIL hands over a C++ class value where Textual's verifier expected a
   pointer, and rejected the procedure:

   - a value of a class that a builtin or a call returns, passed by value: the callee's formal is a
     [.by_value] reference to the class, and the call passes the value itself, as in
     [size_of(__infer_initializer_list(...))];

   - the load and store that replace the copy or move of a closure, and the construction of a
     [std::function] from one (CppLambdaCalls): they are typed with the types of the arguments they
     replace, the types of the addresses, const or not.

   Each procedure here is built as clang builds it, written out, verified and read back, and must
   come back with its instructions typed as they were. A class value passed to a reference that is
   not a by-value formal, and a value that is not a closure stored or loaded at the type of its
   address, are still rejected. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "class_value.sil"

let loc = Location.dummy

let cpp_class name =
  Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:false (QualifiedCppName.of_qual_string name)


let list = cpp_class "List"

let closure = cpp_class "lambda_closure:3_5e0c"

let fn = cpp_class "Fn"

let other = cpp_class "Other"

let holder = cpp_class "Holder"

let typ_of = Typ.mk_struct

let ref_to name = Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference (typ_of name)

let f_ = Fieldname.make holder "f_"

let ident i = Ident.create Ident.knormal i

let pvar pname name = Pvar.mk (Mangled.from_string name) pname

let call ret pname args = Sil.Call (ret, Exp.Const (Cfun pname), args, loc, CallFlags.default)

let fill_tenv tenv =
  List.iter [list; closure; fn; other] ~f:(fun name -> ignore (Tenv.mk_struct tenv name)) ;
  ignore (Tenv.mk_struct tenv ~fields:[Struct.mk_field f_ (typ_of closure)] holder)


(* a procedure of [cfg] with one node of [instrs] *)
let add_proc cfg pname ?(formals = []) ?(locals = []) ?(reference_formals = [])
    ?(ret_type = StdTyp.void) instrs =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; locals=
        List.map locals ~f:(fun (name, typ) ->
            ProcAttributes.default_var_data (pvar pname name) typ )
    ; reference_formals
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
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  pdesc


let make = Procname.from_string_c_fun "make"

let size = Procname.from_string_c_fun "size"

let keep = Procname.from_string_c_fun "keep"

(* [int size(List l)], whose formal clang writes [List&]; [void keep(List& r)] *)
let add_callees cfg =
  ignore (add_proc cfg size ~formals:[("l", ref_to list)] ~ret_type:StdTyp.int []) ;
  ignore (add_proc cfg keep ~formals:[("r", ref_to list)] ~reference_formals:[0] [])


(* [size(make())]: the value [make] returns is passed as it is *)
let pass_value =
  let p = Procname.from_string_c_fun "pass_value" in
  ( p
  , fun cfg ->
      add_proc cfg p
        [ call (ident 0, typ_of list) make []
        ; call (ident 1, StdTyp.int) size [(Exp.Var (ident 0), typ_of list)] ] )


(* the same value passed to a reference formal *)
let pass_value_to_reference =
  let p = Procname.from_string_c_fun "pass_value_to_reference" in
  ( p
  , fun cfg ->
      add_proc cfg p
        [ call (ident 0, typ_of list) make []
        ; call (ident 1, StdTyp.void) keep [(Exp.Var (ident 0), typ_of list)] ] )


(* [std::function f = [](){...};]: the closure, loaded at its own type, stored at the type of [&f] *)
let store_closure =
  let p = Procname.from_string_c_fun "store_closure" in
  ( p
  , fun cfg ->
      add_proc cfg p
        ~locals:[("tmp", typ_of closure); ("f", typ_of fn)]
        [ Sil.Load {id= ident 0; e= Lvar (pvar p "tmp"); typ= typ_of closure; loc}
        ; Sil.Store {e1= Lvar (pvar p "f"); typ= Typ.mk_ptr (typ_of fn); e2= Var (ident 0); loc} ]
  )


(* the same with a value that is not a closure *)
let store_other =
  let p = Procname.from_string_c_fun "store_other" in
  ( p
  , fun cfg ->
      add_proc cfg p
        ~locals:[("tmp", typ_of other); ("f", typ_of fn)]
        [ Sil.Load {id= ident 0; e= Lvar (pvar p "tmp"); typ= typ_of other; loc}
        ; Sil.Store {e1= Lvar (pvar p "f"); typ= Typ.mk_ptr (typ_of fn); e2= Var (ident 0); loc} ]
  )


(* [f_(std::move(g))] in a constructor of [Holder]: the closure [g] refers to, loaded at the type of
   [g], stored at the type of [&this->f_] *)
let move_closure =
  let p = Procname.from_string_c_fun "move_closure" in
  ( p
  , fun cfg ->
      add_proc cfg p
        ~formals:[("self", Typ.mk_ptr (typ_of holder)); ("g", ref_to closure)]
        ~reference_formals:[1]
        [ Sil.Load {id= ident 0; e= Lvar (pvar p "self"); typ= Typ.mk_ptr (typ_of holder); loc}
        ; Sil.Load {id= ident 1; e= Lvar (pvar p "g"); typ= ref_to closure; loc}
        ; Sil.Load {id= ident 2; e= Var (ident 1); typ= ref_to closure; loc}
        ; Sil.Store
            { e1= Lfield ({exp= Var (ident 0); is_implicit= false}, f_, typ_of holder)
            ; typ= Typ.mk_ptr (typ_of closure)
            ; e2= Var (ident 2)
            ; loc } ] )


(* [f_(g)] in a constructor of [Holder] where [g] is a const reference: the same load and store,
   typed with the const closure *)
let copy_const_closure =
  let p = Procname.from_string_c_fun "copy_const_closure" in
  let const_ref =
    Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference
      (Typ.mk ~quals:(Typ.mk_type_quals ~is_const:true ()) (Tstruct closure))
  in
  ( p
  , fun cfg ->
      add_proc cfg p
        ~formals:[("self", Typ.mk_ptr (typ_of holder)); ("g", const_ref)]
        ~reference_formals:[1]
        [ Sil.Load {id= ident 0; e= Lvar (pvar p "self"); typ= Typ.mk_ptr (typ_of holder); loc}
        ; Sil.Load {id= ident 1; e= Lvar (pvar p "g"); typ= const_ref; loc}
        ; Sil.Load {id= ident 2; e= Var (ident 1); typ= const_ref; loc}
        ; Sil.Store
            { e1= Lfield ({exp= Var (ident 0); is_implicit= false}, f_, typ_of holder)
            ; typ= Typ.mk_ptr (typ_of closure)
            ; e2= Var (ident 2)
            ; loc } ] )


(* the same load of a reference to a class that is not a closure *)
let load_other_at_address_type =
  let p = Procname.from_string_c_fun "load_other_at_address_type" in
  ( p
  , fun cfg ->
      add_proc cfg p
        ~formals:[("g", ref_to other)]
        ~reference_formals:[0]
        [ Sil.Load {id= ident 1; e= Lvar (pvar p "g"); typ= ref_to other; loc}
        ; Sil.Load {id= ident 2; e= Var (ident 1); typ= ref_to other; loc} ] )


let capture text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let instrs pdesc =
  Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _node instr -> instr :: acc) |> List.rev


(* the instruction as SIL prints it, with its types *)
let typed_text instr = F.asprintf "%a" (Sil.pp_instr ~print_types:true Pp.text) instr

(* writes out [proc] and the callees, verifies and reads them back: the errors, or the instructions
   of [proc] read back and whether each is typed as clang typed it *)
let round_trip (pname, add) =
  let tenv = Tenv.create () in
  fill_tenv tenv ;
  let cfg = Cfg.create () in
  add_callees cfg ;
  let captured = instrs (add cfg) in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"class_value.sil" tenv cfg |> Option.value_exn
  in
  match capture text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)
  | Ok cfg -> (
    match Procname.Hash.find_opt cfg pname with
    | None ->
        print_endline "not read back"
    | Some pdesc ->
        let back = instrs pdesc in
        List.iter back ~f:(fun instr ->
            let text = typed_text instr in
            printf "%s  [as captured: %b]@\n" text
              (List.exists captured ~f:(fun captured -> String.equal text (typed_text captured))) )
    )


let%expect_test "a class value passed by value comes back as passed" =
  round_trip pass_value ;
  [%expect
    {|
    n$0=_fun_make() [line -1]  [as captured: true]
    n$1=_fun_size(n$0:List) [line -1]  [as captured: true]
    |}]


let%expect_test "a class value passed to a reference formal is still rejected" =
  round_trip pass_value_to_reference ;
  [%expect
    {| Textual: Type Error: expression n0 has type List, while a subtype of *List was expected in class_value.sil at line 26, column 6 |}]


let%expect_test "a closure stored into a std::function comes back as stored" =
  round_trip store_closure ;
  [%expect
    {|
    n$0=*&tmp:lambda_closure:3_5e0c [line -1]  [as captured: true]
    *&f:Fn*=n$0 [line -1]  [as captured: true]
    |}]


let%expect_test "a value that is not a closure stored at the type of its address is still rejected"
    =
  round_trip store_other ;
  [%expect
    {|
    Textual: Type Error: expression n0 has type Other, while a subtype of *Fn was expected in class_value.sil at line 21, column 6
    Textual: Type Error: expression &f has type *Fn, while a supertype of **Fn was expected in class_value.sil at line 21, column 13
    |}]


let%expect_test "a closure moved into a field comes back as moved" =
  round_trip move_closure ;
  [%expect
    {|
    n$0=*&self:Holder* [line -1]  [as captured: true]
    n$1=*&g:lambda_closure:3_5e0c& [line -1]  [as captured: true]
    n$2=*n$1:lambda_closure:3_5e0c& [line -1]  [as captured: true]
    *n$0.f_:lambda_closure:3_5e0c*=n$2 [line -1]  [as captured: true]
    |}]


let%expect_test "a closure copied from a const reference comes back as copied" =
  round_trip copy_const_closure ;
  [%expect
    {|
    n$0=*&self:Holder* [line -1]  [as captured: true]
    n$1=*&g:lambda_closure:3_5e0c const & [line -1]  [as captured: true]
    n$2=*n$1:lambda_closure:3_5e0c const & [line -1]  [as captured: true]
    *n$0.f_:lambda_closure:3_5e0c*=n$2 [line -1]  [as captured: true]
    |}]


let%expect_test "a value that is not a closure loaded at the type of its address is still rejected"
    =
  round_trip load_other_at_address_type ;
  [%expect
    {| Textual: Type Error: expression n1 has type .lvalue_reference *Other, while a subtype of *.lvalue_reference *Other was expected in class_value.sil at line 24, column 6 |}]
