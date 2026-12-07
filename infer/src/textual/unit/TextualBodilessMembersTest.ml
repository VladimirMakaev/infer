(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend stores the attributes of a C++ method without a body (an implicit destructor,
   an unused move constructor) without a procdesc, so the cfg a module is printed from does not have
   it. The analyses find a class's destructor from the class and read its attributes ([delete] skips
   it as an unknown call, [push_back] checks that the element's is implicit), and its constructors
   ([make_shared] resolves the one it calls among them, [push_back] checks that the element's copy
   and move constructors are implicit). A module declares the bodiless destructors and constructors
   of the classes it declares, and no other bodiless method. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "members.cpp"

let loc = Location.none sourcefile

let s = Typ.Name.Cpp.from_qual_name NoTemplate ~is_union:false (QualifiedCppName.of_list ["S"])

let s_ptr = Typ.mk_ptr (Typ.mk_struct s)

let meth name kind = Procname.ObjC_Cpp (Procname.ObjC_Cpp.make s name kind NoTemplate [])

let dtor = meth "~S" (CPPDestructor (Some "1"))

let move_ctor = meth "S" (CPPConstructor (Some "2"))

let other = meth "get" (CPPMethod (Some "3"))

let user = Procname.from_string_c_fun "user"

let attributes ?(implicit = false) ?(move = false) pname : ProcAttributes.t =
  { (ProcAttributes.default sourcefile pname) with
    loc
  ; ret_type= StdTyp.void
  ; clang_method_kind= ClangMethodKind.CPP_INSTANCE
  ; is_cpp_implicit= implicit
  ; is_cpp_move_ctor= move
  ; formals=
      (Mangled.from_string "this", s_ptr, Annot.Item.empty)
      ::
      ( if move then
          [ ( Mangled.from_string "other"
            , Typ.mk_ptr ~ptr_kind:Pk_rvalue_reference (Typ.mk_struct s)
            , Annot.Item.empty ) ]
        else [] ) }


(* [void user(S* x) { delete x; }], reduced: [user] names [S] by the type of its formal only *)
let add_user cfg =
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile user) with
        is_defined= true
      ; loc
      ; ret_type= StdTyp.void
      ; clang_method_kind= ClangMethodKind.C_FUNCTION
      ; formals= [(Mangled.from_string "x", s_ptr, Annot.Item.empty)] }
  in
  let start = Procdesc.create_node pdesc loc Start_node [] in
  let exit = Procdesc.create_node pdesc loc Exit_node [] in
  let n = Ident.create Ident.knormal 0 in
  let body =
    Procdesc.create_node pdesc loc (Stmt_node MethodBody)
      [ Sil.Load {id= n; e= Exp.Lvar (Pvar.mk (Mangled.from_string "x") user); typ= s_ptr; loc}
      ; Sil.Call
          ( (Ident.create Ident.knormal 1, StdTyp.void)
          , Exp.Const (Cfun BuiltinDecl.__delete)
          , [(Exp.Var n, s_ptr)]
          , loc
          , CallFlags.default ) ]
  in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let%expect_test
    "the bodiless destructor and constructor of a declared class are declared, its \
     other                  methods are not" =
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv ~source_file:sourcefile
    ~methods:(List.map [move_ctor; dtor; other] ~f:Struct.mk_tenv_method)
    s
  |> ignore ;
  let cfg = Cfg.create () in
  add_user cfg ;
  (* as the frontend stores them, without a procdesc *)
  List.iter
    [attributes ~move:true move_ctor; attributes ~implicit:true dtor; attributes other]
    ~f:TextualOfSil.record_bodiless_method ;
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:sourcefile ~filename:"members.sil" tenv cfg
    |> Option.value_exn
  in
  F.printf "-- written@\n" ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_prefix line ~prefix:"declare")
  |> List.iter ~f:(F.printf "%s@\n") ;
  F.printf "-- read back@\n" ;
  let textual_file = Textual.SourceFile.create "members.sil" in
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
  | Ok ({cfg; tenv}, _) ->
      ( match Tenv.lookup tenv s with
      | Some {methods} ->
          F.printf "S methods: %a@\n" (Pp.seq ~sep:", " Procname.pp)
            (List.map methods ~f:Struct.name_of_tenv_method)
      | None ->
          F.printf "S not read back@\n" ) ;
      F.printf "destructor found: %a@\n" (Pp.option Procname.pp) (Tenv.find_cpp_destructor tenv s) ;
      let constructors = Tenv.find_cpp_constructor tenv s in
      F.printf "constructors found: %a@\n" (Pp.seq ~sep:", " Procname.pp) constructors ;
      List.iter (dtor :: constructors) ~f:(fun pname ->
          Option.iter (Procname.Hash.find_opt cfg pname) ~f:(fun pdesc ->
              let attrs = Procdesc.get_attributes pdesc in
              F.printf "  %a: defined=%b implicit=%b move_ctor=%b@\n" Procname.pp pname
                attrs.is_defined attrs.is_cpp_implicit attrs.is_cpp_move_ctor ) ) ) ;
  [%expect
    {|
    -- written
    declare __delete(...) : void
    declare .plain_name = "S" .move_ctor S.`S{2}`(this: *S, other: .by_value .rvalue_reference *S) : void
    declare .plain_name = "~S" .implicit S.`~S(1)`(this: *S) : void
    -- read back
    S methods: S::S, S::~S
    destructor found: [Some S::~S]
    constructors found: S::S
      S::~S: defined=false implicit=true move_ctor=false
      S::S: defined=false implicit=false move_ctor=true
    |}]
