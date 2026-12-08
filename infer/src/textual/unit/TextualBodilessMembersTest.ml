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


(* clang lists every method of a class in its tenv entry but records attributes only for those it
   translates or that are called: [std::optional<std::unique_ptr<T>>]'s destructor finds the
   [std::unique_ptr<T>] destructor from the class, which has no attributes natively *)
let%expect_test "a declared class's destructor without attributes is listed with no procdesc" =
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv ~source_file:sourcefile
    ~methods:(List.map [move_ctor; dtor; other] ~f:Struct.mk_tenv_method)
    s
  |> ignore ;
  let cfg = Cfg.create () in
  add_user cfg ;
  (* no attributes recorded for the destructor: only the move constructor's *)
  TextualOfSil.record_bodiless_method (attributes ~move:true move_ctor) ;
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
      let destructor = Tenv.find_cpp_destructor tenv s in
      F.printf "destructor found: %a@\n" (Pp.option Procname.pp) destructor ;
      (* the constructor has its recorded attributes, the destructor none *)
      List.iter
        (Option.to_list destructor @ Tenv.find_cpp_constructor tenv s)
        ~f:(fun pname ->
          F.printf "  %a: procdesc %b@\n" Procname.pp pname (Procname.Hash.mem cfg pname) ) ) ;
  [%expect
    {|
    -- written
    declare __delete(...) : void
    declare .plain_name = "S" .move_ctor S.`S{2}`(this: *S, other: .by_value .rvalue_reference *S) : void
    declare .stored = "none" .plain_name = "~S" S.`~S(1)`(this: *S) : void
    -- read back
    S methods: S::S, S::~S
    destructor found: [Some S::~S]
      S::~S: procdesc false
      S::S: procdesc true
    |}]


(* a declaration with [.stored = "none"] is stored nowhere, neither as a procedure nor with the
   attributes of the declarations no procedure calls, even when its return or formal types carry
   annotations, which otherwise make a declaration an undefined procedure; the same declarations
   without the attribute are stored, with their annotations *)
let%expect_test "a declaration with .stored = none is stored nowhere, even annotated" =
  let text =
    {|
.source_language = "C"

declare .stored = "none" none_annotated_return() : .annot = "Nonnull" *int

declare .stored = "none" none_annotated_formal(p: .annot = "Nullable" *int) : void

declare .stored = "none" none_plain(int) : void

declare .stored = "none" none_plain_uncalled(int) : void

declare kept_annotated_return() : .annot = "Nonnull" *int

declare kept_annotated_formal(p: .annot = "Nullable" *int) : void

declare kept_plain(int) : void

declare kept_plain_uncalled(int) : void

define caller() : void {
  #entry:
    n0 = none_annotated_return()
    n1 = none_plain(0)
    n2 = kept_annotated_return()
    n3 = kept_plain(0)
    ret null
}
|}
  in
  let textual_file = Textual.SourceFile.create "stored.sil" in
  let attributes_only = Cfg.create () in
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string textual_file text in
    let* module_ =
      TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd
    in
    TextualParser.TextualFile.textual_to_sil ~attributes_only textual_file module_
    |> Result.map_error ~f:snd
  with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string textual_file err)) )
  | Ok ({cfg}, _) ->
      List.iter
        [ "none_annotated_return"
        ; "none_annotated_formal"
        ; "none_plain"
        ; "none_plain_uncalled"
        ; "kept_annotated_return"
        ; "kept_annotated_formal"
        ; "kept_plain"
        ; "kept_plain_uncalled" ] ~f:(fun name ->
          let pname = Procname.from_string_c_fun name in
          let find cfg = Procname.Hash.find_opt cfg pname in
          F.printf "%s: procdesc %b, attributes only %b@\n" name
            (Option.is_some (find cfg))
            (Option.is_some (find attributes_only)) ;
          Option.first_some (find cfg) (find attributes_only)
          |> Option.iter ~f:(fun pdesc ->
              let {ProcAttributes.ret_annots; formals} = Procdesc.get_attributes pdesc in
              F.printf "  return %a, formals [%a]@\n" Annot.Item.pp ret_annots
                (Pp.seq ~sep:"; " (fun fmt (_, _, annot) -> Annot.Item.pp fmt annot))
                formals ) ) ;
      [%expect
        {|
        none_annotated_return: procdesc false, attributes only false
        none_annotated_formal: procdesc false, attributes only false
        none_plain: procdesc false, attributes only false
        none_plain_uncalled: procdesc false, attributes only false
        kept_annotated_return: procdesc true, attributes only false
          return <_Nonnull>, formals []
        kept_annotated_formal: procdesc true, attributes only false
          return <>, formals [<_Nullable>]
        kept_plain: procdesc true, attributes only false
          return <>, formals [<>]
        kept_plain_uncalled: procdesc false, attributes only true
          return <>, formals [<>]
        |}]
