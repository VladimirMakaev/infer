(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The attributes of a pointer, at each level of a pointer type: the Rust frontend's references to
   references ([.rust_mut = "const" .rust_pointer = "reference" *.rust_mut = "const"
   .rust_pointer = "reference" *int]), whose outermost attributes a declaration writes as its own,
   and C pointer kinds and qualifiers on an inner pointer ([.lvalue_reference **int], [*.weak *S],
   [*.volatile *int]), survive the round trip through Textual. *)

open! IStd
module F = Format

let textual_sourcefile = Textual.SourceFile.create "levels.sil"

(* each pointer level of a SIL type: its kind, and the qualifiers of the pointer itself *)
let rec pp_levels fmt ({desc; quals} : Typ.t) =
  let flags =
    List.filter_map
      [ (Typ.is_const quals, "const")
      ; (Typ.is_reference_on_source quals, "ref")
      ; (Typ.is_volatile quals, "volatile")
      ; (Typ.is_restrict quals, "restrict") ]
      ~f:(fun (b, s) -> Option.some_if b s)
  in
  let flags = if List.is_empty flags then "" else "[" ^ String.concat ~sep:" " flags ^ "]" in
  match desc with
  | Tptr (t, kind) ->
      F.fprintf fmt "%s%s -> %a"
        ( match kind with
        | Pk_pointer ->
            "ptr"
        | Pk_lvalue_reference ->
            "lref"
        | Pk_rvalue_reference ->
            "rref"
        | Pk_objc_weak ->
            "weak"
        | _ ->
            "other" )
        flags pp_levels t
  | _ ->
      F.fprintf fmt "%a%s" (Typ.pp_full Pp.text) ({desc; quals= Typ.mk_type_quals ()} : Typ.t) flags


let translate module_ =
  match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
  | Error (_, errs) ->
      List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile)) ;
      None
  | Ok {sil= {cfg}; declared} ->
      List.iter declared ~f:(fun (_, errs) ->
          List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile)) ) ;
      Some cfg


let parse text =
  match TextualParser.parse_string textual_sourcefile text with
  | Error errs ->
      List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile)) ;
      None
  | Ok module_ ->
      Some module_


let rust_text =
  {|
.source_language = "Rust"

define f(p: .rust_mut = "mut" .rust_pointer = "reference" *int, q: .rust_mut = "const" .rust_pointer = "pointer" *.rust_mut = "mut" .rust_pointer = "pointer" *int) : void {
  local r: .rust_mut = "const" .rust_pointer = "reference" *.rust_mut = "const" .rust_pointer = "reference" *int
  #b0:
      n0:.rust_mut = "const" .rust_pointer = "reference" *.rust_mut = "const" .rust_pointer = "reference" *int = load &r
      ret null
}
|}


(* the Rust frontend puts the attributes of a declared pointer on the pointer itself, not on the
   declaration *)
let as_rust_frontend (module_ : Textual.Module.t) =
  let to_ptr ({typ; attributes} : Textual.Typ.annotated) : Textual.Typ.annotated =
    match typ with
    | Ptr (t, ptr_attrs) ->
        {typ= Ptr (t, attributes @ ptr_attrs); attributes= []}
    | _ ->
        {typ; attributes}
  in
  let decls =
    List.map module_.decls ~f:(fun (decl : Textual.Module.decl) ->
        match decl with
        | Proc pdesc ->
            let procdecl =
              { pdesc.procdecl with
                formals_types= Option.map pdesc.procdecl.formals_types ~f:(List.map ~f:to_ptr) }
            in
            Textual.Module.Proc
              { pdesc with
                procdecl
              ; locals= List.map pdesc.locals ~f:(fun (name, typ) -> (name, to_ptr typ)) }
        | decl ->
            decl )
  in
  {module_ with decls}


let levels cfg =
  F.asprintf "%t" (fun fmt ->
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          let attrs = Procdesc.get_attributes pdesc in
          List.iter attrs.formals ~f:(fun (name, typ, _) ->
              F.fprintf fmt "  formal %a: %a@\n" Mangled.pp name pp_levels typ ) ;
          List.iter attrs.locals ~f:(fun ({name; typ} : ProcAttributes.var_data) ->
              F.fprintf fmt "  local %a: %a@\n" Mangled.pp name pp_levels typ ) ;
          Procdesc.iter_instrs
            (fun _ instr ->
              match instr with
              | Sil.Load {typ} ->
                  F.fprintf fmt "  load: %a@\n" pp_levels typ
              | _ ->
                  () )
            pdesc ) )


let compare_levels ~native ~round_trip =
  if String.equal native round_trip then F.printf "same:@\n%s" native
  else F.printf "DIFFERS:@\nnative:@\n%sround trip:@\n%s" native round_trip


let%expect_test "rust: references to references, as the frontend builds them and read from text" =
  Option.iter (parse rust_text) ~f:(fun module_ ->
      match (translate (as_rust_frontend module_), translate module_) with
      | Some native, Some round_trip ->
          compare_levels ~native:(levels native) ~round_trip:(levels round_trip)
      | _ ->
          () ) ;
  [%expect
    {|
    same:
      formal p: ptr[ref] -> int
      formal q: ptr[const] -> ptr -> int
      local r: ptr[const ref] -> ptr[const ref] -> int
      load: ptr[const ref] -> ptr[const ref] -> int
    |}]


let c_sourcefile = SourceFile.create ~check_abs_path:false "levels.c"

let c_loc = Location.none c_sourcefile

(* [int*&], [S* __weak*], [int* volatile*], [int*&&] *)
let c_types : (string * Typ.t) list =
  let int_ = StdTyp.int in
  let obj = Typ.mk_struct (Typ.Name.C.from_string "S") in
  [ ("cref", Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference (Typ.mk_ptr int_))
  ; ("weak", Typ.mk_ptr (Typ.mk_ptr ~ptr_kind:Pk_objc_weak obj))
  ; ( "volatile_inner"
    , Typ.mk_ptr (Typ.mk ~quals:(Typ.mk_type_quals ~is_volatile:true ()) (Tptr (int_, Pk_pointer)))
    )
  ; ("rref", Typ.mk_ptr ~ptr_kind:Pk_rvalue_reference (Typ.mk_ptr int_)) ]


(* [g(...)] with a formal and a local of each type, each loaded once *)
let add_c_proc ?(types = c_types) cfg =
  let pname = Procname.from_string_c_fun "g" in
  let formals =
    List.map types ~f:(fun (n, t) -> (Mangled.from_string ("f_" ^ n), t, Annot.Item.empty))
  in
  let locals =
    List.map types ~f:(fun (n, t) ->
        ProcAttributes.default_var_data (Pvar.mk (Mangled.from_string ("l_" ^ n)) pname) t )
  in
  let attrs =
    { (ProcAttributes.default c_sourcefile pname) with
      is_defined= true
    ; ret_type= StdTyp.void
    ; formals
    ; locals
    ; loc= c_loc }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let start = Procdesc.create_node pdesc c_loc Start_node [] in
  let exit = Procdesc.create_node pdesc c_loc Exit_node [] in
  let loads =
    List.map types ~f:(fun (n, t) ->
        Sil.Load
          { id= Ident.create_fresh Ident.knormal
          ; e= Lvar (Pvar.mk (Mangled.from_string ("l_" ^ n)) pname)
          ; typ= t
          ; loc= c_loc } )
  in
  let body = Procdesc.create_node pdesc c_loc (Stmt_node MethodBody) loads in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let%expect_test "c: pointer kinds and qualifiers on an inner pointer" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  add_c_proc cfg ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"levels.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text ->
      Option.iter (parse text) ~f:(fun module_ ->
          Option.iter (translate module_) ~f:(fun rt ->
              compare_levels ~native:(levels cfg) ~round_trip:(levels rt) ) ) ) ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    same:
      formal f_cref: lref -> ptr -> int
      formal f_weak: ptr -> weak -> S
      formal f_volatile_inner: ptr -> ptr[volatile] -> int
      formal f_rref: rref -> ptr -> int
      local l_cref: lref -> ptr -> int
      local l_weak: ptr -> weak -> S
      local l_volatile_inner: ptr -> ptr[volatile] -> int
      local l_rref: rref -> ptr -> int
      load: lref -> ptr -> int
      load: ptr -> weak -> S
      load: ptr -> ptr[volatile] -> int
      load: rref -> ptr -> int
    |}]


(* [int const* const* const] and [int const* const&]: the [const] of each level, the outermost
   pointer's written on the declaration, which also gives that pointer its kind *)
let const_types : (string * Typ.t) list =
  let with_const desc = Typ.mk ~quals:(Typ.mk_type_quals ~is_const:true ()) desc in
  let const_ptr_to_const_int = with_const (Tptr (with_const (Tint IInt), Pk_pointer)) in
  [ ("const_levels", with_const (Tptr (const_ptr_to_const_int, Pk_pointer)))
  ; ("const_ref", Typ.mk (Tptr (const_ptr_to_const_int, Pk_lvalue_reference))) ]


let%expect_test "c: const at each pointer level, with the outermost pointer's kind" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  add_c_proc ~types:const_types cfg ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"levels.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text ->
      Option.iter (parse text) ~f:(fun module_ ->
          Option.iter (translate module_) ~f:(fun rt ->
              compare_levels ~native:(levels cfg) ~round_trip:(levels rt) ) ) ) ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    same:
      formal f_const_levels: ptr[const] -> ptr[const] -> int[const]
      formal f_const_ref: lref -> ptr[const] -> int[const]
      local l_const_levels: ptr[const] -> ptr[const] -> int[const]
      local l_const_ref: lref -> ptr[const] -> int[const]
      load: ptr[const] -> ptr[const] -> int[const]
      load: lref -> ptr[const] -> int[const]
    |}]
