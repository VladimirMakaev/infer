(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Objective-C pointer kinds ([__weak], [__unsafe_unretained], [__autoreleasing], and the
   nonnull and nullable block pointers) are written as an attribute of their pointer: one pointer
   level, with its kind, read back as written, outermost or inner. A nullable block pointer is
   passed to [__call_objc_block] as is. *)

open! IStd
module F = Format

let textual_sourcefile = Textual.SourceFile.create "objc_kinds.sil"

let sourcefile = SourceFile.create ~check_abs_path:false "objc_kinds.m"

let loc = Location.none sourcefile

let kind_name : Typ.ptr_kind -> string = function
  | Pk_pointer ->
      "ptr"
  | Pk_lvalue_reference ->
      "lref"
  | Pk_rvalue_reference ->
      "rref"
  | Pk_objc_weak ->
      "weak"
  | Pk_objc_unsafe_unretained ->
      "unsafe_unretained"
  | Pk_objc_autoreleasing ->
      "autoreleasing"
  | Pk_objc_nonnull_block ->
      "nonnull_block"
  | Pk_objc_nullable_block ->
      "nullable_block"


(* each pointer level of a SIL type, with its kind *)
let rec pp_levels fmt ({desc} as typ : Typ.t) =
  match desc with
  | Tptr (t, kind) ->
      F.fprintf fmt "%s -> %a" (kind_name kind) pp_levels t
  | Tfun _ ->
      F.pp_print_string fmt "fun"
  | _ ->
      Typ.pp_full Pp.text fmt typ


let obj = Typ.mk_struct (Typ.Name.Objc.from_string "NSObject")

let block = Typ.mk (Tfun None)

(* each kind as the outermost pointer, and inside a pointer: [NSObject* __weak], [NSObject* __weak*]
   and so on; the block pointers point to a function type *)
let types : (string * Typ.t) list =
  List.concat_map
    Typ.
      [ ("weak", Pk_objc_weak, obj)
      ; ("unsafe_unretained", Pk_objc_unsafe_unretained, obj)
      ; ("autoreleasing", Pk_objc_autoreleasing, obj)
      ; ("nonnull_block", Pk_objc_nonnull_block, block)
      ; ("nullable_block", Pk_objc_nullable_block, block) ]
    ~f:(fun (name, ptr_kind, pointee) ->
      let ptr = Typ.mk_ptr ~ptr_kind pointee in
      [(name, ptr); (name ^ "_inner", Typ.mk_ptr ptr)] )


let pname = Procname.from_string_c_fun "kinds"

let var name = Pvar.mk (Mangled.from_string name) pname

(* [kinds(f_<kind>...)] with a local of each type, each loaded once, and the nullable block called:
   [n = load &f_nullable_block; __call_objc_block(n)] *)
let program () =
  let cfg = Cfg.create () in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; ret_type= StdTyp.void
    ; formals=
        List.map types ~f:(fun (n, t) -> (Mangled.from_string ("f_" ^ n), t, Annot.Item.empty))
    ; locals= List.map types ~f:(fun (n, t) -> ProcAttributes.default_var_data (var ("l_" ^ n)) t)
    ; loc }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let load name typ =
    let id = Ident.create_fresh Ident.knormal in
    (id, Sil.Load {id; e= Lvar (var name); typ; loc})
  in
  let loads = List.map types ~f:(fun (n, t) -> snd (load ("l_" ^ n) t)) in
  let block_typ = List.Assoc.find_exn types ~equal:String.equal "nullable_block" in
  let block_id, block_load = load "f_nullable_block" block_typ in
  let call =
    Sil.Call
      ( (Ident.create_fresh Ident.knormal, StdTyp.void)
      , Const (Cfun BuiltinDecl.__call_objc_block)
      , [(Var block_id, block_typ)]
      , loc
      , {CallFlags.default with cf_is_objc_block= true} )
  in
  let start = Procdesc.create_node pdesc loc Start_node [] in
  let body = Procdesc.create_node pdesc loc (Stmt_node MethodBody) (loads @ [block_load; call]) in
  let exit = Procdesc.create_node pdesc loc Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  cfg


let levels cfg =
  F.asprintf "%t" (fun fmt ->
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          let attrs = Procdesc.get_attributes pdesc in
          List.iter attrs.formals ~f:(fun (name, typ, _) ->
              F.fprintf fmt "  formal %a: %a@\n" Mangled.pp name pp_levels typ ) ;
          List.iter attrs.locals ~f:(fun ({name; typ} : ProcAttributes.var_data) ->
              F.fprintf fmt "  local %a: %a@\n" Mangled.pp name pp_levels typ ) ;
          Procdesc.iter_instrs
            (fun _ (instr : Sil.instr) ->
              match instr with
              | Load {typ} ->
                  F.fprintf fmt "  load: %a@\n" pp_levels typ
              | Call (_, Const (Cfun callee), args, _, _) ->
                  F.fprintf fmt "  call %a(%a)@\n" Procname.pp callee
                    (Pp.comma_seq (fun fmt (_, typ) -> pp_levels fmt typ))
                    args
              | _ ->
                  () )
            pdesc ) )


let%expect_test "Objective-C pointer kinds: one pointer level with its kind" =
  Ident.NameGenerator.reset () ;
  let cfg = program () in
  ( match TextualOfSil.to_string ~lang:C ~filename:"objc_kinds.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text -> (
      String.split_lines text
      |> List.filter ~f:(fun l -> String.is_prefix (String.strip l) ~prefix:"define")
      |> List.iter ~f:(fun l -> F.printf "%s@\n" (String.strip l)) ;
      match TextualParser.parse_string textual_sourcefile text with
      | Error errs ->
          List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile))
      | Ok module_ -> (
        match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
        | Error (_, errs) ->
            List.iter errs
              ~f:(F.printf "rejected: %a@\n" (TextualParser.pp_error textual_sourcefile))
        | Ok {sil= {cfg= rt}; declared} ->
            List.iter declared ~f:(fun ((proc : Textual.ProcDesc.t), errs) ->
                F.printf "declared: %a@\n" Textual.QualifiedProcName.pp proc.procdecl.qualified_name ;
                List.iter errs ~f:(F.printf "  %a@\n" (TextualParser.pp_error textual_sourcefile)) ) ;
            let native, round_trip = (levels cfg, levels rt) in
            if String.equal native round_trip then F.printf "same:@\n%s" native
            else F.printf "DIFFERS:@\nnative:@\n%sround trip:@\n%s" native round_trip ) ) ) ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    define kinds(f_weak: .weak *NSObject, f_weak_inner: *.weak *NSObject, f_unsafe_unretained: .unsafe_unretained *NSObject, f_unsafe_unretained_inner: *.unsafe_unretained *NSObject, f_autoreleasing: .autoreleasing *NSObject, f_autoreleasing_inner: *.autoreleasing *NSObject, f_nonnull_block: .nonnull *(fun _ -> _), f_nonnull_block_inner: *.nonnull *(fun _ -> _), f_nullable_block: .nullable *(fun _ -> _), f_nullable_block_inner: *.nullable *(fun _ -> _)) : void {
    same:
      formal f_weak: weak -> NSObject
      formal f_weak_inner: ptr -> weak -> NSObject
      formal f_unsafe_unretained: unsafe_unretained -> NSObject
      formal f_unsafe_unretained_inner: ptr -> unsafe_unretained -> NSObject
      formal f_autoreleasing: autoreleasing -> NSObject
      formal f_autoreleasing_inner: ptr -> autoreleasing -> NSObject
      formal f_nonnull_block: nonnull_block -> fun
      formal f_nonnull_block_inner: ptr -> nonnull_block -> fun
      formal f_nullable_block: nullable_block -> fun
      formal f_nullable_block_inner: ptr -> nullable_block -> fun
      local l_weak: weak -> NSObject
      local l_weak_inner: ptr -> weak -> NSObject
      local l_unsafe_unretained: unsafe_unretained -> NSObject
      local l_unsafe_unretained_inner: ptr -> unsafe_unretained -> NSObject
      local l_autoreleasing: autoreleasing -> NSObject
      local l_autoreleasing_inner: ptr -> autoreleasing -> NSObject
      local l_nonnull_block: nonnull_block -> fun
      local l_nonnull_block_inner: ptr -> nonnull_block -> fun
      local l_nullable_block: nullable_block -> fun
      local l_nullable_block_inner: ptr -> nullable_block -> fun
      load: weak -> NSObject
      load: ptr -> weak -> NSObject
      load: unsafe_unretained -> NSObject
      load: ptr -> unsafe_unretained -> NSObject
      load: autoreleasing -> NSObject
      load: ptr -> autoreleasing -> NSObject
      load: nonnull_block -> fun
      load: ptr -> nonnull_block -> fun
      load: nullable_block -> fun
      load: ptr -> nullable_block -> fun
      load: nullable_block -> fun
      call __call_objc_block(nullable_block -> fun)
    |}]


(* block_ok(blk) calls the nullable block it is given: [n = load &blk; __call_objc_block(n)].
   block_bad(blk) passes the address of its block instead, [__call_objc_block(&blk)]: a genuine
   extra pointer level, which the verifier must still reject. As the clang frontend does, the call
   gives its argument the block's function type, so [__call_objc_block] is declared taking it. *)
let block_program () =
  let cfg = Cfg.create () in
  let block_typ = Typ.mk_ptr ~ptr_kind:Pk_objc_nullable_block block in
  let add name instrs =
    let pname = Procname.from_string_c_fun name in
    let blk = Pvar.mk (Mangled.from_string "blk") pname in
    let attrs =
      { (ProcAttributes.default sourcefile pname) with
        is_defined= true
      ; ret_type= StdTyp.void
      ; formals= [(Mangled.from_string "blk", block_typ, Annot.Item.empty)]
      ; loc }
    in
    let pdesc = Cfg.create_proc_desc cfg attrs in
    let call arg typ =
      Sil.Call
        ( (Ident.create_fresh Ident.knormal, StdTyp.void)
        , Const (Cfun BuiltinDecl.__call_objc_block)
        , [(arg, typ)]
        , loc
        , {CallFlags.default with cf_is_objc_block= true} )
    in
    let start = Procdesc.create_node pdesc loc Start_node [] in
    let body = Procdesc.create_node pdesc loc (Stmt_node MethodBody) (instrs blk call) in
    let exit = Procdesc.create_node pdesc loc Exit_node [] in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
    Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]
  in
  add "block_ok" (fun blk call ->
      let id = Ident.create_fresh Ident.knormal in
      [Sil.Load {id; e= Lvar blk; typ= block_typ; loc}; call (Exp.Var id) block] ) ;
  add "block_bad" (fun blk call -> [call (Exp.Lvar blk) block]) ;
  cfg


let%expect_test "a nullable block verifies; the address of one is still a type error" =
  Ident.NameGenerator.reset () ;
  let cfg = block_program () in
  ( match TextualOfSil.to_string ~lang:C ~filename:"objc_kinds.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text -> (
      String.split_lines text
      |> List.filter ~f:(fun l ->
          let l = String.strip l in
          String.is_prefix l ~prefix:"define"
          || String.is_substring l ~substring:"__call_objc_block" )
      |> List.iter ~f:(fun l -> F.printf "%s@\n" (String.strip l)) ;
      match TextualParser.parse_string textual_sourcefile text with
      | Error errs ->
          List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile))
      | Ok module_ -> (
        match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
        | Error (_, errs) ->
            List.iter errs
              ~f:(F.printf "rejected: %a@\n" (TextualParser.pp_error textual_sourcefile))
        | Ok {sil= {cfg= rt}; declared} ->
            List.iter declared ~f:(fun ((proc : Textual.ProcDesc.t), errs) ->
                F.printf "captured as a declaration: %a@\n" Textual.QualifiedProcName.pp
                  proc.procdecl.qualified_name ;
                List.iter errs ~f:(F.printf "  %a@\n" (TextualParser.pp_error textual_sourcefile)) ) ;
            F.printf "read back:@\n%s" (levels rt) ) ) ) ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    declare __call_objc_block((fun _ -> _)) : void
    define block_ok(blk: .nullable *(fun _ -> _)) : void {
    n1 = .objc_block __call_objc_block(n0) @?
    define block_bad(blk: .nullable *(fun _ -> _)) : void {
    n2 = .objc_block __call_objc_block(&blk) @?
    captured as a declaration: block_bad
      Textual: Type Error: expression &blk has type **(fun _ -> _), while a subtype of (fun _ -> _) was expected in objc_kinds.sil at line 23, column 42

    read back:
      formal blk: nullable_block -> fun
      formal blk: nullable_block -> fun
      load: nullable_block -> fun
      call __call_objc_block(fun)
    |}]
