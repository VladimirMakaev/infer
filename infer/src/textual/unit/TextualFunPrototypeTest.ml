(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A function type keeps its prototype ([fun (int) -> int]) in every position: the type of a
   function pointer or block formal, local, load and store, and the function type the clang frontend
   gives the callee argument of [__call_c_function_ptr] and [__call_objc_block]. The verifier
   accepts a function type without a prototype where one with a prototype is expected, and rejects
   two prototypes that disagree on their arity, a parameter type or the result type. *)

open! IStd
module F = Format

let textual_sourcefile = Textual.SourceFile.create "fun_proto.sil"

let sourcefile = SourceFile.create ~check_abs_path:false "fun_proto.c"

let loc = Location.none sourcefile

let fun_typ params ret = Typ.mk (Tfun (Some {params_type= params; return_type= ret}))

let int_to_int = fun_typ [StdTyp.int] StdTyp.int

let int_to_void = fun_typ [StdTyp.int] StdTyp.void

let block_typ = fun_typ [] StdTyp.void

let id () = Ident.create_fresh Ident.knormal

(* apply(fp, blk): [l = fp; n = load &fp; __call_c_function_ptr(n : int -> int, 3); m = load &blk;
   __call_objc_block(m : () -> void)]; apply_void(fp2): a function pointer of another prototype
   called through the same builtin *)
let program () =
  let cfg = Cfg.create () in
  let add name ~formals ~locals instrs =
    let pname = Procname.from_string_c_fun name in
    let var n = Pvar.mk (Mangled.from_string n) pname in
    let attrs =
      { (ProcAttributes.default sourcefile pname) with
        is_defined= true
      ; ret_type= StdTyp.void
      ; formals= List.map formals ~f:(fun (n, t) -> (Mangled.from_string n, t, Annot.Item.empty))
      ; locals= List.map locals ~f:(fun (n, t) -> ProcAttributes.default_var_data (var n) t)
      ; loc }
    in
    let pdesc = Cfg.create_proc_desc cfg attrs in
    let start = Procdesc.create_node pdesc loc Start_node [] in
    let body = Procdesc.create_node pdesc loc (Stmt_node MethodBody) (instrs var) in
    let exit = Procdesc.create_node pdesc loc Exit_node [] in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
    Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]
  in
  let call ?(block = false) builtin ret args =
    Sil.Call
      ( (id (), ret)
      , Const (Cfun builtin)
      , args
      , loc
      , {CallFlags.default with cf_is_objc_block= block} )
  in
  let fp_typ = Typ.mk_ptr int_to_int in
  let blk_typ = Typ.mk_ptr ~ptr_kind:Pk_objc_nonnull_block block_typ in
  add "apply"
    ~formals:[("fp", fp_typ); ("blk", blk_typ)]
    ~locals:[("l", fp_typ)]
    (fun var ->
      let n = id () and m = id () and k = id () in
      [ Sil.Load {id= k; e= Lvar (var "fp"); typ= fp_typ; loc}
      ; Sil.Store {e1= Lvar (var "l"); typ= fp_typ; e2= Var k; loc}
      ; Sil.Load {id= n; e= Lvar (var "fp"); typ= fp_typ; loc}
      ; call BuiltinDecl.__call_c_function_ptr StdTyp.int
          [(Var n, int_to_int); (Exp.int (IntLit.of_int 3), StdTyp.int)]
      ; Sil.Load {id= m; e= Lvar (var "blk"); typ= blk_typ; loc}
      ; call ~block:true BuiltinDecl.__call_objc_block StdTyp.void [(Var m, block_typ)] ] ) ;
  let fp2_typ = Typ.mk_ptr int_to_void in
  add "apply_void"
    ~formals:[("fp2", fp2_typ)]
    ~locals:[]
    (fun var ->
      let n = id () in
      [ Sil.Load {id= n; e= Lvar (var "fp2"); typ= fp2_typ; loc}
      ; call BuiltinDecl.__call_c_function_ptr StdTyp.void
          [(Var n, int_to_void); (Exp.int (IntLit.of_int 4), StdTyp.int)] ] ) ;
  cfg


let pp_typ = Typ.pp_full Pp.text

(* every type the procedures name: formals, locals, loads, stores and call arguments *)
let types cfg =
  F.asprintf "%t" (fun fmt ->
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          let attrs = Procdesc.get_attributes pdesc in
          F.fprintf fmt "%a:@\n" Procname.pp attrs.proc_name ;
          List.iter attrs.formals ~f:(fun (name, typ, _) ->
              F.fprintf fmt "  formal %a: %a@\n" Mangled.pp name pp_typ typ ) ;
          List.iter attrs.locals ~f:(fun ({name; typ} : ProcAttributes.var_data) ->
              F.fprintf fmt "  local %a: %a@\n" Mangled.pp name pp_typ typ ) ;
          Procdesc.iter_instrs
            (fun _ (instr : Sil.instr) ->
              match instr with
              | Load {typ} ->
                  F.fprintf fmt "  load: %a@\n" pp_typ typ
              | Store {typ} ->
                  F.fprintf fmt "  store: %a@\n" pp_typ typ
              | Call (_, Const (Cfun callee), args, _, _) ->
                  F.fprintf fmt "  call %a(%a)@\n" Procname.pp callee
                    (Pp.comma_seq (fun fmt (_, typ) -> pp_typ fmt typ))
                    args
              | _ ->
                  () )
            pdesc ) )


let translate text =
  match TextualParser.parse_string textual_sourcefile text with
  | Error errs ->
      List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile)) ;
      None
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(F.printf "rejected: %a@\n" (TextualParser.pp_error textual_sourcefile)) ;
        None
    | Ok {sil= {cfg}; declared} ->
        List.iter declared ~f:(fun ((proc : Textual.ProcDesc.t), errs) ->
            F.printf "captured as a declaration: %a@\n" Textual.QualifiedProcName.pp
              proc.procdecl.qualified_name ;
            List.iter errs ~f:(F.printf "  %a@\n" (TextualParser.pp_error textual_sourcefile)) ) ;
        Some cfg )


let%expect_test "function types keep their prototypes through the round trip" =
  Ident.NameGenerator.reset () ;
  let cfg = program () in
  ( match TextualOfSil.to_string ~lang:C ~filename:"fun_proto.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text ->
      String.split_lines text
      |> List.filter ~f:(fun l ->
          let l = String.strip l in
          String.is_prefix l ~prefix:"define"
          || String.is_prefix l ~prefix:"declare"
          || String.is_substring l ~substring:"__call_" )
      |> List.iter ~f:(fun l -> F.printf "%s@\n" (String.strip l)) ;
      Option.iter (translate text) ~f:(fun rt ->
          let native, round_trip = (types cfg, types rt) in
          if String.equal native round_trip then F.printf "same:@\n%s" native
          else F.printf "DIFFERS:@\nnative:@\n%sround trip:@\n%s" native round_trip ) ) ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    declare __call_c_function_ptr((fun _ -> _), int) : void
    declare __call_objc_block((fun _ -> _)) : void
    define apply_void(fp2: *(fun (int) -> void)) : void {
    n6 = __call_c_function_ptr(n5 : (fun (int) -> void), 4) @?
    define apply(fp: *(fun (int) -> int), blk: .nonnull *(fun () -> void)) : void {
    n4 = __call_c_function_ptr(n0 : (fun (int) -> int), 3) @?
    n3 = .objc_block __call_objc_block(n1 : (fun () -> void)) @?
    same:
    apply:
      formal fp: (_fn_ [int] -> int)(*)
      formal blk: (_fn_ [] -> void)(_Nonnull *)
      local l: (_fn_ [int] -> int)(*)
      load: (_fn_ [int] -> int)(*)
      store: (_fn_ [int] -> int)(*)
      load: (_fn_ [int] -> int)(*)
      call __call_c_function_ptr((_fn_ [int] -> int),int)
      load: (_fn_ [] -> void)(_Nonnull *)
      call __call_objc_block((_fn_ [] -> void))
    apply_void:
      formal fp2: (_fn_ [int] -> void)(*)
      load: (_fn_ [int] -> void)(*)
      call __call_c_function_ptr((_fn_ [int] -> void),int)
    |}]


(* [g] takes a pointer to an [int (int, int)] function; the actuals: the same prototype (ok), no
   prototype (ok), and prototypes that disagree on the arity, a parameter type or the result type
   (bad: a call through them would pass or return the wrong values) *)
let verifier_text =
  {|
.source_language = "C"

declare g(*(fun (int, int) -> int)) : void

define same_ok(fp: *(fun (int, int) -> int)) : void {
  #b0:
      n0:*(fun (int, int) -> int) = load &fp
      n1 = g(n0)
      ret null
}

define no_prototype_ok(fp: *(fun _ -> _)) : void {
  #b0:
      n0:*(fun _ -> _) = load &fp
      n1 = g(n0)
      ret null
}

define arity_bad(fp: *(fun (int) -> int)) : void {
  #b0:
      n0:*(fun (int) -> int) = load &fp
      n1 = g(n0)
      ret null
}

define param_bad(fp: *(fun (float, int) -> int)) : void {
  #b0:
      n0:*(fun (float, int) -> int) = load &fp
      n1 = g(n0)
      ret null
}

define result_bad(fp: *(fun (int, int) -> float)) : void {
  #b0:
      n0:*(fun (int, int) -> float) = load &fp
      n1 = g(n0)
      ret null
}
|}


let%expect_test "the verifier: no prototype matches any, disagreeing prototypes are rejected" =
  translate verifier_text |> ignore ;
  [%expect
    {|
    captured as a declaration: arity_bad
      Textual: Type Error: expression n0 has type *(fun (int) -> int), while a subtype of *(fun (int,int) -> int) was expected in fun_proto.sil at line 23, column 6

    captured as a declaration: param_bad
      Textual: Type Error: expression n0 has type *(fun (float,int) -> int), while a subtype of *(fun (int,int) -> int) was expected in fun_proto.sil at line 30, column 6

    captured as a declaration: result_bad
      Textual: Type Error: expression n0 has type *(fun (int,int) -> float), while a subtype of *(fun (int,int) -> int) was expected in fun_proto.sil at line 37, column 6
    |}]


(* a block type declared without a prototype, [void (^)()], is the prototype [(fun () -> void)]
   natively: C lets it hold a block of any parameters, by a store or as an argument, and the other
   way round; its result is still checked *)
let empty_prototype_text =
  {|
.source_language = "C"

declare take_noproto(*(fun () -> void)) : void

define store_into_noproto_ok(one: *(fun (int) -> void), any: *(fun () -> void)) : void {
  #b0:
      n0:*(fun (int) -> void) = load &one
      store &any <- n0:*(fun (int) -> void)
      ret null
}

define arg_into_noproto_ok(one: *(fun (int) -> void)) : void {
  #b0:
      n0:*(fun (int) -> void) = load &one
      n1 = take_noproto(n0)
      ret null
}

define noproto_into_prototype_ok(any: *(fun () -> void), one: *(fun (int) -> void)) : void {
  #b0:
      n0:*(fun () -> void) = load &any
      store &one <- n0:*(fun () -> void)
      ret null
}

declare take_noproto_int(*(fun () -> int)) : void

define noproto_result_bad(two: *(fun (int) -> float)) : void {
  #b0:
      n0:*(fun (int) -> float) = load &two
      n1 = take_noproto_int(n0)
      ret null
}
|}


let%expect_test "an empty prototype holds a function type of any parameters, not of any result" =
  translate empty_prototype_text |> ignore ;
  [%expect
    {|
    captured as a declaration: noproto_result_bad
      Textual: Type Error: expression n0 has type *(fun (int) -> float), while a subtype of *(fun () -> int) was expected in fun_proto.sil at line 32, column 6
    |}]


(* [use(fp)] passes its [void ( * )(const int* )] to [take], which it only declares: the declaration
   made from the call keeps the [const] of the prototype's parameter, a part of the function type,
   while it drops an actual's own [const] *)
let%expect_test "a declaration made from a call keeps the qualifiers inside a prototype" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  let const_int_ptr =
    Typ.mk_ptr (Typ.mk ~quals:(Typ.mk_type_quals ~is_const:true ()) (Tint IInt))
  in
  let fp_typ = Typ.mk_ptr (fun_typ [const_int_ptr] StdTyp.void) in
  let pname = Procname.from_string_c_fun "use" in
  let fp = Pvar.mk (Mangled.from_string "fp") pname in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; ret_type= StdTyp.void
    ; formals= [(Mangled.from_string "fp", fp_typ, Annot.Item.empty)]
    ; loc }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let n = id () in
  let instrs =
    [ Sil.Load {id= n; e= Lvar fp; typ= fp_typ; loc}
    ; Sil.Call
        ( (id (), StdTyp.void)
        , Const (Cfun (Procname.from_string_c_fun "take"))
        , [(Var n, fp_typ)]
        , loc
        , CallFlags.default ) ]
  in
  let start = Procdesc.create_node pdesc loc Start_node [] in
  let body = Procdesc.create_node pdesc loc (Stmt_node MethodBody) instrs in
  let exit = Procdesc.create_node pdesc loc Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"fun_proto.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text ->
      String.split_lines text
      |> List.filter ~f:(fun l -> String.is_prefix (String.strip l) ~prefix:"declare take")
      |> List.iter ~f:(fun l -> F.printf "%s@\n" (String.strip l)) ;
      Option.iter (translate text) ~f:(fun rt ->
          Cfg.iter_sorted rt ~f:(fun pdesc ->
              let attrs = Procdesc.get_attributes pdesc in
              if String.equal (Procname.to_string attrs.proc_name) "take" then
                List.iter attrs.formals ~f:(fun (_, typ, _) ->
                    F.printf "take formal read back: %a@\n" pp_typ typ ) ) ) ) ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    declare take(*(fun (*.constant int) -> void)) : void
    take formal read back: (_fn_ [int const *] -> void)(*)
    |}]
