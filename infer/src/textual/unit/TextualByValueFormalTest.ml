(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* clang passes a C++ class by value as a reference to a copy: the formal of [sink(Box b)] has type
   [Box&] and is none of the procedure's [reference_formals], and a call gives its argument (the
   address of the copy) the type [Box]. A procedure the module only declares is declared with its
   own formal ([.by_value .lvalue_reference *Box]), not the call site's [Box], and reads back with the
   formal native has: Pulse tells an owning by-value formal (a [std::unique_ptr] an unknown callee
   takes) from both. A real reference formal [Box&] stays a reference. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let file = SourceFile.create ~check_abs_path:false "s.cpp"

let loc = {(Location.none file) with line= 3; col= 1}

let box =
  Typ.Name.Cpp.from_qual_name NoTemplate ~is_union:false (QualifiedCppName.of_qual_string "Box")


let box_t = Typ.mk_struct box

let box_ref = Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference box_t

let sink = Procname.from_string_c_fun "sink"

let keep = Procname.from_string_c_fun "keep"

let caller = Procname.from_string_c_fun "caller"

(* [void sink(Box b);] by value, [void keep(Box& b);] by reference: declared only *)
let declare cfg ?(reference_formals = []) pname =
  Cfg.create_proc_desc cfg
    { (ProcAttributes.default file pname) with
      loc
    ; formals= [(Mangled.from_string "b", box_ref, Annot.Item.empty)]
    ; reference_formals
    ; ret_type= StdTyp.void }
  |> ignore


(* [void caller(Box* p) { Box copy = p[0]; sink(copy); keep(p[0]); }]: the argument of [sink] is the
   address of its copy with the type [Box], the one of [keep] the pointer [p] with the type [Box&] *)
let define_caller cfg =
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default file caller) with
        is_defined= true
      ; loc
      ; formals= [(Mangled.from_string "p", Typ.mk_ptr box_t, Annot.Item.empty)]
      ; locals= [ProcAttributes.default_var_data (Pvar.mk (Mangled.from_string "copy") caller) box_t]
      ; ret_type= StdTyp.void }
  in
  let p = Ident.create_fresh Ident.knormal in
  let call callee arg typ =
    Sil.Call
      ( (Ident.create_fresh Ident.knormal, StdTyp.void)
      , Exp.Const (Cfun callee)
      , [(arg, typ)]
      , loc
      , CallFlags.default )
  in
  let instrs =
    [ Sil.Load
        {id= p; e= Exp.Lvar (Pvar.mk (Mangled.from_string "p") caller); typ= Typ.mk_ptr box_t; loc}
    ; call sink (Exp.Lvar (Pvar.mk (Mangled.from_string "copy") caller)) box_t
    ; call keep (Exp.Var p) box_ref ]
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let%expect_test "a class passed by value to a declared procedure reads back as native types it" =
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv box |> ignore ;
  let cfg = Cfg.create () in
  declare cfg sink ;
  declare cfg keep ~reference_formals:[0] ;
  define_caller cfg ;
  let text = TextualOfSil.to_string ~lang:C ~filename:"s.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_prefix line ~prefix:"declare")
  |> List.sort ~compare:String.compare |> List.iter ~f:print_endline ;
  let textual_file = Textual.SourceFile.create "s.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      List.iter [sink; keep] ~f:(fun pname ->
          let native = Procname.Hash.find cfg pname |> Procdesc.get_attributes in
          match Procname.Hash.find_opt back pname with
          | None ->
              printf "%a: not read back@\n" Procname.pp pname
          | Some pdesc ->
              let read = Procdesc.get_attributes pdesc in
              let types (attrs : ProcAttributes.t) =
                List.map attrs.formals ~f:(fun (_, t, _) -> t)
              in
              printf "%a: formals [%a]; reference_formals [%a]%s@\n" Procname.pp pname
                (Pp.seq ~sep:", " (Typ.pp_full Pp.text))
                (types read) (Pp.seq ~sep:", " F.pp_print_int) read.reference_formals
                ( if
                    List.equal Typ.equal (types read) (types native)
                    && List.equal Int.equal read.reference_formals native.reference_formals
                  then ""
                  else " (differs from the capture)" ) ) ;
      (* the call of [sink] keeps its argument type, the class *)
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Call (_, Const (Cfun callee), [(_, typ)], _, _) ->
              printf "call %a(%a)@\n" Procname.pp callee (Typ.pp_full Pp.text) typ
          | _ ->
              () )
        (Procname.Hash.find back caller) ) ;
  [%expect
    {|
    declare keep(b: .lvalue_reference *Box) : void @[3:1]
    declare sink(b: .by_value .lvalue_reference *Box) : void @[3:1]
    sink: formals [Box&]; reference_formals []
    keep: formals [Box&]; reference_formals [0]
    call sink(Box)
    call keep(Box&)
    |}]


(* [class Holder { static void unknown(Box b); };], declared only, and [void call_static(Box* p) {
   Box copy = p[0]; Holder::unknown(copy); }]: the static method's first formal is the class taken by
   value, [Box&], which is no receiver. It reads back as the static method native has, and its call
   keeps the argument type [Box]: Pulse does not havoc the copy an unknown callee takes by value *)
let holder =
  Typ.Name.Cpp.from_qual_name NoTemplate ~is_union:false (QualifiedCppName.of_qual_string "Holder")


let static_unknown =
  Procname.ObjC_Cpp
    (Procname.ObjC_Cpp.make holder "unknown" (CPPMethod (Some "7")) NoTemplate
       [Procname.Parameter.of_typ box_ref] )


let call_static = Procname.from_string_c_fun "call_static"

let%expect_test "a static method taking a class by value reads back as a static method" =
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv box |> ignore ;
  Tenv.mk_struct tenv holder |> ignore ;
  let cfg = Cfg.create () in
  Cfg.create_proc_desc cfg
    { (ProcAttributes.default file static_unknown) with
      loc
    ; formals= [(Mangled.from_string "b", box_ref, Annot.Item.empty)]
    ; clang_method_kind= CPP_CLASS
    ; ret_type= StdTyp.void }
  |> ignore ;
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default file call_static) with
        is_defined= true
      ; loc
      ; locals=
          [ProcAttributes.default_var_data (Pvar.mk (Mangled.from_string "copy") call_static) box_t]
      ; ret_type= StdTyp.void }
  in
  let instrs =
    [ Sil.Call
        ( (Ident.create_fresh Ident.knormal, StdTyp.void)
        , Exp.Const (Cfun static_unknown)
        , [(Exp.Lvar (Pvar.mk (Mangled.from_string "copy") call_static), box_t)]
        , loc
        , CallFlags.default ) ]
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let text = TextualOfSil.to_string ~lang:C ~filename:"s.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_prefix line ~prefix:"declare")
  |> List.iter ~f:print_endline ;
  let textual_file = Textual.SourceFile.create "s.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      ( match Procname.Hash.find_opt back static_unknown with
      | None ->
          printf "%a: not read back@\n" Procname.pp_verbose static_unknown
      | Some pdesc ->
          let read = Procdesc.get_attributes pdesc in
          printf "%a: %s method@\n" Procname.pp_verbose static_unknown
            ( match read.clang_method_kind with
            | CPP_CLASS ->
                "static"
            | CPP_INSTANCE ->
                "instance"
            | _ ->
                "other" ) ) ;
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Call (_, Const (Cfun callee), [(_, typ)], _, _) ->
              printf "call %a(%a)@\n" Procname.pp_verbose callee (Typ.pp_full Pp.text) typ
          | _ ->
              () )
        (Procname.Hash.find back call_static) ) ;
  [%expect
    {|
    declare .plain_name = "unknown" Holder.`unknown(7)`(b: .by_value .lvalue_reference *Box) : void @[3:1]
    class Holder::unknown(7): static method
    call class Holder::unknown(7)(Box)
    |}]
