(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* clang gives a procedure the file declares but does not define the qualifiers of its own formals
   and result: [const volatile int g(const int a, volatile float b)]. A call passes values, so the
   declaration a call site makes has none of them; the procedure is declared from its call site
   with its own top-level qualifiers on each formal and on the result whose type is the call site's,
   and reads back with them, as it does without a call. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let file = SourceFile.create ~check_abs_path:false "f.cpp"

let fn = Procname.from_string_c_fun

let quals ~is_const ~is_volatile ~is_restrict ~is_reference =
  Typ.mk_type_quals_exhaustive ~is_const ~is_volatile ~is_restrict ~is_reference ()


let const = quals ~is_const:true ~is_volatile:false ~is_restrict:false ~is_reference:false

let volatile = quals ~is_const:false ~is_volatile:true ~is_restrict:false ~is_reference:false

let const_volatile = quals ~is_const:true ~is_volatile:true ~is_restrict:false ~is_reference:false

let restrict = quals ~is_const:false ~is_volatile:false ~is_restrict:true ~is_reference:false

let reference = quals ~is_const:false ~is_volatile:false ~is_restrict:false ~is_reference:true

let int = Typ.mk (Tint IInt)

let float = Typ.mk (Tfloat FFloat)

let char_ptr = Typ.mk_ptr (Typ.mk (Tint IChar))

let int_ref = Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference int

let with_quals (typ : Typ.t) quals = {typ with quals}

(* a declared procedure: its own formals and result, and the types its call site passes and gets *)
type declared =
  { pname: Procname.t
  ; formals: (string * Typ.t) list
  ; ret: Typ.t
  ; args: Typ.t list
  ; ret_at_call: Typ.t }

let declared =
  [ (* [const volatile int g(const int a, volatile float b)] *)
    { pname= fn "g"
    ; formals= [("a", with_quals int const); ("b", with_quals float volatile)]
    ; ret= with_quals int const_volatile
    ; args= [int; float]
    ; ret_at_call= int }
  ; (* [void copy(char *restrict to, char *const from)] *)
    { pname= fn "copy"
    ; formals= [("to", with_quals char_ptr restrict); ("from", with_quals char_ptr const)]
    ; ret= Typ.mk Tvoid
    ; args= [char_ptr; char_ptr]
    ; ret_at_call= Typ.mk Tvoid }
  ; (* [void set(int& r)]: clang marks the reference itself *)
    { pname= fn "set"
    ; formals= [("r", with_quals int_ref reference)]
    ; ret= Typ.mk Tvoid
    ; args= [int_ref]
    ; ret_at_call= Typ.mk Tvoid }
  ; (* [void widen(const long a)], called with an [int]: the call site's formal is not the
       procedure's, and stays as the call made it *)
    { pname= fn "widen"
    ; formals= [("a", with_quals (Typ.mk (Tint ILong)) const)]
    ; ret= Typ.mk Tvoid
    ; args= [int]
    ; ret_at_call= Typ.mk Tvoid }
  ; (* [volatile int peek(int a)], not called: declared from its own procedure *)
    { pname= fn "peek"
    ; formals= [("a", int)]
    ; ret= with_quals int volatile
    ; args= []
    ; ret_at_call= int } ]


let called =
  List.filter declared ~f:(fun {pname} -> not (String.equal (Procname.to_string pname) "peek"))


let sil_program () =
  let cfg = Cfg.create () in
  let loc = {(Location.none file) with line= 20; col= 1} in
  let caller = fn "caller" in
  let pdesc =
    Cfg.create_proc_desc cfg {(ProcAttributes.default file caller) with is_defined= true; loc}
  in
  let call {pname; args; ret_at_call} =
    Sil.Call
      ( (Ident.create_fresh Ident.knormal, ret_at_call)
      , Exp.Const (Cfun pname)
      , List.map args ~f:(fun (typ : Typ.t) ->
            match typ.desc with Tfloat _ -> (Exp.Const (Cfloat 0.), typ) | _ -> (Exp.zero, typ) )
      , loc
      , CallFlags.default )
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) (List.map called ~f:call) in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  List.iter declared ~f:(fun {pname; formals; ret} ->
      let formals =
        List.mapi formals ~f:(fun index (name, typ) ->
            (Mangled.mangled name (Int.to_string index), typ, Annot.Item.empty) )
      in
      Cfg.create_proc_desc cfg {(ProcAttributes.default file pname) with formals; ret_type= ret}
      |> ignore ) ;
  cfg


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let pp_quals fmt ({quals} : Typ.t) =
  let flags =
    List.filter_map
      [ (Typ.is_const quals, "const")
      ; (Typ.is_volatile quals, "volatile")
      ; (Typ.is_restrict quals, "restrict")
      ; (Typ.is_reference_on_source quals, "reference") ]
      ~f:(fun (has, name) -> Option.some_if has name)
  in
  F.pp_print_string fmt (if List.is_empty flags then "-" else String.concat ~sep:" " flags)


let print_quals pdesc =
  let attrs = Procdesc.get_attributes pdesc in
  printf "%a(%s) : %a@\n" Procname.pp attrs.proc_name
    ( List.map attrs.formals ~f:(fun (_, typ, _) -> F.asprintf "%a" pp_quals typ)
    |> String.concat ~sep:", " )
    pp_quals attrs.ret_type


let%expect_test "a declared procedure keeps the qualifiers of its formals and result" =
  let cfg = sil_program () in
  print_endline "native:" ;
  List.iter declared ~f:(fun {pname} -> print_quals (Procname.Hash.find cfg pname)) ;
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:file ~filename:"f.sil" (Tenv.create ()) cfg
    |> Option.value_exn
  in
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_prefix line ~prefix:"declare")
  |> List.iter ~f:print_endline ;
  let textual_file = Textual.SourceFile.create "f.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok cfg ->
      print_endline "read back:" ;
      List.iter declared ~f:(fun {pname} ->
          match Procname.Hash.find_opt cfg pname with
          | Some pdesc ->
              print_quals pdesc
          | None ->
              printf "%a: no procedure@\n" Procname.pp pname ) ) ;
  [%expect
    {|
    native:
    g(const, volatile) : const volatile
    copy(restrict, const) : -
    set(reference) : -
    widen(const) : -
    peek(-) : volatile
    declare copy(to: .restrict *int<char>, from: .constant *int<char>) : void
    declare g(a: .constant int, b: .volatile float) : .constant .volatile int
    declare peek(a: int) : .volatile int
    declare set(r: .reference .by_value .lvalue_reference *int) : void
    declare widen(a: int) : void
    read back:
    g(const, volatile) : const volatile
    copy(restrict, const) : -
    set(reference) : -
    widen(-) : -
    peek(-) : volatile
    |}]
