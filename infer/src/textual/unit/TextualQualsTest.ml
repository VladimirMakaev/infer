(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The qualifiers of a C type are read by the analyses: Pulse does not report a constant address
   accessed through a volatile field and does not inline a constant global with a volatile member,
   liveness skips volatile stores, and the unnecessary-copy checks read const locals. Where a type
   is declared with attributes (a field, a local, a formal, a result), its qualifiers are written as
   [.constant], [.volatile] and [.restrict] and read back unchanged. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "quals.sil"

let loc = Location.dummy

let qualified ?(is_const = false) ?(is_volatile = false) ?(is_restrict = false) (typ : Typ.t) =
  {typ with quals= Typ.mk_type_quals ~is_const ~is_volatile ~is_restrict ()}


let uint = Typ.mk (Tint IUInt)

let int_ptr = Typ.mk_ptr StdTyp.int

(* struct regs { volatile unsigned ctrl; const volatile unsigned status; int* restrict buf; int id; } *)
let regs = Typ.CStruct (QualifiedCppName.of_list ["regs"])

let fields =
  [ ("ctrl", qualified ~is_volatile:true uint)
  ; ("status", qualified ~is_const:true ~is_volatile:true uint)
  ; ("buf", qualified ~is_restrict:true int_ptr)
  ; ("id", StdTyp.int) ]


let f = Procname.from_string_c_fun "f"

let var_data name typ : ProcAttributes.var_data =
  { name= Mangled.from_string name
  ; typ
  ; modify_in_block= false
  ; is_constexpr= false
  ; is_declared_unused= false
  ; is_empty_pod_reference_only= false
  ; is_structured_binding= false
  ; has_cleanup_attribute= false
  ; tmp_id= None }


(* const int f(volatile int a, int* restrict b, int c) {
     volatile int v; const int k; int* restrict r; int plain; struct regs s; ... } *)
let formals =
  [ ("a", qualified ~is_volatile:true StdTyp.int)
  ; ("b", qualified ~is_restrict:true int_ptr)
  ; ("c", StdTyp.int) ]


let locals =
  [ ("v", qualified ~is_volatile:true StdTyp.int)
  ; ("k", qualified ~is_const:true StdTyp.int)
  ; ("r", qualified ~is_restrict:true int_ptr)
  ; ("plain", StdTyp.int)
  ; ("s", Typ.mk_struct regs) ]


let ret_type = qualified ~is_const:true StdTyp.int

let sil_program () =
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv ~source_file:sourcefile
    ~fields:(List.map fields ~f:(fun (name, typ) -> Struct.mk_field (Fieldname.make regs name) typ))
    regs
  |> ignore ;
  let cfg = Cfg.create () in
  let attrs =
    { (ProcAttributes.default sourcefile f) with
      is_defined= true
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; locals= List.map locals ~f:(fun (name, typ) -> var_data name typ)
    ; ret_type }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let lvar name = Exp.Lvar (Pvar.mk (Mangled.from_string name) f) in
  let field name =
    Exp.Lfield ({exp= lvar "s"; is_implicit= false}, Fieldname.make regs name, Typ.mk_struct regs)
  in
  let body =
    node (Stmt_node MethodBody)
      [ Sil.Store {e1= lvar "v"; typ= StdTyp.int; e2= Exp.zero; loc}
      ; Sil.Store {e1= lvar "plain"; typ= StdTyp.int; e2= Exp.zero; loc}
      ; Sil.Store {e1= field "ctrl"; typ= uint; e2= Exp.one; loc}
      ; Sil.Store {e1= field "id"; typ= StdTyp.int; e2= Exp.one; loc}
      ; Sil.Store {e1= lvar "return"; typ= StdTyp.int; e2= Exp.zero; loc} ]
  in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  (tenv, cfg)


let pp_errors errors =
  List.iter errors ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)


let capture text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({cfg; tenv} : TextualParser.TextualFile.sil), _) -> (tenv, cfg))
  |> Result.map_error ~f:snd


let pp_quals fmt (typ : Typ.t) =
  let quals =
    List.filter_map
      [ ("const", Typ.is_const typ.quals)
      ; ("volatile", Typ.is_volatile typ.quals)
      ; ("restrict", Typ.is_restrict typ.quals) ]
      ~f:(fun (name, set) -> Option.some_if set name)
  in
  F.fprintf fmt "[%s]" (String.concat ~sep:"; " quals)


(* every declared type of [f] and of [struct regs], with its name *)
let declared_types (tenv, cfg) =
  let pdesc = Procname.Hash.find cfg f in
  let fields =
    match Tenv.lookup tenv regs with
    | Some {fields} ->
        List.map fields ~f:(fun ({name; typ} : Struct.field) ->
            ("field " ^ Fieldname.get_field_name name, typ) )
    | None ->
        []
  in
  fields
  @ List.map (Procdesc.get_formals pdesc) ~f:(fun (name, typ, _) ->
      ("formal " ^ Mangled.to_string name, typ) )
  @ List.map (Procdesc.get_locals pdesc) ~f:(fun ({name; typ} : ProcAttributes.var_data) ->
      ("local " ^ Mangled.to_string name, typ) )
  @ [("result", Procdesc.get_ret_type pdesc)]


let%expect_test "the qualifiers of declared types are written as attributes and read back" =
  let ((tenv, cfg) as sil) = sil_program () in
  let text = TextualOfSil.to_string ~lang:C ~filename:"quals.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      List.exists ["type regs"; "define f"; "local "; "buf:"; "status:"; "id:"] ~f:(fun substring ->
          String.is_substring line ~substring ) )
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      let before = declared_types sil and after = declared_types back in
      List.iter after ~f:(fun (name, typ) -> printf "%s: %a@\n" name pp_quals typ) ;
      printf "same types as captured: %b@\n"
        (List.equal (fun (n1, t1) (n2, t2) -> String.equal n1 n2 && Typ.equal t1 t2) before after)
  ) ;
  [%expect
    {|
    type regs = {ctrl: .volatile int<unsigned int>;
    status: .constant .volatile int<unsigned int>;
    buf: .restrict *int; id: int}
    local v: .volatile int, k: .constant int, r: .restrict *int, plain: int, s: regs
    field ctrl: [volatile]
    field status: [const; volatile]
    field buf: [restrict]
    field id: []
    formal a: [volatile]
    formal b: [restrict]
    formal c: []
    local v: [volatile]
    local k: [const]
    local r: [restrict]
    local plain: []
    local s: []
    result: [const]
    same types as captured: true
    |}]


let%expect_test "a type declared without qualifier attributes has no qualifiers" =
  ( match
      capture
        {|
.source_language = "C"

type regs = {ctrl: int<unsigned int>; status: int<unsigned int>; buf: *int; id: int}

define f(a: int, b: *int, c: int) : int {
  local v: int, k: int, r: *int, plain: int, s: regs
  #entry:
      ret 0
}
|}
    with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      List.iter (declared_types back) ~f:(fun (name, typ) -> printf "%s: %a@\n" name pp_quals typ)
  ) ;
  [%expect
    {|
    field ctrl: []
    field status: []
    field buf: []
    field id: []
    formal a: []
    formal b: []
    formal c: []
    local v: []
    local k: []
    local r: []
    local plain: []
    local s: []
    result: []
    |}]
