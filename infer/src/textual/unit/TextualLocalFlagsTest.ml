(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The facts clang records about a local variable ([ProcAttributes.var_data]) are read by the
   analyses: liveness skips [constexpr], declared-unused and empty-POD-reference locals, Pulse runs
   the cleanup function of a [__attribute__((cleanup))] local at the end of its scope. Each fact
   that is not the default is written as an attribute of the local's declaration and read back
   unchanged. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "locals.sil"

let loc = Location.dummy

let local ?(modify_in_block = false) ?(is_constexpr = false) ?(is_declared_unused = false)
    ?(is_empty_pod_reference_only = false) ?(is_structured_binding = false)
    ?(has_cleanup_attribute = false) ?tmp_id name : ProcAttributes.var_data =
  { name= Mangled.from_string name
  ; typ= StdTyp.int
  ; modify_in_block
  ; is_constexpr
  ; is_declared_unused
  ; is_empty_pod_reference_only
  ; is_structured_binding
  ; has_cleanup_attribute
  ; tmp_id }


let locals =
  [ local "plain"
  ; local ~modify_in_block:true "block_var"
  ; local ~is_constexpr:true "constant"
  ; local ~is_declared_unused:true "unused"
  ; local ~is_empty_pod_reference_only:true "token"
  ; local ~is_structured_binding:true "binding"
  ; local ~has_cleanup_attribute:true "buf"
  ; local ~tmp_id:(Ident.create Ident.knormal 7) "tmp"
  ; local ~is_declared_unused:true ~has_cleanup_attribute:true "both" ]


let f = Procname.from_string_c_fun "f"

let sil_program () =
  let cfg = Cfg.create () in
  let attrs =
    {(ProcAttributes.default sourcefile f) with is_defined= true; locals; ret_type= StdTyp.void}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body =
    node (Stmt_node MethodBody)
      (List.map locals ~f:(fun ({name} : ProcAttributes.var_data) ->
           Sil.Store {e1= Lvar (Pvar.mk name f); typ= StdTyp.int; e2= Exp.zero; loc} ) )
  in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  cfg


let pp_errors errors =
  List.iter errors ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)


let capture text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let locals_of cfg =
  Procname.Hash.find cfg f |> Procdesc.get_locals
  |> List.sort ~compare:(fun (a : ProcAttributes.var_data) (b : ProcAttributes.var_data) ->
      Mangled.compare a.name b.name )


let same_var_data (a : ProcAttributes.var_data) (b : ProcAttributes.var_data) =
  Mangled.equal a.name b.name && Typ.equal a.typ b.typ
  && Bool.equal a.modify_in_block b.modify_in_block
  && Bool.equal a.is_constexpr b.is_constexpr
  && Bool.equal a.is_declared_unused b.is_declared_unused
  && Bool.equal a.is_empty_pod_reference_only b.is_empty_pod_reference_only
  && Bool.equal a.is_structured_binding b.is_structured_binding
  && Bool.equal a.has_cleanup_attribute b.has_cleanup_attribute
  && Option.equal Ident.equal a.tmp_id b.tmp_id


let pp_var_data fmt (v : ProcAttributes.var_data) =
  let flags =
    List.filter_map
      [ ("modify_in_block", v.modify_in_block)
      ; ("constexpr", v.is_constexpr)
      ; ("declared_unused", v.is_declared_unused)
      ; ("empty_pod_reference_only", v.is_empty_pod_reference_only)
      ; ("structured_binding", v.is_structured_binding)
      ; ("cleanup", v.has_cleanup_attribute) ]
      ~f:(fun (name, set) -> Option.some_if set name)
    @ Option.to_list (Option.map v.tmp_id ~f:(F.asprintf "tmp=%a" Ident.pp))
  in
  F.fprintf fmt "%a: [%s]" Mangled.pp v.name (String.concat ~sep:"; " flags)


let%expect_test "the flags of SIL locals are written on their declarations and read back" =
  let cfg = sil_program () in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"locals.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_substring ~substring:"local ")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      List.iter (locals_of back) ~f:(fun v -> printf "%a@\n" pp_var_data v) ;
      printf "same locals as captured: %b@\n"
        (List.equal same_var_data (locals_of back) (locals_of cfg)) ) ;
  [%expect
    {|
    local plain: int, block_var: .modify_in_block int, constant: .constexpr int, unused: .declared_unused int, token: .empty_pod_reference_only int, binding: .structured_binding int, buf: .cleanup int, tmp: .tmp = "7" int, both: .declared_unused .cleanup int
    binding: [structured_binding]
    block_var: [modify_in_block]
    both: [declared_unused; cleanup]
    buf: [cleanup]
    constant: [constexpr]
    plain: []
    tmp: [tmp=n$7]
    token: [empty_pod_reference_only]
    unused: [declared_unused]
    same locals as captured: true
    |}]


let%expect_test "a local without attributes keeps the default facts" =
  ( match
      capture
        {|
.source_language = "C"

define f() : void {
  local x: int
  #entry:
      store &x <- 0:int
      ret null
}
|}
    with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      List.iter (locals_of back) ~f:(fun v -> printf "%a@\n" pp_var_data v) ) ;
  [%expect {| x: [] |}]
