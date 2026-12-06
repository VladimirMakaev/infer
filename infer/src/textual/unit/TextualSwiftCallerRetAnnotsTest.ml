(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Swift frontend (Llair2Textual) marks the result of an unannotated ObjC method [Nullable] when
   the call site treats it as an [Optional<T>]. It does so with the call attribute the other
   frontends' calls get from their call flags, [.annot = "Nullable"], so a Swift Textual dump shows
   the annotation and reading the module back gives [cf_caller_ret_annots]. *)

open! IStd
module F = Format

let textual_sourcefile = Textual.SourceFile.create "title.sil"

let parse text =
  match TextualParser.parse_string textual_sourcefile text with
  | Ok module_ ->
      Some module_
  | Error errs ->
      List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile)) ;
      None


let to_sil (module_ : Textual.Module.t) =
  match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
  | Error (_, errs) ->
      List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile)) ;
      None
  | Ok {sil= {cfg}; declared} ->
      List.iter declared ~f:(fun (_, errs) ->
          List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile)) ) ;
      Some cfg


(* what Llair2Textual does to the call of an [objc_msgSend] its bridge analysis hints: one
   [.annot = "Nullable"] attribute, unless the call has an annotation already *)
let mark_nullable (module_ : Textual.Module.t) =
  let open Textual in
  let mark (instr : Instr.t) : Instr.t =
    match instr with
    | Let ({exp= Call ({attributes} as call)} as let_)
      when String.equal (ProcName.to_string call.proc.name) "objc_msgSend"
           && not (List.exists attributes ~f:(fun attr -> Option.is_some (Attr.find_annot attr))) ->
        Let
          { let_ with
            exp= Call {call with attributes= attributes @ [Attr.mk_annot Annot.nullable.class_name]}
          }
    | instr ->
        instr
  in
  let decls =
    List.map module_.decls ~f:(function
      | Module.Proc pdesc ->
          Module.Proc
            { pdesc with
              nodes=
                List.map pdesc.nodes ~f:(fun (node : Node.t) ->
                    {node with instrs= List.map node.instrs ~f:mark} ) }
      | decl ->
          decl )
  in
  {module_ with decls}


let calls cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _ instr ->
          match instr with
          | Sil.Call (_, Const (Cfun callee), _, _, flags) ->
              F.asprintf "%a: %a [%a]" Procname.pp (Procdesc.get_proc_name pdesc) Procname.pp callee
                CallFlags.pp flags
              :: acc
          | _ ->
              acc ) )
  |> List.sort ~compare:String.compare


let%expect_test "a Swift call whose result the caller marks Nullable" =
  Option.iter
    (parse
       {|
.source_language = "Swift"

declare objc_msgSend(*__infer_swift_type<ptr_elt>, *__infer_swift_type<ptr_elt>) : *__infer_swift_type<ptr_elt>

declare bridge(*__infer_swift_type<ptr_elt>) : *__infer_swift_type<ptr_elt>

define title(api: *__infer_swift_type<ptr_elt>, sel: *__infer_swift_type<ptr_elt>) : *__infer_swift_type<ptr_elt> {
  #b0:
      n0:*__infer_swift_type<ptr_elt> = load &api
      n1:*__infer_swift_type<ptr_elt> = load &sel
      n2 = objc_msgSend(n0, n1)
      n3 = bridge(n2)
      ret n3
}
|} )
    ~f:(fun module_ ->
      let marked = mark_nullable module_ in
      (* the dump *)
      F.asprintf "%a" (Textual.Module.pp ~show_location:false) marked
      |> String.split_lines
      |> List.filter ~f:(fun line -> String.is_substring line ~substring:"objc_msgSend(n")
      |> List.iter ~f:(fun line -> F.printf "%s@\n" (String.strip line)) ;
      (* the dump read back *)
      match parse (F.asprintf "%a" (Textual.Module.pp ~show_location:false) marked) with
      | None ->
          ()
      | Some read_back ->
          Option.iter (to_sil read_back) ~f:(fun cfg -> List.iter (calls cfg) ~f:(F.printf "%s@\n")) ) ;
  [%expect
    {|
    n2 = .annot = "Nullable" objc_msgSend(n0, n1)
    title: bridge []
    title: objc_msgSend [ caller_ret_annots=<_Nullable>]
    |}]
