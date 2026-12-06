(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The annotations a caller gives the result of one call ([CallFlags.cf_caller_ret_annots], e.g.
   [Nullable] on an unannotated ObjC method called from Swift) are attributes of the call, before
   its callee, like the other call flags: [n = .annot = "Nullable" g()]. They survive the round trip
   through Textual. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "annots.c"

let textual_sourcefile = Textual.SourceFile.create "annots.sil"

let loc = Location.none sourcefile

let with_param : Annot.t =
  { class_name= "Size"
  ; parameters= [{name= Some "max"; value= Str "8"}; {name= None; value= Bool true}] }


let cases : (string * CallFlags.t) list =
  CallFlags.
    [ ("none", default)
    ; ("nullable", {default with cf_caller_ret_annots= [Annot.nullable]})
    ; ("with_params", {default with cf_caller_ret_annots= [with_param]})
    ; ( "nullable_injected"
      , {default with cf_caller_ret_annots= [Annot.nullable]; cf_injected_destructor= true} ) ]


let callee = Procname.from_string_c_fun "g"

(* [f_<name>()]: start -> [n = g()] -> exit, the call with the flags *)
let add_caller cfg (name, call_flags) =
  let pname = Procname.from_string_c_fun ("f_" ^ name) in
  let attrs =
    {(ProcAttributes.default sourcefile pname) with is_defined= true; ret_type= StdTyp.void; loc}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let body =
    node (Stmt_node MethodBody)
      [ Sil.Call
          ( (Ident.create_fresh Ident.knormal, Typ.mk_ptr StdTyp.int)
          , Const (Cfun callee)
          , []
          , loc
          , call_flags ) ]
  in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let calls pdesc =
  Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _ instr ->
      match instr with
      | Sil.Call (_, Const (Cfun callee), _, _, flags) ->
          F.asprintf "%a [%a]" Procname.pp callee CallFlags.pp flags :: acc
      | _ ->
          acc )
  |> List.rev


let by_name cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      (Procname.to_string (Procdesc.get_proc_name pdesc), String.concat ~sep:"; " (calls pdesc))
      :: acc )
  |> List.filter ~f:(fun (_, calls) -> not (String.is_empty calls))
  |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)


let read_back text =
  match TextualParser.parse_string textual_sourcefile text with
  | Error errs ->
      List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile)) ;
      None
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile)) ;
        None
    | Ok {sil= {cfg}; declared} ->
        List.iter declared ~f:(fun (_, errs) ->
            List.iter errs ~f:(F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile)) ) ;
        Some cfg )


let%expect_test "a call's caller_ret_annots survive the round trip" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  List.iter cases ~f:(add_caller cfg) ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"annots.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text -> (
      (* the printed calls, their idents renamed n *)
      String.split_lines text
      |> List.filter_map ~f:(fun line ->
          let line = String.strip line in
          Option.some_if
            (String.is_substring line ~substring:"= " && String.is_substring line ~substring:"g(")
            (Str.global_replace (Str.regexp "n[0-9]+") "n" line) )
      |> List.dedup_and_sort ~compare:String.compare
      |> List.iter ~f:(F.printf "%s@\n") ;
      match read_back text with
      | None ->
          ()
      | Some rt ->
          List.iter2_exn (by_name cfg) (by_name rt) ~f:(fun (name, native) (rt_name, round_trip) ->
              if String.equal name rt_name && String.equal native round_trip then
                F.printf "%s: %s@\n" name native
              else
                F.printf "%s DIFFERS: native %s; round trip %s %s@\n" name native rt_name round_trip )
      ) ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    n = .annot = "Nullable" g() @?
    n = .annot = "Size"(max = "8", true) g() @?
    n = .injected .annot = "Nullable" g() @?
    n = g() @?
    f_none: g []
    f_nullable: g [ caller_ret_annots=<_Nullable>]
    f_nullable_injected: g [ injected caller_ret_annots=<_Nullable>]
    f_with_params: g [ caller_ret_annots=<_Size(max="8", "true")>]
    |}]


let%expect_test "caller_ret_annots read from text" =
  Option.iter
    (read_back
       {|
.source_language = "C"

declare g() : *int

define f() : void {
  #b0:
      n0 = .annot = "Nullable" g()
      n1 = .injected .annot = "Size"(max = "8") g()
      n2 = g()
      ret null
}
|} )
    ~f:(fun cfg ->
      List.iter (by_name cfg) ~f:(fun (name, calls) -> F.printf "%s: %s@\n" name calls) ) ;
  [%expect
    {| f: g [ caller_ret_annots=<_Nullable>]; g [ injected caller_ret_annots=<_Size(max="8")>]; g [] |}]
