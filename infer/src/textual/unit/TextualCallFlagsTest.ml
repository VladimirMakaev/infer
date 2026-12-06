(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The SIL call flags other than [virtual] are attributes of a call, before its callee
   ([n1 = .injected .assign_last f(n0)]), and a procedure the clang frontend gave a formal for the
   struct it returns is [.added_return_param]. Both survive the round trip through Textual. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "flags.c"

let textual_sourcefile = Textual.SourceFile.create "flags.sil"

let loc = Location.none sourcefile

let flags : (string * CallFlags.t) list =
  CallFlags.
    [ ("none", default)
    ; ("assign_last", {default with cf_assign_last_arg= true})
    ; ("injected", {default with cf_injected_destructor= true})
    ; ("return_null_checked", {default with cf_return_null_checked= true})
    ; ("optional_value_caught", {default with cf_optional_value_caught= true})
    ; ("interface", {default with cf_interface= true})
    ; ("objc_block", {default with cf_is_objc_block= true})
    ; ("objc_getter_setter", {default with cf_is_objc_getter_setter= true})
    ; ("injected_assign_last", {default with cf_injected_destructor= true; cf_assign_last_arg= true})
    ]


let callee = Procname.from_string_c_fun "g"

(* [f_<name>()]: start -> [n = g(); n' = __new(sizeof(int))] -> exit, both calls with the flags *)
let add_caller cfg (name, call_flags) =
  let pname = Procname.from_string_c_fun ("f_" ^ name) in
  let attrs =
    {(ProcAttributes.default sourcefile pname) with is_defined= true; ret_type= StdTyp.void; loc}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let sizeof_int =
    Exp.Sizeof
      {typ= StdTyp.int; nbytes= None; dynamic_length= None; subtype= Subtype.exact; nullable= false}
  in
  let body =
    node (Stmt_node MethodBody)
      [ Sil.Call
          ((Ident.create_fresh Ident.knormal, StdTyp.int), Const (Cfun callee), [], loc, call_flags)
      ; Sil.Call
          ( (Ident.create_fresh Ident.knormal, Typ.mk_ptr StdTyp.int)
          , Const (Cfun BuiltinDecl.__new)
          , [(sizeof_int, StdTyp.uint)]
          , loc
          , call_flags ) ]
  in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


(* [g], declared only, returning its struct through an added last formal *)
let add_callee cfg =
  let attrs =
    { (ProcAttributes.default sourcefile callee) with
      is_defined= false
    ; has_added_return_param= true
    ; ret_type= StdTyp.void
    ; loc }
  in
  Cfg.create_proc_desc cfg attrs |> ignore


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
      let attrs = Procdesc.get_attributes pdesc in
      ( Procname.to_string (Procdesc.get_proc_name pdesc)
      , F.asprintf "defined=%b added_return_param=%b calls: %s" attrs.is_defined
          attrs.has_added_return_param
          (String.concat ~sep:"; " (calls pdesc)) )
      :: acc )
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


let%expect_test "every call flag and the added return formal survive the round trip" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  add_callee cfg ;
  List.iter flags ~f:(add_caller cfg) ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"flags.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text -> (
      (* the printed calls and the declaration of g, their idents renamed n *)
      String.split_lines text
      |> List.filter_map ~f:(fun line ->
          let line = String.strip line in
          Option.some_if
            ( String.is_prefix line ~prefix:"declare g"
            || String.is_prefix line ~prefix:"declare .added_return_param"
            || (String.is_substring line ~substring:"= " && String.is_substring line ~substring:"(")
            )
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
    declare .added_return_param g() : int
    n = .assign_last .injected __new(__sil_sizeof(<int>) : int<unsigned int>) @?
    n = .assign_last .injected g() @?
    n = .assign_last __new(__sil_sizeof(<int>) : int<unsigned int>) @?
    n = .assign_last g() @?
    n = .injected __new(__sil_sizeof(<int>) : int<unsigned int>) @?
    n = .injected g() @?
    n = .interface __new(__sil_sizeof(<int>) : int<unsigned int>) @?
    n = .interface g() @?
    n = .objc_block __new(__sil_sizeof(<int>) : int<unsigned int>) @?
    n = .objc_block g() @?
    n = .objc_getter_setter __new(__sil_sizeof(<int>) : int<unsigned int>) @?
    n = .objc_getter_setter g() @?
    n = .optional_value_caught __new(__sil_sizeof(<int>) : int<unsigned int>) @?
    n = .optional_value_caught g() @?
    n = .return_null_checked __new(__sil_sizeof(<int>) : int<unsigned int>) @?
    n = .return_null_checked g() @?
    n = __new(__sil_sizeof(<int>) : int<unsigned int>) @?
    n = g() @?
    f_assign_last: defined=true added_return_param=false calls: g [ assign_last]; __new [ assign_last]
    f_injected: defined=true added_return_param=false calls: g [ injected]; __new [ injected]
    f_injected_assign_last: defined=true added_return_param=false calls: g [ assign_last injected]; __new [ assign_last injected]
    f_interface: defined=true added_return_param=false calls: g [ interface]; __new [ interface]
    f_none: defined=true added_return_param=false calls: g []; __new []
    f_objc_block: defined=true added_return_param=false calls: g [ objc_block]; __new [ objc_block]
    f_objc_getter_setter: defined=true added_return_param=false calls: g [ objc_getter_setter]; __new [ objc_getter_setter]
    f_optional_value_caught: defined=true added_return_param=false calls: g [ optional_value_caught]; __new [ optional_value_caught]
    f_return_null_checked: defined=true added_return_param=false calls: g [ return_null_checked]; __new [ return_null_checked]
    g: defined=false added_return_param=true calls:
    |}]


let print_sil_calls text =
  Option.iter (read_back text) ~f:(fun cfg ->
      List.iter (by_name cfg) ~f:(fun (name, calls) -> F.printf "%s: %s@\n" name calls) )


let%expect_test "call attributes read from text, and a file without them" =
  print_sil_calls
    {|
.source_language = "C"

declare g(int) : int

declare .added_return_param h(*int) : void

define f(x: int, r: *int) : int {
  #b0:
      n0:int = load &x
      n1 = .injected .assign_last g(n0)
      n2 = .return_null_checked .optional_value_caught g(n1)
      n3 = .objc_block .objc_getter_setter g(n2)
      n4 = h(r)
      _ = .injected g(n3)
      n5 = g(n3)
      ret n5
}
|} ;
  [%expect
    {|
    f: defined=true added_return_param=false calls: g [ assign_last injected]; g [ return_null_checked optional_value_caught]; g [ objc_block objc_getter_setter]; h []; g [ injected]; g []
    g: defined=false added_return_param=false calls:
    h: defined=false added_return_param=true calls:
    |}]


let%expect_test "an interface call keeps its virtual syntax after its attribute" =
  print_sil_calls
    {|
.source_language = "java"

type I = {}

declare I.m(*I) : int

define f(i: *I) : int {
  #b0:
      n0:*I = load &i
      n1 = .interface n0.I.m()
      ret n1
}
|} ;
  [%expect
    {| int $TOPLEVEL$CLASS$.f(I): defined=true added_return_param=false calls: int I.m() [ interface virtual] |}]


let%expect_test "an unknown call attribute is rejected" =
  print_sil_calls
    {|
.source_language = "C"

declare g() : int

define f() : int {
  #b0:
      n0 = .bogus g()
      ret n0
}
|} ;
  [%expect
    {|
    Textual: Transformation Error: unknown attribute .bogus on a call in flags.sil at line 8, column 6

    f: defined=false added_return_param=false calls:
    g: defined=false added_return_param=false calls:
    |}]


let%expect_test "attributes before an expression that is not a call are rejected" =
  print_sil_calls
    {|
.source_language = "C"

define f(x: int) : int {
  #b0:
      n0 = .injected x
      ret n0
}
|} ;
  [%expect
    {| flags.sil, line 6, column 11: SIL syntax error: attributes before an expression that is not a call |}]
