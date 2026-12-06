(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A procedure the capture only declares, such as an external callee or an implicitly declared
   library function, has no body. The Textual conversion must print it as a declaration: printed as
   a define with an empty body, it read back as a defined procedure that does nothing, which
   replaced the unknown callee in every caller's analysis, and its empty signature conflicted with
   the call sites of implicitly declared functions. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "externals.sil"

let loc = Location.dummy

let next_ident = ref 0

let fresh () =
  let id = Ident.create Ident.knormal !next_ident in
  incr next_ident ;
  id


let add_proc ?(is_clang_variadic = false) cfg pname ~is_defined ~formals ~ret_type instrs =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined
    ; is_clang_variadic
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  if is_defined then (
    let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
    let start = node Start_node [] in
    let body = node (Stmt_node MethodBody) instrs in
    let exit = node Exit_node [] in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
    Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] )


let call ret ret_typ callee args =
  Sil.Call ((ret, ret_typ), Exp.Const (Cfun callee), args, loc, CallFlags.default)


let c_fun = Procname.from_string_c_fun

let char_ptr = Typ.mk_ptr (Typ.mk (Tint IChar))

(* f(char* s) { ext(1); strlen(s); } with [int ext(int x);] declared, [strlen] implicitly declared
   (no formals, void return, as clang records it) and [int unused(int);] declared but not called *)
let sil_program () =
  next_ident := 0 ;
  let cfg = Cfg.create () in
  let f = c_fun "f" and ext = c_fun "ext" and strlen = c_fun "strlen" in
  add_proc cfg ext ~is_defined:false ~formals:[("x", StdTyp.int)] ~ret_type:StdTyp.int [] ;
  add_proc cfg strlen ~is_defined:false ~formals:[] ~ret_type:StdTyp.void [] ;
  add_proc cfg (c_fun "unused") ~is_defined:false
    ~formals:[("y", StdTyp.int)]
    ~ret_type:StdTyp.int [] ;
  let n0 = fresh () and n1 = fresh () and n2 = fresh () in
  add_proc cfg f ~is_defined:true
    ~formals:[("s", char_ptr)]
    ~ret_type:StdTyp.void
    [ call n0 StdTyp.int ext [(Exp.one, StdTyp.int)]
    ; Sil.Load {id= n1; e= Exp.Lvar (Pvar.mk (Mangled.from_string "s") f); typ= char_ptr; loc}
    ; call n2 StdTyp.int strlen [(Exp.Var n1, char_ptr)] ] ;
  cfg


let to_textual cfg =
  Ident.NameGenerator.reset () ;
  TextualOfSil.to_string ~lang:C ~filename:"externals.sil" (Tenv.create ()) cfg |> Option.value_exn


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


let print_procnames cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc -> pdesc :: acc)
  |> List.rev
  |> List.iter ~f:(fun pdesc ->
      printf "%a (%s)@\n" Procname.pp (Procdesc.get_proc_name pdesc)
        (if (Procdesc.get_attributes pdesc).is_defined then "defined" else "declared") )


let%expect_test "procedures the capture only declares are printed as declarations" =
  let cfg = sil_program () in
  let text = to_textual cfg in
  ignore ([%expect.output] : string) ;
  print_procnames cfg ;
  print_endline "-- printed" ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"declare " || String.is_prefix line ~prefix:"define " )
  |> List.iter ~f:print_endline ;
  print_endline "-- read back" ;
  (match capture text with Error errs -> pp_errors errs | Ok cfg -> print_procnames cfg) ;
  [%expect
    {|
    ext (declared)
    f (defined)
    strlen (declared)
    unused (declared)
    -- printed
    declare ext(x: int) : int
    declare strlen(*int<char>) : int
    declare unused(y: int) : int
    define .source_file = "DUMMY from src/base/Location.ml" f(s: *int<char>) : void {
    -- read back
    ext (declared)
    f (defined)
    strlen (declared)
    unused (declared)
    |}]


(* [int snprintf(char *s, size_t n, const char *fmt, ...);] called with 3 arguments in [a_three] and
   4 in [b_four]: the callee keeps its own fixed formals, declared [.variadic], so both calls
   verify; a declaration made from the 4-argument call would reject the other. *)
let%expect_test "a variadic callee is declared with its own formals" =
  next_ident := 0 ;
  let cfg = Cfg.create () in
  let snprintf = c_fun "snprintf" and size_t = Typ.mk (Tint IULong) in
  add_proc cfg snprintf ~is_clang_variadic:true ~is_defined:false
    ~formals:[("s", char_ptr); ("n", size_t); ("fmt", char_ptr)]
    ~ret_type:StdTyp.int [] ;
  let caller name args =
    let n = fresh () in
    add_proc cfg (c_fun name) ~is_defined:true
      ~formals:[("s", char_ptr)]
      ~ret_type:StdTyp.void
      [call n StdTyp.int snprintf args]
  in
  let null = (Exp.null, char_ptr) and zero = (Exp.zero, size_t) in
  caller "a_three" [null; zero; null] ;
  caller "b_four" [null; zero; null; (Exp.one, StdTyp.int)] ;
  let text = to_textual cfg in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_substring line ~substring:"snprintf")
  |> List.iter ~f:print_endline ;
  print_endline "-- read back, each procedure with an error captured as a declaration" ;
  ( match TextualParser.parse_string textual_sourcefile text with
  | Error errs ->
      pp_errors errs
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
    | Error (_, errs) ->
        pp_errors errs
    | Ok {sil= {cfg}; declared} ->
        List.iter declared ~f:(fun ((pdesc : Textual.ProcDesc.t), _) ->
            printf "declared because of an error: %a@\n" Textual.QualifiedProcName.pp
              pdesc.procdecl.qualified_name ) ;
        print_procnames cfg ) ) ;
  [%expect
    {|
    declare .variadic snprintf(s: *int<char>, n: int<unsigned long>, fmt: *int<char>) : int
          n1 = snprintf(null, 0, null, 1) @?
          n0 = snprintf(null, 0, null) @?
    -- read back, each procedure with an error captured as a declaration
    a_three (defined)
    b_four (defined)
    snprintf (declared)
    |}]
