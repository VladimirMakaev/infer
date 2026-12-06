(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C variadic procedure is [.variadic]: it takes at least its formals, and each extra argument as
   it is given. The [.variadic] of a Hack formal keeps its meaning: that formal receives the extra
   arguments. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "variadic.sil"

let loc = Location.dummy

let next_ident = ref 0

let fresh () =
  let id = Ident.create Ident.knormal !next_ident in
  incr next_ident ;
  id


let add_proc ?(is_clang_variadic = false) ?(body = None) cfg pname ~formals ~ret_type =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= Option.is_some body
    ; is_clang_variadic
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  Option.iter body ~f:(fun instrs ->
      let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
      let start = node Start_node [] in
      let body = node (Stmt_node MethodBody) instrs in
      let exit = node Exit_node [] in
      Procdesc.set_start_node pdesc start ;
      Procdesc.set_exit_node pdesc exit ;
      Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
      Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] )


let c_fun = Procname.from_string_c_fun

let char_ptr = Typ.mk_ptr (Typ.mk (Tint IChar))

let size_t = Typ.mk (Tint IULong)

let pp_errors errors =
  List.iter errors ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)


let print_calls cfg =
  Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc ->
      let attrs = Procdesc.get_attributes pdesc in
      printf "%a (%s%s)@\n" Procname.pp (Procdesc.get_proc_name pdesc)
        (if attrs.is_defined then "defined" else "declared")
        (if attrs.is_clang_variadic then ", variadic" else "") ;
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Call (_, Const (Cfun callee), args, _, _) ->
              printf "  calls %a(%a)@\n" Procname.pp callee
                (Pp.comma_seq (fun fmt (_, typ) -> Typ.pp_full Pp.text fmt typ))
                args
          | _ ->
              () )
        pdesc )


(* print the lines that name [keep], then read back the text, each procedure with an error captured
   as a declaration *)
let round_trip cfg ~keep =
  Ident.NameGenerator.reset () ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"variadic.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  String.split_lines text
  |> List.filter ~f:(fun line ->
      List.exists keep ~f:(fun s -> String.is_substring line ~substring:s) )
  |> List.iter ~f:(fun line ->
      print_endline
        (String.substr_replace_first line
           ~pattern:".source_file = \"DUMMY from src/base/Location.ml\" " ~with_:"" ) ) ;
  print_endline "-- read back" ;
  match TextualParser.parse_string textual_sourcefile text with
  | Error errs ->
      pp_errors errs
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
    | Error (_, errs) ->
        pp_errors errs
    | Ok {sil= {cfg}; declared} ->
        List.iter declared ~f:(fun (_, errs) -> pp_errors errs) ;
        print_calls cfg )


let%expect_test "C variadic callees and a variadic definition, called with several argument counts"
    =
  next_ident := 0 ;
  let cfg = Cfg.create () in
  (* int snprintf(char *s, size_t n, const char *fmt, ...); int printf(const char *fmt, ...);
     int sum(int n, ...) { return n; } *)
  let snprintf = c_fun "snprintf" and printf_ = c_fun "printf" and sum = c_fun "sum" in
  add_proc cfg snprintf ~is_clang_variadic:true
    ~formals:[("s", char_ptr); ("n", size_t); ("fmt", char_ptr)]
    ~ret_type:StdTyp.int ;
  add_proc cfg printf_ ~is_clang_variadic:true ~formals:[("fmt", char_ptr)] ~ret_type:StdTyp.int ;
  add_proc cfg sum ~is_clang_variadic:true
    ~body:
      (Some [Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar sum); typ= StdTyp.int; e2= Exp.one; loc}])
    ~formals:[("n", StdTyp.int)]
    ~ret_type:StdTyp.int ;
  let call callee args =
    Sil.Call ((fresh (), StdTyp.int), Exp.Const (Cfun callee), args, loc, CallFlags.default)
  in
  let null = (Exp.null, char_ptr) and zero = (Exp.zero, size_t) and one = (Exp.one, StdTyp.int) in
  let caller name instrs =
    add_proc cfg (c_fun name) ~body:(Some instrs) ~formals:[] ~ret_type:StdTyp.void
  in
  caller "calls_snprintf" [call snprintf [null; zero; null]; call snprintf [null; zero; null; one]] ;
  caller "calls_printf"
    [call printf_ [null]; call printf_ [null; one; (Exp.Const (Cfloat 0.5), StdTyp.double)]] ;
  caller "calls_sum" [call sum [one]; call sum [(Exp.int (IntLit.of_int 2), StdTyp.int); one; one]] ;
  round_trip cfg ~keep:["declare"; "define"] ;
  [%expect
    {|
    declare .variadic printf(fmt: *int<char>) : int
    declare .variadic snprintf(s: *int<char>, n: int<unsigned long>, fmt: *int<char>) : int
    declare sum(int, int, int) : int
    define .variadic sum(n: int) : int {
    define calls_sum() : void {
    define calls_snprintf() : void {
    define calls_printf() : void {
    -- read back
    calls_printf (defined)
      calls printf(char*)
      calls printf(char*,int,float)
    calls_snprintf (defined)
      calls snprintf(char*,unsigned long,char*)
      calls snprintf(char*,unsigned long,char*,int)
    calls_sum (defined)
      calls sum(int)
      calls sum(int,int,int)
    printf (declared, variadic)
    snprintf (declared, variadic)
    sum (defined, variadic)
    |}]


let%expect_test "a C variadic declaration takes at least its formals" =
  ( match
      TextualParser.parse_string textual_sourcefile
        {|
.source_language = "C"

declare .variadic f(int, *int) : int

define g(p: *int) : void {
  #b0:
      n3:*int = load &p
      n4:int = load n3
      n0 = f(1, n3)
      n1 = f(1, n3, n4, 3.0, n3)
      ret null
}

define too_few() : void {
  #b0:
      n0 = f(1)
      ret null
}
|}
    with
  | Error errs ->
      pp_errors errs
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
    | Error (_, errs) ->
        pp_errors errs
    | Ok {sil= {cfg}; declared} ->
        List.iter declared ~f:(fun (_, errs) -> pp_errors errs) ;
        print_calls cfg ) ) ;
  [%expect
    {|
    SIL: Consistency Error: function f called with 1 arguments while declared with 2 parameters in variadic.sil at line 17, column 6

    f (declared, variadic)
    g (defined)
      calls f(int,int*)
      calls f(int,int*,int,float,int*)
    too_few (declared)
    |}]


let%expect_test "the .variadic of a Hack formal still receives the extra arguments" =
  ( match
      TextualParser.parse_string textual_sourcefile
        {|
.source_language = "hack"

define f(x: int, args: .variadic int) : int {
  #entry:
    ret x
}

define g() : int {
  #entry:
    n0 = f(1)
    n1 = f(1, 2, 3)
    ret n1
}
|}
    with
  | Error errs ->
      pp_errors errs
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
    | Error (_, errs) ->
        pp_errors errs
    | Ok {sil= {cfg}; declared} ->
        List.iter declared ~f:(fun (_, errs) -> pp_errors errs) ;
        print_calls cfg ) ) ;
  [%expect {|
    f (defined)
    g (defined)
      calls f(int)
      calls f(int,int,int)
    |}]


let%expect_test "C varargs go before the return parameter that clang adds last" =
  (* struct big store(int n, ...): clang adds [__return_param] as the last formal, and a call
     passes the extra arguments before it; [&p] is typed by its local *)
  ( match
      TextualParser.parse_string textual_sourcefile
        {|
.source_language = "C"

type big = {a: int}

define .variadic store(n: int, __return_param: *big) : void {
  #b0:
      ret null
}

define caller(r: *big) : void {
  local p: *int
  #b0:
      n0:*big = load &r
      n1 = store(1, 0, n0)
      n2 = store(2, &p, 3, n0)
      ret null
}
|}
    with
  | Error errs ->
      pp_errors errs
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_sourcefile module_ with
    | Error (_, errs) ->
        pp_errors errs
    | Ok {sil= {cfg}; declared} ->
        List.iter declared ~f:(fun (_, errs) -> pp_errors errs) ;
        print_calls cfg ) ) ;
  [%expect
    {|
    caller (defined)
      calls store(int,int,big*)
      calls store(int,int**,int,big*)
    store (defined, variadic)
    |}]
