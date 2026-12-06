(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The qualifiers [volatile] and [restrict] are written before each type they qualify: a
   pointee ([*.volatile int]), an array element ([(.volatile int)[3]]), a pointer itself
   ([*.restrict *int]) and the type of a load, a store or a cast. A declaration's own type keeps
   them as its attributes, as before. Read back, each SIL type has its qualifiers again. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "qualifiers.sil"

let loc = Location.dummy

let with_quals ?(is_volatile = false) ?(is_restrict = false) (typ : Typ.t) =
  {typ with quals= Typ.mk_type_quals ~is_volatile ~is_restrict ()}


let volatile_int = with_quals ~is_volatile:true StdTyp.int

let ptr_to_volatile_int = Typ.mk_ptr volatile_int

(* a restrict pointer to int, the pointee of [**restrict_ptr] *)
let restrict_ptr = with_quals ~is_restrict:true (Typ.mk_ptr StdTyp.int)

(* void f(volatile int* p, int* restrict* q) {
     volatile int v;  volatile int a[3];
     n0 = *p;                    -- a load of a volatile int
     v = n0;                     -- a store into a volatile int
     n1 = *q;                    -- a load of a restrict pointer
     *(volatile int* )n1 = 1;    -- a cast to a pointer to volatile int
   } *)
let sil_program () =
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "f" in
  let pvar name = Pvar.mk (Mangled.from_string name) pname in
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile pname) with
        is_defined= true
      ; formals=
          [ (Mangled.from_string "p", ptr_to_volatile_int, Annot.Item.empty)
          ; (Mangled.from_string "q", Typ.mk_ptr restrict_ptr, Annot.Item.empty) ]
      ; locals=
          [ ProcAttributes.default_var_data (pvar "v") volatile_int
          ; ProcAttributes.default_var_data (pvar "a")
              (Typ.mk_array ~length:(IntLit.of_int 3) ~stride:(IntLit.of_int 4) volatile_int) ]
      ; ret_type= StdTyp.void }
  in
  let id n = Ident.create Ident.knormal n in
  let load i e typ = Sil.Load {id= id i; e; typ; loc} in
  let instrs =
    [ load 0 (Exp.Lvar (pvar "p")) ptr_to_volatile_int
    ; load 1 (Exp.Var (id 0)) volatile_int
    ; Sil.Store {e1= Exp.Lvar (pvar "v"); typ= volatile_int; e2= Exp.Var (id 1); loc}
    ; load 2 (Exp.Lvar (pvar "q")) (Typ.mk_ptr restrict_ptr)
    ; load 3 (Exp.Var (id 2)) restrict_ptr
    ; Sil.Store
        {e1= Exp.Cast (ptr_to_volatile_int, Exp.Var (id 3)); typ= volatile_int; e2= Exp.one; loc} ]
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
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


let pp_typ = Typ.pp_full Pp.text

(* every type of the procedure: its formals, its locals, and those of its loads, stores and casts *)
let types cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      let formals =
        List.map (Procdesc.get_formals pdesc) ~f:(fun (name, typ, _) ->
            F.asprintf "formal %a: %a" Mangled.pp name pp_typ typ )
      in
      let locals =
        List.map (Procdesc.get_locals pdesc) ~f:(fun {ProcAttributes.name; typ} ->
            F.asprintf "local %a: %a" Mangled.pp name pp_typ typ )
      in
      let instrs =
        Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _ (instr : Sil.instr) ->
            match instr with
            | Load {typ; e= Cast (cast, _)} | Store {typ; e1= Cast (cast, _)} ->
                F.asprintf "access %a, cast %a" pp_typ typ pp_typ cast :: acc
            | Load {typ} | Store {typ} ->
                F.asprintf "access %a" pp_typ typ :: acc
            | _ ->
                acc )
        |> List.rev
      in
      acc @ formals @ locals @ instrs )


let%expect_test "volatile and restrict are written before each type they qualify" =
  let cfg = sil_program () in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"qualifiers.sil" (Tenv.create ()) cfg
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_substring line ~substring:"volatile"
      || String.is_substring line ~substring:"restrict" )
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      let native = types cfg in
      List.iter (types back) ~f:print_endline ;
      printf "same types as captured: %b@\n" (List.equal String.equal native (types back)) ) ;
  [%expect
    {|
    define .source_file = "DUMMY from src/base/Location.ml" f(p: *.volatile int, q: *.restrict *int) : void {
    local v: .volatile int, a: (.volatile int)[3]
    n0:*.volatile int = load &p @?
    n1:.volatile int = load n0 @?
    store &v <- n1:.volatile int @?
    n2:*.restrict *int = load &q @?
    n3:.restrict *int = load n2 @?
    store __sil_cast(<*.volatile int>, n3) <- 1:.volatile int @?
    formal p: int volatile *
    formal q: int* __restrict *
    local v: int volatile
    local a: int volatile [3*4]
    access int volatile *
    access int volatile
    access int volatile
    access int* __restrict *
    access int* __restrict
    access int volatile , cast int volatile *
    same types as captured: true
    |}]


(* each position of a type takes the attributes of the type it is written before, including a
   parenthesized type after a star: [*.volatile (] is an attribute and a parenthesis, not a call *)
let%expect_test "the parser reads the qualifiers of each type" =
  let text =
    {|
.source_language = "C"

declare g(*.volatile int, .restrict *int, (fun (*.volatile int) -> void)) : void

define h(p: *.volatile *.volatile int) : void {
  local a: (.volatile int)[3], b: (*.restrict *int)[2], c: *.volatile (.volatile int)[3],
        d: *.volatile (fun (int) -> void)
  #entry:
      n0:*.volatile int = load &p
      jmp next(n0)
  #next(n1: *.volatile int):
      n2 = [n1: .volatile int]
      ret null
}
|}
  in
  match TextualParser.parse_string textual_sourcefile text with
  | Error errs ->
      pp_errors errs
  | Ok module_ ->
      F.printf "%a" (Textual.Module.pp ~show_location:false) module_ ;
      [%expect
        {|
        .source_language = "C"

        declare g(*.volatile int, .restrict *int, (fun (*.volatile int) -> void)) : void

        define h(p: *.volatile *.volatile int) : void {
          local a: (.volatile int)[3], b: (*.restrict *int)[2], c: *.volatile (.volatile int)[3], d: *.volatile (fun (int) -> void)
          #entry:
              n0:*.volatile int = load &p
              jmp next(n0)

          #next(n1: *.volatile int):
              n2 = [n1:.volatile int]
              ret null

        }
        |}]


(* the qualifiers do not change what a value is compatible with, as in C; a real mismatch is still
   reported *)
let%expect_test "a qualified type is compatible with its unqualified type" =
  let check text =
    match capture text with Error errs -> pp_errors errs | Ok _ -> print_endline "ACCEPTED"
  in
  check
    {|
.source_language = "C"

define ok(p: *int) : int {
  local v: .volatile int
  #entry:
      n0:*int = load &p
      n1:.volatile int = load n0
      store &v <- n1:int
      n2:int = load &v
      store __sil_cast(<*.volatile int>, n0) <- n2:.volatile int
      ret n2
}
|} ;
  check
    {|
.source_language = "C"

type S = {f: int}

define bad(s: *S) : void {
  local v: .volatile int
  #entry:
      n0:S = load s
      store &v <- n0:.volatile int
      ret null
}
|} ;
  [%expect
    {|
    ACCEPTED
    Textual: Type Error: expression n0 has type S, while a subtype of int was expected in qualifiers.sil at line 10, column 6
    |}]
