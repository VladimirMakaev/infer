(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The qualifiers [const] ([.constant]), [volatile] and [restrict] are written before each type
   they qualify: a pointee ([*.volatile int]), an array element ([(.volatile int)[3]]), a pointer
   itself ([*.restrict *int]) and the type of a load, a store or a cast. A declaration's own type keeps
   them as its attributes, as before. Read back, each SIL type has its qualifiers again. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "qualifiers.sil"

let loc = Location.dummy

let with_quals ?(is_const = false) ?(is_volatile = false) ?(is_restrict = false) (typ : Typ.t) =
  {typ with quals= Typ.mk_type_quals ~is_const ~is_volatile ~is_restrict ()}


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


let const_int = with_quals ~is_const:true StdTyp.int

(* int g(const int* p, int* const q, const int c[2]) {
     n0 = *p;   -- a load of a const int
     n1 = q;    -- a load of a const pointer
     return n0;
   } *)
let sil_const_program () =
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "g" in
  let pvar name = Pvar.mk (Mangled.from_string name) pname in
  let const_ptr = with_quals ~is_const:true (Typ.mk_ptr StdTyp.int) in
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile pname) with
        is_defined= true
      ; formals=
          [ (Mangled.from_string "p", Typ.mk_ptr const_int, Annot.Item.empty)
          ; (Mangled.from_string "q", const_ptr, Annot.Item.empty)
          ; ( Mangled.from_string "c"
            , Typ.mk_ptr
                (Typ.mk_array ~length:(IntLit.of_int 2) ~stride:(IntLit.of_int 4) const_int)
            , Annot.Item.empty ) ]
      ; ret_type= StdTyp.int }
  in
  let id n = Ident.create Ident.knormal n in
  let load i e typ = Sil.Load {id= id i; e; typ; loc} in
  let instrs =
    [ load 0 (Exp.Lvar (pvar "p")) (Typ.mk_ptr const_int)
    ; load 1 (Exp.Var (id 0)) const_int
    ; load 2 (Exp.Lvar (pvar "q")) const_ptr
    ; Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar pname); typ= StdTyp.int; e2= Exp.Var (id 1); loc}
    ]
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


let%expect_test "const is written before each type it qualifies" =
  let cfg = sil_const_program () in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"qualifiers.sil" (Tenv.create ()) cfg
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_substring line ~substring:"constant")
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
    define .source_file = "DUMMY from src/base/Location.ml" g(p: *.constant int, q: .constant *int, c: *(.constant int)[2]) : int {
    n0:*.constant int = load &p @?
    n1:.constant int = load n0 @?
    n2:.constant *int = load &q @?
    formal p: int const *
    formal q: int* const
    formal c: int const [2*4](*)
    access int const *
    access int const
    access int* const
    access int
    same types as captured: true
    |}]


(* void take(int* p);  void look(const int* p);  void peek(const int* p);
   void caller(const int* c, int* m) { take((int* )c); look(m); peek(m), passed as a reference; }
   A callee without a definition is declared from its call site: the argument's [const] is not the
   formal's, and the callee's own formals give it back *)
let%expect_test "a call site declares its callee with the callee's own const" =
  let cfg = Cfg.create () in
  let declare name formal_typ =
    let pname = Procname.from_string_c_fun name in
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile pname) with
        formals= [(Mangled.from_string "p", formal_typ, Annot.Item.empty)]
      ; ret_type= StdTyp.void }
    |> ignore ;
    pname
  in
  let take = declare "take" (Typ.mk_ptr StdTyp.int) in
  let look = declare "look" (Typ.mk_ptr const_int) in
  (* [peek(const int* p)] called with a reference: a const pointee through a pointer is not one
     through a reference *)
  let peek = declare "peek" (Typ.mk_ptr const_int) in
  let int_ref = Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference StdTyp.int in
  let pname = Procname.from_string_c_fun "caller" in
  let pvar name = Pvar.mk (Mangled.from_string name) pname in
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile pname) with
        is_defined= true
      ; formals=
          [ (Mangled.from_string "c", Typ.mk_ptr const_int, Annot.Item.empty)
          ; (Mangled.from_string "m", Typ.mk_ptr StdTyp.int, Annot.Item.empty) ]
      ; ret_type= StdTyp.void }
  in
  let id n = Ident.create Ident.knormal n in
  let call ret callee arg typ =
    Sil.Call ((id ret, StdTyp.void), Exp.Const (Cfun callee), [(arg, typ)], loc, CallFlags.default)
  in
  let instrs =
    [ Sil.Load {id= id 0; e= Exp.Lvar (pvar "c"); typ= Typ.mk_ptr const_int; loc}
    ; call 1 take (Exp.Var (id 0)) (Typ.mk_ptr const_int)
    ; Sil.Load {id= id 2; e= Exp.Lvar (pvar "m"); typ= Typ.mk_ptr StdTyp.int; loc}
    ; call 3 look (Exp.Var (id 2)) (Typ.mk_ptr StdTyp.int)
    ; call 4 peek (Exp.Var (id 2)) int_ref ]
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"qualifiers.sil" (Tenv.create ()) cfg
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_prefix line ~prefix:"declare")
  |> List.iter ~f:print_endline ;
  [%expect
    {|
    declare look(p: *.constant int) : void
    declare peek(p: .by_value .lvalue_reference *int) : void
    declare take(p: *int) : void
    |}]


(* void copy(const int&& p);  void keep(const int& p);  void bind(const int& p);  void steal(int&& p);
   void caller(int& r, int&& x, int* q, const int& c) {
     copy(std::move(r));  -- an lvalue reference at the call site, as clang types std::move's result
     keep(std::move(x));  -- an rvalue reference at the call site
     bind(q[0]);          -- a pointer at the call site
     steal(std::move(c)); -- a const lvalue reference at the call site
   }
   [with_formal_kinds] gives a reference formal the callee's own kind, so a formal that is a
   reference at the call site too takes the callee's [const] as well: Pulse copies from a
   [const T&&] and moves from a [T&&]. Where the call site has a pointer, the formal stays without
   [const], as for [peek] above: Pulse does not treat a const pointee through a pointer like one
   through a reference. *)
let%expect_test "a reference formal takes the callee's const from a call site's reference" =
  let cfg = Cfg.create () in
  let declare name formal_typ =
    let pname = Procname.from_string_c_fun name in
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile pname) with
        formals= [(Mangled.from_string "p", formal_typ, Annot.Item.empty)]
      ; reference_formals= [0]
      ; ret_type= StdTyp.void }
    |> ignore ;
    pname
  in
  let ref_to ?(const = false) ptr_kind =
    Typ.mk_ptr ~ptr_kind (if const then const_int else StdTyp.int)
  in
  let copy = declare "copy" (ref_to ~const:true Pk_rvalue_reference) in
  let keep = declare "keep" (ref_to ~const:true Pk_lvalue_reference) in
  let bind = declare "bind" (ref_to ~const:true Pk_lvalue_reference) in
  let steal = declare "steal" (ref_to Pk_rvalue_reference) in
  let pname = Procname.from_string_c_fun "caller" in
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile pname) with
        is_defined= true
      ; formals=
          [ (Mangled.from_string "r", ref_to Pk_lvalue_reference, Annot.Item.empty)
          ; (Mangled.from_string "x", ref_to Pk_rvalue_reference, Annot.Item.empty)
          ; (Mangled.from_string "q", Typ.mk_ptr StdTyp.int, Annot.Item.empty)
          ; (Mangled.from_string "c", ref_to ~const:true Pk_lvalue_reference, Annot.Item.empty) ]
      ; ret_type= StdTyp.void }
  in
  let pvar name = Pvar.mk (Mangled.from_string name) pname in
  let id n = Ident.create Ident.knormal n in
  let load i name typ = Sil.Load {id= id i; e= Exp.Lvar (pvar name); typ; loc} in
  let call ret callee i typ =
    Sil.Call
      ( (id ret, StdTyp.void)
      , Exp.Const (Cfun callee)
      , [(Exp.Var (id i), typ)]
      , loc
      , CallFlags.default )
  in
  let instrs =
    [ load 0 "r" (ref_to Pk_lvalue_reference)
    ; call 1 copy 0 (ref_to Pk_lvalue_reference)
    ; load 2 "x" (ref_to Pk_rvalue_reference)
    ; call 3 keep 2 (ref_to Pk_rvalue_reference)
    ; load 4 "q" (Typ.mk_ptr StdTyp.int)
    ; call 5 bind 4 (Typ.mk_ptr StdTyp.int)
    ; load 6 "c" (ref_to ~const:true Pk_lvalue_reference)
    ; call 7 steal 6 (ref_to ~const:true Pk_lvalue_reference) ]
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"qualifiers.sil" (Tenv.create ()) cfg
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_prefix line ~prefix:"declare")
  |> List.iter ~f:print_endline ;
  (* read back, the formal of each declaration *)
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok cfg ->
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          if not (Procdesc.is_defined pdesc) then
            List.iter (Procdesc.get_formals pdesc) ~f:(fun (_, typ, _) ->
                printf "%s: %a@\n" (Procname.to_string (Procdesc.get_proc_name pdesc)) pp_typ typ ) )
  ) ;
  [%expect
    {|
    declare bind(p: .lvalue_reference *int) : void
    declare copy(p: .rvalue_reference *.constant int) : void
    declare keep(p: .lvalue_reference *.constant int) : void
    declare steal(p: .rvalue_reference *int) : void
    bind: int&
    copy: int const &&
    keep: int const &
    steal: int&&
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
  (* a const pointer parameter of a function type: [.constant] is a qualifier there too *)
  check
    {|
.source_language = "C"

define ok_fun(f: *(fun (.constant *int) -> void)) : void {
  local g: *(fun (*int) -> void)
  #entry:
      n0:*(fun (.constant *int) -> void) = load &f
      store &g <- n0:*(fun (*int) -> void)
      ret null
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
    ACCEPTED
    Textual: Type Error: expression n0 has type S, while a subtype of int was expected in qualifiers.sil at line 10, column 6
    |}]
