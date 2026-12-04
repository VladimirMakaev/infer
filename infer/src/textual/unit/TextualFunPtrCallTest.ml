(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C call through a function pointer, [g(x)] with [int ( *g)(int)], is captured as
   [__call_c_function_ptr(g, x)]: the first argument is the loaded pointer, while its type in the
   call, and so the formal the Textual conversion declares, is the function type. The Textual file
   must verify and read back as the same call. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "funptr.sil"

let loc = Location.dummy

let fn = Typ.mk (Tfun None)

let f = Procname.from_string_c_fun "f"

let id n = Ident.create Ident.knormal n

(* f(g: int ( * )(int), x: int) { return g(x); } as clang captures it *)
let captured_call =
  Sil.Call
    ( (id 2, StdTyp.int)
    , Exp.Const (Cfun BuiltinDecl.__call_c_function_ptr)
    , [(Exp.Var (id 0), fn); (Exp.Var (id 1), StdTyp.int)]
    , loc
    , CallFlags.default )


let sil_program () =
  let cfg = Cfg.create () in
  let formals =
    List.map
      [("g", Typ.mk_ptr fn); ("x", StdTyp.int)]
      ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
  in
  let attrs =
    {(ProcAttributes.default sourcefile f) with is_defined= true; formals; ret_type= StdTyp.int}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let var name = Exp.Lvar (Pvar.mk (Mangled.from_string name) f) in
  let instrs =
    [ Sil.Load {id= id 0; e= var "g"; typ= Typ.mk_ptr fn; loc}
    ; Sil.Load {id= id 1; e= var "x"; typ= StdTyp.int; loc}
    ; captured_call
    ; Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar f); typ= StdTyp.int; e2= Exp.Var (id 2); loc} ]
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


let calls cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _node instr ->
          match instr with Sil.Call _ -> instr :: acc | _ -> acc ) )


let pp_call fmt instr =
  match instr with
  | Sil.Call ((ret, ret_typ), callee, args, _, _) ->
      F.fprintf fmt "%a:%a = %a(%a)" Ident.pp ret (Typ.pp_full Pp.text) ret_typ Exp.pp callee
        (Pp.seq ~sep:", " (fun fmt (e, t) -> F.fprintf fmt "%a:%a" Exp.pp e (Typ.pp_full Pp.text) t))
        args
  | _ ->
      ()


(* the same call, locations aside: return ident and type, callee, each argument and its type, flags *)
let same_call (a : Sil.instr) (b : Sil.instr) =
  match (a, b) with
  | Call ((ra, ta), ca, argsa, _, fa), Call ((rb, tb), cb, argsb, _, fb) ->
      Ident.equal ra rb && Typ.equal ta tb && Exp.equal ca cb && CallFlags.equal fa fb
      && List.equal (fun (ea, ta) (eb, tb) -> Exp.equal ea eb && Typ.equal ta tb) argsa argsb
  | _ ->
      false


let%expect_test "a call through a function pointer verifies and reads back as the same call" =
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"funptr.sil" (Tenv.create ()) (sil_program ())
    |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_substring ~substring:"__call_c_function_ptr")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok cfg ->
      List.iter (calls cfg) ~f:(fun back ->
          printf "read back: %a@\n" pp_call back ;
          printf "same call as captured: %b@\n" (same_call back captured_call) ) ) ;
  [%expect
    {|
    declare __call_c_function_ptr((fun _ -> _), int) : int
    n2 = __call_c_function_ptr(n0, n1) @?
    read back: n$2:int = _fun___call_c_function_ptr(n$0:_fn_, n$1:int)
    same call as captured: true
    |}]


let%expect_test "only a pointer to a function is taken for a function" =
  (* the rule is narrow: a pointer to anything else is still a type error *)
  let text =
    {|
.source_language = "C"

declare __call_c_function_ptr((fun _ -> _), int) : int

define f(p: *int, x: int) : int {
  #entry:
      n0:*int = load &p
      n1:int = load &x
      n2 = __call_c_function_ptr(n0, n1)
      ret n2
}
|}
  in
  (match capture text with Error errs -> pp_errors errs | Ok _ -> print_endline "ACCEPTED") ;
  [%expect
    {| Textual: Type Error: expression n0 has type *int, while a subtype of (fun _ -> _) was expected in funptr.sil at line 10, column 6 |}]
