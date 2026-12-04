(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* In C the SIL operators print as builtins: [__sil_minusa_int(n0, 1)], [__sil_lt(a, b)],
   [__sil_pluspi(p, i)], [__sil_neg(5)]. Their arguments are not checked, but their result needs a
   type: typed void, an operator could not be an index, an argument of a typed call or a pointer
   to index through, so the file was rejected. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "arith.sil"

let loc = Location.dummy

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


let verify text =
  match capture text with Ok _ -> print_endline "ACCEPTED" | Error errs -> pp_errors errs


let c_module body = ".source_language = \"C\"\n\n" ^ body

let%expect_test "C arithmetic builtins have the type of their result" =
  (* an index (T17g's tier-1 shape), an argument of a declared callee, a return, a float
     division and an addition without a kind on floats, a pointer to index through (the shape left
     over by T17d) *)
  verify
    (c_module
       {|
declare g(int, *int<char>) : int

define f(i: int, x: float, y: float, p: *int<char>) : int {
  local a: int[], z: float
  #entry:
      n0:int = load &i
      n1:int = load &a[__sil_minusa_int(n0, 1)]
      n2:float = load &x
      n3:float = load &y
      store &z <- __sil_divf(n2, n3):float
      store &z <- __sil_plusa(n2, n3):float
      n4:*int<char> = load &p
      store __sil_pluspi(n4, n0)[__sil_minusa_int(10, n0)] <- 0:int<char>
      n5 = g(__sil_mod(n0, __sil_neg(5)), __sil_pluspi(n4, 1))
      ret __sil_lt(n1, n5)
}
|} ) ;
  [%expect {| ACCEPTED |}]


let%expect_test "the result type is a real type" =
  (* control: a float result is not an index *)
  verify
    (c_module
       {|
define f(x: float, y: float) : int {
  local a: int[]
  #entry:
      n0:float = load &x
      n1:float = load &y
      n2:int = load &a[__sil_divf(n0, n1)]
      ret n2
}
|} ) ;
  [%expect
    {| Textual: Type Error: expression __sil_divf(n0, n1) has type float, while a subtype of int was expected in arith.sil at line 9, column 23 |}]


let%expect_test "an operator converts implicitly where it is stored, passed or returned" =
  (* SIL writes no conversion: an unsigned addition stored to a float and returned from a float
     procedure ([v[i] = static_cast<float>(i + 1)]), and a negation passed where a first call typed
     the formal with a sizeof ([memcpy(a, b, -1)] after [memcpy(a, b, sizeof(buf))]) *)
  verify
    (c_module
       {|
declare memcpy(*int<char>, *int<char>, int<char>[40]) : int

define f(p: *int<char>, q: *int<char>, i: int<unsigned int>) : float {
  local x: float
  #entry:
      n0 = memcpy(p, q, __sil_neg(1))
      n1:int<unsigned int> = load &i
      store &x <- __sil_plusa_uint(n1, __sil_cast(<int<unsigned int>>, 1)):float
      ret __sil_plusa_uint(n1, __sil_cast(<int<unsigned int>>, 1))
}
|} ) ;
  [%expect {| ACCEPTED |}]


(* the SIL of [a[i - 1]] as clang captures it, and back: the conversion keeps it unchanged *)
let%expect_test "an index computed by an operator reads back as captured" =
  let f = Procname.from_string_c_fun "f" in
  let int_array = Typ.mk_array StdTyp.int in
  let n0 = Ident.create Ident.knormal 0 and n1 = Ident.create Ident.knormal 1 in
  let var name = Exp.Lvar (Pvar.mk (Mangled.from_string name) f) in
  let index = Exp.Lindex (var "a", Exp.BinOp (MinusA (Some IInt), Exp.Var n0, Exp.one)) in
  let captured = Sil.Load {id= n1; e= index; typ= StdTyp.int; loc} in
  let cfg = Cfg.create () in
  let attrs =
    { (ProcAttributes.default sourcefile f) with
      is_defined= true
    ; formals= [(Mangled.from_string "i", StdTyp.int, Annot.Item.empty)]
    ; locals=
        [ { name= Mangled.from_string "a"
          ; typ= int_array
          ; modify_in_block= false
          ; is_constexpr= false
          ; is_declared_unused= false
          ; is_empty_pod_reference_only= false
          ; is_structured_binding= false
          ; has_cleanup_attribute= false
          ; tmp_id= None } ]
    ; ret_type= StdTyp.int }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body =
    node (Stmt_node MethodBody)
      [ Sil.Load {id= n0; e= var "i"; typ= StdTyp.int; loc}
      ; captured
      ; Sil.Store {e1= Exp.Lvar (Pvar.get_ret_pvar f); typ= StdTyp.int; e2= Exp.Var n1; loc} ]
  in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"arith.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_substring ~substring:"__sil_minusa_int")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok cfg ->
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          Procdesc.iter_instrs
            (fun _ instr ->
              match instr with
              | Sil.Load {id; e; typ} when Ident.equal id n1 ->
                  printf "same load as captured: %b@\n"
                    (Exp.equal e index && Typ.equal typ StdTyp.int)
              | _ ->
                  () )
            pdesc ) ) ;
  [%expect
    {|
    n1:int = load &a[__sil_minusa_int(n0, 1)] @?
    same load as captured: true
    |}]
