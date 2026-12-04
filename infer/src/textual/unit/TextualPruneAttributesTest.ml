(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A SIL prune says which branch of which condition it is: Pulse words its traces by it and treats
   the fallback of an exhaustive switch apart. Both survive the round trip through Textual. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "prunes.c"

let textual_sourcefile = Textual.SourceFile.create "prunes.sil"

let loc = Location.none sourcefile

let kinds : (string * Sil.if_kind) list =
  [ ("bexp", Ik_bexp)
  ; ("compexch", Ik_compexch)
  ; ("dowhile", Ik_dowhile)
  ; ("for", Ik_for)
  ; ("if", Ik_if)
  ; ("land_lor", Ik_land_lor)
  ; ("while", Ik_while)
  ; ("switch", Ik_switch)
  ; ("switch_exhaustive_fallback", Ik_switch_exhaustive_fallback) ]


(* [f_<kind>(x)]: start -> [then; else] -> exit, the two branches of an [if_kind] condition on x,
   with the node kinds of the clang frontend *)
let add_proc cfg (name, if_kind) =
  let pname = Procname.from_string_c_fun ("f_" ^ name) in
  let x = Exp.Lvar (Pvar.mk (Mangled.from_string "x") pname) in
  let ret = Exp.Lvar (Pvar.get_ret_pvar pname) in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; formals= [(Mangled.from_string "x", StdTyp.int, Annot.Item.empty)]
    ; ret_type= StdTyp.int
    ; loc }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let branch is_then =
    let id = Ident.create_fresh Ident.knormal in
    let cond = if is_then then Exp.Var id else Exp.UnOp (LNot, Exp.Var id, None) in
    node
      (Prune_node
         (is_then, if_kind, if is_then then PruneNodeKind_TrueBranch else PruneNodeKind_FalseBranch)
      )
      [ Sil.Load {id; e= x; typ= StdTyp.int; loc}
      ; Sil.Prune (cond, loc, is_then, if_kind)
      ; Sil.Store {e1= ret; typ= StdTyp.int; e2= (if is_then then Exp.one else Exp.zero); loc} ]
  in
  let then_ = branch true and else_ = branch false in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[then_; else_] ~exn:[] ;
  Procdesc.node_set_succs pdesc then_ ~normal:[exit] ~exn:[] ;
  Procdesc.node_set_succs pdesc else_ ~normal:[exit] ~exn:[]


let pp_prune_node_kind fmt (kind : Procdesc.Node.prune_node_kind) =
  F.pp_print_string fmt
    ( match kind with
    | PruneNodeKind_TrueBranch ->
        "true branch"
    | PruneNodeKind_FalseBranch ->
        "false branch"
    | PruneNodeKind_MethodBody ->
        "method body"
    | _ ->
        "other" )


(* the prune nodes of a procedure, each as its node kind and its prune instruction *)
let prunes pdesc =
  Procdesc.get_nodes pdesc
  |> List.filter_map ~f:(fun node ->
      match Procdesc.Node.get_kind node with
      | Prune_node (b, ik, pk) ->
          let instr =
            Instrs.find_map (Procdesc.Node.get_instrs node) ~f:(function
              | Sil.Prune (_, _, b, ik) ->
                  Some (F.asprintf "Prune(%b, %a)" b Sil.pp_if_kind ik)
              | _ ->
                  None )
          in
          Some
            (F.asprintf "node(%b, %a, %a) %s" b Sil.pp_if_kind ik pp_prune_node_kind pk
               (Option.value instr ~default:"no prune") )
      | _ ->
          None )
  |> List.sort ~compare:String.compare


let by_name cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      (Procname.to_string (Procdesc.get_proc_name pdesc), prunes pdesc) :: acc )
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


let%expect_test "every branch of every condition kind survives the round trip" =
  Ident.NameGenerator.reset () ;
  let cfg = Cfg.create () in
  List.iter kinds ~f:(add_proc cfg) ;
  ( match TextualOfSil.to_string ~lang:C ~filename:"prunes.sil" (Tenv.create ()) cfg with
  | None ->
      F.printf "no textual@\n"
  | Some text -> (
      (* every printed prune, its ident renamed n: the default prints no attribute *)
      String.split_lines text
      |> List.filter_map ~f:(fun line ->
          let line = String.strip line in
          Option.some_if
            (String.is_prefix line ~prefix:"prune ")
            (Str.global_replace (Str.regexp "n[0-9]+") "n" line) )
      |> List.dedup_and_sort ~compare:String.compare
      |> List.iter ~f:(F.printf "%s@\n") ;
      match read_back text with
      | None ->
          ()
      | Some rt ->
          List.iter2_exn (by_name cfg) (by_name rt) ~f:(fun (name, native) (_, round_trip) ->
              if List.equal String.equal native round_trip then
                F.printf "%s: %s@\n" name (String.concat ~sep:"; " native)
              else
                F.printf "%s DIFFERS: native %s, round trip %s@\n" name
                  (String.concat ~sep:"; " native)
                  (String.concat ~sep:"; " round_trip) ) ) ) ;
  F.print_flush () ;
  Ident.NameGenerator.reset () ;
  [%expect
    {|
    prune .bexp n @?
    prune .compexch n @?
    prune .dowhile n @?
    prune .false .bexp __sil_lnot(n) @?
    prune .false .compexch __sil_lnot(n) @?
    prune .false .dowhile __sil_lnot(n) @?
    prune .false .for __sil_lnot(n) @?
    prune .false .land_lor __sil_lnot(n) @?
    prune .false .switch __sil_lnot(n) @?
    prune .false .switch_exhaustive_fallback __sil_lnot(n) @?
    prune .false .while __sil_lnot(n) @?
    prune .false __sil_lnot(n) @?
    prune .for n @?
    prune .land_lor n @?
    prune .switch n @?
    prune .switch_exhaustive_fallback n @?
    prune .while n @?
    prune n @?
    f_bexp: node(false, boolean exp, false branch) Prune(false, boolean exp); node(true, boolean exp, true branch) Prune(true, boolean exp)
    f_compexch: node(false, atomic compare exchange, false branch) Prune(false, atomic compare exchange); node(true, atomic compare exchange, true branch) Prune(true, atomic compare exchange)
    f_dowhile: node(false, do while, false branch) Prune(false, do while); node(true, do while, true branch) Prune(true, do while)
    f_for: node(false, for loop, false branch) Prune(false, for loop); node(true, for loop, true branch) Prune(true, for loop)
    f_if: node(false, if, false branch) Prune(false, if); node(true, if, true branch) Prune(true, if)
    f_land_lor: node(false, obtained from && or ||, false branch) Prune(false, obtained from && or ||); node(true, obtained from && or ||, true branch) Prune(true, obtained from && or ||)
    f_switch: node(false, switch, false branch) Prune(false, switch); node(true, switch, true branch) Prune(true, switch)
    f_switch_exhaustive_fallback: node(false, exhaustive switch fallback, false branch) Prune(false, exhaustive switch fallback); node(true, exhaustive switch fallback, true branch) Prune(true, exhaustive switch fallback)
    f_while: node(false, while, false branch) Prune(false, while); node(true, while, true branch) Prune(true, while)
    |}]


let%expect_test "prune attributes read from text" =
  Ident.NameGenerator.reset () ;
  let text attrs =
    F.asprintf
      {|
      .source_language = "C"

      define g(x: int) : int {
        #b0:
          n0:int = load &x
          jmp b1, b2
        #b1:
          prune n0
          ret 1
        #b2:
          prune %s __sil_lnot(n0)
          ret 0
      }
      |}
      attrs
  in
  List.iter [".false"; ".false .switch_exhaustive_fallback"; ".bexp"; ".loop"; ".false = \"x\""]
    ~f:(fun attrs ->
      F.printf "%s:@\n" attrs ;
      Option.iter
        (read_back (text attrs))
        ~f:(fun cfg ->
          List.iter (by_name cfg) ~f:(fun (_, prunes) -> List.iter prunes ~f:(F.printf "  %s@\n")) ) ) ;
  F.print_flush () ;
  [%expect
    {|
    .false:
      node(false, if, false branch) Prune(false, if)
      node(true, if, true branch) Prune(true, if)
    .false .switch_exhaustive_fallback:
      node(false, exhaustive switch fallback, false branch) Prune(false, exhaustive switch fallback)
      node(true, if, true branch) Prune(true, if)
    .bexp:
      node(true, boolean exp, true branch) Prune(true, boolean exp)
      node(true, if, true branch) Prune(true, if)
    .loop:
    Textual: Transformation Error: unknown attribute .loop on a prune in prunes.sil at line 12, column 10

    .false = "x":
    prunes.sil, line 12, column 23: SIL syntax error: unexpected token =
    |}]
