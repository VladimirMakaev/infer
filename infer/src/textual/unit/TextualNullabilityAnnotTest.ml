(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* clang records the nullability of a C function's result and parameters as SIL annotations
   without parameters ([Nonnull] for [_Nonnull] and [returns_nonnull], [Nullable], [NullUnspecified],
   [NonnullParameter]), and Pulse reads them from the attributes of a declared callee. They are
   written as [.annot = "<class>"] on the result and formal types and read back unchanged; a
   declaration carrying them is read back as an undefined procedure, as clang stores it. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "annot.sil"

let loc = Location.dummy

let annot class_name = {Annot.class_name; parameters= []}

let char_ptr = Typ.mk_ptr StdTyp.char

let item_ptr = Typ.mk_ptr (Typ.mk_struct (Typ.CStruct (QualifiedCppName.of_list ["item"])))

(* struct item* _Nonnull get_item(int key);
   char* _Nullable next_token(char* _Nullable str, const char* _Nonnull delim);
   void lock(struct m* mu) __attribute__((acquire_capability(mu)));  -- with a parameter
   int plain(int);  -- no annotation *)
let get_item = Procname.from_string_c_fun "get_item"

let next_token = Procname.from_string_c_fun "next_token"

let lock = Procname.from_string_c_fun "lock"

let plain = Procname.from_string_c_fun "plain"

let declared =
  [ (get_item, item_ptr, [annot "Nonnull"], [("key", StdTyp.int, [])])
  ; ( next_token
    , char_ptr
    , [annot "Nullable"]
    , [("str", char_ptr, [annot "Nullable"]); ("delim", char_ptr, [annot "Nonnull"])] )
  ; ( lock
    , StdTyp.void
    , [ { Annot.class_name= "AcquireCapability"
        ; parameters= [{Annot.name= None; value= Annot.Str "mu"}] } ]
    , [("mu", char_ptr, [])] )
  ; (plain, StdTyp.int, [], [("x", StdTyp.int, [])]) ]


let sil_program () =
  let cfg = Cfg.create () in
  List.iter declared ~f:(fun (pname, ret_type, ret_annots, formals) ->
      let formals = List.map formals ~f:(fun (n, t, a) -> (Mangled.from_string n, t, a)) in
      Cfg.create_proc_desc cfg
        {(ProcAttributes.default sourcefile pname) with ret_type; ret_annots; formals}
      |> ignore ) ;
  let f = Procname.from_string_c_fun "f" in
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile f) with
        is_defined= true
      ; ret_type= char_ptr
      ; ret_annots= [annot "Nullable"]
      ; formals= [(Mangled.from_string "p", char_ptr, [annot "NonnullParameter"])] }
  in
  let call pname ret args =
    Sil.Call
      ((Ident.create_fresh Ident.knormal, ret), Const (Cfun pname), args, loc, CallFlags.default)
  in
  let instrs =
    [ call get_item item_ptr [(Exp.zero, StdTyp.int)]
    ; call next_token char_ptr [(Exp.null, char_ptr); (Exp.null, char_ptr)]
    ; call lock StdTyp.void [(Exp.null, char_ptr)]
    ; call plain StdTyp.int [(Exp.zero, StdTyp.int)] ]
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


(* the annotations of a procedure as Pulse reads them: the result's, then each formal's *)
let annotations (attrs : ProcAttributes.t) = (attrs.ret_annots, List.map attrs.formals ~f:trd3)

let same_annotations (ret1, formals1) (ret2, formals2) =
  Annot.Item.equal ret1 ret2 && List.equal Annot.Item.equal formals1 formals2


let pp_annotations fmt (ret, formals) =
  F.fprintf fmt "ret %a; formals %a" Annot.Item.pp ret (Pp.seq ~sep:", " Annot.Item.pp) formals


let%expect_test "nullability annotations of declared C functions read back unchanged" =
  let cfg = sil_program () in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"annot.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"declare" || String.is_prefix line ~prefix:"define" )
  |> List.iter ~f:print_endline ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok back ->
      List.map declared ~f:(fun (pname, _, _, _) -> pname) @ [Procname.from_string_c_fun "f"]
      |> List.iter ~f:(fun pname ->
          let native = Procname.Hash.find cfg pname |> Procdesc.get_attributes in
          match Procname.Hash.find_opt back pname with
          | None ->
              printf "%a: no procedure read back@\n" Procname.pp pname
          | Some pdesc ->
              let attrs = Procdesc.get_attributes pdesc in
              printf "%a (defined: %b): %a; same as captured: %b@\n" Procname.pp pname
                attrs.is_defined pp_annotations (annotations attrs)
                (same_annotations (annotations attrs) (annotations native)) ) ) ;
  [%expect
    {|
    declare get_item(key: int) : .annot = "Nonnull" *item
    declare lock(mu: *int<char>) : .annot = "AcquireCapability"("mu") void
    declare next_token(str: .annot = "Nullable" *int<char>, delim: .annot = "Nonnull" *int<char>) : .annot = "Nullable" *int<char>
    declare plain(x: int) : int
    define .source_file = "DUMMY from src/base/Location.ml" f(p: .annot = "NonnullParameter" *int<char>) : .annot = "Nullable" *int<char> {
    get_item (defined: false): ret <_Nonnull>; formals <>; same as captured: true
    next_token (defined: false): ret <_Nullable>; formals <_Nullable>, <_Nonnull>; same as captured: true
    lock (defined: false): ret <_AcquireCapability("mu")>; formals <>; same as captured: true
    plain (defined: false): ret <>; formals <>; same as captured: true
    f (defined: true): ret <_Nullable>; formals <_NonnullParameter>; same as captured: true
    |}]
