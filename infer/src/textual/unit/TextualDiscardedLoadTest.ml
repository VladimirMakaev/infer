(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A frontend dereferences a pointer it is about to use, to check that it is not null, and loads
   the value into the dummy identifier, [_=*e]: clang for the object a destructor injected at the
   end of a scope is called on, Java for the receiver of a virtual call or the array of a length.
   The analyses skip such a load. Textual writes it [_ = load e] and reads it back into the dummy
   identifier; any other load keeps its identifier, read or not. *)

open! IStd
module F = Format

let textual_sourcefile = Textual.SourceFile.create "discarded_load.sil"

let capture text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let print_loads text =
  match capture text with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err )
  | Ok cfg ->
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          Procdesc.iter_instrs
            (fun _ (instr : Sil.instr) ->
              match instr with
              | Load {id; e= Lvar pvar} ->
                  F.printf "load of %s: %s@\n"
                    (Mangled.to_string (Pvar.get_name pvar))
                    (if Ident.is_none id then "discarded" else "kept")
              | Load {id; e= Var _; typ} ->
                  F.printf "load through an identifier, at type %a: %s@\n" (Typ.pp_full Pp.text) typ
                    (if Ident.is_none id then "discarded" else "kept")
              | _ ->
                  () )
            pdesc )


let%expect_test "a discarded load is read back into the dummy identifier, other loads are kept" =
  print_loads
    {|
.source_language = "C"

type Guard = {m: int}

define f(this: *Guard) : void {
  local guard: Guard, unread: Guard, k: int
  #entry:
      _:Guard = load &guard
      n1:Guard = load &unread
      n2:int = load &k
      n3:*Guard = load &this
      _:Guard = load n3
      ret null
}
|} ;
  [%expect
    {|
    load of guard: discarded
    load of unread: kept
    load of k: kept
    load of this: kept
    load through an identifier, at type Guard: discarded
    |}]


let%expect_test "a Java dereference is a discarded load, an unread load is not" =
  print_loads
    {|
.source_language = "java"

type C = {f: int}

declare C.m(*C) : void

define C.g(this: *C) : void {
  #entry:
      n0:*C = load &this
      _:C = load n0
      n2 = n0.C.m()
      n3:C = load n0
      ret null
}
|} ;
  [%expect
    {|
    load of this: kept
    load through an identifier, at type C: discarded
    load through an identifier, at type C: kept
    |}]


(* [void f(S* p) { _=*p; n$1=*p; }]: the dummy load is written [_ = load] and read back as one;
   the unread named load keeps its identifier *)
let%expect_test "a dummy load round-trips" =
  let sourcefile = SourceFile.invalid __FILE__ in
  let loc = Location.dummy in
  let s = Typ.Name.C.from_string "S" in
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv ~fields:[Struct.mk_field (Fieldname.make s "m") StdTyp.int] s |> ignore ;
  let cfg = Cfg.create () in
  let f = Procname.from_string_c_fun "f" in
  let p_typ = Typ.mk_ptr (Typ.mk_struct s) in
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile f) with
        is_defined= true
      ; formals= [(Mangled.from_string "p", p_typ, Annot.Item.empty)]
      ; ret_type= StdTyp.void }
  in
  let p = Ident.create Ident.knormal 0 in
  let instrs =
    [ Sil.Load {id= p; e= Exp.Lvar (Pvar.mk (Mangled.from_string "p") f); typ= p_typ; loc}
    ; Sil.Load {id= Ident.create_none (); e= Exp.Var p; typ= Typ.mk_struct s; loc}
    ; Sil.Load {id= Ident.create Ident.knormal 1; e= Exp.Var p; typ= Typ.mk_struct s; loc} ]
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
    TextualOfSil.to_string ~lang:C ~filename:"discarded_load.sil" tenv cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_substring line ~substring:"= load")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  print_loads text ;
  [%expect
    {|
    n0:*S = load &p @?
    _:S = load n0 @?
    n1:S = load n0 @?
    load of p: kept
    load through an identifier, at type S: discarded
    load through an identifier, at type S: kept
    |}]
