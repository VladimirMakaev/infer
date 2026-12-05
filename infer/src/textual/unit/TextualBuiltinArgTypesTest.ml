(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A SIL builtin such as [__delete] is polymorphic, but the Textual export declares it once: from one
   of its calls, or with unknown formals ([__new] and [__delete]). Read back, each pointer argument of
   a call keeps its own type, as in the native capture: the delete model picks the destructor from
   it. A [void*] argument of a call ([__placement_new]'s storage, converted by C) stays [void*]: the
   placement new model finds the storage by that type. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "builtins.sil"

let loc = Location.dummy

(* [builtin] on a [*Y], then on a [*X]; [converted]: passed as [void*], as C converts them for a
   [void*] formal *)
let round_trip ?(converted = false) builtin =
  let cfg = Cfg.create () in
  let pname = Procname.from_string_c_fun "delete_both" in
  let ptr name = Typ.mk_ptr (Typ.mk_struct (Typ.CStruct (QualifiedCppName.of_list [name]))) in
  let local name = Pvar.mk (Mangled.from_string name) pname in
  let id n = Ident.create Ident.knormal n in
  let load i name =
    Sil.Load {id= id i; e= Exp.Lvar (local name); typ= ptr (String.uppercase name); loc}
  in
  let call i ret =
    Sil.Call
      ( (id ret, StdTyp.void)
      , Exp.Const (Cfun builtin)
      , [ ( Exp.Var (id i)
          , if converted then StdTyp.void_star else ptr (if Int.equal i 0 then "Y" else "X") ) ]
      , loc
      , CallFlags.default )
  in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; locals=
        List.map ["y"; "x"] ~f:(fun name ->
            { ProcAttributes.name= Mangled.from_string name
            ; typ= ptr (String.uppercase name)
            ; modify_in_block= false
            ; is_constexpr= false
            ; is_declared_unused= false
            ; is_empty_pod_reference_only= false
            ; is_structured_binding= false
            ; has_cleanup_attribute= false
            ; tmp_id= None } )
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) [load 0 "y"; call 0 2; load 1 "x"; call 1 3] in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  Ident.NameGenerator.reset () ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"builtins.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_substring line ~substring:(Procname.to_string builtin))
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  print_endline "-- after the round trip" ;
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string textual_sourcefile text in
    let* module_ =
      TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
    in
    TextualParser.TextualFile.textual_to_sil textual_sourcefile module_ |> Result.map_error ~f:snd
  with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)
  | Ok (({cfg} : TextualParser.TextualFile.sil), _) ->
      Cfg.fold_sorted cfg ~init:() ~f:(fun () pdesc ->
          Procdesc.iter_instrs
            (fun _ (instr : Sil.instr) ->
              match instr with
              | Call (_, Const (Cfun callee), args, _, _) ->
                  printf "%a(%a)@\n" Procname.pp callee
                    (Pp.comma_seq (fun fmt (_, typ) -> Typ.pp_full Pp.text fmt typ))
                    args
              | _ ->
                  () )
            pdesc )


let%expect_test "each argument of a builtin call keeps its own type" =
  round_trip BuiltinDecl.__delete ;
  [%expect
    {|
    declare __delete(...) : void
    n2 = __delete(n0) @?
    n3 = __delete(n1) @?
    -- after the round trip
    __delete(Y*)
    __delete(X*)
    |}] ;
  round_trip BuiltinDecl.__set_file_attribute ;
  [%expect
    {|
    declare __set_file_attribute(*X) : void
    n2 = __set_file_attribute(n0) @?
    n3 = __set_file_attribute(n1) @?
    -- after the round trip
    __set_file_attribute(Y*)
    __set_file_attribute(X*)
    |}]


let%expect_test "a void* argument declared from a call stays void*" =
  round_trip ~converted:true BuiltinDecl.__placement_new ;
  [%expect
    {|
    declare __placement_new(*void) : void
    n2 = __placement_new(n0) @?
    n3 = __placement_new(n1) @?
    -- after the round trip
    __placement_new(void*)
    __placement_new(void*)
    |}]
