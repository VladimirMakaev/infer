(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

(* [Cfg.store] and the closure types only Pulse builds ([Typ.Name.CFunction], [ObjcBlock]): they
   are checked in Textual mode only ([--store-textual]); there, a captured procedure that has one is
   stored as any other and counted in the capture stats, and the capture goes on. Without the flag,
   procedures are not walked. *)

let source_file = SourceFile.create "cfg_store_closure_type.c"

let cfunction_typ =
  Typ.mk_struct
    (Typ.CFunction
       {c_name= QualifiedCppName.of_list ["callee"]; c_mangled= None; c_template_args= NoTemplate}
    )


let objc_block_typ =
  Typ.mk_struct (Typ.ObjcBlock {class_name= None; name= "objc_block_f_1"; mangled= "objc_block_f_1"})


(* a defined procedure [name] with one formal of type [typ] *)
let add_proc cfg name typ =
  let pname = Procname.from_string_c_fun name in
  let attributes =
    { (ProcAttributes.default source_file pname) with
      is_defined= true
    ; formals= [(Mangled.from_string "x", typ, Annot.Item.empty)] }
  in
  let pdesc = Cfg.create_proc_desc cfg attributes in
  let start_node = Procdesc.create_node pdesc Location.dummy Procdesc.Node.Start_node [] in
  let exit_node = Procdesc.create_node pdesc Location.dummy Procdesc.Node.Exit_node [] in
  Procdesc.node_set_succs pdesc start_node ~normal:[exit_node] ~exn:[] ;
  Procdesc.set_start_node pdesc start_node ;
  Procdesc.set_exit_node pdesc exit_node ;
  pname


(* the values of the capture stats events [count.<Cfg.closure_type_procedures_label>] *)
let closure_type_counts () =
  let event = "count." ^ Cfg.closure_type_procedures_label in
  let file = StatsLogging.get_stats_log_file () in
  if not (ISys.file_exists file) then []
  else
    In_channel.read_lines file
    |> List.filter_map ~f:(fun line ->
        let json = Yojson.Safe.from_string line in
        let member section key = Yojson.Safe.Util.(json |> member section |> member key) in
        match (member "normal" "event", member "int" "value") with
        | `String e, `Int value when String.equal e event ->
            Some value
        | _ ->
            None )


let stored pname = match Procdesc.load pname with Some _ -> "stored" | None -> "NOT stored"

let%test_module "Cfg.store and closure types" =
  ( module struct
    let () =
      (* a fresh results dir: the one an earlier run of the tests left is not a complete one *)
      ResultsDir.remove_results_dir () ;
      ResultsDir.create_results_dir () ;
      DBWriter.start ()


    let%expect_test "without --store-textual: no walk, stored, no count" =
      let cfg = Cfg.create () in
      let f = add_proc cfg "f_cfunction_default" cfunction_typ in
      let before = closure_type_counts () in
      (* the default is [Config.store_textual], off here *)
      Cfg.store source_file cfg ;
      F.printf "store_textual=%b %s; new counts: [%s]@." Config.store_textual (stored f)
        ( List.drop (closure_type_counts ()) (List.length before)
        |> List.map ~f:Int.to_string |> String.concat ~sep:"; " ) ;
      [%expect {| store_textual=false stored; new counts: [] |}]


    let%expect_test "in Textual mode: stored, counted, the capture goes on" =
      let cfg = Cfg.create () in
      let f = add_proc cfg "f_cfunction" cfunction_typ in
      let b = add_proc cfg "f_objc_block" objc_block_typ in
      let i = add_proc cfg "f_int" (Typ.mk (Tint IInt)) in
      let before = closure_type_counts () in
      Cfg.store ~check_closure_types:true source_file cfg ;
      F.printf "%s %s %s; new counts: [%s]@." (stored f) (stored b) (stored i)
        ( List.drop (closure_type_counts ()) (List.length before)
        |> List.map ~f:Int.to_string |> String.concat ~sep:"; " ) ;
      [%expect {| stored stored stored; new counts: [2] |}]


    let%expect_test "in Textual mode, an Objective-C block's closure type: stored, counted" =
      let cfg = Cfg.create () in
      let b = add_proc cfg "objc_block_closure" objc_block_typ in
      let before = closure_type_counts () in
      Cfg.store ~check_closure_types:true source_file cfg ;
      F.printf "%s; new counts: [%s]@." (stored b)
        ( List.drop (closure_type_counts ()) (List.length before)
        |> List.map ~f:Int.to_string |> String.concat ~sep:"; " ) ;
      [%expect {| stored; new counts: [1] |}]


    let%expect_test "in Textual mode, no closure type: no count" =
      let cfg = Cfg.create () in
      let i = add_proc cfg "g_int" (Typ.mk (Tint IInt)) in
      let before = closure_type_counts () in
      Cfg.store ~check_closure_types:true source_file cfg ;
      F.printf "%s; new counts: [%s]@." (stored i)
        ( List.drop (closure_type_counts ()) (List.length before)
        |> List.map ~f:Int.to_string |> String.concat ~sep:"; " ) ;
      [%expect {| stored; new counts: [] |}]
  end )
