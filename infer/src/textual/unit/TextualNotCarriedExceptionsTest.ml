(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A member of the SIL types that the Textual round trip does not carry, because no capture builds
   it; this test breaks if one ever does: the type of a C function's or an Objective-C block's
   closure ([Typ.Name.CFunction], [Typ.Name.ObjcBlock]). Only Pulse builds them; the test records
   what TextualOfSil writes for a procedure that has one, and that [Cfg.has_closure_type], which
   [Cfg.store] counts in Textual mode, finds it. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "f.c"

let loc = Location.none sourcefile

(* the type Pulse gives the closure of the C function [g] *)
let closure_of_g =
  Typ.mk_struct
    (CFunction
       {c_name= QualifiedCppName.of_qual_string "g"; c_mangled= None; c_template_args= NoTemplate}
    )


let closure_of_block =
  Typ.mk_struct (ObjcBlock {class_name= None; name= "objc_block_f.m:3"; mangled= "1a2b3c4d"})


(* [f] loads a value of type [typ] from the local [x] of that type *)
let define cfg name typ =
  let pname = Procname.from_string_c_fun name in
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile pname) with
        is_defined= true
      ; loc
      ; locals= [ProcAttributes.default_var_data (Pvar.mk (Mangled.from_string "x") pname) typ]
      ; ret_type= StdTyp.void }
  in
  let load =
    Sil.Load
      { id= Ident.create_fresh Ident.knormal
      ; e= Exp.Lvar (Pvar.mk (Mangled.from_string "x") pname)
      ; typ
      ; loc }
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) [load] in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  pdesc


let%expect_test "the type of a C function's or a block's closure: the export and has_closure_type" =
  let lines =
    List.map
      [ ("an int", StdTyp.int)
      ; ("the closure of g", closure_of_g)
      ; ("a pointer to it", Typ.mk_ptr closure_of_g)
      ; ("the closure of a block", closure_of_block)
      ; ("a pointer to it", Typ.mk_ptr closure_of_block) ]
      ~f:(fun (what, typ) ->
        let cfg = Cfg.create () in
        let pdesc = define cfg "f" typ in
        let exported =
          match TextualOfSil.to_string ~lang:C ~filename:"f.sil" (Tenv.create ()) cfg with
          | text ->
              if List.exists (String.split_lines text) ~f:(String.is_prefix ~prefix:"define f(")
              then "f is defined"
              else if
                List.exists (String.split_lines text) ~f:(String.is_prefix ~prefix:"declare f(")
              then "f is only declared"
              else "f is missing"
          | exception Die.InferInternalError msg
            when String.is_prefix msg ~prefix:"Textual conversion: unsupported" ->
              "the export refuses it as unsupported"
          | exception exn ->
              F.asprintf "the export fails (%s)" (String.prefix (Exn.to_string exn) 60)
        in
        ignore ([%expect.output] : string) ;
        F.asprintf "%s: %s; has_closure_type %b" what exported (Cfg.has_closure_type pdesc) )
  in
  List.iter lines ~f:print_endline ;
  [%expect
    {|
    an int: f is defined; has_closure_type false
    the closure of g: the export refuses it as unsupported; has_closure_type true
    a pointer to it: the export refuses it as unsupported; has_closure_type true
    the closure of a block: the export refuses it as unsupported; has_closure_type true
    a pointer to it: the export refuses it as unsupported; has_closure_type true
    |}]
