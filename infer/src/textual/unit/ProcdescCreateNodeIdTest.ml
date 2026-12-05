(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Procdesc.create_node numbers nodes in creation order, or gives a node the id a caller asks for,
   as a frontend that rebuilds a procedure captured elsewhere does to keep its node ids. *)

open! IStd
module F = Format

let new_pdesc () =
  let sourcefile = SourceFile.create ~check_abs_path:false "ids.c" in
  let pname = Procname.from_string_c_fun "f" in
  Cfg.create_proc_desc (Cfg.create ()) (ProcAttributes.default sourcefile pname)


(* the ids of the nodes created with [ids] (each an optional id), or [rejected] *)
let create_all pdesc ids =
  List.map ids ~f:(fun id ->
      match Procdesc.create_node ?id pdesc Location.dummy (Stmt_node MethodBody) [] with
      | node ->
          Int.to_string (Procdesc.Node.get_id node :> int)
      | exception Die.InferInternalError _ ->
          "rejected" )
  |> String.concat ~sep:" "


let%expect_test "nodes created without an id are numbered from 1" =
  print_endline (create_all (new_pdesc ()) [None; None; None]) ;
  [%expect {| 1 2 3 |}]


let%expect_test "a node gets the id it is created with, gaps included" =
  (* the last node is numbered after the highest id so far *)
  print_endline (create_all (new_pdesc ()) [Some 2; Some 8; Some 5; None]) ;
  [%expect {| 2 8 5 9 |}]


let%expect_test "an id that is taken or not positive is rejected" =
  let ids = create_all (new_pdesc ()) [None; Some 1; Some 0; Some (-3); Some 4; Some 4] in
  (* a rejection logs its message and backtrace, which are not part of the expected output *)
  F.print_flush () ;
  F.pp_print_flush F.err_formatter () ;
  ignore [%expect.output] ;
  print_endline ids ;
  [%expect {| 1 rejected rejected rejected 4 rejected |}]
