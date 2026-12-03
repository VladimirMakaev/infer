(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open Ppxlib

(** Runs the derivers linked in (here [[@@deriving capture]]) on an implementation and an interface,
    and prints the error each declaration got, as [file:line: message], in source order. *)

let errors =
  object
    inherit [(int * string) list] Ast_traverse.fold as super

    method! extension ((name, payload) as ext) acc =
      match (name.txt, payload) with
      | ( "ocaml.error"
        , PStr
            [ { pstr_desc= Pstr_eval ({pexp_desc= Pexp_constant (Pconst_string (msg, _, _)); _}, _)
              ; _ } ] ) ->
          (name.loc.loc_start.pos_lnum, msg) :: acc
      | _ ->
          super#extension ext acc
  end


let parse file f =
  let ic = open_in file in
  let lexbuf = Lexing.from_channel ic in
  Lexing.set_filename lexbuf file ;
  let v = f lexbuf in
  close_in ic ;
  v


let print file l =
  List.iter
    (fun (line, msg) -> Printf.printf "%s:%d: %s\n" (Filename.basename file) line msg)
    (List.sort compare l)


let () =
  let impl = Sys.argv.(1) and intf = Sys.argv.(2) in
  let str = parse impl Parse.implementation in
  print impl (errors#structure (Driver.map_structure str) []) ;
  let sg = parse intf Parse.interface in
  print intf (errors#signature (Driver.map_signature sg) [])
