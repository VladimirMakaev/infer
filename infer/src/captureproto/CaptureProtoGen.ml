(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** [CaptureProtoGen]: prints [capture.proto] (CAPTURE_PROTOGEN=proto) or the corrected manifest
    (CAPTURE_PROTOGEN=manifest, comparing with the committed manifest named by CAPTURE_MANIFEST).
    Arguments come from the environment: Infer's Config parses argv. *)

let () =
  let major =
    Int.of_string (String.strip (Stdio.In_channel.read_all (Sys.getenv_exn "CAPTURE_VERSION")))
  in
  let schema = CaptureSchema.build CaptureRow.roots in
  match Sys.getenv "CAPTURE_PROTOGEN" with
  | Some "proto" ->
      print_string (CaptureSchema.proto_text ~major schema)
  | Some "manifest" -> (
      let committed =
        match Sys.getenv "CAPTURE_MANIFEST" with
        | Some f when Stdlib.Sys.file_exists f ->
            Stdio.In_channel.read_lines f
            |> List.filter ~f:(fun l -> not (String.is_empty l || String.is_prefix l ~prefix:"#"))
        | _ ->
            []
      in
      let current = CaptureSchema.manifest_lines schema in
      match CaptureSchema.check ~committed ~current with
      | Ok lines ->
          Printf.printf
            "# capture schema manifest, major %d: one line per allocated number, append-only\n"
            major ;
          List.iter lines ~f:print_endline
      | Error errs ->
          List.iter errs ~f:(fun e -> Printf.eprintf "CaptureProtoGen: %s\n" e) ;
          Stdlib.exit 1 )
  | _ ->
      prerr_endline "set CAPTURE_PROTOGEN=proto or manifest" ;
      Stdlib.exit 2
