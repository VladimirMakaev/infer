(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** [CaptureProtoGen], driven by the environment (Infer's Config parses argv):
    - [CAPTURE_PROTOGEN=proto]: print [capture.proto];
    - [CAPTURE_PROTOGEN=manifest]: print the corrected manifest, from the committed one named by
      [CAPTURE_MANIFEST]: the committed lines plus appended additions, or a fresh manifest when the
      major in [CAPTURE_VERSION] is newer than the manifest's;
    - [CAPTURE_PROTOGEN=history]: check that the committed manifest [CAPTURE_MANIFEST] only appends
      to the merge-base's [CAPTURE_MANIFEST_BASE] (or bumps the major). *)

let fail errs =
  List.iter errs ~f:(fun e -> Printf.eprintf "CaptureProtoGen: %s\n" e) ;
  Stdlib.exit 1


let read_lines var =
  match Sys.getenv var with
  | Some f when Stdlib.Sys.file_exists f ->
      Some (Stdio.In_channel.read_lines f)
  | Some f ->
      fail [Printf.sprintf "%s=%s: no such file" var f]
  | None ->
      None


let () =
  let major () =
    let v = String.strip (Stdio.In_channel.read_all (Sys.getenv_exn "CAPTURE_VERSION")) in
    match Int.of_string_opt v with
    | Some m when m >= 1 ->
        m
    | _ ->
        fail [Printf.sprintf "VERSION must hold the major only, a positive integer, not %S" v]
  in
  try
    match Sys.getenv "CAPTURE_PROTOGEN" with
    | Some "proto" ->
        print_string
          (CaptureSchema.proto_text ~major:(major ()) (CaptureSchema.build CaptureRow.roots))
    | Some "manifest" -> (
        let current = CaptureSchema.manifest_lines (CaptureSchema.build CaptureRow.roots) in
        match
          CaptureSchema.manifest_file ~major:(major ()) ~committed:(read_lines "CAPTURE_MANIFEST")
            ~current
        with
        | Ok lines ->
            List.iter lines ~f:print_endline
        | Error errs ->
            fail errs )
    | Some "history" -> (
        let get var =
          match read_lines var with Some l -> l | None -> fail [var ^ " is not set"]
        in
        match
          CaptureSchema.check_history ~base:(get "CAPTURE_MANIFEST_BASE")
            ~committed:(get "CAPTURE_MANIFEST")
        with
        | Ok () ->
            print_endline "capture.manifest: append-only since the merge-base"
        | Error errs ->
            fail errs )
    | _ ->
        prerr_endline "set CAPTURE_PROTOGEN=proto, manifest or history" ;
        Stdlib.exit 2
  with CaptureSchema.Schema_error e -> fail [e]
