(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(** module for escaping clang arguments on the command line and put them into files *)

open! IStd
module L = Logging

(** quoting style of the arguments *)
type style =
  | EscapedDoubleQuotes
      (** the arguments should be enclosed in "double quotes" and are already escaped *)
  | SingleQuotes  (** the arguments should be enclosed in 'single quotes' and have to be escaped *)
  | EscapedNoQuotes  (** the arguments should not be enclosed in quotes and are already escaped *)

let quote style =
  match style with
  | EscapedNoQuotes ->
      fun s -> s
  | EscapedDoubleQuotes ->
      fun s -> "\"" ^ s ^ "\""
  | SingleQuotes ->
      fun s -> Escape.escape_in_single_quotes s


type arg = {arg: string; from_argfile: bool}

let mk_arg_file prefix style args =
  let file = IFilename.temp_file prefix ~in_dir:(ResultsDir.get_path Temporary) ".txt" in
  (* [quote] quotes for a shell, but clang reads this file with response-file rules, where a
     backslash escapes the next character between single quotes too. A line copied from an argument
     file keeps the escapes it had there. *)
  let quote_arg {arg; from_argfile} =
    match style with
    | SingleQuotes when not from_argfile ->
        Escape.escape_in_single_quotes_for_response_file arg
    | SingleQuotes | EscapedDoubleQuotes | EscapedNoQuotes ->
        quote style arg
  in
  let write_args outc =
    List.iter
      ~f:(fun arg ->
        quote_arg arg |> Out_channel.output_string outc ;
        Out_channel.newline outc )
      args
  in
  Utils.with_file_out file ~f:write_args ;
  L.(debug Capture Medium) "Clang options stored in file %s@\n" file ;
  file
