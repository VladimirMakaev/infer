(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(** module for escaping clang arguments on the command line and put them into files *)

open! IStd

(** quoting style of the arguments *)
type style =
  | EscapedDoubleQuotes
      (** the arguments should be enclosed in "double quotes" and are already escaped *)
  | SingleQuotes  (** the arguments should be enclosed in 'single quotes' and have to be escaped *)
  | EscapedNoQuotes  (** the arguments should not be enclosed in quotes and are already escaped *)

val quote : style -> string -> string

(** an argument of a command *)
type arg =
  { arg: string
  ; from_argfile: bool
        (** whether the argument is a line, quotes removed, of an argument file of the command that
            infer has copied into the command *) }

val mk_arg_file : string -> style -> arg list -> string
