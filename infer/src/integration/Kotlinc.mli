(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val capture : prog:string -> args:string list -> unit
(** perform capture when given prog and args, this is the entrypoint for infer being called with
    'capture -- kotlinc' *)

val split_arg_file : string -> string list
(** the arguments in the text of a kotlinc argument file, split as kotlinc splits them *)

val classpaths_from_args : string list -> string list * string list
(** The classpath kotlinc compiles against when [capture] runs it with these arguments, read as
    kotlinc reads them (argument files expanded, option values taken in their place, the last of a
    repeated option, paths relative to the current directory), in two parts. First the [-cp] kotlinc
    is given. Then the libraries kotlinc adds by itself from the last [-kotlin-home]:
    [kotlin-stdlib] and [kotlin-script-runtime] unless [-no-stdlib], [kotlin-reflect] unless
    [-no-reflect] or [-no-stdlib], each one if it opens as a zip archive there and is not already in
    the first part. Without [-kotlin-home], kotlinc takes the home of the compiler installation it
    runs from, which the command does not show, and the second part is empty. Paths are absolute and
    spelled as given, except that a path with a [..] part has its directory resolved. A library
    whose path contains the class path separator is left out, since the Java frontend cannot take
    it. *)
