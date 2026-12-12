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

val implicit_classpath_from_args : prog:string -> string list -> string list
(** The libraries kotlinc puts on its classpath without being told: [kotlin-stdlib] and
    [kotlin-script-runtime] unless [-no-stdlib], and [kotlin-reflect] unless [-no-reflect] or
    [-no-stdlib], from the [lib] directory of the last [-kotlin-home] in [args], or else of the
    distribution the launcher [prog] belongs to. Libraries that are not there are left out, as
    kotlinc does. A wrapper script that passes [-kotlin-home] itself hides it: give the library to
    the Java frontend with [--classpath] then. *)
