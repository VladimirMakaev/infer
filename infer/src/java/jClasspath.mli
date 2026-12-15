(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open Javalib_pack

(** map entry for source files with potential basename collision within the same compiler call *)
type file_entry = Singleton of SourceFile.t | Duplicate of (string list * SourceFile.t) list

(** where a classpath entry comes from: the Java platform (the boot class path, a JDK module image,
    a Java 8 runtime's own jars) or a library *)
type origin = Platform | Library

type t =
  { classpath_channels: (origin * Javalib.class_path) list
        (** the classpath in order, as runs of consecutive entries of the same origin *)
  ; sources: file_entry IString.Map.t
  ; classes: JBasics.ClassSet.t }

type source =
  | FromVerboseOut of {verbose_out_file: string; boot_classpath: string list}
      (** load the list of source files and the list of classes from the javac verbose file, with
          the entries of the [boot_classpath] javac was given as the platform's *)
  | FromArguments of {path: string; sources: string list; classpath: string option}
      (** load the list of source files and the list of classes from [Config.generated_classes],
          resolving library classes against [classpath] as well as the configured one *)

val with_classpath : f:(t -> unit) -> source -> unit
(** load a class path, pass it to [f] and cleanup after [f] is done *)
