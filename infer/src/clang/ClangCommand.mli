(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

type t

val mk : is_driver:bool -> ClangQuotes.style -> prog:string -> args:string list -> t
(** [mk ~is_driver qs prog args] finds the type of command depending on its arguments [args]. The
    quoting style of the arguments have to be provided, so that the command may be run later on.
    Beware that this doesn't look inside argument files. This can be used to create a "clang -###
    ..." command on which to call [command_to_run], but other functions from the module will not
    work as expected unless the command has been normalized by "clang -### ...". *)

val command_to_run : t -> string
(** Make a command into a string ready to be passed to a shell to be executed. Fine to call with
    clang driver commands. *)

val can_attach_ast_exporter : t -> bool
(** Whether the command is suitable for attaching the AST exporter. Must be called on normalized
    commands. *)

val may_capture : t -> bool
(** Whether the command has a chance of triggering compilation steps we can capture. *)

val with_plugin_args : t -> t
(** Add the arguments needed to attach the facebook-clang-plugins plugin. Must be called on
    normalized commands. *)

val prepend_arg : string -> t -> t

val append_args : string list -> t -> t

val get_orig_argv : t -> string list

val pp : Format.formatter -> t -> unit

(** the target a unit is analysed for (TargetInfo), from its -cc1 command *)
module Target : sig
  val macro_args : baseline:bool -> string list -> string list
  (** the arguments of a [-cc1] command (without the program) that preprocess an empty input with
      the command's flags and print every macro ([-E -dM]): the main input, the output, the action
      and the files the command would write or force-include are dropped, and so are the flags that
      cannot change the predefined macros of an empty input (the main file's name, include search
      paths, diagnostics, debug-info and coverage paths). With [~baseline:true] the [-D] and [-U]
      flags are dropped too. The program and these arguments are the probe's cache key. *)

  val probe : ?cache_dir:string -> ?timeout_s:float -> t -> TargetInfo.probe
  (** the target facts of a normalized [-cc1] command, as Infer's clang sees them: its [-triple],
      and the macros of [macro_args]. Each probe runs once per distinct key in a capture, cached in
      [cache_dir] (default: the results directory's temporary [clang-target]). [Unknown why] when
      the command has no [-triple] or a probe exits non-zero, is killed, runs over [timeout_s]
      (default 60) or prints anything but [#define] lines; nothing is cached then. Never raises: the
      unit is captured and analysed either way. *)

  val at_capture : ?cache_dir:string -> ?timeout_s:float -> enabled:bool -> t -> TargetInfo.probe
  (** what the capture records: [probe] when [enabled] (the capture's [--summary-export-target]),
      else [Unknown TargetInfo.not_probed_at_capture] without running anything *)
end
