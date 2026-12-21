(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val biniou_input : ?len:int -> In_channel.t -> Bi_inbuf.t
(** AST input buffer with an initial capacity of [len] that grows for larger tokens. Preserves
    Biniou's channel refill, stream offsets, shared-object table, and end-of-input behavior. *)

val stack_limit_words : int
(** the OCaml stack limit of the frontend, 1 GiB *)

val set_stack_limit : runtime_param:string option -> unit
(** Set the OCaml stack limit to [stack_limit_words], unless [runtime_param], the parameters of the
    OCaml runtime, set it. The frontend sets it with OCAMLRUNPARAM, else CAMLRUNPARAM, before it
    reads an AST. *)

val run_clang : ClangCommand.t -> (In_channel.t -> 'a) -> 'a

val capture : ClangCommand.t -> unit
(** If the command is detected to correspond to a source file, translate it.

    + Given a compilation command, attach our [ASTExporter] clang plugin to the command and run it.
    + Our clang plugin emits the AST (Abstract Syntax Tree) as Biniou data that we deserialize. The
      AST format is described in {!module-ATDGenerated.Clang_ast_t} (and its Biniou API is in
      {!module-ATDGenerated.Clang_ast_b}).
    + If enabled, invoke translation to {!module-IR.Sil} via {!module-CFrontend}. *)
