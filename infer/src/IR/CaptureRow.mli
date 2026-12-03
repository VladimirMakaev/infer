(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** The capture rows of the procedures table (pilot: attributes, CFG, callees). *)

val encode_attributes : ProcAttributes.t -> string

val decode_attributes : string -> ProcAttributes.t

val encode_cfg : Procdesc.t -> string

val decode_cfg : string -> Procdesc.t

val encode_callees : Procname.t list -> string

val decode_callees : string -> Procname.t list

type proc = {attributes: ProcAttributes.t; cfg: Procdesc.t option; callees: Procname.t list}

val encode_proc : proc -> string
(** one row, and so one zstd frame, per procedure *)

val decode_proc : string -> proc

val decode_proc_attributes : string -> ProcAttributes.t
(** the attributes of a procedure row alone: the CFG and callees are skipped unread, and only the
    intern entries the attributes reach are decoded *)

val roots : (string * (string * int * CaptureWire.Desc.card * CaptureWire.Desc.t Lazy.t) list) list
