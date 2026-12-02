(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module W = CaptureWire

(** The capture rows of the procedures table: [Tables tables = 1; payload = 2]. *)

let encode_attributes (a : ProcAttributes.t) = W.Row.encode ProcAttributes.capture_encode_field a

let decode_attributes s : ProcAttributes.t = W.Row.decode ProcAttributes.capture_decode_req s

let encode_cfg (p : Procdesc.t) = W.Row.encode (W.Msg.enc_field Procdesc.Capture.encode_body) p

let decode_cfg s : Procdesc.t = W.Row.decode (W.Msg.dec_req Procdesc.Capture.decode_body) s

let encode_callees (l : Procname.t list) = W.Row.encode Procname.capture_encode_list l

let decode_callees s : Procname.t list = W.Row.decode Procname.capture_decode_list s

(** the roots of the schema: (row message, payload card, payload descriptor) *)
let roots =
  [ ("AttributesRow", W.Desc.Req, ProcAttributes.capture_descriptor)
  ; ("CfgRow", W.Desc.Req, Procdesc.Capture.capture_descriptor)
  ; ("CalleesRow", W.Desc.List, Procname.capture_descriptor) ]
