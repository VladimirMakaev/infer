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

(** One row per procedure:
    [Tables tables = 1; ProcAttributes attributes = 2; Procdesc cfg = 3 (absent when the procedure
     has no CFG); repeated callees = 4]. The three payloads share one set of intern tables, so the
    row is one zstd frame. *)
type proc = {attributes: ProcAttributes.t; cfg: Procdesc.t option; callees: Procname.t list}

let encode_proc ({attributes; cfg; callees} : proc) =
  W.Row.encode
    (fun e _ () ->
      Procname.capture_encode_list e 4 callees ;
      W.Msg.enc_opt Procdesc.Capture.encode_body e 3 cfg ;
      ProcAttributes.capture_encode_field e 2 attributes )
    ()


let decode_proc s : proc =
  W.Row.decode
    (fun d _ ->
      let attributes = ProcAttributes.capture_decode_req d 2 in
      let cfg = W.Msg.dec_opt Procdesc.Capture.decode_body d 3 in
      let callees = Procname.capture_decode_list d 4 in
      {attributes; cfg; callees} )
    s


let decode_proc_attributes s : ProcAttributes.t =
  W.Row.decode
    (fun d _ ->
      let attributes = ProcAttributes.capture_decode_req d 2 in
      W.Dec.skip_rest d ;
      attributes )
    s


(** the roots of the schema: each row message and its payload fields *)
let roots =
  let payload card desc = [("payload", 2, card, desc)] in
  [ ("AttributesRow", payload W.Desc.Req ProcAttributes.capture_descriptor)
  ; ("CfgRow", payload W.Desc.Req Procdesc.Capture.capture_descriptor)
  ; ("CalleesRow", payload W.Desc.List Procname.capture_descriptor)
  ; ( "ProcRow"
    , [ ("attributes", 2, W.Desc.Req, ProcAttributes.capture_descriptor)
      ; ("cfg", 3, W.Desc.Opt, Procdesc.Capture.capture_descriptor)
      ; ("callees", 4, W.Desc.List, Procname.capture_descriptor) ] ) ]
