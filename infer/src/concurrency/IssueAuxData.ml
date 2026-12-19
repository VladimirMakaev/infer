(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

type t = Location.t list

(* Whether two locations share their source file in memory depends on how the summaries they come
   from were loaded, and so on the analysis schedule. Marshal without sharing, so that the encoding
   depends only on the locations. *)
let encode decoded = Base64.encode_exn (Marshal.to_string decoded [No_sharing])

let decode encoded = Marshal.from_string (Base64.decode_exn encoded) 0
