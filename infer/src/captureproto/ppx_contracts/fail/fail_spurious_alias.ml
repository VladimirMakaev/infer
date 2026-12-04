(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* expected: Unbound value CaptureWire.CInt.capture_is_container *)

(* [@@pb.container] on an alias of a scalar *)
type b = int [@@deriving capture] [@@pb.container]
