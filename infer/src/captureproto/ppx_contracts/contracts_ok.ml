(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(* The container contracts that must compile: a container has no option or list-of-options
   contract, and says so where the deriver cannot see it. *)

module Ints = struct
  type t = int list [@@deriving capture]
end

(* an alias of a container is one *)
module IntsAlias = struct
  type t = Ints.t [@@deriving capture] [@@pb.container]
end

(* an alias of a scalar is not *)
module Plain = struct
  type t = int [@@deriving capture]
end

(* an abstract container in a signature *)
module Abstract : sig
  type t [@@deriving capture] [@@pb.container]
end = struct
  type t = int list [@@deriving capture]
end

(* an exposed alias of a container in a signature *)
module Exposed : sig
  type t = Ints.t [@@deriving capture] [@@pb.container]
end = struct
  type t = Ints.t [@@deriving capture] [@@pb.container]
end

type uses =
  { a: IntsAlias.t [@pb 1]
  ; b: Abstract.t [@pb 2]
  ; c: Plain.t option [@pb 3]
  ; d: Exposed.t list [@pb 4] }
[@@deriving capture]

let () =
  let v =
    {a= [1; 2]; b= Abstract.capture_decode_req (CaptureWire.Dec.create ()) 2; c= Some 3; d= [[4]]}
  in
  ignore
    (CaptureWire.Row.decode capture_decode_req_uses
       (CaptureWire.Row.encode capture_encode_field_uses v) )
