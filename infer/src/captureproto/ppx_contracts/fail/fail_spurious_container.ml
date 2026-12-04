(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* expected: capture_is_container *)

(* [@@pb.container] on an abstract type that is not a container *)
module M : sig
  type t [@@deriving capture] [@@pb.container]
end = struct
  type t = {a: int [@pb 1]} [@@deriving capture]
end
