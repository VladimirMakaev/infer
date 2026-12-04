(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* expected: capture_not_container *)

(* a container behind an abstract type without [@@pb.container] *)
module M : sig
  type t [@@deriving capture]
end = struct
  type t = int list [@@deriving capture]
end
