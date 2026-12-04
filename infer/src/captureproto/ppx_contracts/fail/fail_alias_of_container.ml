(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* expected: Unbound value Ints.capture_not_container *)

(* an alias of a container without [@@pb.container] *)
module Ints = struct
  type t = int list [@@deriving capture]
end

type a = Ints.t [@@deriving capture]
