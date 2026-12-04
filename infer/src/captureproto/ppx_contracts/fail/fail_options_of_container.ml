(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* expected: Unbound value Ints.capture_encode_opt_list *)

module Ints = struct
  type t = int list [@@deriving capture]
end

type r = {x: Ints.t option list [@pb 1]} [@@deriving capture]
