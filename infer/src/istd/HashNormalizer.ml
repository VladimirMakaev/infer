(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! Core

module type NormalizedT = sig
  include Stdlib.Hashtbl.HashedType

  val normalize : t -> t
end

module type S = sig
  type t

  val normalizer_hash : t -> int

  val hash_normalize : t -> t

  val hash_normalize_opt : t option -> t option

  val hash_normalize_list : t list -> t list
end

let normalizer_reset_funs : (unit -> unit) list ref = ref []

let register_reset f = normalizer_reset_funs := f :: !normalizer_reset_funs

let mix acc h =
  let x = acc lxor h * 0x2545F4914F6CDD1D in
  x lxor (x lsr 31)


type 'a keyed = {hash: int; value: 'a}

let hash_option f = function None -> 0 | Some x -> mix 1 (f x)

let hash_list f l = List.fold l ~init:2 ~f:(fun acc x -> mix acc (f x))

let legacy_when test ~legacy =
  (* set while this domain hashes the parts of a value that [test] rejected *)
  let hashing_rejected_value = Domain.DLS.new_key (fun () -> ref false) in
  fun ~default x ->
    let inside = Domain.DLS.get hashing_rejected_value in
    if !inside then default x
    else if test x then legacy x
    else (
      inside := true ;
      Exn.protect ~f:(fun () -> default x) ~finally:(fun () -> inside := false) )


module Make (T : NormalizedT) = struct
  type t = T.t

  let normalizer_hash = T.hash

  let hash_normalize =
    let module H = Stdlib.Hashtbl.Make (T) in
    let table : t H.t = H.create 16 in
    let () = register_reset (fun () -> H.reset table) in
    fun t ->
      match H.find_opt table t with
      | Some t' ->
          t'
      | None ->
          let normalized = T.normalize t in
          H.add table normalized normalized ;
          normalized


  let hash_normalize_opt = function
    | None ->
        None
    | some_t ->
        IOption.map_changed some_t ~equal:phys_equal ~f:hash_normalize


  let hash_normalize_list ts = IList.map_changed ts ~equal:phys_equal ~f:hash_normalize
end

module SimpleStringNormalizer = Make (struct
  include String

  let normalize = Fn.id
end)

module rec StringListNormalizer : (S with type t = string list) = Make (struct
  type t = string list [@@deriving equal, hash]

  let normalize string_list =
    match string_list with
    | [] ->
        []
    | x :: xs ->
        let xs' = StringListNormalizer.hash_normalize xs in
        let x' = SimpleStringNormalizer.hash_normalize x in
        if phys_equal x x' && phys_equal xs xs' then string_list else x' :: xs'
end)

module String = struct
  type t = string

  let normalizer_hash = SimpleStringNormalizer.normalizer_hash

  let hash_normalize = SimpleStringNormalizer.hash_normalize

  let hash_normalize_opt = SimpleStringNormalizer.hash_normalize_opt

  let hash_normalize_list = StringListNormalizer.hash_normalize
end

module Int64 = Make (struct
  type t = int64 [@@deriving equal, hash]

  let normalize = Fn.id
end)

let reset_all_normalizers () = List.iter !normalizer_reset_funs ~f:(fun f -> f ())
