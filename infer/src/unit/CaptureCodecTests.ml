(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2

(** The protobuf encoding shares repeated types, type names and procedure names through per-row
    intern tables. Values that Infer's [equal] and [compare] functions consider equal but that
    differ in a field those functions ignore (here [is_union] of a C++ class name) must keep their
    own entries: a round trip has to give back the values structurally. Both values of each pair are
    put in one row, in both orders; the rows are small (one hash table), mixed (pairs that share a
    bucket of the initial table), and large enough for the tables to switch to their deep hash. *)

let same a b = Poly.equal a b

let class_name i ~is_union =
  Typ.CppClass
    { name= QualifiedCppName.of_list [Printf.sprintf "type_%d" i]
    ; template_spec_info= NoTemplate
    ; is_union }


(** for each [i < n], both names, in the order given by the parity of [i] *)
let name_pairs n =
  List.concat_map (List.init n ~f:Fn.id) ~f:(fun i ->
      let a = class_name i ~is_union:false and b = class_name i ~is_union:true in
      if Int.equal (i % 2) 0 then [a; b] else [b; a] )


let sizes = [1; 8; 400]

let analysis_equal_pairs_exist _ =
  let a = class_name 3 ~is_union:false and b = class_name 3 ~is_union:true in
  assert_bool "the analysis considers the two names equal" (Typ.Name.equal a b) ;
  assert_bool "the two names differ structurally" (not (same a b)) ;
  (* at least one pair shares a bucket of a 16-bucket table, the initial size of the name table *)
  let bucket n = Stdlib.Hashtbl.hash n land 15 in
  assert_bool "a pair of the 8-pair row collides in the initial table"
    (List.exists (List.init 8 ~f:Fn.id) ~f:(fun i ->
         Int.equal (bucket (class_name i ~is_union:false)) (bucket (class_name i ~is_union:true)) )
    )


let attributes_round_trip _ =
  List.iter sizes ~f:(fun n ->
      let formals =
        List.mapi (name_pairs n) ~f:(fun i name ->
            (Mangled.from_string (Printf.sprintf "arg%d" i), Typ.mk_struct name, Annot.Item.empty) )
      in
      let attributes =
        { (ProcAttributes.default (SourceFile.invalid __FILE__)
             (Procname.from_string_c_fun "codec_test") )
          with
          formals }
      in
      let decoded = ProcAttributes.of_protobuf (ProcAttributes.to_protobuf attributes) in
      assert_bool
        (Printf.sprintf "%d pairs of types: the attributes round-trip structurally" n)
        (same attributes decoded) )


let procnames_round_trip _ =
  List.iter sizes ~f:(fun n ->
      let procnames =
        List.map (name_pairs n) ~f:(fun class_name ->
            Procname.ObjC_Cpp (Procname.ObjC_Cpp.make class_name "m" (CPPMethod None) NoTemplate []) )
      in
      let decoded = IRCodec.decode_procname_list (IRCodec.encode_procname_list procnames) in
      assert_bool
        (Printf.sprintf "%d pairs of procedure names: the list round-trips structurally" n)
        (same procnames decoded) )


let tests =
  "capture_codec_tests"
  >::: [ "analysis_equal_pairs_exist" >:: analysis_equal_pairs_exist
       ; "attributes_round_trip" >:: attributes_round_trip
       ; "procnames_round_trip" >:: procnames_round_trip ]
