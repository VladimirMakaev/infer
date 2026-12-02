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


(* {2 The reader's varint limits} *)

let read read bytes =
  match read {IRCodecDirect.s= bytes; pos= 0; lim= String.length bytes} with
  | v ->
      Ok v
  | exception IRCodecTypes.Malformed what ->
      Error what


let varint_limits _ =
  let accepts what read bytes expected =
    match read bytes with
    | Ok v ->
        assert_bool (what ^ ": the value read") (expected v)
    | Error why ->
        assert_failure (what ^ ": refused: " ^ why)
  and refuses what read bytes = assert_bool (what ^ ": accepted") (Result.is_error (read bytes)) in
  let uint = read IRCodecDirect.uint and nonzero = read IRCodecDirect.varint_nonzero in
  accepts "largest uint32" uint "\xff\xff\xff\xff\x0f" (Int.equal 0xFFFF_FFFF) ;
  accepts "a uint32 in a 10-byte varint" uint ("\x81" ^ String.make 8 '\x80' ^ "\x00") (Int.equal 1) ;
  refuses "uint32 one past the largest" uint "\x80\x80\x80\x80\x10" ;
  refuses "truncated varint" uint "\x80" ;
  accepts "a 10-byte varint whose tenth byte carries bit 63" nonzero
    (String.make 9 '\x80' ^ "\x01")
    Fn.id ;
  refuses "a varint overflowing 64 bits" nonzero (String.make 9 '\x80' ^ "\x02")


(* {2 The tie-break key does not depend on the bytes} *)

let canonical_attributes_key _ =
  let attributes =
    { (ProcAttributes.default (SourceFile.invalid __FILE__) (Procname.from_string_c_fun "keyed")) with
      formals=
        [(Mangled.from_string "x", Typ.mk_struct (class_name 1 ~is_union:true), Annot.Item.empty)]
    }
  in
  let stored = ProcAttributes.to_protobuf attributes in
  (* the same value with the two fields of the row (tables, attributes) in the other order *)
  let swapped =
    CaptureTenvTests.fields (CaptureFormat.payload ProcAttributes stored)
    |> List.rev |> CaptureTenvTests.pack |> CaptureFormat.wrap ProcAttributes
  in
  assert_bool "the two encodings differ" (not (String.equal stored swapped)) ;
  let key s = !CaptureFormat.canonical_attributes (Sqlite3.Data.BLOB s) in
  assert_equal ~msg:"fields in another order, same key" (key stored) (key swapped) ;
  let marshal =
    match ProcAttributes.SQLite.serialize AnalysisDatabase attributes with
    | BLOB s ->
        s
    | _ ->
        assert_failure "attributes stored as a BLOB"
  in
  assert_equal ~msg:"Marshal, same key" (key stored) (key marshal)


(* {2 Type environments} *)

let union_tenv () =
  let tenv = Tenv.create () in
  let name = class_name 7 ~is_union:true in
  ignore
    (Tenv.mk_struct tenv ~dummy:false
       ~fields:[Struct.mk_field (Fieldname.make name "f") (Typ.mk (Tint IInt))]
       name ) ;
  tenv


(** a struct looked up by a name equal to its own for the analysis but not in [is_union] keeps its
    own name, whether it is looked up before or after the rest is decoded *)
let lookup_keeps_the_row's_name _ =
  let original = union_tenv () in
  let row = Tenv.to_protobuf Tenv original in
  let query = class_name 7 ~is_union:false in
  let looked_up = Tenv.of_protobuf Tenv row in
  assert_bool "found" (Option.is_some (Tenv.lookup looked_up query)) ;
  assert_bool "lookup, then force: the bindings of the original"
    (Tenv.equal_for_codec original looked_up) ;
  let forced = Tenv.of_protobuf Tenv row in
  Tenv.force forced ;
  assert_bool "found after force" (Option.is_some (Tenv.lookup forced query)) ;
  assert_bool "force, then lookup: the bindings of the original"
    (Tenv.equal_for_codec original forced)


(** proto3 writers omit a name index of 0 *)
let absent_entry_name _ =
  let original = union_tenv () in
  let row = Tenv.to_protobuf Tenv original in
  let open CaptureTenvTests in
  let stripped = ref 0 in
  let strip entry =
    let fs = fields entry.raw in
    let fs' =
      List.filter fs ~f:(fun f ->
          not (Int.equal f.num 1 && Int.equal (fst (read_varint f.raw 0)) 0) )
    in
    if List.length fs' < List.length fs then incr stripped ;
    {entry with raw= pack fs'}
  in
  let row' = with_payload row (pack (map_field 3 strip (fields (payload row)))) in
  let has_no_name entry = not (List.exists (fields entry.raw) ~f:(fun f -> Int.equal f.num 1)) in
  assert_bool "an entry without a name field"
    (List.exists (fields (payload row')) ~f:(fun f -> Int.equal f.num 3 && has_no_name f)) ;
  assert_bool "decodes to the original" (Tenv.equal_for_codec original (Tenv.of_protobuf Tenv row'))


(** the .proto files cannot change without a version bump *)
let schema_pinned _ =
  if not (String.equal CaptureFormat.schema_digest CaptureFormat.protos_digest) then
    assert_failure
      (Printf.sprintf
         "infer/src/captureproto/*.proto changed (digest %s, pinned %s): bump CaptureFormat.minor \
          for an additive change (new fields or cases) or CaptureFormat.major for an incompatible \
          one, then pin the new digest in CaptureFormat.schema_digest"
         CaptureFormat.protos_digest CaptureFormat.schema_digest )


let tests =
  "capture_codec_tests"
  >::: [ "analysis_equal_pairs_exist" >:: analysis_equal_pairs_exist
       ; "attributes_round_trip" >:: attributes_round_trip
       ; "procnames_round_trip" >:: procnames_round_trip
       ; "varint_limits" >:: varint_limits
       ; "canonical_attributes_key" >:: canonical_attributes_key
       ; "lookup_keeps_the_row's_name" >:: lookup_keeps_the_row's_name
       ; "absent_entry_name" >:: absent_entry_name
       ; "schema_pinned" >:: schema_pinned ]
