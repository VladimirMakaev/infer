(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module AbstractValue = PulseAbstractValue
module Term = PulseFormulaTerm
module Attribute = PulseAttribute
module T = PulseSummaryExport.Testing

(* The mappings of this port that differ from upstream's: constructors upstream Pulse does not
   have. *)

let%test_module "opaque terms" =
  ( module struct
    let a = AbstractValue.mk_fresh ()

    let b = AbstractValue.mk_fresh ()

    let name v =
      if AbstractValue.equal v a then "a" else if AbstractValue.equal v b then "b" else "?"


    let show = function None -> "written" | Some what -> "omitted." ^ what

    let%expect_test "an atom with an opaque term is omitted, however deep the term" =
      List.iter
        ( [ ("a = b", Term.Equal (Var a, Var b))
          ; ("opaque(a = 0)", Term.Opaque (Equal (Var a, Term.zero)))
          ; ("a + opaque(b)", Term.Add (Var a, Opaque (Var b)))
          ; ("a & opaque(b * b)", Term.BitAnd (Var a, Opaque (Mult (Var b, Var b)))) ]
          : (string * Term.t) list )
        ~f:(fun (what, t) -> F.printf "%s: %s@\n" what (show (T.term_omission t))) ;
      [%expect
        {|
        a = b: written
        opaque(a = 0): omitted.opaque
        a + opaque(b): omitted.opaque
        a & opaque(b * b): omitted.opaque
        |}]


    let%expect_test
        "the values of an opaque payload are mentioned, and integer operands stay integers" =
      let t = Term.Opaque (DivI (Var a, Add (Var b, Term.one))) in
      F.printf "mentioned: %s@\n" (String.concat ~sep:" " (List.map (T.term_values t) ~f:name)) ;
      F.printf "integer operands: %s@\n"
        (String.concat ~sep:" " (List.map (T.integer_operands t) ~f:name)) ;
      [%expect {|
        mentioned: a b
        integer operands: a
        |}]
  end )


let%test_module "must_be_valid reasons" =
  ( module struct
    let%expect_test "only address requirements are must_be_valid" =
      let call = PulseCallEvent.Call (Procname.from_string_c_fun "f") in
      List.iter
        ( [ ("none", None)
          ; ("BlockCall", Some PulseInvalidation.BlockCall)
          ; ("CppStorageOnly", Some CppStorageOnly)
          ; ("InsertionIntoCollectionKey", Some InsertionIntoCollectionKey)
          ; ("InsertionIntoCollectionValue", Some InsertionIntoCollectionValue)
          ; ("SelfOfNonPODReturnMethod", Some (SelfOfNonPODReturnMethod StdTyp.void))
          ; ( "NullArgumentWhereNonNullExpected"
            , Some (NullArgumentWhereNonNullExpected (call, Some 1)) )
          ; ("FileDescriptorUse", Some FileDescriptorUse)
          ; ("FileDescriptorRelease", Some FileDescriptorRelease) ]
          : (string * PulseInvalidation.must_be_valid_reason option) list )
        ~f:(fun (what, reason) -> F.printf "%s: %b@\n" what (T.is_address_requirement reason)) ;
      [%expect
        {|
        none: true
        BlockCall: true
        CppStorageOnly: true
        InsertionIntoCollectionKey: true
        InsertionIntoCollectionValue: true
        SelfOfNonPODReturnMethod: true
        NullArgumentWhereNonNullExpected: true
        FileDescriptorUse: false
        FileDescriptorRelease: false
        |}]
  end )


let%test_module "attributes with an effect on callers past the exported cells" =
  ( module struct
    let%expect_test "overwritten, erased and replaced storage is counted, the rest is not" =
      let loc = Location.none (SourceFile.create "f.c") in
      let hist = PulseValueHistory.epoch in
      let trace = PulseTrace.Immediate {location= loc; history= hist} in
      let call = PulseCallEvent.Call (Procname.from_string_c_fun "f") in
      List.iter
        ( [ ("ContentsOverwritten", Attribute.ContentsOverwritten hist)
          ; ("StdVectorErased", StdVectorErased trace)
          ; ("UnionStorageReplaced", UnionStorageReplaced)
          ; ("CppLifetimeBegun", CppLifetimeBegun)
          ; ("OwnershipTransferred", OwnershipTransferred (call, hist))
          ; ("FileDescriptorOwnershipTransferred", FileDescriptorOwnershipTransferred (call, hist))
          ; ("MustBeNonNull", MustBeNonNull (PulseTimestamp.t0, trace, call, 1))
          ; ("UnknownEffect", UnknownEffect (call, hist))
          ; ("WrittenTo", WrittenTo (PulseTimestamp.t0, trace))
          ; ("MustNotBeEndOfCollection", MustNotBeEndOfCollection (PulseTimestamp.t0, trace))
          ; ("WrittenAtOffset", WrittenAtOffset) ]
          : (string * Attribute.t) list )
        ~f:(fun (what, a) ->
          F.printf "%s: %s@\n" what
            (Option.value_map (T.caller_effect_omitted a) ~default:"-" ~f:(fun w -> "omitted." ^ w)) ) ;
      [%expect
        {|
        ContentsOverwritten: omitted.contents_overwritten
        StdVectorErased: omitted.std_vector_erased
        UnionStorageReplaced: omitted.union_storage_replaced
        CppLifetimeBegun: -
        OwnershipTransferred: -
        FileDescriptorOwnershipTransferred: -
        MustBeNonNull: -
        UnknownEffect: -
        WrittenTo: -
        MustNotBeEndOfCollection: -
        WrittenAtOffset: -
        |}]
  end )
