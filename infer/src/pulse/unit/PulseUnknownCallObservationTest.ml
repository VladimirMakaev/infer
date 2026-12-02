(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module CallEvent = PulseCallEvent

let observation message =
  match String.lsplit2 message ~on:'\t' with
  | Some (_, data) ->
      String.chop_prefix_exn data ~prefix:"call_observation=" |> Yojson.Safe.from_string
  | None ->
      assert false


let field name json = Yojson.Safe.Util.member name json

let proc = Procname.from_string_c_fun "observed_function"

let summary_call_name proc =
  let trace = PulseTrace.Immediate {location= Location.dummy; history= PulseValueHistory.epoch} in
  let calls = PulseSkippedCalls.singleton proc trace in
  let printed = Format.asprintf "%a" PulseSkippedCalls.pp calls in
  let entry = String.strip printed |> String.chop_prefix_exn ~prefix:"{" |> String.strip in
  match String.substr_index entry ~pattern:" -> " with
  | Some index ->
      String.prefix entry index
  | None ->
      assert false


let check_summary_name proc cause =
  let message = PulseCallOperations.unknown_call_log_message (SkippedKnownCall (proc, cause)) in
  let json = observation message in
  assert (
    String.equal (field "callee_name" json |> Yojson.Safe.Util.to_string) (summary_call_name proc) ) ;
  assert (
    String.equal (field "callee_id" json |> Yojson.Safe.Util.to_string) (Procname.to_unique_id proc) ) ;
  match String.lsplit2 message ~on:'\t' with
  | Some (prefix, _) ->
      assert (
        String.equal prefix
          (Format.asprintf "Unmodeled Function[Pulse] : %a" Procname.pp_without_templates proc) )
  | None ->
      assert false


let%test_unit "template call names match the summary for every skip reason" =
  let proc = Procname.from_string_c_fun "probe::lookup<Box<int>>" in
  assert (
    not
      (String.equal (summary_call_name proc)
         (Format.asprintf "%a" Procname.pp_without_templates proc) ) ) ;
  List.iter
    [ CallEvent.NoSummary
    ; CallEvent.ArityMismatch
    ; CallEvent.SummaryNotApplicable
    ; CallEvent.ForceContinue ]
    ~f:(check_summary_name proc)


let%test_unit "method call names keep class and method template spelling" =
  let class_name =
    Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:false
      (QualifiedCppName.of_qual_string "probe::Box<int>")
  in
  let proc =
    Procname.ObjC_Cpp
      (Procname.ObjC_Cpp.make class_name "lookup<Value>"
         (Procname.ObjC_Cpp.CPPMethod (Some "method_identity")) Typ.NoTemplate [None] )
  in
  assert (String.equal (summary_call_name proc) "probe::Box<int>::lookup<Value>") ;
  check_summary_name proc CallEvent.NoSummary


let%test_unit "matching display names do not replace exact procedure identities" =
  let make mangled =
    Procname.C
      (Procname.C.c (QualifiedCppName.of_qual_string "probe::overloaded") ~mangled Typ.NoTemplate)
  in
  let first = make "first_overload" and second = make "second_overload" in
  assert (String.equal (summary_call_name first) (summary_call_name second)) ;
  assert (not (String.equal (Procname.to_unique_id first) (Procname.to_unique_id second))) ;
  List.iter [first; second] ~f:(fun proc -> check_summary_name proc CallEvent.NoSummary)


let%test_unit "unresolved expressions and model placeholders have no summary callee name" =
  let exp = Exp.Var (Ident.create_fresh Ident.knormal) in
  let unknown = PulseCallOperations.unknown_call_log_message (SkippedUnknownCall exp) in
  let model = PulseCallOperations.fnptr_model_log_message BuiltinDecl.__call_c_function_ptr in
  List.iter [unknown; model] ~f:(fun message ->
      assert (Yojson.Safe.equal (field "callee_name" (observation message)) `Null) )


let%test_unit "known skip reasons retain exact procedure identity" =
  List.iter
    [ (CallEvent.NoSummary, "NoSummary")
    ; (CallEvent.ArityMismatch, "ArityMismatch")
    ; (CallEvent.SummaryNotApplicable, "SummaryNotApplicable")
    ; (CallEvent.ForceContinue, "ForceContinue") ]
    ~f:(fun (cause, reason) ->
      let message = PulseCallOperations.unknown_call_log_message (SkippedKnownCall (proc, cause)) in
      assert (String.is_prefix message ~prefix:"Unmodeled Function[Pulse] : ") ;
      let json = observation message in
      assert (String.equal (field "reason" json |> Yojson.Safe.Util.to_string) reason) ;
      assert (
        String.equal
          (field "callee_id" json |> Yojson.Safe.Util.to_string)
          (Procname.to_unique_id proc) ) )


let%test_unit "unresolved expression is identified without inventing a callee" =
  let exp = Exp.Var (Ident.create_fresh Ident.knormal) in
  let message = PulseCallOperations.unknown_call_log_message (SkippedUnknownCall exp) in
  let json = observation message in
  assert (String.equal (field "reason" json |> Yojson.Safe.Util.to_string) "Unknown") ;
  assert (
    String.equal
      (field "callee_id" json |> Yojson.Safe.Util.to_string)
      (Format.asprintf "expression:%a" Exp.pp exp) )


let%test_unit "unresolved models identify their placeholders, not a resolved target" =
  List.iter
    BuiltinDecl.[__call_c_function_ptr; __call_objc_block; __infer_ptr_to_member_call]
    ~f:(fun model_proc ->
      let json = PulseCallOperations.fnptr_model_log_message model_proc |> observation in
      assert (String.equal (field "reason" json |> Yojson.Safe.Util.to_string) "FnPtrModel") ;
      assert (
        String.equal
          (field "callee_id" json |> Yojson.Safe.Util.to_string)
          ("model:" ^ Procname.to_unique_id model_proc) ) )


let%test_unit "generic unknown records stay distinct from unresolved models" =
  let exp = Exp.Var (Ident.create_fresh Ident.knormal) in
  let unknown =
    PulseCallOperations.unknown_call_log_message (SkippedUnknownCall exp) |> observation
  in
  let model =
    PulseCallOperations.fnptr_model_log_message BuiltinDecl.__call_c_function_ptr |> observation
  in
  assert (String.equal (field "reason" unknown |> Yojson.Safe.Util.to_string) "Unknown") ;
  assert (not (Yojson.Safe.equal unknown model))


let%test_unit "empty and dropped flags remain independent" =
  List.iter
    [(true, false); (false, true); (true, true)]
    ~f:(fun (empty, dropped) ->
      let summary_fields =
        [ ("empty_summary", `Bool empty)
        ; ("dropped_summary", `Bool dropped)
        ; ("summary_key", `String "exact specialization key")
        ; ("normal_posts", `Int 0)
        ; ("exception_posts", `Int 1)
        ; ("stopped_posts", `Int 2) ]
      in
      let message =
        PulseCallOperations.unknown_call_log_message ~summary_fields
          (SkippedKnownCall (proc, ForceContinue))
      in
      let json = observation message in
      assert (Bool.equal (field "empty_summary" json |> Yojson.Safe.Util.to_bool) empty) ;
      assert (Bool.equal (field "dropped_summary" json |> Yojson.Safe.Util.to_bool) dropped) ;
      assert (Int.equal (field "normal_posts" json |> Yojson.Safe.Util.to_int) 0) ;
      assert (Int.equal (field "exception_posts" json |> Yojson.Safe.Util.to_int) 1) ;
      assert (Int.equal (field "stopped_posts" json |> Yojson.Safe.Util.to_int) 2) )


let%test_unit "identity text is JSON escaped rather than extra log records" =
  let summary_fields = [("summary_key", `String "callee\n\"specialization\"\tkey")] in
  let message =
    PulseCallOperations.unknown_call_log_message ~summary_fields
      (SkippedKnownCall (proc, ForceContinue))
  in
  let json = observation message in
  assert (
    String.equal
      (field "summary_key" json |> Yojson.Safe.Util.to_string)
      "callee\n\"specialization\"\tkey" ) ;
  assert (not (String.contains message '\n'))
