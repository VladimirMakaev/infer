(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

let caller = Procname.from_string_c_fun "caller"

let named = Procname.from_string_c_fun "named_method"

let resolved = Procname.from_string_c_fun "override_method"

let receiver = Exp.Var (Ident.create_fresh Ident.knormal)

let message ?(callee_pname = Some named) ?(resolved_callee = Some resolved)
    ?(devirtualization_status = "exact") ?(call_as_unknown = false) ?(receiver_exp = receiver)
    ?(receiver_has_dynamic_type = true) ?(receiver_is_stack_local = false)
    ?(named_method_is_defined = Some true) ?(specialization_requested = false) () =
  Pulse.virtual_call_log_message ~caller ~callee_pname ~resolved_callee ~devirtualization_status
    ~call_as_unknown ~receiver_exp ~receiver_has_dynamic_type ~receiver_is_stack_local
    ~named_method_is_defined ~specialization_requested


let observation message =
  let _, suffix = String.lsplit2 message ~on:'\t' |> Option.value_exn in
  String.chop_prefix_exn suffix ~prefix:"call_observation=" |> Yojson.Safe.from_string


let field = Yojson.Safe.Util.member

let%test_unit "exact resolution preserves caller and both callee identities" =
  let text = message () in
  assert (String.is_prefix text ~prefix:"Virtual Call[Pulse] : ") ;
  let json = observation text in
  List.iter
    [("caller_id", caller); ("callee_id", named); ("resolved_callee_id", resolved)]
    ~f:(fun (key, proc) ->
      assert (
        String.equal (field key json |> Yojson.Safe.Util.to_string) (Procname.to_unique_id proc) ) ) ;
  assert (String.equal (field "record_kind" json |> Yojson.Safe.Util.to_string) "virtual_lookup") ;
  assert (String.equal (field "devirtualization_status" json |> Yojson.Safe.Util.to_string) "exact")


let%test_unit "receiver expression kinds are distinct" =
  let local = Exp.Lvar (Pvar.mk (Mangled.from_string "object") caller) in
  let class_name = Typ.CStruct (QualifiedCppName.of_list ["Object"]) in
  let field_name = Fieldname.make class_name "member" in
  let member = Exp.Lfield ({exp= local; is_implicit= false}, field_name, StdTyp.int) in
  let index = Exp.Lindex (receiver, Exp.zero) in
  List.iter
    [(local, "Lvar"); (member, "Lfield"); (index, "Lindex"); (receiver, "Var"); (Exp.zero, "Other")]
    ~f:(fun (receiver_exp, kind) ->
      let json = message ~receiver_exp () |> observation in
      assert (String.equal (field "receiver_exp_kind" json |> Yojson.Safe.Util.to_string) kind) )


let%test_unit "approximate dispatch and specialization are not inferred from a body flag" =
  List.iter
    [(false, false); (true, false); (true, true)]
    ~f:(fun (unknown, defined) ->
      let json =
        message ~devirtualization_status:"approximate" ~resolved_callee:(Some named)
          ~call_as_unknown:unknown ~receiver_has_dynamic_type:false ~receiver_is_stack_local:true
          ~named_method_is_defined:(Some defined) ~specialization_requested:unknown ()
        |> observation
      in
      List.iter
        [ ("call_as_unknown", unknown)
        ; ("receiver_has_dynamic_type", false)
        ; ("receiver_is_stack_local", true)
        ; ("named_method_is_defined", defined)
        ; ("specialization_requested", unknown) ]
        ~f:(fun (key, value) ->
          assert (Bool.equal (field key json |> Yojson.Safe.Util.to_bool) value) ) )


let%test_unit "missing identities and attributes are null rather than invented" =
  let json =
    message ~callee_pname:None ~resolved_callee:None ~devirtualization_status:"unresolved"
      ~named_method_is_defined:None ()
    |> observation
  in
  List.iter ["callee_id"; "resolved_callee_id"; "named_method_is_defined"] ~f:(fun key ->
      match field key json with `Null -> () | _ -> assert false )


let%test_unit "Hack function references keep their own resolution status" =
  let json = message ~devirtualization_status:"hack_function_reference" () |> observation in
  assert (
    String.equal
      (field "devirtualization_status" json |> Yojson.Safe.Util.to_string)
      "hack_function_reference" )
