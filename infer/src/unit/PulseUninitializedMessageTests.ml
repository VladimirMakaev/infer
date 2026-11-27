(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2
module Diagnostic = Pulselib.PulseDiagnostic
module Attribute = Pulselib.PulseAttribute
module Expr = Pulselib.PulseDecompilerExpr
module History = Pulselib.PulseValueHistory
module Timestamp = Pulselib.PulseTimestamp
module Trace = Pulselib.PulseTrace

let variable name =
  Pvar.mk (Mangled.from_string name) (Procname.from_string_c_fun "uninitialized_message_test")


let field name = Fieldname.make (Typ.CStruct (QualifiedCppName.of_list ["MessageFields"])) name

let source name accesses = Expr.SourceExpr ((Expr.PVar (variable name), accesses), None)

let history ?root fields =
  let initial =
    Option.value_map root ~default:History.epoch ~f:(fun name ->
        History.singleton (VariableDeclared (variable name, Location.dummy, Timestamp.t0)) )
  in
  match fields with
  | [] ->
      initial
  | _ ->
      History.sequence
        (StructFieldAddressCreated
           (RevList.of_list (List.map fields ~f:field), Location.dummy, Timestamp.incr Timestamp.t0)
        )
        initial


let message ?root fields expr =
  let trace = Trace.Immediate {location= Location.dummy; history= history ?root fields} in
  Diagnostic.get_message_and_suggestion
    (ReadUninitialized {typ= Attribute.UninitializedTyp.Value; expr; calling_context= []; trace})


let check ?root fields expr expected _ =
  assert_equal ~printer:(fun (text, _) -> text) (expected, None) (message ?root fields expr)


let tests =
  "pulse_uninitialized_message"
  >::: [ "local field"
         >:: check ["second"]
               (source "p" [FieldAccess (field "second")])
               "`p.second` is read without initialization"
       ; "pointer field"
         >:: check ["second"]
               (source "q" [Dereference; FieldAccess (field "second")])
               "`q->second` is read without initialization"
       ; "nested field"
         >:: check ["inner"; "second"]
               (source "o" [FieldAccess (field "inner"); FieldAccess (field "second")])
               "`o.inner.second` is read without initialization"
       ; "unknown root keeps field"
         >:: check ["second"] (Unknown None) "`second` is read without initialization"
       ; "unknown root keeps nested fields"
         >:: check ["inner"; "second"] (Unknown None)
               "`inner.second` is read without initialization"
       ; "no path stays generic"
         >:: check [] (source "ignored" []) "a value is read without initialization"
       ; "scalar trace ignores expression"
         >:: check ~root:"x" [] (source "ignored" []) "`x` is read without initialization"
       ; "trace root and fields ignore expression"
         >:: check ~root:"p" ["second"] (source "ignored" [])
               "`p.second` is read without initialization"
       ; "copy trace keeps root"
         >:: check ~root:"copy" ["first"] (Unknown None)
               "`copy.first` is read without initialization" ]
