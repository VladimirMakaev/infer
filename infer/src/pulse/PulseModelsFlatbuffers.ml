(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseOperationResult.Import
open PulseModelsImport

(* [flatbuffers::Table::GetOptionalFieldOffset(field)] finds a field through the vtable of the table,
   which it reads at [data_ - ReadScalar<soffset_t>(data_)]. That address is a term of the formula,
   not a cell reachable from the roots of the precondition, so a summary cannot keep what was read
   there: every call returns a fresh offset, and a getter that is checked against null and then
   called again can return null the second time. The read API never writes a vtable, so the offset
   is a function of the table and of the field. Make the same reads of [data_] as the library, so
   that the table is still required to be valid, and return that function.

   The table is named by the value of a field of the model's own, [table_field], which no code reads
   or computes with. The address of [data_] would not do: the getters do their pointer arithmetic on
   it, and an argument that the arithmetic rewrites no longer matches the same call made earlier.
   Nor would the address of the table: it is computed from the bytes of the buffer, so the absence
   of a field would become an assumption on the input, and an unchecked getter, a real bug, would no
   longer be reported.

   The offset is a function of the table only as long as its vtable does not change. The library
   hands out the address of the vtable in one place, [GetVTable()], and a vtable can be rewritten
   through it, so [get_vtable] names the table afresh: the offsets read after it are not tied to the
   ones read before. *)
let field_offset = Formula.Procname (Procname.from_string_c_fun "__infer_flatbuffers_field_offset")

let table_field = Fieldname.make PulseOperations.pulse_model_type "__infer_flatbuffers_table"

let data_field callee_procname =
  let table =
    match Procname.get_class_type_name callee_procname with
    | Some name ->
        name
    | None ->
        Typ.Name.Cpp.from_qual_name NoTemplate ~is_union:false
          (QualifiedCppName.of_list ["flatbuffers"; "Table"])
  in
  Fieldname.make table "data_"


let get_optional_field_offset this (field : AbstractValue.t * ValueHistory.t) : model_no_non_disj =
 fun {path; location; callee_procname; ret= ret_id, ret_typ} astate ->
  let desc = "flatbuffers::Table::GetOptionalFieldOffset" in
  let<*> astate, data =
    PulseOperations.eval_access path Read location this
      (FieldAccess (data_field callee_procname))
      astate
  in
  let<*> astate, _soffset =
    PulseOperations.eval_access path Read location data Dereference astate
  in
  let<*> astate, table =
    PulseOperations.eval_deref_access path Read location this (FieldAccess table_field) astate
  in
  let offset = AbstractValue.mk_fresh () in
  let<**> astate =
    PulseArithmetic.and_equal (AbstractValueOperand offset)
      (FunctionApplicationOperand {f= field_offset; actuals= [fst table; fst field]})
      astate
  in
  let<**> astate = PulseArithmetic.and_nonnegative offset astate in
  let ikind = match ret_typ.Typ.desc with Tint ikind -> ikind | _ -> Typ.IUShort in
  let<++> astate = PulseArithmetic.and_is_int offset ikind astate in
  PulseOperations.write_id ret_id (offset, Hist.single_call path location desc) astate


let get_vtable this : model_no_non_disj =
 fun {path; location; callee_procname; ret= ret_id, _} astate ->
  let hist = Hist.single_call path location "flatbuffers::Table::GetVTable" in
  let<*> astate, data =
    PulseOperations.eval_access path Read location this
      (FieldAccess (data_field callee_procname))
      astate
  in
  let<*> astate, soffset = PulseOperations.eval_access path Read location data Dereference astate in
  let<**> astate, vtable =
    PulseArithmetic.eval_binop (AbstractValue.mk_fresh ()) MinusPI
      (AbstractValueOperand (fst data))
      (AbstractValueOperand (fst soffset))
      astate
  in
  let<+> astate =
    PulseOperations.write_deref_field path location ~ref:this table_field
      ~obj:(AbstractValue.mk_fresh (), hist)
      astate
  in
  PulseOperations.write_id ret_id (vtable, hist) astate


let matchers : matcher list =
  let open ProcnameDispatcher.Call in
  [ -"flatbuffers" &:: "Table" &:: "GetOptionalFieldOffset" <>$ capt_arg_payload $+ capt_arg_payload
    $--> get_optional_field_offset |> with_non_disj
  ; -"flatbuffers" &:: "Table" &:: "GetVTable" <>$ capt_arg_payload $--> get_vtable |> with_non_disj
  ]
  |> List.map ~f:(ProcnameDispatcher.Call.contramap_arg_payload ~f:ValueOrigin.addr_hist)
