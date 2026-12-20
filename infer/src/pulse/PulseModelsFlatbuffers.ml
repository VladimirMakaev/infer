(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface
open PulseOperationResult.Import
open PulseModelsImport

(* [flatbuffers::Table::GetOptionalFieldOffset(field)] finds a field through the vtable of the
   table, which it reads at [data_ - ReadScalar<soffset_t>(data_)]. No root of the precondition
   reaches that address, so every call returns a fresh offset: a getter that is checked against null
   and then called again can return null the second time.

   Relating the offset to the precondition, for instance as a function of a value read from the
   table, would not do: a field that is absent would become an assumption on the caller's buffer,
   and an unchecked getter on a table passed as a parameter, a real bug, would no longer be
   reported. Instead the first call for a field still returns a fresh offset, and the model records
   it in a memo edge of the vtable keyed by the field (see [PulseOperations.memo_index_access]).
   Later calls on the same table, also through the summaries of the getters, return the recorded
   offset.

   The first call splits on whether the field is present, as the library's own test of the offset
   does; see [field_offsets] for the order of the two outcomes.

   [Table::GetPointer(field)] is left to the library: it reads a second offset, the [uoffset_t]
   stored at the field, and returns [data_ + offset + uoffset]. That read is not kept either, so a
   second call returns another pointer, to another table when the field is a table: a getter called
   again on it is not related to the first call. Saying that the address of [data_] is positive is
   enough for the pointer of a present field not to be null, so a caller that checks that second
   pointer again, for instance in a helper, finds it present too.

   The verifier's helpers ([Table::VerifyField] and the like) check the bounds of every field of a
   table and return no field, so they gain nothing from the record, and recording there makes the
   verification code of a whole schema expensive to analyze: they get a fresh offset each time.

   The vtable is the value of [vtable_field] of the table. That value only stands for the vtable and
   nothing tests it, so taking it from the precondition makes no issue latent. The library hands out
   the address of the vtable in one place, [GetVTable()], and a vtable can be rewritten through it,
   so [get_vtable] gives the table a new one, without recorded offsets. *)

let vtable_field = Fieldname.make PulseOperations.pulse_model_type "__infer_flatbuffers_vtable"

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


(* read [data_] and the start of the vtable offset as the library does, so that the table must still
   be valid *)
let read_data path location callee_procname this astate =
  let* astate, data =
    PulseOperations.eval_access path Read location this
      (FieldAccess (data_field callee_procname))
      astate
  in
  let+ astate, soffset = PulseOperations.eval_access path Read location data Dereference astate in
  (astate, data, soffset)


let is_table_method name proc_desc =
  let proc_name = Procdesc.get_proc_name proc_desc in
  name (Procname.get_method proc_name)
  && Option.exists (Procname.get_class_type_name proc_name) ~f:(fun class_name ->
      String.equal (Typ.Name.name class_name) "flatbuffers::Table" )


let is_verifier_helper = is_table_method (String.is_prefix ~prefix:"Verify")

let is_get_pointer = is_table_method (String.equal "GetPointer")

(* The outcomes of reading the offset of [field] from [proc_desc]: the offset recorded by an earlier
   read, or on a first read, a present field and an absent one. Under the cap on disjuncts, the
   order of the disjuncts that the callers of a getter get decides which of their paths survive.
   That order is not the order listed here: it goes through the summaries of the library's readers,
   and the library's const [GetPointer] adds one more by forwarding to a non-const overload. The
   orders below were measured to make each kind of getter give its callers the order that the
   library's own code gives them, with one absent outcome instead of two, so callers keep the paths
   they kept without the model. The verifier's helpers keep the library's two outcomes, a slot of
   the vtable (possibly 0) or none.

   Only the offset of a present field, which is not 0, is said to be non-negative. Saying it of an
   offset that can be 0 would make that offset the representative of 0 in the formula: a value of
   the caller's precondition that is 0 on the same path, a flag that is false for instance, would
   then hold it, which counts as an assumption on the caller, and every issue on that path would
   become latent. *)
let field_offsets proc_desc ~hist ~ikind vtable field astate =
  let offset_access = PulseOperations.memo_index_access (fst field) in
  let verifier_helper = is_verifier_helper proc_desc in
  match
    if verifier_helper then None else Memory.find_edge_opt (fst vtable) offset_access astate
  with
  | Some offset ->
      [Sat (Ok (astate, offset))]
  | None ->
      let outcome ~nonnegative prune =
        let offset = (AbstractValue.mk_fresh (), hist) in
        let** astate =
          if nonnegative then PulseArithmetic.and_nonnegative (fst offset) astate
          else Sat (Ok astate)
        in
        let** astate = Sat (PulseArithmetic.and_is_int (fst offset) ikind astate) in
        let++ astate = prune (fst offset) astate in
        let astate =
          if verifier_helper then astate
          else Memory.add_memo_edge vtable offset_access offset astate
        in
        (astate, offset)
      in
      let present = outcome ~nonnegative:true PulseArithmetic.prune_ne_zero in
      let absent = outcome ~nonnegative:false PulseArithmetic.prune_eq_zero in
      if verifier_helper then [outcome ~nonnegative:false (fun _ astate -> Sat (Ok astate)); absent]
      else if is_get_pointer proc_desc then [present; absent]
      else [absent; present]


let get_optional_field_offset this (field : AbstractValue.t * ValueHistory.t) : model_no_non_disj =
 fun {analysis_data= {proc_desc}; path; location; callee_procname; ret= ret_id, ret_typ} astate ->
  let hist = Hist.single_call path location "flatbuffers::Table::GetOptionalFieldOffset" in
  let<*> astate, data, _soffset = read_data path location callee_procname this astate in
  let<**> astate = PulseArithmetic.and_positive (fst data) astate in
  let<*> astate, vtable =
    PulseOperations.eval_access path Read location this (FieldAccess vtable_field) astate
  in
  let ikind = match ret_typ.Typ.desc with Tint ikind -> ikind | _ -> Typ.IUShort in
  field_offsets proc_desc ~hist ~ikind vtable field astate
  |> List.concat_map ~f:(fun outcome ->
      let<++> astate, offset = outcome in
      PulseOperations.write_id ret_id offset astate )


let get_vtable this : model_no_non_disj =
 fun {path; location; callee_procname; ret= ret_id, _} astate ->
  let hist = Hist.single_call path location "flatbuffers::Table::GetVTable" in
  let<*> astate, data, soffset = read_data path location callee_procname this astate in
  let<**> astate, vtable =
    PulseArithmetic.eval_binop (AbstractValue.mk_fresh ()) MinusPI
      (AbstractValueOperand (fst data))
      (AbstractValueOperand (fst soffset))
      astate
  in
  let<+> astate =
    PulseOperations.write_field path location ~ref:this vtable_field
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
