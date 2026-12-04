(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
module Domain = PulseAbductiveDomain

let epoch = ValueHistory.epoch

let block_type = Typ.CStruct (QualifiedCppName.of_list ["OwnershipBlock"])

let pointer = Fieldname.make block_type "z_pointer"

let embedded = Fieldname.make block_type "a_embedded"

let source = SourceFile.create ~check_abs_path:false ~check_rel_path:false "embedded_ownership.cpp"

let location = Location.none source

let with_context f =
  let name = Procname.from_string_c_fun "embedded_ownership_unit" in
  let attrs =
    { (ProcAttributes.default source name) with
      formals=
        [ ( Mangled.from_string "out"
          , Typ.mk (Typ.Tptr (StdTyp.void, Typ.Pk_pointer))
          , Annot.Item.empty ) ] }
  in
  let pdesc = Procdesc.from_proc_attributes attrs in
  let saved_language = Language.get_language () in
  Exn.protect
    ~finally:(fun () -> Language.set_language saved_language)
    ~f:(fun () ->
      Language.set_language Language.Clang ;
      PulseContext.with_context_for_testing ~proc_desc:pdesc ~tenv:(Tenv.create ()) ~f:(fun () ->
          f attrs ) )


let store cell value state =
  Domain.Memory.add_edge PulsePathContext.initial (cell, epoch) Dereference (value, epoch) location
    state


let summary ~escape (attrs : ProcAttributes.t) =
  let state = Domain.mk_initial (PulseContext.tenv_exn ()) attrs in
  let root = AbstractValue.mk_fresh () in
  let state = Domain.AddressAttributes.allocate Attribute.CMalloc root location state in
  let state, (embedded_cell, _) =
    Domain.Memory.eval_edge (root, epoch) (FieldAccess embedded) state
  in
  let state, (index, array_cell) =
    match escape with
    | `ArrayCell | `Index ->
        let index = AbstractValue.mk_fresh () in
        let state, (cell, _) =
          Domain.Memory.eval_edge (root, epoch) (ArrayAccess (StdTyp.void, index)) state
        in
        (state, (index, cell))
    | `Embedded | `Pointee ->
        (state, (AbstractValue.mk_fresh (), AbstractValue.mk_fresh ()))
  in
  (* Make the unrelated pointer the most recent branch, as after a helper writes that field.
     The index-only control omits it so that it isolates traversal of index metadata. *)
  let pointee = AbstractValue.mk_fresh () in
  let state =
    match escape with
    | `Index ->
        state
    | `Embedded | `ArrayCell | `Pointee ->
        let state, (pointer_cell, _) =
          Domain.Memory.eval_edge (root, epoch) (FieldAccess pointer) state
        in
        store pointer_cell pointee state
  in
  let state, out =
    Domain.Stack.eval epoch
      (Var.of_pvar (Pvar.mk (Mangled.from_string "out") attrs.proc_name))
      state
  in
  let state, (destination, _) =
    Domain.Memory.eval_edge (ValueOrigin.value out, epoch) Dereference state
  in
  let escaped =
    match escape with
    | `Embedded ->
        embedded_cell
    | `ArrayCell ->
        array_cell
    | `Pointee ->
        pointee
    | `Index ->
        index
  in
  Domain.Summary.of_post attrs location (store destination escaped state)


let no_leak = function SatUnsat.Sat (Ok _) -> () | _ -> assert false

let leaks = function SatUnsat.Sat (Error (`MemoryLeak _)) -> () | _ -> assert false

let%test_unit "a pointer-content branch cannot hide a later escaped embedded field" =
  with_context (fun attrs -> summary ~escape:`Embedded attrs |> no_leak)


let%test_unit "an escaped array cell retains the containing allocation" =
  with_context (fun attrs -> summary ~escape:`ArrayCell attrs |> no_leak)


let%test_unit "escaping a stored pointee does not retain its unrelated allocation" =
  with_context (fun attrs -> summary ~escape:`Pointee attrs |> leaks)


let%test_unit "an array index is metadata rather than an embedded address" =
  with_context (fun attrs -> summary ~escape:`Index attrs |> leaks)
