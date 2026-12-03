(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
module Domain = PulseAbductiveDomain
module Read = PulseArrayRead

let ok = function SatUnsat.Sat (PulseResult.Ok value) -> value | _ -> assert false

let pointer_typ = Typ.mk (Typ.Tptr (StdTyp.char, Typ.Pk_pointer))

let row_type = Typ.CStruct (QualifiedCppName.of_list ["ArrayReadRow"])

let text = Fieldname.make row_type "text"

let result = Fieldname.make row_type "result"

let with_test_context f =
  let saved_language = Language.get_language () in
  let name = Procname.from_string_c_fun "array_read_unit" in
  let attrs = ProcAttributes.default (SourceFile.invalid __FILE__) name in
  let tenv = Tenv.create () in
  Exn.protect
    ~finally:(fun () -> Language.set_language saved_language)
    ~f:(fun () ->
      Language.set_language Language.Clang ;
      PulseContext.with_context_for_testing ~proc_desc:(Procdesc.from_proc_attributes attrs) ~tenv
        ~f:(fun () -> f () ) )


let store cell value astate =
  Domain.Memory.add_edge PulsePathContext.initial (cell, ValueHistory.epoch) Dereference
    (value, ValueHistory.epoch) Location.dummy astate


let walk_fields astate cell fields =
  List.fold fields ~init:(astate, cell) ~f:(fun (astate, cell) field ->
      let astate, (next, _) =
        Domain.Memory.eval_edge (cell, ValueHistory.epoch) (FieldAccess field) astate
      in
      (astate, next) )


let table ?(fields = []) ?astate ?(name = "rows") values =
  let proc_desc = PulseContext.proc_desc () |> Option.value_exn in
  let attrs = Procdesc.get_attributes proc_desc in
  let tenv = PulseContext.tenv_exn () in
  let astate = Option.value astate ~default:(Domain.mk_initial tenv attrs) in
  let pvar = Pvar.mk (Mangled.from_string name) (Procdesc.get_proc_name proc_desc) in
  let astate, origin = Domain.Stack.eval ValueHistory.epoch (Var.of_pvar pvar) astate in
  let base = ValueOrigin.value origin in
  let astate, cells =
    List.foldi values ~init:(astate, []) ~f:(fun i (astate, cells) nonnull ->
        let astate, index = PulseArithmetic.absval_of_int astate (IntLit.of_int i) in
        let astate, (element, _) =
          Domain.Memory.eval_edge (base, ValueHistory.epoch)
            (ArrayAccess (StdTyp.void, index))
            astate
        in
        let astate, cell = walk_fields astate element fields in
        let value = AbstractValue.mk_fresh () in
        let astate =
          PulseArithmetic.and_eq_const value
            (if nonnull then Const.Cstr "literal" else Const.Cint IntLit.zero)
            astate
          |> ok
        in
        (store cell value astate, cell :: cells) )
  in
  (astate, base, pvar, List.rev cells)


let index mode astate =
  let input = AbstractValue.mk_fresh () and output = AbstractValue.mk_fresh () in
  let operand = PulseArithmetic.AbstractValueOperand input in
  let constant i = PulseArithmetic.ConstOperand (Const.Cint (IntLit.of_int i)) in
  match mode with
  | `Mask ->
      PulseArithmetic.eval_binop output Binop.BAnd operand (constant 1) astate |> ok
  | `Modulo ->
      let astate = PulseArithmetic.and_nonnegative input astate |> ok in
      PulseArithmetic.eval_binop output Binop.Mod operand (constant 2) astate |> ok
  | `Compared ->
      let astate = PulseArithmetic.prune_nonnegative input astate |> ok in
      let astate =
        PulseArithmetic.prune_binop ~negated:false Binop.Lt operand (constant 2) astate |> ok
      in
      (astate, input)
  | `Unbounded ->
      (astate, input)
  | `Negative ->
      let astate = PulseArithmetic.and_eq_int input IntLit.minus_one astate |> ok in
      (astate, input)


let read ?(fields = []) astate base pvar index =
  let astate, (element, _) =
    Domain.Memory.eval_edge (base, ValueHistory.epoch) (ArrayAccess (StdTyp.void, index)) astate
  in
  let astate, cell = walk_fields astate element fields in
  let astate, dest = Domain.Memory.eval_edge (cell, ValueHistory.epoch) Dereference astate in
  let exp =
    List.fold fields
      ~init:(Exp.Lindex (Exp.Lvar pvar, Exp.Var (Ident.create_fresh Ident.knormal)))
      ~f:(fun exp field -> Exp.Lfield ({exp; is_implicit= false}, field, StdTyp.void))
  in
  ( astate
  , cell
  , exp
  , ValueOrigin.InMemory {src= (cell, ValueHistory.epoch); access= Dereference; dest} )


let refined ?(volatile_access = false) exp origin astate =
  Read.refine ~typ:pointer_typ ~volatile_access ~exp origin astate |> ok


let%test_unit "masked and compared indices share the current finite interval query" =
  with_test_context (fun () ->
      List.iter [`Mask; `Compared] ~f:(fun mode ->
          let astate, base, pvar, _ = table [true; true] in
          let astate, index = index mode astate in
          let lower, upper =
            Formula.finite_integer_bounds astate.Domain.path_condition index |> Option.value_exn
          in
          assert (IntLit.iszero lower && IntLit.eq upper IntLit.one) ;
          let astate, _, exp, origin = read astate base pvar index in
          let after, value = refined exp origin astate in
          assert (Formula.is_known_nonzero after.Domain.path_condition (ValueOrigin.value value)) ;
          assert (ValueOrigin.equal origin value) ) )


let%test_unit "a null in range prevents strengthening but an excluded null does not" =
  with_test_context (fun () ->
      List.iter
        [([true; false], false); ([true; true; false], true)]
        ~f:(fun (values, expected) ->
          let astate, base, pvar, _ = table values in
          let astate, index = index `Mask astate in
          let astate, cell, exp, origin = read astate base pvar index in
          assert (Bool.equal (Read.proves_nonnull ~exp ~cell astate) expected) ;
          let astate, after = refined exp origin astate in
          assert (ValueOrigin.equal origin after) ;
          assert (
            Bool.equal
              (Formula.is_known_nonzero astate.Domain.path_condition (ValueOrigin.value after))
              expected ) ) )


let%test_unit "missing cells unbounded indices and negative indices retain the original read" =
  with_test_context (fun () ->
      List.iter [`Mask; `Unbounded; `Negative] ~f:(fun mode ->
          let astate, base, pvar, _ = table [true] in
          let astate, index = index mode astate in
          let astate, _, exp, origin = read astate base pvar index in
          let declined, after = refined exp origin astate in
          assert (
            ValueOrigin.equal origin after
            && not
                 (Formula.is_known_nonzero declined.Domain.path_condition (ValueOrigin.value after)) ) ) )


let%test_unit "a read after a concrete null store does not inherit the previous value's constraint"
    =
  with_test_context (fun () ->
      let astate, base, pvar, cells = table [true; true] in
      let astate, index = index `Mask astate in
      let astate, _, exp, origin = read astate base pvar index in
      let astate, previous = refined exp origin astate in
      assert (ValueOrigin.equal origin previous) ;
      assert (Formula.is_known_nonzero astate.Domain.path_condition (ValueOrigin.value previous)) ;
      let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
      let astate = store (List.hd_exn cells) zero astate in
      let astate, cell, exp, current = read astate base pvar index in
      assert (not (Read.proves_nonnull ~exp ~cell astate)) ;
      let astate, next = refined exp current astate in
      assert (not (Formula.is_known_nonzero astate.Domain.path_condition (ValueOrigin.value next))) ;
      assert (Formula.is_known_nonzero astate.Domain.path_condition (ValueOrigin.value previous)) )


let%test_unit "a store through an independent symbolic cell blocks the common property" =
  with_test_context (fun () ->
      let astate, base, pvar, _ = table [true; true] in
      let astate, written_index = index `Mask astate in
      let astate, alias, _, _ = read astate base pvar written_index in
      let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
      let astate = store alias zero astate in
      let astate, queried_index = index `Mask astate in
      let astate, cell, exp, origin = read astate base pvar queried_index in
      assert (not (Read.proves_nonnull ~exp ~cell astate)) ;
      let declined, after = refined exp origin astate in
      assert (
        ValueOrigin.equal origin after
        && not (Formula.is_known_nonzero declined.Domain.path_condition (ValueOrigin.value after)) ) )


let%test_unit "a symbolic store stays reachable while other symbolic cells are refreshed" =
  with_test_context (fun () ->
      let astate, base, pvar, _ = table [true; true] in
      let astate, queried_index = index `Mask astate in
      let astate, _, exp, original = read astate base pvar queried_index in
      let astate, previous = refined exp original astate in
      let astate, written_index = index `Mask astate in
      let astate, alias, _, _ = read astate base pvar written_index in
      let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
      let astate = store alias zero astate in
      let astate, _, _, written = read astate base pvar written_index in
      assert (PulseArithmetic.is_known_zero astate (ValueOrigin.value written)) ;
      let astate, cell, exp, current = read astate base pvar queried_index in
      assert (not (Read.proves_nonnull ~exp ~cell astate)) ;
      let astate, next = refined exp current astate in
      assert (not (Formula.is_known_nonzero astate.Domain.path_condition (ValueOrigin.value next))) ;
      assert (Formula.is_known_nonzero astate.Domain.path_condition (ValueOrigin.value previous)) )


let%test_unit "an unrelated array store leaves the previous symbolic read attached" =
  with_test_context (fun () ->
      let astate, base, pvar, _ = table [true; true] in
      let astate, queried_index = index `Mask astate in
      let astate, _, exp, original = read astate base pvar queried_index in
      let astate, previous = refined exp original astate in
      let other = AbstractValue.mk_fresh () in
      let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
      let astate, (other_cell, _) =
        Domain.Memory.eval_edge (other, ValueHistory.epoch) (ArrayAccess (StdTyp.void, zero)) astate
      in
      let astate = store other_cell zero astate in
      let _, _, _, next = read astate base pvar queried_index in
      assert (AbstractValue.equal (ValueOrigin.value previous) (ValueOrigin.value next)) )


let%test_unit "post-cell replacement refreshes the same array's symbolic storage" =
  with_test_context (fun () ->
      let astate, base, pvar, cells = table [true; true] in
      let astate, queried_index = index `Mask astate in
      let astate, _, exp, original = read astate base pvar queried_index in
      let astate, previous = refined exp original astate in
      let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
      let edges =
        PulseBaseMemory.Edges.add Dereference (zero, ValueHistory.epoch) PulseBaseMemory.Edges.empty
      in
      let astate = Domain.set_post_edges (List.hd_exn cells) edges astate in
      let astate, cell, exp, current = read astate base pvar queried_index in
      assert (not (Read.proves_nonnull ~exp ~cell astate)) ;
      let astate, next = refined exp current astate in
      assert (not (Formula.is_known_nonzero astate.Domain.path_condition (ValueOrigin.value next))) ;
      assert (Formula.is_known_nonzero astate.Domain.path_condition (ValueOrigin.value previous)) )


let%test_unit "the exact field path retains text after a symbolic write to result" =
  with_test_context (fun () ->
      let astate, base, pvar, _ = table ~fields:[text] [true; true] in
      let astate, written_index = index `Mask astate in
      let astate, cell, _, _ = read ~fields:[result] astate base pvar written_index in
      let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
      let astate = store cell zero astate in
      let astate, queried_index = index `Mask astate in
      let astate, _, exp, origin = read ~fields:[text] astate base pvar queried_index in
      let after, snapshot = refined exp origin astate in
      assert (Formula.is_known_nonzero after.Domain.path_condition (ValueOrigin.value snapshot)) )


let%test_unit "a symbolic write to the selected field blocks its property" =
  with_test_context (fun () ->
      let astate, base, pvar, _ = table ~fields:[text] [true; true] in
      let astate, written_index = index `Mask astate in
      let astate, cell, _, _ = read ~fields:[text] astate base pvar written_index in
      let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
      let astate = store cell zero astate in
      let astate, queried_index = index `Mask astate in
      let astate, _, exp, origin = read ~fields:[text] astate base pvar queried_index in
      let declined, after = refined exp origin astate in
      assert (
        ValueOrigin.equal origin after
        && not (Formula.is_known_nonzero declined.Domain.path_condition (ValueOrigin.value after)) ) )


let%test_unit "volatile reads and a value with attributes keep all existing read information" =
  with_test_context (fun () ->
      let astate, base, pvar, _ = table [true; true] in
      let astate, index = index `Mask astate in
      let astate, _, exp, origin = read astate base pvar index in
      let declined, after = refined ~volatile_access:true exp origin astate in
      assert (
        ValueOrigin.equal origin after
        && not (Formula.is_known_nonzero declined.Domain.path_condition (ValueOrigin.value after)) ) ;
      let astate =
        Domain.AddressAttributes.add_one (ValueOrigin.value origin) Attribute.Initialized astate
      in
      let declined, after = refined exp origin astate in
      assert (
        ValueOrigin.equal origin after
        && not (Formula.is_known_nonzero declined.Domain.path_condition (ValueOrigin.value after)) ) )


let%test_unit "whole concrete and symbolic element writes cannot preserve old field proofs" =
  with_test_context (fun () ->
      List.iter [false; true] ~f:(fun symbolic ->
          let astate, base, pvar, _ = table ~fields:[text] [true; true] in
          let astate, written_index =
            if symbolic then index `Mask astate
            else PulseArithmetic.absval_of_int astate IntLit.zero
          in
          let astate, _, _, _ = read ~fields:[text] astate base pvar written_index in
          let element, _ =
            Domain.Memory.find_edge_opt base (ArrayAccess (StdTyp.void, written_index)) astate
            |> Option.value_exn
          in
          let astate = store element (AbstractValue.mk_fresh ()) astate in
          let astate, queried_index = index `Mask astate in
          let astate, _, exp, origin = read ~fields:[text] astate base pvar queried_index in
          let declined, after = refined exp origin astate in
          assert (
            ValueOrigin.equal origin after
            && not
                 (Formula.is_known_nonzero declined.Domain.path_condition (ValueOrigin.value after)) ) ) )


let%test_unit "an opaque effect on the array prevents initializer-based strengthening" =
  with_test_context (fun () ->
      let astate, base, pvar, _ = table [true; true] in
      let astate = Domain.apply_unknown_effect ValueHistory.epoch base astate in
      let astate, index = index `Mask astate in
      let astate, _, exp, origin = read astate base pvar index in
      let declined, after = refined exp origin astate in
      assert (
        ValueOrigin.equal origin after
        && not (Formula.is_known_nonzero declined.Domain.path_condition (ValueOrigin.value after)) ) )


let%test_unit "whole-array replacement cannot reuse old element edges" =
  with_test_context (fun () ->
      let astate, base, pvar, _ = table [true; true] in
      let astate = store base (AbstractValue.mk_fresh ()) astate in
      let astate, index = index `Mask astate in
      let astate, _, exp, origin = read astate base pvar index in
      let declined, after = refined exp origin astate in
      assert (
        ValueOrigin.equal origin after
        && not (Formula.is_known_nonzero declined.Domain.path_condition (ValueOrigin.value after)) ) )


let%test_unit "finite bounds refuse a one-sided or excluded interval" =
  with_test_context (fun () ->
      assert (Option.is_none (PulseCItv.finite_bounds PulseCItv.nonnegative)) ;
      assert (Option.is_none (PulseCItv.finite_bounds PulseCItv.unknown)) ;
      let lower, upper =
        PulseCItv.finite_bounds (PulseCItv.equal_to IntLit.one) |> Option.value_exn
      in
      assert (IntLit.eq lower IntLit.one && IntLit.eq upper IntLit.one) )


let%test_unit "the 32-cell cap is independent of the traversal budget" =
  with_test_context (fun () ->
      List.iter
        [(32, true); (33, false)]
        ~f:(fun (bound, expected) ->
          let astate, base, pvar, _ = table (List.init bound ~f:(fun _ -> true)) in
          let input = AbstractValue.mk_fresh () in
          let astate = PulseArithmetic.prune_nonnegative input astate |> ok in
          let astate =
            PulseArithmetic.prune_binop ~negated:false Binop.Lt
              (PulseArithmetic.AbstractValueOperand input)
              (PulseArithmetic.ConstOperand (Const.Cint (IntLit.of_int bound)))
              astate
            |> ok
          in
          let astate, cell, exp, origin = read astate base pvar input in
          assert (Bool.equal (Read.proves_nonnull ~exp ~cell astate) expected) ;
          let astate, after = refined exp origin astate in
          assert (ValueOrigin.equal origin after) ;
          assert (
            Bool.equal
              (Formula.is_known_nonzero astate.Domain.path_condition (ValueOrigin.value after))
              expected ) ) )


let%test_unit "modulo retains its signed bound unless the output is constrained nonnegative" =
  with_test_context (fun () ->
      let astate, base, pvar, _ = table [true; true] in
      let astate, index = index `Modulo astate in
      let lower, upper =
        Formula.finite_integer_bounds astate.Domain.path_condition index |> Option.value_exn
      in
      assert (IntLit.eq lower IntLit.minus_one && IntLit.eq upper IntLit.one) ;
      let astate, _, exp, origin = read astate base pvar index in
      let declined, after = refined exp origin astate in
      assert (
        ValueOrigin.equal origin after
        && not (Formula.is_known_nonzero declined.Domain.path_condition (ValueOrigin.value after)) ) ;
      let astate = PulseArithmetic.prune_nonnegative index astate |> ok in
      let astate, cell, exp, origin = read astate base pvar index in
      assert (Read.proves_nonnull ~exp ~cell astate) ;
      let astate, after = refined exp origin astate in
      assert (ValueOrigin.equal origin after) ;
      assert (Formula.is_known_nonzero astate.Domain.path_condition (ValueOrigin.value after)) )


let%test_unit "an opaque root alone prevents a proof even when all descendants are clean" =
  with_test_context (fun () ->
      let astate, base, pvar, cells = table [true; true] in
      let astate, index = index `Mask astate in
      let astate, cell, exp, origin = read astate base pvar index in
      assert (Read.proves_nonnull ~exp ~cell astate) ;
      let astate =
        Domain.AddressAttributes.add_one base
          (Attribute.UnknownEffect (CallEvent.Model "opaque", ValueHistory.epoch))
          astate
      in
      List.iter (cell :: cells) ~f:(fun cell ->
          assert (not (Domain.AddressAttributes.has_unknown_effect cell astate)) ;
          let value, _ = Domain.Memory.find_edge_opt cell Dereference astate |> Option.value_exn in
          assert (not (Domain.AddressAttributes.has_unknown_effect value astate)) ) ;
      assert (not (Read.proves_nonnull ~exp ~cell astate)) ;
      let declined, after = refined exp origin astate in
      assert (
        ValueOrigin.equal origin after
        && not (Formula.is_known_nonzero declined.Domain.path_condition (ValueOrigin.value after)) ) )


let%test_unit "a repeated read observes a field store through the previous read" =
  with_test_context (fun () ->
      List.iter [false; true] ~f:(fun refine ->
          let astate, base, pvar, _ = table [true; true] in
          let astate, index = index `Mask astate in
          let astate, _, exp, original = read astate base pvar index in
          let astate, first = if refine then refined exp original astate else (astate, original) in
          let astate, field_cell = walk_fields astate (ValueOrigin.value first) [text] in
          let astate, null = PulseArithmetic.absval_of_int astate IntLit.zero in
          let astate = store field_cell null astate in
          let astate, _, exp, original = read astate base pvar index in
          let astate, second = if refine then refined exp original astate else (astate, original) in
          let sees_null =
            Domain.Memory.find_edge_opt (ValueOrigin.value second) (FieldAccess text) astate
            |> Option.bind ~f:(fun (field, _) ->
                Domain.Memory.find_edge_opt field Dereference astate )
            |> Option.exists ~f:(fun (value, _) -> PulseArithmetic.is_known_zero astate value)
          in
          assert sees_null ) )


let%test_unit "a repeated read observes invalidation through the previous read" =
  with_test_context (fun () ->
      List.iter [false; true] ~f:(fun refine ->
          let astate, base, pvar, _ = table [true; true] in
          let astate, index = index `Mask astate in
          let astate, _, exp, original = read astate base pvar index in
          let astate, first = if refine then refined exp original astate else (astate, original) in
          let astate =
            Domain.AddressAttributes.invalidate (ValueOrigin.addr_hist first) Invalidation.CppDelete
              Location.dummy astate
          in
          let astate, _, exp, original = read astate base pvar index in
          let astate, second = if refine then refined exp original astate else (astate, original) in
          assert (
            Domain.AddressAttributes.find_opt `Post (ValueOrigin.value second) astate
            |> Option.exists ~f:(fun attrs -> Option.is_some (Attributes.get_invalid attrs)) ) ) )


let%test_unit "a nested test context restores the previous procedure even on an exception" =
  with_test_context (fun () ->
      let original_proc = PulseContext.proc_desc () |> Option.value_exn in
      let original_tenv = PulseContext.tenv_exn () in
      let attrs =
        ProcAttributes.default (SourceFile.invalid __FILE__)
          (Procname.from_string_c_fun "nested_array_read_unit")
      in
      let proc_desc = Procdesc.from_proc_attributes attrs in
      let tenv = Tenv.create () in
      let raised =
        try
          PulseContext.with_context_for_testing ~proc_desc ~tenv ~f:(fun () ->
              assert (phys_equal (PulseContext.proc_desc () |> Option.value_exn) proc_desc) ;
              assert (phys_equal (PulseContext.tenv_exn ()) tenv) ;
              (raise Exit : unit) ) ;
          false
        with Exit -> true
      in
      assert raised ;
      assert (phys_equal (PulseContext.proc_desc () |> Option.value_exn) original_proc) ;
      assert (phys_equal (PulseContext.tenv_exn ()) original_tenv) )


let%test_unit "an element alias stays attached after another cell store" =
  with_test_context (fun () ->
      List.iter
        [(false, true); (true, false); (true, true)]
        ~f:(fun (prove, other_store) ->
          List.iter [[]; [text]] ~f:(fun fields ->
              let astate, base, pvar, cells = table ~fields [true; true] in
              let astate, k = index `Mask astate in
              let astate, slot, exp, original = read ~fields astate base pvar k in
              let astate = if prove then fst (refined exp original astate) else astate in
              let astate =
                if other_store then store (List.hd_exn cells) (AbstractValue.mk_fresh ()) astate
                else astate
              in
              let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
              let astate = store slot zero astate in
              let astate, current_slot, _, current = read ~fields astate base pvar k in
              assert (AbstractValue.equal slot current_slot) ;
              assert (PulseArithmetic.is_known_zero astate (ValueOrigin.value current)) ) ) )


let%test_unit "symbolic stores preserve the concrete cells and their storage aliases" =
  with_test_context (fun () ->
      let astate, base, pvar, cells = table [true; true] in
      let values =
        List.map cells ~f:(fun cell ->
            Domain.Memory.find_edge_opt cell Dereference astate |> Option.value_exn |> fst )
      in
      let astate, k = index `Mask astate in
      let astate, symbolic_cell, exp, origin = read astate base pvar k in
      let astate, _ = refined exp origin astate in
      let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
      let astate = store symbolic_cell zero astate in
      List.iter2_exn cells values ~f:(fun cell previous ->
          let current, _ =
            Domain.Memory.find_edge_opt cell Dereference astate |> Option.value_exn
          in
          assert (AbstractValue.equal previous current) ;
          assert (Formula.is_known_nonzero astate.Domain.path_condition current) ) )


let%test_unit "a pointee store leaves other symbolic cells and loaded values attached" =
  with_test_context (fun () ->
      let astate, base, pvar, _ = table [true; true] in
      let astate, first_index = index `Mask astate in
      let astate, _, exp, first = read astate base pvar first_index in
      let astate, first = refined exp first astate in
      let astate, other_index = index `Mask astate in
      let astate, _, exp, other = read astate base pvar other_index in
      let astate, other = refined exp other astate in
      let astate, field_cell = walk_fields astate (ValueOrigin.value first) [text] in
      let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
      let astate = store field_cell zero astate in
      let astate, _, _, current = read astate base pvar other_index in
      assert (AbstractValue.equal (ValueOrigin.value other) (ValueOrigin.value current)) ;
      let astate, _, _, first_current = read astate base pvar first_index in
      let value, _ =
        Domain.Memory.find_edge_opt (ValueOrigin.value first_current) (FieldAccess text) astate
        |> Option.value_exn
      in
      let value, _ = Domain.Memory.find_edge_opt value Dereference astate |> Option.value_exn in
      assert (PulseArithmetic.is_known_zero astate value) )


let%test_unit "a concrete field null store retires the previous symbolic field proof" =
  with_test_context (fun () ->
      List.iter [false; true] ~f:(fun prove ->
          let astate, base, pvar, cells = table ~fields:[text] [true; true] in
          let astate, k = index `Mask astate in
          let astate, _, exp, origin = read ~fields:[text] astate base pvar k in
          let astate = if prove then fst (refined exp origin astate) else astate in
          let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
          let astate = store (List.hd_exn cells) zero astate in
          let astate, _, exp, origin = read ~fields:[text] astate base pvar k in
          let astate, current = refined exp origin astate in
          assert (
            not (Formula.is_known_nonzero astate.Domain.path_condition (ValueOrigin.value current)) ) ) )


let%test_unit "only proven roots refresh and every proven root is retained" =
  with_test_context (fun () ->
      let astate, base, pvar, cells = table [true; true] in
      let astate, k = index `Mask astate in
      let astate, _, exp, origin = read astate base pvar k in
      let astate, _ = refined exp origin astate in
      let astate, other_base, other_pvar, other_cells =
        table ~astate ~name:"other_rows" [true; true]
      in
      let astate, other_index = index `Mask astate in
      let astate, _, other_exp, other_origin = read astate other_base other_pvar other_index in
      let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
      let written = store (List.hd_exn other_cells) zero astate in
      let _, _, _, unchanged = read written other_base other_pvar other_index in
      assert (AbstractValue.equal (ValueOrigin.value other_origin) (ValueOrigin.value unchanged)) ;
      let astate, _ = refined other_exp other_origin astate in
      let astate = store (List.hd_exn cells) zero astate in
      let astate = store (List.hd_exn other_cells) zero astate in
      List.iter
        [(base, pvar, k); (other_base, other_pvar, other_index)]
        ~f:(fun (base, pvar, k) ->
          let astate, _, exp, origin = read astate base pvar k in
          let astate, current = refined exp origin astate in
          assert (
            not (Formula.is_known_nonzero astate.Domain.path_condition (ValueOrigin.value current)) ) ) )


let%test_unit "mapped roots refresh caller storage and a missing mapping retains the full fallback"
    =
  with_test_context (fun () ->
      List.iter [false; true] ~f:(fun missing ->
          let astate, base, pvar, cells = table [true; true] in
          let astate, k = index `Mask astate in
          let astate, _, exp, origin = read astate base pvar k in
          let astate, _ = refined exp origin astate in
          let callee_root = AbstractValue.mk_fresh () in
          let roots = Domain.ArrayReadRoots.add callee_root Domain.ArrayReadRoots.empty in
          let mapped =
            Domain.ArrayReadRoots.map roots ~f:(fun _ -> if missing then None else Some base)
          in
          let astate = Domain.set_array_read_roots mapped astate in
          let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
          let astate = store (List.hd_exn cells) zero astate in
          let astate, _, exp, origin = read astate base pvar k in
          let astate, current = refined exp origin astate in
          assert (
            not (Formula.is_known_nonzero astate.Domain.path_condition (ValueOrigin.value current)) ) ) )


let%test_unit "joins translate proven roots to joined storage" =
  with_test_context (fun () ->
      let make () =
        let astate, base, pvar, _ = table [true; true] in
        let astate, k = index `Mask astate in
        let astate, _, exp, origin = read astate base pvar k in
        let astate, _ = refined exp origin astate in
        (astate, pvar)
      in
      let left, pvar = make () and right, _ = make () in
      let joined, _ =
        PulseJoin.join (left, PulsePathContext.initial) (right, PulsePathContext.initial)
      in
      let base =
        Domain.Stack.find_opt (Var.of_pvar pvar) joined |> Option.value_exn |> ValueOrigin.value
      in
      match joined.Domain.array_read_roots with
      | Unknown ->
          assert false (* Both roots have complete provenance in this join. *)
      | Known roots ->
          assert (AbstractValue.Set.mem base roots) )


let%test_unit "unchanged stores do not repeatedly refresh other symbolic values" =
  with_test_context (fun () ->
      let astate, base, pvar, cells = table [true; true] in
      let astate, k = index `Mask astate in
      let astate, _, exp, origin = read astate base pvar k in
      let astate, _ = refined exp origin astate in
      let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
      let changed = store (List.hd_exn cells) zero astate in
      let changed, _, _, after_first = read changed base pvar k in
      let unchanged = store (List.hd_exn cells) zero changed in
      let unchanged, _, _, after_second = read unchanged base pvar k in
      assert (AbstractValue.equal (ValueOrigin.value after_first) (ValueOrigin.value after_second)) ;
      let unchanged, one = PulseArithmetic.absval_of_int unchanged IntLit.one in
      let changed_again = store (List.hd_exn cells) one unchanged in
      let _, _, _, after_third = read changed_again base pvar k in
      assert (
        not (AbstractValue.equal (ValueOrigin.value after_second) (ValueOrigin.value after_third)) ) )


let%test_unit "writing one field keeps the explicitly written element's other field" =
  with_test_context (fun () ->
      let astate, base, pvar, _ = table ~fields:[text] [true; true] in
      let astate, k = index `Mask astate in
      let astate, text_cell, exp, origin = read ~fields:[text] astate base pvar k in
      let astate, _ = refined exp origin astate in
      let astate, (element, _) =
        Domain.Memory.eval_edge (base, ValueHistory.epoch) (ArrayAccess (StdTyp.void, k)) astate
      in
      let astate, sibling_cell = walk_fields astate element [result] in
      let value = AbstractValue.mk_fresh () in
      let astate = store sibling_cell value astate in
      let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
      let astate = store text_cell zero astate in
      let sibling, _ =
        Domain.Memory.find_edge_opt sibling_cell Dereference astate |> Option.value_exn
      in
      assert (AbstractValue.equal value sibling) )


let%test_unit "proof stats count analysis scopes once and only actual write refreshes" =
  with_test_context (fun () ->
      let procedures () = Stats.get_pulse_array_read_procedures_with_proofs (Stats.get ()) in
      let writes () = Stats.get_pulse_array_read_writes_refreshed (Stats.get ()) in
      let before_procedures = procedures () and before_writes = writes () in
      Read.with_proof_stats (fun () ->
          let astate, base, pvar, cells = table [true; true] in
          let astate, k = index `Mask astate in
          let astate, _, exp, origin = read astate base pvar k in
          let astate, _ = refined exp origin astate in
          let astate, k2 = index `Mask astate in
          let astate, _, exp, origin = read astate base pvar k2 in
          let astate, _ = refined exp origin astate in
          assert (Int.equal (procedures ()) (before_procedures + 1)) ;
          Read.with_proof_stats (fun () ->
              let nested, base, pvar, _ = table [true; true] in
              let nested, k = index `Mask nested in
              let nested, _, exp, origin = read nested base pvar k in
              ignore (refined exp origin nested) ) ;
          let astate, k3 = index `Mask astate in
          let astate, _, exp, origin = read astate base pvar k3 in
          let astate, _ = refined exp origin astate in
          assert (Int.equal (procedures ()) (before_procedures + 2)) ;
          let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
          let astate = store (AbstractValue.mk_fresh ()) zero astate in
          assert (Int.equal (writes ()) before_writes) ;
          let astate = store (List.hd_exn cells) zero astate in
          assert (Int.equal (writes ()) (before_writes + 1)) ;
          ignore (store (List.hd_exn cells) zero astate) ;
          assert (Int.equal (writes ()) (before_writes + 1)) ) )


let unknown_refresh_counts () =
  let stats = Stats.get () in
  ( Stats.get_pulse_array_read_unknown_scans stats
  , Stats.get_pulse_array_read_unknown_writes_refreshed stats )


let%test_unit "Unknown counts attempted scans separately from changed symbolic contents" =
  with_test_context (fun () ->
      List.iter [false; true] ~f:(fun unknown ->
          let astate, base, pvar, cells = table [true; true] in
          let astate, k = index `Mask astate in
          let astate, _, exp, origin = read astate base pvar k in
          let astate, _ = refined exp origin astate in
          let astate = if unknown then Domain.set_array_read_roots Unknown astate else astate in
          let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
          let scans, refreshed = unknown_refresh_counts () in
          let astate = store (AbstractValue.mk_fresh ()) zero astate in
          let delta = if unknown then 1 else 0 in
          assert (Poly.equal (unknown_refresh_counts ()) (scans + delta, refreshed)) ;
          let astate = store (List.hd_exn cells) zero astate in
          assert (Poly.equal (unknown_refresh_counts ()) (scans + (2 * delta), refreshed + delta)) ;
          let astate, _, exp, origin = read astate base pvar k in
          let astate, current = refined exp origin astate in
          assert (
            not (Formula.is_known_nonzero astate.Domain.path_condition (ValueOrigin.value current)) ) ;
          ignore (store (List.hd_exn cells) zero astate) ;
          assert (Poly.equal (unknown_refresh_counts ()) (scans + (2 * delta), refreshed + delta)) ) )


let%test_unit "join fallback counts only joins requiring Unknown root tracking" =
  with_test_context (fun () ->
      List.iter [false; true] ~f:(fun unknown ->
          let make () =
            let astate, base, pvar, _ = table [true; true] in
            let astate, k = index `Mask astate in
            let astate, _, exp, origin = read astate base pvar k in
            fst (refined exp origin astate)
          in
          let left = make () and right = make () in
          let left = if unknown then Domain.set_array_read_roots Unknown left else left in
          let before = Stats.get_pulse_array_read_unknown_join_roots (Stats.get ()) in
          let joined, _ =
            PulseJoin.join (left, PulsePathContext.initial) (right, PulsePathContext.initial)
          in
          assert (
            Int.equal
              (Stats.get_pulse_array_read_unknown_join_roots (Stats.get ()))
              (before + if unknown then 1 else 0) ) ;
          match joined.Domain.array_read_roots with
          | Unknown ->
              assert unknown
          | Known _ ->
              assert (not unknown) ) )


let%test_unit "Unknown metrics reset with stats and analysis scopes keep accumulated scan counts" =
  with_test_context (fun () ->
      Stats.reset () ;
      assert (Poly.equal (unknown_refresh_counts ()) (0, 0)) ;
      assert (Int.equal (Stats.get_pulse_array_read_unknown_call_roots (Stats.get ())) 0) ;
      assert (Int.equal (Stats.get_pulse_array_read_unknown_join_roots (Stats.get ())) 0) ;
      let scan () =
        let astate, _, _, _ = table [true; true] in
        let astate = Domain.set_array_read_roots Unknown astate in
        let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
        ignore (store (AbstractValue.mk_fresh ()) zero astate)
      in
      Read.with_proof_stats (fun () ->
          scan () ;
          Read.with_proof_stats scan ;
          assert (Poly.equal (unknown_refresh_counts ()) (2, 0)) ) ;
      assert (Poly.equal (unknown_refresh_counts ()) (2, 0)) ;
      (* Check generic reset/copy for metrics whose actual call-path wiring is checked separately. *)
      Stats.incr_pulse_array_read_unknown_call_roots () ;
      Stats.incr_pulse_array_read_unknown_join_roots () ;
      Stats.reset () ;
      assert (Poly.equal (unknown_refresh_counts ()) (0, 0)) ;
      assert (Int.equal (Stats.get_pulse_array_read_unknown_call_roots (Stats.get ())) 0) ;
      assert (Int.equal (Stats.get_pulse_array_read_unknown_join_roots (Stats.get ())) 0) )
