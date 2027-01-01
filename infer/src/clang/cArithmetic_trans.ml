(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging

let div_of_operand_types t1 t2 : Binop.t =
  (* integer division semantics iff both operands are integers *)
  if Typ.is_int t1 && Typ.is_int t2 then DivI else DivF


let compound_assignment_binary_operation_instruction boi_kind (e1, t1) typ (e2, t2) loc =
  let instrs =
    let bop =
      match boi_kind with
      | `AddAssign ->
          if Typ.is_pointer t1 then Binop.PlusPI else Binop.PlusA (Typ.get_ikind_opt typ)
      | `SubAssign ->
          if Typ.is_pointer t1 then Binop.MinusPI else Binop.MinusA (Typ.get_ikind_opt typ)
      | `MulAssign ->
          Binop.Mult (Typ.get_ikind_opt typ)
      | `DivAssign ->
          div_of_operand_types t1 t2
      | `ShlAssign ->
          Binop.Shiftlt
      | `ShrAssign ->
          Binop.Shiftrt
      | `RemAssign ->
          Binop.Mod
      | `AndAssign ->
          Binop.BAnd
      | `OrAssign ->
          Binop.BOr
      | `XorAssign ->
          Binop.BXor
    in
    let id = Ident.create_fresh Ident.knormal in
    [Sil.Load {id; e= e1; typ; loc}; Sil.Store {e1; typ; e2= Exp.BinOp (bop, Exp.Var id, e2); loc}]
  in
  (e1, instrs)


(** The pointer operand [exp] of type [typ] of an addition, with [typ] kept as a cast when [exp] is
    the address of a struct member declared as an array of [typ]'s pointee. Conversions between
    pointer types are not translated, so this is the only way to tell an element step [a + k] on the
    array [a] from a step in bytes after a cast to [char *], or in whole arrays as in [&a + k],
    which otherwise give the same expression. *)
let element_step_operand tenv ((exp : Exp.t), (typ : Typ.t)) =
  match (exp, typ.desc) with
  | Lfield (_, field, struct_typ), Tptr (pointee, _) -> (
    match Struct.fld_typ_opt ~lookup:(Tenv.lookup tenv) field struct_typ with
    | Some {desc= Tarray {elt}} when Typ.equal_ignore_quals elt pointee ->
        Exp.Cast (typ, exp)
    | _ ->
        exp )
  | _ ->
      exp


(** Returns a pair ([binary_expression], instructions). "binary_expression" is returned when we are
    calculating an expression "instructions" is not empty when the binary operator is actually a
    statement like an assignment. *)
let binary_operation_instruction tenv source_range boi ((e1, t1) as e1_with_typ) typ
    ((e2, t2) as e2_with_typ) loc =
  let binop_exp ?(change_order = false) op =
    if change_order then Exp.BinOp (op, e2, e1) else Exp.BinOp (op, e1, e2)
  in
  match boi.Clang_ast_t.boi_kind with
  | `PtrMemD | `PtrMemI ->
      CFrontend_errors.incorrect_assumption __POS__ source_range
        "Pointer-to-member operator '%a' should have been translated in CTrans"
        (Pp.of_string ~f:Clang_ast_j.string_of_binary_operator_info)
        boi
  | `Add ->
      if Typ.is_pointer t1 then
        (Exp.BinOp (Binop.PlusPI, element_step_operand tenv e1_with_typ, e2), [])
      else if Typ.is_pointer t2 then
        (Exp.BinOp (Binop.PlusPI, element_step_operand tenv e2_with_typ, e1), [])
      else (binop_exp (Binop.PlusA (Typ.get_ikind_opt typ)), [])
  | `Mul ->
      (binop_exp (Binop.Mult (Typ.get_ikind_opt typ)), [])
  | `Div ->
      (binop_exp (div_of_operand_types t1 t2), [])
  | `Rem ->
      (binop_exp Binop.Mod, [])
  | `Sub ->
      if Typ.is_pointer t1 then
        if Typ.is_pointer t2 then (binop_exp Binop.MinusPP, []) else (binop_exp Binop.MinusPI, [])
      else (binop_exp (Binop.MinusA (Typ.get_ikind_opt typ)), [])
  | `Shl ->
      (binop_exp Binop.Shiftlt, [])
  | `Shr ->
      (binop_exp Binop.Shiftrt, [])
  | `Or ->
      (binop_exp Binop.BOr, [])
  | `And ->
      (binop_exp Binop.BAnd, [])
  | `Xor ->
      (binop_exp Binop.BXor, [])
  | `LT ->
      (binop_exp Binop.Lt, [])
  | `GT ->
      (binop_exp Binop.Gt, [])
  | `LE ->
      (binop_exp Binop.Le, [])
  | `GE ->
      (binop_exp Binop.Ge, [])
  | `NE ->
      (binop_exp Binop.Ne, [])
  | `EQ ->
      (binop_exp Binop.Eq, [])
  | `LAnd ->
      (binop_exp Binop.LAnd, [])
  | `LOr ->
      (binop_exp Binop.LOr, [])
  | `Assign ->
      (e1, [Sil.Store {e1; typ; e2; loc}])
  | `Cmp ->
      (* The C++20 three-way comparison yields a comparison-category object, which is not
         modelled.  Give it a nondeterministic value of that type: the operands have already been
         translated, so their side effects are kept, and the enclosing method is translated
         instead of being dropped. *)
      (Exp.Var (Ident.create_fresh Ident.knormal), [])
  | `Comma ->
      (e2, []) (* C99 6.5.17-2 *)
  | ( `MulAssign
    | `DivAssign
    | `RemAssign
    | `AddAssign
    | `SubAssign
    | `ShlAssign
    | `ShrAssign
    | `AndAssign
    | `XorAssign
    | `OrAssign ) as boi_kind ->
      compound_assignment_binary_operation_instruction boi_kind e1_with_typ typ e2_with_typ loc


let unary_operation_instruction translation_unit_context uoi e typ loc =
  let un_exp op = Exp.UnOp (op, e, Some typ) in
  match uoi.Clang_ast_t.uoi_kind with
  | `PostInc ->
      let id = Ident.create_fresh Ident.knormal in
      let instr1 = Sil.Load {id; e; typ; loc} in
      let bop = if Typ.is_pointer typ then Binop.PlusPI else Binop.PlusA (Typ.get_ikind_opt typ) in
      let e_plus_1 = Exp.BinOp (bop, Exp.Var id, Exp.Const (Const.Cint IntLit.one)) in
      (Exp.Var id, [instr1; Sil.Store {e1= e; typ; e2= e_plus_1; loc}])
  | `PreInc ->
      let id = Ident.create_fresh Ident.knormal in
      let instr1 = Sil.Load {id; e; typ; loc} in
      let bop = if Typ.is_pointer typ then Binop.PlusPI else Binop.PlusA (Typ.get_ikind_opt typ) in
      let e_plus_1 = Exp.BinOp (bop, Exp.Var id, Exp.Const (Const.Cint IntLit.one)) in
      let exp =
        if CGeneral_utils.is_cpp_translation translation_unit_context then e else e_plus_1
      in
      (exp, [instr1; Sil.Store {e1= e; typ; e2= e_plus_1; loc}])
  | `PostDec ->
      let id = Ident.create_fresh Ident.knormal in
      let instr1 = Sil.Load {id; e; typ; loc} in
      let bop =
        if Typ.is_pointer typ then Binop.MinusPI else Binop.MinusA (Typ.get_ikind_opt typ)
      in
      let e_minus_1 = Exp.BinOp (bop, Exp.Var id, Exp.Const (Const.Cint IntLit.one)) in
      (Exp.Var id, [instr1; Sil.Store {e1= e; typ; e2= e_minus_1; loc}])
  | `PreDec ->
      let id = Ident.create_fresh Ident.knormal in
      let instr1 = Sil.Load {id; e; typ; loc} in
      let bop =
        if Typ.is_pointer typ then Binop.MinusPI else Binop.MinusA (Typ.get_ikind_opt typ)
      in
      let e_minus_1 = Exp.BinOp (bop, Exp.Var id, Exp.Const (Const.Cint IntLit.one)) in
      let exp =
        if CGeneral_utils.is_cpp_translation translation_unit_context then e else e_minus_1
      in
      (exp, [instr1; Sil.Store {e1= e; typ; e2= e_minus_1; loc}])
  | `Not ->
      (un_exp Unop.BNot, [])
  | `Minus ->
      (un_exp Unop.Neg, [])
  | `Plus ->
      (e, [])
  | `LNot ->
      (un_exp Unop.LNot, [])
  | `Deref ->
      (* Actual dereferencing is handled by implicit cast from rvalue to lvalue *)
      (e, [])
  | `AddrOf ->
      (e, [])
  | `Real | `Imag | `Extension | `Coawait ->
      let uok = Clang_ast_j.string_of_unary_operator_kind uoi.Clang_ast_t.uoi_kind in
      L.(debug Capture Medium)
        "@\n\
         WARNING: Missing translation for Unary Operator Kind %s. The construct has been ignored...@\n"
        uok ;
      (e, [])


let atomic_operation_instruction aei e1 e2 typ loc =
  let atomic_op mk_new ~fetch_first =
    let id = Ident.create_fresh Ident.knormal in
    let instr1 = Sil.Load {id; e= e1; typ; loc} in
    let store = Sil.Store {e1; typ; e2= mk_new (Exp.Var id); loc} in
    if fetch_first then Some (Exp.Var id, [instr1; store])
    else
      let fetch_id = Ident.create_fresh Ident.knormal in
      let fetch_instr = Sil.Load {id= fetch_id; e= e1; typ; loc} in
      Some (Exp.Var fetch_id, [instr1; store; fetch_instr])
  in
  let atomic_binop bop = atomic_op (fun old -> Exp.BinOp (bop, old, e2)) in
  let plus_or_minus ~pointer_arith ~plus =
    if pointer_arith && Typ.is_pointer typ then if plus then Binop.PlusPI else Binop.MinusPI
    else if plus then Binop.PlusA (Typ.get_ikind_opt typ)
    else Binop.MinusA (Typ.get_ikind_opt typ)
  in
  match aei.Clang_ast_t.aei_kind with
  (* GNU builtins do arithmetic operations even with pointers *)
  | `AO__atomic_fetch_add | `AO__scoped_atomic_fetch_add ->
      atomic_binop (plus_or_minus ~pointer_arith:false ~plus:true) ~fetch_first:true
  | `AO__c11_atomic_fetch_add | `AO__opencl_atomic_fetch_add | `AO__hip_atomic_fetch_add ->
      atomic_binop (plus_or_minus ~pointer_arith:true ~plus:true) ~fetch_first:true
  | `AO__atomic_add_fetch | `AO__scoped_atomic_add_fetch ->
      atomic_binop (plus_or_minus ~pointer_arith:false ~plus:true) ~fetch_first:false
  | `AO__atomic_fetch_sub | `AO__scoped_atomic_fetch_sub ->
      atomic_binop (plus_or_minus ~pointer_arith:false ~plus:false) ~fetch_first:true
  | `AO__c11_atomic_fetch_sub | `AO__opencl_atomic_fetch_sub | `AO__hip_atomic_fetch_sub ->
      atomic_binop (plus_or_minus ~pointer_arith:true ~plus:false) ~fetch_first:true
  | `AO__atomic_sub_fetch | `AO__scoped_atomic_sub_fetch ->
      atomic_binop (plus_or_minus ~pointer_arith:false ~plus:false) ~fetch_first:false
  | `AO__atomic_fetch_or
  | `AO__c11_atomic_fetch_or
  | `AO__opencl_atomic_fetch_or
  | `AO__hip_atomic_fetch_or
  | `AO__scoped_atomic_fetch_or ->
      atomic_binop Binop.BOr ~fetch_first:true
  | `AO__atomic_or_fetch | `AO__scoped_atomic_or_fetch ->
      atomic_binop Binop.BOr ~fetch_first:false
  | `AO__atomic_fetch_xor
  | `AO__c11_atomic_fetch_xor
  | `AO__opencl_atomic_fetch_xor
  | `AO__hip_atomic_fetch_xor
  | `AO__scoped_atomic_fetch_xor ->
      atomic_binop Binop.BXor ~fetch_first:true
  | `AO__atomic_xor_fetch | `AO__scoped_atomic_xor_fetch ->
      atomic_binop Binop.BXor ~fetch_first:false
  | `AO__atomic_fetch_and
  | `AO__c11_atomic_fetch_and
  | `AO__opencl_atomic_fetch_and
  | `AO__hip_atomic_fetch_and
  | `AO__scoped_atomic_fetch_and ->
      atomic_binop Binop.BAnd ~fetch_first:true
  | `AO__atomic_and_fetch | `AO__scoped_atomic_and_fetch ->
      atomic_binop Binop.BAnd ~fetch_first:false
  | `AO__c11_atomic_fetch_nand ->
      atomic_op
        (fun old -> Exp.UnOp (Unop.BNot, Exp.BinOp (Binop.BAnd, old, e2), Some typ))
        ~fetch_first:true
  | _ ->
      None


let bin_op_to_string boi =
  match boi.Clang_ast_t.boi_kind with
  | `PtrMemD ->
      "PtrMemD"
  | `PtrMemI ->
      "PtrMemI"
  | `Mul ->
      "Mul"
  | `Div ->
      "Div"
  | `Rem ->
      "Rem"
  | `Add ->
      "Add"
  | `Sub ->
      "Sub"
  | `Shl ->
      "Shl"
  | `Shr ->
      "Shr"
  | `LT ->
      "LT"
  | `GT ->
      "GT"
  | `LE ->
      "LE"
  | `GE ->
      "GE"
  | `EQ ->
      "EQ"
  | `NE ->
      "NE"
  | `And ->
      "And"
  | `Xor ->
      "Xor"
  | `Or ->
      "Or"
  | `LAnd ->
      "LAnd"
  | `LOr ->
      "LOr"
  | `Assign ->
      "Assign"
  | `MulAssign ->
      "MulAssign"
  | `DivAssign ->
      "DivAssign"
  | `RemAssign ->
      "RemAssing"
  | `AddAssign ->
      "AddAssign"
  | `SubAssign ->
      "SubAssign"
  | `ShlAssign ->
      "ShlAssign"
  | `ShrAssign ->
      "ShrAssign"
  | `AndAssign ->
      "AndAssign"
  | `XorAssign ->
      "XorAssign"
  | `OrAssign ->
      "OrAssign"
  | `Cmp ->
      "Cmp"
  | `Comma ->
      "Comma"


let sil_const_plus_one const =
  match const with
  | Exp.Const (Const.Cint n) ->
      Exp.Const (Const.Cint (IntLit.add n IntLit.one))
  | _ ->
      Exp.BinOp (Binop.PlusA None, const, Exp.Const (Const.Cint IntLit.one))
