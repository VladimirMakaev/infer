(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PolyVariantEqual

(** Translates instructions: (statements and expressions) from the ast into sil *)

open CTrans_utils
open CTrans_utils.Nodes
module L = Logging

(** Above this many explicit initializers, an array initializer list is translated as a single
    initialization of the whole array instead of one store per element. Translating an element costs
    about 1.3 KiB of memory and 15 µs, so a unit that embeds a binary blob as a [0x..,] list, which
    generators emit at hundreds of thousands to tens of millions of elements, needs tens of GiB to
    produce a procedure no analysis can use. The limit is well above any hand written table, so
    those keep their exact element values. Keep the threshold in sync with
    [ASTExporter.isWholeArrayInitialization]. *)
let max_unrolled_init_list_elements = 10_000

(** Whether an initializer list element is a literal, possibly behind implicit casts, which is what
    a generated data blob is made of. Dropping the elements of an over-long list has to be sound:
    anything else, a call for instance, could have a side effect that still has to happen, so a list
    holding one is translated element by element however long it is. *)
let rec is_literal_init_element (stmt : Clang_ast_t.stmt) =
  match stmt with
  | `IntegerLiteral _
  | `FloatingLiteral _
  | `CharacterLiteral _
  | `StringLiteral _
  | `FixedPointLiteral _
  | `CXXBoolLiteralExpr _
  | `CXXNullPtrLiteralExpr _ ->
      true
  | `ImplicitCastExpr (_, [sub], _, _, _) | `ConstantExpr (_, [sub], _, _) ->
      is_literal_init_element sub
  | _ ->
      false


module CTrans_funct (F : CModule_type.CFrontend) : CModule_type.CTranslation = struct
  (** Returns the procname and whether is instance, according to the selector information and
      according to the method signature with the following priority: 1. method is a predefined model
      2. method is found by clang's resolution 3. Method is found by our resolution *)
  let get_callee_objc_method context obj_c_message_expr_info callee_ms_opt act_params =
    let open CContext in
    let selector, mc_type = CMethod_trans.get_objc_method_data obj_c_message_expr_info in
    let is_instance = not (CMethod_trans.equal_method_call_type mc_type MCStatic) in
    let objc_method_kind = Procname.ObjC_Cpp.objc_method_kind_of_bool is_instance in
    let method_kind =
      if is_instance then ClangMethodKind.OBJC_INSTANCE else ClangMethodKind.OBJC_CLASS
    in
    let proc_name =
      match CMethod_trans.get_method_name_from_clang callee_ms_opt with
      | Some name ->
          name
      | None ->
          (* fall back to our method resolution if clang's fails *)
          let class_name =
            CMethod_trans.get_class_name_method_call_from_receiver_kind context
              obj_c_message_expr_info act_params
          in
          let parameters = List.map act_params ~f:(fun (_, typ) -> Procname.Parameter.of_typ typ) in
          CType_decl.CProcname.NoAstDecl.objc_method_of_string_kind class_name selector
            objc_method_kind parameters
    in
    let predefined_ms_opt =
      match proc_name with
      | Procname.ObjC_Cpp objc_cpp ->
          let class_name = Procname.ObjC_Cpp.get_class_type_name objc_cpp in
          CTrans_models.get_predefined_model_method_signature class_name selector
            CType_decl.CProcname.NoAstDecl.objc_method_of_string_kind
      | _ ->
          None
    in
    match (predefined_ms_opt, callee_ms_opt) with
    | Some ms, _ ->
        ignore
          (CMethod_trans.create_local_procdesc context.translation_unit_context context.cfg
             context.tenv ms [] [] ) ;
        (ms.CMethodSignature.name, CMethod_trans.MCNoVirtual)
    | None, Some ms ->
        ignore
          (CMethod_trans.create_local_procdesc context.translation_unit_context context.cfg
             context.tenv ms [] [] ) ;
        if CMethodSignature.is_getter ms || CMethodSignature.is_setter ms then
          (proc_name, CMethod_trans.MCNoVirtual)
        else (proc_name, mc_type)
    | _ ->
        CMethod_trans.create_external_procdesc context.translation_unit_context context.cfg
          proc_name method_kind None ;
        (proc_name, mc_type)


  let rec is_block_expr s =
    match s with
    | `BlockExpr _ ->
        true
    (* the block can be wrapped in ExprWithCleanups  or ImplicitCastExpr*)
    | `ImplicitCastExpr (_, [s'], _, _, _) | `ExprWithCleanups (_, [s'], _, _) ->
        is_block_expr s'
    | _ ->
        false


  let objc_exp_of_type_block fun_exp_stmt =
    match fun_exp_stmt with
    | `ImplicitCastExpr (_, _, ei, _, _) | `PseudoObjectExpr (_, _, ei) ->
        CType.is_block_type ei.Clang_ast_t.ei_qual_type
    | _ ->
        false


  let collect_returns trans_result_list = List.map ~f:(fun {return} -> return) trans_result_list

  (* If e is a block and the calling node has the priority then we need to release the priority to
     allow creation of nodes inside the block.  At the end of block translation, we need to get the
     proirity back.  the parameter f will be called with function instruction *)
  let exec_with_block_priority_exception f trans_state e stmt_info =
    if is_block_expr e && PriorityNode.own_priority_node trans_state.priority stmt_info then (
      L.(debug Capture Verbose) "Translating block expression by freeing the priority" ;
      f {trans_state with priority= Free} e )
    else f trans_state e


  (** give the instructions left pending by [res_trans] a node of their own *)
  let node_creation_to_parent node_name trans_state stmt_info res_trans =
    if not (List.is_empty res_trans.control.instrs) then
      let stmt_info' = {stmt_info with Clang_ast_t.si_pointer= CAst_utils.get_fresh_pointer ()} in
      let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info' in
      let sil_loc =
        CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
          stmt_info'
      in
      PriorityNode.compute_result_to_parent trans_state_pri sil_loc node_name stmt_info' res_trans
    else res_trans


  let exec_with_node_creation node_name ~f trans_state stmt =
    let res_trans = f trans_state stmt in
    let stmt_info, _ = Clang_ast_proj.get_stmt_tuple stmt in
    node_creation_to_parent node_name trans_state stmt_info res_trans


  (* This is the standard way of dealing with self:Class or a call [a class]. We translate it as
     sizeof(<type pf a>) The only time when we want to translate those expressions differently is
     when they are the first argument of method calls. In that case they are not translated as
     expressions, but we take the type and create a static method call from it. This is done in
     objcMessageExpr_trans. *)
  let sizeof_expr_class class_name =
    let typ = Typ.mk (Tstruct class_name) in
    ( Exp.Sizeof {typ; nbytes= None; dynamic_length= None; subtype= Subtype.exact; nullable= false}
    , Typ.mk (Tint IULong) )


  let add_reference_if_glvalue (typ : Typ.t) expr_info =
    (* glvalue definition per C++11:
       http://en.cppreference.com/w/cpp/language/value_category *)
    let is_xvalue =
      match expr_info.Clang_ast_t.ei_value_kind with `XValue -> true | `LValue | `RValue -> false
    in
    let is_lvalue =
      match expr_info.Clang_ast_t.ei_value_kind with `LValue -> true | `RValue | `XValue -> false
    in
    match (is_xvalue || is_lvalue, typ.desc) with
    | true, Tptr (_, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
        (* reference of reference is not allowed in C++ - it's most likely frontend *)
        (* trying to add same reference to same type twice*)
        (* this is hacky and should be fixed (t9838691) *)
        typ
    | true, _ ->
        if is_lvalue then
          let quals = Typ.mk_type_quals ~is_reference:true () in
          Typ.mk ~quals (Tptr (typ, Pk_lvalue_reference))
        else Typ.mk (Tptr (typ, Pk_lvalue_reference))
    | _ ->
        typ


  (** If the braces of an [InitListExpr] have no meaning (clang's [InitListExpr::isTransparent]),
      return its only element: for a glvalue list, e.g. [T& r{x}], and for a record list whose
      element is a prvalue of the same type, e.g. [T x{f()}], where since C++17 [f()] initializes
      [x] itself, not its first field. A same-type glvalue element still initializes a field, e.g.
      in [struct T { T& r; }; T x{.r = y};]. Non-record same-type lists, which clang also calls
      transparent (e.g. [int x{y}], [char s[4]{"abc"}]), are left to [initListExpr_trans_aux]. *)
  let get_transparent_init_list_elem tenv list_expr_info stmts =
    let is_glvalue {Clang_ast_t.ei_value_kind} =
      match ei_value_kind with `LValue | `XValue -> true | `RValue -> false
    in
    let record_name {Clang_ast_t.ei_qual_type} =
      Typ.name (CType_decl.qual_type_to_sil_type tenv ei_qual_type)
    in
    let is_same_record_prvalue elem_expr_info =
      (not (is_glvalue elem_expr_info))
      &&
      match (record_name list_expr_info, record_name elem_expr_info) with
      | Some list_name, Some elem_name ->
          Typ.Name.equal list_name elem_name
      | _ ->
          false
    in
    match stmts with
    | [stmt] -> (
      match Clang_ast_proj.get_expr_tuple stmt with
      | Some (_, _, elem_expr_info)
        when is_glvalue list_expr_info || is_same_record_prvalue elem_expr_info ->
          Some stmt
      | _ ->
          None )
    | _ ->
        None


  let rec strip_parens : Clang_ast_t.stmt -> Clang_ast_t.stmt = function
    | `ParenExpr (_, [stmt], _) ->
        strip_parens stmt
    | stmt ->
        stmt


  (** whether translating [stmt], a prvalue of a C struct or union type, writes its value into the
      destination it is given: a call writes its result there, and a conditional does on each
      branch, by such a call or by copying the object an lvalue designates. A compound literal that
      is the direct operand of the cast is not such an lvalue: [cast_exprs_trans] builds it in the
      destination, where a discarded operand in one of its initializers can write too. *)
  let rec writes_struct_value_into_destination stmt =
    match strip_parens stmt with
    | `CallExpr _ | `ObjCMessageExpr _ | `PseudoObjectExpr _ ->
        true
    | `ConditionalOperator (_, [_; then_branch; else_branch], _) ->
        let writes_branch = function
          | `ImplicitCastExpr (_, [`CompoundLiteralExpr _], _, _, _) ->
              false
          | `ImplicitCastExpr (_, [_], _, {Clang_ast_t.cei_cast_kind= `LValueToRValue}, _) ->
              true
          | branch ->
              writes_struct_value_into_destination branch
        in
        writes_branch then_branch && writes_branch else_branch
    | _ ->
        false


  (** the object and the pointer to member of [obj.*pm] or [ptr->*pm], possibly in parentheses *)
  let ptr_to_member_operands stmt =
    match strip_parens stmt with
    | `BinaryOperator (_, [obj; member_ptr], _, {Clang_ast_t.boi_kind= `PtrMemD | `PtrMemI}) ->
        Some (obj, member_ptr)
    | _ ->
        None


  (** Execute translation and then possibly adjust the type of the result of translation: In C++,
      when expression returns reference to type T, it will be lvalue to T, not T&, but infer needs
      it to be T& *)
  let exec_with_glvalue_as_reference f trans_state stmt =
    let expr_info =
      match Clang_ast_proj.get_expr_tuple stmt with
      | Some (_, _, ei) ->
          ei
      | None ->
          let stmt_info, _ = Clang_ast_proj.get_stmt_tuple stmt in
          CFrontend_errors.incorrect_assumption __POS__ stmt_info.Clang_ast_t.si_source_range
            "Clang_ast_proj.get_expr_tuple stmt returns None, stmt is %a"
            (Pp.of_string ~f:Clang_ast_j.string_of_stmt)
            stmt
    in
    let res_trans = f trans_state stmt in
    let return =
      let exp, typ = res_trans.return in
      (exp, add_reference_if_glvalue typ expr_info)
    in
    {res_trans with return}


  (** Execute translation of e forcing to release priority (if it's not free) and then setting it
      back. This is used in conditional operators where we need to force the priority to be free for
      the computation of the expressions*)
  let exec_with_priority_exception trans_state e f =
    if PriorityNode.is_priority_free trans_state then f trans_state e
    else f {trans_state with priority= Free} e


  (* Translation will reset Ident counter, save it's state and restore it afterwards *)
  let keep_ident_counter ~f =
    let ident_state = Ident.NameGenerator.get_current () in
    f () ;
    Ident.NameGenerator.set_current ident_state


  let call_translation ?(is_cpp_lambda_expr = false) context decl =
    let open CContext in
    keep_ident_counter ~f:(fun () ->
        let decl_context = if is_cpp_lambda_expr then `CppLambdaExprTranslation else `Translation in
        F.translate_one_declaration context.translation_unit_context context.tenv context.cfg
          decl_context decl )


  let global_var_decl_translation context decl_ref =
    let open CContext in
    keep_ident_counter ~f:(fun () ->
        CAst_utils.get_decl_opt_with_decl_ref decl_ref
        |> Option.iter ~f:(fun decl ->
            F.translate_one_declaration context.translation_unit_context context.tenv context.cfg
              `Translation decl ) )


  let create_var_exp_tmp_var trans_state expr_info ~clang_pointer ~var_name =
    let context = trans_state.context in
    let procdesc = context.CContext.procdesc in
    let pvar, typ =
      CVar_decl.mk_temp_sil_var_for_expr context ~name:var_name ~clang_pointer expr_info
    in
    let var_data = ProcAttributes.default_var_data pvar typ in
    Procdesc.append_locals procdesc [var_data] ;
    (Exp.Lvar pvar, typ)


  let get_forwarded_params trans_state sil_loc =
    (* forward all parameters of constructor except this *)
    let context = trans_state.context in
    let pdesc = context.procdesc in
    let attr = Procdesc.get_attributes pdesc in
    let procname = Procdesc.get_proc_name pdesc in
    attr.formals (* remove this, which should always be the first formal parameter *) |> List.tl_exn
    |> List.fold_right ~init:([], [])
         ~f:(fun (formal, typ, _) (forwarded_params, forwarded_init_exps) ->
           let pvar = Pvar.mk formal procname in
           let id = Ident.create_fresh Ident.knormal in
           ( (Exp.Var id, typ) :: forwarded_params
           , Sil.Load {id; e= Exp.Lvar pvar; typ; loc= sil_loc} :: forwarded_init_exps ) )


  let create_call_instr ?(callee_typ = Typ.mk (Typ.Tfun None)) trans_state (return_type : Typ.t)
      function_sil params_sil sil_loc call_flags ~is_inherited_ctor =
    let ret_id_typ = (Ident.create_fresh Ident.knormal, return_type) in
    let call_flags =
      { call_flags with
        CallFlags.cf_is_objc_getter_setter= trans_state.is_objc_getter_setter_call
      ; cf_constant_evaluated= trans_state.is_constant_evaluated }
    in
    let ret_id', params, initd_exps, ret_exps, call_flags =
      (* Assumption: should_add_return_param will return true only for struct types *)
      if CType_decl.should_add_return_param return_type then
        let param_type = Typ.mk (Typ.Tptr (return_type, Typ.Pk_pointer)) in
        let var_exp =
          match trans_state.var_exp_typ with
          | Some (exp, _) ->
              exp
          | _ ->
              let procdesc = trans_state.context.CContext.procdesc in
              let pvar = CVar_decl.mk_temp_sil_var procdesc ~name:"__temp_return_" in
              let var_data = ProcAttributes.default_var_data pvar return_type in
              Procdesc.append_locals procdesc [var_data] ;
              Exp.Lvar pvar
        in
        (* It is very confusing - same expression has two different types in two contexts:*)
        (* 1. if passed as parameter it's RETURN_TYPE* since we are passing it as rvalue *)
        (* 2. for return expression it's RETURN_TYPE since backend allows to treat it as lvalue*)
        (*    of RETURN_TYPE *)
        (* Implications: *)
        (* Fields: field_deref_trans relies on it - if exp has RETURN_TYPE then *)
        (*         it means that it's not lvalue in clang's AST (it'd be reference otherwise) *)
        (* Methods: method_deref_trans actually wants a pointer to the object, which is*)
        (*          equivalent of value of ret_param. Since ret_exp has type RETURN_TYPE,*)
        (*          we optionally add pointer there to avoid backend confusion. *)
        (*          It works either way *)
        (* Passing by value: may cause problems - there needs to be extra Sil.Load, but*)
        (*                   doing so would create problems with methods. Passing structs by*)
        (*                   value doesn't work good anyway. This may need to be revisited later*)
        let ret_param = (var_exp, param_type) in
        let ret_exp = (var_exp, return_type) in
        ( mk_fresh_void_id_typ ()
        , params_sil @ [ret_param]
        , [var_exp]
        , ret_exp
        , {call_flags with CallFlags.cf_assign_last_arg= true} )
      else
        ( ret_id_typ
        , params_sil
        , []
        , (let i, t = ret_id_typ in
           (Exp.Var i, t) )
        , call_flags )
    in
    let forwarded_params, forwarded_init_instrs =
      if is_inherited_ctor then get_forwarded_params trans_state sil_loc else ([], [])
    in
    let call_instr =
      match function_sil with
      | Exp.Var _ ->
          let closure_param = (function_sil, callee_typ) in
          let builtin =
            if call_flags.CallFlags.cf_is_objc_block then BuiltinDecl.__call_objc_block
            else BuiltinDecl.__call_c_function_ptr
          in
          Sil.Call
            ( ret_id'
            , Exp.Const (Const.Cfun builtin)
            , closure_param :: (params @ forwarded_params)
            , sil_loc
            , call_flags )
      | _ ->
          Sil.Call (ret_id', function_sil, params @ forwarded_params, sil_loc, call_flags)
    in
    mk_trans_result ret_exps
      {empty_control with instrs= forwarded_init_instrs @ [call_instr]; initd_exps}


  (** Given a captured var, return the instruction to assign it to a temp *)
  let assign_captured_var loc ({CapturedVar.pvar; typ; capture_mode} as captured) =
    match (capture_mode : CapturedVar.capture_mode) with
    | ByReference ->
        ((Exp.Lvar pvar, captured), None)
    | ByValue ->
        let id = Ident.create_fresh Ident.knormal in
        let instr = Sil.Load {id; e= Exp.Lvar pvar; typ; loc} in
        ((Exp.Var id, captured), Some instr)


  let closure_trans closure_pname captured_vars context stmt_info expr_info =
    let open CContext in
    let loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let qual_type = expr_info.Clang_ast_t.ei_qual_type in
    let typ = CType_decl.qual_type_to_sil_type context.tenv qual_type in
    let ids_instrs = List.map ~f:(assign_captured_var loc) captured_vars in
    let captured_vars, instrs = List.unzip ids_instrs in
    let instrs = List.filter_opt instrs in
    let closure = Exp.Closure {name= closure_pname; captured_vars} in
    mk_trans_result (closure, typ) {empty_control with instrs}


  let stringLiteral_trans trans_state expr_info str =
    let typ = CType_decl.get_type_from_expr_info expr_info trans_state.context.CContext.tenv in
    let exp = Exp.Const (Const.Cstr str) in
    mk_trans_result (exp, typ) empty_control


  (** FROM CLANG DOCS: "Implements the GNU __null extension, which is a name for a null pointer
      constant that has integral type (e.g., int or long) and is the same size and alignment as a
      pointer. The __null extension is typically only used by system headers, which define NULL as
      __null in C++ rather than using 0 (which is an integer that may not match the size of a
      pointer)". So we implement it as the constant zero *)
  let gNUNullExpr_trans trans_state expr_info =
    let typ = CType_decl.get_type_from_expr_info expr_info trans_state.context.CContext.tenv in
    let exp = Exp.Const (Const.Cint IntLit.zero) in
    mk_trans_result (exp, typ) empty_control


  let nullPtrExpr_trans trans_state expr_info =
    let typ = CType_decl.get_type_from_expr_info expr_info trans_state.context.CContext.tenv in
    mk_trans_result (Exp.null, typ) empty_control


  let objCSelectorExpr_trans trans_state expr_info selector =
    stringLiteral_trans trans_state expr_info selector


  let objCEncodeExpr_trans trans_state expr_info objc_encode_expr_info =
    let type_raw = objc_encode_expr_info.Clang_ast_t.oeei_raw in
    stringLiteral_trans trans_state expr_info type_raw


  let objCProtocolExpr_trans trans_state expr_info decl_ref =
    let name =
      match decl_ref.Clang_ast_t.dr_name with Some s -> s.Clang_ast_t.ni_name | _ -> ""
    in
    stringLiteral_trans trans_state expr_info name


  let characterLiteral_trans trans_state expr_info n =
    let typ = CType_decl.get_type_from_expr_info expr_info trans_state.context.CContext.tenv in
    let exp = Exp.Const (Const.Cint (IntLit.of_int n)) in
    mk_trans_result (exp, typ) empty_control


  let booleanValue_trans trans_state expr_info b =
    characterLiteral_trans trans_state expr_info (if b then 1 else 0)


  let floatingLiteral_trans trans_state expr_info float_string =
    let typ = CType_decl.get_type_from_expr_info expr_info trans_state.context.CContext.tenv in
    let exp = Exp.Const (Const.Cfloat (float_of_string float_string)) in
    mk_trans_result (exp, typ) empty_control


  (* Note currently we don't have support for different qual type like long, unsigned long, etc. *)
  and integerLiteral_trans trans_state expr_info integer_literal_info =
    let typ = CType_decl.get_type_from_expr_info expr_info trans_state.context.CContext.tenv in
    let exp =
      try
        let i = IntLit.of_string integer_literal_info.Clang_ast_t.ili_value in
        let exp = Exp.int i in
        exp
      with Failure _ ->
        (* Parse error: return a nondeterministic value *)
        let id = Ident.create_fresh Ident.knormal in
        Exp.Var id
    in
    mk_trans_result (exp, typ) empty_control


  let cxxScalarValueInitExpr_trans trans_state expr_info =
    let typ = CType_decl.get_type_from_expr_info expr_info trans_state.context.CContext.tenv in
    (* constant will be different depending on type *)
    let zero = Exp.zero_of_type typ |> Option.value ~default:Exp.zero in
    mk_trans_result (zero, typ) empty_control


  let no_op_trans succ_nodes =
    mk_trans_result (mk_fresh_void_exp_typ ()) {empty_control with root_nodes= succ_nodes}


  (** add the names of the local variables that [stmt] references to [vars] *)
  let rec add_referenced_local_vars context vars stmt =
    let vars =
      match (stmt : Clang_ast_t.stmt) with
      | `DeclRefExpr
          (_, _, _, {Clang_ast_t.drti_decl_ref= Some {Clang_ast_t.dr_kind= `Var; dr_decl_pointer}})
        -> (
        match CAst_utils.get_decl dr_decl_pointer with
        | Some (Clang_ast_t.VarDecl (_, _, _, {Clang_ast_t.vdi_is_global= false}) as var_decl) ->
            let procname = Procdesc.get_proc_name context.CContext.procdesc in
            Mangled.Set.add
              (Pvar.get_name (CVar_decl.sil_var_of_decl context var_decl procname))
              vars
        | _ ->
            vars )
      | _ ->
          vars
    in
    let _, children = Clang_ast_proj.get_stmt_tuple stmt in
    List.fold children ~init:vars ~f:(add_referenced_local_vars context)


  (** the local variables that [stmt] names, as program variables rather than as names only *)
  let rec add_named_local_pvars context pvars stmt =
    let pvars =
      match (stmt : Clang_ast_t.stmt) with
      | `DeclRefExpr
          (_, _, _, {Clang_ast_t.drti_decl_ref= Some {Clang_ast_t.dr_kind= `Var; dr_decl_pointer}})
        -> (
        match CAst_utils.get_decl dr_decl_pointer with
        | Some (Clang_ast_t.VarDecl (_, _, _, {Clang_ast_t.vdi_is_global= false}) as var_decl) ->
            let procname = Procdesc.get_proc_name context.CContext.procdesc in
            CVar_decl.sil_var_of_decl context var_decl procname :: pvars
        | _ ->
            pvars )
      | _ ->
          pvars
    in
    let _, children = Clang_ast_proj.get_stmt_tuple stmt in
    List.fold children ~init:pvars ~f:(add_named_local_pvars context)


  (** The operand of [sizeof] and of the [__alignof__] extension is unevaluated, so it is not
      translated and the variables it names get no instruction of their own. Record the mention as
      metadata at this program point: it tells liveness that the program refers to the variable
      here, without inventing a read of its value, which would hide genuine dead stores and would
      make the other checkers believe the memory is accessed. Only locals are recorded, as for the
      discarded branch of an [if constexpr]; a parameter named in an unevaluated operand is not. *)
  let unevaluated_mention_control trans_state stmt_info stmt_list =
    let context = trans_state.context in
    match
      List.fold stmt_list ~init:[] ~f:(add_named_local_pvars context)
      |> List.dedup_and_sort ~compare:Pvar.compare
    with
    | [] ->
        empty_control
    | pvars ->
        let loc =
          CLocation.location_of_stmt_info context.CContext.translation_unit_context.source_file
            stmt_info
        in
        {empty_control with instrs= [Sil.Metadata (UnevaluatedMention {pvars; loc})]}


  let unaryExprOrTypeTraitExpr_trans trans_state stmt_info stmt_list expr_info
      unary_expr_or_type_trait_expr_info =
    let tenv = trans_state.context.CContext.tenv in
    (* the type measured, as opposed to the type of the expression, [size_t] for [sizeof] *)
    let typ =
      CType_decl.qual_type_to_sil_type tenv
        unary_expr_or_type_trait_expr_info.Clang_ast_t.uttei_qual_type
    in
    let expr_typ = CType_decl.get_type_from_expr_info expr_info tenv in
    let control = unevaluated_mention_control trans_state stmt_info stmt_list in
    match unary_expr_or_type_trait_expr_info.Clang_ast_t.uttei_kind with
    | (`SizeOf | `SizeOfWithSize _) as size ->
        let nbytes = match size with `SizeOfWithSize nbytes -> Some nbytes | _ -> None in
        let sizeof_data =
          {Exp.typ; nbytes; dynamic_length= None; subtype= Subtype.exact; nullable= false}
        in
        mk_trans_result (Exp.Sizeof sizeof_data, expr_typ) control
    | `AlignOfWithAlign align | `PreferredAlignOfWithAlign align ->
        (* The alignment is a compile-time constant and the exporter folded it. Translating it as
           a constant rather than an unknown keeps arithmetic over it decidable: [RoundUp (n,
           alignof t)] is [((n + a - 1) / a) * a], and division by an unknown [a] cannot be
           folded, so a guard comparing the rounded value back to [n] stays satisfiable and its
           branch is explored even when [n] is zero. *)
        mk_trans_result (Exp.int (IntLit.of_int align), expr_typ) control
    | `AlignOf | `OpenMPRequiredSimdAlign | `PreferredAlignOf | `VecStep | `VectorElements ->
        (* no folded value: an incomplete, dependent or non-constant-size type, or a trait whose
           value the exporter does not compute *)
        let nondet = (Exp.Var (Ident.create_fresh Ident.knormal), expr_typ) in
        mk_trans_result nondet control


  let get_builtin_pname_opt trans_unit_ctx qual_name decl_opt =
    let get_annotate_attr_arg decl =
      let open Clang_ast_t in
      let decl_info = Clang_ast_proj.get_decl_tuple decl in
      let get_attr_opt = function `AnnotateAttr (_, annotation) -> Some annotation | _ -> None in
      List.find_map ~f:get_attr_opt decl_info.di_attributes
    in
    let name = QualifiedCppName.to_qual_string qual_name in
    let function_attr_opt = Option.bind decl_opt ~f:get_annotate_attr_arg in
    match function_attr_opt with
    | Some attr when CTrans_models.is_modeled_attribute attr ->
        Some (Procname.from_string_c_fun attr)
    | _ when CTrans_models.is_modeled_builtin name ->
        Some (Procname.from_string_c_fun (CFrontend_config.infer ^ name))
    | _
      when String.equal name CFrontend_config.malloc
           && CGeneral_utils.is_objc_extension trans_unit_ctx ->
        Some BuiltinDecl.malloc_no_fail
    | _ ->
        None


  let function_deref_trans trans_state decl_ref =
    let open CContext in
    let context = trans_state.context in
    let name_info, decl_ptr, qual_type = CAst_utils.get_info_from_decl_ref decl_ref in
    let decl_opt = CAst_utils.get_function_decl_with_body decl_ptr in
    Option.iter ~f:(call_translation context) decl_opt ;
    let qual_name = CAst_utils.get_qualified_name name_info in
    let typ = CType_decl.qual_type_to_sil_type context.tenv qual_type in
    let pname =
      match get_builtin_pname_opt context.translation_unit_context qual_name decl_opt with
      | Some builtin_pname ->
          builtin_pname
      | None ->
          let name = QualifiedCppName.to_qual_string qual_name in
          CMethod_trans.create_procdesc_with_pointer context decl_ptr None name
    in
    let callee_ms_opt = CMethod_trans.method_signature_of_pointer context.tenv decl_ptr in
    mk_trans_result
      (Exp.Const (Const.Cfun pname), typ)
      ?method_signature:callee_ms_opt empty_control


  let field_deref_trans trans_state ?(is_implicit_self = false) stmt_info pre_trans_result decl_ref
      ~is_constructor_init ~is_member_of_const =
    let open CContext in
    let context = trans_state.context in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let name_info, decl_ptr, qual_type = CAst_utils.get_info_from_decl_ref decl_ref in
    let field_string = name_info.Clang_ast_t.ni_name in
    L.debug Capture Verbose "Translating field '%s'@\n" field_string ;
    let field_typ = CType_decl.qual_type_to_sil_type context.tenv qual_type in
    (* If the object is const, field member will also be const *)
    let field_typ = if is_member_of_const then Typ.set_to_const field_typ else field_typ in
    let obj_sil, class_typ = pre_trans_result.return in
    let is_pointer_typ = Typ.is_pointer class_typ in
    let class_typ = match class_typ.Typ.desc with Typ.Tptr (t, _) -> t | _ -> class_typ in
    L.debug Capture Verbose "Type is  '%s' @\n" (Typ.to_string class_typ) ;
    let class_tname =
      match CAst_utils.get_decl decl_ptr with
      | Some (FieldDecl ({di_parent_pointer}, _, _, _))
      | Some (ObjCIvarDecl ({di_parent_pointer}, _, _, _, _)) -> (
        match CAst_utils.get_decl_opt di_parent_pointer with
        | Some decl ->
            CType_decl.get_record_typename ~tenv:context.tenv decl
        | _ ->
            assert false )
      | _ as decl ->
          (* FIXME(t21762295): we do not expect this to happen but it does *)
          CFrontend_errors.incorrect_assumption __POS__ stmt_info.Clang_ast_t.si_source_range
            "di_parent_pointer should be always set for fields/ivars, but got %a"
            (Pp.option (Pp.of_string ~f:Clang_ast_j.string_of_decl))
            decl
    in
    let field_name =
      let fieldname_no_weak_info = Fieldname.make class_tname field_string in
      if Typ.Name.is_objc_class class_tname then
        match Tenv.lookup trans_state.context.tenv class_tname with
        | Some {fields} ->
            let fieldname_opt =
              List.find_map
                ~f:(fun ({Struct.name} : Struct.field) ->
                  if String.equal (Fieldname.get_field_name name) field_string then Some name
                  else None )
                fields
            in
            Option.value ~default:fieldname_no_weak_info fieldname_opt
        | None ->
            fieldname_no_weak_info
      else fieldname_no_weak_info
    in
    let field_exp =
      Exp.Lfield ({exp= obj_sil; is_implicit= is_implicit_self}, field_name, class_typ)
    in
    (* In certain cases, there is be no LValueToRValue cast, but backend needs dereference*)
    (* there either way:*)
    (* 1. Class is not a pointer type - it means that it's rvalue struct most likely coming from*)
    (*    create_call_instr - more info there*)
    (* 2. Field has reference type - we need to add extra dereference in same fashion*)
    (*    it's done in var_deref_trans. The only exception is during field initialization in*)
    (*    constructor's initializer list (when reference itself is initialized) *)
    let should_add_deref =
      (not is_pointer_typ) || ((not is_constructor_init) && CType.is_reference_type qual_type)
    in
    let exp, deref_instrs =
      if should_add_deref then
        let id = Ident.create_fresh Ident.knormal in
        let deref_instr = Sil.Load {id; e= field_exp; typ= field_typ; loc= sil_loc} in
        (Exp.Var id, [deref_instr])
      else (field_exp, [])
    in
    let instrs = pre_trans_result.control.instrs @ deref_instrs in
    {pre_trans_result with control= {pre_trans_result.control with instrs}; return= (exp, field_typ)}


  type decl_ref_context = MemberOrIvar of trans_result | DeclRefExpr

  let method_deref_trans ?(is_inner_destructor = false) trans_state ~context:decl_ref_context
      decl_ref stmt_info decl_kind =
    let open CContext in
    let context = trans_state.context in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let name_info, decl_ptr, _ = CAst_utils.get_info_from_decl_ref decl_ref in
    let decl_opt = CAst_utils.get_function_decl_with_body decl_ptr in
    Option.iter ~f:(call_translation context) decl_opt ;
    let method_name = CAst_utils.get_unqualified_name name_info in
    L.debug Capture Verbose "!!!!! Dealing with method '%s'@\n" method_name ;
    let ms_opt = CMethod_trans.method_signature_of_pointer context.tenv decl_ptr in
    let is_instance_method =
      match ms_opt with
      | Some {CMethodSignature.method_kind= CPP_INSTANCE | OBJC_INSTANCE} ->
          true
      | Some {CMethodSignature.method_kind= CPP_CLASS | OBJC_CLASS | BLOCK | C_FUNCTION} ->
          false
      | None ->
          (* might happen for methods that are not exported yet (some templates) *)
          true
    in
    let this_exp_typ, this_instrs =
      if is_instance_method then
        match
          decl_ref_context
          (* the result exps of [context] may contain expr for 'this' parameter: if it comes from
             CXXMemberCallExpr it will be there if it comes from CXXOperatorCallExpr it won't be
             there and will be added later In case of CXXMemberCallExpr it's possible that type of
             'this' parameter won't have a pointer - if that happens add a pointer to type of the
             object *)
        with
        | MemberOrIvar {return= (exp, {Typ.desc= Tptr (typ, _)}) as return}
        (* We need to add a dereference before a method call to find null dereferences when
           calling a method with null *)
          when decl_kind <> `CXXConstructor ->
            let no_id = Ident.create_none () in
            let extra_instrs = [Sil.Load {id= no_id; e= exp; typ; loc= sil_loc}] in
            (return, extra_instrs)
        | MemberOrIvar {return= (_, {Typ.desc= Tptr _}) as return} ->
            (return, [])
        | MemberOrIvar {return= exp, typ} ->
            ((exp, Typ.mk (Tptr (typ, Typ.Pk_lvalue_reference))), [])
        | DeclRefExpr ->
            (mk_fresh_void_exp_typ (), [])
      else (* don't add 'this' expression for static methods. *)
        (mk_fresh_void_exp_typ (), [])
    in
    (* unlike field access, for method calls there is no need to expand class type use qualified
       method name for builtin matching, but use unqualified name elsewhere *)
    let qual_method_name = CAst_utils.get_qualified_name name_info in
    let pname =
      match get_builtin_pname_opt context.translation_unit_context qual_method_name decl_opt with
      | Some builtin_pname ->
          builtin_pname
      | None ->
          let class_typename =
            Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:false
              (CAst_utils.get_class_name_from_member name_info)
          in
          if is_inner_destructor then
            match ms_opt with
            | Some ms ->
                let procname = ms.CMethodSignature.name in
                let new_method_name =
                  Config.clang_inner_destructor_prefix ^ Procname.get_method procname
                in
                let ms' =
                  {ms with name= Procname.objc_cpp_replace_method_name procname new_method_name}
                in
                ignore
                  (CMethod_trans.create_local_procdesc context.translation_unit_context context.cfg
                     context.tenv ms' [] [] ) ;
                ms'.CMethodSignature.name
            | None ->
                CMethod_trans.create_procdesc_with_pointer context decl_ptr (Some class_typename)
                  method_name
          else
            CMethod_trans.create_procdesc_with_pointer context decl_ptr (Some class_typename)
              method_name
    in
    let is_cpp_call_virtual =
      match ms_opt with Some {CMethodSignature.is_cpp_virtual} -> is_cpp_virtual | None -> false
    in
    let context_control_with_this =
      match decl_ref_context with
      | MemberOrIvar pre_trans_result ->
          {pre_trans_result.control with instrs= pre_trans_result.control.instrs @ this_instrs}
      | DeclRefExpr ->
          {empty_control with instrs= this_instrs}
    in
    mk_trans_result ~is_cpp_call_virtual ~method_name:pname ?method_signature:ms_opt this_exp_typ
      context_control_with_this


  let get_destructor_decl_ref class_type_ptr =
    let open IOption.Let_syntax in
    let* decl_ref =
      match CAst_utils.get_decl_from_typ_ptr class_type_ptr with
      | Some (CXXRecordDecl (_, _, _, _, _, _, _, cxx_record_info))
      | Some (ClassTemplateSpecializationDecl (_, _, _, _, _, _, _, cxx_record_info, _, _, _)) ->
          cxx_record_info.xrdi_destructor
      | _ ->
          None
    in
    match CAst_utils.get_decl decl_ref.Clang_ast_t.dr_decl_pointer with
    | Some (CXXDestructorDecl ({di_is_implicit= true}, _, _, {fdi_body= None}, _)) ->
        (* trivial destructor (i.e. the destructor isn't user-defined and is a no-op as none of the
           fields of the object need to be destructed, e.g. the object is POD): pretend there is no
           destructor at all as we won't get a chance to translate it due to its empty body (which
           makes it "undefined" according to the frontend's logic for such things) and doing nothing
           at all is equivalent anyway. Note that returning [Some _] here would cause "unknown
           calls" at the call site.

           Note: Implicit trivial constructors *do* get an empty body in the AST, except default
           constructors used only for value-initialization (see [cxxConstructExpr_trans]). *)
        None
    | Some (CXXDestructorDecl _) ->
        Some decl_ref
    | _ ->
        None


  let destructor_deref_trans trans_state pvar_trans_result destructor_decl_ref si
      ~is_inner_destructor =
    method_deref_trans ~is_inner_destructor trans_state ~context:(MemberOrIvar pvar_trans_result)
      destructor_decl_ref si `CXXDestructor


  let get_this_pvar_typ stmt_info ?class_qual_type ({CContext.tenv; procdesc} as context) =
    let class_qual_type =
      match class_qual_type with
      | Some class_qual_type ->
          class_qual_type
      | None ->
          let class_ptr =
            CContext.get_curr_class_decl_ptr stmt_info (CContext.get_curr_class context)
          in
          Ast_expressions.create_pointer_qual_type (CAst_utils.qual_type_of_decl_ptr class_ptr)
    in
    let procname = Procdesc.get_proc_name procdesc in
    let name = CFrontend_config.this in
    let pvar = Pvar.mk (Mangled.from_string name) procname in
    (pvar, CType_decl.qual_type_to_sil_type tenv class_qual_type)


  let get_arrayWithObjects_count_infos method_pointer =
    Option.bind (CAst_utils.get_decl_opt method_pointer) ~f:(function
      | Clang_ast_t.ObjCMethodDecl
          (decl_info, {ni_name}, {omdi_parameters= ParmVarDecl (_, _, objects_qual_typ, _) :: _})
        when String.equal ni_name CFrontend_config.arrayWithObjects_count ->
          Some (decl_info, objects_qual_typ)
      | _ ->
          None )


  let get_dictionaryWithObjects_forKeys_count_infos method_pointer =
    Option.bind (CAst_utils.get_decl_opt method_pointer) ~f:(function
      | Clang_ast_t.ObjCMethodDecl
          (decl_info, {ni_name}, {omdi_parameters= ParmVarDecl (_, _, objects_qual_typ, _) :: _})
        when String.equal ni_name CFrontend_config.dictionaryWithObjects_forKeys_count ->
          Some (decl_info, objects_qual_typ)
      | _ ->
          None )


  let this_expr_trans stmt_info ?class_qual_type trans_state sil_loc =
    let this_pvar, this_typ = get_this_pvar_typ stmt_info ?class_qual_type trans_state.context in
    let return = (Exp.Lvar this_pvar, this_typ) in
    (* there is no cast operation in AST, but backend needs it *)
    dereference_value_from_result stmt_info.Clang_ast_t.si_source_range sil_loc
      (mk_trans_result return empty_control)


  (** get the [this] of the current procedure *)
  let compute_this_expr trans_state stmt_info =
    let context = trans_state.context in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let this_res_trans = this_expr_trans stmt_info trans_state sil_loc in
    let obj_sil, class_typ = this_res_trans.return in
    let this_qual_type = match class_typ.desc with Typ.Tptr (t, _) -> t | _ -> class_typ in
    (obj_sil, this_qual_type, this_res_trans)


  let cxxThisExpr_trans trans_state stmt_info expr_info =
    let sil_loc =
      CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
        stmt_info
    in
    this_expr_trans stmt_info trans_state sil_loc
      ~class_qual_type:expr_info.Clang_ast_t.ei_qual_type


  let add_block_as_arg_attributes trans_state_param callee_ms_opt i =
    match callee_ms_opt with
    | Some callee_ms when not trans_state_param.is_fst_arg_objc_instance_method_call ->
        let ms_param_type_i =
          let find_arg j _ = Int.equal i j in
          List.findi ~f:find_arg callee_ms.CMethodSignature.params
        in
        let block_as_arg_attributes =
          match ms_param_type_i with
          | Some (_, {is_no_escape_block_arg}) ->
              let procdesc = trans_state_param.context.CContext.procdesc in
              let procname = Procdesc.get_proc_name procdesc in
              Some
                { ProcAttributes.passed_to= callee_ms.CMethodSignature.name
                ; passed_as_noescape_block= is_no_escape_block_arg
                ; in_outer_block= Procname.is_objc_block procname }
          | None ->
              None
        in
        {trans_state_param with block_as_arg_attributes}
    | _ ->
        trans_state_param


  (** The copy and move assignment operators that clang defines, implicit or defaulted ones, copy
      array members of trivially copyable type with [__builtin_memcpy(&this->a, &other.a, n)] where
      [n] is the size of the array as an integer literal. Return the type of the array and the
      translated addresses of the destination and source arrays of such calls if the array is to be
      copied element by element. *)
  let array_member_memcpy_opt {CContext.procdesc; tenv} callee_pname_opt params_stmt
      result_trans_params =
    let rec strip_implicit_casts (stmt : Clang_ast_t.stmt) =
      match stmt with
      | `ImplicitCastExpr (_, [stmt], _, _, _) ->
          strip_implicit_casts stmt
      | _ ->
          stmt
    in
    let address_of_member (stmt : Clang_ast_t.stmt) =
      match strip_implicit_casts stmt with
      | `UnaryOperator
          ( _
          , [`MemberExpr (_, _, expr_info, {Clang_ast_t.mei_decl_ref= {dr_decl_pointer}})]
          , _
          , {Clang_ast_t.uoi_kind= `AddrOf} ) ->
          Some (dr_decl_pointer, CType_decl.get_type_from_expr_info expr_info tenv)
      | _ ->
          None
    in
    let proc_name = Procdesc.get_proc_name procdesc in
    match (callee_pname_opt, params_stmt, result_trans_params) with
    | ( Some callee_pname
      , [dst_stmt; src_stmt; _]
      , [{return= dst_exp, _}; {return= src_exp, _}; {return= Exp.Const (Cint size), _}] )
      when Procname.is_cpp_assignment_operator proc_name
           && CTrans_models.is_builtin_memcpy callee_pname -> (
      match (address_of_member dst_stmt, address_of_member src_stmt) with
      | ( Some (dst_field, ({desc= Tarray {length= Some length; stride= Some stride}} as array_typ))
        , Some (src_field, _) )
        when Int.equal dst_field src_field
             && IntLit.eq size (IntLit.mul length stride)
             && Option.is_some (CStructUtils.unrolled_copy_length tenv ~dest:dst_exp array_typ) ->
          Some (array_typ, dst_exp, src_exp)
      | _ ->
          None )
    | _ ->
        None


  let rec labelStmt_trans trans_state stmt_info stmt_list label_pointer label_name =
    let context = trans_state.context in
    let[@warning "-partial-match"] [stmt] = stmt_list in
    let res_trans = sub_statement_trans Procdesc.Node.CompoundStmt trans_state stmt in
    (* create the label root node into the hashtbl *)
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let root_node' =
      GotoLabel.find_goto_label trans_state.context label_pointer label_name sil_loc
    in
    Procdesc.node_set_succs context.procdesc root_node' ~normal:res_trans.control.root_nodes ~exn:[] ;
    (* in [({ l: e; })] the parent of the statement expression uses the value of [e] and connects
       the leaves to its own nodes, so the label node is a leaf when [e] creates no node *)
    let leaf_nodes =
      if List.is_empty res_trans.control.root_nodes then [root_node']
      else res_trans.control.leaf_nodes
    in
    {res_trans with control= {res_trans.control with root_nodes= [root_node']; leaf_nodes}}


  (** Create instructions to initialize record with zeroes. It needs to traverse whole type
      structure, to assign 0 values to all transitive fields because of AST construction in C
      translation *)
  and implicitValueInitExpr_trans trans_state stmt_info =
    match trans_state.var_exp_typ with
    | None ->
        CFrontend_errors.unimplemented __POS__ stmt_info.Clang_ast_t.si_source_range
          "Retrieving var from non-InitListExpr parent"
    | Some var_exp_typ ->
        (* This node will always be child of InitListExpr, claiming priority will always fail *)
        let tenv = trans_state.context.CContext.tenv in
        let sil_loc =
          CLocation.location_of_stmt_info
            trans_state.context.CContext.translation_unit_context.source_file stmt_info
        in
        (* Traverse structure of a type and initialize int/float/ptr fields with zero.
           [visited] holds the struct names on the current field path. In valid C++ a type cannot
           contain itself by value, so re-entering one means the tenv is wrong -- typically two
           specializations that collapsed onto one [Typ.Name]. Give up on this procedure loudly
           instead of recursing until the stack overflows and the whole file is lost. *)
        let rec fill_typ_with_zero ?(visited = Typ.Name.Set.empty) ((exp, typ) as exp_typ) =
          let init_with_builtin =
            match typ.Typ.desc with
            | Tstruct tn -> (
              match Tenv.lookup tenv tn with
              | Some {fields} ->
                  List.length fields > Config.clang_compound_literal_init_limit
              | None ->
                  assert false )
            | Tarray {length= Some n} ->
                IntLit.gt n (IntLit.of_int Config.clang_compound_literal_init_limit)
            | Tint _ | Tfloat _ | Tptr _ ->
                false
            | Tfun _ | Tvoid | Tarray _ | TVar _ ->
                true
          in
          if init_with_builtin then
            let ret_id = Ident.create_fresh Ident.knormal in
            let call_instr =
              Sil.Call
                ( (ret_id, StdTyp.void)
                , Const (Cfun BuiltinDecl.zero_initialization)
                , [exp_typ]
                , sil_loc
                , CallFlags.default )
            in
            mk_trans_result exp_typ {empty_control with instrs= [call_instr]}
          else
            match typ.Typ.desc with
            | Tstruct tn when Typ.Name.Set.mem tn visited ->
                CFrontend_errors.incorrect_assumption __POS__ stmt_info.Clang_ast_t.si_source_range
                  "fill_typ_with_zero: type %a contains itself by value, so its fields cannot be \
                   enumerated. The type environment is wrong: distinct types most likely share one \
                   name."
                  Typ.Name.pp tn
            | Tstruct tn ->
                let visited = Typ.Name.Set.add tn visited in
                let field_exp_typs =
                  match Tenv.lookup tenv tn with
                  | Some {fields} ->
                      List.map fields ~f:(fun {Struct.name= fieldname; typ= fieldtype} ->
                          (Exp.Lfield ({exp; is_implicit= false}, fieldname, typ), fieldtype) )
                  | None ->
                      assert false
                in
                List.map field_exp_typs ~f:(fun exp_typ ->
                    (fill_typ_with_zero ~visited exp_typ).control )
                |> collect_controls trans_state.context.procdesc
                |> mk_trans_result exp_typ
            | Tarray {elt= field_typ; length= Some n} ->
                let size = IntLit.to_int_exn n in
                let indices = CGeneral_utils.list_range 0 (size - 1) in
                List.map indices ~f:(fun i ->
                    let idx_exp = Exp.Const (Const.Cint (IntLit.of_int i)) in
                    let field_exp = Exp.Lindex (exp, idx_exp) in
                    (fill_typ_with_zero ~visited (field_exp, field_typ)).control )
                |> collect_controls trans_state.context.procdesc
                |> mk_trans_result exp_typ
            | Tint _ | Tfloat _ | Tptr _ ->
                let zero_exp = Exp.zero_of_type_exn typ in
                let instrs = [Sil.Store {e1= exp; typ; e2= zero_exp; loc= sil_loc}] in
                mk_trans_result (exp, typ) {empty_control with instrs}
            | Tfun _ | Tvoid | Tarray _ | TVar _ ->
                CFrontend_errors.unimplemented __POS__ stmt_info.Clang_ast_t.si_source_range
                  "fill_typ_with_zero on type %a" (Typ.pp Pp.text) typ
        in
        let res_trans = fill_typ_with_zero var_exp_typ in
        {res_trans with control= {res_trans.control with initd_exps= [fst var_exp_typ]}}


  (* A class-type non-type template parameter is a constant whose value the frontend does not
     carry.  Read it as a global of its own type: the exported name is derived from the value, so
     two parameters that differ only by their value stay distinct variables. *)
  and template_param_object_trans trans_state (decl_ref : Clang_ast_t.decl_ref) =
    let name_info, _, qual_type = CAst_utils.get_info_from_decl_ref decl_ref in
    let typ = CType_decl.qual_type_to_sil_type trans_state.context.tenv qual_type in
    let pvar =
      CAst_utils.get_qualified_name name_info
      |> QualifiedCppName.to_qual_string |> Mangled.from_string |> Pvar.mk_global
    in
    mk_trans_result (Exp.Lvar pvar, typ) empty_control


  and var_deref_trans ?(is_const_expr = false) trans_state stmt_info
      (decl_ref : Clang_ast_t.decl_ref) =
    let context = trans_state.context in
    let _, decl_ptr, ast_qual_type = CAst_utils.get_info_from_decl_ref decl_ref in
    let ast_typ = CType_decl.qual_type_to_sil_type context.tenv ast_qual_type in
    let typ =
      match ast_typ.Typ.desc with
      | Tstruct _ when decl_ref.dr_kind = `ParmVar ->
          if CGeneral_utils.is_cpp_translation context.translation_unit_context then
            Typ.mk (Tptr (ast_typ, Pk_lvalue_reference))
          else ast_typ
      | _ ->
          ast_typ
    in
    let typ =
      match CAst_utils.get_decl decl_ptr with
      | Some (BindingDecl (_, _, qual_type, binding_info)) ->
          CType_decl.structured_binding_var_typ context.tenv qual_type binding_info
      | _ ->
          typ
    in
    let procname = Procdesc.get_proc_name context.procdesc in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let pvar =
      CVar_decl.sil_var_of_decl_ref context stmt_info.Clang_ast_t.si_source_range decl_ref procname
    in
    CContext.add_block_static_var context procname (pvar, typ) ;
    ( match typ.Typ.desc with
    | (Tarray _ | Tstruct _) when Pvar.is_global pvar ->
        CContext.add_global context pvar typ
    | _ ->
        () ) ;
    let var_exp = Exp.Lvar pvar in
    (* Captured variables without initialization do not have the correct types
       inside of lambda bodies. The same issue happens for variables captured by reference
       inside objc blocks. Use the types stored in the procdesc. *)
    let typ =
      if Procname.is_cpp_lambda procname || Procname.is_objc_block procname then
        let pvar_name = Pvar.get_name pvar in
        List.find (Procdesc.get_captured context.procdesc) ~f:(fun {CapturedVar.pvar= captured} ->
            Mangled.equal (Pvar.get_name captured) pvar_name )
        |> Option.value_map
             ~f:(fun {CapturedVar.typ} ->
               (* A by-value capture is const when read in a non-mutable lambda, although its
                  declaration and the type stored for the capture need not be const. Keep the
                  expression's qualification without changing the synthetic reference used to
                  access the capture, or the pointee of a captured pointer. *)
               if Procname.is_cpp_lambda procname && is_const_expr then
                 if Typ.is_reference typ then Typ.set_ptr_to_const typ else Typ.set_to_const typ
               else typ )
             ~default:typ
      else typ
    in
    let return =
      if Self.is_var_self pvar (CContext.is_objc_method context) && CType.is_class typ then
        sizeof_expr_class (CContext.get_curr_class_typename stmt_info context)
      else (var_exp, typ)
    in
    L.debug Capture Verbose "var_deref_trans for %a:%a@\n@\n" (Pvar.pp Pp.text) pvar
      (Typ.pp Pp.text) typ ;
    let res_trans = mk_trans_result return empty_control in
    let res_trans =
      if Typ.is_reference typ then
        (* dereference pvar due to the behavior of reference types in clang's AST *)
        dereference_value_from_result stmt_info.Clang_ast_t.si_source_range sil_loc res_trans
      else res_trans
    in
    (* TODO: For now, it does not generate the initializers for static local variables. This is
       unsound because a static local varaible should be initialized once globally.  On the other
       hand, currently static local variables are initialized in the function body, i.e.,
       initializing every time the function is called.

       While we should move the initialization out the function body to solve the issue, it is not
       good at the moment due to the name conflict of the initializers.  Infer introduces the
       initializer names like [__infer_globals_initializer_\[var\]].  Thus, if multiple functions
       have static local variables with the same name, their initializer names will conflict. *)
    if Pvar.is_global pvar && not (Pvar.is_static_local pvar) then
      global_var_decl_translation context decl_ref ;
    res_trans


  and decl_ref_trans ?(is_const_expr = false) ?(is_constructor_init = false)
      ?(is_member_of_const = false) ?(is_implicit_self = false) ~context trans_state stmt_info
      decl_ref =
    let decl_kind = decl_ref.Clang_ast_t.dr_kind in
    match (decl_kind, context) with
    | `EnumConstant, _ ->
        enum_constant_trans trans_state decl_ref
    | `Function, _ ->
        function_deref_trans trans_state decl_ref
    | (`Var | `VarTemplateSpecialization | `ImplicitParam | `ParmVar | `Binding | `Decomposition), _
      -> (
      match CVar_decl.binding_expr_of_decl_ref trans_state.context decl_ref with
      | Some binding_expr ->
          instruction {trans_state with var_exp_typ= None} binding_expr
      | None ->
          var_deref_trans ~is_const_expr trans_state stmt_info decl_ref )
    | (`Field | `ObjCIvar), MemberOrIvar pre_trans_result ->
        field_deref_trans trans_state ~is_implicit_self stmt_info pre_trans_result decl_ref
          ~is_constructor_init ~is_member_of_const
    | (`CXXMethod | `CXXConversion | `CXXConstructor | `CXXDestructor), _ ->
        method_deref_trans trans_state ~context decl_ref stmt_info decl_kind
    | `TemplateParamObject, _ ->
        template_param_object_trans trans_state decl_ref
    | (`Field | `IndirectField), DeclRefExpr ->
        (* the operand of [&C::field]: as for [&C::method], the value of the pointer to member is
           not modelled *)
        mk_trans_result (mk_fresh_void_exp_typ ()) empty_control
    | _ ->
        CFrontend_errors.unimplemented __POS__ stmt_info.Clang_ast_t.si_source_range
          "Decl ref expression %a with pointer %d still needs to be translated"
          (Pp.of_string ~f:Clang_ast_j.string_of_decl_kind)
          decl_kind decl_ref.Clang_ast_t.dr_decl_pointer


  and declRefExpr_trans trans_state stmt_info expr_info decl_ref_expr_info =
    let decl_ref = Option.value_exn decl_ref_expr_info.Clang_ast_t.drti_decl_ref in
    decl_ref_trans ~is_const_expr:expr_info.Clang_ast_t.ei_qual_type.qt_is_const
      ~context:DeclRefExpr trans_state stmt_info decl_ref


  (** evaluates an enum constant *)
  and enum_const_eval context enum_constant_pointer prev_enum_constant_opt zero =
    match CAst_utils.get_decl enum_constant_pointer with
    | Some (Clang_ast_t.EnumConstantDecl (_, _, _, enum_constant_decl_info)) -> (
      match enum_constant_decl_info.Clang_ast_t.ecdi_init_expr with
      | Some stmt ->
          expression_trans context stmt
      | None -> (
        match prev_enum_constant_opt with
        | Some prev_constant_pointer ->
            let previous_exp = get_enum_constant_expr context prev_constant_pointer in
            CArithmetic_trans.sil_const_plus_one previous_exp
        | None ->
            zero ) )
    | _ ->
        zero


  (** get the sil value of the enum constant from the map or by evaluating it *)
  and get_enum_constant_expr context enum_constant_pointer =
    let zero = Exp.Const (Const.Cint IntLit.zero) in
    try
      let prev_enum_constant_opt, sil_exp_opt =
        try CAst_utils.get_enum_constant_exp_exn enum_constant_pointer
        with Not_found_s _ | Stdlib.Not_found ->
          (* in C, the constants of a block-scope enum have type [int], so translating their type
             does not add the enum to the map *)
          CEnum_decl.add_enum_of_constant enum_constant_pointer ;
          CAst_utils.get_enum_constant_exp_exn enum_constant_pointer
      in
      match sil_exp_opt with
      | Some exp ->
          exp
      | None ->
          let exp = enum_const_eval context enum_constant_pointer prev_enum_constant_opt zero in
          CAst_utils.update_enum_map_exn enum_constant_pointer exp ;
          exp
    with Not_found_s _ | Stdlib.Not_found -> zero


  and enum_constant_trans trans_state decl_ref =
    let context = trans_state.context in
    let _, _, qual_type = CAst_utils.get_info_from_decl_ref decl_ref in
    let typ = CType_decl.qual_type_to_sil_type context.CContext.tenv qual_type in
    let const_exp = get_enum_constant_expr context decl_ref.Clang_ast_t.dr_decl_pointer in
    mk_trans_result (const_exp, typ) empty_control


  and arraySubscriptExpr_trans trans_state expr_info stmt_list =
    let context = trans_state.context in
    let typ = CType_decl.get_type_from_expr_info expr_info context.tenv in
    let array_stmt, idx_stmt =
      match stmt_list with
      | [a; i] ->
          (* Assumption: the statement list contains 2 elements, the first is the array expr and the
             second the index *)
          (a, i)
      | _ ->
          assert false
    in
    let trans_state_sub_exprs = {trans_state with var_exp_typ= None} in
    let res_trans_a = instruction trans_state_sub_exprs array_stmt in
    let res_trans_idx = instruction trans_state_sub_exprs idx_stmt in
    let a_exp, _ = res_trans_a.return in
    let i_exp, _ = res_trans_idx.return in
    let array_exp = Exp.Lindex (a_exp, i_exp) in
    let root_nodes =
      if not (List.is_empty res_trans_a.control.root_nodes) then res_trans_a.control.root_nodes
      else res_trans_idx.control.root_nodes
    in
    let leaf_nodes =
      if not (List.is_empty res_trans_idx.control.leaf_nodes) then res_trans_idx.control.leaf_nodes
      else res_trans_a.control.leaf_nodes
    in
    if not (List.is_empty res_trans_idx.control.root_nodes) then
      List.iter
        ~f:(fun n ->
          Procdesc.node_set_succs context.procdesc n ~normal:res_trans_idx.control.root_nodes
            ~exn:[] )
        res_trans_a.control.leaf_nodes ;
    (* Note the order of res_trans_idx.ids @ res_trans_a.ids is important. *)
    (* We expect to use only res_trans_idx.ids in construction of other operation. *)
    (* res_trans_a.ids is passed to be Removed.*)
    let control =
      { root_nodes
      ; leaf_nodes
      ; instrs= res_trans_a.control.instrs @ res_trans_idx.control.instrs
      ; initd_exps= res_trans_idx.control.initd_exps @ res_trans_a.control.initd_exps
      ; cxx_temporary_markers_set=
          res_trans_idx.control.cxx_temporary_markers_set
          @ res_trans_a.control.cxx_temporary_markers_set }
    in
    mk_trans_result (array_exp, typ) control


  (** [lhs = rhs] of a C struct or union type where [rhs] is a prvalue that
      [writes_struct_value_into_destination]. Storing [rhs] as a whole would leave the fields of
      [lhs] unwritten, so its value is computed into a temporary and copied from there field by
      field. The temporary keeps the value [rhs] had when it was evaluated, as [lhs] may alias its
      operands or change them, and it is the value of the assignment, which a later write to [lhs]
      in the same expression does not change, as in [f(p = g(), h(&p))]. The operands keep the
      control order of other assignments, [rhs] then [lhs], so they are evaluated as there:
      [collect_controls] runs the nodes either operand creates before the instructions of both. *)
  and struct_prvalue_assign_trans trans_state_pri stmt_info sil_loc node_name typ struct_name lhs
      rhs =
    let context = trans_state_pri.context in
    let procdesc = context.CContext.procdesc in
    let trans_state' = {trans_state_pri with var_exp_typ= None} in
    let tmp_exp =
      let pvar = CVar_decl.mk_temp_sil_var procdesc ~name:"SIL_temp_assign___" in
      Procdesc.append_locals procdesc [ProcAttributes.default_var_data pvar typ] ;
      Exp.Lvar pvar
    in
    let res_trans_rhs = instruction {trans_state' with var_exp_typ= Some (tmp_exp, typ)} rhs in
    let res_trans_lhs = instruction trans_state' lhs in
    let lhs_exp = fst res_trans_lhs.return and rhs_exp = fst res_trans_rhs.return in
    let rhs_wrote_tmp = List.mem ~equal:Exp.equal res_trans_rhs.control.initd_exps tmp_exp in
    let copy_to_lhs =
      if rhs_wrote_tmp then
        CStructUtils.struct_copy context.tenv sil_loc lhs_exp tmp_exp ~typ ~struct_name
      else []
    in
    let instrs =
      if List.is_empty copy_to_lhs then
        (* no field to copy, or [rhs] did not write the temporary: keep the whole store, which
           still accesses [lhs] *)
        [Sil.Store {e1= lhs_exp; typ; e2= rhs_exp; loc= sil_loc}]
      else copy_to_lhs
    in
    let value = if rhs_wrote_tmp then tmp_exp else rhs_exp in
    [res_trans_rhs.control; res_trans_lhs.control; {empty_control with instrs}]
    |> PriorityNode.compute_controls_to_parent trans_state_pri sil_loc node_name stmt_info
    |> mk_trans_result (value, typ)


  and binaryOperator_trans ?(is_ptr_to_member_read = false) trans_state binary_operator_info
      stmt_info expr_info stmt_list =
    L.debug Capture Verbose "  BinaryOperator '%a' "
      (Pp.of_string ~f:Clang_ast_j.string_of_binary_operator_kind)
      binary_operator_info.Clang_ast_t.boi_kind ;
    let context = trans_state.context in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
    let node_name =
      Procdesc.Node.BinaryOperatorStmt (CArithmetic_trans.bin_op_to_string binary_operator_info)
    in
    let trans_state' = {trans_state_pri with var_exp_typ= None} in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let res_typ =
      CType_decl.qual_type_to_sil_type context.CContext.tenv expr_info.Clang_ast_t.ei_qual_type
    in
    match (stmt_list, res_typ.desc, binary_operator_info.Clang_ast_t.boi_kind) with
    | ( [s1; `ImplicitCastExpr (_, [s2], _, _, _)]
      , Tstruct ((CStruct _ | CUnion _) as struct_name)
      , `Assign ) ->
        let res_trans_e1, res_trans_e2 =
          (instruction trans_state' s1, instruction trans_state' s2)
        in
        let instrs =
          CStructUtils.struct_copy context.CContext.tenv sil_loc (fst res_trans_e1.return)
            (fst res_trans_e2.return) ~typ:res_typ ~struct_name
        in
        [res_trans_e1.control; res_trans_e2.control; {empty_control with instrs}]
        |> PriorityNode.compute_controls_to_parent trans_state_pri sil_loc node_name stmt_info
        |> mk_trans_result res_trans_e1.return
    | [s1; s2], Tstruct ((CStruct _ | CUnion _) as struct_name), `Assign
      when writes_struct_value_into_destination s2
           (* the whole store keeps what such elements point to reachable from [s1] *)
           && not (CStructUtils.copies_pointer_array_whole context.CContext.tenv res_typ) ->
        struct_prvalue_assign_trans trans_state_pri stmt_info sil_loc node_name res_typ struct_name
          s1 s2
    | [obj; member_ptr], _, (`PtrMemD | `PtrMemI) ->
        (* access to a data member; calls through pointers to member functions are translated in
           [cxxMemberCallExpr_trans] *)
        let use = if is_ptr_to_member_read then `Read else `Access in
        ptr_to_member_trans trans_state_pri stmt_info ~obj ~member_ptr use res_typ node_name
    | [lhs; rhs], _, `Assign when Option.is_some (ptr_to_member_operands lhs) ->
        let obj, member_ptr = Option.value_exn (ptr_to_member_operands lhs) in
        ptr_to_member_trans trans_state_pri stmt_info ~obj ~member_ptr (`Assign rhs) res_typ
          node_name
    | [s1; s2], _, `Comma ->
        let ({control= {instrs}} as res_trans) =
          CTrans_utils.PriorityNode.force_sequential sil_loc node_name trans_state stmt_info
            ~mk_first_opt:(fun trans_state _ -> Some (instruction trans_state s1))
            ~mk_second:(fun trans_state _ -> instruction trans_state s2)
            ~mk_return:(fun ~fst:_ ~snd -> snd.return)
        in
        (* HACK: With the empty instruction, the control is not correctly connected to the parent in
           some cases, e.g. the comma binary operator is used on the top-level.  See
           [CTrans_utils.PriorityNode.compute_controls_to_parent]; the condition [create_node] is
           true only when the instruction is non-empty. *)
        if List.is_empty instrs then
          {res_trans with control= {res_trans.control with instrs= [Metadata Skip]}}
        else res_trans
    | [s1; s2], _, _ ->
        let {control= control1; return= (exp1, typ1) as exp_typ1} = instruction trans_state' s1 in
        let {control= control2; return= exp_typ2} =
          (* translation of s2 is done taking care of block special case *)
          exec_with_block_priority_exception instruction trans_state' s2 stmt_info
        in
        let binop_control, return =
          let exp_op, instr_bin =
            CArithmetic_trans.binary_operation_instruction stmt_info.Clang_ast_t.si_source_range
              binary_operator_info exp_typ1 res_typ exp_typ2 sil_loc
          in
          (* Create a node if the priority if free and there are instructions *)
          let creating_node =
            PriorityNode.own_priority_node trans_state_pri.priority stmt_info
            && not (List.is_empty instr_bin)
          in
          let extra_instrs, exp_to_parent =
            if
              is_binary_assign_op binary_operator_info
              (* assignment operator result is lvalue in CPP, rvalue in C, *)
              (* hence the difference *)
              && (not (CGeneral_utils.is_cpp_translation context.translation_unit_context))
              && ((not creating_node) || is_return_temp trans_state.continuation)
            then
              (* We are in this case when an assignment is inside        *)
              (* another operator that creates a node. Eg. another       *)
              (* assignment.  *)
              (* As no node is created here ids are passed to the parent *)
              let id = Ident.create_fresh Ident.knormal in
              let res_instr = Sil.Load {id; e= exp1; typ= typ1; loc= sil_loc} in
              ([res_instr], Exp.Var id)
            else ([], exp_op)
          in
          let return = (exp_to_parent, typ1) in
          let binop_control = {empty_control with instrs= instr_bin @ extra_instrs} in
          ([binop_control], return)
        in
        let all_res_trans =
          (* Evaluate e2 first when assignment.

             > The assignment operator (=) and the compound assignment operators all group
             right-to-left. [...] The right operand is sequenced before the left operand.  (Section
             7.6.19 [expr.ass] in the C++23 standard.) *)
          ( if is_binary_assign_op binary_operator_info then [control2; control1]
            else [control1; control2] )
          @ binop_control
        in
        PriorityNode.compute_controls_to_parent trans_state_pri sil_loc node_name stmt_info
          all_res_trans
        |> mk_trans_result return
    | _, _, _ ->
        (* Binary operator should have two operands *)
        assert false


  and atomicExpr_trans trans_state atomic_expr_info stmt_info expr_info stmt_list =
    let context = trans_state.context in
    context.CContext.has_atomic_expression := true ;
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let ret_typ =
      CType_decl.qual_type_to_sil_type context.CContext.tenv expr_info.Clang_ast_t.ei_qual_type
    in
    let node_name = Procdesc.Node.AtomicExpr in
    let handle_unimplemented builtin =
      call_function_with_args node_name builtin trans_state stmt_info ret_typ stmt_list
    in
    let unexpected_shape () =
      CFrontend_errors.unimplemented __POS__ stmt_info.Clang_ast_t.si_source_range
        "AtomicExpr %s with %d operands"
        (Clang_ast_j.string_of_atomic_expr_kind atomic_expr_info.Clang_ast_t.aei_kind)
        (List.length stmt_list)
    in
    match atomic_expr_info.Clang_ast_t.aei_kind with
    | `AO__atomic_test_and_set | `AO__atomic_clear ->
        let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
        let trans_state' = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
        let ptr, mem_controls =
          match stmt_list with
          | [ptr; memorder] ->
              let res_trans_memorder = instruction trans_state' memorder in
              (ptr, [res_trans_memorder.control])
          | _ ->
              unexpected_shape ()
        in
        let res_trans_ptr = instruction trans_state' ptr in
        let ptr_exp, _ = res_trans_ptr.return in
        (* both builtins operate on the byte at [ptr] whatever its pointee type *)
        let byte_typ = Typ.mk (Tint IUChar) in
        let instrs, return =
          match atomic_expr_info.Clang_ast_t.aei_kind with
          | `AO__atomic_test_and_set ->
              let id = Ident.create_fresh Ident.knormal in
              ( [ Sil.Load {id; e= ptr_exp; typ= byte_typ; loc= sil_loc}
                ; Sil.Store {e1= ptr_exp; e2= Exp.one; typ= byte_typ; loc= sil_loc} ]
              , (Exp.BinOp (Binop.Ne, Exp.Var id, Exp.zero), ret_typ) )
          | _ ->
              ( [Sil.Store {e1= ptr_exp; e2= Exp.zero; typ= byte_typ; loc= sil_loc}]
              , mk_fresh_void_exp_typ () )
        in
        let all_control = mem_controls @ [res_trans_ptr.control; {empty_control with instrs}] in
        PriorityNode.compute_controls_to_parent trans_state_pri sil_loc node_name stmt_info
          all_control
        |> mk_trans_result return
    | `AO__atomic_add_fetch
    | `AO__atomic_and_fetch
    | `AO__atomic_fetch_add
    | `AO__atomic_fetch_and
    | `AO__atomic_fetch_or
    | `AO__atomic_fetch_sub
    | `AO__atomic_fetch_xor
    | `AO__atomic_or_fetch
    | `AO__atomic_sub_fetch
    | `AO__atomic_xor_fetch
    | `AO__c11_atomic_fetch_add
    | `AO__c11_atomic_fetch_and
    | `AO__c11_atomic_fetch_nand
    | `AO__c11_atomic_fetch_or
    | `AO__c11_atomic_fetch_sub
    | `AO__c11_atomic_fetch_xor
    | `AO__hip_atomic_fetch_add
    | `AO__hip_atomic_fetch_and
    | `AO__hip_atomic_fetch_or
    | `AO__hip_atomic_fetch_sub
    | `AO__hip_atomic_fetch_xor
    | `AO__opencl_atomic_fetch_add
    | `AO__opencl_atomic_fetch_and
    | `AO__opencl_atomic_fetch_or
    | `AO__opencl_atomic_fetch_sub
    | `AO__opencl_atomic_fetch_xor
    | `AO__scoped_atomic_add_fetch
    | `AO__scoped_atomic_and_fetch
    | `AO__scoped_atomic_fetch_add
    | `AO__scoped_atomic_fetch_and
    | `AO__scoped_atomic_fetch_or
    | `AO__scoped_atomic_fetch_sub
    | `AO__scoped_atomic_fetch_xor
    | `AO__scoped_atomic_or_fetch
    | `AO__scoped_atomic_sub_fetch
    | `AO__scoped_atomic_xor_fetch ->
        let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
        let trans_state' = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
        let s1, s2, mem_controls =
          match stmt_list with
          | [s1; memorder; s2] ->
              let res_trans_memorder = instruction trans_state' memorder in
              (s1, s2, [res_trans_memorder.control])
          | [s1; memorder; s2; memscope] ->
              let res_trans_memorder = instruction trans_state' memorder in
              let res_trans_memscope = instruction trans_state' memscope in
              (s1, s2, [res_trans_memorder.control; res_trans_memscope.control])
          | _ ->
              unexpected_shape ()
        in
        let res_trans_s1 = instruction trans_state' s1 in
        let sil_e1, _ = res_trans_s1.return in
        let res_trans_s2 = instruction trans_state' s2 in
        let sil_e2, _ = res_trans_s2.return in
        let exp_op, instr_op =
          match
            CArithmetic_trans.atomic_operation_instruction atomic_expr_info sil_e1 sil_e2 ret_typ
              sil_loc
          with
          | Some op ->
              op
          | None ->
              unexpected_shape ()
        in
        let atomic_op_control = {empty_control with instrs= instr_op} in
        let all_control =
          mem_controls @ [res_trans_s1.control; res_trans_s2.control; atomic_op_control]
        in
        PriorityNode.compute_controls_to_parent trans_state_pri sil_loc node_name stmt_info
          all_control
        |> mk_trans_result (exp_op, ret_typ)
    | `AO__atomic_load_n
    | `AO__c11_atomic_load
    | `AO__hip_atomic_load
    | `AO__opencl_atomic_load
    | `AO__scoped_atomic_load_n ->
        let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
        let trans_state' = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
        let ptr, mem_controls =
          match stmt_list with
          | [ptr; memorder] ->
              let res_trans_memorder = instruction trans_state' memorder in
              (ptr, [res_trans_memorder.control])
          | [ptr; memorder; memscope] ->
              let res_trans_memorder = instruction trans_state' memorder in
              let res_trans_memscope = instruction trans_state' memscope in
              (ptr, [res_trans_memorder.control; res_trans_memscope.control])
          | _ ->
              unexpected_shape ()
        in
        let res_trans_ptr = instruction trans_state' ptr in
        let e, _ = res_trans_ptr.return in
        let id = Ident.create_fresh Ident.knormal in
        let instrs = [Sil.Load {id; e; typ= ret_typ; loc= sil_loc}] in
        let load_control = {empty_control with instrs} in
        let all_control = mem_controls @ [res_trans_ptr.control; load_control] in
        PriorityNode.compute_controls_to_parent trans_state_pri sil_loc node_name stmt_info
          all_control
        |> mk_trans_result (Exp.Var id, ret_typ)
    | `AO__atomic_load | `AO__scoped_atomic_load ->
        let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
        let trans_state' = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
        let ptr, ret, mem_controls =
          match stmt_list with
          | [ptr; memorder; ret] ->
              let res_trans_memorder = instruction trans_state' memorder in
              (ptr, ret, [res_trans_memorder.control])
          | _ ->
              unexpected_shape ()
        in
        let res_trans_ret = instruction trans_state' ret in
        let ret_exp, ret_typ = res_trans_ret.return in
        let res_trans_ptr = instruction trans_state' ptr in
        let ptr_exp, ptr_typ = res_trans_ptr.return in
        let ptr_id = Ident.create_fresh Ident.knormal in
        let instrs =
          [ Sil.Load {id= ptr_id; e= ptr_exp; typ= Typ.strip_ptr ptr_typ; loc= sil_loc}
          ; Sil.Store {e1= ret_exp; e2= Exp.Var ptr_id; typ= Typ.strip_ptr ret_typ; loc= sil_loc} ]
        in
        let load_control = {empty_control with instrs} in
        let all_control =
          mem_controls @ [res_trans_ret.control; res_trans_ptr.control; load_control]
        in
        PriorityNode.compute_controls_to_parent trans_state_pri sil_loc node_name stmt_info
          all_control
        |> mk_trans_result (mk_fresh_void_exp_typ ())
    | `AO__atomic_store_n
    | `AO__c11_atomic_store
    | `AO__hip_atomic_store
    | `AO__opencl_atomic_store
    | `AO__scoped_atomic_store_n
    | `AO__c11_atomic_init
    | `AO__opencl_atomic_init ->
        let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
        let trans_state' = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
        let ptr, value, mem_controls =
          match stmt_list with
          | [ptr; value] ->
              (ptr, value, [])
          | [ptr; memorder; value] ->
              let res_trans_memorder = instruction trans_state' memorder in
              (ptr, value, [res_trans_memorder.control])
          | [ptr; memorder; value; memscope] ->
              let res_trans_memorder = instruction trans_state' memorder in
              let res_trans_memscope = instruction trans_state' memscope in
              (ptr, value, [res_trans_memorder.control; res_trans_memscope.control])
          | _ ->
              unexpected_shape ()
        in
        let res_trans_ptr = instruction trans_state' ptr in
        let ptr_exp, _ = res_trans_ptr.return in
        let res_trans_value = instruction trans_state' value in
        let value_exp, value_typ = res_trans_value.return in
        let instrs = [Sil.Store {e1= ptr_exp; e2= value_exp; typ= value_typ; loc= sil_loc}] in
        let load_control = {empty_control with instrs} in
        let all_control =
          mem_controls @ [res_trans_ptr.control; res_trans_value.control; load_control]
        in
        PriorityNode.compute_controls_to_parent trans_state_pri sil_loc node_name stmt_info
          all_control
        |> mk_trans_result (mk_fresh_void_exp_typ ())
    | `AO__atomic_store | `AO__scoped_atomic_store ->
        let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
        let trans_state' = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
        let ptr, value, mem_controls =
          match stmt_list with
          | [ptr; memorder; value] ->
              let res_trans_memorder = instruction trans_state' memorder in
              (ptr, value, [res_trans_memorder.control])
          | _ ->
              unexpected_shape ()
        in
        let res_trans_ptr = instruction trans_state' ptr in
        let ptr_exp, _ = res_trans_ptr.return in
        let res_trans_value = instruction trans_state' value in
        let value_exp, value_typ = res_trans_value.return in
        let typ = Typ.strip_ptr value_typ in
        let id = Ident.create_fresh Ident.knormal in
        let instrs =
          [ Sil.Load {id; e= value_exp; typ; loc= sil_loc}
          ; Sil.Store {e1= ptr_exp; e2= Exp.Var id; typ; loc= sil_loc} ]
        in
        let load_control = {empty_control with instrs} in
        let all_control =
          mem_controls @ [res_trans_ptr.control; res_trans_value.control; load_control]
        in
        PriorityNode.compute_controls_to_parent trans_state_pri sil_loc node_name stmt_info
          all_control
        |> mk_trans_result (mk_fresh_void_exp_typ ())
    | `AO__atomic_exchange_n
    | `AO__c11_atomic_exchange
    | `AO__hip_atomic_exchange
    | `AO__opencl_atomic_exchange
    | `AO__scoped_atomic_exchange_n ->
        let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
        let trans_state' = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
        let ptr, value, mem_controls =
          match stmt_list with
          | [ptr; memorder; value] ->
              let res_trans_memorder = instruction trans_state' memorder in
              (ptr, value, [res_trans_memorder.control])
          | [ptr; memorder; value; memscope] ->
              let res_trans_memorder = instruction trans_state' memorder in
              let res_trans_memscope = instruction trans_state' memscope in
              (ptr, value, [res_trans_memorder.control; res_trans_memscope.control])
          | _ ->
              unexpected_shape ()
        in
        let res_trans_ptr = instruction trans_state' ptr in
        let ptr_exp, _ = res_trans_ptr.return in
        let res_trans_value = instruction trans_state' value in
        let value_exp, value_typ = res_trans_value.return in
        let id = Ident.create_fresh Ident.knormal in
        let instrs =
          [ Sil.Load {id; e= ptr_exp; typ= ret_typ; loc= sil_loc}
          ; Sil.Store {e1= ptr_exp; e2= value_exp; typ= value_typ; loc= sil_loc} ]
        in
        let load_control = {empty_control with instrs} in
        let all_control =
          mem_controls @ [res_trans_ptr.control; res_trans_value.control; load_control]
        in
        PriorityNode.compute_controls_to_parent trans_state_pri sil_loc node_name stmt_info
          all_control
        |> mk_trans_result (Exp.Var id, ret_typ)
    | `AO__atomic_exchange | `AO__scoped_atomic_exchange ->
        let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
        let trans_state' = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
        let ptr, value, ret, mem_controls =
          match stmt_list with
          | [ptr; memorder; value; ret] ->
              let res_trans_memorder = instruction trans_state' memorder in
              (ptr, value, ret, [res_trans_memorder.control])
          | _ ->
              unexpected_shape ()
        in
        let res_trans_ptr = instruction trans_state' ptr in
        let ptr_exp, _ = res_trans_ptr.return in
        let res_trans_value = instruction trans_state' value in
        let value_exp, value_typ = res_trans_value.return in
        let res_trans_ret = instruction trans_state' ret in
        let ret_exp, _ = res_trans_ret.return in
        let ptr_id = Ident.create_fresh Ident.knormal in
        let value_id = Ident.create_fresh Ident.knormal in
        let typ = Typ.strip_ptr value_typ in
        let instrs =
          [ Sil.Load {id= ptr_id; e= ptr_exp; typ; loc= sil_loc}
          ; Sil.Load {id= value_id; e= value_exp; typ; loc= sil_loc}
          ; Sil.Store {e1= ptr_exp; e2= Exp.Var value_id; typ; loc= sil_loc}
          ; Sil.Store {e1= ret_exp; e2= Exp.Var ptr_id; typ; loc= sil_loc} ]
        in
        let load_control = {empty_control with instrs} in
        let all_control =
          mem_controls
          @ [res_trans_ptr.control; res_trans_value.control; res_trans_ret.control; load_control]
        in
        PriorityNode.compute_controls_to_parent trans_state_pri sil_loc node_name stmt_info
          all_control
        |> mk_trans_result (mk_fresh_void_exp_typ ())
    | `AO__atomic_compare_exchange
    | `AO__atomic_compare_exchange_n
    | `AO__c11_atomic_compare_exchange_strong
    | `AO__c11_atomic_compare_exchange_weak
    | `AO__hip_atomic_compare_exchange_strong
    | `AO__hip_atomic_compare_exchange_weak
    | `AO__opencl_atomic_compare_exchange_strong
    | `AO__opencl_atomic_compare_exchange_weak
    | `AO__scoped_atomic_compare_exchange
    | `AO__scoped_atomic_compare_exchange_n ->
        let trans_state = PriorityNode.try_claim_priority_node trans_state stmt_info in
        let trans_state' = {trans_state with succ_nodes= []; var_exp_typ= None} in
        let ptr, expected, desired, mem_controls =
          match stmt_list with
          | [ptr; success_memorder; expected; failure_memorder; desired; weak_or_memscope] ->
              let res_trans_success_memorder = instruction trans_state' success_memorder in
              let res_trans_failure_memorder = instruction trans_state' failure_memorder in
              let res_trans_weak_or_memscope = instruction trans_state' weak_or_memscope in
              ( ptr
              , expected
              , desired
              , [ res_trans_success_memorder.control
                ; res_trans_failure_memorder.control
                ; res_trans_weak_or_memscope.control ] )
          | [ptr; success_memorder; expected; failure_memorder; desired] ->
              let res_trans_success_memorder = instruction trans_state' success_memorder in
              let res_trans_failure_memorder = instruction trans_state' failure_memorder in
              ( ptr
              , expected
              , desired
              , [res_trans_success_memorder.control; res_trans_failure_memorder.control] )
          | _ ->
              unexpected_shape ()
        in
        let res_trans_ptr = instruction trans_state' ptr in
        let ptr_exp, _ = res_trans_ptr.return in
        let ptr_id = Ident.create_fresh Ident.knormal in
        let res_trans_expected = instruction trans_state' expected in
        let expected_exp, _ = res_trans_expected.return in
        let expected_id = Ident.create_fresh Ident.knormal in
        let res_trans_desired = instruction trans_state' desired in
        let (desired_exp, typ), desired_instrs =
          match atomic_expr_info.Clang_ast_t.aei_kind with
          | `AO__atomic_compare_exchange -> (
            match res_trans_desired.return with
            | exp, typ ->
                let desired_id = Ident.create_fresh Ident.knormal in
                let typ = Typ.strip_ptr typ in
                ((Exp.Var desired_id, typ), [Sil.Load {id= desired_id; e= exp; typ; loc= sil_loc}])
            )
          | _ ->
              (res_trans_desired.return, [])
        in
        let is_expected_cond = Exp.BinOp (Binop.Eq, Exp.Var ptr_id, Exp.Var expected_id) in
        let load_instrs =
          [ Sil.Load {id= ptr_id; e= ptr_exp; typ; loc= sil_loc}
          ; Sil.Load {id= expected_id; e= expected_exp; typ; loc= sil_loc} ]
          @ desired_instrs
        in
        let join_node = Procdesc.create_node context.procdesc sil_loc Join_node [] in
        Procdesc.node_set_succs context.procdesc join_node ~normal:trans_state.succ_nodes ~exn:[] ;
        let var_exp_typ =
          match trans_state.var_exp_typ with
          | Some var_exp_typ ->
              `ParentExp var_exp_typ
          | None ->
              let pvar =
                CVar_decl.mk_temp_sil_var context.procdesc ~name:"SIL_temp_compare_exchange___"
              in
              let var_data = ProcAttributes.default_var_data pvar ret_typ in
              Procdesc.append_locals context.procdesc [var_data] ;
              `Temp pvar
        in
        let do_branch trans_state branch exp_to_init =
          let trans_state_pri = PriorityNode.force_claim_priority_node trans_state stmt_info in
          let prune_node =
            create_prune_node context.procdesc ~branch ~negate_cond:(not branch) is_expected_cond []
              sil_loc Sil.Ik_compexch
          in
          let instrs =
            (* NOTE: Added dummy loads to avoid dead store false positives. *)
            if branch then
              [ Sil.Store {e1= ptr_exp; e2= desired_exp; typ; loc= sil_loc}
              ; Sil.Load {id= Ident.create_fresh Ident.knormal; e= ptr_exp; typ; loc= sil_loc}
              ; Sil.Store {e1= exp_to_init; e2= Exp.one; typ= ret_typ; loc= sil_loc} ]
            else
              [ Sil.Store {e1= expected_exp; e2= Exp.Var ptr_id; typ; loc= sil_loc}
              ; Sil.Load {id= Ident.create_fresh Ident.knormal; e= expected_exp; typ; loc= sil_loc}
              ; Sil.Store {e1= exp_to_init; e2= Exp.zero; typ= ret_typ; loc= sil_loc} ]
          in
          let return = (exp_to_init, ret_typ) in
          let res_trans =
            PriorityNode.compute_results_to_parent trans_state_pri sil_loc
              AtomicCompareExchangeBranch stmt_info ~return
              [mk_trans_result return {empty_control with instrs; initd_exps= [exp_to_init]}]
          in
          Procdesc.node_set_succs context.procdesc prune_node ~normal:res_trans.control.root_nodes
            ~exn:[] ;
          prune_node
        in
        let exp_to_init =
          match var_exp_typ with `ParentExp (exp, _) -> exp | `Temp pvar -> Exp.Lvar pvar
        in
        let prune_success = do_branch {trans_state with succ_nodes= [join_node]} true exp_to_init in
        let prune_failure =
          do_branch {trans_state with succ_nodes= [join_node]} false exp_to_init
        in
        let instrs, return =
          match var_exp_typ with
          | `ParentExp var_exp_typ ->
              ([], var_exp_typ)
          | `Temp pvar ->
              let id = Ident.create_fresh Ident.knormal in
              ([Sil.Load {id; e= Lvar pvar; typ= ret_typ; loc= sil_loc}], (Exp.Var id, ret_typ))
        in
        let load_controls =
          mem_controls
          @ [ res_trans_ptr.control
            ; res_trans_expected.control
            ; res_trans_desired.control
            ; {empty_control with instrs= load_instrs} ]
        in
        let trans_state_pri = PriorityNode.force_claim_priority_node trans_state stmt_info in
        let control =
          PriorityNode.compute_controls_to_parent trans_state_pri sil_loc node_name stmt_info
            load_controls
        in
        List.iter
          ~f:(fun n ->
            Procdesc.node_set_succs context.procdesc n ~normal:[prune_success; prune_failure]
              ~exn:[] )
          control.leaf_nodes ;
        mk_trans_result return
          {control with instrs; initd_exps= [exp_to_init]; leaf_nodes= [join_node]}
    | `AO__atomic_fetch_max | `AO__scoped_atomic_fetch_max | `AO__hip_atomic_fetch_max ->
        handle_unimplemented BuiltinDecl.__atomic_fetch_max
    | `AO__atomic_fetch_min | `AO__scoped_atomic_fetch_min | `AO__hip_atomic_fetch_min ->
        handle_unimplemented BuiltinDecl.__atomic_fetch_min
    | `AO__atomic_fetch_nand | `AO__scoped_atomic_fetch_nand ->
        handle_unimplemented BuiltinDecl.__atomic_fetch_nand
    | `AO__atomic_max_fetch | `AO__scoped_atomic_max_fetch ->
        handle_unimplemented BuiltinDecl.__atomic_max_fetch
    | `AO__atomic_min_fetch | `AO__scoped_atomic_min_fetch ->
        handle_unimplemented BuiltinDecl.__atomic_min_fetch
    | `AO__atomic_nand_fetch | `AO__scoped_atomic_nand_fetch ->
        handle_unimplemented BuiltinDecl.__atomic_nand_fetch
    | `AO__c11_atomic_fetch_max ->
        handle_unimplemented BuiltinDecl.__c11_atomic_fetch_max
    | `AO__c11_atomic_fetch_min ->
        handle_unimplemented BuiltinDecl.__c11_atomic_fetch_min
    | `AO__opencl_atomic_fetch_max ->
        handle_unimplemented BuiltinDecl.__opencl_atomic_fetch_max
    | `AO__opencl_atomic_fetch_min ->
        handle_unimplemented BuiltinDecl.__opencl_atomic_fetch_min


  and callExpr_trans trans_state si stmt_list expr_info =
    let context = trans_state.context in
    let sil_loc = CLocation.location_of_stmt_info context.translation_unit_context.source_file si in
    (* First stmt is the function expr and the rest are params *)
    let fun_exp_stmt, params_stmt =
      match stmt_list with fe :: params -> (fe, params) | _ -> assert false
    in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state si in
    let trans_state_callee = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
    let res_trans_callee = instruction trans_state_callee fun_exp_stmt in
    let sil_fe =
      match res_trans_callee.method_name with
      | Some pname ->
          (* back from a CXX method call, the [method_name] field is set but the return expression
             is the object instance's [this] *)
          Exp.Const (Const.Cfun pname)
      | None ->
          (* more boring function call, the function name is the return expression *)
          fst res_trans_callee.return
    in
    let callee_pname_opt =
      match sil_fe with Exp.Const (Const.Cfun pn) -> Some pn | _ -> (* function pointer *) None
    in
    (* we cannot translate the arguments of __builtin_object_size because preprocessing copies
       them verbatim from a call to a different function, and they might be side-effecting *)
    let should_translate_args =
      not (Option.exists ~f:CTrans_models.is_builtin_object_size callee_pname_opt)
    in
    let params_stmt = if should_translate_args then params_stmt else [] in
    (* As we may have nodes coming from different parameters we need to  *)
    (* call instruction for each parameter and collect the results       *)
    (* afterwards. The 'instructions' function does not do that          *)
    let trans_state_param = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
    let result_trans_params =
      let instruction' = exec_with_glvalue_as_reference instruction in
      let callee_ms_opt = res_trans_callee.method_signature in
      List.mapi
        ~f:(fun i param_stmt ->
          instruction' (add_block_as_arg_attributes trans_state_param callee_ms_opt i) param_stmt )
        params_stmt
    in
    match
      ( Option.bind callee_pname_opt
          ~f:
            (CTrans_utils.builtin_trans trans_state_pri si.Clang_ast_t.si_source_range sil_loc
               (res_trans_callee :: result_trans_params) )
      , array_member_memcpy_opt context callee_pname_opt params_stmt result_trans_params )
    with
    | Some builtin, _ ->
        builtin
    | None, Some (array_typ, dst_exp, src_exp) ->
        let instrs = CStructUtils.array_copy context.tenv sil_loc dst_exp src_exp ~typ:array_typ in
        let return = (dst_exp, Typ.mk (Tptr (array_typ, Pk_pointer))) in
        PriorityNode.compute_results_to_parent trans_state_pri sil_loc
          (Procdesc.Node.Call (Exp.to_string sil_fe))
          si ~return
          ( res_trans_callee
          :: (result_trans_params @ [mk_trans_result return {empty_control with instrs}]) )
    | None, None ->
        let act_params = collect_returns result_trans_params in
        let ret_type_no_ref = CType_decl.get_type_from_expr_info expr_info context.CContext.tenv in
        let ret_type = add_reference_if_glvalue ret_type_no_ref expr_info in
        let callee_typ =
          let open IOption.Let_syntax in
          let* _, _, fun_exp_info =
            match sil_fe with Exp.Var _ -> Clang_ast_proj.get_expr_tuple fun_exp_stmt | _ -> None
          in
          let+ params =
            CType.params_of_function_pointer_type fun_exp_info.Clang_ast_t.ei_qual_type
          in
          let params_type = List.map params ~f:(CType_decl.qual_type_to_sil_type context.tenv) in
          Typ.mk (Tfun (Some {params_type; return_type= ret_type}))
        in
        let res_trans_call =
          create_call_instr ?callee_typ trans_state ret_type sil_fe act_params sil_loc
            ~is_inherited_ctor:false
            {CallFlags.default with cf_is_objc_block= objc_exp_of_type_block fun_exp_stmt}
        in
        let node_name = Procdesc.Node.Call (Exp.to_string sil_fe) in
        let all_res_trans = res_trans_callee :: (result_trans_params @ [res_trans_call]) in
        PriorityNode.compute_results_to_parent trans_state_pri sil_loc node_name si
          ~return:res_trans_call.return all_res_trans


  and va_arg_trans trans_state si stmt expr_info =
    let context = trans_state.context in
    let fn_type_no_ref = CType_decl.get_type_from_expr_info expr_info context.CContext.tenv in
    let function_type = add_reference_if_glvalue fn_type_no_ref expr_info in
    let sil_loc = CLocation.location_of_stmt_info context.translation_unit_context.source_file si in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state si in
    let sil_fe = Exp.Const (Const.Cfun BuiltinDecl.__builtin_va_arg) in
    let trans_state_param = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
    let result_trans_param = exec_with_glvalue_as_reference instruction trans_state_param stmt in
    let res_trans_call =
      create_call_instr trans_state function_type sil_fe [result_trans_param.return] sil_loc
        CallFlags.default ~is_inherited_ctor:false
    in
    let node_name = Procdesc.Node.Call (Exp.to_string sil_fe) in
    let all_res_trans = [result_trans_param; res_trans_call] in
    PriorityNode.compute_results_to_parent trans_state_pri sil_loc node_name si
      ~return:res_trans_call.return all_res_trans


  and cxx_method_construct_call_trans trans_state_pri result_trans_callee params_stmt si
      function_type ~is_cpp_call_virtual ~is_injected_destructor extra_res_trans ~is_inherited_ctor
      =
    let context = trans_state_pri.context in
    let sil_loc = CLocation.location_of_stmt_info context.translation_unit_context.source_file si in
    let callee_pname = Option.value_exn result_trans_callee.method_name in
    let callee_ms_opt = result_trans_callee.method_signature in
    (* As we may have nodes coming from different parameters we need to call instruction for each
       parameter and collect the results afterwards. The 'instructions' function does not do that *)
    let result_trans_params =
      let trans_state_param = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
      let instruction' = exec_with_glvalue_as_reference instruction in
      let res_trans_p =
        List.mapi
          ~f:(fun i param_stmt ->
            let trans_state_param =
              (* We don't need to check the `this` parameter *)
              if i > 0 then add_block_as_arg_attributes trans_state_param callee_ms_opt i
              else trans_state_param
            in
            instruction' trans_state_param param_stmt )
          params_stmt
      in
      result_trans_callee :: res_trans_p
    in
    (* params including 'this' parameter *)
    let actual_params = collect_returns result_trans_params in
    match
      cxx_method_builtin_trans trans_state_pri si.Clang_ast_t.si_source_range sil_loc
        result_trans_params callee_pname
    with
    | Some builtin ->
        builtin
    | None ->
        let sil_method = Exp.Const (Const.Cfun callee_pname) in
        let call_flags =
          { CallFlags.default with
            cf_virtual= is_cpp_call_virtual
          ; cf_injected_destructor= is_injected_destructor }
        in
        let res_trans_call =
          create_call_instr trans_state_pri function_type sil_method actual_params sil_loc
            call_flags ~is_inherited_ctor
        in
        let node_name = Procdesc.Node.Call (Exp.to_string sil_method) in
        let all_res_trans =
          result_trans_params @ (res_trans_call :: Option.to_list extra_res_trans)
        in
        PriorityNode.compute_results_to_parent trans_state_pri sil_loc node_name si
          ~return:res_trans_call.return all_res_trans


  (** Pointers to members are not modelled. Reading a data member [obj.*pm] or [ptr->*pm] reads the
      lvalue [obj[pm]]. For other accesses and for calls [(obj.*pm)(args)], the object, passed by
      reference, and the pointer to member are passed to an unknown function, which may thus modify
      the object.

      - For a data member, the unknown function returns an unknown offset and the member is the
        lvalue [obj[offset]], so that values stored in it remain reachable from the object. For an
        assignment [obj.*pm = rhs], the value of [rhs] is passed to the unknown function too: the
        member it is stored in is unknown, so a resource stored there could otherwise be reported as
        leaked when the object releases its members by name.
      - For a call through a pointer to member function, the unknown function is
        [__infer_ptr_to_member_call], which, unlike [__infer_skip], is not considered pure. The
        arguments of the call are passed to it too, and it returns the result of the call. *)
  and ptr_to_member_trans trans_state_pri stmt_info ~obj ~member_ptr use ret_typ node_name =
    let context = trans_state_pri.context in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let trans_state_param = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
    let instruction' = exec_with_glvalue_as_reference instruction trans_state_param in
    let res_trans_rhs =
      match use with
      | `Assign rhs ->
          [exec_with_block_priority_exception instruction trans_state_param rhs stmt_info]
      | `Read | `Access | `Call _ ->
          []
    in
    let res_trans_obj = instruction' obj in
    let res_trans_member_ptr = instruction trans_state_param member_ptr in
    let res_trans_args =
      match use with
      | `Call args ->
          List.map args ~f:instruction'
      | `Read | `Access | `Assign _ ->
          []
    in
    let res_trans_operands = res_trans_obj :: res_trans_member_ptr :: res_trans_args in
    let actuals = collect_returns (res_trans_operands @ res_trans_rhs) in
    let obj_exp, obj_typ = res_trans_obj.return in
    let res_trans_use =
      match use with
      | `Read ->
          mk_trans_result
            (Exp.Lindex (obj_exp, fst res_trans_member_ptr.return), ret_typ)
            empty_control
      | `Access | `Assign _ ->
          let offset = Ident.create_fresh Ident.knormal in
          let member_exp = Exp.Lindex (obj_exp, Exp.Var offset) in
          let call_instr =
            Sil.Call
              ( (offset, StdTyp.int)
              , Exp.Const (Const.Cfun BuiltinDecl.__infer_skip)
              , actuals
              , sil_loc
              , CallFlags.default )
          in
          let store_instrs =
            List.map res_trans_rhs ~f:(fun {return= rhs_exp, _} ->
                Sil.Store {e1= member_exp; typ= ret_typ; e2= rhs_exp; loc= sil_loc} )
          in
          mk_trans_result (member_exp, ret_typ)
            {empty_control with instrs= call_instr :: store_instrs}
      | `Call _ ->
          (* as for regular method calls, the object is dereferenced first *)
          let deref_obj_instrs =
            match obj_typ.Typ.desc with
            | Tptr (typ, _) ->
                [Sil.Load {id= Ident.create_none (); e= obj_exp; typ; loc= sil_loc}]
            | _ ->
                []
          in
          let ({control} as res_trans_call) =
            create_call_instr trans_state_pri ret_typ
              (Exp.Const (Const.Cfun BuiltinDecl.__infer_ptr_to_member_call)) actuals sil_loc
              CallFlags.default ~is_inherited_ctor:false
          in
          {res_trans_call with control= {control with instrs= deref_obj_instrs @ control.instrs}}
    in
    (* the right operand of an assignment is sequenced before the left one *)
    res_trans_rhs @ res_trans_operands @ [res_trans_use]
    |> PriorityNode.compute_results_to_parent trans_state_pri sil_loc node_name stmt_info
         ~return:res_trans_use.return


  and cxxMemberCallExpr_trans trans_state si stmt_list expr_info =
    let context = trans_state.context in
    (* Structure is the following: *)
    (* CXXMemberCallExpr: first stmt is method+this expr and the rest are normal params *)
    (* CXXOperatorCallExpr: First stmt is method/function deref without this expr and the *)
    (*                      rest are params, possibly including 'this' *)
    let fun_exp_stmt, params_stmt =
      match stmt_list with fe :: params -> (fe, params) | _ -> assert false
    in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state si in
    (* claim priority if no ancestors has claimed priority before *)
    let fn_type_no_ref = CType_decl.get_type_from_expr_info expr_info context.CContext.tenv in
    let function_type = add_reference_if_glvalue fn_type_no_ref expr_info in
    match ptr_to_member_operands fun_exp_stmt with
    | Some (obj, member_ptr) ->
        let node_name =
          Procdesc.Node.Call
            (Exp.to_string (Exp.Const (Const.Cfun BuiltinDecl.__infer_ptr_to_member_call)))
        in
        ptr_to_member_trans trans_state_pri si ~obj ~member_ptr (`Call params_stmt) function_type
          node_name
    | None ->
        let trans_state_callee = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
        let result_trans_callee = instruction trans_state_callee fun_exp_stmt in
        let is_cpp_call_virtual = result_trans_callee.is_cpp_call_virtual in
        cxx_method_construct_call_trans trans_state_pri result_trans_callee params_stmt si
          function_type ~is_injected_destructor:false ~is_cpp_call_virtual None
          ~is_inherited_ctor:false


  and cxxConstructExpr_trans
      ({context= {translation_unit_context= {source_file}; tenv}} as trans_state) si params_stmt ei
      cxx_constr_info ~is_inherited_ctor =
    let unrolled_length =
      Option.bind trans_state.var_exp_typ ~f:(fun (var_exp, typ) ->
          CStructUtils.unrolled_member_array_length tenv var_exp typ )
    in
    match (trans_state.var_exp_typ, unrolled_length) with
    | Some (var_exp, ({desc= Tarray {elt}} as array_typ)), Some length ->
        (* the elements of these arrays are copied and destroyed one by one so they must be
           constructed one by one too *)
        let trans_state_pri = PriorityNode.try_claim_priority_node trans_state si in
        let construct_elt i =
          let elt_exp = Exp.Lindex (var_exp, Exp.int (IntLit.of_int i)) in
          cxxConstructExpr_trans
            {trans_state_pri with var_exp_typ= Some (elt_exp, elt)}
            {si with Clang_ast_t.si_pointer= CAst_utils.get_fresh_pointer ()}
            params_stmt ei cxx_constr_info ~is_inherited_ctor
        in
        let res_trans =
          PriorityNode.compute_results_to_parent trans_state_pri
            (CLocation.location_of_stmt_info source_file si)
            ConstructorInit si ~return:(var_exp, array_typ)
            (List.init length ~f:construct_elt)
        in
        {res_trans with control= {res_trans.control with initd_exps= [var_exp]}}
    | _ ->
        cxx_construct_call_trans trans_state si params_stmt ei cxx_constr_info ~is_inherited_ctor


  and cxx_construct_call_trans
      ({context= {translation_unit_context= {source_file}; tenv} as context} as trans_state) si
      params_stmt ei ({Clang_ast_t.xcei_requires_zero_initialization} as cxx_constr_info)
      ~is_inherited_ctor =
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state si in
    let decl_ref = cxx_constr_info.Clang_ast_t.xcei_decl_ref in
    let var_exp, class_type =
      match trans_state.var_exp_typ with
      | Some exp_typ ->
          exp_typ
      | None ->
          let procdesc = trans_state.context.CContext.procdesc in
          let pvar = Pvar.mk_tmp "__temp_construct_" (Procdesc.get_proc_name procdesc) in
          let class_type = CType_decl.get_type_from_expr_info ei context.CContext.tenv in
          let var_data = ProcAttributes.default_var_data pvar class_type in
          Procdesc.append_locals procdesc [var_data] ;
          (Exp.Lvar pvar, class_type)
    in
    let this_type = CType.add_pointer_to_typ class_type in
    let this_res_trans =
      mk_trans_result (var_exp, this_type) {empty_control with initd_exps= [var_exp]}
    in
    let tmp_res_trans = mk_trans_result (var_exp, class_type) empty_control in
    let ({method_name} as res_trans_callee) =
      decl_ref_trans ~context:(MemberOrIvar this_res_trans) trans_state si decl_ref
    in
    let is_trivial_constructor =
      (* value-initialization does not run a trivial default constructor, and clang does not define
         it when nothing else uses it: calling it would be an unknown call *)
      xcei_requires_zero_initialization
      &&
      match CAst_utils.get_decl decl_ref.Clang_ast_t.dr_decl_pointer with
      | Some (CXXConstructorDecl (_, _, _, {fdi_body= None; fdi_decl_ptr_with_body= None}, _)) ->
          true
      | _ ->
          false
    in
    let field_init_instrs =
      if xcei_requires_zero_initialization then
        let ( let* ) x f = Option.value_map x ~default:[] ~f in
        let* constructor = method_name in
        let* tname = Procname.get_class_type_name constructor in
        let* {Struct.fields} = Tenv.lookup tenv tname in
        let loc = CLocation.location_of_stmt_info source_file si in
        List.concat_map fields ~f:(fun {Struct.name; typ} ->
            let field_exp = Exp.Lfield ({exp= var_exp; is_implicit= false}, name, class_type) in
            match Exp.zero_of_type typ with
            | Some zero_exp ->
                [Sil.Store {e1= field_exp; typ; e2= zero_exp; loc}]
            | None ->
                (* No scalar zero exists for this field, so zero every scalar leaf of it instead.
                   That is what the brace spellings of the same initialization already produce,
                   and leaving the field alone was why only the paren spelling of a nested
                   aggregate looked uninitialized. We are inside
                   [xcei_requires_zero_initialization], i.e. the language zero-initializes the
                   whole object here, so this holds whether or not the constructor that runs
                   next is trivial; a non-trivial one still runs afterwards and may overwrite. *)
                (implicitValueInitExpr_trans
                   {trans_state with var_exp_typ= Some (field_exp, typ)}
                   si )
                  .control
                  .instrs )
      else []
    in
    if is_trivial_constructor then
      let sil_loc = CLocation.location_of_stmt_info source_file si in
      mk_trans_result tmp_res_trans.return
        {empty_control with instrs= field_init_instrs; initd_exps= [var_exp]}
      |> PriorityNode.compute_result_to_parent trans_state_pri sil_loc InitListExp si
    else
      let res_trans_callee =
        let instrs = field_init_instrs @ res_trans_callee.control.instrs in
        {res_trans_callee with control= {res_trans_callee.control with instrs}}
      in
      let res_trans =
        cxx_method_construct_call_trans trans_state_pri res_trans_callee params_stmt si StdTyp.void
          ~is_injected_destructor:false ~is_cpp_call_virtual:false (Some tmp_res_trans)
          ~is_inherited_ctor
      in
      {res_trans with return= tmp_res_trans.return}


  and cxx_destructor_call_trans trans_state si this_res_trans destructor_decl_ref
      ~is_injected_destructor ~is_inner_destructor =
    (* cxx_method_construct_call_trans claims a priority with the same [si]. A new pointer is
       generated to avoid premature node creation *)
    let si' = {si with Clang_ast_t.si_pointer= CAst_utils.get_fresh_pointer ()} in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state si' in
    let this_exp, this_typ = this_res_trans.return in
    let this_res_trans' =
      {this_res_trans with return= (this_exp, CType.add_pointer_to_typ this_typ)}
    in
    let res_trans_callee =
      destructor_deref_trans trans_state this_res_trans' destructor_decl_ref si'
        ~is_inner_destructor
    in
    assert (Option.is_some res_trans_callee.method_name) ;
    let is_cpp_call_virtual = res_trans_callee.is_cpp_call_virtual in
    cxx_method_construct_call_trans trans_state_pri res_trans_callee [] si' StdTyp.void
      ~is_injected_destructor ~is_cpp_call_virtual None ~is_inherited_ctor:false


  and is_receiver_instance = function `Instance | `SuperInstance -> true | _ -> false

  and objCMessageExpr_trans_special_cases trans_state si obj_c_message_expr_info method_type
      trans_state_pri sil_loc act_params =
    let context = trans_state.context in
    let receiver_kind = obj_c_message_expr_info.Clang_ast_t.omei_receiver_kind in
    let selector = obj_c_message_expr_info.Clang_ast_t.omei_selector in
    (* class method *)
    if String.equal selector CFrontend_config.class_method && CType.is_class method_type then
      let class_name =
        CMethod_trans.get_class_name_method_call_from_receiver_kind context obj_c_message_expr_info
          act_params
      in
      Some (mk_trans_result (sizeof_expr_class class_name) empty_control)
    else if
      (* alloc or new *)
      String.equal selector CFrontend_config.alloc
      (* allocWithZone is like alloc: This method exists for
         historical reasons; memory zones are no longer used by
         Objective-C. *)
      || String.equal selector CFrontend_config.allocWithZone
      || String.equal selector CFrontend_config.new_str
    then
      match receiver_kind with
      | `Class qual_type ->
          let class_opt =
            CMethod_trans.get_class_name_method_call_from_clang context.CContext.tenv
              obj_c_message_expr_info
          in
          let tenv = trans_state.context.CContext.tenv in
          let function_type = CType_decl.qual_type_to_sil_type tenv qual_type in
          Some (new_or_alloc_trans trans_state_pri sil_loc si function_type class_opt selector)
      | `SuperClass ->
          let class_name =
            CMethod_trans.get_class_name_method_call_from_receiver_kind context
              obj_c_message_expr_info act_params
          in
          let function_type = Typ.mk (Typ.Tstruct class_name) in
          Some
            (new_or_alloc_trans trans_state_pri sil_loc si function_type (Some class_name) selector)
      | _ ->
          None
    else None


  and exec_instruction_with_trans_state trans_state_param callee_ms_opt i stmt =
    let trans_state_param' = add_block_as_arg_attributes trans_state_param callee_ms_opt i in
    exec_with_glvalue_as_reference instruction trans_state_param' stmt


  (** If the first argument of the call is self in a static context, remove it as an argument and
      change the call from instance to static *)
  and objCMessageExpr_translate_args trans_state_param args obj_c_message_expr_info callee_ms_opt =
    match args with
    | stmt :: rest -> (
        let param_trans_results =
          List.mapi ~f:(exec_instruction_with_trans_state trans_state_param callee_ms_opt) rest
        in
        let trans_state_param' =
          { trans_state_param with
            is_fst_arg_objc_instance_method_call=
              is_receiver_instance obj_c_message_expr_info.Clang_ast_t.omei_receiver_kind }
        in
        match CTrans_utils.should_remove_first_param trans_state_param' stmt with
        | Some class_name ->
            let pointer = obj_c_message_expr_info.Clang_ast_t.omei_decl_pointer in
            let selector = obj_c_message_expr_info.Clang_ast_t.omei_selector in
            let obj_c_message_expr_info =
              Ast_expressions.make_obj_c_message_expr_info_class selector class_name pointer
            in
            (obj_c_message_expr_info, param_trans_results)
        | None ->
            let fst_res_trans =
              exec_instruction_with_trans_state trans_state_param' callee_ms_opt 0 stmt
            in
            (obj_c_message_expr_info, fst_res_trans :: param_trans_results) )
    | [] ->
        (obj_c_message_expr_info, [])


  and objCMessageExpr_trans trans_state si obj_c_message_expr_info stmt_list expr_info =
    let context = trans_state.context in
    let sil_loc = CLocation.location_of_stmt_info context.translation_unit_context.source_file si in
    let method_type_no_ref = CType_decl.get_type_from_expr_info expr_info context.CContext.tenv in
    let method_type = add_reference_if_glvalue method_type_no_ref expr_info in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state si in
    let callee_ms_opt =
      match obj_c_message_expr_info.Clang_ast_t.omei_decl_pointer with
      | Some pointer ->
          CMethod_trans.method_signature_of_pointer context.tenv pointer
      | None ->
          None
    in
    let trans_state_param =
      {trans_state_pri with succ_nodes= []; var_exp_typ= None; opaque_exp= None}
    in
    let obj_c_message_expr_info, res_trans_subexpr_list =
      objCMessageExpr_translate_args trans_state_param stmt_list obj_c_message_expr_info
        callee_ms_opt
    in
    let subexpr_exprs = collect_returns res_trans_subexpr_list in
    let selector = obj_c_message_expr_info.Clang_ast_t.omei_selector in
    let node_name = Procdesc.Node.MessageCall selector in
    match
      objCMessageExpr_trans_special_cases trans_state si obj_c_message_expr_info method_type
        trans_state_pri sil_loc subexpr_exprs
    with
    | Some res ->
        PriorityNode.compute_results_to_parent trans_state_pri sil_loc node_name si
          ~return:res.return (res_trans_subexpr_list @ [res])
    | None ->
        let procname = Procdesc.get_proc_name context.CContext.procdesc in
        let callee_name, method_call_type =
          get_callee_objc_method context obj_c_message_expr_info callee_ms_opt subexpr_exprs
        in
        let res_trans_add_self =
          Self.add_self_parameter_for_super_instance si context procname sil_loc
            obj_c_message_expr_info
        in
        let res_trans_subexpr_list = Option.to_list res_trans_add_self @ res_trans_subexpr_list in
        let subexpr_exprs = collect_returns res_trans_subexpr_list in
        let is_virtual =
          CMethod_trans.equal_method_call_type method_call_type CMethod_trans.MCVirtual
        in
        let call_flags = {CallFlags.default with CallFlags.cf_virtual= is_virtual} in
        let method_sil = Exp.Const (Const.Cfun callee_name) in
        let res_trans_call =
          create_call_instr trans_state method_type method_sil subexpr_exprs sil_loc call_flags
            ~is_inherited_ctor:false
        in
        let assertion_trans_opt =
          if CTrans_models.is_handleFailureInMethod selector then
            Some (CTrans_utils.trans_assertion trans_state sil_loc)
          else None
        in
        let all_res_trans =
          res_trans_subexpr_list @ (res_trans_call :: Option.to_list assertion_trans_opt)
        in
        PriorityNode.compute_results_to_parent trans_state_pri sil_loc node_name si
          ~return:res_trans_call.return all_res_trans


  and inject_base_class_destructor_calls trans_state stmt_info bases obj_sil this_qual_type =
    List.rev_filter_map bases ~f:(fun base ->
        let this_res_trans_destruct = mk_trans_result (obj_sil, this_qual_type) empty_control in
        get_destructor_decl_ref base
        |> Option.map ~f:(fun base_destructor_decl_ref ->
            cxx_destructor_call_trans trans_state stmt_info this_res_trans_destruct
              base_destructor_decl_ref ~is_injected_destructor:true ~is_inner_destructor:true ) )


  and add_this_instrs_if_result_non_empty res_trans this_res_trans =
    if not (List.is_empty res_trans) then
      mk_trans_result this_res_trans.return
        {empty_control with instrs= this_res_trans.control.instrs}
      :: res_trans
    else res_trans


  and cxx_inject_virtual_base_class_destructors trans_state stmt_info =
    let context = trans_state.context in
    if not (CGeneral_utils.is_cpp_translation context.translation_unit_context) then None
    else
      (* get virtual base classes of the current class *)
      let class_ptr =
        CContext.get_curr_class_decl_ptr stmt_info (CContext.get_curr_class context)
      in
      let decl = Option.value_exn (CAst_utils.get_decl class_ptr) in
      let typ_pointer_opt = CAst_utils.type_of_decl decl in
      let bases = CAst_utils.get_cxx_virtual_base_classes decl in
      let bases = match typ_pointer_opt with Some p -> bases @ [p] | None -> bases in
      let _, sloc2 = stmt_info.Clang_ast_t.si_source_range in
      let stmt_info_loc = {stmt_info with Clang_ast_t.si_source_range= (sloc2, sloc2)} in
      (* compute [this] once that is used for all destructor calls of virtual base class *)
      let obj_sil, this_qual_type, this_res_trans =
        compute_this_expr {trans_state with var_exp_typ= None} stmt_info_loc
      in
      let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info_loc in
      let bases_res_trans =
        inject_base_class_destructor_calls trans_state_pri stmt_info_loc bases obj_sil
          this_qual_type
      in
      let all_res_trans = add_this_instrs_if_result_non_empty bases_res_trans this_res_trans in
      let sil_loc =
        CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info_loc
      in
      Some
        (PriorityNode.compute_results_to_parent trans_state_pri sil_loc
           (Destruction DestrVirtualBase) stmt_info_loc ~return:(mk_fresh_void_exp_typ ())
           all_res_trans )


  and cxx_inject_field_destructors_in_destructor_body trans_state stmt_info =
    let context = trans_state.context in
    if not (CGeneral_utils.is_cpp_translation context.translation_unit_context) then None
    else
      (* get fields and base classes of the current class *)
      let class_ptr =
        CContext.get_curr_class_decl_ptr stmt_info (CContext.get_curr_class context)
      in
      let decl = Option.value_exn (CAst_utils.get_decl class_ptr) in
      let fields =
        (* a union's destructor destroys none of its variant members: the program has to destroy
           the active one itself, which is what a tagged union does by hand. Destroying every
           member here invented the destruction of objects that were never alive at the same
           time, and re-destroyed the one the program had already destroyed. *)
        if Typ.Name.is_union (CType_decl.get_record_typename ~tenv:context.tenv decl) then []
        else CAst_utils.get_record_fields decl
      in
      let bases = CAst_utils.get_cxx_base_classes decl in
      let _, sloc2 = stmt_info.Clang_ast_t.si_source_range in
      let stmt_info_loc = {stmt_info with Clang_ast_t.si_source_range= (sloc2, sloc2)} in
      (* compute [this] once that is used for all destructors of fields and base classes *)
      let obj_sil, this_qual_type, this_res_trans =
        compute_this_expr {trans_state with var_exp_typ= None} stmt_info_loc
      in
      (* ReturnStmt claims a priority with the same [stmt_info].
         New pointer is generated to avoid premature node creation *)
      let stmt_info' =
        {stmt_info_loc with Clang_ast_t.si_pointer= CAst_utils.get_fresh_pointer ()}
      in
      let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info' in
      let all_res_trans =
        List.rev_filter_map fields ~f:(function
          | Clang_ast_t.FieldDecl ({di_parent_pointer}, {ni_name}, qual_type, _) ->
              let class_tname =
                match CAst_utils.get_decl_opt di_parent_pointer with
                | Some decl ->
                    CType_decl.get_record_typename ~tenv:context.tenv decl
                | _ ->
                    assert false
              in
              let field_name = Fieldname.make class_tname ni_name in
              let field_exp =
                Exp.Lfield ({exp= obj_sil; is_implicit= false}, field_name, this_qual_type)
              in
              let field_typ = CType_decl.qual_type_to_sil_type context.tenv qual_type in
              (* the elements of the arrays that are copied element by element are destroyed in
                 reverse order *)
              let rec destruct exp (typ : Typ.t) (qual_type : Clang_ast_t.qual_type) =
                match
                  ( CAst_utils.get_desugared_type qual_type.qt_type_ptr
                  , typ.desc
                  , CStructUtils.unrolled_copy_length context.tenv ~dest:exp typ )
                with
                | Some (ConstantArrayType (_, {arti_element_type}, _)), Tarray {elt}, Some length ->
                    List.concat_map
                      (List.rev (List.init length ~f:Fn.id))
                      ~f:(fun i ->
                        destruct (Exp.Lindex (exp, Exp.int (IntLit.of_int i))) elt arti_element_type )
                | _ ->
                    get_destructor_decl_ref qual_type.qt_type_ptr
                    |> Option.map ~f:(fun destructor_decl_ref ->
                        cxx_destructor_call_trans trans_state_pri stmt_info_loc
                          (mk_trans_result (exp, typ) empty_control)
                          destructor_decl_ref ~is_injected_destructor:true
                          ~is_inner_destructor:false )
                    |> Option.to_list
              in
              Some (destruct field_exp field_typ qual_type)
          | _ ->
              assert false )
        |> List.concat
      in
      let bases_res_trans =
        inject_base_class_destructor_calls trans_state_pri stmt_info_loc bases obj_sil
          this_qual_type
      in
      let all_res_trans =
        add_this_instrs_if_result_non_empty (all_res_trans @ bases_res_trans) this_res_trans
      in
      let sil_loc =
        CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
      in
      Some
        (PriorityNode.compute_results_to_parent trans_state_pri sil_loc (Destruction DestrFields)
           stmt_info' ~return:(mk_fresh_void_exp_typ ()) all_res_trans )


  (** [f(&pvar)], the call that clang emits when a variable declared with
      [__attribute__((cleanup(f)))] goes out of scope *)
  and cleanup_function_call_trans trans_state stmt_info cleanup_decl_ref pvar typ =
    let trans_state = {trans_state with var_exp_typ= None} in
    let sil_loc =
      CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
        stmt_info
    in
    let callee_res_trans = function_deref_trans trans_state cleanup_decl_ref in
    let ret_typ =
      Option.value_map callee_res_trans.method_signature ~default:StdTyp.void
        ~f:(fun {CMethodSignature.ret_type= ret_typ, _} -> ret_typ )
    in
    let arg = (Exp.Lvar pvar, Typ.mk (Tptr (typ, Pk_pointer))) in
    create_call_instr trans_state ret_typ (fst callee_res_trans.return) [arg] sil_loc
      CallFlags.default ~is_inherited_ctor:false


  and destructor_calls destr_kind trans_state stmt_info vars_to_destroy =
    if List.is_empty vars_to_destroy then None
    else
      let context = trans_state.context in
      let is_cpp = CGeneral_utils.is_cpp_translation context.translation_unit_context in
      (* The source location of destructor should reflect the end of the statement *)
      let _, sloc2 = stmt_info.Clang_ast_t.si_source_range in
      let stmt_info_loc = {stmt_info with Clang_ast_t.si_source_range= (sloc2, sloc2)} in
      (* ReturnStmt claims a priority with the same [stmt_info].
         New pointer is generated to avoid premature node creation *)
      let stmt_info' =
        {stmt_info_loc with Clang_ast_t.si_pointer= CAst_utils.get_fresh_pointer ()}
      in
      let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info' in
      let all_res_trans =
        L.debug Capture Verbose "Destroying pointer %d@\n" stmt_info.Clang_ast_t.si_pointer ;
        List.concat_map vars_to_destroy ~f:(fun ({CContext.pvar; typ; qual_type}, cleanup) ->
            let cleanup_call =
              Option.map cleanup ~f:(fun cleanup_decl_ref ->
                  cleanup_function_call_trans trans_state_pri stmt_info_loc cleanup_decl_ref pvar
                    typ )
            in
            let destructor_call =
              if is_cpp then
                let exp = Exp.Lvar pvar in
                let this_res_trans_destruct = mk_trans_result (exp, typ) empty_control in
                get_destructor_decl_ref qual_type.Clang_ast_t.qt_type_ptr
                |> Option.map ~f:(fun destructor_decl_ref ->
                    cxx_destructor_call_trans trans_state_pri stmt_info_loc this_res_trans_destruct
                      destructor_decl_ref ~is_injected_destructor:true ~is_inner_destructor:false )
              else None
            in
            (* like clang, call the cleanup function before the destructor *)
            Option.to_list cleanup_call @ Option.to_list destructor_call )
      in
      if List.is_empty all_res_trans then None
      else
        let sil_loc =
          CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info_loc
        in
        Some
          (PriorityNode.compute_results_to_parent trans_state_pri sil_loc (Destruction destr_kind)
             stmt_info' ~return:(mk_fresh_void_exp_typ ()) all_res_trans )


  (** inject the calls to the C++ destructors and to the [__attribute__((cleanup(f)))] functions of
      the variables going out of scope at [stmt_info] *)
  and inject_destructors destr_kind trans_state stmt_info =
    let context = trans_state.context in
    match
      CContext.StmtMap.find_opt stmt_info.Clang_ast_t.si_pointer context.CContext.vars_to_destroy
    with
    | None ->
        L.(debug Capture Verbose) "@\nNo variables going out of scope here.@\n" ;
        None
    | Some var_decls_to_destroy ->
        let is_cpp = CGeneral_utils.is_cpp_translation context.translation_unit_context in
        let procname = Procdesc.get_proc_name context.CContext.procdesc in
        let var_to_destroy {Clang_ast_t.di_attributes} qual_type decl =
          let cleanup =
            List.find_map di_attributes ~f:(function
              | `CleanupAttr (_, cleanup_decl_ref) ->
                  Some cleanup_decl_ref
              | _ ->
                  None )
          in
          if is_cpp || Option.is_some cleanup then
            let pvar = CVar_decl.sil_var_of_decl context decl procname in
            let typ = CType_decl.qual_type_to_sil_type context.CContext.tenv qual_type in
            Some ({CContext.pvar; typ; qual_type; marker= None}, cleanup)
          else None
        in
        let vars_to_destroy =
          List.filter_map var_decls_to_destroy ~f:(function
            | CContext.VarDecl ((decl_info, _, qual_type, _) as var_decl) ->
                var_to_destroy decl_info qual_type (Clang_ast_t.VarDecl var_decl)
            | CContext.DecompositionDecl ((decl_info, _, qual_type, _, _) as decomposition_decl) ->
                var_to_destroy decl_info qual_type (Clang_ast_t.DecompositionDecl decomposition_decl)
            | CContext.CXXTemporary cxx_temporary ->
                Some (cxx_temporary, None) )
        in
        destructor_calls destr_kind trans_state stmt_info vars_to_destroy


  and compoundStmt_trans trans_state stmt_list =
    let compound_control, returns = instructions Procdesc.Node.CompoundStmt trans_state stmt_list in
    mk_trans_result (last_or_mk_fresh_void_exp_typ returns) compound_control


  (** Translate the body of an OpenMP region where it is written. That models exactly one execution
      of the region, which says nothing about races but is what the properties checked here are
      about. The only child of a directive is the captured statement holding the body; the
      stand-alone directives ([barrier], [flush], [taskwait], ...) have no child and stay no-ops.

      [private] and [firstprivate] give the region its OWN copy of a variable, so a write inside
      must not reach the original: the body is translated against a fresh local instead.
      [firstprivate] copies the original into it first, which is also what keeps an assignment to
      the original before the region live. [shared], [lastprivate] and [reduction] all act on the
      original variable, which is what translating the body in place already does. *)
  and ompExecutableDirective_trans trans_state stmt_info stmts omp_info =
    let {Clang_ast_t.omp_private_vars; omp_firstprivate_vars} = omp_info in
    let context = trans_state.context in
    let procdesc = context.CContext.procdesc in
    let procname = Procdesc.get_proc_name procdesc in
    let sil_loc =
      CLocation.location_of_stmt_info context.CContext.translation_unit_context.source_file
        stmt_info
    in
    let region_copy ~copy_in (decl_ref : Clang_ast_t.decl_ref) =
      match decl_ref.Clang_ast_t.dr_qual_type with
      | None ->
          None
      | Some qual_type ->
          let typ = CType_decl.qual_type_to_sil_type context.CContext.tenv qual_type in
          let name =
            match decl_ref.Clang_ast_t.dr_name with
            | Some {Clang_ast_t.ni_name} ->
                ni_name
            | None ->
                "var"
          in
          (* the original is resolved before the copies are installed, so it is the enclosing
             variable even when an outer region already privatised the same name *)
          let original =
            CVar_decl.sil_var_of_decl_ref context stmt_info.Clang_ast_t.si_source_range decl_ref
              procname
          in
          let copy = CVar_decl.mk_temp_sil_var procdesc ~name:("omp_" ^ name ^ "_") in
          Procdesc.append_locals procdesc [ProcAttributes.default_var_data copy typ] ;
          let instrs =
            if copy_in then
              let id = Ident.create_fresh Ident.knormal in
              [ Sil.Load {id; e= Exp.Lvar original; typ; loc= sil_loc}
              ; Sil.Store {e1= Exp.Lvar copy; e2= Exp.Var id; typ; loc= sil_loc} ]
            else []
          in
          Some (decl_ref.Clang_ast_t.dr_decl_pointer, copy, instrs)
    in
    let copies =
      List.filter_map omp_private_vars ~f:(region_copy ~copy_in:false)
      @ List.filter_map omp_firstprivate_vars ~f:(region_copy ~copy_in:true)
    in
    if List.is_empty copies then compoundStmt_trans trans_state stmts
    else
      let saved = context.CContext.omp_private_copies in
      let with_copies =
        List.fold copies ~init:saved ~f:(fun acc (pointer, copy, _) ->
            IInt.Map.add pointer copy acc )
      in
      context.CContext.omp_private_copies <- with_copies ;
      let res_body =
        Exn.protect
          ~f:(fun () -> compoundStmt_trans trans_state stmts)
          ~finally:(fun () -> context.CContext.omp_private_copies <- saved)
      in
      let copy_in_instrs = List.concat_map copies ~f:(fun (_, _, instrs) -> instrs) in
      if List.is_empty copy_in_instrs then res_body
      else if List.is_empty res_body.control.root_nodes then
        (* the body made no node of its own, so its instructions are still pending and the
           copy-in simply goes in front of them *)
        { res_body with
          control= {res_body.control with instrs= copy_in_instrs @ res_body.control.instrs} }
      else
        (* the copy-in has to run before the body, so it gets a node of its own in front of it *)
        let copy_in_node =
          Procdesc.create_node procdesc sil_loc (Procdesc.Node.Stmt_node Procdesc.Node.CompoundStmt)
            copy_in_instrs
        in
        Procdesc.node_set_succs procdesc copy_in_node ~normal:res_body.control.root_nodes ~exn:[] ;
        {res_body with control= {res_body.control with root_nodes= [copy_in_node]}}


  (** Translate a sub-statement whose parent only links its root nodes, e.g. a branch of an [if]:
      like a statement of a compound statement, the instructions it leaves pending get a node of
      their own, and when it has no node it continues to [trans_state.succ_nodes]. *)
  and sub_statement_trans node_name trans_state stmt =
    let res_trans = exec_with_node_creation node_name ~f:instruction trans_state stmt in
    if List.is_empty res_trans.control.root_nodes then
      {res_trans with control= {res_trans.control with root_nodes= trans_state.succ_nodes}}
    else res_trans


  and conditionalOperator_trans trans_state stmt_info stmt_list expr_info =
    let context = trans_state.context in
    let succ_nodes = trans_state.succ_nodes in
    let procdesc = context.CContext.procdesc in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let do_branch trans_state branch stmt var_typ prune_nodes set_pvar =
      let trans_state_pri = PriorityNode.force_claim_priority_node trans_state stmt_info in
      let res_trans_b = instruction trans_state_pri stmt in
      let all_res_trans, return =
        match set_pvar with
        | `ParentExp ((exp, _typ) as exp_typ)
          when List.mem ~equal:Exp.equal res_trans_b.control.initd_exps exp ->
            ([res_trans_b], exp_typ)
        | _ ->
            let exp_to_init =
              match set_pvar with `ParentExp (exp, _) -> exp | `Temp pvar -> Exp.Lvar pvar
            in
            let init_exp =
              match res_trans_b.return with
              | _, {Typ.desc= Tvoid} ->
                  (* void return *) Exp.Var (Ident.create_fresh Ident.knormal)
              | exp, _ ->
                  exp
            in
            let set_temp_var =
              match var_typ with
              | {Typ.desc= Tstruct struct_name} ->
                  CStructUtils.struct_copy context.CContext.tenv sil_loc exp_to_init init_exp
                    ~typ:var_typ ~struct_name
              | _ ->
                  [Sil.Store {e1= exp_to_init; typ= var_typ; e2= init_exp; loc= sil_loc}]
            in
            let return = (exp_to_init, var_typ) in
            let tmp_var_res_trans =
              mk_trans_result return
                {empty_control with instrs= set_temp_var; initd_exps= [exp_to_init]}
            in
            ([res_trans_b; tmp_var_res_trans], return)
      in
      let res_trans =
        PriorityNode.compute_results_to_parent trans_state_pri sil_loc ConditionalStmtBranch
          stmt_info ~return all_res_trans
      in
      let prune_nodes_t, prune_nodes_f = List.partition_tf ~f:is_true_prune_node prune_nodes in
      let prune_nodes' = if branch then prune_nodes_t else prune_nodes_f in
      List.iter
        ~f:(fun n ->
          Procdesc.node_set_succs context.procdesc n ~normal:res_trans.control.root_nodes ~exn:[] )
        prune_nodes' ;
      res_trans
    in
    let[@warning "-partial-match"] [cond; exp1; exp2] = stmt_list in
    let typ =
      CType_decl.qual_type_to_sil_type context.CContext.tenv expr_info.Clang_ast_t.ei_qual_type
    in
    let var_typ = add_reference_if_glvalue typ expr_info in
    let join_node =
      Procdesc.create_node trans_state.context.CContext.procdesc sil_loc Join_node []
    in
    Procdesc.node_set_succs context.procdesc join_node ~normal:succ_nodes ~exn:[] ;
    let var_exp_typ =
      match trans_state.var_exp_typ with
      | Some var_exp_typ ->
          `ParentExp var_exp_typ
      | None ->
          let pvar = CVar_decl.mk_temp_sil_var procdesc ~name:"SIL_temp_conditional___" in
          let var_data = ProcAttributes.default_var_data pvar var_typ in
          Procdesc.append_locals procdesc [var_data] ;
          `Temp pvar
    in
    let continuation' = mk_cond_continuation trans_state.continuation in
    let res_trans_cond =
      let trans_state' =
        {trans_state with continuation= continuation'; succ_nodes= []; var_exp_typ= None}
      in
      exec_with_priority_exception trans_state' cond
        (cond_trans ~if_kind:Sil.Ik_bexp ~negate_cond:false)
    in
    let trans_state = {trans_state with succ_nodes= [join_node]} in
    (* Note: by contruction prune nodes are leafs_nodes_cond *)
    let res_then_branch =
      do_branch trans_state true exp1 var_typ res_trans_cond.control.leaf_nodes var_exp_typ
    in
    let res_else_branch =
      do_branch trans_state false exp2 var_typ res_trans_cond.control.leaf_nodes var_exp_typ
    in
    let instrs, return =
      match var_exp_typ with
      | `ParentExp var_exp_typ ->
          ([], var_exp_typ)
      | `Temp pvar ->
          let id = Ident.create_fresh Ident.knormal in
          let instrs = [Sil.Load {id; e= Lvar pvar; typ= var_typ; loc= sil_loc}] in
          (instrs, (Exp.Var id, typ))
    in
    let initd_exps =
      (* Intersect initialized expressions in [then] branch with those in [else] branch. To
         avoid a quadratic time complexity of unsorted list intersection, pre-process one of
         them ([then]) into a set. *)
      let then_initd_exps = Exp.Set.of_list res_then_branch.control.initd_exps in
      let both_branches_initd_exps =
        List.filter res_else_branch.control.initd_exps ~f:(fun e -> Exp.Set.mem e then_initd_exps)
      in
      res_trans_cond.control.initd_exps @ both_branches_initd_exps
    in
    let cxx_temporary_markers_set =
      res_trans_cond.control.cxx_temporary_markers_set
      @ res_then_branch.control.cxx_temporary_markers_set
      @ res_else_branch.control.cxx_temporary_markers_set
    in
    mk_trans_result return
      { root_nodes= res_trans_cond.control.root_nodes
      ; leaf_nodes= [join_node]
      ; instrs
      ; initd_exps
      ; cxx_temporary_markers_set }


  (** The GNU extension to the conditional operator which allows the middle operand to be omitted.
  *)
  and binaryConditionalOperator_trans trans_state stmt_info stmt_list expr_info =
    match stmt_list with
    | [stmt1; ostmt1; ostmt2; stmt2]
      when contains_opaque_value_expr ostmt1 && contains_opaque_value_expr ostmt2 ->
        let sil_loc =
          CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
            stmt_info
        in
        let trans_state_pri = PriorityNode.force_claim_priority_node trans_state stmt_info in
        let trans_state_cond =
          { trans_state_pri with
            continuation= mk_cond_continuation trans_state_pri.continuation
          ; var_exp_typ= None }
        in
        (* Evaluate [stmt1] once. Then, use it as replacement for [OpaqueValueExpr] when translating
           [ostmt1] and [ostmt2]. *)
        let init_res_trans = instruction trans_state_cond stmt1 in
        L.debug Capture Verbose "init_res_trans.control=%a@\n" pp_control init_res_trans.control ;
        let opaque_exp = init_res_trans.return in
        let trans_state' = {trans_state_pri with opaque_exp= Some opaque_exp} in
        let op_res_trans =
          conditionalOperator_trans trans_state' stmt_info [ostmt1; ostmt2; stmt2] expr_info
        in
        L.debug Capture Verbose "op_res_trans.control=%a@\n" pp_control op_res_trans.control ;
        let init_res_trans =
          PriorityNode.compute_results_to_parent trans_state_pri sil_loc
            ~return:init_res_trans.return BinaryConditionalStmtInit stmt_info [init_res_trans]
        in
        PriorityNode.compute_results_to_parent trans_state_pri sil_loc ~return:op_res_trans.return
          BinaryConditionalStmtInit stmt_info [init_res_trans; op_res_trans]
    | _ ->
        CFrontend_errors.unimplemented __POS__ stmt_info.Clang_ast_t.si_source_range
          "BinaryConditionalOperator not translated"


  (** Translate a condition for if/loops statement. It shorts-circuit and/or. The invariant is that
      the translation of a condition always contains (at least) the prune nodes. Moreover these are
      always the leaf nodes of the translation. *)
  and cond_trans ~if_kind ~negate_cond trans_state cond : trans_result =
    L.debug Capture Verbose "cond_trans trans_state: %a@\n" pp_trans_state trans_state ;
    let context = trans_state.context in
    let cond_source_range = source_range_of_stmt cond in
    let sil_loc =
      CLocation.location_of_source_range context.translation_unit_context.source_file
        cond_source_range
    in
    let mk_prune_node ~branch ~negate_cond e ins =
      create_prune_node context.procdesc ~branch ~negate_cond e ins sil_loc if_kind
    in
    (* this function translate cond without doing shortcircuit *)
    let no_short_circuit_cond ~is_cmp cond =
      L.debug Capture Verbose "No short-circuit condition@\n" ;
      let res_trans_cond =
        if is_null_stmt cond then mk_trans_result (Exp.one, Typ.mk (Tint IBool)) empty_control
          (* Assumption: If it's a null_stmt, it is a loop with no bound, so we set condition to 1 *)
        else if is_cmp then
          (* If we have a comparison here, do not dispatch it to [instruction] function, which
             invokes binaryOperator_trans_with_cond -> conditionalOperator_trans -> cond_trans.
             This will throw the translation process into an infinite loop immediately.  Instead,
             dispatch to binaryOperator_trans directly. *)
          (* If one wants to add a new kind of [BinaryOperator] that will have the same behavior,
             she need to change both the codes here and the [match] in
             binaryOperator_trans_with_cond *)
          match cond with
          | `BinaryOperator (si, ss, ei, boi)
          | `ExprWithCleanups (_, [`BinaryOperator (si, ss, ei, boi)], _, _) ->
              binaryOperator_trans trans_state boi si ei ss
          | _ ->
              instruction trans_state cond
        else instruction trans_state cond
      in
      let ((e', _) as return), instrs' =
        define_condition_side_effects res_trans_cond.return res_trans_cond.control.instrs sil_loc
      in
      let prune_t = mk_prune_node ~branch:true ~negate_cond e' instrs' in
      let prune_f = mk_prune_node ~branch:false ~negate_cond:(not negate_cond) e' instrs' in
      List.iter
        ~f:(fun n' -> Procdesc.node_set_succs context.procdesc n' ~normal:[prune_t; prune_f] ~exn:[])
        res_trans_cond.control.leaf_nodes ;
      let root_nodes =
        if List.is_empty res_trans_cond.control.root_nodes then [prune_t; prune_f]
        else res_trans_cond.control.root_nodes
      in
      mk_trans_result return
        {empty_control with root_nodes; leaf_nodes= [prune_t; prune_f]; instrs= instrs'}
    in
    (* This function translate (s1 binop s2) doing shortcircuit for '&&' and '||' *)
    (* At the high level it does cond_trans s1; cond_trans s2; glue_nodes *)
    (* The glue_nodes partitions the prune nodes of s1's translation.*)
    (* Some of them need to go to the statement to be executed after the *)
    (* condition (prune_to_short_c) and others to the root nodes of the *)
    (* translation of s2 (i.e., the case when we need to fully evaluate*)
    (* the condition to decide its truth value). *)
    let short_circuit binop s1 s2 =
      let res_trans_s1 = cond_trans ~if_kind ~negate_cond trans_state s1 in
      let prune_nodes_t, prune_nodes_f =
        List.partition_tf ~f:is_true_prune_node res_trans_s1.control.leaf_nodes
      in
      let res_trans_s2 = cond_trans ~if_kind ~negate_cond trans_state s2 in
      (* prune_to_s2 is the prune node that is connected with the root node of the *)
      (* translation of s2.*)
      (* prune_to_short_c is the prune node that is connected directly with the branch *)
      (* where the control flow goes in case of short circuit *)
      let prune_to_s2, prune_to_short_c =
        match binop with
        | Binop.LAnd ->
            (prune_nodes_t, prune_nodes_f)
        | Binop.LOr ->
            (prune_nodes_f, prune_nodes_t)
        | _ ->
            assert false
      in
      List.iter
        ~f:(fun n ->
          Procdesc.node_set_succs context.procdesc n ~normal:res_trans_s2.control.root_nodes ~exn:[] )
        prune_to_s2 ;
      let root_nodes_to_parent =
        if List.is_empty res_trans_s1.control.root_nodes then res_trans_s1.control.leaf_nodes
        else res_trans_s1.control.root_nodes
      in
      let exp1, typ1 = res_trans_s1.return in
      let exp2, _ = res_trans_s2.return in
      let e_cond = Exp.BinOp (binop, exp1, exp2) in
      mk_trans_result (e_cond, typ1)
        { root_nodes= root_nodes_to_parent
        ; leaf_nodes= prune_to_short_c @ res_trans_s2.control.leaf_nodes
        ; instrs= res_trans_s1.control.instrs @ res_trans_s2.control.instrs
        ; initd_exps= []
        ; cxx_temporary_markers_set= [] }
    in
    L.debug Capture Verbose "Translating Condition for If-then-else/Loop/Conditional Operator@\n" ;
    let open Clang_ast_t in
    match cond with
    | `BinaryOperator (_, [s1; s2], _, boi)
    | `ExprWithCleanups (_, [`BinaryOperator (_, [s1; s2], _, boi)], _, _) -> (
      match boi.boi_kind with
      | `LAnd ->
          short_circuit (if negate_cond then Binop.LOr else Binop.LAnd) s1 s2
      | `LOr ->
          short_circuit (if negate_cond then Binop.LAnd else Binop.LOr) s1 s2
      | `LT | `GT | `LE | `GE | `EQ | `NE ->
          no_short_circuit_cond ~is_cmp:true cond
      | _ ->
          no_short_circuit_cond ~is_cmp:false cond )
    | `ParenExpr (_, [s], _) ->
        (* condition can be wrapped in parentheses *)
        cond_trans ~if_kind ~negate_cond trans_state s
    | `UnaryOperator (_, [s], _, {uoi_kind= `LNot}) ->
        cond_trans ~if_kind ~negate_cond:(not negate_cond) trans_state s
    | `ExprWithCleanups (_, [s], _, _)
    (* Skip destructors of temporaries inside conditionals otherwise
       we would destroy them before dereferencing them in the prune
       nodes. A better fix probably exists. *)
    | s ->
        no_short_circuit_cond ~is_cmp:false s


  and declStmt_in_condition_trans trans_state decl_stmt res_trans_cond =
    match decl_stmt with
    | `DeclStmt (stmt_info, _, decl_list) ->
        let trans_state_decl = {trans_state with succ_nodes= res_trans_cond.control.root_nodes} in
        declStmt_trans trans_state_decl decl_list stmt_info
    | _ ->
        res_trans_cond


  (** Only the branch selected at compile time is translated: pruning on the constant instead would
      not hide the discarded branch from the checkers that are not path-sensitive. *)
  and constexprIfStmt_trans trans_state stmt_info (if_stmt_info : Clang_ast_t.if_stmt_info) =
    let source_range = stmt_info.Clang_ast_t.si_source_range in
    let cond_value =
      match CAst_utils.get_stmt_exn if_stmt_info.isi_cond source_range with
      | `ConstantExpr (_, _, _, {Clang_ast_t.ce_literal= Some {ili_value}}) -> (
        try Some (IntLit.of_string ili_value) with Failure _ -> None )
      | _ ->
          None
    in
    match cond_value with
    | Some cond_value ->
        let context = trans_state.context in
        let get_stmt stmt_ptr = CAst_utils.get_stmt_exn stmt_ptr source_range in
        let else_branch = Option.map if_stmt_info.isi_else ~f:fst in
        let taken_branch, discarded_branch =
          if IntLit.iszero cond_value then (else_branch, Some if_stmt_info.isi_then)
          else (Some if_stmt_info.isi_then, else_branch)
        in
        Option.iter discarded_branch ~f:(fun stmt_ptr ->
            let vars = context.CContext.vars_in_discarded_branches in
            vars := add_referenced_local_vars context !vars (get_stmt stmt_ptr) ) ;
        let stmts =
          List.filter_opt
            [ Option.map if_stmt_info.isi_init ~f:get_stmt
            ; if_stmt_info.isi_cond_var
            ; Option.map taken_branch ~f:get_stmt ]
        in
        let control, _ = instructions Procdesc.Node.IfStmtBranch trans_state stmts in
        mk_trans_result (mk_fresh_void_exp_typ ()) control
    | None ->
        ifStmt_trans trans_state stmt_info if_stmt_info


  (* An [if consteval] is false outside constant evaluation and an [if ! consteval] is true, so
     only one branch can run and there is no condition to translate.  Translate that branch, and
     treat the other one as discarded, as the [if constexpr] case does. *)
  and constevalIfStmt_trans trans_state stmt_info (if_stmt_info : Clang_ast_t.if_stmt_info) =
    let source_range = stmt_info.Clang_ast_t.si_source_range in
    let context = trans_state.context in
    let get_stmt stmt_ptr = CAst_utils.get_stmt_exn stmt_ptr source_range in
    let else_branch = Option.map if_stmt_info.isi_else ~f:fst in
    let taken_branch, discarded_branch =
      if if_stmt_info.isi_is_negated_consteval then (Some if_stmt_info.isi_then, else_branch)
      else (else_branch, Some if_stmt_info.isi_then)
    in
    Option.iter discarded_branch ~f:(fun stmt_ptr ->
        let vars = context.CContext.vars_in_discarded_branches in
        vars := add_referenced_local_vars context !vars (get_stmt stmt_ptr) ) ;
    let stmts = List.filter_opt [Option.map taken_branch ~f:get_stmt] in
    let control, _ = instructions Procdesc.Node.IfStmtBranch trans_state stmts in
    mk_trans_result (mk_fresh_void_exp_typ ()) control


  and ifStmt_trans trans_state stmt_info (if_stmt_info : Clang_ast_t.if_stmt_info) =
    let context = trans_state.context in
    let source_range = stmt_info.Clang_ast_t.si_source_range in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let do_branch branch stmt_branch prune_nodes trans_state =
      (* leaf nodes are ignored here as they will be already attached to join_node *)
      let nodes_branch =
        (sub_statement_trans Procdesc.Node.IfStmtBranch trans_state stmt_branch).control.root_nodes
      in
      let prune_nodes_t, prune_nodes_f = List.partition_tf ~f:is_true_prune_node prune_nodes in
      let prune_nodes' = if branch then prune_nodes_t else prune_nodes_f in
      List.iter prune_nodes' ~f:(fun n ->
          Procdesc.node_set_succs context.procdesc n ~normal:nodes_branch ~exn:[] )
    in
    let join_node = Procdesc.create_node context.procdesc sil_loc Join_node [] in
    Procdesc.node_set_succs context.procdesc join_node ~normal:trans_state.succ_nodes ~exn:[] ;
    let trans_state_join_succ = {trans_state with succ_nodes= [join_node]} in
    (* translate the condition expression *)
    let res_trans_cond =
      (* set the flag to inform that we are translating a condition of an "if" *)
      let continuation' = mk_cond_continuation trans_state.continuation in
      let trans_state'' = {trans_state with continuation= continuation'; succ_nodes= []} in
      let cond_stmt = CAst_utils.get_stmt_exn if_stmt_info.isi_cond source_range in
      cond_trans ~if_kind:Sil.Ik_if ~negate_cond:false trans_state'' cond_stmt
    in
    (* translate the variable declaration inside the condition if present *)
    let res_trans_cond_var =
      match if_stmt_info.isi_cond_var with
      | Some cond_var ->
          declStmt_in_condition_trans trans_state cond_var res_trans_cond
      | None ->
          res_trans_cond
    in
    let then_body = CAst_utils.get_stmt_exn if_stmt_info.isi_then source_range in
    (* Note: by contruction prune nodes are leafs_nodes_cond *)
    do_branch true then_body res_trans_cond.control.leaf_nodes trans_state_join_succ ;
    let else_body =
      match if_stmt_info.isi_else with
      | None ->
          `NullStmt ({stmt_info with Clang_ast_t.si_pointer= CAst_utils.get_fresh_pointer ()}, [])
      | Some (else_body_ptr, _) ->
          CAst_utils.get_stmt_exn else_body_ptr source_range
    in
    do_branch false else_body res_trans_cond.control.leaf_nodes trans_state_join_succ ;
    let root_nodes =
      init_stmt_trans trans_state source_range if_stmt_info.isi_init
        res_trans_cond_var.control.root_nodes
    in
    mk_trans_result (mk_fresh_void_exp_typ ())
      {empty_control with root_nodes; leaf_nodes= [join_node]}


  (** translate the optional init-statement of an [if] or [switch] statement so that it runs before
      [next_nodes]; return the root nodes of the whole sequence *)
  and init_stmt_trans trans_state source_range init_stmt_ptr_opt next_nodes =
    match init_stmt_ptr_opt with
    | None ->
        next_nodes
    | Some init_stmt_ptr ->
        let init_stmt = CAst_utils.get_stmt_exn init_stmt_ptr source_range in
        let res_trans_init =
          sub_statement_trans Procdesc.Node.CompoundStmt
            {trans_state with succ_nodes= next_nodes}
            init_stmt
        in
        res_trans_init.control.root_nodes


  and caseStmt_trans trans_state stmt_info case_stmt_list =
    let condition, body =
      match case_stmt_list with
      | [condition; body] ->
          (condition, body)
      | [condition; _rhs; body] ->
          (* ignore the [case lhs ... rhs: body] form, only support the [case condition: body] form *)
          (condition, body)
      | _ ->
          assert false
    in
    L.debug Capture Verbose "translating a caseStmt@\n" ;
    let body_trans_result = sub_statement_trans Procdesc.Node.CaseStmt trans_state body in
    L.debug Capture Verbose "result of translating a caseStmt: %a@\n" pp_control
      body_trans_result.control ;
    SwitchCase.add
      {condition= Case condition; stmt_info; root_nodes= body_trans_result.control.root_nodes} ;
    body_trans_result


  and defaultStmt_trans trans_state stmt_info default_stmt_list =
    let[@warning "-partial-match"] [body] = default_stmt_list in
    let body_trans_result = sub_statement_trans Procdesc.Node.CaseStmt trans_state body in
    (let open SwitchCase in
     add {condition= Default; stmt_info; root_nodes= body_trans_result.control.root_nodes} ) ;
    body_trans_result


  and switchStmt_trans trans_state stmt_info switch_stmt_info =
    (* overview: translate the body of the switch statement, which automatically collects the
       various cases at the same time, then link up the cases together and together with the switch
       condition variable *)
    let condition =
      CAst_utils.get_stmt_exn switch_stmt_info.Clang_ast_t.ssi_cond
        stmt_info.Clang_ast_t.si_source_range
    in
    let body =
      CAst_utils.get_stmt_exn switch_stmt_info.Clang_ast_t.ssi_body
        stmt_info.Clang_ast_t.si_source_range
    in
    let context = trans_state.context in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
    let trans_state' = {trans_state_pri with succ_nodes= []} in
    let res_trans_cond_tmp = instruction trans_state' condition in
    let switch_node =
      let node_kind = Procdesc.Node.Stmt_node SwitchStmt in
      Procdesc.create_node context.procdesc sil_loc node_kind res_trans_cond_tmp.control.instrs
    in
    List.iter
      ~f:(fun n' -> Procdesc.node_set_succs context.procdesc n' ~normal:[switch_node] ~exn:[])
      res_trans_cond_tmp.control.leaf_nodes ;
    let root_nodes =
      if not (List.is_empty res_trans_cond_tmp.control.root_nodes) then
        res_trans_cond_tmp.control.root_nodes
      else [switch_node]
    in
    let condition_exp, _ = res_trans_cond_tmp.return in
    let condition_result =
      { res_trans_cond_tmp with
        control= {res_trans_cond_tmp.control with root_nodes; leaf_nodes= [switch_node]} }
    in
    let variable_result =
      match switch_stmt_info.Clang_ast_t.ssi_cond_var with
      | None ->
          condition_result
      | Some variable ->
          declStmt_in_condition_trans trans_state variable condition_result
    in
    let trans_state_no_pri =
      if PriorityNode.own_priority_node trans_state_pri.priority stmt_info then
        {trans_state_pri with priority= Free}
      else trans_state_pri
    in
    let continuation' =
      let switch_exit_point = trans_state.succ_nodes in
      match trans_state.continuation with
      | Some cont ->
          Some {cont with break= switch_exit_point}
      | None ->
          Some {break= switch_exit_point; continue= []; return_temp= false}
    in
    let inner_trans_state = {trans_state_no_pri with continuation= continuation'} in
    let switch_cases, (_ : trans_result) =
      SwitchCase.in_switch_body ~f:(instruction inner_trans_state) body
    in
    (* The exporter proves coverage of the value domain, not just the named enumerators. *)
    let is_all_enum_values_covered = switch_stmt_info.Clang_ast_t.ssi_is_all_enum_values_covered in
    let is_all_enum_cases_covered = switch_stmt_info.Clang_ast_t.ssi_is_all_enum_cases_covered in
    let link_up_switch_cases (curr_succ_nodes, is_last_case) case =
      L.debug Capture Verbose "switch: curr_succ_nodes=[%a], linking case %a@\n"
        (Pp.semicolon_seq Procdesc.Node.pp)
        curr_succ_nodes SwitchCase.pp case ;
      let curr_succ_nodes =
        match (case : SwitchCase.t) with
        | {SwitchCase.condition= Case case_condition; stmt_info; root_nodes} ->
            (* create case prune nodes, link the then branch to [root_nodes], the else branch to
               [curr_succ_nodes] *)
            let trans_state_pri =
              PriorityNode.try_claim_priority_node inner_trans_state stmt_info
            in
            let res_trans_case_const = instruction trans_state_pri case_condition in
            let e_const, _ = res_trans_case_const.return in
            let sil_eq_cond = Exp.BinOp (Binop.Eq, condition_exp, e_const) in
            let sil_loc =
              CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
            in
            let true_prune_node =
              create_prune_node context.procdesc ~branch:true ~negate_cond:false sil_eq_cond
                res_trans_case_const.control.instrs sil_loc Sil.Ik_switch
            in
            Procdesc.node_set_succs context.procdesc true_prune_node ~normal:root_nodes ~exn:[] ;
            if is_last_case && is_all_enum_values_covered then
              (* return only the true branch as next roots because the false branch is infeasible *)
              [true_prune_node]
            else
              let if_kind =
                if is_last_case && is_all_enum_cases_covered then
                  (* a default would have come first and cleared [is_last_case], so the program
                     named every enumerator and wrote no edge out of the switch itself: this one is
                     the frontend's, taken only by a value outside the enumeration *)
                  Sil.Ik_switch_exhaustive_fallback
                else Sil.Ik_switch
              in
              let false_prune_node =
                create_prune_node context.procdesc ~branch:false ~negate_cond:true sil_eq_cond
                  res_trans_case_const.control.instrs sil_loc if_kind
              in
              Procdesc.node_set_succs context.procdesc false_prune_node ~normal:curr_succ_nodes
                ~exn:[] ;
              (* return prune nodes as next roots *)
              [true_prune_node; false_prune_node]
        | {SwitchCase.condition= Default; root_nodes} ->
            (* just return the [root_nodes] to be linked to the previous case's fallthrough *)
            root_nodes
      in
      (curr_succ_nodes, false)
    in
    let switch_cases =
      (* move the default case to the last in the list of cases, which is the first in
         [switch_cases] since the list is reversed by default *)
      let default, cases =
        List.partition_tf switch_cases ~f:(function
          | {SwitchCase.condition= Default} ->
              true
          | {SwitchCase.condition= Case _} ->
              false )
      in
      if is_all_enum_values_covered then
        (* when all enum cases covered, the default case is infeasible *)
        cases
      else default @ cases
    in
    let cases_root_nodes, _ =
      List.fold switch_cases ~init:(trans_state.succ_nodes, true) ~f:link_up_switch_cases
    in
    Procdesc.node_set_succs context.procdesc switch_node ~normal:cases_root_nodes ~exn:[] ;
    let top_nodes =
      init_stmt_trans trans_state stmt_info.Clang_ast_t.si_source_range
        switch_stmt_info.Clang_ast_t.ssi_init variable_result.control.root_nodes
    in
    mk_trans_result (mk_fresh_void_exp_typ ())
      {empty_control with root_nodes= top_nodes; leaf_nodes= []}


  and stmtExpr_trans trans_state source_range stmt_list =
    let stmt =
      extract_stmt_from_singleton stmt_list source_range "StmtExpr should have only one statement."
    in
    let trans_state' = {trans_state with priority= Free} in
    instruction trans_state' stmt


  and tryStmt_trans ({context= {procdesc; translation_unit_context= {source_file}}} as trans_state)
      ({Clang_ast_t.si_pointer= try_id; si_source_range} as stmt_info) stmts =
    (* a handler is translated in the context of the try, so a typeid there does not reach a handler
       of the same try; leaving a handler by an exception destroys its exception object, so the
       typeid does not reach the handler of an enclosing try either *)
    let translate_catch = function
      | `CXXCatchStmt (_, catch_body_stmts, _) ->
          (compoundStmt_trans {trans_state with bad_typeid_handler= None} catch_body_stmts).control
            .root_nodes
      | _ ->
          assert false
    in
    let catches_bad_typeid = function
      | `CXXCatchStmt (_, _, {Clang_ast_t.xcsi_variable= None}) ->
          true
      | `CXXCatchStmt (_, _, {Clang_ast_t.xcsi_variable= Some (Clang_ast_t.VarDecl (_, _, qt, _))})
        -> (
          let typ = CType_decl.qual_type_to_sil_type trans_state.context.CContext.tenv qt in
          let typ =
            match typ.Typ.desc with
            | Tptr (referenced, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
                referenced
            | _ ->
                typ
          in
          match typ.Typ.desc with
          | Tstruct name ->
              List.mem ~equal:String.equal
                ["std::bad_typeid"; "std::exception"]
                (Typ.Name.name_without_templates name)
          | _ ->
              false )
      | _ ->
          false
    in
    let rec is_destructible (typ : Typ.t) =
      match typ.desc with Tstruct _ -> true | Tarray {elt} -> is_destructible elt | _ -> false
    in
    (* what [inject_destructors] runs when the variable goes out of scope: its cleanup function, or
       the destructor of an object of class type *)
    let runs_code_when_destroyed {Clang_ast_t.di_attributes} qt =
      List.exists di_attributes ~f:(function `CleanupAttr _ -> true | _ -> false)
      || is_destructible (CType_decl.qual_type_to_sil_type trans_state.context.CContext.tenv qt)
    in
    let has_destructible_storage (decl : Clang_ast_t.decl) =
      match decl with
      | VarDecl (decl_info, _, qt, _) ->
          runs_code_when_destroyed decl_info qt
      | DecompositionDecl _ ->
          true
      | _ ->
          false
    in
    (* what translation evaluates under a statement: its children, and the default argument or
       default member initializer that it uses or the initializer of the elements that it does not
       list, which the AST keeps apart from the children *)
    let evaluated_children (stmt : Clang_ast_t.stmt) =
      let kept_apart =
        match stmt with
        | `CXXDefaultArgExpr (_, _, _, {Clang_ast_t.xdaei_init_expr= Some init})
        | `CXXDefaultInitExpr (_, _, _, {Clang_ast_t.xdaei_init_expr= Some init})
        | `InitListExpr (_, _, _, {Clang_ast_t.ilei_array_filler= Some init})
        | `CXXParenListInitExpr (_, _, _, {Clang_ast_t.ilei_array_filler= Some init}) ->
            [init]
        | _ ->
            []
      in
      kept_apart @ snd (Clang_ast_proj.get_stmt_tuple stmt)
    in
    (* Leaving the body for a handler would have to run what the body set up to run when its scopes
       end (the destructor of a local, catch parameter or temporary of class type, the cleanup
       function of a local) or leave a region that an exception cannot leave. The frontend does not
       translate that. The operands of the opaque values of an [ArrayInitLoopExpr] or a
       [PseudoObjectExpr] are not among its children, so these count as such regions. A typeid in
       a new-expression, a throw-expression or a handler is not sent to a handler: see their
       translation. *)
    let rec needs_cleanup (stmt : Clang_ast_t.stmt) =
      match stmt with
      | `ExprWithCleanups _
      | `CXXBindTemporaryExpr _
      | `MaterializeTemporaryExpr _
      | `LambdaExpr _
      | `BlockExpr _
      | `CapturedStmt _
      | `ObjCAtTryStmt _
      | `ObjCAtSynchronizedStmt _
      | `ObjCAutoreleasePoolStmt _
      | `SEHTryStmt _
      | `CoawaitExpr _
      | `CoyieldExpr _
      | `CoreturnStmt _
      | `ArrayInitLoopExpr _
      | `PseudoObjectExpr _ ->
          true
      | `DeclStmt (_, _, decls) when List.exists decls ~f:has_destructible_storage ->
          true
      | `CXXCatchStmt (_, _, {Clang_ast_t.xcsi_variable= Some decl})
        when has_destructible_storage decl ->
          true
      | _ ->
          List.exists (evaluated_children stmt) ~f:needs_cleanup
    in
    let return_destroys_something {Clang_ast_t.si_pointer} =
      CContext.StmtMap.find_opt si_pointer trans_state.context.CContext.vars_to_destroy
      |> Option.exists
           ~f:
             (List.exists ~f:(function
               | CContext.VarDecl (decl_info, _, qt, _) ->
                   runs_code_when_destroyed decl_info qt
               | CContext.DecompositionDecl _ | CContext.CXXTemporary _ ->
                   true ))
    in
    (* The handler is built only from statements and built-in operations that cannot throw, declares
       nothing that runs code when destroyed, and its returns destroy nothing: it calls no function,
       explicitly or implicitly, so no exception leaves it for a try around this one, and it leaves
       only by a return. *)
    let rec cannot_raise (stmt : Clang_ast_t.stmt) =
      ( match stmt with
        | `CompoundStmt _
        | `NullStmt _
        | `IfStmt _
        | `ParenExpr _
        | `DeclRefExpr _
        | `IntegerLiteral _
        | `FloatingLiteral _
        | `CharacterLiteral _
        | `StringLiteral _
        | `CXXBoolLiteralExpr _
        | `CXXNullPtrLiteralExpr _
        | `GNUNullExpr _
        | `ImplicitCastExpr _
        | `CStyleCastExpr _
        | `CXXStaticCastExpr _
        | `CXXConstCastExpr _
        | `CXXReinterpretCastExpr _
        | `CXXFunctionalCastExpr _
        | `UnaryOperator _
        | `BinaryOperator _
        | `CompoundAssignOperator _
        | `ConditionalOperator _
        | `MemberExpr _
        | `ArraySubscriptExpr _
        | `CXXThisExpr _
        | `UnaryExprOrTypeTraitExpr _
        | `ImplicitValueInitExpr _
        | `InitListExpr _
        | `CXXScalarValueInitExpr _ ->
            true
        | `DeclStmt (_, _, decls) ->
            not (List.exists decls ~f:has_destructible_storage)
        | `ReturnStmt (stmt_info, _) ->
            not (return_destroys_something stmt_info)
        | _ ->
            false )
      && List.for_all (evaluated_children stmt) ~f:cannot_raise
    in
    (* The frontend does not bind the exception parameter, so the handler receives the exception
       only when it has no parameter or a reference parameter that it never names. A parameter of
       class type would also be copied from the exception object and destroyed at the end. *)
    let rec names decl_pointer (stmt : Clang_ast_t.stmt) =
      match stmt with
      | `DeclRefExpr (_, _, _, {Clang_ast_t.drti_decl_ref= Some {Clang_ast_t.dr_decl_pointer}})
        when Int.equal dr_decl_pointer decl_pointer ->
          true
      | _ ->
          List.exists (evaluated_children stmt) ~f:(names decl_pointer)
    in
    let binds_nothing_read = function
      | `CXXCatchStmt (_, _, {Clang_ast_t.xcsi_variable= None}) ->
          true
      | `CXXCatchStmt
          ( _
          , handler_body
          , { Clang_ast_t.xcsi_variable=
                Some (Clang_ast_t.VarDecl ({Clang_ast_t.di_pointer}, _, qt, _)) } ) -> (
          let typ = CType_decl.qual_type_to_sil_type trans_state.context.CContext.tenv qt in
          match typ.Typ.desc with
          | Tptr (_, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
              not (List.exists handler_body ~f:(names di_pointer))
          | _ ->
              false )
      | _ ->
          false
    in
    let rec ends_in_return stmts =
      match List.last stmts with
      | Some (`ReturnStmt _) ->
          true
      | Some (`CompoundStmt (_, stmts)) ->
          ends_in_return stmts
      | _ ->
          false
    in
    match stmts with
    | try_body_stmt :: catch_stmts ->
        let try_loc =
          CLocation.location_of_source_range ~pick_location:`Start source_file si_source_range
        in
        let try_exit_node =
          Procdesc.create_node procdesc try_loc (Stmt_node CXXTry)
            [Metadata (TryExit {try_id; loc= try_loc})]
        in
        (* The std::bad_typeid thrown by a typeid of a null polymorphic glvalue in the body goes to
           the first handler that catches it, when there is one; otherwise to the handler of an
           enclosing try, as [trans_state] says. The frontend sends it there only when that handler
           reads no exception parameter, ends in a return, so that its path does not join the
           others again, and cannot raise, and when leaving the body runs nothing, which is checked
           once the body holds such a typeid. The handler of a constructor or destructor may rethrow
           implicitly. Otherwise no handler of this procedure receives it. *)
        let bad_typeid_handler =
          List.findi catch_stmts ~f:(fun _ catch_stmt -> catches_bad_typeid catch_stmt)
          |> Option.map ~f:(fun (index, catch_stmt) ->
              let procname = Procdesc.get_proc_name procdesc in
              let handler_body = snd (Clang_ast_proj.get_stmt_tuple catch_stmt) in
              let is_modelled =
                (not (Procname.is_constructor procname || Procname.is_destructor procname))
                && binds_nothing_read catch_stmt && ends_in_return handler_body
                && List.for_all handler_body ~f:cannot_raise
              in
              if is_modelled then Some (index, ref []) else None )
        in
        let body_trans_state =
          match bad_typeid_handler with
          | Some handler ->
              {trans_state with bad_typeid_handler= Option.map handler ~f:snd}
          | None ->
              trans_state
        in
        let try_trans_result =
          PriorityNode.force_sequential try_loc CXXTry trans_state stmt_info
            ~mk_first_opt:(fun _ _ ->
              Some
                (mk_trans_result (mk_fresh_void_exp_typ ())
                   {empty_control with instrs= [Metadata (TryEntry {try_id; loc= try_loc})]} ) )
            ~mk_second:(fun _ _ ->
              instruction {body_trans_state with succ_nodes= [try_exit_node]} try_body_stmt )
            ~mk_return:(fun ~fst:_ ~snd -> snd.return)
        in
        let catch_root_nodes_rev =
          List.fold catch_stmts ~init:[] ~f:(fun acc catch_stmt ->
              translate_catch catch_stmt :: acc )
        in
        (* no risk of duplicates because two catch blocks should never have the same root nodes
           (they have to be in different syntactic locations, after all!) *)
        let catch_start_nodes = List.concat catch_root_nodes_rev in
        (* [wire_bad_typeid_handlers] adds the edges once the procedure is translated *)
        ( match bad_typeid_handler with
        | Some (Some (index, typeid_results))
          when (not (List.is_empty !typeid_results)) && not (needs_cleanup try_body_stmt) ->
            let handler_root_nodes = List.nth_exn (List.rev catch_root_nodes_rev) index in
            let handlers = trans_state.context.CContext.bad_typeid_handlers in
            handlers := (!typeid_results, handler_root_nodes) :: !handlers
        | _ ->
            () ) ;
        let catch_entry_node =
          Procdesc.create_node procdesc try_loc (Stmt_node CXXTry)
            [Metadata (CatchEntry {try_id; loc= try_loc})]
        in
        let optional_catch =
          lazy
            ( match catch_stmts with
            | [`CXXCatchStmt (_, _, {Clang_ast_t.xcsi_variable= None})] ->
                true
            | [ `CXXCatchStmt
                  (_, _, {Clang_ast_t.xcsi_variable= Some (Clang_ast_t.VarDecl (_, _, qt, _))}) ]
              -> (
                let typ = CType_decl.qual_type_to_sil_type trans_state.context.CContext.tenv qt in
                let typ = match typ.Typ.desc with Tptr (pointee, _) -> pointee | _ -> typ in
                match typ.Typ.desc with
                | Tstruct name ->
                    String.equal (Typ.Name.name_without_templates name) "std::bad_optional_access"
                | _ ->
                    false )
            | _ ->
                false )
        in
        let optional_value callee =
          String.equal (Procname.get_method callee) "value"
          && Option.exists (Procname.get_class_type_name callee) ~f:(fun name ->
              String.equal (Typ.Name.name_without_templates name) "std::optional" )
        in
        let guarded_optional = ref Procdesc.NodeSet.empty in
        let visited = ref Procdesc.NodeSet.empty in
        let rec connect_reserve node =
          if
            (not (Procdesc.NodeSet.mem node !visited))
            && not (Procdesc.Node.equal node try_exit_node)
          then (
            visited := Procdesc.NodeSet.add node !visited ;
            if
              List.is_empty (Procdesc.Node.get_exn node)
              && Instrs.exists (Procdesc.Node.get_instrs node) ~f:(function
                | Call (_, Const (Cfun callee), _, _, _) ->
                    String.equal (Procname.get_method callee) "reserve"
                    && Option.exists (Procname.get_class_type_name callee) ~f:(fun name ->
                        String.equal (Typ.Name.name_without_templates name) "std::vector" )
                    || (optional_value callee && Lazy.force optional_catch)
                | _ ->
                    false )
            then (
              Procdesc.set_succs node ~normal:None ~exn:(Some [catch_entry_node]) ;
              if
                Instrs.exists (Procdesc.Node.get_instrs node) ~f:(function
                  | Call (_, Const (Cfun callee), _, _, _) ->
                      optional_value callee && Lazy.force optional_catch
                  | _ ->
                      false )
              then guarded_optional := Procdesc.NodeSet.add node !guarded_optional ) ;
            List.iter (Procdesc.Node.get_succs node) ~f:connect_reserve )
        in
        List.iter try_trans_result.control.root_nodes ~f:connect_reserve ;
        if not (Procdesc.NodeSet.is_empty !guarded_optional) then
          ignore
            (Procdesc.replace_instrs procdesc ~f:(fun node instr ->
                 match instr with
                 | Call (ret, Const (Cfun callee), args, loc, flags)
                   when Procdesc.NodeSet.mem node !guarded_optional && optional_value callee ->
                     Call
                       ( ret
                       , Const (Cfun callee)
                       , args
                       , loc
                       , {flags with cf_optional_value_caught= true} )
                 | _ ->
                     instr ) ) ;
        (* add catch block as exceptional successor to end of try block. not ideal, but we will at
           least reach the code in the catch block this way *)
        (* TODO (T28898377): instead, we should extend trans_state with a list of maybe-throwing
           blocks, and add transitions from those to the catch block instead *)
        if List.is_empty (Procdesc.Node.get_preds try_exit_node) then (
          (* Add exception edges forcibly when [try_exit_node] does not have a predecessor.  This
             can happen when the [try_body_stmt] ends with [return] always.  Note that [TryEntry]
             and [TryExit] may mismatch in this case. *)
          List.iter try_trans_result.control.leaf_nodes ~f:(fun leaf ->
              Procdesc.set_succs leaf ~normal:None ~exn:(Some [catch_entry_node]) ) ;
          Procdesc.remove_node procdesc try_exit_node )
        else
          Procdesc.set_succs try_exit_node ~normal:(Some trans_state.succ_nodes)
            ~exn:(Some [catch_entry_node]) ;
        Procdesc.set_succs catch_entry_node ~normal:(Some catch_start_nodes) ~exn:None ;
        let try_control = try_trans_result.control in
        {try_trans_result with control= {try_control with leaf_nodes= [try_exit_node]}}
    | _ ->
        (* try should always have a catch statement *)
        assert false


  and loop_instruction trans_state loop_kind stmt_info =
    let outer_continuation = trans_state.continuation in
    let context = trans_state.context in
    let succ_nodes = trans_state.succ_nodes in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let join_node = Procdesc.create_node context.procdesc sil_loc Join_node [] in
    let continuation = {break= succ_nodes; continue= [join_node]; return_temp= false} in
    (* set the flag to inform that we are translating a condition of a if *)
    let continuation_cond = mk_cond_continuation outer_continuation in
    let init_nodes, incr_nodes =
      match loop_kind with
      | Loops.For {init; increment} ->
          let trans_state' =
            {trans_state with succ_nodes= [join_node]; continuation= Some continuation}
          in
          let res_trans_init =
            exec_with_node_creation LoopIterInit ~f:instruction trans_state' init
          in
          let res_trans_incr =
            exec_with_node_creation LoopIterIncr ~f:instruction trans_state' increment
          in
          (Some res_trans_init.control.root_nodes, Some res_trans_incr.control.root_nodes)
      | _ ->
          (None, None)
    in
    let cond_stmt = Loops.get_cond loop_kind in
    let trans_state_cond = {trans_state with continuation= continuation_cond; succ_nodes= []} in
    let if_kind =
      match loop_kind with
      | Loops.For _ ->
          Sil.Ik_for
      | Loops.While _ ->
          Sil.Ik_while
      | Loops.DoWhile _ ->
          Sil.Ik_dowhile
    in
    let res_trans_cond = cond_trans ~if_kind ~negate_cond:false trans_state_cond cond_stmt in
    let res_trans_decl =
      match loop_kind with
      | Loops.For {decl_stmt} | Loops.While {decl_stmt= Some decl_stmt} ->
          declStmt_in_condition_trans trans_state decl_stmt res_trans_cond
      | Loops.While {decl_stmt= None} | Loops.DoWhile _ ->
          res_trans_cond
    in
    let body_succ_nodes =
      match loop_kind with
      | Loops.For _ ->
          Option.value_exn incr_nodes
      | Loops.While _ ->
          [join_node]
      | Loops.DoWhile _ ->
          res_trans_cond.control.root_nodes
    in
    let body_continuation =
      match loop_kind with
      | Loops.DoWhile _ ->
          {continuation with continue= res_trans_cond.control.root_nodes}
      | Loops.For _ ->
          {continuation with continue= Option.value_exn incr_nodes}
      | _ ->
          continuation
    in
    let res_trans_body =
      let trans_state_body =
        {trans_state with succ_nodes= body_succ_nodes; continuation= Some body_continuation}
      in
      sub_statement_trans Procdesc.Node.LoopBody trans_state_body (Loops.get_body loop_kind)
    in
    let join_succ_nodes =
      match loop_kind with
      | Loops.For _ | Loops.While _ ->
          res_trans_decl.control.root_nodes
      | Loops.DoWhile _ ->
          res_trans_body.control.root_nodes
    in
    (* Note: prune nodes are by contruction the res_trans_cond.control.leaf_nodes *)
    let prune_nodes_t, prune_nodes_f =
      List.partition_tf ~f:is_true_prune_node res_trans_cond.control.leaf_nodes
    in
    let prune_t_succ_nodes =
      match loop_kind with
      | Loops.For _ | Loops.While _ ->
          res_trans_body.control.root_nodes
      | Loops.DoWhile _ ->
          [join_node]
    in
    Procdesc.node_set_succs context.procdesc join_node ~normal:join_succ_nodes ~exn:[] ;
    List.iter
      ~f:(fun n -> Procdesc.node_set_succs context.procdesc n ~normal:prune_t_succ_nodes ~exn:[])
      prune_nodes_t ;
    List.iter
      ~f:(fun n -> Procdesc.node_set_succs context.procdesc n ~normal:succ_nodes ~exn:[])
      prune_nodes_f ;
    let root_nodes =
      match loop_kind with
      | Loops.For _ ->
          let init_nodes = Option.value_exn init_nodes in
          if List.is_empty init_nodes then [join_node] else init_nodes
      | Loops.While _ | Loops.DoWhile _ ->
          [join_node]
    in
    mk_trans_result (mk_fresh_void_exp_typ ())
      {empty_control with root_nodes; leaf_nodes= prune_nodes_f}


  and forStmt_trans trans_state ~init ~decl_stmt ~condition ~increment ~body stmt_info =
    let for_kind = Loops.For {init; decl_stmt; condition; increment; body} in
    loop_instruction trans_state for_kind stmt_info


  and whileStmt_trans trans_state ~decl_stmt ~condition ~body stmt_info =
    let while_kind = Loops.While {decl_stmt; condition; body} in
    loop_instruction trans_state while_kind stmt_info


  and doStmt_trans trans_state ~condition ~body stmt_info =
    let dowhile_kind = Loops.DoWhile {condition; body} in
    loop_instruction trans_state dowhile_kind stmt_info


  (** Iteration over collections

      [for (init; v : C) { body; }] is translated as:

      {[
        init;
        TypeC __range = C;
        for (__begin = __range.begin(), __end = __range.end();
             __begin != __end;
             ++__begin)
            {
              v = *__begin;
              loop_body;
            }
      ]} *)
  and cxxForRangeStmt_trans trans_state stmt_info stmt_list =
    let open Clang_ast_t in
    match stmt_list with
    | [ init
      ; iterator_decl
      ; begin_stmt
      ; end_stmt
      ; exit_cond
      ; increment
      ; assign_current_index
      ; loop_body ] ->
        (* do not use [stmt_info]'s pointer again because we use a pointer map to assign lists of
           variables to destruct to each statement and so re-using pointers can be problematic and
           lead to multiple destructions of the same variables *)
        let stmt_info = {stmt_info with si_pointer= CAst_utils.get_fresh_pointer ()} in
        let loop_body' = `CompoundStmt (stmt_info, [assign_current_index; loop_body]) in
        let null_stmt = `NullStmt (stmt_info, []) in
        let beginend_stmt = `CompoundStmt (stmt_info, [begin_stmt; end_stmt]) in
        let for_loop =
          `ForStmt (stmt_info, [beginend_stmt; null_stmt; exit_cond; increment; loop_body'])
        in
        (* the init-statement is a [NullStmt] when absent *)
        let init = if is_null_stmt init then [] else [init] in
        instruction trans_state (`CompoundStmt (stmt_info, init @ [iterator_decl; for_loop]))
    | _ ->
        assert false


  (** Fast iteration for collections

      [for (item_type item in items) { body }] is translated as

      {[
        NSEnumerator *enumerator = [items objectEnumerator];
        item_type item;
        while (item = [enumerator nextObject]) { body }
      ]} *)
  and objCForCollectionStmt_trans ({context= {procdesc}} as trans_state) item items body stmt_info =
    let open Clang_ast_t in
    match item with
    | `DeclRefExpr
        ( _
        , _
        , _
        , { drti_decl_ref=
              Some
                { dr_decl_pointer= item_pointer
                ; dr_name= Some item_ni
                ; dr_qual_type= Some item_qual_type } } )
    | `DeclStmt (_, _, [VarDecl ({di_pointer= item_pointer}, item_ni, item_qual_type, _)]) ->
        let enumerator_type =
          Ast_expressions.create_class_pointer_qual_type
            (Typ.Name.Objc.from_string CFrontend_config.nsenumerator_cl)
        in
        let enumerator_pointer = CAst_utils.get_fresh_pointer () in
        let enumerator_ni =
          let pvar = Pvar.mk_tmp "__enumerator_" (Procdesc.get_proc_name procdesc) in
          Ast_expressions.create_named_decl_info (Pvar.to_string pvar)
        in
        let enumerator_decl =
          let object_enumerator_objc_message_expr =
            Ast_expressions.create_obj_c_message_expr stmt_info enumerator_type
              CFrontend_config.object_enumerator [items]
          in
          let var_decl =
            VarDecl
              ( Ast_expressions.create_decl_info stmt_info enumerator_pointer
              , enumerator_ni
              , enumerator_type
              , { Ast_expressions.default_var_decl_info with
                  vdi_init_expr= Some object_enumerator_objc_message_expr } )
          in
          `DeclStmt (stmt_info, [object_enumerator_objc_message_expr], [var_decl])
        in
        let while_stmt =
          let item_expr =
            Ast_expressions.create_decl_ref_expr stmt_info item_pointer item_ni item_qual_type
          in
          let enumerator_expr =
            let enumerator_decl_ref_expr =
              Ast_expressions.create_decl_ref_expr stmt_info enumerator_pointer enumerator_ni
                enumerator_type
            in
            Ast_expressions.create_implicit_cast_expr stmt_info [enumerator_decl_ref_expr]
              enumerator_type `LValueToRValue
          in
          let next_object_call =
            Ast_expressions.create_obj_c_message_expr stmt_info enumerator_type
              CFrontend_config.next_object [enumerator_expr]
          in
          let cond =
            `BinaryOperator
              ( stmt_info
              , [item_expr; next_object_call]
              , {ei_qual_type= item_qual_type; ei_value_kind= `RValue; ei_object_kind= `Ordinary}
              , {boi_kind= `Assign} )
          in
          `WhileStmt (stmt_info, [cond; body])
        in
        instruction trans_state (`CompoundStmt (stmt_info, [enumerator_decl; item; while_stmt]))
    | _ ->
        L.debug Capture Medium "Couldn't translate ObjCForCollectionStmt properly: %s@\n"
          (Clang_ast_j.string_of_stmt_info stmt_info) ;
        mk_trans_result (mk_fresh_void_exp_typ ()) empty_control


  and initListExpr_array_trans trans_state stmt_info stmts var_exp field_typ =
    let lh_exp idx =
      let idx_exp = Exp.Const (Const.Cint (IntLit.of_int idx)) in
      Exp.Lindex (var_exp, idx_exp)
    in
    let init_field idx stmt =
      init_expr_trans trans_state (lh_exp idx, field_typ) stmt_info (Some stmt)
    in
    List.mapi ~f:init_field stmts


  (** Initialize with [array_filler] the elements of the array [var_exp] of type [array_typ] that
      follow its [nb_explicit] explicit initializers, translated as [explicit_inits]. *)
  and initListExpr_array_filler_trans trans_state stmt_info array_filler ~nb_explicit var_exp
      array_typ explicit_inits =
    match (array_filler, array_typ.Typ.desc) with
    | Some (`NoInitExpr _), _ ->
        (* the remaining elements keep the value of the object being updated *)
        explicit_inits
    | Some filler, Tarray {elt; length= Some length} -> (
        let nb_filled = IntLit.sub length (IntLit.of_int nb_explicit) in
        if IntLit.leq nb_filled IntLit.zero then explicit_inits
        else if IntLit.leq nb_filled (IntLit.of_int Config.clang_compound_literal_init_limit) then
          let fill i =
            let idx_exp = Exp.Const (Const.Cint (IntLit.of_int (nb_explicit + i))) in
            init_expr_trans trans_state (Exp.Lindex (var_exp, idx_exp), elt) stmt_info (Some filler)
          in
          explicit_inits @ List.init (IntLit.to_int_exn nb_filled) ~f:fill
        else
          match filler with
          | `ImplicitValueInitExpr (filler_stmt_info, _, _) ->
              (* too many elements to fill one by one: zero-initialize the whole array, which
                 [implicitValueInitExpr_trans] translates to a builtin call, before the explicit
                 initializers *)
              implicitValueInitExpr_trans
                {trans_state with var_exp_typ= Some (var_exp, array_typ)}
                filler_stmt_info
              :: explicit_inits
          | _ ->
              explicit_inits )
    | _ ->
        explicit_inits


  (** Initialize the whole array [var_exp] at once, leaving the value of its elements unknown. Used
      for an initializer list too long to translate element by element: the elements are *not* zero,
      so this must not be [BuiltinDecl.zero_initialization], whose name invites a model that would
      read a blob of non-zero data as zeros. *)
  and initListExpr_whole_array_trans trans_state stmt_info var_exp array_typ =
    let sil_loc =
      CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
        stmt_info
    in
    let ret_id = Ident.create_fresh Ident.knormal in
    let call_instr =
      Sil.Call
        ( (ret_id, StdTyp.void)
        , Const (Cfun BuiltinDecl.unknown_initialization)
        , [(var_exp, array_typ)]
        , sil_loc
        , CallFlags.default )
    in
    mk_trans_result (var_exp, array_typ) {empty_control with instrs= [call_instr]}


  and initListExpr_struct_trans trans_state stmt_info stmts init_expr_typ var_exp var_typ =
    let context = trans_state.context in
    let tenv = context.tenv in
    let tname = match init_expr_typ.Typ.desc with Tstruct tname -> tname | _ -> assert false in
    let field_exps, supers =
      match Tenv.lookup tenv tname with
      | Some {fields; supers} ->
          ( List.map fields ~f:(fun {Struct.name= fieldname; typ= fieldtype} ->
                ( Exp.Lfield ({exp= var_exp; is_implicit= false}, fieldname, init_expr_typ)
                , fieldtype ) )
          , supers )
      | None ->
          assert false
    in
    let init_field field_exp_typ stmt =
      init_expr_trans trans_state field_exp_typ stmt_info (Some stmt)
    in
    let own_field_exps =
      match supers with
      | _ :: _ :: _ ->
          List.filter field_exps ~f:(function
            | Exp.Lfield (_, fieldname, _), _ ->
                Typ.Name.equal (Fieldname.get_class_name fieldname) tname
            | _ ->
                false )
      | _ ->
          []
    in
    match (supers, stmts) with
    | [super], stmt :: stmts when List.length field_exps >= List.length stmts ->
        (* When [var_typ] has a super class, the lengths of [field_exps] and [stmts] can be
           different.

           - [field_exps] contains all fields including that of the super class, e.g.
             [\[SuperClass.fld1; SuperClass.fld2; CurrentClass.fld1; CurrentClass.fld2\]].

           - On the other hand, [stmts] contains one [stmt] for initializing the super class
             fields, e.g. [\[init_super_class_fields; init_fld1; init_fld2\]]. *)
        let res_super =
          if Int.equal (List.length field_exps) (List.length stmts) then
            (* There is no fields left to initialize. *)
            []
          else if Option.is_none (Tenv.lookup tenv super) then
            (* If there is no information of the super type in tenv, give up the translation. This
               can happen when the super class is declared in a deep header chain. *)
            []
          else
            [ init_expr_trans ~is_declare_variable:false trans_state
                (var_exp, Typ.mk (Tstruct super))
                stmt_info (Some stmt) ]
        in
        let field_exps = List.drop field_exps (List.length field_exps - List.length stmts) in
        res_super @ List.map2_exn field_exps stmts ~f:init_field
    | (_ :: _ :: _ as supers), stmts
      when Int.equal (List.length stmts) (List.length supers + List.length own_field_exps)
           && List.for_all supers ~f:(fun super -> Option.is_some (Tenv.lookup tenv super)) ->
        (* Aggregate initializers name direct bases before fields. Translating the bases as
           independent statements loses their destination and can leave disconnected CFG nodes
           when a base initializer materializes a lambda. Return each initializer's controls for
           the parent to compose, as for ordinary fields. Inherited fields are initialized by
           their base, not again by the derived aggregate. *)
        let base_stmts, field_stmts = List.split_n stmts (List.length supers) in
        let base_results =
          List.map2_exn supers base_stmts ~f:(fun super stmt ->
              init_expr_trans ~is_declare_variable:false trans_state
                (var_exp, Typ.mk (Tstruct super))
                stmt_info (Some stmt) )
        in
        base_results @ List.map2_exn own_field_exps field_stmts ~f:init_field
    | [], stmts when Int.equal (List.length field_exps) (List.length stmts) ->
        List.map2_exn field_exps stmts ~f:init_field
    | [], [stmt] when Typ.Name.is_union tname ->
        (* A union aggregate initializes exactly one member. Initializing [var_exp] stores at the
           union's base, so a read that goes through the member name addresses a different path
           and never sees the value. Clang's chosen member is not exported, so recover it from the
           initializer's type: it is the one member that type can initialize. *)
        let init_typ =
          match Clang_ast_proj.get_expr_tuple stmt with
          | Some (_, _, {Clang_ast_t.ei_qual_type}) ->
              Some (CType_decl.qual_type_to_sil_type tenv ei_qual_type)
          | None ->
              None
        in
        let initializes_field (field_typ : Typ.t) (init_typ : Typ.t) =
          match (field_typ.desc, init_typ.desc) with
          | Tstruct field_name, Tstruct init_name ->
              Typ.Name.equal field_name init_name
          | _ ->
              Typ.equal field_typ init_typ
        in
        let matching_fields =
          match init_typ with
          | Some init_typ ->
              List.filter field_exps ~f:(fun (_, field_typ) -> initializes_field field_typ init_typ)
          | None ->
              []
        in
        (* Only act when exactly one member can be the target. Two members of the same type, or an
           initializer whose type we cannot read, stay on the previous translation. *)
        if Int.equal (List.length matching_fields) 1 then
          List.map matching_fields ~f:(fun field_exp_typ -> init_field field_exp_typ stmt)
        else (
          L.debug Capture Medium
            "union initListExpr for %a: %d of %d members match the initializer type, keeping the \
             base initialization@\n"
            Typ.Name.pp tname (List.length matching_fields) (List.length field_exps) ;
          [init_expr_trans trans_state (var_exp, var_typ) stmt_info (Some stmt)] )
    | [], [stmt] ->
        (* A single initializer for a type with several fields, where the type is not a union. *)
        [init_expr_trans trans_state (var_exp, var_typ) stmt_info (Some stmt)]
    | _, _ ->
        (* This happens with some braced-init-list for instance; translate each sub-statement so
           as not to lose instructions (we might even get the translation right) *)
        L.debug Capture Medium
          "couldn't translate initListExpr properly: list lengths do not match:@\n\
          \  field_exps is %d: [%a]@\n\
          \  stmts      is %d: [%a]@\n"
          (List.length field_exps)
          (Pp.seq ~sep:"," (Pp.pair ~fst:Exp.pp ~snd:(Typ.pp Pp.text)))
          field_exps (List.length stmts)
          (Pp.seq ~sep:"," (Pp.of_string ~f:Clang_ast_proj.get_stmt_kind_string))
          stmts ;
        let control, _ = instructions Procdesc.Node.InitListExp trans_state stmts in
        [mk_trans_result (var_exp, var_typ) control]


  and initListExpr_builtin_trans trans_state stmt_info stmts var_exp var_typ =
    match stmts with
    | [stmt] ->
        [ init_expr_trans ~is_declare_variable:false trans_state (var_exp, var_typ) stmt_info
            (Some stmt) ]
    | _ ->
        CFrontend_errors.unimplemented __POS__ stmt_info.Clang_ast_t.si_source_range
          "InitListExpression for var %a type %a with multiple init statements" Exp.pp var_exp
          (Typ.pp_full Pp.text) var_typ


  and initListExpr_trans ({context= {tenv}} as trans_state) stmt_info expr_info stmts array_filler
      ~is_whole_array_initialization =
    match get_transparent_init_list_elem tenv expr_info stmts with
    | Some stmt ->
        instruction trans_state stmt
    | None ->
        initListExpr_trans_aux trans_state stmt_info expr_info stmts array_filler
          ~is_whole_array_initialization


  (** Vector types are translated to [void] but their elements are accessed like array elements, see
      [arraySubscriptExpr_trans]. Clang converts each initializer to the element type; the elements
      without an initializer are zero but are left unknown as the number of elements is not
      exported. *)
  and initListExpr_vector_trans ({context= {tenv}} as trans_state) stmt_info stmts var_exp =
    List.mapi stmts ~f:(fun idx stmt ->
        let elt_exp = Exp.Lindex (var_exp, Exp.Const (Const.Cint (IntLit.of_int idx))) in
        let elt_typ =
          Clang_ast_proj.get_expr_tuple stmt
          |> Option.value_map ~default:StdTyp.void ~f:(fun (_, _, expr_info) ->
              CType_decl.get_type_from_expr_info expr_info tenv )
        in
        init_expr_trans trans_state (elt_exp, elt_typ) stmt_info (Some stmt) )


  (** InitListExpr (or C++20 CXXParenListInitExpr, whose children clang lays out the same way) can
      have following meanings:

      - initialize all record fields
      - initialize array
      - initialize vector elements
      - initialize primitive type (int/flaot/pointer/...)
      - perform zero initalization -
        {:http://en.cppreference.com/w/cpp/language/zero_initialization} Decision which case happens
        is based on the type of the InitListExpr *)
  and initListExpr_trans_aux ({context= {tenv}} as trans_state) stmt_info
      ({Clang_ast_t.ei_qual_type} as expr_info) stmts array_filler ~is_whole_array_initialization =
    let var_exp, var_typ =
      match trans_state.var_exp_typ with
      | Some var_exp_typ ->
          var_exp_typ
      | None ->
          create_var_exp_tmp_var trans_state expr_info ~var_name:"SIL_init_list__"
            ~clang_pointer:stmt_info.Clang_ast_t.si_pointer
    in
    if (not is_whole_array_initialization) && List.is_empty stmts && Option.is_none array_filler
    then
      (* perform zero initialization of a primitive type; a record with fields has
         ImplicitValueInitExpr nodes and an array type an array filler, so the only record left
         here is one without a single field, whose storage is already in its final state. The
         value of such a record is its address: a zero would be read as a null one. *)
      let return_exp, initd_exps =
        match Exp.zero_of_type var_typ with
        | None when Typ.is_struct var_typ ->
            (var_exp, [var_exp])
        | zero_opt ->
            (Option.value zero_opt ~default:Exp.zero, [])
      in
      mk_trans_result (return_exp, var_typ) {empty_control with initd_exps}
    else
      let sil_loc =
        CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
          stmt_info
      in
      let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
      let init_stmt_info =
        {stmt_info with Clang_ast_t.si_pointer= CAst_utils.get_fresh_pointer ()}
      in
      let is_vector stmt =
        Clang_ast_proj.get_expr_tuple stmt
        |> Option.exists ~f:(fun (_, _, {Clang_ast_t.ei_qual_type}) ->
            CType.is_vector_type ei_qual_type )
      in
      let init_expr_typ = CType_decl.qual_type_to_sil_type tenv ei_qual_type in
      let all_res_trans =
        match init_expr_typ.Typ.desc with
        | Tarray {elt} ->
            let nb_explicit = List.length stmts in
            if
              is_whole_array_initialization
              || nb_explicit > max_unrolled_init_list_elements
                 && List.for_all stmts ~f:is_literal_init_element
            then
              (* the array filler, if any, initializes elements this already covers *)
              [initListExpr_whole_array_trans trans_state_pri init_stmt_info var_exp init_expr_typ]
            else
              initListExpr_array_trans trans_state_pri init_stmt_info stmts var_exp elt
              |> initListExpr_array_filler_trans trans_state_pri init_stmt_info array_filler
                   ~nb_explicit var_exp init_expr_typ
        | Tstruct _ ->
            initListExpr_struct_trans trans_state_pri init_stmt_info stmts init_expr_typ var_exp
              var_typ
        | Tint _ | Tfloat _ | Tptr _ ->
            initListExpr_builtin_trans trans_state_pri init_stmt_info stmts var_exp var_typ
        | Tvoid when CType.is_vector_type ei_qual_type && not (List.exists stmts ~f:is_vector) ->
            trans_state.context.has_unmodeled_init_list := true ;
            initListExpr_vector_trans trans_state_pri init_stmt_info stmts var_exp
        | _ -> (
            trans_state.context.has_unmodeled_init_list := true ;
            (* types that are not modeled, e.g. member pointers or complex numbers, and vectors
               initialized from vectors: [v = {w}] is [v = w], and only OpenCL and HLSL can
               concatenate vectors, whose elements then have unknown positions *)
            match stmts with
            | [_] ->
                initListExpr_builtin_trans trans_state_pri init_stmt_info stmts var_exp var_typ
            | _ ->
                let control, _ =
                  instructions Procdesc.Node.InitListExp
                    {trans_state_pri with var_exp_typ= None}
                    stmts
                in
                [mk_trans_result (var_exp, var_typ) control] )
      in
      (* the value of a list of a type SIL holds by value, [T{x}], is the value it initializes, not
         the address of the temporary holding it: [T{1} << n] shifts a one, not an address. A
         caller that passed a destination reads the value out of it itself. *)
      let all_res_trans, return =
        match init_expr_typ.Typ.desc with
        | (Tint _ | Tfloat _ | Tptr _) when Option.is_none trans_state.var_exp_typ ->
            let deref_instr, deref_exp = dereference_var_sil (var_exp, var_typ) sil_loc in
            ( all_res_trans
              @ [mk_trans_result (deref_exp, var_typ) {empty_control with instrs= [deref_instr]}]
            , (deref_exp, var_typ) )
        | _ ->
            (all_res_trans, (var_exp, var_typ))
      in
      let res_trans =
        PriorityNode.compute_results_to_parent trans_state_pri sil_loc InitListExp stmt_info ~return
          all_res_trans
      in
      {res_trans with control= {res_trans.control with initd_exps= [var_exp]}}


  (** [ArrayInitLoopExpr] initializes an array from another array element by element, for instance
      an array member in an implicit copy or move constructor, or an array captured by value in a
      lambda. Its first child is an [OpaqueValueExpr] for the source array and its second child
      initializes one element, with [ArrayInitIndexExpr] standing for the index of that element.
      Arrays for which [CStructUtils.unrolled_copy_length] is [None] are not initialized. *)
  and arrayInitLoopExpr_trans ({context= {tenv}} as trans_state) stmt_info expr_info stmts =
    let array_typ = CType_decl.get_type_from_expr_info expr_info tenv in
    let dest = Option.map trans_state.var_exp_typ ~f:fst in
    match (stmts, array_typ.Typ.desc, CStructUtils.unrolled_copy_length tenv ?dest array_typ) with
    | ( [`OpaqueValueExpr (_, _, _, {Clang_ast_t.ovei_source_expr= Some source_stmt}); elt_stmt]
      , Tarray {elt= elt_typ}
      , Some length ) ->
        let var_exp, var_typ =
          match trans_state.var_exp_typ with
          | Some var_exp_typ ->
              var_exp_typ
          | None ->
              create_var_exp_tmp_var trans_state expr_info ~var_name:"SIL_array_init_loop__"
                ~clang_pointer:stmt_info.Clang_ast_t.si_pointer
        in
        let sil_loc =
          CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
            stmt_info
        in
        let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
        (* translate the source in the current state as it can refer to the opaque value and index
           of an enclosing [ArrayInitLoopExpr] in the case of multi-dimensional arrays *)
        let source_res_trans =
          instruction {trans_state_pri with succ_nodes= []; var_exp_typ= None} source_stmt
        in
        let init_stmt_info =
          {stmt_info with Clang_ast_t.si_pointer= CAst_utils.get_fresh_pointer ()}
        in
        let init_elt idx =
          let idx_exp = Exp.int (IntLit.of_int idx) in
          let trans_state_elt =
            { trans_state_pri with
              opaque_exp= Some source_res_trans.return
            ; array_init_index= Some idx_exp }
          in
          init_expr_trans ~is_declare_variable:false trans_state_elt
            (Exp.Lindex (var_exp, idx_exp), elt_typ)
            init_stmt_info (Some elt_stmt)
        in
        let elts_res_trans = List.map (CGeneral_utils.list_range 0 (length - 1)) ~f:init_elt in
        let res_trans =
          PriorityNode.compute_results_to_parent trans_state_pri sil_loc InitListExp stmt_info
            ~return:(var_exp, var_typ)
            (source_res_trans :: elts_res_trans)
        in
        {res_trans with control= {res_trans.control with initd_exps= [var_exp]}}
    | _ ->
        no_op_trans trans_state.succ_nodes


  and init_dynamic_array trans_state array_exp_typ array_stmt_info dynlength_stmt_pointer =
    let dynlength_stmt = IInt.Hash.find ClangPointers.pointer_stmt_table dynlength_stmt_pointer in
    let dynlength_stmt_info, _ = Clang_ast_proj.get_stmt_tuple dynlength_stmt in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state array_stmt_info in
    let dynlength_trans_result = instruction trans_state_pri dynlength_stmt in
    let dynlength_exp_typ = dynlength_trans_result.return in
    let sil_loc =
      CLocation.location_of_stmt_info trans_state_pri.context.translation_unit_context.source_file
        dynlength_stmt_info
    in
    let ret_id_typ, ret_exp_typ = mk_fresh_void_return () in
    let call_instr =
      let call_exp = Exp.Const (Const.Cfun BuiltinDecl.__set_array_length) in
      let actuals = [array_exp_typ; dynlength_exp_typ] in
      Sil.Call (ret_id_typ, call_exp, actuals, sil_loc, CallFlags.default)
    in
    let call_trans_control = {empty_control with instrs= [call_instr]} in
    PriorityNode.compute_controls_to_parent trans_state_pri sil_loc InitializeDynamicArrayLength
      dynlength_stmt_info
      [dynlength_trans_result.control; call_trans_control]
    |> mk_trans_result ret_exp_typ


  and init_expr_trans_aux ~is_structured_binding trans_state var_exp_typ var_stmt_info init_expr =
    (* For init expr, translate how to compute it and assign to the var *)
    let var_exp, var_typ = var_exp_typ in
    let cstruct_name_opt =
      match var_typ.Typ.desc with
      | Tstruct (CStruct _ as struct_name) ->
          Some struct_name
      | _ ->
          None
    in
    let context = trans_state.context in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file var_stmt_info
    in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state var_stmt_info in
    (* if ie is a block the translation need to be done
       with the block special cases by exec_with_block_priority *)
    let res_trans_ie =
      let trans_state' = {trans_state_pri with succ_nodes= []; var_exp_typ= Some var_exp_typ} in
      let instruction' = exec_with_glvalue_as_reference instruction in
      let init_expr =
        match init_expr with
        | `ImplicitCastExpr (_, [init_expr], _, _, _) when Option.is_some cstruct_name_opt ->
            init_expr
        | _ ->
            init_expr
      in
      exec_with_block_priority_exception instruction' trans_state' init_expr var_stmt_info
    in
    L.debug Capture Verbose "init expr result: %a@\n" pp_control res_trans_ie.control ;
    let assign_trans_control_opt =
      if
        (* variable might be initialized already - do nothing in that case*)
        List.exists ~f:(Exp.equal var_exp) res_trans_ie.control.initd_exps
      then (
        L.debug Capture Verbose "Sub-expr already initialized %a@\n" Exp.pp var_exp ;
        (* If no node is going to be created for the sub-expr instructions and no node is created
           for initializing [var_exp] then [compute_controls_to_parent] is not going to connect the
           translation of the sub-expression to the [trans_state.succ_nodes] so do it ourselves
           here. Maybe that's a bug in [compute_controls_to_parent] though. *)
        if List.is_empty res_trans_ie.control.instrs then
          List.iter res_trans_ie.control.leaf_nodes ~f:(fun node ->
              Procdesc.node_set_succs context.procdesc node ~normal:trans_state.succ_nodes ~exn:[] ) ;
        None )
      else
        let ((sil_e1', ie_typ) as sil_e1'_typ) = res_trans_ie.return in
        L.debug Capture Verbose "Sub-expr did not initialize %a, initializing with %a@\n" Exp.pp
          var_exp Exp.pp sil_e1' ;
        let instrs =
          if is_structured_binding then
            [ Sil.Call
                ( mk_fresh_void_id_typ ()
                , Const (Cfun BuiltinDecl.__infer_structured_binding)
                , [var_exp_typ; sil_e1'_typ]
                , sil_loc
                , CallFlags.default ) ]
          else
            match cstruct_name_opt with
            | Some struct_name ->
                CStructUtils.struct_copy context.CContext.tenv sil_loc var_exp sil_e1' ~typ:var_typ
                  ~struct_name
            | None ->
                [Sil.Store {e1= var_exp; typ= ie_typ; e2= sil_e1'; loc= sil_loc}]
        in
        Some {empty_control with instrs}
    in
    let all_res_trans = res_trans_ie.control :: Option.to_list assign_trans_control_opt in
    L.debug Capture Verbose "sending init_expr_trans results to parent@\n" ;
    let control =
      PriorityNode.compute_controls_to_parent trans_state_pri sil_loc DeclStmt var_stmt_info
        all_res_trans
    in
    mk_trans_result var_exp_typ control


  and init_expr_trans ?(is_declare_variable = true) ?(is_structured_binding = false) trans_state
      var_exp_typ ?qual_type var_stmt_info init_expr_opt =
    L.debug Capture Verbose "init_expr_trans %b %a %a <?qual_type> <stmt_info> %a@\n"
      is_declare_variable pp_trans_state trans_state
      (Pp.pair ~fst:Exp.pp ~snd:(Typ.pp Pp.text_break))
      var_exp_typ
      (Pp.option (Pp.of_string ~f:Clang_ast_proj.get_stmt_kind_string))
      init_expr_opt ;
    match init_expr_opt with
    | None -> (
      match Option.bind qual_type ~f:(fun qt -> CAst_utils.get_type qt.Clang_ast_t.qt_type_ptr) with
      | Some (Clang_ast_t.VariableArrayType (_, _, stmt_pointer)) ->
          (* Set the dynamic length of the variable length array. Variable length array cannot
             have an initialization expression. *)
          init_dynamic_array trans_state var_exp_typ var_stmt_info stmt_pointer
      | _ ->
          (* Nothing to do if no init expression and not a variable length array *)
          mk_trans_result var_exp_typ {empty_control with root_nodes= trans_state.succ_nodes} )
    | Some init_expr ->
        let sil_loc =
          CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
            var_stmt_info
        in
        (* force a node creation to place the [VariableLifetimeBegins] instruction before the
           execution of the instructions needed for the initializer, but only if the initializer
           created some nodes, to avoid having the [VariableLifetimeBegins] instruction ending up
           *after* the initialization CFG fragment, as it could itself modify the variable (which
           would then be undone by the [VariableLifetimeBegins] instruction!); otherwise, just
           return the instructions together *)
        PriorityNode.force_sequential sil_loc DeclStmt trans_state var_stmt_info
          ~mk_first_opt:(fun _trans_state _stmt_info ->
            match var_exp_typ with
            | Exp.Lvar pvar, var_typ when is_declare_variable ->
                (* Do not add duplicated variable declaration when we translate InitListExpr
                   as it will be added in the translation of DeclStmt *)
                (* TODO: we shouldn't add that for global variables? *)
                Some
                  (mk_trans_result var_exp_typ
                     { empty_control with
                       instrs=
                         [ Sil.Metadata
                             (VariableLifetimeBegins
                                { pvar
                                ; typ= var_typ
                                ; loc= sil_loc
                                ; is_cpp_structured_binding= is_structured_binding } ) ] } )
            | _ ->
                None )
          ~mk_second:(fun trans_state stmt_info ->
            init_expr_trans_aux ~is_structured_binding trans_state var_exp_typ stmt_info init_expr )
          ~mk_return:(fun ~fst:_ ~snd -> snd.return)


  and collect_all_decl trans_state var_decls next_nodes stmt_info : trans_result =
    let open Clang_ast_t in
    let context = trans_state.context in
    let procdesc = context.CContext.procdesc in
    let procname = Procdesc.get_proc_name procdesc in
    let do_var_dec var_decl qual_type (vdi : Clang_ast_t.var_decl_info) next_node trans_state =
      let pvar = CVar_decl.sil_var_of_decl context var_decl procname in
      let typ, is_structured_binding, init_expr =
        match var_decl with
        | BindingDecl (_, _, _, binding_info) -> (
            let typ =
              CType_decl.structured_binding_var_typ context.CContext.tenv qual_type binding_info
            in
            match CAst_utils.get_structured_binding qual_type binding_info with
            | Some (BindingTemporary {init}) ->
                (typ, false, Some init)
            | Some BindingAlias ->
                (typ, true, vdi.vdi_init_expr)
            | _ ->
                (typ, false, vdi.vdi_init_expr) )
        | _ ->
            ( CType_decl.qual_type_to_sil_type context.CContext.tenv qual_type
            , false
            , vdi.vdi_init_expr )
      in
      CVar_decl.add_var_to_locals procdesc var_decl typ pvar ;
      let trans_state = {trans_state with succ_nodes= next_node} in
      let var_exp_typ = (Exp.Lvar pvar, typ) in
      (* Do not translate the initialization of static locals: to accurately represent the
         semantics we need to only run the initialization once at "program start" (or run it once
         at some point).  A constant initializer is the exception.  It runs before any code does,
         it cannot observe or be observed by anything, and it computes the same value every time,
         so translating it where the declaration appears gives the variable its value without
         claiming anything false about when it was assigned.  Without it the fields of a local
         [static constexpr] table read as unknown, while the same table at namespace scope is
         known through its initializer procedure. *)
      let is_constant_initialized =
        vdi.vdi_is_constexpr || (Typ.is_const typ.Typ.quals && vdi.vdi_is_init_expr_cxx11_constant)
      in
      (* The initialiser is not translated, but it does read the locals its expression names, on
         whichever pass runs it. Record those reads, or a local a static local's initialiser is the
         only reader of looks written and never read, and liveness calls its store dead. A load
         says only that the value may be read here, which is true; it says nothing about when the
         initialisation happens, which is the false claim translating the initialiser would make.
         The atomic compare-exchange branches use the same device for the same reason. *)
      let static_local_initialiser_reads () =
        match init_expr with
        | None ->
            []
        | Some init_expr ->
            let rec decl_refs acc stmt =
              let acc =
                match (stmt : Clang_ast_t.stmt) with
                | `DeclRefExpr (_, _, expr_info, {drti_decl_ref= Some ({dr_kind= `Var} as dr)}) ->
                    (dr, expr_info) :: acc
                | _ ->
                    acc
              in
              match stmt with
              | `LambdaExpr _ | `BlockExpr _ ->
                  (* the body of a lambda or a block is a different procedure, and its locals are
                     not this frame's: descending would name variables that do not exist here *)
                  acc
              | _ ->
                  let _, children = Clang_ast_proj.get_stmt_tuple stmt in
                  List.fold children ~init:acc ~f:decl_refs
            in
            let sil_loc =
              CLocation.location_of_stmt_info context.CContext.translation_unit_context.source_file
                stmt_info
            in
            decl_refs [] init_expr |> List.rev
            |> List.filter_map ~f:(fun (dr, {Clang_ast_t.ei_qual_type}) ->
                let read_pvar =
                  CVar_decl.sil_var_of_decl_ref context stmt_info.Clang_ast_t.si_source_range dr
                    procname
                in
                (* the static itself is a global, and so is anything else the initialiser
                      names that does not belong to this frame: neither can be a dead store here *)
                if Pvar.is_global read_pvar then None
                else
                  let read_typ =
                    CType_decl.qual_type_to_sil_type context.CContext.tenv ei_qual_type
                  in
                  Some
                    (Sil.Load
                       { id= Ident.create_fresh Ident.knormal
                       ; e= Exp.Lvar read_pvar
                       ; typ= read_typ
                       ; loc= sil_loc } ) )
      in
      if vdi.vdi_is_static_local && not is_constant_initialized then
        match static_local_initialiser_reads () with
        | [] ->
            mk_trans_result var_exp_typ {empty_control with root_nodes= trans_state.succ_nodes}
        | instrs ->
            let sil_loc =
              CLocation.location_of_stmt_info context.CContext.translation_unit_context.source_file
                stmt_info
            in
            let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
            PriorityNode.compute_results_to_parent trans_state_pri sil_loc DeclStmt stmt_info
              ~return:var_exp_typ
              [mk_trans_result var_exp_typ {empty_control with instrs}]
      else
        init_expr_trans ~is_structured_binding trans_state var_exp_typ ~qual_type stmt_info
          init_expr
    in
    let aux_var res_trans_tl var_decl qt vdi =
      (* Var are defined when procdesc is created, here we only take care of initialization *)
      let root_nodes_tl, instrs_tl, initd_exps_tl, markers_tl =
        match res_trans_tl with
        | None ->
            (next_nodes, [], [], [])
        | Some {control= {root_nodes; instrs; initd_exps; cxx_temporary_markers_set}} ->
            (root_nodes, instrs, initd_exps, cxx_temporary_markers_set)
      in
      let res_trans_tmp = do_var_dec var_decl qt vdi root_nodes_tl trans_state in
      L.debug Capture Verbose "res_trans_tmp.control=%a@\n" pp_control res_trans_tmp.control ;
      (* keep the last return and leaf_nodes from the list *)
      let return, leaf_nodes =
        match res_trans_tl with
        | None ->
            (res_trans_tmp.return, res_trans_tmp.control.leaf_nodes)
        | Some {return; control= {leaf_nodes}} ->
            (return, leaf_nodes)
      in
      Some
        (mk_trans_result return
           { root_nodes= res_trans_tmp.control.root_nodes
           ; leaf_nodes
           ; instrs= res_trans_tmp.control.instrs @ instrs_tl
           ; initd_exps= res_trans_tmp.control.initd_exps @ initd_exps_tl
           ; cxx_temporary_markers_set= res_trans_tmp.control.cxx_temporary_markers_set @ markers_tl
           } )
    in
    let rec aux : decl list -> trans_result option = function
      | [] ->
          None
      | ( ( VarDecl (_, _, qt, vdi)
          | BindingDecl (_, _, qt, {binding_var= Some vdi})
          | VarTemplateSpecializationDecl (_, _, _, qt, vdi) ) as var_decl )
        :: var_decls' ->
          let res_trans_tl = aux var_decls' in
          aux_var res_trans_tl var_decl qt vdi
      | (DecompositionDecl (_, _, qt, vdi, list) as var_decl) :: var_decls' ->
          let res_trans_tl = aux (list @ var_decls') in
          aux_var res_trans_tl var_decl qt vdi
      | _ :: var_decls' ->
          (* Here we can get also record declarations or typedef declarations, which are dealt with
             somewhere else.  We just handle the variables here. *)
          aux var_decls'
    in
    match aux var_decls with
    | Some trans_result ->
        trans_result
    | None ->
        mk_trans_result (mk_fresh_void_exp_typ ()) {empty_control with root_nodes= next_nodes}


  (* stmt_list is ignored because it contains the same instructions as *)
  (* the init expression. We use the latter info.                      *)
  and declStmt_trans trans_state decl_list stmt_info : trans_result =
    let succ_nodes = trans_state.succ_nodes in
    match (decl_list : Clang_ast_t.decl list) with
    | VarDecl _ :: _
    | VarTemplateSpecializationDecl _ :: _
    | CXXRecordDecl _ :: _
    | BindingDecl _ :: _
    | DecompositionDecl _ :: _
    | RecordDecl _ :: _
    | EnumDecl _ :: _
    | FunctionDecl _ :: _ ->
        (* record, enum and function declarations can be followed by variable declarations, eg
           [enum E { A } e = A;] or [int f(void), x = 3;] *)
        collect_all_decl trans_state decl_list succ_nodes stmt_info
    | ( LabelDecl _
      | NamespaceAliasDecl _
      | StaticAssertDecl _
      | TypedefDecl _
      | TypeAliasDecl _
      | UsingDecl _
      | UsingDirectiveDecl _
      | UsingEnumDecl _ )
      :: _ ->
        mk_trans_result (mk_fresh_void_exp_typ ()) empty_control
    | decl :: _ ->
        CFrontend_errors.unimplemented __POS__ stmt_info.Clang_ast_t.si_source_range
          "In DeclStmt found an unknown declaration type %s" (Clang_ast_j.string_of_decl decl)
    | [] ->
        assert false


  and objCPropertyRefExpr_trans trans_state stmt_list
      (property_ref_expr : Clang_ast_t.obj_c_property_ref_expr_info) =
    let trans_state =
      { trans_state with
        is_objc_getter_setter_call=
          property_ref_expr.oprei_is_messaging_getter || property_ref_expr.oprei_is_messaging_setter
      }
    in
    match stmt_list with [stmt] -> instruction trans_state stmt | _ -> assert false


  (** For OpaqueValueExpr we return the translation generated from its source expression*)
  and opaqueValueExpr_trans trans_state opaque_value_expr_info source_range =
    match trans_state.opaque_exp with
    | Some exp ->
        mk_trans_result exp empty_control
    | None -> (
      match opaque_value_expr_info.Clang_ast_t.ovei_source_expr with
      | Some stmt ->
          instruction trans_state stmt
      | None ->
          CFrontend_errors.incorrect_assumption __POS__ source_range
            "Expected source expression for OpaqueValueExpr" )


  (** NOTE: This translation has several hypothesis. Need to be verified when we have more
      experience with this construct. [assert false] will help to see if we encounter programs that
      do not conform with this hypothesis.

      Hypotheses:

      + [stmt_list] is composed of 2 parts: the first element is a syntactic description of the
        expression. The rest of the list has a semantic caracterization of the expression and
        defines how that expression is going to be implemented at runtime.
      + The semantic description is composed by a list of OpaqueValueExpr that define the various
        expressions involved and one final expression that define how the final value of the
        PseudoObjectExpr is obtained.

      All the OpaqueValueExpr will be part of the last expression. So they can be skipped. For
      example: [x.f = a] when [f] is a property will be translated with a call to [f]'s setter
      [x f:a] the [stmt_list] will be [x.f = a; x; a; CallToSetter]. Among all elements of the list
      we only need to translate the CallToSetter which is how [x.f = a] is actually implemented by
      the runtime. *)
  and pseudoObjectExpr_trans trans_state stmt_list =
    L.(debug Capture Verbose)
      "  priority node free = '%s'@\n@\n"
      (string_of_bool (PriorityNode.is_priority_free trans_state)) ;
    let recognize_syntactic_element (syntactic_element : Clang_ast_t.stmt) trans_state =
      match syntactic_element with
      (* getters look like this *)
      | `ObjCPropertyRefExpr (_, _, _, {oprei_is_messaging_getter; oprei_is_messaging_setter})
      (* setters look like that *)
      | `BinaryOperator
          ( _
          , [ `ObjCPropertyRefExpr (_, _, _, {oprei_is_messaging_getter; oprei_is_messaging_setter})
            ; _ ]
          , _
          , _ ) ->
          { trans_state with
            is_objc_getter_setter_call= oprei_is_messaging_getter || oprei_is_messaging_setter }
      | _ ->
          trans_state
    in
    let rec do_semantic_elements trans_state el =
      match el with
      | `OpaqueValueExpr _ :: el' ->
          do_semantic_elements trans_state el'
      | stmt :: _ ->
          instruction trans_state stmt
      | _ ->
          assert false
    in
    match stmt_list with
    | syntactic_element :: semantic_form ->
        let trans_state = recognize_syntactic_element syntactic_element trans_state in
        do_semantic_elements trans_state semantic_form
    | _ ->
        assert false


  (** Cast expression are treated the same apart from the cast operation kind *)
  and cast_exprs_trans trans_state ?cxx_static_cast stmt_info stmt_list expr_info
      ?objc_bridge_cast_kind cast_expr_info =
    let context = trans_state.context in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let stmt =
      extract_stmt_from_singleton stmt_list stmt_info.Clang_ast_t.si_source_range
        "In CastExpr There must be only one stmt defining the expression to be cast."
    in
    let stmt =
      match stmt with
      | `ImplicitCastExpr
          ( inner_stmt_info
          , inner_stmt_list
          , inner_expr_info
          , inner_cast_expr_info
          , part_of_explicit_cast )
        when part_of_explicit_cast
             (* integral casts convert the loaded value with [Exp.Cast] instead *)
             && not (cast_expr_info.Clang_ast_t.cei_cast_kind = `IntegralCast) ->
          `ImplicitCastExpr
            ( inner_stmt_info
            , inner_stmt_list
            , {inner_expr_info with ei_qual_type= expr_info.Clang_ast_t.ei_qual_type}
            , inner_cast_expr_info
            , part_of_explicit_cast )
      | _ ->
          stmt
    in
    let cast_kind = cast_expr_info.Clang_ast_t.cei_cast_kind in
    let trans_state =
      match cast_kind with
      | `LValueToRValue | `LValueToRValueBitCast -> (
        match stmt with
        | `CompoundLiteralExpr _ ->
            (* HACK: we don't want to apply the reasoning below in the specific case where the
               sub-expression is a struct literal, for reasons unknown but probably "SIL is weird with
               structs-as-values" *)
            trans_state
        | _ ->
            (* reset var_exp_typ because we need to dereference the result, so we cannot have the
               sub-expression initializing [var_exp_typ] for us *)
            {trans_state with var_exp_typ= None} )
      | _ ->
          trans_state
    in
    let res_trans_stmt =
      match (cast_kind, strip_parens stmt) with
      | ( (`LValueToRValue | `ToVoid)
        , `BinaryOperator
            ( bo_stmt_info
            , bo_stmt_list
            , bo_expr_info
            , ({Clang_ast_t.boi_kind= `PtrMemD | `PtrMemI} as boi) ) ) ->
          binaryOperator_trans ~is_ptr_to_member_read:true trans_state boi bo_stmt_info bo_expr_info
            bo_stmt_list
      | _ ->
          instruction trans_state stmt
    in
    let typ =
      CType_decl.qual_type_to_sil_type context.CContext.tenv
        (Option.value cxx_static_cast ~default:expr_info.Clang_ast_t.ei_qual_type)
    in
    let exp_typ = res_trans_stmt.return in
    (* This gives the difference among cast operations kind *)
    let cast_inst, cast_exp =
      cast_operation ?objc_bridge_cast_kind
        context.CContext.translation_unit_context.integer_type_widths cast_kind exp_typ typ sil_loc
    in
    { res_trans_stmt with
      control= {res_trans_stmt.control with instrs= res_trans_stmt.control.instrs @ cast_inst}
    ; return= cast_exp }


  (** function used in the computation for both Member_Expr and ObjCIVarRefExpr *)
  and do_memb_ivar_ref_exp ~is_member_of_const ?(is_implicit_self = false) trans_state stmt_info
      stmt_list decl_ref =
    let exp_stmt =
      extract_stmt_from_singleton stmt_list stmt_info.Clang_ast_t.si_source_range
        "in MemberExpr there must be only one stmt defining its expression."
    in
    (* Don't pass var_exp_typ to child of MemberExpr - this may lead to initializing variable *)
    (* with wrong value. For example, we don't want p to be initialized with X(1) for:*)
    (* int p = X(1).field; *)
    let trans_state' = {trans_state with var_exp_typ= None} in
    let result_trans_exp_stmt = exec_with_glvalue_as_reference instruction trans_state' exp_stmt in
    decl_ref_trans ~is_member_of_const ~is_implicit_self
      ~context:(MemberOrIvar result_trans_exp_stmt) trans_state stmt_info decl_ref


  and objCIvarRefExpr_trans trans_state stmt_info stmt_list obj_c_ivar_ref_expr_info =
    let decl_ref = obj_c_ivar_ref_expr_info.Clang_ast_t.ovrei_decl_ref in
    let start_loc_column = (fst stmt_info.Clang_ast_t.si_source_range).Clang_ast_t.sl_column in
    let end_loc_column = (snd stmt_info.Clang_ast_t.si_source_range).Clang_ast_t.sl_column in
    let is_implicit_self =
      match (start_loc_column, end_loc_column) with
      | Some start_col, Some end_col ->
          Int.equal start_col end_col
      | _ ->
          false
    in
    do_memb_ivar_ref_exp ~is_member_of_const:false ~is_implicit_self trans_state stmt_info stmt_list
      decl_ref


  and memberExpr_trans trans_state stmt_info stmt_list expr_info member_expr_info =
    let decl_ref = member_expr_info.Clang_ast_t.mei_decl_ref in
    let res_trans =
      do_memb_ivar_ref_exp ~is_member_of_const:expr_info.Clang_ast_t.ei_qual_type.qt_is_const
        trans_state stmt_info stmt_list decl_ref
    in
    let is_virtual_dispatch = member_expr_info.Clang_ast_t.mei_performs_virtual_dispatch in
    {res_trans with is_cpp_call_virtual= res_trans.is_cpp_call_virtual && is_virtual_dispatch}


  and unaryOperator_trans trans_state stmt_info expr_info stmt_list unary_operator_info =
    let context = trans_state.context in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
    let stmt =
      extract_stmt_from_singleton stmt_list stmt_info.Clang_ast_t.si_source_range
        "We expect only one element in stmt list defining the operand in UnaryOperator."
    in
    let trans_state' = {trans_state_pri with var_exp_typ= None} in
    let res_trans_stmt = instruction trans_state' stmt in
    (* Assumption: the operand does not create a cfg node*)
    let sil_e', _ = res_trans_stmt.return in
    let ret_typ =
      CType_decl.qual_type_to_sil_type context.CContext.tenv expr_info.Clang_ast_t.ei_qual_type
    in
    let exp_op, instr_op =
      CArithmetic_trans.unary_operation_instruction context.translation_unit_context
        unary_operator_info sil_e' ret_typ sil_loc
    in
    let unary_op_control = {empty_control with instrs= instr_op} in
    let all_control = [res_trans_stmt.control; unary_op_control] in
    PriorityNode.compute_controls_to_parent trans_state_pri sil_loc UnaryOperator stmt_info
      all_control
    |> mk_trans_result (exp_op, ret_typ)


  and returnStmt_trans trans_state stmt_info stmt_list =
    let context = trans_state.context in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let procdesc = context.CContext.procdesc in
    let procname = Procdesc.get_proc_name procdesc in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
    (* Check that the destructor-injecting functions do not create new nodes for return statement
       This is ensured by creating a fresh pointer in these functions. *)
    let check_destructor_translation = function
      | Some {control= {root_nodes}} ->
          assert (List.is_empty root_nodes)
      | None ->
          ()
    in
    let mk_ret_node instrs =
      let destr_trans_result =
        inject_destructors Procdesc.Node.DestrReturnStmt trans_state_pri stmt_info
      in
      check_destructor_translation destr_trans_result ;
      let is_destructor =
        match procname with
        | Procname.ObjC_Cpp cpp_pname ->
            Procname.ObjC_Cpp.is_destructor cpp_pname
        | _ ->
            false
      in
      let destructor_res =
        if is_destructor then
          cxx_inject_field_destructors_in_destructor_body trans_state_pri stmt_info
        else None
      in
      (* [cxx_inject_field_destructors_in_destructor_body] should not create new nodes for return statement,
         this is ensured by creating a fresh pointer in [cxx_inject_field_destructors_in_destructor_body]
      *)
      check_destructor_translation destructor_res ;
      let instrs_of = function Some {control= {instrs}} -> instrs | None -> [] in
      let ret_node =
        Procdesc.create_node context.procdesc sil_loc (Stmt_node ReturnStmt)
          (instrs @ instrs_of destr_trans_result @ instrs_of destructor_res)
      in
      Procdesc.node_set_succs context.procdesc ret_node
        ~normal:[Procdesc.get_exit_node context.CContext.procdesc]
        ~exn:[] ;
      ret_node
    in
    let return_stmt stmt ~mk_ret_instrs =
      let ret_typ_of_pdesc = Procdesc.get_ret_type procdesc in
      let ret_exp, ret_typ, var_control =
        match context.CContext.return_param_typ with
        | Some ret_param_typ ->
            let name = CFrontend_config.return_param in
            let pvar = Pvar.mk (Mangled.from_string name) procname in
            let id = Ident.create_fresh Ident.knormal in
            let instr = Sil.Load {id; e= Exp.Lvar pvar; typ= ret_param_typ; loc= sil_loc} in
            let ret_typ =
              match ret_param_typ.desc with Typ.Tptr (t, _) -> t | _ -> assert false
            in
            (Exp.Var id, ret_typ, Some {empty_control with instrs= [instr]})
        | None ->
            (Exp.Lvar (Procdesc.get_ret_var procdesc), ret_typ_of_pdesc, None)
      in
      let trans_state' =
        {trans_state_pri with succ_nodes= []; var_exp_typ= Some (ret_exp, ret_typ)}
      in
      L.debug Capture Verbose "Evaluating sub-expr of return@\n" ;
      let res_trans_stmt = instruction trans_state' stmt in
      L.debug Capture Verbose "Done evaluating sub-expr of return@\n" ;
      let controls =
        let var_control =
          Option.map var_control ~f:(fun control ->
              (* force node creation to place the load instruction [var_control] before the
                 translation of the sub-expr *)
              let trans_state = PriorityNode.force_claim_priority_node trans_state_pri stmt_info in
              PriorityNode.compute_control_to_parent trans_state sil_loc ReturnStmt stmt_info
                control )
        in
        PriorityNode.compute_controls_to_parent trans_state' sil_loc ReturnStmt stmt_info
          (Option.to_list var_control @ [res_trans_stmt.control])
      in
      let ret_instrs = mk_ret_instrs ret_exp ret_typ res_trans_stmt in
      let ret_node = mk_ret_node ret_instrs in
      L.debug Capture Verbose "Created return node %a with instrs [%a]@\n" Procdesc.Node.pp ret_node
        (Pp.seq ~sep:";" (Sil.pp_instr ~print_types:false Pp.text))
        ret_instrs ;
      assert (List.is_empty controls.instrs) ;
      List.iter controls.leaf_nodes ~f:(fun leaf ->
          Procdesc.set_succs leaf ~normal:(Some [ret_node]) ~exn:None ) ;
      let ret_control =
        {empty_control with root_nodes= [ret_node]; leaf_nodes= [ret_node]; instrs= []}
      in
      PriorityNode.compute_controls_to_parent trans_state_pri sil_loc ReturnStmt stmt_info
        [controls; ret_control]
      |> mk_trans_result res_trans_stmt.return
    in
    match (stmt_list, context.CContext.return_param_typ) with
    | ( ([`ImplicitCastExpr (_, [stmt], _, _, _)] | [stmt])
      , Some {desc= Tptr ({desc= Tstruct (CStruct _ as struct_name)}, _)} ) ->
        (* return (exp:struct); *)
        return_stmt stmt ~mk_ret_instrs:(fun ret_exp ret_typ res_trans_stmt ->
            CStructUtils.struct_copy context.CContext.tenv sil_loc ret_exp
              (fst res_trans_stmt.return) ~typ:ret_typ ~struct_name )
    | [stmt], _ ->
        (* return exp; *)
        return_stmt stmt ~mk_ret_instrs:(fun ret_exp ret_typ res_trans_stmt ->
            if List.exists ~f:(Exp.equal ret_exp) res_trans_stmt.control.initd_exps then []
            else
              let sil_expr, _ = res_trans_stmt.return in
              [Sil.Store {e1= ret_exp; typ= ret_typ; e2= sil_expr; loc= sil_loc}] )
    | [], _ ->
        (* return; *)
        let ret_node = mk_ret_node [] in
        mk_trans_result (mk_fresh_void_exp_typ ()) {empty_control with root_nodes= [ret_node]}
    | _, _ ->
        assert false


  and parenExpr_trans trans_state source_range stmt_list =
    let stmt =
      extract_stmt_from_singleton stmt_list source_range
        "WARNING: In ParenExpression there should be only one stmt."
    in
    instruction trans_state stmt


  and objCBoxedExpr_trans trans_state info sel stmt_info stmts =
    let typ =
      CType_decl.class_from_pointer_type trans_state.context.CContext.tenv
        info.Clang_ast_t.ei_qual_type
    in
    let obj_c_message_expr_info = Ast_expressions.make_obj_c_message_expr_info_class sel typ None in
    let message_stmt = `ObjCMessageExpr (stmt_info, stmts, info, obj_c_message_expr_info) in
    instruction trans_state message_stmt


  and objCArrayDictLiteral_trans trans_state expr_info stmt_info stmts method_pointer =
    let open Clang_ast_t in
    match CAst_utils.get_decl_opt method_pointer with
    | Some (ObjCMethodDecl (decl_info, named_decl_info, _)) ->
        let typ = CAst_utils.qual_type_of_decl_ptr (Option.value_exn decl_info.di_parent_pointer) in
        let obj_c_mes_expr_info =
          { Clang_ast_t.omei_selector= named_decl_info.Clang_ast_t.ni_name
          ; omei_receiver_kind= `Class typ
          ; omei_is_definition_found= true
          ; omei_decl_pointer= method_pointer }
        in
        let message_stmt = `ObjCMessageExpr (stmt_info, stmts, expr_info, obj_c_mes_expr_info) in
        instruction trans_state message_stmt
    | _ ->
        Logging.die InternalError
          "The method for translating array/dictionary literals is not available at %s"
          (Clang_ast_j.string_of_stmt_info stmt_info)


  and objCArrayLiteral_trans trans_state expr_info stmt_info stmts array_literal_info =
    let method_pointer = array_literal_info.Clang_ast_t.oalei_array_method in
    match get_arrayWithObjects_count_infos method_pointer with
    | Some infos ->
        objCArrayLiteral_arrayWithObjects_count_trans trans_state expr_info stmt_info stmts infos
          method_pointer
    | None ->
        let stmts = stmts @ [Ast_expressions.create_nil stmt_info] in
        objCArrayDictLiteral_trans trans_state expr_info stmt_info stmts method_pointer


  (** Translates an array literal [NSArray* a = @[ @2, @3 ];] to

      {[
        n$1=NSNumber.numberWithInt:(2:int)
        n$2=NSNumber.numberWithInt:(3:int)
        _ = objc_insert_value(n$1:objc_object* ) // nil insertion check
        _ = *n$1 // null dereference check
        temp[0]:objc_object*=n$1
        _ = objc_insert_value(n$2:objc_object* ) // nil insertion check
        _ = *n$2 // null dereference check
        temp[1]:objc_object*=n$2
        n$3=NSArray.arrayWithObjects:count:(temp:objc_object* const [2*8],2:int)
        a:NSArray*=n$3
      ]}

      where [temp] is an additional local variable declared as array. *)
  and objCArrayLiteral_arrayWithObjects_count_trans
      ({context= {procdesc; tenv; translation_unit_context} as context} as trans_state) expr_info
      stmt_info stmts (decl_info, objects_qual_typ) method_pointer =
    let loc = CLocation.location_of_stmt_info translation_unit_context.source_file stmt_info in
    (* 1. Add a temporary local variable for an array *)
    let temp = CVar_decl.mk_temp_sil_var procdesc ~name:"SIL_arrayWithObjects_count___" in
    let length = List.length stmts |> IntLit.of_int in
    let ((temp_var, array_typ) as temp_with_typ) =
      let array_typ =
        match CType_decl.qual_type_to_sil_type tenv objects_qual_typ with
        | Typ.{desc= Tptr (t, _)} ->
            Typ.mk_array ~length ~stride:(IntLit.of_int 8) t
        | _ ->
            StdTyp.void_star
      in
      (Exp.Lvar temp, array_typ)
    in
    Procdesc.append_locals procdesc [ProcAttributes.default_var_data temp array_typ] ;
    (* 2. Translate array elements *)
    let res_trans_elems =
      List.mapi
        ~f:(exec_instruction_with_trans_state {trans_state with var_exp_typ= None} None)
        stmts
    in
    (* 3. Add array initialization (elements assignments + nil insertion check) *)
    let res_trans_array =
      let instrs =
        let none_id = Ident.create_none () in
        let objc_insert_value : Exp.t * Typ.t -> Sil.instr =
         fun arg ->
          Sil.Call
            ( (none_id, StdTyp.void)
            , Const (Cfun BuiltinDecl.objc_insert_value)
            , [arg]
            , loc
            , CallFlags.default )
        in
        List.mapi res_trans_elems ~f:(fun i {return= e, typ} ->
            let idx = Exp.Const (Cint (IntLit.of_int i)) in
            [ objc_insert_value (e, typ)
            ; Sil.Load {id= none_id; e; typ; loc}
            ; Sil.Store {e1= Lindex (temp_var, idx); typ; e2= e; loc} ] )
        |> List.concat
      in
      mk_trans_result temp_with_typ {empty_control with instrs}
    in
    (* 4. Add a function call. *)
    let res_trans_call =
      let method_type_no_ref = CType_decl.get_type_from_expr_info expr_info tenv in
      let method_type = add_reference_if_glvalue method_type_no_ref expr_info in
      let actuals = [temp_with_typ; (Exp.Const (Cint length), StdTyp.int)] in
      let callee_name, method_call_type =
        let typ =
          CAst_utils.qual_type_of_decl_ptr
            (Option.value_exn decl_info.Clang_ast_t.di_parent_pointer)
        in
        let obj_c_message_expr_info =
          { Clang_ast_t.omei_selector= CFrontend_config.arrayWithObjects_count
          ; omei_receiver_kind= `Class typ
          ; omei_is_definition_found= true
          ; omei_decl_pointer= method_pointer }
        in
        let callee_ms_opt =
          Option.bind method_pointer ~f:(fun method_pointer ->
              CMethod_trans.method_signature_of_pointer tenv method_pointer )
        in
        get_callee_objc_method context obj_c_message_expr_info callee_ms_opt actuals
      in
      let method_sil = Exp.Const (Cfun callee_name) in
      let call_flags =
        { CallFlags.default with
          cf_virtual= CMethod_trans.equal_method_call_type method_call_type CMethod_trans.MCVirtual
        }
      in
      create_call_instr trans_state method_type method_sil actuals loc call_flags
        ~is_inherited_ctor:false
    in
    collect_trans_results procdesc ~return:res_trans_call.return
      (res_trans_elems @ [res_trans_array; res_trans_call])


  and objCDictionaryLiteral_trans trans_state expr_info stmt_info stmts dict_literal_info =
    let method_pointer = dict_literal_info.Clang_ast_t.odlei_dict_method in
    match get_dictionaryWithObjects_forKeys_count_infos method_pointer with
    | Some infos ->
        objCDictLiteral_dictionaryWithObjects_forKeys_count_trans trans_state expr_info stmt_info
          stmts infos method_pointer
    | None ->
        let stmts = CGeneral_utils.swap_elements_list stmts in
        let stmts = stmts @ [Ast_expressions.create_nil stmt_info] in
        objCArrayDictLiteral_trans trans_state expr_info stmt_info stmts method_pointer


  (** Translates an dictionary literal [@[ @"firstName": @"Foo", @"lastName":@"Bar" ]] to

      {[
        n$1=NSString.stringWithUTF8:(@"firstName")
        n$2=NSNumber.stringWithUTF8:(@"Foo")
        n$3=NSNumber.stringWithUTF8:(@"lastName")
        n$4=NSNumber.stringWithUTF8:(@"Bar")
        _ = objc_insert_key(n$1:objc_object* ) // nil insertion check
        _ = *n$1 // null dereference check
        temp1[0]:objc_object*=n$1
        _ = objc_insert_key(n$3:objc_object* ) // nil insertion check
        _ = *n$3 // null dereference check
        temp1[1]:objc_object*=n$3
        _ = objc_insert_value(n$2:objc_object* ) // nil insertion check
        _ = *n$2 // null dereference check
        temp2[0]:objc_object*=n$2
        _ = objc_insert_value(n$4:objc_object* ) // nil insertion check
        _ = *n$4 // null dereference check
        temp2[1]:objc_object*=n$4
        n$3=NSDictionary.dictionaryWithObjects:forKeys:count:(temp2:objc_object* const [2*8],
                                                              temp1:objc_object* const [2*8], 2:int)
      ]}

      where [temp1] [temp2] are additional local variables declared as arrays. *)
  and objCDictLiteral_dictionaryWithObjects_forKeys_count_trans
      ({context= {procdesc; tenv; translation_unit_context} as context} as trans_state) expr_info
      stmt_info stmts (decl_info, objects_qual_typ) method_pointer =
    let loc = CLocation.location_of_stmt_info translation_unit_context.source_file stmt_info in
    (* 1. Add a temporary local variable for an array *)
    let temp1 =
      CVar_decl.mk_temp_sil_var procdesc ~name:"SIL_dictionaryWithObjects_forKeys_count1___"
    in
    let temp2 =
      CVar_decl.mk_temp_sil_var procdesc ~name:"SIL_dictionaryWithObjects_forKeys_count2___"
    in
    let length = List.length stmts |> IntLit.of_int in
    let create_var = function
      | temp ->
          let array_typ =
            match CType_decl.qual_type_to_sil_type tenv objects_qual_typ with
            | Typ.{desc= Tptr (t, _)} ->
                Typ.mk_array ~length ~stride:(IntLit.of_int 8) t
            | _ ->
                StdTyp.void_star
          in
          (Exp.Lvar temp, array_typ)
    in
    let append_var temp array_typ =
      let var_data = ProcAttributes.default_var_data temp array_typ in
      Procdesc.append_locals procdesc [var_data]
    in
    let ((temp1_var, array1_typ) as temp1_with_typ) = create_var temp1 in
    let ((temp2_var, array2_typ) as temp2_with_typ) = create_var temp2 in
    append_var temp1 array1_typ ;
    append_var temp2 array2_typ ;
    (* 2. Translate array elements *)
    let res_trans_elems =
      let trans_state = {trans_state with var_exp_typ= None} in
      List.mapi ~f:(exec_instruction_with_trans_state trans_state None) stmts
    in
    (* 3. Add array initialization (elements assignments) *)
    let array_init temp_var temp_with_typ idx_mod insert_proc =
      let none_id = Ident.create_none () in
      let objc_insert : Exp.t * Typ.t -> Sil.instr =
       fun arg ->
        Sil.Call ((none_id, StdTyp.void), Const (Cfun insert_proc), [arg], loc, CallFlags.default)
      in
      let instrs =
        List.mapi res_trans_elems ~f:(fun i {return= e, typ} ->
            if Int.equal (i % 2) idx_mod then
              let idx = Exp.Const (Cint (IntLit.of_int (i / 2))) in
              [ objc_insert (e, typ)
              ; Sil.Load {id= none_id; e; typ; loc}
              ; Sil.Store {e1= Lindex (temp_var, idx); typ; e2= e; loc} ]
            else [] )
        |> List.concat
      in
      mk_trans_result temp_with_typ {empty_control with instrs}
    in
    let res_trans_array1 = array_init temp1_var temp1_with_typ 1 BuiltinDecl.objc_insert_value in
    let res_trans_array2 = array_init temp2_var temp2_with_typ 0 BuiltinDecl.objc_insert_key in
    (* 4. Add a function call. *)
    let res_trans_call =
      let method_type_no_ref = CType_decl.get_type_from_expr_info expr_info tenv in
      let method_type = add_reference_if_glvalue method_type_no_ref expr_info in
      let actuals =
        [ temp1_with_typ
        ; temp2_with_typ
        ; (Exp.Const (Cint (IntLit.div length (IntLit.of_int 2))), StdTyp.int) ]
      in
      let callee_name, method_call_type =
        let typ =
          CAst_utils.qual_type_of_decl_ptr
            (Option.value_exn decl_info.Clang_ast_t.di_parent_pointer)
        in
        let obj_c_message_expr_info =
          { Clang_ast_t.omei_selector= CFrontend_config.dictionaryWithObjects_forKeys_count
          ; omei_receiver_kind= `Class typ
          ; omei_is_definition_found= true
          ; omei_decl_pointer= method_pointer }
        in
        let callee_ms_opt =
          Option.bind method_pointer ~f:(fun method_pointer ->
              CMethod_trans.method_signature_of_pointer tenv method_pointer )
        in
        get_callee_objc_method context obj_c_message_expr_info callee_ms_opt actuals
      in
      let method_sil = Exp.Const (Cfun callee_name) in
      let call_flags =
        { CallFlags.default with
          cf_virtual= CMethod_trans.equal_method_call_type method_call_type CMethod_trans.MCVirtual
        }
      in
      create_call_instr trans_state method_type method_sil actuals loc call_flags
        ~is_inherited_ctor:false
    in
    collect_trans_results procdesc ~return:res_trans_call.return
      (res_trans_elems @ [res_trans_array1; res_trans_array2; res_trans_call])


  and objCStringLiteral_trans trans_state stmt_info stmts info =
    let char_star_typ =
      Ast_expressions.create_char_star_type ~quals:(Typ.mk_type_quals ~is_const:true ()) ()
    in
    let stmts =
      [Ast_expressions.create_implicit_cast_expr stmt_info stmts char_star_typ `ArrayToPointerDecay]
    in
    let typ =
      CType_decl.class_from_pointer_type trans_state.context.CContext.tenv
        info.Clang_ast_t.ei_qual_type
    in
    let meth = CFrontend_config.string_with_utf8_m in
    let obj_c_mess_expr_info = Ast_expressions.make_obj_c_message_expr_info_class meth typ None in
    let message_stmt = `ObjCMessageExpr (stmt_info, stmts, info, obj_c_mess_expr_info) in
    instruction trans_state message_stmt


  (* Assumption: stmt_list contains 2 items, the first can be ObjCMessageExpr or ParenExpr *)
  (* We ignore this item since we don't deal with the concurrency problem yet *)
  (* For the same reason we also ignore the stmt_info that
     is related with the ObjCAtSynchronizedStmt construct *)
  (* Finally we recursively work on the CompoundStmt, the second item of stmt_list *)
  and objCAtSynchronizedStmt_trans trans_state stmt_list =
    match stmt_list with
    | [_; compound_stmt] ->
        instruction trans_state compound_stmt
    | _ ->
        assert false


  and objCAutoreleasePoolStmt_trans trans_state stmt_info stmts =
    let procdesc = trans_state.context.procdesc in
    let location =
      CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
        stmt_info
    in
    let mk_call_node pname =
      let ret = mk_fresh_void_id_typ () in
      let instr = Sil.Call (ret, Const (Cfun pname), [], location, CallFlags.default) in
      Procdesc.create_node procdesc location (Stmt_node (Call (Procname.to_string pname))) [instr]
    in
    let push_node = mk_call_node BuiltinDecl.objc_autorelease_pool_push in
    let pop_node = mk_call_node BuiltinDecl.objc_autorelease_pool_pop in
    Procdesc.Node.set_code_block_exit push_node ~code_block_exit:pop_node ;
    let res_trans_body = compoundStmt_trans {trans_state with succ_nodes= [pop_node]} stmts in
    Procdesc.set_succs push_node ~normal:(Some res_trans_body.control.root_nodes) ~exn:None ;
    Procdesc.set_succs pop_node ~normal:(Some trans_state.succ_nodes) ~exn:None ;
    mk_trans_result res_trans_body.return
      {empty_control with root_nodes= [push_node]; leaf_nodes= [pop_node]}


  and blockExpr_trans trans_state stmt_info expr_info decl =
    let context = trans_state.context in
    let outer_proc = Procdesc.get_proc_name context.CContext.procdesc in
    match decl with
    | Clang_ast_t.BlockDecl (_, block_decl_info) ->
        let open CContext in
        let return_type = expr_info.Clang_ast_t.ei_qual_type in
        let procname =
          CType_decl.CProcname.from_decl decl ~tenv:context.tenv ~block_return_type:return_type
            ~outer_proc
        in
        let captured_vars_no_mode =
          CVar_decl.captured_vars_from_block_info context stmt_info.Clang_ast_t.si_source_range
            block_decl_info.Clang_ast_t.bdi_captured_variables
        in
        let block_as_arg_attributes = trans_state.block_as_arg_attributes in
        let captured_vars =
          List.map captured_vars_no_mode ~f:(fun (var, typ, modify_in_block, captured_from) ->
              let capture_mode, typ =
                if modify_in_block || Pvar.is_global var then
                  (CapturedVar.ByReference, Typ.mk (Tptr (typ, Pk_lvalue_reference)))
                else (CapturedVar.ByValue, typ)
              in
              {CapturedVar.pvar= var; typ; capture_mode; captured_from; context_info= None} )
        in
        let res = closure_trans procname captured_vars context stmt_info expr_info in
        let block_data =
          Some {CModule_type.captured_vars; context; block_as_arg_attributes; procname; return_type}
        in
        F.function_decl context.translation_unit_context context.tenv context.cfg decl block_data ;
        res
    | _ ->
        (* Block expression with no BlockDecl *)
        assert false


  and lambdaExpr_trans trans_state stmt_info expr_info stmts {Clang_ast_t.lei_lambda_decl} =
    let open CContext in
    let qual_type = expr_info.Clang_ast_t.ei_qual_type in
    let context = trans_state.context in
    let procname = Procdesc.get_proc_name context.procdesc in
    let typ = CType_decl.qual_type_to_sil_type context.tenv qual_type in
    let get_captured_pvar_typ decl_ref =
      CVar_decl.sil_var_of_captured_var context stmt_info.Clang_ast_t.si_source_range procname
        decl_ref
      |> Option.map ~f:(fun (var, typ, _modify_in_block, _) -> (var, typ))
    in
    let loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let translate_captured_var_assign exp pvar typ mode =
      (* Structs always have reference if passed as parameters *)
      let typ =
        match typ.Typ.desc with Tstruct _ -> Typ.mk (Tptr (typ, Pk_lvalue_reference)) | _ -> typ
      in
      let instr, exp = CTrans_utils.dereference_var_sil (exp, typ) loc in
      let trans_results = mk_trans_result (exp, typ) {empty_control with instrs= [instr]} in
      (trans_results, (exp, pvar, typ, mode))
    in
    let translate_capture_init mode (pvar, typ) init_decl (trans_results_acc, captured_vars_acc) =
      match init_decl with
      | Clang_ast_t.VarDecl (_, _, _, {vdi_init_expr}) ->
          let init_trans_results =
            init_expr_trans trans_state (Exp.Lvar pvar, typ) stmt_info vdi_init_expr
            :: trans_results_acc
          in
          let trans_result, captured_var =
            translate_captured_var_assign (Lvar pvar) pvar typ mode
          in
          (trans_result :: init_trans_results, captured_var :: captured_vars_acc)
      | _ ->
          CFrontend_errors.incorrect_assumption __POS__ stmt_info.Clang_ast_t.si_source_range
            "Capture-init statement without var decl"
    in
    let translate_normal_capture ?var_exp mode (pvar, typ) (trans_results_acc, captured_vars_acc) =
      let var_exp = Option.value var_exp ~default:(Exp.Lvar pvar) in
      match (mode : CapturedVar.capture_mode) with
      | ByReference -> (
        match typ.Typ.desc with
        | Tptr (_, (Typ.Pk_lvalue_reference | Typ.Pk_rvalue_reference)) ->
            (* Named rvalue references also capture the referred object, not the reference slot. *)
            let trans_result, captured_var = translate_captured_var_assign var_exp pvar typ mode in
            (trans_result :: trans_results_acc, captured_var :: captured_vars_acc)
        | _ when Pvar.is_this pvar ->
            (* Special case for this *)
            (trans_results_acc, (var_exp, pvar, typ, mode) :: captured_vars_acc)
        | _ ->
            (* A variable captured by ref (except ref variables) is missing ref in its type *)
            ( trans_results_acc
            , (var_exp, pvar, Typ.mk (Tptr (typ, Pk_lvalue_reference)), mode) :: captured_vars_acc
            ) )
      | ByValue -> (
          let init, exp, typ_new =
            match typ.Typ.desc with
            (* TODO: Structs are missing copy constructor instructions when passed by value *)
            | Tptr (typ_no_ref, Pk_lvalue_reference) when not (Typ.is_struct typ_no_ref) ->
                let return = (var_exp, typ) in
                (* We need to dereference ref variable as usual when we read its value *)
                let init_trans_results =
                  dereference_value_from_result stmt_info.Clang_ast_t.si_source_range loc
                    (mk_trans_result return empty_control)
                in
                let exp, _ = init_trans_results.return in
                (Some init_trans_results, exp, typ_no_ref)
            | _ ->
                (None, var_exp, typ)
          in
          let trans_result, captured_var = translate_captured_var_assign exp pvar typ_new mode in
          let trans_results, captured_vars =
            (trans_result :: trans_results_acc, captured_var :: captured_vars_acc)
          in
          match init with
          | Some init ->
              (init :: trans_results, captured_vars)
          | None ->
              (trans_results, captured_vars) )
    in
    let is_unrolled_array_init (init_expr_info : Clang_ast_t.expr_info) =
      (* the copy that is captured is never destroyed *)
      let rec is_trivially_destructible (qual_type : Clang_ast_t.qual_type) =
        match CAst_utils.get_desugared_type qual_type.qt_type_ptr with
        | Some (ConstantArrayType (_, {arti_element_type}, _)) ->
            is_trivially_destructible arti_element_type
        | _ ->
            Option.is_none (get_destructor_decl_ref qual_type.qt_type_ptr)
      in
      CType_decl.get_type_from_expr_info init_expr_info context.tenv
      |> CStructUtils.unrolled_copy_length context.tenv
      |> Option.is_some
      && is_trivially_destructible init_expr_info.ei_qual_type
    in
    let translate_array_capture_by_value pvar array_init (trans_results_acc, captured_vars_acc) =
      (* the elements of an array are separate from the array itself so capturing the array as a
         value would not copy them: copy the array into a temporary and capture a reference to it
         instead *)
      let init_trans_result = instruction {trans_state with var_exp_typ= None} array_init in
      let exp, array_typ = init_trans_result.return in
      let typ = Typ.mk (Tptr (array_typ, Pk_lvalue_reference)) in
      ( init_trans_result :: trans_results_acc
      , (exp, pvar, typ, CapturedVar.ByValue) :: captured_vars_acc )
    in
    let translate_captured
        ( { Clang_ast_t.lci_captured_var
          ; lci_init_captured_vardecl
          ; lci_capture_this
          ; lci_capture_kind }
        , capture_init ) ((trans_results_acc, captured_vars_acc) as acc) =
      let mode = CAst_utils.get_captured_mode ~lci_capture_this ~lci_capture_kind in
      match (lci_captured_var, lci_init_captured_vardecl) with
      | Some captured_var_decl_ref, Some init_decl -> (
        (* capture and init *)
        match get_captured_pvar_typ captured_var_decl_ref with
        | Some pvar_typ ->
            translate_capture_init mode pvar_typ init_decl acc
        | None ->
            (trans_results_acc, captured_vars_acc) )
      | Some captured_var_decl_ref, None -> (
        (* just capture *)
        match (get_captured_pvar_typ captured_var_decl_ref, mode, capture_init) with
        | ( Some (pvar, _)
          , CapturedVar.ByValue
          , Some (`ArrayInitLoopExpr (_, _, init_expr_info) as array_init) )
          when is_unrolled_array_init init_expr_info ->
            translate_array_capture_by_value pvar array_init acc
        | Some pvar_typ, _, _ -> (
          match CVar_decl.binding_expr_of_decl_ref context captured_var_decl_ref with
          | Some binding_expr ->
              (* capture the field or element that the binding names *)
              let binding_trans_result =
                instruction {trans_state with var_exp_typ= None} binding_expr
              in
              let var_exp, _ = binding_trans_result.return in
              let trans_results, captured_vars =
                translate_normal_capture ~var_exp mode pvar_typ acc
              in
              (binding_trans_result :: trans_results, captured_vars)
          | None ->
              translate_normal_capture mode pvar_typ acc )
        | None, _, _ ->
            (trans_results_acc, captured_vars_acc) )
      | None, None ->
          if lci_capture_this then
            (* captured [this] *)
            let this_typ = get_this_pvar_typ stmt_info context in
            translate_normal_capture mode this_typ acc
          else acc
      | None, Some _ ->
          CFrontend_errors.incorrect_assumption __POS__ stmt_info.Clang_ast_t.si_source_range
            "Capture-init with init, but no capture"
    in
    let lei_captures = CMethod_trans.get_captures_from_cpp_lambda lei_lambda_decl in
    (* the children of a lambda expression are the initializers of its captures followed by its
       body *)
    let capture_inits =
      match List.drop_last stmts with
      | Some capture_inits when Int.equal (List.length capture_inits) (List.length lei_captures) ->
          List.map capture_inits ~f:Option.some
      | _ ->
          List.map lei_captures ~f:(fun _ -> None)
    in
    let trans_results, captured_vars =
      List.fold_right ~f:translate_captured ~init:([], []) (List.zip_exn lei_captures capture_inits)
    in
    let captured_vars =
      List.map
        ~f:(fun (exp, var, typ, capture_mode) ->
          (exp, {CapturedVar.pvar= var; typ; capture_mode; captured_from= None; context_info= None}) )
        captured_vars
    in
    let captured_var_names = List.map ~f:(fun (_, captured_var) -> captured_var) captured_vars in
    let lambda_pname =
      CMethod_trans.get_procname_from_cpp_lambda context lei_lambda_decl captured_var_names
    in
    (* We want to translate `operator()` after translating captured variables
       so we can correct type of variables captured by reference *)
    call_translation ~is_cpp_lambda_expr:true context lei_lambda_decl ;
    let closure = Exp.Closure {name= lambda_pname; captured_vars} in
    collect_trans_results context.procdesc ~return:(closure, typ) trans_results


  and cxxNewExpr_trans trans_state stmt_info expr_info cxx_new_expr_info =
    (* when the initialization throws, the storage is released on the way to a handler, which is
       not translated, so no handler receives a std::bad_typeid thrown in the new-expression *)
    let trans_state = {trans_state with bad_typeid_handler= None} in
    let context = trans_state.context in
    let typ = CType_decl.get_type_from_expr_info expr_info context.tenv in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let is_dyn_array = cxx_new_expr_info.Clang_ast_t.xnei_is_array in
    let should_null_check = cxx_new_expr_info.Clang_ast_t.xnei_should_null_check in
    let source_range = stmt_info.Clang_ast_t.si_source_range in
    let mk_call_new_result trans_state stmt_info =
      let size_exp_opt, control_size =
        if is_dyn_array then
          match
            CAst_utils.get_stmt_opt cxx_new_expr_info.Clang_ast_t.xnei_array_size_expr source_range
          with
          | Some stmt ->
              let trans_state_size = {trans_state with succ_nodes= []; var_exp_typ= None} in
              let res_trans_size = instruction trans_state_size stmt in
              (Some (fst res_trans_size.return), Some res_trans_size.control)
          | None ->
              (Some (Exp.Const (Const.Cint IntLit.minus_one)), None)
        else (None, None)
      in
      let placement_args =
        List.filter_map
          ~f:(fun i -> CAst_utils.get_stmt i source_range)
          cxx_new_expr_info.Clang_ast_t.xnei_placement_args
      in
      let trans_state_placement = {trans_state with succ_nodes= []; var_exp_typ= None} in
      let res_trans_placement_control, res_trans_placement_exps =
        instructions Procdesc.Node.CXXNewExpr trans_state_placement placement_args
      in
      let res_trans_new =
        cpp_new_trans context.translation_unit_context.integer_type_widths
          ~return_null_checked:should_null_check sil_loc typ size_exp_opt res_trans_placement_exps
      in
      let controls =
        Option.to_list control_size @ [res_trans_placement_control; res_trans_new.control]
      in
      let trans_result =
        PriorityNode.compute_controls_to_parent trans_state sil_loc CXXNewExpr stmt_info controls
        |> mk_trans_result res_trans_new.return
      in
      let var_exp_typ =
        match res_trans_new.return with
        | var_exp, ({desc= Tptr (t, _)} as var_typ) when is_dyn_array ->
            (* represent dynamic array as Tarray *)
            (var_exp, Typ.mk_array ~default:var_typ t)
        | var_exp, {desc= Tptr (t, _)} when not is_dyn_array ->
            (var_exp, t)
        | _ ->
            assert false
      in
      (trans_result, (var_exp_typ, size_exp_opt))
    in
    let mk_init_result (var_exp_typ, size_exp_opt) trans_state_init init_stmt_info =
      let stmt_opt =
        CAst_utils.get_stmt_opt cxx_new_expr_info.Clang_ast_t.xnei_initializer_expr source_range
      in
      match stmt_opt with
      | Some (`InitListExpr _ | `CXXParenListInitExpr _) ->
          init_expr_trans trans_state_init var_exp_typ init_stmt_info stmt_opt
      | _ when is_dyn_array && Typ.is_pointer_to_cpp_class typ ->
          (* NOTE: this is heuristic to initialize C++ objects when the size of dynamic
             array is constant, it doesn't do anything for non-const lengths, it should be translated as a loop *)
          let rec create_stmts stmt_opt size_exp_opt =
            match (stmt_opt, size_exp_opt) with
            | Some stmt, Some (Exp.Const (Const.Cint n)) when not (IntLit.iszero n) ->
                let n_minus_1 = Some (Exp.Const (Const.Cint (IntLit.sub n IntLit.one))) in
                stmt :: create_stmts stmt_opt n_minus_1
            | _ ->
                []
          in
          let stmts = create_stmts stmt_opt size_exp_opt in
          let var_exp, var_typ = var_exp_typ in
          initListExpr_array_trans trans_state_init init_stmt_info stmts var_exp var_typ
          |> PriorityNode.compute_results_to_parent trans_state_init sil_loc CXXNewExpr
               ~return:var_exp_typ init_stmt_info
      | _ ->
          init_expr_trans trans_state_init var_exp_typ init_stmt_info stmt_opt
    in
    (* [if (result) { init(result) }]: the condition is the pointer itself rather than a comparison
       with [null] so that Pulse does not record a comparison to null for it. *)
    let mk_null_checked_init_result (((var_exp, _), _) as acc) trans_state init_stmt_info =
      let init_trans_state =
        PriorityNode.force_claim_priority_node {trans_state with succ_nodes= []} init_stmt_info
      in
      let init_result =
        mk_init_result acc init_trans_state init_stmt_info
        |> PriorityNode.compute_result_to_parent init_trans_state sil_loc CXXNewExpr init_stmt_info
      in
      if List.is_empty init_result.control.root_nodes then init_result
      else
        let procdesc = context.procdesc in
        let join_node = Procdesc.create_node procdesc sil_loc Join_node [] in
        Procdesc.node_set_succs procdesc join_node ~normal:trans_state.succ_nodes ~exn:[] ;
        List.iter init_result.control.leaf_nodes ~f:(fun leaf ->
            Procdesc.node_set_succs procdesc leaf ~normal:[join_node] ~exn:[] ) ;
        let prune_non_null =
          create_prune_node procdesc ~branch:true ~negate_cond:false var_exp [] sil_loc Sil.Ik_bexp
        in
        Procdesc.node_set_succs procdesc prune_non_null ~normal:init_result.control.root_nodes
          ~exn:[] ;
        let prune_null =
          create_prune_node procdesc ~branch:false ~negate_cond:true var_exp [] sil_loc Sil.Ik_bexp
        in
        Procdesc.node_set_succs procdesc prune_null ~normal:[join_node] ~exn:[] ;
        mk_trans_result init_result.return
          { empty_control with
            root_nodes= [prune_non_null; prune_null]
          ; leaf_nodes= [join_node]
          ; cxx_temporary_markers_set= init_result.control.cxx_temporary_markers_set }
    in
    let mk_init_result =
      if should_null_check then mk_null_checked_init_result else mk_init_result
    in
    PriorityNode.force_sequential_with_acc sil_loc CXXNewExpr trans_state stmt_info
      ~mk_first:mk_call_new_result ~mk_second:mk_init_result ~mk_return:(fun ~fst ~snd:_ ->
        fst.return )


  and cxxDeleteExpr_trans trans_state stmt_info stmt_list delete_expr_info =
    let context = trans_state.context in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let is_array = delete_expr_info.Clang_ast_t.xdei_is_array in
    let fname = if is_array then BuiltinDecl.__delete_array else BuiltinDecl.__delete in
    let param = match stmt_list with [p] -> p | _ -> assert false in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
    let trans_state_param = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
    let result_trans_param = instruction trans_state_param param in
    let ret_id_typ, call_return = mk_fresh_void_return () in
    let call_instr =
      Sil.Call
        ( ret_id_typ
        , Exp.Const (Const.Cfun fname)
        , [result_trans_param.return]
        , sil_loc
        , CallFlags.default )
    in
    let call_res_trans = mk_trans_result call_return {empty_control with instrs= [call_instr]} in
    let all_res_trans =
      if false then
        (* FIXME (t10135167): call destructor on deleted pointer if it's not null *)
        (* Right now it's dead code hidden by the 'false' flag *)
        let deleted_type = delete_expr_info.Clang_ast_t.xdei_destroyed_type in
        (* create stmt_info with new pointer so that destructor call doesn't create a node *)
        let destruct_stmt_info =
          {stmt_info with Clang_ast_t.si_pointer= CAst_utils.get_fresh_pointer ()}
        in
        (* use mk_trans_result to avoid ending up with same instruction twice *)
        (* otherwise it would happen due to structutre of all_res_trans *)
        let this_res_trans_destruct = mk_trans_result result_trans_param.return empty_control in
        let destruct_res_trans =
          get_destructor_decl_ref deleted_type.Clang_ast_t.qt_type_ptr
          |> Option.map ~f:(fun destructor_decl_ref ->
              cxx_destructor_call_trans trans_state_pri destruct_stmt_info this_res_trans_destruct
                destructor_decl_ref ~is_injected_destructor:false ~is_inner_destructor:false )
        in
        result_trans_param :: (Option.to_list destruct_res_trans @ [call_res_trans])
        (* --- END OF DEAD CODE --- *)
      else [result_trans_param; call_res_trans]
    in
    PriorityNode.compute_results_to_parent trans_state_pri sil_loc (Call "delete") stmt_info
      ~return:call_return all_res_trans


  and materializeTemporaryExpr_trans trans_state stmt_info stmt_list expr_info =
    let context = trans_state.context in
    let temp_exp = match stmt_list with [p] -> p | _ -> assert false in
    let procdesc = context.CContext.procdesc in
    let pvar, typ_tmp = CVar_decl.materialize_cpp_temporary context stmt_info expr_info in
    let var_exp_typ = (Exp.Lvar pvar, typ_tmp) in
    let trans_state = {trans_state with var_exp_typ= Some var_exp_typ} in
    let res_trans = init_expr_trans trans_state var_exp_typ stmt_info (Some temp_exp) in
    let _, typ = res_trans.return in
    let var_data = ProcAttributes.default_var_data pvar typ in
    Procdesc.append_locals procdesc [var_data] ;
    res_trans


  and cxxBindTemporaryExpr_trans trans_state stmt_info stmt_list expr_info =
    (* Only create a temporary if there *isn't* already a variable to store the result into, eg [X x
       = X();] will generate a [CXXBindTemporaryExpr] to hold [X()] but clang doesn't expect a
       temporary to be actually created here as we can store the result in [x] directly (and have to
       since C++17 –in contexts where clang does expect the temporary to be created we'll get an
       intermediate copy or move constructor call, which in particular has the effect of setting
       [trans_state.var_exp_typ] to [None]).

       Since the presence of [trans_state.var_exp_typ] is highly dependent on the current context,
       [CScope.CXXTemporaries.get_destroyable_temporaries] will compute an over-approximation of the
       C++ temporaries needed by a given expression. We can tell which ones are actually used as
       they are recorded as local variables by [materializeTemporaryExpr_trans]. This trick is used
       by [exprWithCleanups_trans] to compute the accurate set of C++ temporaries to destroy. *)
    if Option.is_none trans_state.var_exp_typ then
      (* actually create a C++ temporary to hold the result of the sub-expression *)
      materializeTemporaryExpr_trans trans_state stmt_info stmt_list expr_info
    else
      (* do nothing and translate the sub-expression directly if we already have a variable to
         initialize *)
      parenExpr_trans trans_state stmt_info.Clang_ast_t.si_source_range stmt_list


  and compoundLiteralExpr_trans trans_state stmt_list stmt_info expr_info =
    let stmt = match stmt_list with [stmt] -> stmt | _ -> assert false in
    let var_exp_typ =
      if Option.is_some trans_state.var_exp_typ then trans_state.var_exp_typ
      else
        Some
          (create_var_exp_tmp_var trans_state expr_info ~var_name:"SIL_compound_literal__"
             ~clang_pointer:stmt_info.Clang_ast_t.si_pointer )
    in
    let trans_state' = {trans_state with var_exp_typ} in
    let res_trans = instruction trans_state' stmt in
    (* A literal that is a prvalue is a value, and in C++ it always is: [&(int){1}] is C only,
       where the literal is an lvalue and a use as a value carries its own [LValueToRValue] cast.
       Without this the parent of [(int){1} << 0], or of the vector literal an SSE intrinsic
       returns, gets the address of the temporary holding it. *)
    let is_prvalue =
      match expr_info.Clang_ast_t.ei_value_kind with `RValue -> true | `LValue | `XValue -> false
    in
    let holds_by_value (typ : Typ.t) =
      match typ.desc with
      | Tint _ | Tfloat _ | Tptr _ ->
          true
      | Tvoid ->
          (* vector types have no SIL type of their own; their elements are written like an
             array's and their value is read back the same way *)
          CType.is_vector_type expr_info.Clang_ast_t.ei_qual_type
      | _ ->
          false
    in
    match res_trans.return with
    | return_exp, return_typ when is_prvalue && holds_by_value return_typ ->
        let sil_loc =
          CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
            stmt_info
        in
        let deref_instr, deref_exp = dereference_var_sil (return_exp, return_typ) sil_loc in
        let control = {res_trans.control with instrs= res_trans.control.instrs @ [deref_instr]} in
        {res_trans with control; return= (deref_exp, return_typ)}
    | _ ->
        res_trans


  and cxxDynamicCastExpr_trans trans_state stmt_info stmts cast_qual_type =
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
    let trans_state' = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
    let context = trans_state.context in
    let subtype = Subtype.subtypes_cast in
    let tenv = context.CContext.tenv in
    let sil_loc =
      CLocation.location_of_stmt_info context.translation_unit_context.source_file stmt_info
    in
    let cast_type = CType_decl.qual_type_to_sil_type tenv cast_qual_type in
    let sizeof_expr =
      match cast_type.desc with
      | Typ.Tptr (typ, _) ->
          Exp.Sizeof {typ; nbytes= None; dynamic_length= None; subtype; nullable= false}
      | _ ->
          assert false
    in
    let builtin = Exp.Const (Const.Cfun BuiltinDecl.__cast) in
    let stmt = match stmts with [stmt] -> stmt | _ -> assert false in
    let res_trans_stmt = exec_with_glvalue_as_reference instruction trans_state' stmt in
    let exp = res_trans_stmt.return in
    let args = [exp; (sizeof_expr, StdTyp.void)] in
    let ret_id = Ident.create_fresh Ident.knormal in
    let call = Sil.Call ((ret_id, cast_type), builtin, args, sil_loc, CallFlags.default) in
    let res_ex = Exp.Var ret_id in
    let res_trans_dynamic_cast = {empty_control with instrs= [call]} in
    let all_res_trans = [res_trans_stmt.control; res_trans_dynamic_cast] in
    PriorityNode.compute_controls_to_parent trans_state_pri sil_loc CXXDynamicCast stmt_info
      all_res_trans
    |> mk_trans_result (res_ex, cast_type)


  and cxxDefaultExpr_trans trans_state default_expr_info =
    match default_expr_info.Clang_ast_t.xdaei_init_expr with
    | Some exp ->
        instruction trans_state exp
    | None ->
        assert false


  and call_function_with_args instr_name pname trans_state stmt_info ret_typ stmts =
    let sil_loc =
      CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
        stmt_info
    in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
    let trans_state_param = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
    let res_trans_subexpr_list =
      List.map ~f:(exec_with_glvalue_as_reference instruction trans_state_param) stmts
    in
    let args = collect_returns res_trans_subexpr_list in
    let sil_fun = Exp.Const (Const.Cfun pname) in
    let ret_id = Ident.create_fresh Ident.knormal in
    let call_instr = Sil.Call ((ret_id, ret_typ), sil_fun, args, sil_loc, CallFlags.default) in
    let res_trans_call =
      mk_trans_result (Exp.Var ret_id, ret_typ) {empty_control with instrs= [call_instr]}
    in
    let all_res_trans = res_trans_subexpr_list @ [res_trans_call] in
    PriorityNode.compute_results_to_parent trans_state_pri sil_loc instr_name stmt_info
      ~return:res_trans_call.return all_res_trans


  and gccAsmStmt_trans trans_state stmt_info stmts =
    call_function_with_args Procdesc.Node.GCCAsmStmt BuiltinDecl.__infer_skip_gcc_asm_stmt
      trans_state stmt_info StdTyp.void stmts


  and offsetOf_trans trans_state expr_info offset_of_expr_info stmt_info =
    match offset_of_expr_info.Clang_ast_t.ooe_literal with
    | Some integer_literal_info ->
        integerLiteral_trans trans_state expr_info integer_literal_info
    | None ->
        (* [offsetof] couldn't be evaluated as integer, return as a call to a builtin *)
        let typ = CType_decl.get_type_from_expr_info expr_info trans_state.context.CContext.tenv in
        (* We don't provide arguments to the builtin because due to translation we get gibberish.
           Ex: offsetof(struct foo, bar[i]) gets only [i] as stmt_list and no mentions of foo or bar. *)
        call_function_with_args (Procdesc.Node.Call "offsetof") BuiltinDecl.__builtin_offsetof
          trans_state stmt_info typ []


  and genericSelectionExprUnknown_trans trans_state stmt_info stmts =
    call_function_with_args Procdesc.Node.GenericSelectionExpr
      BuiltinDecl.__infer_generic_selection_expr trans_state stmt_info StdTyp.void stmts


  and objc_cxx_throw_trans trans_state stmt_info stmts =
    (* when the initialization of the exception object throws, its storage is released on the way
       to a handler, which is not translated, so no handler receives a std::bad_typeid thrown there *)
    call_function_with_args Procdesc.Node.ObjCCPPThrow BuiltinDecl.objc_cpp_throw
      {trans_state with bad_typeid_handler= None}
      stmt_info StdTyp.void stmts


  and cxxPseudoDestructorExpr_trans () =
    mk_trans_result
      (Exp.Const (Const.Cfun BuiltinDecl.__infer_skip_function), StdTyp.void)
      empty_control


  and cxxTypeidExpr_trans trans_state stmt_info stmts expr_info =
    let tenv = trans_state.context.CContext.tenv in
    let typ = CType_decl.get_type_from_expr_info expr_info tenv in
    let sil_loc =
      CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
        stmt_info
    in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
    (* A class is polymorphic when it declares or inherits a virtual function; a virtual base alone
       does not make it polymorphic. Each class is visited once, since a shared base is reachable
       along many paths. [None] when a definition is missing from the AST, which is not a proof
       that the class is not polymorphic. *)
    let is_polymorphic_record decl =
      let visited = Hashtbl.create (module Int) in
      let rec visit decl =
        let decl = CType_decl.get_record_definition decl in
        let key = (Clang_ast_proj.get_decl_tuple decl).Clang_ast_t.di_pointer in
        match Hashtbl.find visited key with
        | Some is_polymorphic ->
            is_polymorphic
        | None ->
            (* a class is never its own base; this only guards against a malformed AST *)
            Hashtbl.set visited ~key ~data:(Some false) ;
            let is_polymorphic =
              match decl with
              | Clang_ast_t.CXXRecordDecl (_, _, _, decls, _, _, record_info, class_info)
              | ClassTemplateSpecializationDecl
                  (_, _, _, decls, _, _, record_info, class_info, _, _, _) ->
                  if not record_info.rdi_is_complete_definition then None
                  else if List.exists decls ~f:CMethodProperties.is_cpp_virtual then Some true
                  else
                    List.fold (class_info.xrdi_bases @ class_info.xrdi_vbases) ~init:(Some false)
                      ~f:(fun acc base ->
                        match acc with
                        | Some true ->
                            acc
                        | _ -> (
                          match
                            (acc, Option.bind (CAst_utils.get_decl_from_typ_ptr base) ~f:visit)
                          with
                          | _, Some true ->
                              Some true
                          | Some false, Some false ->
                              Some false
                          | _ ->
                              None ) )
              | _ ->
                  None
            in
            Hashtbl.set visited ~key ~data:is_polymorphic ;
            is_polymorphic
      in
      visit decl
    in
    (* typeid evaluates its operand only when it is a glvalue of polymorphic class type. *)
    let is_evaluated_operand stmt =
      match Clang_ast_proj.get_expr_tuple stmt with
      | Some (_, _, {Clang_ast_t.ei_value_kind= `RValue}) ->
          false
      | Some (_, _, operand_info) -> (
        match (CType_decl.get_type_from_expr_info operand_info tenv).Typ.desc with
        | Tstruct _ ->
            Option.bind
              (CAst_utils.get_decl_from_typ_ptr operand_info.ei_qual_type.qt_type_ptr)
              ~f:is_polymorphic_record
            |> Option.value ~default:true
        | _ ->
            false )
      | None ->
          true
    in
    (* When the glvalue is obtained by applying unary [*] (or a subscript) to a null pointer, typeid
       throws std::bad_typeid instead of accessing it. As Clang's code generation does, look through
       parentheses, glvalue casts, the right operand of a comma and both arms of a conditional:
       typeid then tests the address of the glvalue for null. The result is [Some `Pointer] when
       that address is the pointer, and so null exactly when the pointer is: the casts on the way
       change only the type, and each arm of a conditional is such a glvalue. Otherwise it is [Some
       `Other]: a subscript adds its index to the pointer, a base or derived class conversion can
       move the address, and a reference [dynamic_cast] throws std::bad_cast for a null or
       mismatched operand before typeid tests anything. *)
    let rec glvalue_from_pointer_deref (stmt : Clang_ast_t.stmt) =
      match stmt with
      | `ParenExpr (_, [inner], _) ->
          glvalue_from_pointer_deref inner
      | `OpaqueValueExpr (_, _, _, {Clang_ast_t.ovei_source_expr= Some source}) ->
          glvalue_from_pointer_deref source
      | `BinaryOperator (_, [_; right], _, {Clang_ast_t.boi_kind= `Comma}) ->
          glvalue_from_pointer_deref right
      | `ConditionalOperator (_, [_; if_true; if_false], _)
      | `BinaryConditionalOperator (_, [if_true; _; _; if_false], _) -> (
        match (glvalue_from_pointer_deref if_true, glvalue_from_pointer_deref if_false) with
        | None, None ->
            None
        | Some `Pointer, Some `Pointer ->
            Some `Pointer
        | _ ->
            Some `Other )
      | `UnaryOperator (_, [inner], _, {Clang_ast_t.uoi_kind= `Extension}) ->
          glvalue_from_pointer_deref inner
      | `ArraySubscriptExpr (_, operands, _) ->
          (* the pointer an array decays to is never null *)
          if
            List.exists operands ~f:(fun operand ->
                match Clang_ast_proj.get_cast_kind operand with
                | Some `ArrayToPointerDecay ->
                    true
                | _ ->
                    false )
          then None
          else Some `Other
      | `UnaryOperator (_, _, _, {Clang_ast_t.uoi_kind= `Deref}) ->
          Some `Pointer
      | _ -> (
        match (Clang_ast_proj.get_cast_kind stmt, snd (Clang_ast_proj.get_stmt_tuple stmt)) with
        | Some cast_kind, [sub] -> (
          match Clang_ast_proj.get_expr_tuple sub with
          | Some (_, _, {Clang_ast_t.ei_value_kind= `LValue | `XValue}) -> (
            match cast_kind with
            | `NoOp | `LValueBitCast ->
                glvalue_from_pointer_deref sub
            | _ ->
                Option.map (glvalue_from_pointer_deref sub) ~f:(fun _ -> `Other) )
          | _ ->
              None )
        | _ ->
            None )
    in
    let operand_trans =
      match stmts with
      | [stmt] when is_evaluated_operand stmt ->
          let trans_state_param = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
          Some (stmt, instruction trans_state_param stmt)
      | _ ->
          None
    in
    let fun_name = BuiltinDecl.__cxx_typeid in
    let sil_fun = Exp.Const (Const.Cfun fun_name) in
    let ret_id = Ident.create_fresh Ident.knormal in
    let void_typ = StdTyp.void in
    let type_info_objc =
      ( Exp.Sizeof {typ; nbytes= None; dynamic_length= None; subtype= Subtype.exact; nullable= false}
      , void_typ )
    in
    let ret_exp = Exp.Var ret_id in
    (* a typeid expression is an lvalue: the builtin returns the address of the [std::type_info]
       object, which the result designates as other lvalues do *)
    let call operand =
      { empty_control with
        instrs=
          [ Sil.Call
              ( (ret_id, Typ.mk_ptr typ)
              , sil_fun
              , type_info_objc :: operand
              , sil_loc
              , CallFlags.default ) ] }
    in
    (* An evaluated operand is passed as the address of the glvalue, typed as a reference: typeid
       accesses it. When the glvalue is reached through a pointer, typeid throws std::bad_typeid
       instead if that address is null, and the address is passed as a pointer; when it is the
       pointer itself and a handler of an enclosing try receives the exception,
       [wire_bad_typeid_handlers] sends it there and marks the call [cf_bad_typeid_caught]. *)
    let all_res_trans =
      match operand_trans with
      | Some (stmt, trans_result) -> (
          let operand_exp = fst trans_result.return in
          match (Clang_ast_proj.get_expr_tuple stmt, glvalue_from_pointer_deref stmt) with
          | Some (_, _, operand_info), Some address ->
              let pointer_typ = Typ.mk_ptr (CType_decl.get_type_from_expr_info operand_info tenv) in
              ( match (address, trans_state.bad_typeid_handler) with
              | `Pointer, Some typeid_results ->
                  typeid_results := ret_id :: !typeid_results
              | _ ->
                  () ) ;
              [trans_result.control; call [(operand_exp, pointer_typ)]]
          | Some (_, _, operand_info), None ->
              let reference_typ =
                Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference
                  (CType_decl.get_type_from_expr_info operand_info tenv)
              in
              [trans_result.control; call [(operand_exp, reference_typ)]]
          | None, _ ->
              [trans_result.control; call [trans_result.return]] )
      | None ->
          [call []]
    in
    PriorityNode.compute_controls_to_parent trans_state_pri sil_loc CXXTypeidExpr stmt_info
      all_res_trans
    |> mk_trans_result (ret_exp, typ)


  and cxxStdInitializerListExpr_trans trans_state stmt_info stmts expr_info =
    let context = trans_state.context in
    let tenv = context.CContext.tenv in
    let sil_loc =
      CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
        stmt_info
    in
    let typ = CType_decl.qual_type_to_sil_type tenv expr_info.Clang_ast_t.ei_qual_type in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
    let trans_state_param = {trans_state_pri with succ_nodes= []; var_exp_typ= None} in
    let res_trans_subexpr_list = List.map ~f:(instruction trans_state_param) stmts in
    let args = collect_returns res_trans_subexpr_list in
    let ret_id = Ident.create_fresh Ident.knormal in
    let ret_exp = Exp.Var ret_id in
    let res_instr =
      let sil_fun = Exp.Const (Const.Cfun BuiltinDecl.__infer_initializer_list) in
      Sil.Call ((ret_id, typ), sil_fun, args, sil_loc, CallFlags.default)
    in
    let res_trans_call = mk_trans_result (ret_exp, typ) {empty_control with instrs= [res_instr]} in
    let all_res_trans = res_trans_subexpr_list @ [res_trans_call] in
    PriorityNode.compute_results_to_parent trans_state_pri sil_loc CXXStdInitializerListExpr
      stmt_info ~return:res_trans_call.return all_res_trans


  and binaryOperator_trans_with_cond trans_state stmt_info stmt_list expr_info binop_info =
    let open Clang_ast_t in
    match binop_info.boi_kind with
    | `LAnd | `LOr | `LT | `GT | `LE | `GE | `EQ | `NE ->
        (* For LAnd/LOr/comparison operators we compiles a binary expression bo into an semantic
           equivalent conditional operator 'bo ? 1:0'.
           The conditional operator takes care of shortcircuit when/where needed *)
        let bo = `BinaryOperator (stmt_info, stmt_list, expr_info, binop_info) in
        let cond = Ast_expressions.trans_with_conditional stmt_info expr_info [bo] in
        instruction trans_state cond
    | _ ->
        binaryOperator_trans trans_state binop_info stmt_info expr_info stmt_list


  and attributedStmt_trans trans_state stmt_info stmts attrs =
    match stmts with
    | [stmt] ->
        (* statement attributes ([[fallthrough]], [[likely]], loop hints from [#pragma unroll],
           [[clang::musttail]], ...) are hints that do not change the semantics of [stmt], and the
           condition of [[assume(cond)]] is never evaluated *)
        instruction trans_state stmt
    | _ ->
        CFrontend_errors.unimplemented __POS__ stmt_info.Clang_ast_t.si_source_range
          "attributedStmt with:@\nstmts=[%a]@\nattrs=[%a]@\n"
          (Pp.semicolon_seq (Pp.of_string ~f:Clang_ast_j.string_of_stmt))
          stmts
          (Pp.semicolon_seq (Pp.of_string ~f:Clang_ast_j.string_of_attribute))
          attrs


  and breakStmt_trans trans_state stmt_info =
    match trans_state.continuation with
    | Some bn -> (
        let trans_state' = {trans_state with succ_nodes= bn.break} in
        match inject_destructors Procdesc.Node.DestrBreakStmt trans_state' stmt_info with
        | Some ({control= {root_nodes= _ :: _}} as destr_trans_result) ->
            {destr_trans_result with control= {destr_trans_result.control with leaf_nodes= []}}
        | Some {control= {root_nodes= []}} | None ->
            mk_trans_result (mk_fresh_void_exp_typ ()) {empty_control with root_nodes= bn.break} )
    | None (* t21762295 *) ->
        CFrontend_errors.incorrect_assumption __POS__ stmt_info.Clang_ast_t.si_source_range
          "Break stmt without continuation: %a"
          (Pp.of_string ~f:Clang_ast_j.string_of_stmt_info)
          stmt_info


  (* search the label into the hashtbl - create a fake node eventually *)
  (* connect that node with this stmt, after destroying the variables that go out of scope *)
  and gotoStmt_trans trans_state stmt_info label_pointer label_name =
    let sil_loc =
      CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
        stmt_info
    in
    let label_node =
      GotoLabel.find_goto_label trans_state.context label_pointer label_name sil_loc
    in
    let root_nodes =
      match
        inject_destructors Procdesc.Node.DestrGotoStmt
          {trans_state with succ_nodes= [label_node]}
          stmt_info
      with
      | Some {control= {root_nodes= _ :: _ as root_nodes}} ->
          root_nodes
      | Some {control= {root_nodes= []}} | None ->
          [label_node]
    in
    mk_trans_result (mk_fresh_void_exp_typ ())
      {empty_control with root_nodes; leaf_nodes= trans_state.succ_nodes}


  and continueStmt_trans trans_state stmt_info =
    match trans_state.continuation with
    | Some bn -> (
        let trans_state' = {trans_state with succ_nodes= bn.continue} in
        match inject_destructors Procdesc.Node.DestrContinueStmt trans_state' stmt_info with
        | Some ({control= {root_nodes= _ :: _}} as destr_trans_result) ->
            {destr_trans_result with control= {destr_trans_result.control with leaf_nodes= []}}
        | Some {control= {root_nodes= []}} | None ->
            mk_trans_result (mk_fresh_void_exp_typ ()) {empty_control with root_nodes= bn.continue}
        )
    | None (* t21762295 *) ->
        CFrontend_errors.incorrect_assumption __POS__ stmt_info.Clang_ast_t.si_source_range
          "Continue stmt without continuation: %a"
          (Pp.of_string ~f:Clang_ast_j.string_of_stmt_info)
          stmt_info


  and add_cxx_temporaries_dtor_calls destr_kind expr_trans_result trans_state stmt_info temporaries
      =
    (* The source location of destructor should reflect the end of the statement *)
    let _, sloc2 = stmt_info.Clang_ast_t.si_source_range in
    let stmt_info = {stmt_info with Clang_ast_t.si_source_range= (sloc2, sloc2)} in
    (* ReturnStmt claims a priority with the same [stmt_info].
       New pointer is generated to avoid premature node creation *)
    let sil_loc =
      CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
        stmt_info
    in
    let dtor_call stmt_info trans_state destructor_decl_ref (temporary : CContext.cxx_temporary) =
      L.debug Capture Verbose "Destroying pointer %d@\n" stmt_info.Clang_ast_t.si_pointer ;
      let exp = Exp.Lvar temporary.pvar in
      let this_res_trans_destruct = mk_trans_result (exp, temporary.typ) empty_control in
      cxx_destructor_call_trans trans_state stmt_info this_res_trans_destruct destructor_decl_ref
        ~is_injected_destructor:true ~is_inner_destructor:false
    in
    (* call the destructor for the given temporary, return [(created_conditional, trans_result)]
       where [created_conditional] is true when we needed to create new nodes to conditionally
       destroy the temporary (hence the next instruction should also create its own new node to
       place before that) *)
    let destroy_one stmt_info trans_state (temporary : CContext.cxx_temporary) =
      L.debug Capture Verbose "destructing %a, trans_state=%a@\n" (Pvar.pp Pp.text_break)
        temporary.pvar pp_trans_state trans_state ;
      let open IOption.Let_syntax in
      let+ dtor_decl_ref = get_destructor_decl_ref temporary.qual_type.qt_type_ptr in
      match temporary.marker with
      | None ->
          (* simple case: no marker instrumentation: unconditionally destroy the temporary variable
             now *)
          (false, dtor_call stmt_info trans_state dtor_decl_ref temporary)
      | Some (marker_var, if_kind) ->
          (* generate [if marker_var then destroy_temporary() ;], i.e.:

             - a prune node [prune_true] for the case where [marker_var] is true

             - a prune node [prune_false] for the case where [marker_var] is false

             - a node [dtor_trans_result] for actually calling the destructor, the successor of
             [prune_true]

             - [join_node] to join [dtor_trans_result] and [prune_false] and continue with the
             successor node(s) of the translation [trans_state.succ_nodes] *)
          let proc_desc = trans_state.context.procdesc in
          let join_node = Procdesc.create_node proc_desc sil_loc Join_node [] in
          Procdesc.node_set_succs proc_desc join_node ~normal:trans_state.succ_nodes ~exn:[] ;
          (* create dtor call as a new node connected to the join node, force new node creation by
             creating a fresh pointer and calling [force_claim_priority_node] *)
          let dtor_trans_result =
            let stmt_info =
              {stmt_info with Clang_ast_t.si_pointer= CAst_utils.get_fresh_pointer ()}
            in
            let dtor_trans_state =
              let trans_state = PriorityNode.force_claim_priority_node trans_state stmt_info in
              {trans_state with succ_nodes= [join_node]}
            in
            dtor_call stmt_info dtor_trans_state dtor_decl_ref temporary
            |> PriorityNode.compute_result_to_parent dtor_trans_state sil_loc
                 (Destruction destr_kind) stmt_info
          in
          (* create prune nodes *)
          let marker_id = Ident.create_fresh Ident.knormal in
          let deref_marker_var =
            [Sil.Load {id= marker_id; e= Lvar marker_var; typ= StdTyp.boolean; loc= sil_loc}]
          in
          let prune_true =
            create_prune_node proc_desc ~branch:true ~negate_cond:false (Var marker_id)
              deref_marker_var sil_loc if_kind
          in
          let prune_false =
            create_prune_node proc_desc ~branch:false ~negate_cond:true (Var marker_id)
              deref_marker_var sil_loc if_kind
          in
          Procdesc.node_set_succs proc_desc prune_false ~normal:[join_node] ~exn:[] ;
          Procdesc.node_set_succs proc_desc prune_true ~normal:dtor_trans_result.control.root_nodes
            ~exn:[] ;
          let trans_result =
            let control =
              {empty_control with root_nodes= [prune_true; prune_false]; leaf_nodes= [join_node]}
            in
            mk_trans_result (Var marker_id, StdTyp.boolean) control
          in
          (true, trans_result)
    in
    let rec destroy_all stmt_info trans_results_acc trans_state = function
      | [] ->
          trans_results_acc
      | temporary :: temporaries -> (
        match destroy_one stmt_info trans_state temporary with
        | None ->
            destroy_all stmt_info trans_results_acc trans_state temporaries
        | Some (new_node_created, trans_result) ->
            let stmt_info, trans_state =
              if new_node_created then
                (* force the creation of another new node so that it can be placed *before* (in CFG
                   order) the translation of the previous temporary destruction *)
                let stmt_info =
                  {stmt_info with Clang_ast_t.si_pointer= CAst_utils.get_fresh_pointer ()}
                in
                (stmt_info, PriorityNode.force_claim_priority_node trans_state stmt_info)
              else (stmt_info, trans_state)
            in
            destroy_all stmt_info (trans_result :: trans_results_acc) trans_state temporaries )
    in
    L.debug Capture Verbose "Destroying [%a] in state %a@\n" CContext.CXXTemporarySet.pp temporaries
      pp_trans_state trans_state ;
    match destroy_all stmt_info [] trans_state (CContext.CXXTemporarySet.elements temporaries) with
    | [] ->
        expr_trans_result
    | _ :: _ as destr_trans_results ->
        (* wire [destr_trans_result] after [expr_trans_result] in CFG order *)
        PriorityNode.compute_results_to_parent trans_state sil_loc (Destruction destr_kind)
          stmt_info ~return:expr_trans_result.return
          (expr_trans_result :: destr_trans_results)


  and exprWithCleanups_trans trans_state stmt_info stmt_list =
    L.debug Capture Verbose "ExprWithCleanups trans_state={succ_nodes=[%a]}@\n"
      (Pp.seq Procdesc.Node.pp) trans_state.succ_nodes ;
    let loc =
      CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
        stmt_info
    in
    (* We need to pass a set of temporaries to destroy to the translation of the sub-expression but
       we cannot know exactly what they will be until *after* the translation (see also
       [CXXBindTemporaryExpr])... Fortunately the translation of the sub-expression only needs to
       know a *superset* of the temporaries to destroy, which is easier to compute. We'll get the
       real set of temporaries to destroy after when filtering to keep only those that are local
       variables. *)
    let temporaries_to_destroy =
      CScope.CXXTemporaries.get_destroyable_temporaries trans_state.context stmt_list
    in
    let[@warning "-partial-match"] [stmt] = stmt_list in
    let temporaries_constructor_markers =
      CContext.CXXTemporarySet.fold
        (fun {CContext.pvar; typ; marker} markers ->
          match marker with
          | None ->
              markers
          | Some (marker_pvar, _if_kind) ->
              Pvar.Map.add pvar (marker_pvar, typ) markers )
        temporaries_to_destroy trans_state.context.temporaries_constructor_markers
    in
    (* translate the sub-expression in its own node(s) so we can inject code for managing
       conditional destructor markers before and after its nodes *)
    let trans_state =
      PriorityNode.force_claim_priority_node
        {trans_state with context= {trans_state.context with temporaries_constructor_markers}}
        stmt_info
    in
    let sub_expr_result = instruction trans_state stmt in
    (* HACK: we can know which C++ temporaries were actually used by the translation of the
       sub-expression by inspecting the local variables *)
    let temporaries_to_destroy =
      CContext.CXXTemporarySet.filter
        (fun {CContext.pvar} -> Procdesc.is_local trans_state.context.procdesc pvar)
        temporaries_to_destroy
    in
    L.debug Capture Verbose "sub_expr_result.control=%a@\n" pp_control sub_expr_result.control ;
    let init_markers_to_zero_instrs =
      CContext.CXXTemporarySet.fold
        (fun {CContext.marker} instrs ->
          match marker with
          | None ->
              instrs
          | Some (marker_pvar, _if_kind) ->
              Sil.Metadata
                (VariableLifetimeBegins
                   {pvar= marker_pvar; typ= StdTyp.boolean; loc; is_cpp_structured_binding= false}
                )
              :: Sil.Store {e1= Lvar marker_pvar; e2= Exp.zero; typ= StdTyp.boolean; loc}
              :: instrs )
        temporaries_to_destroy []
    in
    let markers_var_data =
      CContext.CXXTemporarySet.fold
        (fun {CContext.marker} vds ->
          match marker with
          | None ->
              vds
          | Some (marker_pvar, _if_kind) ->
              let var_data = ProcAttributes.default_var_data marker_pvar StdTyp.boolean in
              var_data :: vds )
        temporaries_to_destroy []
    in
    Procdesc.append_locals trans_state.context.procdesc markers_var_data ;
    let init_then_sub_expr_result =
      if List.is_empty init_markers_to_zero_instrs then sub_expr_result
      else
        (* another new node so the initialization of markers really happens before the current node
           *)
        let stmt_info = {stmt_info with Clang_ast_t.si_pointer= CAst_utils.get_fresh_pointer ()} in
        let trans_state = PriorityNode.force_claim_priority_node trans_state stmt_info in
        let markers_init_result =
          PriorityNode.compute_result_to_parent trans_state loc ExprWithCleanups stmt_info
            (mk_trans_result (Exp.zero, StdTyp.boolean)
               {empty_control with instrs= init_markers_to_zero_instrs} )
        in
        PriorityNode.compute_results_to_parent trans_state loc ExprWithCleanups stmt_info
          ~return:sub_expr_result.return
          [markers_init_result; sub_expr_result]
    in
    let result =
      add_cxx_temporaries_dtor_calls Procdesc.Node.DestrTemporariesCleanup init_then_sub_expr_result
        trans_state stmt_info temporaries_to_destroy
    in
    if List.is_empty result.control.cxx_temporary_markers_set then result
    else
      (* we know that there cannot be nested ExprWithCleanups so it's safe to remove all markers *)
      {result with control= {result.control with cxx_temporary_markers_set= []}}


  (** Initialise the object the ramp function of a coroutine returns, in the slot the caller reads
      it from. This is the assignment half of [returnStmt_trans]: it must not jump to the exit node
      because the body of the coroutine still has to run. *)
  and coroutineReturnObject_trans trans_state stmt_info return_value =
    let context = trans_state.context in
    let procdesc = context.CContext.procdesc in
    let sil_loc =
      CLocation.location_of_stmt_info context.CContext.translation_unit_context.source_file
        stmt_info
    in
    let trans_state_pri = PriorityNode.try_claim_priority_node trans_state stmt_info in
    let ret_exp, ret_typ, var_control =
      match context.CContext.return_param_typ with
      | Some ret_param_typ ->
          let pvar =
            Pvar.mk
              (Mangled.from_string CFrontend_config.return_param)
              (Procdesc.get_proc_name procdesc)
          in
          let id = Ident.create_fresh Ident.knormal in
          let instr = Sil.Load {id; e= Exp.Lvar pvar; typ= ret_param_typ; loc= sil_loc} in
          let ret_typ = match ret_param_typ.desc with Typ.Tptr (t, _) -> t | _ -> assert false in
          (Exp.Var id, ret_typ, Some {empty_control with instrs= [instr]})
      | None ->
          (Exp.Lvar (Procdesc.get_ret_var procdesc), Procdesc.get_ret_type procdesc, None)
    in
    let res_trans_value =
      instruction
        {trans_state_pri with succ_nodes= []; var_exp_typ= Some (ret_exp, ret_typ)}
        return_value
    in
    let store_control =
      (* [get_return_object()] usually writes its result through [ret_exp] itself *)
      if List.exists res_trans_value.control.initd_exps ~f:(Exp.equal ret_exp) then empty_control
      else
        let sil_expr, _ = res_trans_value.return in
        { empty_control with
          instrs= [Sil.Store {e1= ret_exp; typ= ret_typ; e2= sil_expr; loc= sil_loc}] }
    in
    let var_control =
      Option.map var_control ~f:(fun control ->
          (* force node creation so that the load lands before the value is computed *)
          let trans_state = PriorityNode.force_claim_priority_node trans_state_pri stmt_info in
          PriorityNode.compute_control_to_parent trans_state sil_loc ReturnStmt stmt_info control )
    in
    PriorityNode.compute_controls_to_parent trans_state_pri sil_loc ReturnStmt stmt_info
      (Option.to_list var_control @ [res_trans_value.control; store_control])
    |> mk_trans_result res_trans_value.return


  and coroutineBodyStmt_trans trans_state stmt_info body_ptr promise_ptr return_value =
    let source_range = stmt_info.Clang_ast_t.si_source_range in
    let body = CAst_utils.get_stmt_exn body_ptr source_range in
    let promise = CAst_utils.get_stmt_exn promise_ptr source_range in
    (* C++ creates the return object before the body runs and hands it to the
       caller when the coroutine first suspends or completes. Translating it as a return statement
       placed after the body left it unreachable as soon as the body ended in [co_return], so the
       caller never received it and everything the promise owned looked unreachable. *)
    let coroutine_ramp trans_state =
      let control, returns =
        exec_trans_instrs trans_state
          [ get_clang_stmt_trans Procdesc.Node.CompoundStmt promise
          ; (fun trans_state -> coroutineReturnObject_trans trans_state stmt_info return_value)
          ; get_clang_stmt_trans Procdesc.Node.CompoundStmt body ]
      in
      mk_trans_result (last_or_mk_fresh_void_exp_typ returns) control
    in
    coroutine_ramp trans_state
    |> node_creation_to_parent Procdesc.Node.DefineBody trans_state stmt_info


  and coreturnStmt_trans trans_state stmt_info operand_opt promise_call_opt =
    let sil_loc =
      CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
        stmt_info
    in
    PriorityNode.force_sequential sil_loc ReturnStmt trans_state stmt_info
      ~mk_first_opt:(fun trans_state stmt_info ->
        let args =
          match promise_call_opt with
          | None ->
              Option.to_list operand_opt
          | Some promise_call ->
              (* [return_value] already contains the operand. A void operand is evaluated
                 separately because [return_void] takes no argument. *)
              let separate_operand =
                Option.filter operand_opt ~f:(fun operand ->
                    match Clang_ast_proj.get_expr_tuple operand with
                    | Some (_, _, expr_info) -> (
                      match
                        (CType_decl.get_type_from_expr_info expr_info trans_state.context.tenv).desc
                      with
                      | Tvoid ->
                          true
                      | _ ->
                          false )
                    | None ->
                        true )
              in
              Option.to_list separate_operand @ [promise_call]
        in
        Some
          (call_function_with_args Procdesc.Node.ReturnStmt BuiltinDecl.__builtin_cxx_co_return
             trans_state stmt_info StdTyp.void args ) )
      ~mk_second:(fun trans_state _fresh_stmt_info ->
        (* a plain [return;]: the object the caller gets was already stored in the return slot
           before the body ran, so returning a value here would overwrite it with a fresh one.

           Pass the ORIGINAL statement info, not the fresh one [force_sequential] makes to keep
           node identities apart: the locals to destroy here were recorded by [CScope] under
           this statement's own pointer, and looking them up under a fresh one finds nothing,
           which is how [co_return] came to leave its locals undestroyed. *)
        returnStmt_trans trans_state stmt_info [] )
      ~mk_return:(fun ~fst ~snd:_ -> fst.return)


  and coroutineSuspendExpr_trans trans_state stmt_info expr_info cse_operand =
    (* confuse [co_await] and [co_yield] because for now we don't care about their accurate
       semantics anywhere *)
    let return_type =
      CType_decl.qual_type_to_sil_type trans_state.context.tenv expr_info.Clang_ast_t.ei_qual_type
    in
    call_function_with_args Procdesc.Node.ReturnStmt BuiltinDecl.__builtin_cxx_co_await trans_state
      stmt_info return_type [cse_operand]


  (* Expect that this doesn't happen *)
  and undefined_expr trans_state expr_info =
    let tenv = trans_state.context.CContext.tenv in
    let typ = CType_decl.get_type_from_expr_info expr_info tenv in
    mk_trans_result (CTrans_utils.undefined_expression (), typ) empty_control


  (** no-op translated for unsupported instructions that will at least translate subexpressions *)
  and skip_unimplemented ~pp_unimplemented trans_state stmt_info ret_typ stmts =
    let has_args =
      (* if the sub-statements are expressions then they can reasonably be assumed to be arguments
         to some unknown effect that the unimplemented statement kind has; if not then said
         statement is something else. In any case if the sub-statements are *not* expressions then
         treating them as arguments in [call_function_with_args] below will crash. *)
      List.for_all stmts ~f:(fun stmt -> Clang_ast_proj.get_expr_tuple stmt |> Option.is_some)
    in
    let args = if has_args then stmts else [] in
    L.debug Capture Medium "Skipping unimplemented %t" pp_unimplemented ;
    call_function_with_args Procdesc.Node.Skip BuiltinDecl.__infer_skip trans_state stmt_info
      ret_typ args


  and instruction trans_state instr = instruction_log trans_state instr

  (** Translates a clang instruction into SIL instructions. It takes a a [trans_state] containing
      current info on the translation and it returns a [trans_result].*)
  and instruction_log =
    (* log errors only at the innermost recursive call *)
    let logged_error = ref false in
    fun trans_state instr ->
      let pp_pointer f instr =
        let {Clang_ast_t.si_pointer}, _ = Clang_ast_proj.get_stmt_tuple instr in
        Format.pp_print_int f si_pointer
      in
      L.debug Capture Verbose
        "Translating statement '%a' (pointer= '%a')@\n@[<hv2>  trans_state=%a@\n"
        (Pp.of_string ~f:Clang_ast_proj.get_stmt_kind_string)
        instr pp_pointer instr pp_trans_state trans_state ;
      let trans_result =
        try instruction_scope trans_state instr
        with e ->
          IExn.reraise_after e ~f:(fun () ->
              let should_log_error = not !logged_error in
              if should_log_error then (
                (* prevent from displaying the same issue multiple times as we climb up the call
                   stack *)
                logged_error := true ;
                let {Clang_ast_t.si_source_range}, _ = Clang_ast_proj.get_stmt_tuple instr in
                let source_file =
                  trans_state.context.CContext.translation_unit_context.CFrontend_config.source_file
                in
                let loc_start =
                  CLocation.location_of_source_range ~pick_location:`Start source_file
                    si_source_range
                in
                let loc_end =
                  CLocation.location_of_source_range ~pick_location:`End source_file si_source_range
                in
                (* Unfortunately this triggers regularly so do not show the message on the console
                   unless asked to do so or if the error will crash the frontend. *)
                let should_display_error =
                  Config.debug_level_capture >= 1
                  ||
                  match e with
                  | CFrontend_errors.Unimplemented _ | CFrontend_errors.IncorrectAssumption _ ->
                      (* these are caught by default, do not print messages unless asked to do so *)
                      false
                  | _ ->
                      (* we are going to crash, print message for more context *)
                      true
                in
                (if should_display_error then L.internal_error else L.debug Capture Quiet)
                  "%a: ERROR translating statement '%a'@\n" Location.pp_range (loc_start, loc_end)
                  (Pp.of_string ~f:Clang_ast_proj.get_stmt_kind_string)
                  instr ) )
      in
      L.debug Capture Verbose
        "@]@\nResult of translating statement '%a' (pointer= '%a')@\ncontrol=%a@\n"
        (Pp.of_string ~f:Clang_ast_proj.get_stmt_kind_string)
        instr pp_pointer instr pp_control trans_result.control ;
      (* don't forget to reset this so we output messages for future errors too *)
      logged_error := false ;
      trans_result


  (** inject destructors at the end of the translation of the statement if the context map says
      there are variables to destruct *)
  and instruction_scope trans_state stmt =
    let stmt_info, _ = Clang_ast_proj.get_stmt_tuple stmt in
    let destr_trans_result =
      (* Statements that break control flow will inject appropriate destructor calls themselves and
         trying to insert them again here would be wasteful and produce nodes that are "unconnected"
         (without a predecessor in the CFG) since the inner statement translation will, well.. break
         control flow. *)
      if CScope.breaks_control_flow stmt then (
        L.debug Capture Verbose "break of control flow detected, skipping destructor injection@\n" ;
        None )
      else inject_destructors Procdesc.Node.DestrScope trans_state stmt_info
    in
    (* adjust successors of the translation of [stmt] to point at the injected destructors *)
    let trans_state =
      match destr_trans_result with
      | Some {control= {root_nodes= []}} | None ->
          trans_state
      | Some {control= {root_nodes}} ->
          {trans_state with succ_nodes= root_nodes}
    in
    let stmt_result = instruction_insert_cxx_temporary_markers trans_state stmt in
    match destr_trans_result with
    | None | Some {control= {leaf_nodes= []}} ->
        stmt_result
    | Some {control= {leaf_nodes}} ->
        {stmt_result with control= {stmt_result.control with leaf_nodes}}


  (** Instrument program to know when C++ temporaries created conditionally have indeed been created
      and need to be destroyed. This is a common compilation scheme for temporary variables created
      conditionally in expressions, due to either [a?b:c] or short-circuiting of [&&] or [||].

      Similarly to [exprWithCleanups_trans], only act on the C++ temporaries that we ended up using
      in the translation of the sub-expression. Here the fact we only take variables initialized by
      the sub-expression ensures that this is always the case. *)
  and instruction_insert_cxx_temporary_markers trans_state stmt =
    let stmt_result = instruction_translate trans_state stmt in
    let stmt_info, _ = Clang_ast_proj.get_stmt_tuple stmt in
    let loc =
      CLocation.location_of_stmt_info trans_state.context.translation_unit_context.source_file
        stmt_info
    in
    let instrs, cxx_temporary_markers_set =
      List.fold stmt_result.control.initd_exps
        ~init:([], stmt_result.control.cxx_temporary_markers_set)
        ~f:(fun ((instrs, markers_set) as acc) initd_exp ->
          match initd_exp with
          | Exp.Lvar initd_pvar -> (
            match
              Pvar.Map.find_opt initd_pvar trans_state.context.temporaries_constructor_markers
            with
            | Some (marker_var, _)
              when not
                     (List.mem ~equal:Pvar.equal stmt_result.control.cxx_temporary_markers_set
                        marker_var ) ->
                (* to avoid adding the marker-setting instruction for every super-expression of the
                   current one, add it to the list of marker variables set and do not create the
                   instruction if it's already in that list *)
                let store_marker =
                  Sil.Store {e1= Lvar marker_var; typ= StdTyp.boolean; e2= Exp.one; loc}
                in
                (store_marker :: instrs, marker_var :: markers_set)
            | _ ->
                acc )
          | _ ->
              acc )
    in
    if List.is_empty instrs then stmt_result
    else
      let control =
        PriorityNode.compute_controls_to_parent trans_state loc CXXTemporaryMarkerSet stmt_info
          [stmt_result.control; {empty_control with instrs}]
      in
      let control = {control with cxx_temporary_markers_set} in
      {stmt_result with control}


  and instruction_translate trans_state (instr : Clang_ast_t.stmt) =
    match instr with
    | `GotoStmt (stmt_info, _, {Clang_ast_t.gsi_label; gsi_pointer}) ->
        gotoStmt_trans trans_state stmt_info gsi_pointer gsi_label
    | `LabelStmt (stmt_info, stmt_list, {Clang_ast_t.lsi_label; lsi_pointer}) ->
        labelStmt_trans trans_state stmt_info stmt_list lsi_pointer lsi_label
    | `ArraySubscriptExpr (_, stmt_list, expr_info) ->
        arraySubscriptExpr_trans trans_state expr_info stmt_list
    | `BinaryOperator (stmt_info, stmt_list, expr_info, binop_info) ->
        binaryOperator_trans_with_cond trans_state stmt_info stmt_list expr_info binop_info
    | `AtomicExpr (stmt_info, stmt_list, expr_info, atomic_info) ->
        atomicExpr_trans trans_state atomic_info stmt_info expr_info stmt_list
    | `CallExpr (stmt_info, stmt_list, ei) | `UserDefinedLiteral (stmt_info, stmt_list, ei) ->
        callExpr_trans trans_state stmt_info stmt_list ei
    | `ConstantExpr (_, _, expr_info, {Clang_ast_t.ce_literal= Some integer_literal_info}) ->
        (* the sub-expression is only evaluated at compile time *)
        integerLiteral_trans trans_state expr_info integer_literal_info
    | `ConstantExpr (_, stmt_list, _, _) -> (
      match stmt_list with
      | [stmt] ->
          (* Clang wraps in a ConstantExpr only what the compiler evaluates: an immediate
             invocation, a case label, a template argument and the like. The value is exported for
             integers only, so the operand stands for it here, its calls marked as compile-time. *)
          instruction_translate {trans_state with is_constant_evaluated= true} stmt
      | stmts ->
          L.die InternalError "Expected exactly one statement in ConstantExpr, got %d"
            (List.length stmts) )
    | `CXXMemberCallExpr (stmt_info, stmt_list, ei) ->
        cxxMemberCallExpr_trans trans_state stmt_info stmt_list ei
    | `CXXOperatorCallExpr (stmt_info, stmt_list, ei) ->
        callExpr_trans trans_state stmt_info stmt_list ei
    | `CXXConstructExpr (stmt_info, stmt_list, expr_info, cxx_constr_info)
    | `CXXTemporaryObjectExpr (stmt_info, stmt_list, expr_info, cxx_constr_info) ->
        cxxConstructExpr_trans trans_state stmt_info stmt_list expr_info cxx_constr_info
          ~is_inherited_ctor:false
    | `CXXInheritedCtorInitExpr (stmt_info, stmt_list, expr_info, cxx_construct_inherited_expr_info)
      ->
        cxxConstructExpr_trans trans_state stmt_info stmt_list expr_info
          cxx_construct_inherited_expr_info ~is_inherited_ctor:true
    | `ObjCMessageExpr (stmt_info, stmt_list, expr_info, obj_c_message_expr_info) ->
        objCMessageExpr_trans trans_state stmt_info obj_c_message_expr_info stmt_list expr_info
    | `CompoundStmt (_, stmt_list) ->
        (* No node for this statement. We just collect its statement list*)
        compoundStmt_trans trans_state stmt_list
    | `ConditionalOperator (stmt_info, stmt_list, expr_info) ->
        (* Ternary operator "cond ? exp1 : exp2" *)
        conditionalOperator_trans trans_state stmt_info stmt_list expr_info
    | `IfStmt (stmt_info, _, ({Clang_ast_t.isi_is_consteval= true} as if_stmt_info)) ->
        constevalIfStmt_trans trans_state stmt_info if_stmt_info
    | `IfStmt (stmt_info, _, ({Clang_ast_t.isi_is_constexpr= true} as if_stmt_info)) ->
        constexprIfStmt_trans trans_state stmt_info if_stmt_info
    | `IfStmt (stmt_info, _, if_stmt_info) ->
        ifStmt_trans trans_state stmt_info if_stmt_info
    | `SwitchStmt (stmt_info, _, switch_stmt_info) ->
        switchStmt_trans trans_state stmt_info switch_stmt_info
    | `CaseStmt (stmt_info, stmt_list) ->
        caseStmt_trans trans_state stmt_info stmt_list
    | `DefaultStmt (stmt_info, stmt_list) ->
        defaultStmt_trans trans_state stmt_info stmt_list
    | `StmtExpr ({si_source_range}, stmt_list, _)
    | `CXXRewrittenBinaryOperator ({si_source_range}, stmt_list, _) ->
        stmtExpr_trans trans_state si_source_range stmt_list
    | `ForStmt (stmt_info, [init; decl_stmt; condition; increment; body]) ->
        forStmt_trans trans_state ~init ~decl_stmt ~condition ~increment ~body stmt_info
    | `WhileStmt (stmt_info, [condition; body]) ->
        whileStmt_trans trans_state ~decl_stmt:None ~condition ~body stmt_info
    | `WhileStmt (stmt_info, [decl_stmt; condition; body]) ->
        whileStmt_trans trans_state ~decl_stmt:(Some decl_stmt) ~condition ~body stmt_info
    | `DoStmt (stmt_info, [body; condition]) ->
        doStmt_trans trans_state ~condition ~body stmt_info
    | `CXXForRangeStmt (stmt_info, stmt_list) ->
        cxxForRangeStmt_trans trans_state stmt_info stmt_list
    | `ObjCForCollectionStmt (stmt_info, [item; items; body]) ->
        objCForCollectionStmt_trans trans_state item items body stmt_info
    | `NullStmt _ ->
        no_op_trans trans_state.succ_nodes
    | `CompoundAssignOperator (stmt_info, stmt_list, expr_info, binary_operator_info, _) ->
        binaryOperator_trans trans_state binary_operator_info stmt_info expr_info stmt_list
    | `DeclStmt (stmt_info, _, decl_list) ->
        declStmt_trans trans_state decl_list stmt_info
    | `DeclRefExpr (stmt_info, _, expr_info, decl_ref_expr_info) ->
        declRefExpr_trans trans_state stmt_info expr_info decl_ref_expr_info
    | `ObjCPropertyRefExpr (_, stmt_list, _, property_ref_expr) ->
        objCPropertyRefExpr_trans trans_state stmt_list property_ref_expr
    | `CXXThisExpr (stmt_info, _, expr_info) ->
        cxxThisExpr_trans trans_state stmt_info expr_info
    | `OpaqueValueExpr (stmt_info, _, _, opaque_value_expr_info) ->
        opaqueValueExpr_trans trans_state opaque_value_expr_info
          stmt_info.Clang_ast_t.si_source_range
    | `PseudoObjectExpr (_, stmt_list, _) ->
        pseudoObjectExpr_trans trans_state stmt_list
    | `UnaryExprOrTypeTraitExpr (stmt_info, stmt_list, expr_info, unary_expr_or_type_trait_expr_info)
      ->
        unaryExprOrTypeTraitExpr_trans trans_state stmt_info stmt_list expr_info
          unary_expr_or_type_trait_expr_info
    | `ImplicitCastExpr (stmt_info, stmt_list, expr_info, cast_kind, _)
    | `BuiltinBitCastExpr (stmt_info, stmt_list, expr_info, cast_kind, _)
    | `CStyleCastExpr (stmt_info, stmt_list, expr_info, cast_kind, _)
    | `CXXReinterpretCastExpr (stmt_info, stmt_list, expr_info, cast_kind, _, _)
    | `CXXConstCastExpr (stmt_info, stmt_list, expr_info, cast_kind, _, _)
    | `CXXFunctionalCastExpr (stmt_info, stmt_list, expr_info, cast_kind, _) ->
        cast_exprs_trans trans_state stmt_info stmt_list expr_info cast_kind
    | `CXXStaticCastExpr (stmt_info, stmt_list, expr_info, cast_kind, qual_type, _) ->
        cast_exprs_trans trans_state ~cxx_static_cast:qual_type stmt_info stmt_list expr_info
          cast_kind
    | `ObjCBridgedCastExpr (stmt_info, stmt_list, expr_info, cast_kind, _, objc_bridge_cast_ei) ->
        let objc_bridge_cast_kind = objc_bridge_cast_ei.Clang_ast_t.obcei_cast_kind in
        cast_exprs_trans trans_state stmt_info stmt_list expr_info ~objc_bridge_cast_kind cast_kind
    | `IntegerLiteral (_, _, expr_info, integer_literal_info) ->
        integerLiteral_trans trans_state expr_info integer_literal_info
    | `OffsetOfExpr (stmt_info, _, expr_info, offset_of_expr_info) ->
        offsetOf_trans trans_state expr_info offset_of_expr_info stmt_info
    | `StringLiteral (_, _, expr_info, str_list) ->
        stringLiteral_trans trans_state expr_info (String.concat ~sep:"" str_list)
    | `GNUNullExpr (_, _, expr_info) ->
        gNUNullExpr_trans trans_state expr_info
    | `CXXNullPtrLiteralExpr (_, _, expr_info) ->
        nullPtrExpr_trans trans_state expr_info
    | `ObjCSelectorExpr (_, _, expr_info, selector) ->
        objCSelectorExpr_trans trans_state expr_info selector
    | `ObjCEncodeExpr (_, _, expr_info, objc_encode_expr_info) ->
        objCEncodeExpr_trans trans_state expr_info objc_encode_expr_info
    | `ObjCProtocolExpr (_, _, expr_info, decl_ref) ->
        objCProtocolExpr_trans trans_state expr_info decl_ref
    | `ObjCIvarRefExpr (stmt_info, stmt_list, _, obj_c_ivar_ref_expr_info) ->
        objCIvarRefExpr_trans trans_state stmt_info stmt_list obj_c_ivar_ref_expr_info
    | `MemberExpr (stmt_info, stmt_list, expr_info, member_expr_info) ->
        memberExpr_trans trans_state stmt_info stmt_list expr_info member_expr_info
    | `UnaryOperator (stmt_info, stmt_list, expr_info, unary_operator_info) ->
        if
          is_logical_negation_of_int trans_state.context.CContext.tenv expr_info unary_operator_info
        then
          let conditional =
            Ast_expressions.trans_negation_with_conditional stmt_info expr_info stmt_list
          in
          instruction trans_state conditional
        else unaryOperator_trans trans_state stmt_info expr_info stmt_list unary_operator_info
    | `ReturnStmt (stmt_info, stmt_list) ->
        returnStmt_trans trans_state stmt_info stmt_list
    | `ExprWithCleanups (stmt_info, stmt_list, _, _) ->
        exprWithCleanups_trans trans_state stmt_info stmt_list
    | `ParenExpr ({Clang_ast_t.si_source_range}, stmt_list, _) ->
        parenExpr_trans trans_state si_source_range stmt_list
    | `ObjCBoolLiteralExpr (_, _, expr_info, n)
    | `CharacterLiteral (_, _, expr_info, n)
    | `CXXBoolLiteralExpr (_, _, expr_info, n) ->
        characterLiteral_trans trans_state expr_info n
    | `FixedPointLiteral (_, _, expr_info, float_string)
    | `FloatingLiteral (_, _, expr_info, float_string) ->
        floatingLiteral_trans trans_state expr_info float_string
    | `CXXScalarValueInitExpr (_, _, expr_info) ->
        cxxScalarValueInitExpr_trans trans_state expr_info
    | `ObjCBoxedExpr (stmt_info, stmts, info, boxed_expr_info) ->
        (* Sometimes clang does not return a boxing method (a name of function to apply), e.g.,
           [@("str")].  In that case, it uses "unknownSelector:" instead of giving up the
           translation. *)
        let sel =
          Option.value boxed_expr_info.Clang_ast_t.obei_boxing_method ~default:"unknownSelector:"
        in
        objCBoxedExpr_trans trans_state info sel stmt_info stmts
    | `ObjCArrayLiteral (stmt_info, stmts, expr_info, array_literal_info) ->
        objCArrayLiteral_trans trans_state expr_info stmt_info stmts array_literal_info
    | `ObjCDictionaryLiteral (stmt_info, stmts, expr_info, dict_literal_info) ->
        objCDictionaryLiteral_trans trans_state expr_info stmt_info stmts dict_literal_info
    | `ObjCStringLiteral (stmt_info, stmts, info) ->
        objCStringLiteral_trans trans_state stmt_info stmts info
    | `BreakStmt (stmt_info, _) ->
        breakStmt_trans trans_state stmt_info
    | `ContinueStmt (stmt_info, _) ->
        continueStmt_trans trans_state stmt_info
    | `ObjCAtSynchronizedStmt (_, stmt_list) ->
        objCAtSynchronizedStmt_trans trans_state stmt_list
    | `ObjCIndirectCopyRestoreExpr (_, stmt_list, _) ->
        let control, returns =
          instructions Procdesc.Node.ObjCIndirectCopyRestoreExpr trans_state stmt_list
        in
        mk_trans_result (last_or_mk_fresh_void_exp_typ returns) control
    | `BlockExpr (stmt_info, _, expr_info, decl) ->
        blockExpr_trans trans_state stmt_info expr_info decl
    | `ObjCAutoreleasePoolStmt (stmt_info, stmts) ->
        objCAutoreleasePoolStmt_trans trans_state stmt_info stmts
    | `ObjCAtTryStmt (_, stmts) ->
        compoundStmt_trans trans_state stmts
    | `CXXTryStmt (stmt_info, try_stmts) ->
        tryStmt_trans trans_state stmt_info try_stmts
    | `CXXCatchStmt _ ->
        (* should by handled by try statement *)
        assert false
    | `ObjCAtThrowStmt (stmt_info, stmts) | `CXXThrowExpr (stmt_info, stmts, _) ->
        objc_cxx_throw_trans trans_state stmt_info stmts
    | `ObjCAtFinallyStmt (_, stmts) ->
        compoundStmt_trans trans_state stmts
    | `ObjCAtCatchStmt _ ->
        compoundStmt_trans trans_state []
    | `PredefinedExpr (_, _, expr_info, _) ->
        stringLiteral_trans trans_state expr_info ""
    | `BinaryConditionalOperator (stmt_info, stmts, expr_info) ->
        binaryConditionalOperator_trans trans_state stmt_info stmts expr_info
    | `CXXNewExpr (stmt_info, _, expr_info, cxx_new_expr_info) ->
        cxxNewExpr_trans trans_state stmt_info expr_info cxx_new_expr_info
    | `CXXDeleteExpr (stmt_info, stmt_list, _, delete_expr_info) ->
        cxxDeleteExpr_trans trans_state stmt_info stmt_list delete_expr_info
    | `MaterializeTemporaryExpr (stmt_info, stmt_list, expr_info, _) ->
        materializeTemporaryExpr_trans trans_state stmt_info stmt_list expr_info
    | `CXXBindTemporaryExpr (stmt_info, stmt_list, expr_info, _) ->
        cxxBindTemporaryExpr_trans trans_state stmt_info stmt_list expr_info
    | `CompoundLiteralExpr (stmt_info, stmt_list, expr_info) ->
        compoundLiteralExpr_trans trans_state stmt_list stmt_info expr_info
    | `InitListExpr
        (stmt_info, stmts, expr_info, {ilei_array_filler; ilei_is_whole_array_initialization})
    | `CXXParenListInitExpr
        (stmt_info, stmts, expr_info, {ilei_array_filler; ilei_is_whole_array_initialization}) ->
        initListExpr_trans trans_state stmt_info expr_info stmts ilei_array_filler
          ~is_whole_array_initialization:ilei_is_whole_array_initialization
    | `CXXDynamicCastExpr (stmt_info, stmts, _, _, qual_type, _) ->
        cxxDynamicCastExpr_trans trans_state stmt_info stmts qual_type
    | `CXXDefaultArgExpr (_, _, _, default_expr_info)
    | `CXXDefaultInitExpr (_, _, _, default_expr_info) ->
        cxxDefaultExpr_trans trans_state default_expr_info
    | `ImplicitValueInitExpr (stmt_info, _, _) ->
        implicitValueInitExpr_trans trans_state stmt_info
    | `GenericSelectionExpr (stmt_info, stmts, _, gse_info) -> (
      match gse_info.gse_value with
      | Some value ->
          instruction trans_state value
      | None ->
          genericSelectionExprUnknown_trans trans_state stmt_info stmts )
    | `SizeOfPackExpr (_, _, expr_info, {Clang_ast_t.sope_pack_length= Some pack_length}) ->
        characterLiteral_trans trans_state expr_info pack_length
    | `SizeOfPackExpr _ ->
        mk_trans_result (Exp.get_undefined false, StdTyp.void) empty_control
    | `GCCAsmStmt (stmt_info, stmts) ->
        gccAsmStmt_trans trans_state stmt_info stmts
    | `CXXPseudoDestructorExpr _ ->
        cxxPseudoDestructorExpr_trans ()
    | `CXXTypeidExpr (stmt_info, stmts, expr_info) ->
        cxxTypeidExpr_trans trans_state stmt_info stmts expr_info
    | `CXXStdInitializerListExpr (stmt_info, stmts, expr_info) ->
        cxxStdInitializerListExpr_trans trans_state stmt_info stmts expr_info
    | `LambdaExpr (stmt_info, stmts, expr_info, lambda_expr_info) ->
        let trans_state' = {trans_state with priority= Free} in
        lambdaExpr_trans trans_state' stmt_info expr_info stmts lambda_expr_info
    | `AttributedStmt (stmt_info, stmts, attrs) ->
        attributedStmt_trans trans_state stmt_info stmts attrs
    | `TypeTraitExpr (_, _, expr_info, type_trait_info) ->
        booleanValue_trans trans_state expr_info type_trait_info.Clang_ast_t.xtti_value
    | `CXXNoexceptExpr (_, _, expr_info, cxx_noexcept_expr_info) ->
        booleanValue_trans trans_state expr_info cxx_noexcept_expr_info.Clang_ast_t.xnee_value
    | `VAArgExpr (_, [], expr_info) ->
        undefined_expr trans_state expr_info
    | `VAArgExpr (stmt_info, stmt :: _, ei) ->
        va_arg_trans trans_state stmt_info stmt ei
    | `ArrayInitLoopExpr (stmt_info, stmts, expr_info) ->
        arrayInitLoopExpr_trans trans_state stmt_info expr_info stmts
    | `ArrayInitIndexExpr (_, _, expr_info) -> (
      match trans_state.array_init_index with
      | Some index ->
          let typ = CType_decl.get_type_from_expr_info expr_info trans_state.context.tenv in
          mk_trans_result (index, typ) empty_control
      | None ->
          undefined_expr trans_state expr_info )
    (* vector instructions for OpenCL etc. we basically ignore these for now; just translate the
       sub-expressions *)
    | `ObjCAvailabilityCheckExpr (_, _, expr_info, _) ->
        undefined_expr trans_state expr_info
    | `SubstNonTypeTemplateParmExpr (_, stmts, _) | `SubstNonTypeTemplateParmPackExpr (_, stmts, _)
      ->
        let[@warning "-partial-match"] [expr] = stmts in
        instruction trans_state expr
    (* Infer somehow ended up in templated non instantiated code - right now
       it's not supported and failure in those cases is expected. *)
    | `CXXDependentScopeMemberExpr ({Clang_ast_t.si_source_range}, _, _) ->
        CFrontend_errors.unimplemented __POS__ si_source_range
          ~ast_node:(Clang_ast_proj.get_stmt_kind_string instr)
          "Translation of templated code is unsupported: %a"
          (Pp.of_string ~f:Clang_ast_j.string_of_stmt)
          instr
    | `ForStmt ({Clang_ast_t.si_source_range}, _)
    | `WhileStmt ({Clang_ast_t.si_source_range}, _)
    | `DoStmt ({Clang_ast_t.si_source_range}, _)
    | `ObjCForCollectionStmt ({Clang_ast_t.si_source_range}, _) ->
        CFrontend_errors.incorrect_assumption __POS__ si_source_range "Unexpected shape for %a: %a"
          (Pp.of_string ~f:Clang_ast_proj.get_stmt_kind_string)
          instr
          (Pp.of_string ~f:Clang_ast_j.string_of_stmt)
          instr
    | `CoroutineBodyStmt (stmt_info, _, {cbs_body; cbs_promise_decl_stmt; cbs_return_value}) ->
        coroutineBodyStmt_trans trans_state stmt_info cbs_body cbs_promise_decl_stmt
          cbs_return_value
    | `CoreturnStmt (stmt_info, _, {coret_operand; coret_promise_call}) ->
        coreturnStmt_trans trans_state stmt_info coret_operand coret_promise_call
    | `CoawaitExpr (stmt_info, operand :: _, expr_info)
    | `CoyieldExpr (stmt_info, operand :: _, expr_info) ->
        coroutineSuspendExpr_trans trans_state stmt_info expr_info operand
    | `CapturedStmt (_, _, {csi_body}) -> (
      (* the children of a captured statement are its capture initialisers, which are not
         evaluated here: inside the body a captured variable is still a reference to the
         enclosing function's own declaration, so translating the body in place is enough *)
      match csi_body with
      | Some body ->
          instruction trans_state body
      | None ->
          no_op_trans trans_state.succ_nodes )
    | `OMPCanonicalLoop (_, stmts) ->
        (* not a directive: the loop that a loop-transforming directive is applied to *)
        compoundStmt_trans trans_state stmts
    | `OMPAssumeDirective (stmt_info, stmts, omp_info)
    | `OMPAtomicDirective (stmt_info, stmts, omp_info)
    | `OMPBarrierDirective (stmt_info, stmts, omp_info)
    | `OMPCancelDirective (stmt_info, stmts, omp_info)
    | `OMPCancellationPointDirective (stmt_info, stmts, omp_info)
    | `OMPCriticalDirective (stmt_info, stmts, omp_info)
    | `OMPDepobjDirective (stmt_info, stmts, omp_info)
    | `OMPDispatchDirective (stmt_info, stmts, omp_info)
    | `OMPDistributeDirective (stmt_info, stmts, omp_info)
    | `OMPDistributeParallelForDirective (stmt_info, stmts, omp_info)
    | `OMPDistributeParallelForSimdDirective (stmt_info, stmts, omp_info)
    | `OMPDistributeSimdDirective (stmt_info, stmts, omp_info)
    | `OMPErrorDirective (stmt_info, stmts, omp_info)
    | `OMPFlushDirective (stmt_info, stmts, omp_info)
    | `OMPForDirective (stmt_info, stmts, omp_info)
    | `OMPForSimdDirective (stmt_info, stmts, omp_info)
    | `OMPGenericLoopDirective (stmt_info, stmts, omp_info)
    | `OMPInterchangeDirective (stmt_info, stmts, omp_info)
    | `OMPInteropDirective (stmt_info, stmts, omp_info)
    | `OMPMaskedDirective (stmt_info, stmts, omp_info)
    | `OMPMaskedTaskLoopDirective (stmt_info, stmts, omp_info)
    | `OMPMaskedTaskLoopSimdDirective (stmt_info, stmts, omp_info)
    | `OMPMasterDirective (stmt_info, stmts, omp_info)
    | `OMPMasterTaskLoopDirective (stmt_info, stmts, omp_info)
    | `OMPMasterTaskLoopSimdDirective (stmt_info, stmts, omp_info)
    | `OMPMetaDirective (stmt_info, stmts, omp_info)
    | `OMPOrderedDirective (stmt_info, stmts, omp_info)
    | `OMPParallelDirective (stmt_info, stmts, omp_info)
    | `OMPParallelForDirective (stmt_info, stmts, omp_info)
    | `OMPParallelForSimdDirective (stmt_info, stmts, omp_info)
    | `OMPParallelGenericLoopDirective (stmt_info, stmts, omp_info)
    | `OMPParallelMaskedDirective (stmt_info, stmts, omp_info)
    | `OMPParallelMaskedTaskLoopDirective (stmt_info, stmts, omp_info)
    | `OMPParallelMaskedTaskLoopSimdDirective (stmt_info, stmts, omp_info)
    | `OMPParallelMasterDirective (stmt_info, stmts, omp_info)
    | `OMPParallelMasterTaskLoopDirective (stmt_info, stmts, omp_info)
    | `OMPParallelMasterTaskLoopSimdDirective (stmt_info, stmts, omp_info)
    | `OMPParallelSectionsDirective (stmt_info, stmts, omp_info)
    | `OMPReverseDirective (stmt_info, stmts, omp_info)
    | `OMPScanDirective (stmt_info, stmts, omp_info)
    | `OMPScopeDirective (stmt_info, stmts, omp_info)
    | `OMPSectionDirective (stmt_info, stmts, omp_info)
    | `OMPSectionsDirective (stmt_info, stmts, omp_info)
    | `OMPSimdDirective (stmt_info, stmts, omp_info)
    | `OMPSingleDirective (stmt_info, stmts, omp_info)
    | `OMPTargetDataDirective (stmt_info, stmts, omp_info)
    | `OMPTargetDirective (stmt_info, stmts, omp_info)
    | `OMPTargetEnterDataDirective (stmt_info, stmts, omp_info)
    | `OMPTargetExitDataDirective (stmt_info, stmts, omp_info)
    | `OMPTargetParallelDirective (stmt_info, stmts, omp_info)
    | `OMPTargetParallelForDirective (stmt_info, stmts, omp_info)
    | `OMPTargetParallelForSimdDirective (stmt_info, stmts, omp_info)
    | `OMPTargetParallelGenericLoopDirective (stmt_info, stmts, omp_info)
    | `OMPTargetSimdDirective (stmt_info, stmts, omp_info)
    | `OMPTargetTeamsDirective (stmt_info, stmts, omp_info)
    | `OMPTargetTeamsDistributeDirective (stmt_info, stmts, omp_info)
    | `OMPTargetTeamsDistributeParallelForDirective (stmt_info, stmts, omp_info)
    | `OMPTargetTeamsDistributeParallelForSimdDirective (stmt_info, stmts, omp_info)
    | `OMPTargetTeamsDistributeSimdDirective (stmt_info, stmts, omp_info)
    | `OMPTargetTeamsGenericLoopDirective (stmt_info, stmts, omp_info)
    | `OMPTargetUpdateDirective (stmt_info, stmts, omp_info)
    | `OMPTaskDirective (stmt_info, stmts, omp_info)
    | `OMPTaskgroupDirective (stmt_info, stmts, omp_info)
    | `OMPTaskLoopDirective (stmt_info, stmts, omp_info)
    | `OMPTaskLoopSimdDirective (stmt_info, stmts, omp_info)
    | `OMPTaskwaitDirective (stmt_info, stmts, omp_info)
    | `OMPTaskyieldDirective (stmt_info, stmts, omp_info)
    | `OMPTeamsDirective (stmt_info, stmts, omp_info)
    | `OMPTeamsDistributeDirective (stmt_info, stmts, omp_info)
    | `OMPTeamsDistributeParallelForDirective (stmt_info, stmts, omp_info)
    | `OMPTeamsDistributeParallelForSimdDirective (stmt_info, stmts, omp_info)
    | `OMPTeamsDistributeSimdDirective (stmt_info, stmts, omp_info)
    | `OMPTeamsGenericLoopDirective (stmt_info, stmts, omp_info)
    | `OMPTileDirective (stmt_info, stmts, omp_info)
    | `OMPUnrollDirective (stmt_info, stmts, omp_info)
    | `OMPStripeDirective (stmt_info, stmts, omp_info) ->
        ompExecutableDirective_trans trans_state stmt_info stmts omp_info
    | `AddrLabelExpr _
    | `ArraySectionExpr _
    | `ArrayTypeTraitExpr _
    | `AsTypeExpr _
    | `ChooseExpr _
    | `CoawaitExpr (_, [], _)
    | `ConceptSpecializationExpr _
    | `ConvertVectorExpr _
    | `CoyieldExpr (_, [], _)
    | `CUDAKernelCallExpr _
    | `CXXAddrspaceCastExpr _
    | `CXXFoldExpr _
    | `CXXUnresolvedConstructExpr _
    | `CXXUuidofExpr _
    | `DependentCoawaitExpr _
    | `DependentScopeDeclRefExpr _
    | `DesignatedInitExpr _
    | `DesignatedInitUpdateExpr _
    | `EmbedExpr _
    | `ExpressionTraitExpr _
    | `ExtVectorElementExpr _
    | `FunctionParmPackExpr _
    | `HLSLOutArgExpr _
    | `ImaginaryLiteral _
    | `IndirectGotoStmt _
    | `MatrixSubscriptExpr _
    | `MSAsmStmt _
    | `MSDependentExistsStmt _
    | `MSPropertyRefExpr _
    | `MSPropertySubscriptExpr _
    | `NoInitExpr _
    | `ObjCIsaExpr _
    | `ObjCSubscriptRefExpr _
    | `OMPArrayShapingExpr _
    | `OMPIteratorExpr _
    | `OpenACCAsteriskSizeExpr _
    | `OpenACCAtomicConstruct _
    | `OpenACCCacheConstruct _
    | `OpenACCCombinedConstruct _
    | `OpenACCComputeConstruct _
    | `OpenACCDataConstruct _
    | `OpenACCEnterDataConstruct _
    | `OpenACCExitDataConstruct _
    | `OpenACCHostDataConstruct _
    | `OpenACCInitConstruct _
    | `OpenACCLoopConstruct _
    | `OpenACCSetConstruct _
    | `OpenACCShutdownConstruct _
    | `OpenACCUpdateConstruct _
    | `OpenACCWaitConstruct _
    | `PackExpansionExpr _
    | `PackIndexingExpr _
    | `ParenListExpr _
    | `RecoveryExpr _
    | `RequiresExpr _
    | `SEHExceptStmt _
    | `SEHFinallyStmt _
    | `SEHLeaveStmt _
    | `SEHTryStmt _
    | `ShuffleVectorExpr _
    | `SourceLocExpr _
    | `SYCLKernelCallStmt _
    | `SYCLUniqueStableNameExpr _
    | `UnresolvedLookupExpr _
    | `UnresolvedMemberExpr _ ->
        let (stmt_info, stmts), ret_typ =
          match Clang_ast_proj.get_expr_tuple instr with
          | Some (stmt_info, stmts, expr_info) ->
              let ret_typ = CType_decl.get_type_from_expr_info expr_info trans_state.context.tenv in
              ((stmt_info, stmts), ret_typ)
          | None ->
              let stmt_tuple = Clang_ast_proj.get_stmt_tuple instr in
              (stmt_tuple, StdTyp.void)
        in
        skip_unimplemented
          ~pp_unimplemented:(fun fmt ->
            Format.fprintf fmt "%s, found at %s"
              (Clang_ast_proj.get_stmt_kind_string instr)
              (Clang_ast_j.string_of_source_range stmt_info.Clang_ast_t.si_source_range) )
          trans_state stmt_info ret_typ stmts


  (** Function similar to instruction function, but it takes C++ constructor initializer as an input
      parameter. *)
  and cxx_constructor_init_trans ctor_init trans_state =
    L.debug Capture Verbose "cxx_constructor_init_trans@\n  @[" ;
    let context = trans_state.context in
    let source_range = ctor_init.Clang_ast_t.xci_source_range in
    let sil_loc =
      CLocation.location_of_source_range context.CContext.translation_unit_context.source_file
        source_range
    in
    (* its pointer will be used in PriorityNode *)
    let this_stmt_info = CAst_utils.dummy_stmt_info () in
    (* this will be used to avoid creating node in init_expr_trans *)
    let child_stmt_info =
      {(CAst_utils.dummy_stmt_info ()) with Clang_ast_t.si_source_range= source_range}
    in
    let trans_state' = PriorityNode.try_claim_priority_node trans_state this_stmt_info in
    let this_res_trans =
      this_expr_trans child_stmt_info trans_state' sil_loc
      |> PriorityNode.compute_result_to_parent trans_state' sil_loc ConstructorInit this_stmt_info
    in
    let var_res_trans =
      match ctor_init.Clang_ast_t.xci_subject with
      | `Delegating _ | `BaseClass _ ->
          let this_exp, this_typ = this_res_trans.return in
          (* Hack: Strip pointer from type here since cxxConstructExpr_trans expects it this way
             it will add pointer back before making it a parameter to a call *)
          let class_typ = match this_typ.Typ.desc with Tptr (t, _) -> t | _ -> assert false in
          {this_res_trans with return= (this_exp, class_typ)}
      | `Member decl_ref ->
          decl_ref_trans ~is_constructor_init:true ~context:(MemberOrIvar this_res_trans)
            trans_state' child_stmt_info decl_ref
    in
    let var_exp_typ = var_res_trans.return in
    let init_expr = ctor_init.Clang_ast_t.xci_init_expr in
    let init_res_trans = init_expr_trans trans_state' var_exp_typ child_stmt_info init_expr in
    let result =
      PriorityNode.compute_results_to_parent trans_state' sil_loc ConstructorInit this_stmt_info
        ~return:init_res_trans.return [var_res_trans; init_res_trans]
    in
    L.debug Capture Verbose "@]@\n" ;
    result


  (** Given a translation state and list of translation functions it executes translation *)
  and exec_trans_instrs trans_state trans_stmt_fun_list : control * (Exp.t * Typ.t) list =
    let rec exec_trans_instrs_rev trans_state rev_trans_fun_list =
      match rev_trans_fun_list with
      | [] ->
          ({empty_control with root_nodes= trans_state.succ_nodes}, [])
      | trans_stmt_fun :: trans_stmt_fun_list' ->
          let res_trans_s = trans_stmt_fun trans_state in
          let trans_state' =
            if not (List.is_empty res_trans_s.control.root_nodes) then
              {trans_state with succ_nodes= res_trans_s.control.root_nodes}
            else trans_state
          in
          let control_tail_rev, returns_tail_rev =
            (* Note: for assignment, we should keep only the value of the last instruction.
               This is handled above, and for all other instructions we must discard the value. *)
            exec_trans_instrs_rev {trans_state' with var_exp_typ= None} trans_stmt_fun_list'
          in
          ( { root_nodes= control_tail_rev.root_nodes
            ; leaf_nodes=
                ( if not (List.is_empty res_trans_s.control.leaf_nodes) then
                    res_trans_s.control.leaf_nodes
                  else control_tail_rev.leaf_nodes )
            ; instrs= List.rev_append res_trans_s.control.instrs control_tail_rev.instrs
            ; initd_exps= List.rev_append res_trans_s.control.initd_exps control_tail_rev.initd_exps
            ; cxx_temporary_markers_set=
                List.rev_append res_trans_s.control.cxx_temporary_markers_set
                  control_tail_rev.cxx_temporary_markers_set }
          , res_trans_s.return :: returns_tail_rev )
    in
    let rev_control, rev_returns =
      exec_trans_instrs_rev trans_state (List.rev trans_stmt_fun_list)
    in
    ({rev_control with instrs= List.rev rev_control.instrs}, List.rev rev_returns)


  and get_clang_stmt_trans node_name stmt trans_state =
    exec_with_node_creation ~f:instruction node_name trans_state stmt


  and get_custom_stmt_trans stmt trans_state =
    match (stmt : CFrontend_config.instr_type) with
    | ClangStmt (node_name, stmt) ->
        get_clang_stmt_trans node_name stmt trans_state
    | CXXConstructorInit instr ->
        cxx_constructor_init_trans instr trans_state


  (** Given a translation state, this function translates a list of clang statements. *)
  and instructions node_name trans_state stmt_list =
    let stmt_trans_fun = List.map ~f:(get_clang_stmt_trans node_name) stmt_list in
    exec_trans_instrs trans_state stmt_trans_fun


  and expression_trans context stmt =
    let trans_state = CTrans_utils.default_trans_state context in
    let res_trans_stmt = instruction trans_state stmt in
    fst res_trans_stmt.return


  let has_reachable_dead_end ~exit_node root_nodes =
    let rec visit seen = function
      | [] ->
          false
      | node :: todo when Procdesc.NodeSet.mem node seen ->
          visit seen todo
      | node :: todo -> (
        match Procdesc.Node.get_succs node with
        | [] ->
            (not (Procdesc.Node.equal node exit_node)) || visit seen todo
        | succs ->
            visit (Procdesc.NodeSet.add node seen) (List.rev_append succs todo) )
    in
    visit Procdesc.NodeSet.empty root_nodes


  (** Send the std::bad_typeid of each typeid call that [tryStmt_trans] recorded to the handler that
      receives it, in one pass over the translated procedure: the node of the call gets an
      exceptional edge to the handler and the call is marked [cf_bad_typeid_caught]. A node that
      already has an exceptional successor, or holds a call that may throw something else, keeps its
      path. *)
  let wire_bad_typeid_handlers procdesc handlers =
    if not (List.is_empty handlers) then (
      let handler_of_call = Hashtbl.create (module Ident) in
      List.iter handlers ~f:(fun (typeid_results, handler_root_nodes) ->
          List.iter typeid_results ~f:(fun ret_id ->
              Hashtbl.set handler_of_call ~key:ret_id ~data:handler_root_nodes ) ) ;
      let caught_handler = function
        | Sil.Call ((ret_id, _), Const (Cfun callee), _, _, _)
          when Procname.equal callee BuiltinDecl.__cxx_typeid ->
            Hashtbl.find handler_of_call ret_id
        | _ ->
            None
      in
      let throws_otherwise = function
        | Sil.Call (_, Const (Cfun callee), _, _, _) ->
            String.equal (Procname.get_method callee) "reserve"
            || String.equal (Procname.get_method callee) "value"
        | _ ->
            false
      in
      let caught_typeid = ref Procdesc.NodeSet.empty in
      Procdesc.iter_nodes
        (fun node ->
          let instrs = Procdesc.Node.get_instrs node in
          if
            List.is_empty (Procdesc.Node.get_exn node)
            && not (Instrs.exists instrs ~f:throws_otherwise)
          then
            match
              Instrs.fold instrs ~init:[] ~f:(fun acc instr ->
                  Option.fold (caught_handler instr) ~init:acc ~f:(fun acc handler ->
                      handler :: acc ) )
            with
            | handler_root_nodes :: others
              when List.for_all others ~f:(fun other -> phys_equal other handler_root_nodes) ->
                Procdesc.set_succs node ~normal:None ~exn:(Some handler_root_nodes) ;
                caught_typeid := Procdesc.NodeSet.add node !caught_typeid
            | _ ->
                () )
        procdesc ;
      if not (Procdesc.NodeSet.is_empty !caught_typeid) then
        ignore
          (Procdesc.replace_instrs procdesc ~f:(fun node instr ->
               match instr with
               | Call (ret, callee, args, loc, flags)
                 when Procdesc.NodeSet.mem node !caught_typeid
                      && Option.is_some (caught_handler instr) ->
                   Call (ret, callee, args, loc, {flags with cf_bad_typeid_caught= true})
               | _ ->
                   instr ) ) )


  let instructions_trans context body extra_instrs exit_node ~is_destructor_wrapper =
    let default_trans_state = CTrans_utils.default_trans_state context in
    let trans_state = {default_trans_state with succ_nodes= [exit_node]} in
    let procname = Procdesc.get_proc_name context.CContext.procdesc in
    let is_destructor =
      match procname with
      | Procname.ObjC_Cpp cpp_pname ->
          Procname.ObjC_Cpp.is_destructor cpp_pname
      | _ ->
          false
    in
    let stmt_info, _ = Clang_ast_proj.get_stmt_tuple body in
    let destructor_res, body =
      if is_destructor_wrapper then
        let stmt_info' = {stmt_info with si_pointer= CAst_utils.get_fresh_pointer ()} in
        ( cxx_inject_virtual_base_class_destructors trans_state stmt_info'
          (* destructor wrapper only have calls to virtual base class destructors in its body *)
        , `CompoundStmt (stmt_info', []) )
      else if is_destructor then
        (* Injecting destructor call nodes of fields at the end of the body *)
        (cxx_inject_field_destructors_in_destructor_body trans_state stmt_info, body)
      else (None, body)
    in
    let succ_nodes =
      match destructor_res with
      | Some {control= {root_nodes= _ :: _ as root_nodes}} ->
          root_nodes
      | Some {control= {root_nodes= []}} | None ->
          trans_state.succ_nodes
    in
    let trans_state' = {trans_state with succ_nodes} in
    let instrs = extra_instrs @ [CFrontend_config.ClangStmt (DefineBody, body)] in
    let instrs_trans = List.map ~f:get_custom_stmt_trans instrs in
    let res_control, _ = exec_trans_instrs trans_state' instrs_trans in
    wire_bad_typeid_handlers context.CContext.procdesc !(context.CContext.bad_typeid_handlers) ;
    (* liveness must not report stores that only a discarded branch reads *)
    let attributes = Procdesc.get_attributes context.CContext.procdesc in
    ( if
        (attributes.is_cpp_copy_ctor || attributes.is_cpp_move_ctor)
        && Option.equal Bool.equal attributes.cpp_constructor_is_nothrow (Some false)
      then
        let exception_sink =
          lazy
            (Procdesc.create_node context.CContext.procdesc
               (Procdesc.get_loc context.CContext.procdesc)
               Procdesc.Node.exn_sink_kind [] )
        in
        Procdesc.iter_nodes
          (fun node ->
            match Procdesc.Node.get_kind node with
            | Stmt_node ObjCCPPThrow when List.is_empty (Procdesc.Node.get_exn node) ->
                Procdesc.set_succs node ~normal:None ~exn:(Some [Lazy.force exception_sink])
            | _ ->
                () )
          context.CContext.procdesc ) ;
    let vars_in_discarded_branches = !(context.CContext.vars_in_discarded_branches) in
    attributes.locals <-
      List.map attributes.locals ~f:(fun (local : ProcAttributes.var_data) ->
          if Mangled.Set.mem local.name vars_in_discarded_branches then
            {local with is_declared_unused= true}
          else local ) ;
    (* Atomic builtins can lower to loads/stores and lose their node kind when merged into a
       parent. Only fresh capture evidence can certify an annotated constructor as assertion-only. *)
    let is_call = function Sil.Call _ -> true | _ -> false in
    if
      Procname.is_constructor procname
      && List.exists attributes.ret_annots ~f:(fun {Annot.class_name} ->
          String.equal class_name Annotations.acquire_capability )
      && (not !(context.CContext.has_atomic_expression))
      && (not (List.exists res_control.instrs ~f:is_call))
      && Procdesc.fold_instrs context.CContext.procdesc ~init:true ~f:(fun no_calls _ instr ->
          no_calls && not (is_call instr) )
    then
      Procdesc.set_attributes context.CContext.procdesc
        { attributes with
          ret_annots=
            {Annot.class_name= Annotations.non_atomic_constructor; parameters= []}
            :: attributes.ret_annots } ;
    if
      !(context.CContext.has_unmodeled_init_list)
      && has_reachable_dead_end ~exit_node res_control.root_nodes
    then
      (* frontend bugs can leave a node without successors, which ends every path through it, so
         callers see a procedure that never returns; drop the procedure as for an unsupported
         construct, which makes calls to it unknown *)
      CFrontend_errors.unimplemented __POS__ stmt_info.Clang_ast_t.si_source_range
        "InitListExpr of an unmodeled type in a procedure with a node without successors" ;
    res_control.root_nodes
end
