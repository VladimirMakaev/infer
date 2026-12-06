(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

let is_custom_var_pointer pointer = pointer <= 0

let mk_sil_global_var tenv {CFrontend_config.source_file} ?(mk_name = fun _ x -> x) decl_info
    named_decl_info var_decl_info template_args_opt qt =
  let name_string, simple_name =
    CGeneral_utils.get_var_name_mangled decl_info named_decl_info var_decl_info
  in
  let translation_unit =
    match Clang_ast_t.(var_decl_info.vdi_is_extern, var_decl_info.vdi_init_expr) with
    | true, None ->
        None
    | _, None when var_decl_info.Clang_ast_t.vdi_is_static_data_member ->
        (* non-const static data member get extern scope unless they are defined out of line here
           (in which case vdi_init_expr will not be None) *)
        None
    | true, Some _
    (* "extern" variables with initialisation code are not extern at all, but compilers accept this
    *)
    | false, _ ->
        Some source_file
  in
  let is_constexpr = var_decl_info.Clang_ast_t.vdi_is_constexpr in
  let is_ice = var_decl_info.Clang_ast_t.vdi_is_init_ice in
  let is_pod = CGeneral_utils.is_type_pod qt in
  let is_static_global =
    var_decl_info.Clang_ast_t.vdi_is_global
    (* only top-level declarations really have file scope, static field members have a global scope
       *)
    && (not var_decl_info.Clang_ast_t.vdi_is_static_data_member)
    && var_decl_info.Clang_ast_t.vdi_is_static
  in
  let is_const = qt.Clang_ast_t.qt_is_const in
  let is_volatile = qt.Clang_ast_t.qt_is_volatile in
  let is_weak =
    List.exists decl_info.Clang_ast_t.di_attributes ~f:(function `WeakAttr _ -> true | _ -> false)
  in
  let desugared_type = CAst_utils.get_desugared_type qt.Clang_ast_t.qt_type_ptr in
  let is_constant_array =
    Option.exists desugared_type ~f:(function
      | Clang_ast_t.ConstantArrayType _ ->
          true
      | _ ->
          false )
  in
  let template_args =
    match template_args_opt with
    | Some template_args ->
        Typ.Template {mangled= None; args= CType_decl.get_template_args tenv template_args}
    | None ->
        Typ.NoTemplate
  in
  Pvar.mk_global ~is_constexpr ~is_ice ~is_pod
    ~is_static_local:var_decl_info.Clang_ast_t.vdi_is_static_local ~is_static_global
    ~is_constant_array ~is_const ~is_volatile ~is_weak
    ~is_thread_local:var_decl_info.Clang_ast_t.vdi_is_thread_local ?translation_unit ~template_args
    (mk_name name_string simple_name)


let mk_temp_sil_var procdesc ~name =
  let procname = Procdesc.get_proc_name procdesc in
  Pvar.mk_tmp name procname


let mk_temp_sil_var_for_qual_type context ~name ~clang_pointer qual_type =
  match Stdlib.Hashtbl.find_opt context.CContext.temporary_names clang_pointer with
  | Some pvar_typ ->
      pvar_typ
  | None ->
      let typ = CType_decl.qual_type_to_sil_type context.CContext.tenv qual_type in
      let pvar_typ = (mk_temp_sil_var context.CContext.procdesc ~name, typ) in
      Stdlib.Hashtbl.add context.CContext.temporary_names clang_pointer pvar_typ ;
      pvar_typ


(* the declaration line is what tells two same-named locals apart, so two of them declared on one
   line -- sibling scopes, or a scope nested in another -- became a single variable. The column
   separates them. *)
let mk_local_var_mangled_with_location decl_info name_string procname =
  let start_location = fst decl_info.Clang_ast_t.di_source_range in
  let position_str =
    match (start_location.Clang_ast_t.sl_line, start_location.Clang_ast_t.sl_column) with
    | None, _ ->
        ""
    | Some line, None ->
        string_of_int line
    | Some line, Some column ->
        Printf.sprintf "%d:%d" line column
  in
  let mangled = Utils.string_crc_hex32 position_str in
  let mangled_name = Mangled.mangled name_string mangled in
  Pvar.mk mangled_name procname


let mk_sil_var ~is_decomposition context named_decl_info decl_info_qual_type_opt procname
    outer_procname =
  let trans_unit_ctx = context.CContext.translation_unit_context in
  let tenv = context.CContext.tenv in
  match decl_info_qual_type_opt with
  | Some (decl_info, qt, var_decl_info, should_be_mangled, template_args_opt) ->
      if is_decomposition then
        (* If we are trying to create a var for a DecompositionDecl,
           we need to generate a temp sil variable for the tuple-like
           structure because the name is "" otherwise. *)
        mk_temp_sil_var_for_qual_type context ~name:"_decomp_"
          ~clang_pointer:decl_info.Clang_ast_t.di_pointer qt
        |> fst
      else
        let name_string, simple_name =
          CGeneral_utils.get_var_name_mangled decl_info named_decl_info var_decl_info
        in
        if var_decl_info.Clang_ast_t.vdi_is_global then
          let mk_name =
            if var_decl_info.Clang_ast_t.vdi_is_static_local then
              Some
                (fun name_string _ ->
                  Mangled.from_string (F.asprintf "%a.%s" Procname.pp outer_procname name_string) )
            else None
          in
          mk_sil_global_var tenv trans_unit_ctx ?mk_name decl_info named_decl_info var_decl_info
            template_args_opt qt
        else if not should_be_mangled then Pvar.mk simple_name procname
        else mk_local_var_mangled_with_location decl_info name_string procname
  | None ->
      let name_string =
        CAst_utils.get_qualified_name named_decl_info |> QualifiedCppName.to_qual_string
      in
      Pvar.mk (Mangled.from_string name_string) procname


let sil_var_of_decl context var_decl procname =
  let outer_procname = CContext.get_outer_procname context in
  let open Clang_ast_t in
  match var_decl with
  | BindingDecl (decl_info, name_info, _, {binding_var= None}) ->
      (* the mangling tells apart a binding that a lambda captures from a binding of the same name
         declared in the lambda *)
      let name_string =
        CAst_utils.get_qualified_name name_info |> QualifiedCppName.to_qual_string
      in
      mk_local_var_mangled_with_location decl_info name_string procname
  | _ ->
      let should_be_mangled =
        match var_decl with
        | BindingDecl (decl_info, _, _, _)
        | DecompositionDecl (decl_info, _, _, _, _)
        | VarDecl (decl_info, _, _, _)
        | VarTemplateSpecializationDecl (_, decl_info, _, _, _) ->
            not (is_custom_var_pointer decl_info.Clang_ast_t.di_pointer)
        | ParmVarDecl _ ->
            false
        | _ ->
            assert false
      in
      let name_info, decl_info, qual_type, var_decl_info =
        match var_decl with
        | VarDecl (decl_info, name_info, qual_type, var_decl_info)
        | BindingDecl (decl_info, name_info, qual_type, {binding_var= Some var_decl_info})
        | DecompositionDecl (decl_info, name_info, qual_type, var_decl_info, _)
        | ParmVarDecl (decl_info, name_info, qual_type, var_decl_info)
        | VarTemplateSpecializationDecl (_, decl_info, name_info, qual_type, var_decl_info) ->
            (name_info, decl_info, qual_type, var_decl_info)
        | _ ->
            assert false
      in
      let template_args =
        match var_decl with
        | BindingDecl _ | DecompositionDecl _ | VarDecl _ | ParmVarDecl _ ->
            None
        | VarTemplateSpecializationDecl (template_args, _, _, _, _) ->
            Some template_args
        | _ ->
            assert false
      in
      let is_decomposition = match var_decl with DecompositionDecl _ -> true | _ -> false in
      mk_sil_var ~is_decomposition context name_info
        (Some (decl_info, qual_type, var_decl_info, should_be_mangled, template_args))
        procname outer_procname


let binding_expr_of_decl_ref context decl_ref =
  match CAst_utils.get_decl decl_ref.Clang_ast_t.dr_decl_pointer with
  | Some (Clang_ast_t.BindingDecl (_, _, qual_type, binding_info) as decl) -> (
    match CAst_utils.get_structured_binding qual_type binding_info with
    | Some (BindingExpr binding_expr) ->
        let procdesc = context.CContext.procdesc in
        let pvar = sil_var_of_decl context decl (Procdesc.get_proc_name procdesc) in
        let is_captured =
          List.exists (Procdesc.get_captured procdesc) ~f:(fun {CapturedVar.pvar= captured} ->
              Mangled.equal (Pvar.get_name captured) (Pvar.get_name pvar) )
        in
        Option.some_if (not is_captured) binding_expr
    | _ ->
        None )
  | _ ->
      None


let sil_var_of_decl_ref_ignoring_omp context source_range decl_ref procname =
  let name =
    match decl_ref.Clang_ast_t.dr_name with Some name_info -> name_info | None -> assert false
  in
  let get_orig_pvar local_pvar =
    match
      List.find (Procdesc.get_captured context.CContext.procdesc) ~f:(fun {CapturedVar.pvar} ->
          Mangled.equal (Pvar.get_name pvar) (Pvar.get_name local_pvar) )
    with
    | Some {CapturedVar.pvar} when Procname.is_objc_block procname ->
        pvar
    | _ ->
        local_pvar
  in
  match decl_ref.Clang_ast_t.dr_kind with
  | `ImplicitParam ->
      let outer_procname = CContext.get_outer_procname context in
      mk_sil_var ~is_decomposition:false context name None procname outer_procname |> get_orig_pvar
  | _ -> (
      let pointer = decl_ref.Clang_ast_t.dr_decl_pointer in
      if is_custom_var_pointer pointer then
        Pvar.mk (Mangled.from_string name.Clang_ast_t.ni_name) procname
      else
        match CAst_utils.get_decl pointer with
        | Some var_decl ->
            sil_var_of_decl context var_decl procname |> get_orig_pvar
        | None ->
            (* FIXME(t21762295) *)
            CFrontend_errors.incorrect_assumption __POS__ source_range
              "pointer '%d' for var decl not found. The var decl was: %a" pointer
              (Pp.of_string ~f:Clang_ast_j.string_of_decl_ref)
              decl_ref )


let sil_var_of_decl_ref context source_range decl_ref procname =
  match
    IInt.Map.find_opt decl_ref.Clang_ast_t.dr_decl_pointer context.CContext.omp_private_copies
  with
  | Some copy ->
      (* inside an OpenMP region, a variable named by a [private] or [firstprivate] clause stands
         for the region's own copy, so a write to it must not reach the original *)
      copy
  | None ->
      sil_var_of_decl_ref_ignoring_omp context source_range decl_ref procname


let has_block_attribute decl_info =
  let open Clang_ast_t in
  List.exists decl_info.di_attributes ~f:(fun attr ->
      match attr with `BlocksAttr _ -> true | _ -> false )


let is_empty_pod_reference_only decl_info qual_type =
  let open Clang_ast_t in
  decl_info.di_is_this_declaration_referenced && (not decl_info.di_is_used)
  && Option.exists (CAst_utils.get_decl_from_typ_ptr qual_type.qt_type_ptr) ~f:(fun decl ->
      let decl = CType_decl.get_record_definition decl in
      match decl with
      | CXXRecordDecl (_, _, _, _, _, _, record_info, cxx_info)
      | ClassTemplateSpecializationDecl (_, _, _, _, _, _, record_info, cxx_info, _, _, _) ->
          record_info.rdi_is_complete_definition
          && (not record_info.rdi_is_dependent_type)
          && cxx_info.xrdi_is_pod && List.is_empty cxx_info.xrdi_bases
          && List.is_empty cxx_info.xrdi_vbases
          && List.is_empty cxx_info.xrdi_transitive_vbases
          && List.is_empty (CAst_utils.get_record_fields decl)
      | _ ->
          false )


let add_var_to_locals procdesc var_decl typ pvar =
  let open Clang_ast_t in
  match var_decl with
  | VarDecl (decl_info, _, qual_type, vdi)
  | BindingDecl (decl_info, _, qual_type, {binding_var= Some vdi})
  | DecompositionDecl (decl_info, _, qual_type, vdi, _)
  | VarTemplateSpecializationDecl (_, decl_info, _, qual_type, vdi) ->
      if not vdi.Clang_ast_t.vdi_is_global then
        let modify_in_block = has_block_attribute decl_info in
        let is_constexpr =
          vdi.Clang_ast_t.vdi_is_constexpr
          || (Typ.is_const typ.Typ.quals && vdi.Clang_ast_t.vdi_is_init_expr_cxx11_constant)
        in
        let is_declared_unused =
          (* clang's error recovery drops most uses of an invalid declaration from the AST *)
          decl_info.di_is_invalid_decl
          || List.exists decl_info.di_attributes ~f:(function `UnusedAttr _ -> true | _ -> false)
        in
        let is_structured_binding = match var_decl with BindingDecl _ -> true | _ -> false in
        let has_cleanup_attribute =
          List.exists decl_info.di_attributes ~f:(function `CleanupAttr _ -> true | _ -> false)
        in
        let var_data =
          { (ProcAttributes.default_var_data pvar typ) with
            modify_in_block
          ; is_declared_unused
          ; is_empty_pod_reference_only= is_empty_pod_reference_only decl_info qual_type
          ; is_constexpr
          ; is_structured_binding
          ; has_cleanup_attribute }
        in
        Procdesc.append_locals procdesc [var_data]
  | BindingDecl (_, _, _, {binding_var= None}) ->
      ()
  | _ ->
      assert false


(** The local constants of [body] whose only uses are reads of their value inside one of three
    constant expressions: the folded condition of an [if constexpr], a [case] label, the initializer
    of an enumerator. Clang replaces such a read by the constant's value, so it leaves nothing in
    SIL and only the store of the initializer remains. A constant qualifies when:
    - it is an integral or enumeration [const], not [volatile], initialized with an integral
      constant expression, and no other local of the procedure has the same name;
    - at least one of those three expressions certainly reads its value: an lvalue-to-rvalue
      conversion of the variable that is evaluated whenever the expression is, i.e. not under
      [sizeof], [alignof], [noexcept] or [typeid], and not in the right operand of [&&]/[||] or an
      arm of a conditional;
    - it has no reference anywhere else, even one that never executes, e.g. after a [return]. A
      reference inside one of the three expressions that is not a certain read neither qualifies nor
      disqualifies. A body with a local class or a block, whose bodies are exported apart from the
      statements, has references that are not accounted for here, so nothing in it qualifies.

    The AST does not export the expression of a [static_assert], an array bound or a template
    argument, so a constant used only there does not qualify. In C a [const] variable is never an
    integer constant expression, so nothing qualifies. *)
let constants_named_only_in_constant_expressions context procname body =
  let open Clang_ast_t in
  let locals = Procdesc.get_locals context.CContext.procdesc in
  let has_constant_local () =
    List.exists locals ~f:(fun {ProcAttributes.typ= {Typ.quals} as typ} ->
        Typ.is_int typ && Typ.is_const quals )
  in
  if
    (not (CGeneral_utils.is_cpp_translation context.CContext.translation_unit_context))
    || not (has_constant_local ())
  then
    (* most bodies have no integral constant local: do not walk them *)
    Mangled.Set.empty
  else
    let certainly_read = Stdlib.Hashtbl.create 16 in
    let referenced_elsewhere = Stdlib.Hashtbl.create 16 in
    let unaccounted = ref false in
    let candidates = ref [] in
    let is_candidate (decl_info : decl_info) qual_type vdi =
      (not vdi.vdi_is_global) && vdi.vdi_is_init_ice
      &&
      let typ = CType_decl.qual_type_to_sil_type context.CContext.tenv qual_type in
      Typ.is_int typ && Typ.is_const typ.quals
      && (not (Typ.is_volatile typ.quals))
      && decl_info.di_is_this_declaration_referenced
    in
    (* [folded]: inside one of the three constant expressions; [certain]: evaluated whenever that
       expression is; [read]: the operand of an lvalue-to-rvalue conversion *)
    let rec walk ~folded ~certain ~read (stmt : stmt) =
      let walk_children ?(folded = folded) ?(certain = certain) ?(read = false) () =
        let _, children = Clang_ast_proj.get_stmt_tuple stmt in
        List.iter children ~f:(walk ~folded ~certain ~read)
      in
      match stmt with
      | `DeclRefExpr (_, _, _, {drti_decl_ref= Some {dr_kind= `Var; dr_decl_pointer}}) ->
          if not folded then Stdlib.Hashtbl.replace referenced_elsewhere dr_decl_pointer ()
          else if certain && read then Stdlib.Hashtbl.replace certainly_read dr_decl_pointer ()
      | `DeclStmt (_, children, decls) ->
          List.iter children ~f:(walk ~folded ~certain ~read:false) ;
          List.iter decls ~f:(walk_decl ~folded ~certain)
      | `BlockExpr _ ->
          unaccounted := true
      | `IfStmt (_, children, {isi_is_constexpr= true; isi_cond}) when not folded ->
          List.iter children ~f:(fun child ->
              let {si_pointer}, _ = Clang_ast_proj.get_stmt_tuple child in
              match child with
              | `ConstantExpr _ when Int.equal si_pointer isi_cond ->
                  walk ~folded:true ~certain:true ~read:false child
              | _ ->
                  walk ~folded ~certain ~read:false child )
      | `CaseStmt (_, children) when not folded ->
          (* the label expressions come before the body *)
          let labels, body = List.split_n children (List.length children - 1) in
          List.iter labels ~f:(fun label ->
              match label with
              | `ConstantExpr _ ->
                  walk ~folded:true ~certain:true ~read:false label
              | _ ->
                  walk ~folded ~certain ~read:false label ) ;
          List.iter body ~f:(walk ~folded ~certain ~read:false)
      | `ImplicitCastExpr (_, _, _, {cei_cast_kind= `LValueToRValue}, _) ->
          walk_children ~read:true ()
      | `ParenExpr _ ->
          walk_children ~read ()
      | `UnaryExprOrTypeTraitExpr _
      | `CXXNoexceptExpr _
      | `CXXTypeidExpr _
      | `LambdaExpr _
      | `StmtExpr _ ->
          (* not evaluated, or not necessarily as part of the constant expression *)
          walk_children ~certain:false ()
      | `BinaryOperator (_, [left; right], _, {boi_kind= `LAnd | `LOr}) ->
          walk ~folded ~certain ~read:false left ;
          walk ~folded ~certain:false ~read:false right
      | `ConditionalOperator (_, cond :: arms, _) | `BinaryConditionalOperator (_, cond :: arms, _)
        ->
          walk ~folded ~certain ~read:false cond ;
          List.iter arms ~f:(walk ~folded ~certain:false ~read:false)
      | _ ->
          walk_children ()
    and walk_decl ~folded ~certain (decl : decl) =
      match decl with
      | VarDecl (decl_info, _, qual_type, vdi) ->
          if is_candidate decl_info qual_type vdi then
            candidates := (decl_info.di_pointer, decl) :: !candidates
      | EnumDecl (_, _, _, enumerators, _, _, _) ->
          List.iter enumerators ~f:(function
            | EnumConstantDecl (_, _, _, {ecdi_init_expr= Some init}) ->
                let rec entry (stmt : stmt) =
                  match stmt with
                  | `ImplicitCastExpr (_, [e], _, _, _) | `ParenExpr (_, [e], _) ->
                      entry e
                  | `ConstantExpr _ when not folded ->
                      walk ~folded:true ~certain:true ~read:false stmt
                  | _ ->
                      walk ~folded ~certain ~read:false stmt
                in
                entry init
            | _ ->
                () )
      | TypedefDecl _
      | TypeAliasDecl _
      | UsingDecl _
      | UsingDirectiveDecl _
      | StaticAssertDecl _
      | EmptyDecl _ ->
          ()
      | _ ->
          (* e.g. a local class: its member bodies are not statements of [body] *)
          unaccounted := true
    in
    walk ~folded:false ~certain:true ~read:false body ;
    if !unaccounted then Mangled.Set.empty
    else
      let has_one_local name =
        Int.equal 1
          (List.count locals ~f:(fun {ProcAttributes.name= local} -> Mangled.equal name local))
      in
      List.fold !candidates ~init:Mangled.Set.empty ~f:(fun names (decl_pointer, decl) ->
          if
            Stdlib.Hashtbl.mem certainly_read decl_pointer
            && not (Stdlib.Hashtbl.mem referenced_elsewhere decl_pointer)
          then
            let name = Pvar.get_name (sil_var_of_decl context decl procname) in
            if has_one_local name then Mangled.Set.add name names else names
          else names )


(* The context here is of the method that contains the block *)
let sil_var_of_captured_var (context : CContext.t) source_range procname decl_ref =
  let is_block_inside_objc_class_method = CContext.is_objc_class_method context in
  let var_opt =
    match decl_ref with
    | {Clang_ast_t.dr_name= Some {Clang_ast_t.ni_name}} ->
        (* In Objective-C class methods, self is not the standard self instance, since in this
           context we don't have an instance. Instead it is used to get the class of the method.
           We translate this variables in a different way than normal, we don't treat them as
           variables in Sil, instead we remove them and get the class directly in the frontend.
           For that reason, we shouldn't add them as captured variables of blocks, since they
           don't appear anywhere else in the translation. *)
        if is_block_inside_objc_class_method && String.equal ni_name CFrontend_config.self then None
        else Some (sil_var_of_decl_ref context source_range decl_ref procname)
    | _ ->
        assert false
  in
  let typ_opt =
    CType_decl.type_of_captured_var context.CContext.tenv ~is_block_inside_objc_class_method
      decl_ref
  in
  match (var_opt, typ_opt) with
  | Some var, Some typ ->
      let modify_in_block, captured_from =
        match CAst_utils.get_decl decl_ref.Clang_ast_t.dr_decl_pointer with
        | Some (VarDecl (decl_info, _, _, _)) ->
            let loc =
              CLocation.location_of_decl_info context.translation_unit_context.source_file decl_info
            in
            (has_block_attribute decl_info, Some {CapturedVar.loc; is_formal= None})
        | Some (ParmVarDecl (decl_info, _, _, _)) -> (
            let loc =
              CLocation.location_of_decl_info context.translation_unit_context.source_file decl_info
            in
            match CAst_utils.get_decl_opt decl_info.Clang_ast_t.di_parent_pointer with
            | Some (FunctionDecl _ as decl)
            | Some (CXXConstructorDecl _ as decl)
            | Some (CXXMethodDecl _ as decl)
            | Some (CXXConversionDecl _ as decl)
            | Some (CXXDestructorDecl _ as decl)
            | Some (ObjCMethodDecl _ as decl)
            | Some (BlockDecl _ as decl) ->
                let procname = CType_decl.CProcname.from_decl ~tenv:context.CContext.tenv decl in
                (has_block_attribute decl_info, Some {CapturedVar.loc; is_formal= Some procname})
            | _ ->
                (has_block_attribute decl_info, Some {CapturedVar.loc; is_formal= None}) )
        | _ ->
            (false, None)
      in
      Some (var, typ, modify_in_block, captured_from)
  | None, None ->
      None
  | _ ->
      Logging.die InternalError
        "Not possible case, captured variable and its type should both be available or not at %s"
        (Clang_ast_j.string_of_source_range source_range)


(* Returns a list of captured variables as sil variables. *)
let captured_vars_from_block_info context source_range captured_vars =
  let procname = Procdesc.get_proc_name context.CContext.procdesc in
  let cv_decl_ref_list =
    List.map ~f:(fun cv -> Option.value_exn cv.Clang_ast_t.bcv_variable) captured_vars
  in
  List.filter_map ~f:(sil_var_of_captured_var context source_range procname) cv_decl_ref_list


let mk_temp_sil_var_for_expr context ~name ~clang_pointer expr_info =
  match Stdlib.Hashtbl.find_opt context.CContext.temporary_names clang_pointer with
  | Some pvar_typ ->
      pvar_typ
  | None ->
      let qual_type = expr_info.Clang_ast_t.ei_qual_type in
      let typ = CType_decl.qual_type_to_sil_type context.CContext.tenv qual_type in
      let pvar_typ = (mk_temp_sil_var context.CContext.procdesc ~name, typ) in
      Stdlib.Hashtbl.add context.CContext.temporary_names clang_pointer pvar_typ ;
      pvar_typ


let materialize_cpp_temporary context stmt_info expr_info =
  (* the type we get here is a 'best effort' type - the translation may decide to use different type
     later *)
  mk_temp_sil_var_for_expr context ~name:Pvar.materialized_cpp_temporary
    ~clang_pointer:stmt_info.Clang_ast_t.si_pointer expr_info
