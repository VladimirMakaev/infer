(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

let is_custom_var_pointer pointer = pointer <= 0

(** The frontend names an anonymous namespace after the file that declares it, so a class of an
    anonymous namespace in a header has the same name in every translation unit including it, though
    each unit has its own class. *)
let in_anonymous_namespace {Clang_ast_t.ni_qual_name} =
  List.exists ni_qual_name ~f:(String.is_prefix ~prefix:"anonymous_namespace_")


(** The arguments printed in the name of a class template specialization, split at the commas
    outside brackets and quotes; [None] when the name has no argument list. The frontend prints each
    argument with its type: [1] for an [int], [1L] for a [long], [true], an enumerator by name, but
    [nullptr] whatever its type, and one digest for a long list. *)
let printed_template_args name =
  match String.index name '<' with
  | Some start when String.is_suffix name ~suffix:">" ->
      let body = String.sub name ~pos:(start + 1) ~len:(String.length name - start - 2) in
      if String.is_empty body then Some []
      else
        let items = ref [] and current = Buffer.create 16 and depth = ref 0 and quote = ref None in
        let escaped = ref false in
        String.iter body ~f:(fun c ->
            ( match (!quote, c) with
            | Some _, _ when !escaped ->
                escaped := false
            | Some _, '\\' ->
                escaped := true
            | Some q, _ when Char.equal c q ->
                quote := None
            | Some _, _ ->
                ()
            | None, ('\'' | '"') ->
                quote := Some c
            | None, ('<' | '(' | '[' | '{') ->
                incr depth
            | None, ('>' | ')' | ']' | '}') ->
                decr depth
            | None, _ ->
                () ) ;
            if Option.is_none !quote && Int.equal !depth 0 && Char.equal c ',' then (
              items := Buffer.contents current :: !items ;
              Buffer.clear current )
            else Buffer.add_char current c ) ;
        Some (List.rev_map (Buffer.contents current :: !items) ~f:String.strip)
  | _ ->
      None


(** An integer of a builtin integer type or a boolean, as the frontend prints it: its type is in its
    spelling, so equal spellings are the same argument. *)
let is_plain_integral_spelling s =
  let digits_then_suffix s =
    let rec digits i = if i < String.length s && Char.is_digit s.[i] then digits (i + 1) else i in
    let i = digits 0 in
    i > 0 && List.mem [""; "U"; "L"; "UL"; "LL"; "ULL"] ~equal:String.equal (String.drop_prefix s i)
  in
  String.equal s "true" || String.equal s "false"
  || digits_then_suffix (String.chop_prefix_if_exists s ~prefix:"-")


(** Whether a class is known to be the same class in every translation unit, i.e. to have external
    linkage and a name naming it alone: neither it nor a class around it is in an anonymous
    namespace or has a template argument not known to be such. A type argument is known when it is
    built from builtin types and such classes, never an enum; an integral one only when its name
    prints it as a plain integer or boolean, which is of a builtin type (an enumerator prints by
    name, and the type of a [template <auto>] argument is not exported); a null pointer, a
    declaration or a template is not known. *)
let rec record_is_external decl =
  let open Clang_ast_t in
  let context_is_external {di_parent_pointer} =
    match CAst_utils.get_decl_opt di_parent_pointer with
    | Some ((CXXRecordDecl _ | ClassTemplateSpecializationDecl _) as record) ->
        record_is_external record
    | Some (NamespaceDecl _ | LinkageSpecDecl _ | TranslationUnitDecl _) ->
        true
    | Some _ | None ->
        false
  in
  match decl with
  | CXXRecordDecl (decl_info, name_info, _, _, _, _, _, _) ->
      (not (in_anonymous_namespace name_info)) && context_is_external decl_info
  | ClassTemplateSpecializationDecl
      (decl_info, name_info, _, _, _, _, _, _, _, _, {tsi_specialization_args}) -> (
      (not (in_anonymous_namespace name_info))
      && context_is_external decl_info
      &&
      let rec flatten = function `Pack args -> List.concat_map args ~f:flatten | arg -> [arg] in
      let args = List.concat_map tsi_specialization_args ~f:flatten in
      match Option.bind (List.hd name_info.ni_qual_name) ~f:printed_template_args with
      | Some printed when Int.equal (List.length printed) (List.length args) ->
          List.for_all2_exn args printed ~f:template_arg_is_external
      | _ ->
          false )
  | _ ->
      false


and template_arg_is_external arg printed =
  match arg with
  | `Type {Clang_ast_t.qt_type_ptr} ->
      type_is_external qt_type_ptr
  | `Integral _ ->
      is_plain_integral_spelling printed
  | `Null
  | `NullPtr
  | `Pack _
  | `Declaration _
  | `Expression
  | `Template
  | `TemplateExpansion
  | `StructuralValue _ ->
      false


and type_is_external type_ptr =
  let open Clang_ast_t in
  match CAst_utils.get_desugared_type type_ptr with
  | Some (BuiltinType _) ->
      true
  | Some
      ( PointerType (_, {qt_type_ptr})
      | LValueReferenceType (_, {qt_type_ptr})
      | RValueReferenceType (_, {qt_type_ptr})
      | ConstantArrayType (_, {arti_element_type= {qt_type_ptr}}, _)
      | IncompleteArrayType (_, {arti_element_type= {qt_type_ptr}}) ) ->
      type_is_external qt_type_ptr
  | Some (RecordType (_, decl_ptr)) ->
      Option.exists (CAst_utils.get_decl decl_ptr) ~f:record_is_external
  | _ ->
      (* not known, an enum type included: what declares an enum is not exported, and an enum local
         to a function in each unit prints as its bare name in both *)
      false


(** the class of a static data member: around its declaration in the class, or named by its
    definition out of line *)
let class_of_static_member {Clang_ast_t.di_pointer; di_parent_pointer} =
  match di_parent_pointer with
  | Some _ ->
      CAst_utils.get_decl_opt di_parent_pointer
  | None ->
      IInt.Hash.find_opt ClangPointers.static_member_to_record_table di_pointer


let mk_sil_global_var tenv {CFrontend_config.source_file} ?(mk_name = fun _ x -> x) decl_info
    named_decl_info var_decl_info template_args_opt qt =
  let name_string, simple_name =
    CGeneral_utils.get_var_name_mangled decl_info named_decl_info var_decl_info
  in
  let is_pod = CGeneral_utils.is_type_pod qt in
  let translation_unit =
    match Clang_ast_t.(var_decl_info.vdi_is_extern, var_decl_info.vdi_init_expr) with
    | true, None ->
        None
    | _, None when var_decl_info.Clang_ast_t.vdi_is_static_data_member ->
        (* non-const static data member get extern scope unless they are defined out of line here
           (in which case vdi_init_expr will not be None) *)
        None
    | _, Some _
      when var_decl_info.Clang_ast_t.vdi_is_static_data_member
           && (var_decl_info.Clang_ast_t.vdi_is_constexpr || (qt.Clang_ast_t.qt_is_const && is_pod))
           && Option.exists (class_of_static_member decl_info) ~f:record_is_external ->
        (* a constant static data member of a class with external linkage is one variable in every
           translation unit, whichever declaration carries the initializer: in the class, read in
           many units, or out of line. Only for constants SIOF skips, which takes a variable without
           a translation unit for a foreign one. A member of a class with internal linkage, of an
           anonymous namespace in a header say, is one variable per unit and keeps its unit. *)
        None
    | true, Some _
    (* "extern" variables with initialisation code are not extern at all, but compilers accept this
    *)
    | false, _ ->
        Some source_file
  in
  let is_constexpr = var_decl_info.Clang_ast_t.vdi_is_constexpr in
  let is_ice = var_decl_info.Clang_ast_t.vdi_is_init_ice in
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
  (* the SIL type drops [_Atomic], so record it on the variable *)
  let is_atomic =
    Option.exists desugared_type ~f:(function Clang_ast_t.AtomicType _ -> true | _ -> false)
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
    ~is_thread_local:var_decl_info.Clang_ast_t.vdi_is_thread_local ~is_atomic ?translation_unit
    ~template_args (mk_name name_string simple_name)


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
