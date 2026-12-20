(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Functions for transformations of ast nodes *)

module L = Logging
module F = Format

type qual_type_to_sil_type = Tenv.t -> Clang_ast_t.qual_type -> Typ.t

type procname_from_decl =
     ?tenv:Tenv.t
  -> ?block_return_type:Clang_ast_t.qual_type
  -> ?outer_proc:Procname.t
  -> Clang_ast_t.decl
  -> Procname.t

let sanitize_name = String.tr_multi ~target:"/ " ~replacement:"_" |> Staged.unstage

(** Here we simplify the name "lambda_at_path" to keep just the file name and line and column, these
    are sufficient as identifiers and the full path to the file causes too long names. *)
let reduce_lambda_anon_name name =
  let path = String.chop_prefix_if_exists ~prefix:"lambda_" name in
  let path_items = String.split ~on:'/' path in
  match List.hd (List.rev path_items) with
  | Some last -> (
    match String.split ~on:':' last with
    | [file; line; _] ->
        let hash = String.sub (Utils.string_crc_hex32 name) ~pos:0 ~len:8 in
        F.asprintf "lambda_%s:%s_%s" file line hash
    | _ ->
        name )
  | _ ->
      name


let create_objc_block_name decl_info block_decl_info =
  let source_location, _ = decl_info.Clang_ast_t.di_source_range in
  let path = Option.value source_location.Clang_ast_t.sl_file ~default:"" in
  let line = Option.value source_location.Clang_ast_t.sl_line ~default:(-1) in
  let path_items = String.split ~on:'/' path in
  let file = List.hd_exn (List.rev path_items) in
  let hash =
    String.sub (Utils.string_crc_hex32 block_decl_info.Clang_ast_t.bdi_mangled_name) ~pos:0 ~len:8
  in
  (F.asprintf "%s%s:%d" Config.anonymous_block_prefix file line, hash)


let is_lambda_qual name =
  let is_lambda = String.is_substring name ~substring:"lambda" in
  match String.index name ':' with
  | Some colon_index -> (
    match String.index name '<' with
    | None ->
        is_lambda
    | Some template_index ->
        is_lambda && template_index > colon_index
        (* only transform lambda when it is not a template argument *) )
  | None ->
      false


let get_qual_name qual_name_list =
  (* The name given to the lambda has two qualifiers, "lambda_at_path" and "method_name". The first one is enough
     to identify the lambda, so we remove the second. *)
  let names =
    match qual_name_list with
    | name :: _ when is_lambda_qual name ->
        [reduce_lambda_anon_name name]
    | _ ->
        qual_name_list
  in
  let names = List.map ~f:sanitize_name names in
  QualifiedCppName.of_rev_list names


let get_qualified_name ?(linters_mode = false) name_info =
  if not linters_mode then get_qual_name name_info.Clang_ast_t.ni_qual_name
  else
    (* Because we are in linters mode, we can't get precise info about templates,
       so we strip the template characters to not upset invariants in the system. *)
    let replace_template_chars qual_name =
      String.tr ~target:'<' ~replacement:'_' qual_name |> String.tr ~target:'>' ~replacement:'_'
    in
    let qual_names = List.map ~f:replace_template_chars name_info.Clang_ast_t.ni_qual_name in
    get_qual_name qual_names


let get_unqualified_name name_info =
  let name =
    match name_info.Clang_ast_t.ni_qual_name with
    | name :: _ ->
        if is_lambda_qual name then reduce_lambda_anon_name name else name
    | [] ->
        name_info.Clang_ast_t.ni_name
  in
  sanitize_name name


let get_class_name_from_member member_name_info =
  match member_name_info.Clang_ast_t.ni_qual_name with
  | _ :: class_qual_list ->
      get_qual_name class_qual_list
  | [] ->
      assert false


let pointer_counter = ref 0

let get_fresh_pointer () =
  pointer_counter := !pointer_counter + 1 ;
  let internal_pointer = - !pointer_counter in
  internal_pointer


let dummy_source_range () =
  let dummy_source_loc =
    { Clang_ast_t.sl_file= None
    ; sl_line= None
    ; sl_column= None
    ; sl_macro_file= None
    ; sl_macro_line= None
    ; sl_is_macro= false }
  in
  (dummy_source_loc, dummy_source_loc)


let dummy_stmt_info () =
  {Clang_ast_t.si_pointer= get_fresh_pointer (); si_source_range= dummy_source_range ()}


let named_decl_info_equal ndi1 ndi2 =
  match
    List.for_all2 ndi1.Clang_ast_t.ni_qual_name ndi2.Clang_ast_t.ni_qual_name ~f:String.equal
  with
  | List.Or_unequal_lengths.Ok b ->
      b
  | List.Or_unequal_lengths.Unequal_lengths ->
      false


let get_decl decl_ptr =
  let decl = IInt.Hash.find_opt ClangPointers.pointer_decl_table decl_ptr in
  match decl with
  | Some (VarDecl ({di_parent_pointer= Some parent_pointer}, ndi, _, _)) -> (
    match IInt.Hash.find_opt ClangPointers.pointer_decl_table parent_pointer with
    | Some (CXXRecordDecl (_, _, _, decls, _, _, _, _)) -> (
        let has_same_ndi = function
          | Clang_ast_t.VarDecl (_, ndi', _, _) ->
              named_decl_info_equal ndi ndi'
          | _ ->
              false
        in
        match List.find decls ~f:has_same_ndi with Some _ as decl' -> decl' | None -> decl )
    | _ ->
        decl )
  | _ ->
      decl


let get_decl_opt decl_ptr_opt =
  match decl_ptr_opt with Some decl_ptr -> get_decl decl_ptr | None -> None


let get_stmt stmt_ptr source_range =
  let stmt = IInt.Hash.find_opt ClangPointers.pointer_stmt_table stmt_ptr in
  if Option.is_none stmt then
    CFrontend_errors.incorrect_assumption __POS__ source_range "stmt with pointer %d not found@\n"
      stmt_ptr ;
  stmt


let get_stmt_exn stmt_ptr source_range =
  match get_stmt stmt_ptr source_range with
  | Some stmt ->
      stmt
  | None ->
      L.die InternalError "statement clang pointer %d not found" stmt_ptr


let get_stmt_opt stmt_ptr_opt source_range =
  match stmt_ptr_opt with Some stmt_ptr -> get_stmt stmt_ptr source_range | None -> None


let get_decl_opt_with_decl_ref decl_ref =
  L.debug Capture Verbose "#####POINTER LOOK UP: '%i'@\n" decl_ref.Clang_ast_t.dr_decl_pointer ;
  get_decl decl_ref.Clang_ast_t.dr_decl_pointer


let get_decl_opt_with_decl_ref_opt decl_ref_opt =
  Option.bind decl_ref_opt ~f:get_decl_opt_with_decl_ref


let update_sil_types_map type_ptr sil_type =
  CFrontend_config.sil_types_map :=
    Clang_ast_extend.TypePointerMap.add type_ptr sil_type !CFrontend_config.sil_types_map


let update_enum_map_exn enum_constant_pointer sil_exp =
  let predecessor_pointer_opt, _ =
    ClangPointers.Map.find enum_constant_pointer !CFrontend_config.enum_map
  in
  let enum_map_value = (predecessor_pointer_opt, Some sil_exp) in
  CFrontend_config.enum_map :=
    ClangPointers.Map.add enum_constant_pointer enum_map_value !CFrontend_config.enum_map


let add_enum_constant enum_constant_pointer predecessor_pointer_opt =
  let enum_map_value = (predecessor_pointer_opt, None) in
  CFrontend_config.enum_map :=
    ClangPointers.Map.add enum_constant_pointer enum_map_value !CFrontend_config.enum_map


let get_enum_constant_exp_exn enum_constant_pointer =
  ClangPointers.Map.find enum_constant_pointer !CFrontend_config.enum_map


let get_type type_ptr =
  match type_ptr with
  (* There is chance for success only if type_ptr is in fact clang pointer *)
  | Clang_ast_types.TypePtr.Ptr raw_ptr ->
      IInt.Hash.find_opt ClangPointers.pointer_type_table raw_ptr
  | _ ->
      (* TODO(T30739447): investigate why this happens *)
      (* otherwise, function fails *)
      let type_str = Clang_ast_extend.type_ptr_to_string type_ptr in
      L.(debug Capture Medium) "type %s is not clang pointer@\n" type_str ;
      None


let get_desugared_type type_ptr =
  let typ_opt = get_type type_ptr in
  match typ_opt with
  | Some typ -> (
      let type_info = Clang_ast_proj.get_type_tuple typ in
      match type_info.Clang_ast_t.ti_desugared_type with Some ptr -> get_type ptr | _ -> typ_opt )
  | _ ->
      typ_opt


let get_decl_from_typ_ptr typ_ptr =
  match get_desugared_type typ_ptr with
  | Some (RecordType (_, decl_ptr) | ObjCInterfaceType (_, decl_ptr)) ->
      get_decl decl_ptr
  | Some _ ->
      None
  | None ->
      (* e.g. [auto x = <initializer with errors>;]: clang does not add the undeduced [auto] type of
         this invalid declaration to [ASTContext::getTypes()], so it is not exported *)
      L.(debug Capture Medium)
        "type %s or its desugared type not found@\n"
        (Clang_ast_extend.type_ptr_to_string typ_ptr) ;
      None


let sil_annot_of_type_aux ~c_function {Clang_ast_t.qt_type_ptr} =
  let mk_annot annot_name_opt =
    match annot_name_opt with
    | Some annot_name ->
        [{Annot.class_name= annot_name; parameters= []}]
    | None ->
        Annot.Item.empty
  in
  let rec annot_name_of_type_ptr type_ptr =
    match get_type type_ptr with
    | Some (AttributedType (_, {ati_attr_kind= TypeNullableAttrKind})) ->
        Some Annotations.nullable
    | Some (AttributedType (_, {ati_attr_kind= TypeNullableResultAttrKind})) when c_function ->
        Some Annotations.nullable
    | Some (AttributedType (_, {ati_attr_kind= TypeNonNullAttrKind})) ->
        Some Annotations.nonnull
    (* [TypeNullUnspecifiedAttrKind] is the clang AST marker for an explicitly written
       [_Null_unspecified] / [null_unspecified] modifier. It's syntactically distinct from the
       absence of any nullability annotation -- the latter produces no [AttributedType] wrapper at
       all -- and the difference matters: maintainers write the modifier deliberately to expose a
       return as a Swift implicitly-unwrapped Optional. Preserve it here so checkers can treat it
       as a deliberate API contract rather than a missing annotation. *)
    | Some (AttributedType (_, {ati_attr_kind= TypeNullUnspecifiedAttrKind})) ->
        Some Annotations.null_unspecified
    (* [MacroQualifiedType] always wraps an [AttributedType] (clang invariant); it appears when a
       macro after the declarator expands to a type-attached attribute (e.g. [annotate]). Look
       through it so [nullable] survives on properties like
       [@property(nullable, ...) T *foo NS_SWIFT_UI_ACTOR;]. *)
    | Some (MacroQualifiedType (_, {qt_type_ptr= inner_ptr})) ->
        annot_name_of_type_ptr inner_ptr
    | Some
        ( ElaboratedType (_, {eti_named_type= Some {qt_type_ptr= inner_ptr}})
        | TemplateSpecializationType {ti_aliased_type= Some {qt_type_ptr= inner_ptr}}
        | TypedefType (_, {tti_child_type= {qt_type_ptr= inner_ptr}})
        | UsingType (_, {qt_type_ptr= inner_ptr}) )
      when c_function ->
        annot_name_of_type_ptr inner_ptr
    | _ ->
        None
  in
  mk_annot (annot_name_of_type_ptr qt_type_ptr)


let sil_annot_of_type qual_type = sil_annot_of_type_aux ~c_function:false qual_type

let sil_annot_of_return_type decl qual_type =
  match Clang_ast_proj.get_function_decl_tuple decl with
  | None ->
      sil_annot_of_type qual_type
  | Some _ ->
      let annot = sil_annot_of_type_aux ~c_function:true qual_type in
      let returns_nonnull =
        List.exists (Clang_ast_proj.get_decl_tuple decl).di_attributes ~f:(function
          | `ReturnsNonNullAttr _ ->
              true
          | _ ->
              false )
      in
      if returns_nonnull && not (Annotations.ia_is_nullable annot || Annotations.ia_is_nonnull annot)
      then [{Annot.class_name= Annotations.nonnull; parameters= []}]
      else annot


let mk_capability_annot class_name expressions =
  let parameters =
    List.map expressions ~f:(fun expression -> {Annot.name= None; value= Annot.Str expression})
  in
  {Annot.class_name; parameters}


let sil_annot_of_function_attributes attributes =
  let capability_names capabilities =
    List.filter_map capabilities ~f:(fun {Clang_ast_t.ca_is_negative; ca_expression} ->
        Option.some_if (not ca_is_negative)
          (String.chop_prefix_if_exists ca_expression ~prefix:"this->") )
  in
  (* without arguments, the capability is the object that the method is called on *)
  let capability_names_or_this = function
    | [] ->
        ["this"]
    | capabilities ->
        capability_names capabilities
  in
  let mk_annot class_name ~f =
    (* a redeclaration has both its own attributes and those inherited from earlier declarations,
       which may spell the same capability with or without [this->] *)
    match List.concat_map attributes ~f |> List.dedup_and_sort ~compare:String.compare with
    | [] ->
        []
    | capabilities ->
        [mk_capability_annot class_name capabilities]
  in
  let try_acquire_annot =
    let fails_on_true =
      List.exists attributes ~f:(function
        | `TryAcquireCapabilityAttr (_, {Clang_ast_t.taci_fails_on_true}) ->
            taci_fails_on_true
        | _ ->
            false )
    in
    mk_annot Annotations.try_acquire_capability ~f:(function
      | `TryAcquireCapabilityAttr (_, {Clang_ast_t.taci_capabilities}) ->
          capability_names_or_this taci_capabilities
      | _ ->
          [] )
    |> List.map ~f:(fun ({Annot.parameters} as annot) ->
        if fails_on_true then
          let fails_on_true =
            {Annot.name= Some Annotations.fails_on_true; value= Annot.Bool true}
          in
          {annot with parameters= parameters @ [fails_on_true]}
        else annot )
  in
  mk_annot Annotations.requires_capability ~f:(function
    | `RequiresCapabilityAttr (_, capabilities) ->
        capability_names capabilities
    | _ ->
        [] )
  @ mk_annot Annotations.acquire_capability ~f:(function
    | `AcquireCapabilityAttr (_, capabilities) ->
        capability_names_or_this capabilities
    | _ ->
        [] )
  @ mk_annot Annotations.release_capability ~f:(function
    | `ReleaseCapabilityAttr (_, capabilities) ->
        capability_names_or_this capabilities
    | _ ->
        [] )
  @ try_acquire_annot


(* [capability] and [scoped_lockable] carry no payload the exporter keeps, so only their presence
   is recorded. That is all the analysis needs: [capability] says the class is itself a lock, and
   [scoped_lockable] says instances hold a capability for their lifetime, which is what makes a
   constructor's [acquire_capability] describe the whole object rather than one statement in it. *)
let sil_annot_of_class_attributes attributes =
  List.filter_map attributes ~f:(function
    | `CapabilityAttr _ ->
        Some {Annot.class_name= Annotations.capability; parameters= []}
    | `ScopedLockableAttr _ ->
        Some {Annot.class_name= Annotations.scoped_lockable; parameters= []}
    | _ ->
        None )


let sil_annot_of_field_attributes attributes =
  List.filter_map attributes ~f:(function
    | `GuardedByAttr (_, {Clang_ast_t.ca_expression}) ->
        Some (mk_capability_annot Annotations.guarded_by [ca_expression])
    | _ ->
        None )


let qual_type_of_decl_ptr decl_ptr =
  { (* This function needs to be in this module - CAst_utils can't depend on
       Ast_expressions *)
    Clang_ast_t.qt_type_ptr= Clang_ast_extend.DeclPtr decl_ptr
  ; qt_is_const= false
  ; qt_is_volatile= false
  ; qt_is_restrict= false }


let add_type_from_decl_ref qual_type_to_sil_type tenv dr =
  let qual_type = qual_type_of_decl_ptr dr.Clang_ast_t.dr_decl_pointer in
  ignore (qual_type_to_sil_type tenv qual_type)


let add_type_from_decl_ref_opt qual_type_to_sil_type tenv decl_ref_opt fail_if_not_found =
  match decl_ref_opt with
  (* translate interface first if found *)
  | Some dr ->
      add_type_from_decl_ref qual_type_to_sil_type tenv dr
  | _ ->
      if fail_if_not_found then assert false


let add_type_from_decl_ref_list qual_type_to_sil_type tenv decl_ref_list =
  List.iter ~f:(add_type_from_decl_ref qual_type_to_sil_type tenv) decl_ref_list


let get_function_decl_with_body decl_ptr =
  let open Clang_ast_t in
  let decl_opt = get_decl decl_ptr in
  let decl_ptr' =
    match decl_opt with
    | Some (FunctionDecl (_, _, _, fdecl_info))
    | Some (CXXMethodDecl (_, _, _, fdecl_info, _))
    | Some (CXXConstructorDecl (_, _, _, fdecl_info, _))
    | Some (CXXConversionDecl (_, _, _, fdecl_info, _))
    | Some (CXXDestructorDecl (_, _, _, fdecl_info, _)) ->
        fdecl_info.Clang_ast_t.fdi_decl_ptr_with_body
    | _ ->
        Some decl_ptr
  in
  if [%equal: int option] decl_ptr' (Some decl_ptr) then decl_opt else get_decl_opt decl_ptr'


let get_info_from_decl_ref decl_ref =
  let name_info = match decl_ref.Clang_ast_t.dr_name with Some ni -> ni | _ -> assert false in
  let decl_ptr = decl_ref.Clang_ast_t.dr_decl_pointer in
  let qual_type =
    match decl_ref.Clang_ast_t.dr_qual_type with Some tp -> tp | _ -> assert false
  in
  (name_info, decl_ptr, qual_type)


let type_of_decl decl =
  let open Clang_ast_t in
  match decl with
  | ObjCMethodDecl (_, _, obj_c_method_decl_info) ->
      Some obj_c_method_decl_info.omdi_result_type.qt_type_ptr
  | ObjCPropertyDecl (_, _, obj_c_property_decl_info) ->
      Some obj_c_property_decl_info.opdi_qual_type.qt_type_ptr
  | EnumDecl (_, _, type_ptr, _, _, _, _)
  | RecordDecl (_, _, type_ptr, _, _, _, _)
  | CXXRecordDecl (_, _, type_ptr, _, _, _, _, _)
  | ClassTemplateSpecializationDecl (_, _, type_ptr, _, _, _, _, _, _, _, _)
  | ClassTemplatePartialSpecializationDecl (_, _, type_ptr, _, _, _, _, _, _, _, _)
  | TemplateTypeParmDecl (_, _, type_ptr)
  | ObjCTypeParamDecl (_, _, type_ptr)
  | TypeAliasDecl (_, _, type_ptr)
  | TypedefDecl (_, _, type_ptr, _)
  | UnresolvedUsingTypenameDecl (_, _, type_ptr) ->
      Some type_ptr
  | BindingDecl (_, _, qual_type, _)
  | FieldDecl (_, _, qual_type, _)
  | ObjCAtDefsFieldDecl (_, _, qual_type, _)
  | ObjCIvarDecl (_, _, qual_type, _, _)
  | FunctionDecl (_, _, qual_type, _)
  | CXXMethodDecl (_, _, qual_type, _, _)
  | CXXConstructorDecl (_, _, qual_type, _, _)
  | CXXConversionDecl (_, _, qual_type, _, _)
  | CXXDestructorDecl (_, _, qual_type, _, _)
  | MSPropertyDecl (_, _, qual_type)
  | NonTypeTemplateParmDecl (_, _, qual_type)
  | VarDecl (_, _, qual_type, _)
  | DecompositionDecl (_, _, qual_type, _, _)
  | ImplicitParamDecl (_, _, qual_type, _)
  | OMPCapturedExprDecl (_, _, qual_type, _)
  | ParmVarDecl (_, _, qual_type, _)
  | VarTemplateSpecializationDecl (_, _, _, qual_type, _)
  | VarTemplatePartialSpecializationDecl (_, _, _, qual_type, _)
  | EnumConstantDecl (_, _, qual_type, _)
  | IndirectFieldDecl (_, _, qual_type, _)
  | OMPDeclareReductionDecl (_, _, qual_type)
  | UnresolvedUsingValueDecl (_, _, qual_type) ->
      Some qual_type.qt_type_ptr
  | _ ->
      None


let get_record_fields decl =
  let open Clang_ast_t in
  match decl with
  | ClassTemplateSpecializationDecl (_, _, _, decl_list, _, _, _, _, _, _, _)
  | CXXRecordDecl (_, _, _, decl_list, _, _, _, _)
  | RecordDecl (_, _, _, decl_list, _, _, _) ->
      List.filter ~f:(function FieldDecl _ -> true | _ -> false) decl_list
  | _ ->
      []


let get_cxx_base_classes decl =
  let open Clang_ast_t in
  match decl with
  | CXXRecordDecl (_, _, _, _, _, _, _, cxx_record_info)
  | ClassTemplateSpecializationDecl (_, _, _, _, _, _, _, cxx_record_info, _, _, _) ->
      cxx_record_info.xrdi_bases
  | _ ->
      []


let get_cxx_virtual_base_classes decl =
  let open Clang_ast_t in
  match decl with
  | CXXRecordDecl (_, _, _, _, _, _, _, cxx_record_info)
  | ClassTemplateSpecializationDecl (_, _, _, _, _, _, _, cxx_record_info, _, _, _) ->
      cxx_record_info.xrdi_transitive_vbases
  | _ ->
      []


let is_nonnull_param decl ~index param =
  match (Clang_ast_proj.get_function_decl_tuple decl, param) with
  | Some _, Clang_ast_t.ParmVarDecl (_, _, qual_type, _) ->
      (* [DecayedType]: an array parameter such as [int fds[_Nonnull 2]]; [ParenType]: a
         parenthesized declarator such as [int* _Nonnull (p)] *)
      let rec strip ({Clang_ast_t.qt_type_ptr} as qual_type) =
        match get_type qt_type_ptr with
        | Some (DecayedType (_, inner) | ParenType (_, inner)) ->
            strip inner
        | _ ->
            qual_type
      in
      let annot = sil_annot_of_type_aux ~c_function:true (strip qual_type) in
      let has_nonnull_attribute decl ~f =
        List.exists (Clang_ast_proj.get_decl_tuple decl).di_attributes ~f:(function
          | `NonNullAttr (_, {Clang_ast_t.nnai_args}) ->
              f nnai_args
          | _ ->
              false )
      in
      Annotations.ia_is_nonnull annot
      || (not (Annotations.ia_is_nullable annot))
         && ( has_nonnull_attribute decl ~f:(fun args ->
                  List.is_empty args || List.mem args index ~equal:Int.equal )
            || has_nonnull_attribute param ~f:(fun _ -> true) )
  | _ ->
      false


(* true if a decl has a NS_NOESCAPE attribute *)
let is_no_escape_block_arg decl =
  let has_noescape_attr attr = match attr with `NoEscapeAttr _ -> true | _ -> false in
  let attrs = (Clang_ast_proj.get_decl_tuple decl).di_attributes in
  List.exists attrs ~f:has_noescape_attr


let is_cpp_implicit_decl decl =
  let decl_info = Clang_ast_proj.get_decl_tuple decl in
  decl_info.Clang_ast_t.di_is_implicit


let get_superclass_curr_class_objc_from_decl (decl : Clang_ast_t.decl) =
  match decl with
  | ObjCInterfaceDecl (_, _, _, _, otdi) ->
      otdi.otdi_super
  | ObjCImplementationDecl (_, ni, _, _, oi) -> (
    match
      oi.Clang_ast_t.oidi_class_interface
      |> Option.map ~f:(fun dr -> dr.Clang_ast_t.dr_decl_pointer)
      |> Option.value_map ~f:get_decl ~default:None
    with
    | Some (ObjCInterfaceDecl (_, _, _, _, otdi)) ->
        otdi.otdi_super
    | _ ->
        Logging.die InternalError
          "Expected that ObjCImplementationDecl always has a pointer to it's interface, but wasn't \
           the case with %s"
          ni.Clang_ast_t.ni_name )
  | ObjCCategoryDecl (_, _, _, _, ocdi) ->
      ocdi.odi_class_interface
  | ObjCCategoryImplDecl (_, _, _, _, ocidi) ->
      ocidi.ocidi_class_interface
  | decl ->
      Logging.die InternalError
        "Expected to be called only with ObjCInterfaceDecl, ObjCImplementationDecl, \
         ObjCCategoryDecl or ObjCCategoryImplDecl, but got %s"
        (Clang_ast_proj.get_decl_kind_string decl)


let get_captured_mode ~lci_capture_this ~lci_capture_kind =
  (* see http://en.cppreference.com/w/cpp/language/lambda *)
  let is_by_ref =
    match lci_capture_kind with
    | `LCK_ByRef (* explicit with [&x] or implicit with [&] *)
    | `LCK_This (* explicit with [this] or implicit with [&] *)
    | `LCK_VLAType
      (* capture a variable-length array by reference. we probably don't handle
         this correctly elsewhere, but it's definitely not captured by value! *)
      ->
        true
    | `LCK_ByCopy (* explicit with [x] or implicit with [=] *) ->
        (* [=] captures this by reference and everything else by value *)
        lci_capture_this
    | `LCK_StarThis (* [*this] is special syntax for capturing current object by value *) ->
        false
  in
  if is_by_ref then CapturedVar.ByReference else CapturedVar.ByValue


type structured_binding =
  | BindingExpr of Clang_ast_t.stmt
  | BindingTemporary of {init: Clang_ast_t.stmt; qual_type: Clang_ast_t.qual_type}
  | BindingReference
  | BindingAlias

let rec get_materialized_temporary_init (init : Clang_ast_t.stmt) =
  match init with
  | `ExprWithCleanups (stmt_info, [stmt], expr_info, cleanups_info) ->
      get_materialized_temporary_init stmt
      |> Option.map ~f:(fun (stmt, qual_type) ->
          let expr_info = {expr_info with Clang_ast_t.ei_value_kind= `RValue} in
          (`ExprWithCleanups (stmt_info, [stmt], expr_info, cleanups_info), qual_type) )
  | `ImplicitCastExpr
      (_, [stmt], _, {cei_cast_kind= `DerivedToBase | `UncheckedDerivedToBase | `NoOp}, _) ->
      get_materialized_temporary_init stmt
  | `MaterializeTemporaryExpr (_, [stmt], {ei_qual_type}, _) ->
      Some (stmt, ei_qual_type)
  | _ ->
      None


let get_structured_binding {Clang_ast_t.qt_type_ptr= binding_type_ptr}
    {Clang_ast_t.binding_var; decomposed_decl; binding_expr} =
  let is_reference_type type_ptr =
    match get_desugared_type type_ptr with
    | Some (LValueReferenceType _ | RValueReferenceType _) ->
        true
    | _ ->
        false
  in
  match binding_var with
  | None ->
      Option.map binding_expr ~f:(fun expr -> BindingExpr expr)
  | Some {vdi_init_expr} -> (
    match Option.bind vdi_init_expr ~f:get_materialized_temporary_init with
    | Some (init, qual_type) ->
        Some (BindingTemporary {init; qual_type})
    | None ->
        let is_decomposed_reference =
          match Option.bind decomposed_decl ~f:get_decl with
          | Some (DecompositionDecl (_, _, {qt_type_ptr}, {vdi_init_expr}, _)) ->
              is_reference_type qt_type_ptr
              && Option.bind vdi_init_expr ~f:get_materialized_temporary_init |> Option.is_none
          | _ ->
              false
        in
        if is_reference_type binding_type_ptr || is_decomposed_reference then Some BindingReference
        else Some BindingAlias )


(** [__builtin_choose_expr (c, a, b)]: [a] or [b], as the constant [c] selects *)
let chosen_arm (stmt : Clang_ast_t.stmt) =
  let rec constant (cond : Clang_ast_t.stmt) =
    match cond with
    | `ConstantExpr (_, _, _, {Clang_ast_t.ce_literal= Some {ili_value}})
    | `IntegerLiteral (_, _, _, {Clang_ast_t.ili_value}) -> (
      match IntLit.of_string ili_value with value -> Some value | exception Failure _ -> None )
    | `ParenExpr (_, [cond], _) | `ImplicitCastExpr (_, [cond], _, _, _) ->
        constant cond
    | _ ->
        None
  in
  match stmt with
  | `ChooseExpr (_, [cond; then_arm; else_arm], _) ->
      Option.map (constant cond) ~f:(fun value ->
          if IntLit.iszero value then else_arm else then_arm )
  | _ ->
      None


module IndirectGoto = struct
  type label = {pointer: Clang_ast_t.pointer; name: string}

  (** what a definition of a local pointer variable may store *)
  type source =
    | Label of label * Clang_ast_t.pointer  (** [&&l], and the pointer of that expression *)
    | Var of Clang_ast_t.pointer  (** the value of another local variable *)
    | Entry of Clang_ast_t.pointer  (** an entry of a local array *)
    | Unknown

  type t =
    { labels: label list  (** the labels whose address is taken, in order of first appearance *)
    ; any_labels: label list
          (** where a jump whose target has an unknown origin may go: [labels], and every other
              label of the procedure too when it runs code that the AST does not show *)
    ; label_index: int IInt.Map.t  (** the position of each label in [labels] *)
    ; defs: source list IInt.Map.t
          (** the definitions of the local pointer variables: initializer and assignments *)
    ; tables: label option list IInt.Map.t
          (** the local arrays initialized with label addresses (or null) only *)
    ; tracked: IInt.Set.t
          (** the variables declared in the procedure, other than [extern] ones, references and
              those with a cleanup function, whose value only reaches computed gotos and other
              tracked variables: no other code names them and no other expression reads them; none
              when the procedure runs code that the AST does not show *)
    ; tagged: IInt.Set.t
          (** the [&&l] expressions whose value only reaches computed gotos and tracked variables *)
    }

  let mk_label {Clang_ast_t.alei_pointer; alei_label} = {pointer= alei_pointer; name= alei_label}

  (** one step of Clang's [Expr::IgnoreParens]: the expression whose value [stmt] is, with no
      evaluation of its own *)
  let ignore_parens_step (stmt : Clang_ast_t.stmt) =
    match stmt with
    | `ParenExpr (_, [stmt], _)
    | `UnaryOperator (_, [stmt], _, {Clang_ast_t.uoi_kind= `Extension})
    | `GenericSelectionExpr (_, _, _, {Clang_ast_t.gse_value= Some stmt}) ->
        Some stmt
    | `ChooseExpr _ ->
        chosen_arm stmt
    | _ ->
        None


  let rec strip_conversions (stmt : Clang_ast_t.stmt) =
    match stmt with
    | `ImplicitCastExpr (_, [stmt], _, {Clang_ast_t.cei_cast_kind= `NoOp | `BitCast}, _)
    | `CStyleCastExpr (_, [stmt], _, {Clang_ast_t.cei_cast_kind= `NoOp | `BitCast}, _) ->
        strip_conversions stmt
    | _ -> (
      match ignore_parens_step stmt with Some stmt -> strip_conversions stmt | None -> stmt )


  let local_var (stmt : Clang_ast_t.stmt) =
    match stmt with
    | `DeclRefExpr (_, _, _, {Clang_ast_t.drti_decl_ref= Some {dr_kind= `Var; dr_decl_pointer}}) ->
        Some dr_decl_pointer
    | _ ->
        None


  (** [x] read as a value *)
  let variable_read (stmt : Clang_ast_t.stmt) =
    match stmt with
    | `ImplicitCastExpr (_, [var], _, {Clang_ast_t.cei_cast_kind= `LValueToRValue}, _) ->
        local_var var
    | _ ->
        None


  (** [a[i]] read as a value: [(a, a[i], i)] *)
  let table_read (stmt : Clang_ast_t.stmt) =
    match stmt with
    | `ImplicitCastExpr
        ( _
        , [ ( `ArraySubscriptExpr
                ( _
                , [ `ImplicitCastExpr
                      (_, [table], _, {Clang_ast_t.cei_cast_kind= `ArrayToPointerDecay}, _)
                  ; index ]
                , _ ) as subscript ) ]
        , _
        , {Clang_ast_t.cei_cast_kind= `LValueToRValue}
        , _ ) ->
        Option.map (local_var table) ~f:(fun table -> (table, subscript, index))
    | _ ->
        None


  let rec sources_of stmt =
    match strip_conversions stmt with
    | `AddrLabelExpr ({Clang_ast_t.si_pointer}, _, _, info) ->
        [Label (mk_label info, si_pointer)]
    | `ConditionalOperator (_, [_; then_branch; else_branch], _) ->
        sources_of then_branch @ sources_of else_branch
    | stmt -> (
      match (variable_read stmt, table_read stmt) with
      | Some var, _ ->
          [Var var]
      | None, Some (table, _, _) ->
          [Entry table]
      | None, None ->
          [Unknown] )


  (** the branch of an [if constexpr] or [if consteval] that is not translated, as in [CTrans] *)
  let discarded_branch {Clang_ast_t.si_source_range} (info : Clang_ast_t.if_stmt_info) =
    let else_branch = Option.map info.isi_else ~f:fst in
    if info.isi_is_consteval then
      if info.isi_is_negated_consteval then else_branch else Some info.isi_then
    else if info.isi_is_constexpr then
      match get_stmt info.isi_cond si_source_range with
      | Some (`ConstantExpr (_, _, _, {Clang_ast_t.ce_literal= Some {ili_value}})) -> (
        match IntLit.of_string ili_value with
        | cond ->
            if IntLit.iszero cond then Some info.isi_then else else_branch
        | exception Failure _ ->
            None )
      | _ ->
          None
    else None


  let stmt_pointer stmt = (fst (Clang_ast_proj.get_stmt_tuple stmt)).Clang_ast_t.si_pointer

  (** the subexpressions that [stmt] evaluates and that are not among its children: the source of an
      opaque value (the array that a structured binding or a lambda capture copies), a default
      argument or member initializer, an array filler *)
  let evaluated_non_children (stmt : Clang_ast_t.stmt) =
    match stmt with
    | `OpaqueValueExpr (_, _, _, {Clang_ast_t.ovei_source_expr= Some source})
    | `CXXDefaultArgExpr (_, _, _, {Clang_ast_t.xdaei_init_expr= Some source})
    | `CXXDefaultInitExpr (_, _, _, {Clang_ast_t.xdaei_init_expr= Some source})
    | `InitListExpr (_, _, _, {Clang_ast_t.ilei_array_filler= Some source}) ->
        [source]
    | _ ->
        []


  let evaluated_children stmt =
    snd (Clang_ast_proj.get_stmt_tuple stmt) @ evaluated_non_children stmt


  let is_reference {Clang_ast_t.qt_type_ptr} =
    match get_desugared_type qt_type_ptr with
    | Some (LValueReferenceType _ | RValueReferenceType _) ->
        true
    | _ ->
        false


  (** code that a variably modified type runs where it is written *)
  type type_code =
    | Size of int  (** the size of a variable length array: the pointer of the expression *)
    | Unshown of int
        (** code that is never in the AST, the operand of [__typeof__] or the size of an array in a
            template instantiation: the pointer of the type *)
  [@@deriving equal]

  (** the code [type_ptr] runs, found as Clang's CodeGen finds it ([EmitVariablyModifiedType]):
      through pointers, references, arrays, return types (not parameter types) and sugar *)
  let rec type_code memo type_ptr =
    match get_type type_ptr with
    | None ->
        []
    | Some c_type -> (
        let {Clang_ast_t.ti_pointer; ti_desugared_type} = Clang_ast_proj.get_type_tuple c_type in
        match IInt.Hash.find_opt memo ti_pointer with
        | Some code ->
            code
        | None ->
            let of_qual_type {Clang_ast_t.qt_type_ptr} = type_code memo qt_type_ptr in
            let code =
              match c_type with
              | VariableArrayType (_, {arti_element_type}, size) ->
                  (if Int.equal size 0 then [] else [Size size]) @ of_qual_type arti_element_type
              | DependentSizedArrayType _ ->
                  [Unshown ti_pointer]
              | ConstantArrayType (_, {arti_element_type}, _)
              | IncompleteArrayType (_, {arti_element_type}) ->
                  of_qual_type arti_element_type
              | PointerType (_, pointee)
              | BlockPointerType (_, pointee)
              | LValueReferenceType (_, pointee)
              | RValueReferenceType (_, pointee)
              | MemberPointerType (_, pointee)
              | AtomicType (_, pointee) ->
                  of_qual_type pointee
              | FunctionProtoType (_, {fti_return_type}, _)
              | FunctionNoProtoType (_, {fti_return_type}) ->
                  of_qual_type fti_return_type
              | _ -> (
                  let code = Option.value_map ti_desugared_type ~default:[] ~f:(type_code memo) in
                  match (c_type, code) with
                  | TypeOfExprType _, _ :: _ ->
                      (* the operand of [__typeof__] runs when its type is variably modified *)
                      Unshown ti_pointer :: code
                  | _ ->
                      code )
            in
            IInt.Hash.add memo ti_pointer code ;
            code )


  (** Whether [roots], or code nested in them, run code that is not in the AST: the AST has the
      sizes of the variable length arrays a declaration declares, as its children, but not the code
      of the variably modified types written elsewhere: in casts, behind pointers or typedefs, in
      [sizeof (type)] or [__typeof__], which Clang evaluates too. The types of the procedure's
      parameters run on entry, before its labels and local variables exist. *)
  let runs_hidden_code roots =
    let memo = IInt.Hash.create 16 in
    let shown = IInt.Hash.create 256 in
    let code = ref [] in
    let parameter_code = ref [] in
    let add_type type_ptr = code := List.rev_append (type_code memo type_ptr) !code in
    let rec visit ~nested (stmt : Clang_ast_t.stmt) =
      let {Clang_ast_t.si_pointer}, children = Clang_ast_proj.get_stmt_tuple stmt in
      IInt.Hash.replace shown si_pointer () ;
      Option.iter (Clang_ast_proj.get_expr_tuple stmt) ~f:(fun (_, _, {Clang_ast_t.ei_qual_type}) ->
          add_type ei_qual_type.Clang_ast_t.qt_type_ptr ) ;
      ( match stmt with
      | `DeclRefExpr (_, _, {Clang_ast_t.ei_qual_type}, {drti_decl_ref= Some {dr_kind= `ParmVar}})
        when not nested ->
          let parameter_type = ei_qual_type.Clang_ast_t.qt_type_ptr in
          parameter_code := List.rev_append (type_code memo parameter_type) !parameter_code
      | `UnaryExprOrTypeTraitExpr (_, _, _, {uttei_qual_type}) ->
          add_type uttei_qual_type.Clang_ast_t.qt_type_ptr
      | `DeclStmt (_, _, decls) ->
          List.iter decls ~f:(visit_decl ~nested)
      | `BlockExpr (_, _, _, decl) ->
          visit_decl ~nested:true decl
      | _ ->
          () ) ;
      List.iter (evaluated_non_children stmt) ~f:(visit ~nested) ;
      let body = match stmt with `LambdaExpr _ -> List.last children | _ -> None in
      List.iter children ~f:(fun child ->
          let is_body = Option.exists body ~f:(phys_equal child) in
          visit ~nested:(nested || is_body) child )
    and visit_decl ~nested (decl : Clang_ast_t.decl) =
      let visit_nested = Option.iter ~f:(visit ~nested:true) in
      ( match decl with
      | VarDecl (_, _, {qt_type_ptr}, {vdi_init_expr}) ->
          add_type qt_type_ptr ;
          Option.iter vdi_init_expr ~f:(visit ~nested)
      | TypedefDecl (_, _, type_ptr, _) | TypeAliasDecl (_, _, type_ptr) ->
          add_type type_ptr
      | FunctionDecl (_, _, _, {fdi_body})
      | CXXMethodDecl (_, _, _, {fdi_body}, _)
      | CXXConversionDecl (_, _, _, {fdi_body}, _)
      | CXXDestructorDecl (_, _, _, {fdi_body}, _) ->
          visit_nested fdi_body
      | CXXConstructorDecl (_, _, _, {fdi_body}, {xmdi_cxx_ctor_initializers}) ->
          visit_nested fdi_body ;
          List.iter xmdi_cxx_ctor_initializers ~f:(fun {Clang_ast_t.xci_init_expr} ->
              visit_nested xci_init_expr )
      | BlockDecl (_, {bdi_body}) ->
          visit_nested bdi_body
      | FieldDecl (_, _, _, {fldi_init_expr}) ->
          visit_nested fldi_init_expr
      | _ ->
          () ) ;
      Option.iter (Clang_ast_proj.get_decl_context_tuple decl) ~f:(fun (decls, _) ->
          List.iter decls ~f:(visit_decl ~nested:true) )
    in
    List.iter roots ~f:(visit ~nested:false) ;
    List.exists !code ~f:(fun part ->
        (not (List.mem !parameter_code part ~equal:equal_type_code))
        && match part with Size size -> not (IInt.Hash.mem shown size) | Unshown _ -> true )


  let collect roots =
    let labels = ref [] in
    let label_index = ref IInt.Map.empty in
    let label_count = ref 0 in
    let defs = ref IInt.Map.empty in
    let tables = ref IInt.Map.empty in
    let table_tags = ref [] in
    let goto_tags = ref IInt.Set.empty in
    let declared = ref IInt.Set.empty in
    let escaped = ref IInt.Set.empty in
    let defined_labels = ref [] in
    let add_label info =
      let label = mk_label info in
      if not (IInt.Map.mem label.pointer !label_index) then (
        label_index := IInt.Map.add label.pointer !label_count !label_index ;
        incr label_count ;
        labels := label :: !labels )
    in
    let add_def var source =
      defs :=
        IInt.Map.update var
          (fun previous -> Some (source :: Option.value previous ~default:[]))
          !defs
    in
    let escape var = escaped := IInt.Set.add var !escaped in
    (* nested code is another procedure: its labels are not targets here, and the variables it
       names, such as static locals, may change behind the procedure *)
    let rec escape_named (stmt : Clang_ast_t.stmt) =
      ( match stmt with
      | `DeclRefExpr (_, _, _, {drti_decl_ref= Some {dr_decl_pointer}}) ->
          escape dr_decl_pointer
      | `BlockExpr (_, _, _, decl) ->
          escape_named_in_decl decl
      | `DeclStmt (_, _, decls) ->
          List.iter decls ~f:escape_named_in_decl
      | _ ->
          () ) ;
      List.iter (evaluated_children stmt) ~f:escape_named
    and escape_named_in_decl (decl : Clang_ast_t.decl) =
      let iter_stmt = Option.iter ~f:escape_named in
      ( match decl with
      | FunctionDecl (_, _, _, {fdi_body})
      | CXXMethodDecl (_, _, _, {fdi_body}, _)
      | CXXConversionDecl (_, _, _, {fdi_body}, _)
      | CXXDestructorDecl (_, _, _, {fdi_body}, _) ->
          iter_stmt fdi_body
      | CXXConstructorDecl (_, _, _, {fdi_body}, {xmdi_cxx_ctor_initializers}) ->
          iter_stmt fdi_body ;
          List.iter xmdi_cxx_ctor_initializers ~f:(fun {Clang_ast_t.xci_init_expr} ->
              iter_stmt xci_init_expr )
      | BlockDecl (_, {bdi_body}) ->
          iter_stmt bdi_body
      | FieldDecl (_, _, _, {fldi_init_expr}) ->
          iter_stmt fldi_init_expr
      | VarDecl (_, _, _, {vdi_init_expr}) ->
          iter_stmt vdi_init_expr
      | _ ->
          () ) ;
      Option.iter (Clang_ast_proj.get_decl_context_tuple decl) ~f:(fun (decls, _) ->
          List.iter decls ~f:escape_named_in_decl )
    in
    (* code that runs but is not translated, such as the size of the variable length array that
       [sizeof] measures: its labels are targets, and the variables it names are not tracked *)
    let rec walk_opaque (stmt : Clang_ast_t.stmt) =
      match stmt with
      | `AddrLabelExpr (_, _, _, info) ->
          add_label info
      | `LambdaExpr _ | `BlockExpr _ ->
          escape_named stmt
      | `DeclRefExpr (_, _, _, {drti_decl_ref= Some {dr_decl_pointer}}) ->
          escape dr_decl_pointer
      | `DeclStmt (_, children, decls) ->
          List.iter decls ~f:escape_named_in_decl ;
          List.iter children ~f:walk_opaque
      | _ ->
          List.iter (evaluated_children stmt) ~f:walk_opaque
    in
    (* [stmt] computes the value of a definition or of the target of a computed goto: [record]
       receives what this value may be *)
    let rec walk_source record stmt =
      match strip_conversions stmt with
      | `AddrLabelExpr ({Clang_ast_t.si_pointer}, _, _, info) ->
          add_label info ;
          record (Label (mk_label info, si_pointer))
      | `ConditionalOperator (_, [cond; then_branch; else_branch], _) ->
          walk ~clean:false cond ;
          walk_source record then_branch ;
          walk_source record else_branch
      | stmt -> (
        match (variable_read stmt, table_read stmt) with
        | Some var, _ ->
            record (Var var)
        | None, Some (table, _, index) ->
            record (Entry table) ;
            walk ~clean:false index
        | None, None ->
            record Unknown ;
            walk ~clean:false stmt )
    (* [clean]: the value of [stmt] is discarded, or only compared with zero *)
    and walk ~clean (stmt : Clang_ast_t.stmt) =
      let walk_children ~clean stmt = List.iter (evaluated_children stmt) ~f:(walk ~clean) in
      match stmt with
      | `AddrLabelExpr (_, _, _, info) ->
          add_label info
      | `UnaryExprOrTypeTraitExpr (_, children, _, {uttei_kind= `SizeOf}) ->
          (* the size of a variable length array: [sizeof] evaluates its operand *)
          List.iter children ~f:walk_opaque
      | `UnaryExprOrTypeTraitExpr _
      | `CXXNoexceptExpr _
      | `RequiresExpr _
      | `ConceptSpecializationExpr _ ->
          (* unevaluated operands *)
          ()
      | `LambdaExpr (_, children, _, _) ->
          (* the capture initializers run here; the body, the last child, is nested code *)
          Option.iter (List.drop_last children) ~f:(List.iter ~f:(walk ~clean:false)) ;
          Option.iter (List.last children) ~f:escape_named
      | `BlockExpr (_, _, _, decl) ->
          escape_named_in_decl decl
      | `GenericSelectionExpr (_, children, _, {gse_value}) -> (
        match gse_value with
        | Some value ->
            walk ~clean value
        | None ->
            List.iter children ~f:(walk ~clean:false) )
      | `ChooseExpr (_, children, _) -> (
        match chosen_arm stmt with
        | Some arm ->
            walk ~clean arm
        | None ->
            List.iter children ~f:(walk ~clean:false) )
      | `IfStmt (stmt_info, children, if_stmt_info) ->
          let discarded = discarded_branch stmt_info if_stmt_info in
          List.iter children ~f:(fun child ->
              if not (Option.exists discarded ~f:(Int.equal (stmt_pointer child))) then
                walk ~clean:true child )
      | `CompoundStmt _
      | `CaseStmt _
      | `DefaultStmt _
      | `WhileStmt _
      | `DoStmt _
      | `ForStmt _
      | `SwitchStmt _ ->
          (* statements, and conditions *)
          walk_children ~clean:true stmt
      | `LabelStmt (_, _, {lsi_pointer; lsi_label}) ->
          defined_labels := {pointer= lsi_pointer; name= lsi_label} :: !defined_labels ;
          walk_children ~clean stmt
      | `AttributedStmt _
      | `ParenExpr _
      | `ExprWithCleanups _
      | `UnaryOperator (_, _, _, {uoi_kind= `Extension}) ->
          walk_children ~clean stmt
      | `StmtExpr (_, [`CompoundStmt (_, stmts)], _) ->
          (* the value of the last statement is the value of the expression *)
          let last = List.length stmts - 1 in
          List.iteri stmts ~f:(fun i stmt -> walk ~clean:(clean || i < last) stmt)
      | `BinaryOperator (_, [lhs; rhs], _, {boi_kind= `Comma}) ->
          walk ~clean:true lhs ;
          walk ~clean rhs
      | `CStyleCastExpr (_, _, _, {cei_cast_kind= `ToVoid}, _) ->
          walk_children ~clean:true stmt
      | `BinaryOperator (_, [lhs; rhs], _, {boi_kind= `Assign}) when Option.is_some (local_var lhs)
        ->
          Option.iter (local_var lhs) ~f:(fun var ->
              walk_source (add_def var) rhs ;
              (* the value of the assignment, that of [var], is read *)
              if not clean then escape var )
      | `IndirectGotoStmt (_, [target]) ->
          walk_source
            (function
              | Label (_, expr) ->
                  goto_tags := IInt.Set.add expr !goto_tags
              | Var _ | Entry _ | Unknown ->
                  () )
            target
      | `DeclRefExpr (_, _, _, {drti_decl_ref= Some {dr_decl_pointer}}) ->
          escape dr_decl_pointer
      | `DeclStmt (_, children, decls) ->
          let inits = List.filter_map decls ~f:declare in
          (* the other children are sizes of variable length arrays, not always translated *)
          List.iter children ~f:(fun child ->
              if not (List.mem inits (stmt_pointer child) ~equal:Int.equal) then walk_opaque child )
      | _ ->
          walk_children ~clean:false stmt
    (* the pointer of the initializer, if [decl] has one *)
    and declare (decl : Clang_ast_t.decl) =
      match decl with
      | VarDecl (_, _, _, {vdi_is_extern= true; vdi_init_expr}) ->
          Option.iter vdi_init_expr ~f:(walk ~clean:false) ;
          Option.map vdi_init_expr ~f:stmt_pointer
      | VarDecl ({di_pointer; di_attributes}, _, qual_type, {vdi_init_expr})
        when is_reference qual_type
             || List.exists di_attributes ~f:(function `CleanupAttr _ -> true | _ -> false) ->
          (* a reference and what it is bound to are the same storage, which both names write; the
             function [__attribute__((cleanup(f)))] names receives the address of the variable:
             none of them is tracked *)
          escape di_pointer ;
          Option.iter vdi_init_expr ~f:(walk ~clean:false) ;
          Option.map vdi_init_expr ~f:stmt_pointer
      | VarDecl ({di_pointer}, _, _, {vdi_init_expr}) ->
          declared := IInt.Set.add di_pointer !declared ;
          Option.map vdi_init_expr ~f:(fun init ->
              ( match init with
              | `InitListExpr (_, elements, _, _) -> (
                  let entry element =
                    match strip_conversions element with
                    | `AddrLabelExpr ({Clang_ast_t.si_pointer}, _, _, info) ->
                        Some (Some (info, si_pointer))
                    | `ImplicitValueInitExpr _ ->
                        Some None
                    | _ ->
                        None
                  in
                  match Option.all (List.map elements ~f:entry) with
                  | Some entries ->
                      let entries =
                        List.map entries
                          ~f:
                            (Option.map ~f:(fun (info, expr) ->
                                 add_label info ;
                                 (mk_label info, expr) ) )
                      in
                      tables :=
                        IInt.Map.add di_pointer (List.map entries ~f:(Option.map ~f:fst)) !tables ;
                      table_tags :=
                        (di_pointer, List.filter_map entries ~f:(Option.map ~f:snd)) :: !table_tags
                  | None ->
                      add_def di_pointer Unknown ;
                      walk ~clean:false init )
              | init ->
                  walk_source (add_def di_pointer) init ) ;
              stmt_pointer init )
      | decl ->
          (* local classes *)
          escape_named_in_decl decl ;
          None
    in
    List.iter roots ~f:(walk ~clean:false) ;
    (* a variable that a variable or expression that is not tracked may read is not tracked *)
    let untracked =
      let rec untrack untracked = function
        | [] ->
            untracked
        | var :: vars when IInt.Set.mem var untracked ->
            untrack untracked vars
        | var :: vars ->
            let read =
              IInt.Map.find_opt var !defs |> Option.value ~default:[]
              |> List.filter_map ~f:(function
                | Var var | Entry var ->
                    Some var
                | Label _ | Unknown ->
                    None )
            in
            untrack (IInt.Set.add var untracked) (List.rev_append read vars)
      in
      let written_elsewhere =
        IInt.Map.fold
          (fun var _ vars -> if IInt.Set.mem var !declared then vars else var :: vars)
          !defs []
      in
      untrack IInt.Set.empty (List.rev_append written_elsewhere (IInt.Set.elements !escaped))
    in
    (* code the AST does not show may write any variable and take the address of any label *)
    let hidden_code = runs_hidden_code roots in
    let tracked = if hidden_code then IInt.Set.empty else IInt.Set.diff !declared untracked in
    let labels = List.rev !labels in
    let any_labels =
      if hidden_code then
        labels
        @ List.rev_filter !defined_labels ~f:(fun {pointer} ->
            not (IInt.Map.mem pointer !label_index) )
      else labels
    in
    let tagged =
      let add_tags tagged exprs = List.fold exprs ~init:tagged ~f:(Fn.flip IInt.Set.add) in
      let tagged =
        IInt.Map.fold
          (fun var sources tagged ->
            if IInt.Set.mem var tracked then
              add_tags tagged
                (List.filter_map sources ~f:(function
                  | Label (_, expr) ->
                      Some expr
                  | Var _ | Entry _ | Unknown ->
                      None ))
            else tagged )
          !defs !goto_tags
      in
      List.fold !table_tags ~init:tagged ~f:(fun tagged (table, exprs) ->
          if IInt.Set.mem table tracked then add_tags tagged exprs else tagged )
    in
    {labels; any_labels; label_index= !label_index; defs= !defs; tables= !tables; tracked; tagged}


  let table_entries t table =
    if IInt.Set.mem table t.tracked then IInt.Map.find_opt table t.tables else None


  (** the labels the sources may be the address of, in the order of [t.labels]; each definition is
      read once *)
  let resolve t sources =
    let rec labels_of ~visited found sources =
      match sources with
      | [] ->
          Some found
      | Label ({pointer}, _) :: sources ->
          labels_of ~visited (IInt.Set.add pointer found) sources
      | Unknown :: _ ->
          None
      | Entry table :: sources -> (
        match table_entries t table with
        | None ->
            None
        | Some entries ->
            let found =
              List.fold entries ~init:found ~f:(fun found entry ->
                  Option.fold entry ~init:found ~f:(fun found {pointer} ->
                      IInt.Set.add pointer found ) )
            in
            labels_of ~visited found sources )
      | Var var :: sources when IInt.Set.mem var visited ->
          labels_of ~visited found sources
      | Var var :: sources -> (
        match IInt.Map.find_opt var t.defs with
        | Some (_ :: _ as defs) when IInt.Set.mem var t.tracked ->
            labels_of ~visited:(IInt.Set.add var visited) found (List.rev_append defs sources)
        | _ ->
            None )
    in
    labels_of ~visited:IInt.Set.empty IInt.Set.empty sources
    |> Option.map ~f:(fun found ->
        List.filter t.labels ~f:(fun {pointer} -> IInt.Set.mem pointer found) )


  let label_value t pointer =
    (* the i-th label (from 0) is at address i + 2: distinct labels have distinct values, none of
       them null or one of the sentinels 1 and -1 *)
    IInt.Map.find_opt pointer t.label_index |> Option.map ~f:(fun i -> IntLit.of_int (i + 2))


  let tag t ~expr label = if IInt.Set.mem expr t.tagged then label_value t label else None

  (** as Clang's [IndirectGotoStmt::getConstantTarget], with [Expr::IgnoreParenImpCasts] *)
  let rec constant_target (target : Clang_ast_t.stmt) =
    match target with
    | `AddrLabelExpr (_, _, _, info) ->
        Some (mk_label info)
    | `ImplicitCastExpr (_, [target], _, _, _)
    | `ConstantExpr (_, [target], _, _)
    | `ExprWithCleanups (_, [target], _, _)
    | `MaterializeTemporaryExpr (_, [target], _, _) ->
        constant_target target
    | _ ->
        Option.bind (ignore_parens_step target) ~f:constant_target


  type jump =
    | Single of label
    | Values of label list
    | Table of {table: Clang_ast_t.pointer; subscript: Clang_ast_t.stmt; entries: (int * label) list}
    | Any of label list

  let rec integer_literal (stmt : Clang_ast_t.stmt) =
    match stmt with
    | `IntegerLiteral (_, _, _, {Clang_ast_t.ili_value}) ->
        int_of_string_opt ili_value
    | `ParenExpr (_, [stmt], _) | `ImplicitCastExpr (_, [stmt], _, _, _) ->
        integer_literal stmt
    | _ ->
        None


  let classify t target =
    let target = strip_conversions target in
    let any_label = Any t.any_labels in
    let table =
      let open IOption.Let_syntax in
      let* table, subscript, index = table_read target in
      let+ entries = table_entries t table in
      let entries =
        List.filter_mapi entries ~f:(fun i entry -> Option.map entry ~f:(fun label -> (i, label)))
      in
      match integer_literal index with
      | Some i -> (
        match List.Assoc.find entries ~equal:Int.equal i with
        | Some label ->
            Single label
        | None ->
            (* out of the table: undefined behavior *)
            any_label )
      | None ->
          Table {table; subscript; entries}
    in
    match table with
    | Some jump ->
        jump
    | None -> (
      match resolve t (sources_of target) with
      | Some [label] ->
          Single label
      | Some (_ :: _ as labels) ->
          Values labels
      | Some [] | None ->
          any_label )
end
