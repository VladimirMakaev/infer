(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(* Every member of every SIL type that a procedure and the type environment reach, one complete
   pattern per type: a member added to one of these types later is a compile error here, which
   asks whether the Textual round trip carries it. A record field it carries is bound to a variable
   named after the field, one it does not carry to [_] and is listed in TextualNotCarried
   (TextualNotCarriedTest checks both). Types IR keeps abstract are not here. *)

(* a field missing from a record pattern, or a constructor missing from a match, is an error here *)
[@@@warning "+missing-record-field-pattern"]

[@@@warning "+partial-match"]

[@@@warnerror "+missing-record-field-pattern"]

[@@@warnerror "+partial-match"]

let _procdesc_view_t
    ({ Procdesc.View.attributes= _attributes
     ; nodes= _nodes
     ; nodes_num= _
     ; start_node= _start_node
     ; exit_node= _exit_node
     ; loop_heads= _
     ; wto= _ } :
      Procdesc.View.t ) =
  ()


let _procdesc_node_view_t
    ({ Procdesc.Node.View.id= _id
     ; dist_exit= _
     ; wto_index= _
     ; exn= _exn
     ; instrs= _instrs
     ; kind= _kind
     ; loc= _loc
     ; preds= _preds
     ; pname= _
     ; succs= _succs
     ; code_block_exit= _code_block_exit } :
      Procdesc.Node.View.t ) =
  ()


let _annot_t ({Annot.class_name= _class_name; parameters= _parameters} : Annot.t) = ()

let _procattributes_t
    ({ ProcAttributes.access= _access
     ; captured= _captured
     ; changed= _
     ; exceptions= _exceptions
     ; formals= _formals
     ; const_formals= _const_formals
     ; reference_formals= _reference_formals
     ; unused_formals= _unused_formals
     ; is_abstract= _
     ; is_bridge_method= _is_bridge_method
     ; is_cpp_const_member_fun= _is_cpp_const_member_fun
     ; is_cpp_copy_assignment= _is_cpp_copy_assignment
     ; is_cpp_copy_ctor= _is_cpp_copy_ctor
     ; is_cpp_coroutine= _is_cpp_coroutine
     ; cpp_scalar_indexed_return= _cpp_scalar_indexed_return
     ; is_cpp_virtual= _is_cpp_virtual
     ; is_override= _is_override
     ; is_cpp_move_ctor= _is_cpp_move_ctor
     ; is_cpp_empty_user_ctor= _is_cpp_empty_user_ctor
     ; is_static_ctor= _is_static_ctor
     ; is_cpp_deleted= _is_cpp_deleted
     ; is_cpp_implicit= _is_cpp_implicit
     ; is_defined= _is_defined
     ; is_native= _is_native
     ; is_java_synchronized_method= _is_java_synchronized_method
     ; is_csharp_synchronized_method= _
     ; is_async= _
     ; is_closure_wrapper= _
     ; swift_captures_self_weakly= _
     ; is_hack_wrapper= _
     ; block_as_arg_attributes= _block_as_arg_attributes
     ; is_no_return= _is_no_return
     ; is_objc_arc_on= _is_objc_arc_on
     ; is_specialized= _
     ; is_synthetic_method= _is_synthetic_method
     ; is_clang_variadic= _is_clang_variadic
     ; hack_variadic_position= _
     ; python_args= _
     ; sentinel_attr= _sentinel_attr
     ; clang_method_kind= _
     ; loc= _loc
     ; loc_instantiated= _loc_instantiated
     ; translation_unit= _translation_unit
     ; locals= _locals
     ; globals= _globals
     ; objc_accessor= _objc_accessor
     ; proc_name= _proc_name
     ; ret_type= _ret_type
     ; ret_annots= _ret_annots
     ; has_added_return_param= _has_added_return_param
     ; is_ret_type_pod= _is_ret_type_pod
     ; is_ret_constexpr= _is_ret_constexpr
     ; cpp_constructor_is_nothrow= _cpp_constructor_is_nothrow } :
      ProcAttributes.t ) =
  ()


let _weaktopologicalorder_partition_t (x : _ WeakTopologicalOrder.Partition.t) =
  match x with
  | Empty (* derived *) ->
      ()
  | Node {node= _; next= _} (* derived *) ->
      ()
  | Component {head= _; rest= _; next= _} (* derived *) ->
      ()


let _struct_t
    ({ Struct.fields= _fields
     ; statics= _statics
     ; supers= _supers
     ; objc_protocols= _objc_protocols
     ; methods= _methods
     ; exported_objc_methods= _exported_objc_methods
     ; annots= _annots
     ; class_info= _class_info
     ; dummy= _dummy
     ; source_file= _source_file } :
      Struct.t ) =
  ()


let _annot_parameter ({Annot.name= _name; value= _value} : Annot.parameter) = ()

let _procattributes_access (x : ProcAttributes.access) =
  match x with Default -> () | Public -> () | Private -> () | Protected -> ()


let _capturedvar_t
    ({ CapturedVar.pvar= _pvar
     ; typ= _typ
     ; capture_mode= _capture_mode
     ; captured_from= _captured_from
     ; context_info= _context_info } :
      CapturedVar.t ) =
  ()


let _typ_t ({Typ.desc= _desc; quals= _quals} : Typ.t) = ()

let _procattributes_block_as_arg_attributes
    ({ ProcAttributes.passed_to= _passed_to
     ; passed_as_noescape_block= _passed_as_noescape_block
     ; in_outer_block= _in_outer_block } :
      ProcAttributes.block_as_arg_attributes ) =
  ()


let _clangmethodkind_t (x : ClangMethodKind.t) =
  match x with
  | CPP_INSTANCE (* derived *) ->
      ()
  | OBJC_INSTANCE (* derived *) ->
      ()
  | CPP_CLASS (* derived *) ->
      ()
  | OBJC_CLASS (* derived *) ->
      ()
  | BLOCK (* derived *) ->
      ()
  | C_FUNCTION (* derived *) ->
      ()


let _location_t
    ({ Location.file= _file
     ; line= _line
     ; col= _col
     ; macro_file_opt= _macro_file_opt
     ; macro_line= _macro_line } :
      Location.t ) =
  ()


let _procattributes_var_data
    ({ ProcAttributes.name= _name
     ; typ= _typ
     ; modify_in_block= _modify_in_block
     ; is_constexpr= _is_constexpr
     ; is_declared_unused= _is_declared_unused
     ; is_empty_pod_reference_only= _is_empty_pod_reference_only
     ; is_structured_binding= _is_structured_binding
     ; has_cleanup_attribute= _has_cleanup_attribute
     ; tmp_id= _tmp_id } :
      ProcAttributes.var_data ) =
  ()


let _procattributes_objc_accessor_type (x : ProcAttributes.objc_accessor_type) =
  match x with Objc_getter _ -> () | Objc_setter _ -> ()


let _procname_t (x : Procname.t) =
  match x with
  | Block _ ->
      ()
  | C _ ->
      ()
  | CSharp _ (* not-applicable *) ->
      ()
  | Erlang _ (* not-applicable *) ->
      ()
  | Hack _ ->
      ()
  | Java _ ->
      ()
  | ObjC_Cpp _ ->
      ()
  | Python _ ->
      ()
  | Rust _ ->
      ()
  | Swift _ ->
      ()


let _procdesc_node_nodekind (x : Procdesc.Node.nodekind) =
  match x with
  | Start_node ->
      ()
  | Exit_node ->
      ()
  | Stmt_node _ ->
      ()
  | Join_node ->
      ()
  | Prune_node _ ->
      ()
  | Skip_node _ ->
      ()


let _struct_field
    ({ Struct.name= _name
     ; typ= _typ
     ; annot= _annot
     ; objc_property_attributes= _objc_property_attributes } :
      Struct.field ) =
  ()


let _struct_tenv_method ({Struct.name= _name; llvm_offset= _} : Struct.tenv_method) = ()

let _struct_classinfo_t (x : Struct.ClassInfo.t) =
  match x with
  | NoInfo (* derived *) ->
      ()
  | CppClassInfo
      { is_trivially_copyable= _is_trivially_copyable
      ; has_no_move_operations= _has_no_move_operations } ->
      ()
  | JavaClassInfo {kind= _kind; loc= _loc} ->
      ()
  | HackClassInfo _ ->
      ()


let _annot_value (x : Annot.value) =
  match x with
  | Str _ ->
      ()
  | Bool _ ->
      ()
  | Enum {class_typ= _class_typ; value= _value} ->
      ()
  | Array _ ->
      ()
  | Class _ ->
      ()
  | Annot _ ->
      ()


let _capturedvar_capture_mode (x : CapturedVar.capture_mode) =
  match x with ByReference -> () | ByValue -> ()


let _capturedvar_captured_info
    ({CapturedVar.loc= _loc; is_formal= _is_formal} : CapturedVar.captured_info) =
  ()


let _capturedvar_context_info
    ({ CapturedVar.is_checked_for_null= _is_checked_for_null
     ; is_internal_pointer_of= _is_internal_pointer_of } :
      CapturedVar.context_info ) =
  ()


let _typ_desc (x : Typ.desc) =
  match x with
  | Tint _ ->
      ()
  | Tfloat _ ->
      ()
  | Tvoid ->
      ()
  | Tfun _ ->
      ()
  | Tptr _ ->
      ()
  | Tstruct _ ->
      ()
  | TVar _ (* not-applicable *) ->
      ()
  | Tarray {elt= _elt; length= _length; stride= _stride} ->
      ()


let _typ_name (x : Typ.name) =
  match x with
  | CStruct _ ->
      ()
  | CUnion _ ->
      ()
  | CppClass {name= _name; template_spec_info= _template_spec_info; is_union= _is_union} ->
      ()
  | CSharpClass _ (* not-applicable *) ->
      ()
  | ErlangType _ (* not-applicable *) ->
      ()
  | HackClass _ ->
      ()
  | JavaClass _ ->
      ()
  | ObjcClass _ ->
      ()
  | ObjcProtocol _ ->
      ()
  | PythonClass _ ->
      ()
  | SwiftClass _ ->
      ()
  | ObjcBlock _ (* not-applicable *) ->
      ()
  | CFunction _ (* not-applicable *) ->
      ()
  | SwiftClosure _ (* not-applicable *) ->
      ()


let _procname_objc_cpp_t
    ({ Procname.ObjC_Cpp.class_name= _class_name
     ; kind= _kind
     ; method_name= _method_name
     ; parameters= _parameters
     ; template_args= _template_args } :
      Procname.ObjC_Cpp.t ) =
  ()


let _pythonprocname_t (x : PythonProcname.t) =
  match x with
  | Builtin _ (* not-applicable *) ->
      ()
  | Regular {module_name= _; function_name= _} (* not-applicable *) ->
      ()


let _swiftprocname_t (x : SwiftProcname.t) =
  match x with
  | ClassMethod {class_name= _class_name; method_name= _} ->
      ()
  | Function {function_name= _} ->
      ()
  | Builtin _ ->
      ()


let _procdesc_node_stmt_nodekind (x : Procdesc.Node.stmt_nodekind) =
  match x with
  | AssertionFailure ->
      ()
  | AtomicCompareExchangeBranch ->
      ()
  | AtomicExpr ->
      ()
  | BetweenJoinAndExit ->
      ()
  | BinaryConditionalStmtInit ->
      ()
  | BinaryOperatorStmt _ ->
      ()
  | Call _ ->
      ()
  | CallObjCNew ->
      ()
  | CaseStmt ->
      ()
  | ClassCastException ->
      ()
  | CompoundStmt ->
      ()
  | ConditionalStmtBranch ->
      ()
  | ConstructorInit ->
      ()
  | CXXDynamicCast ->
      ()
  | CXXNewExpr ->
      ()
  | CXXStdInitializerListExpr ->
      ()
  | CXXTemporaryMarkerSet ->
      ()
  | CXXTry ->
      ()
  | CXXTypeidExpr ->
      ()
  | DeclStmt ->
      ()
  | DefineBody ->
      ()
  | Destruction _ ->
      ()
  | Erlang ->
      ()
  | ExceptionHandler ->
      ()
  | ExceptionsSink ->
      ()
  | ExprWithCleanups ->
      ()
  | FinallyBranch ->
      ()
  | GCCAsmStmt ->
      ()
  | GenericSelectionExpr ->
      ()
  | IfStmtBranch ->
      ()
  | InitializeDynamicArrayLength ->
      ()
  | InitListExp ->
      ()
  | LoopBody ->
      ()
  | LoopIterIncr ->
      ()
  | LoopIterInit ->
      ()
  | MessageCall _ ->
      ()
  | MethodBody ->
      ()
  | MonitorEnter ->
      ()
  | MonitorExit ->
      ()
  | ObjCCPPThrow ->
      ()
  | ObjCIndirectCopyRestoreExpr ->
      ()
  | OutOfBound ->
      ()
  | ReturnStmt ->
      ()
  | Scope _ ->
      ()
  | Skip ->
      ()
  | SwitchStmt ->
      ()
  | ThisNotNull ->
      ()
  | Throw ->
      ()
  | ThrowNPE ->
      ()
  | UnaryOperator ->
      ()


let _sil_if_kind (x : Sil.if_kind) =
  match x with
  | Ik_bexp ->
      ()
  | Ik_compexch ->
      ()
  | Ik_dowhile ->
      ()
  | Ik_for ->
      ()
  | Ik_if ->
      ()
  | Ik_land_lor ->
      ()
  | Ik_while ->
      ()
  | Ik_switch ->
      ()
  | Ik_switch_exhaustive_fallback ->
      ()


let _procdesc_node_prune_node_kind (x : Procdesc.Node.prune_node_kind) =
  match x with
  | PruneNodeKind_ExceptionHandler (* not-applicable *) ->
      ()
  | PruneNodeKind_FalseBranch (* derived *) ->
      ()
  | PruneNodeKind_InBound (* not-applicable *) ->
      ()
  | PruneNodeKind_IsInstance (* not-applicable *) ->
      ()
  | PruneNodeKind_MethodBody (* derived *) ->
      ()
  | PruneNodeKind_NotNull (* not-applicable *) ->
      ()
  | PruneNodeKind_TrueBranch (* derived *) ->
      ()


let _struct_objc_property_attribute (x : Struct.objc_property_attribute) =
  match x with Copy -> () | Strong -> () | Weak -> ()


let _struct_hack_class_kind (x : Struct.hack_class_kind) =
  match x with
  | Class (* not-applicable *) ->
      ()
  | AbstractClass (* not-applicable *) ->
      ()
  | Interface (* not-applicable *) ->
      ()
  | Trait ->
      ()
  | Alias (* not-applicable *) ->
      ()


let _typ_ikind (x : Typ.ikind) =
  match x with
  | IChar ->
      ()
  | ISChar ->
      ()
  | IUChar ->
      ()
  | IBool ->
      ()
  | IInt ->
      ()
  | IUInt ->
      ()
  | IShort ->
      ()
  | IUShort ->
      ()
  | ILong ->
      ()
  | IULong ->
      ()
  | ILongLong ->
      ()
  | IULongLong ->
      ()
  | I128 ->
      ()
  | IU128 ->
      ()


let _typ_fkind (x : Typ.fkind) = match x with FFloat -> () | FDouble -> () | FLongDouble -> ()

let _typ_function_prototype
    ({Typ.params_type= _params_type; return_type= _return_type} : Typ.function_prototype) =
  ()


let _typ_ptr_kind (x : Typ.ptr_kind) =
  match x with
  | Pk_pointer ->
      ()
  | Pk_lvalue_reference ->
      ()
  | Pk_rvalue_reference ->
      ()
  | Pk_objc_weak ->
      ()
  | Pk_objc_unsafe_unretained ->
      ()
  | Pk_objc_autoreleasing ->
      ()
  | Pk_objc_nullable_block ->
      ()
  | Pk_objc_nonnull_block ->
      ()


let _erlangtypename_t (x : ErlangTypeName.t) =
  match x with
  | Any (* not-applicable *) ->
      ()
  | Atom (* not-applicable *) ->
      ()
  | Integer (* not-applicable *) ->
      ()
  | Cons (* not-applicable *) ->
      ()
  | Nil (* not-applicable *) ->
      ()
  | Tuple _ (* not-applicable *) ->
      ()
  | Map (* not-applicable *) ->
      ()
  | GenServerPid {module_name= _} (* not-applicable *) ->
      ()
  | ModuleInfo (* not-applicable *) ->
      ()


let _pythonclassname_t (x : PythonClassName.t) =
  match x with
  | Builtin _ ->
      ()
  | Globals _ (* not-applicable *) ->
      ()
  | Closure _ (* not-applicable *) ->
      ()
  | BuiltinClosure _ (* not-applicable *) ->
      ()
  | ClassCompanion {module_name= _; class_name= _} (* not-applicable *) ->
      ()
  | ClassInstance {module_name= _; class_name= _} (* not-applicable *) ->
      ()
  | ModuleAttribute {module_name= _; attr_name= _} (* not-applicable *) ->
      ()
  | Filename _ (* not-applicable *) ->
      ()
  | Package _ (* not-applicable *) ->
      ()
  | Wildcard (* not-applicable *) ->
      ()


let _typ_objc_block_sig
    ({Typ.class_name= _class_name; name= _name; mangled= _mangled} : Typ.objc_block_sig) =
  ()


let _typ_c_function_sig
    ({Typ.c_name= _c_name; c_mangled= _c_mangled; c_template_args= _c_template_args} :
      Typ.c_function_sig ) =
  ()


let _procname_csharp_kind (x : Procname.CSharp.kind) =
  match x with Non_Static (* not-applicable *) -> () | Static (* not-applicable *) -> ()


let _procname_java_kind (x : Procname.Java.kind) = match x with Non_Static -> () | Static -> ()

let _procname_objc_cpp_kind (x : Procname.ObjC_Cpp.kind) =
  match x with
  | CPPMethod _ ->
      ()
  | CPPConstructor _ ->
      ()
  | CPPDestructor _ ->
      ()
  | ObjCClassMethod ->
      ()
  | ObjCInstanceMethod ->
      ()


let _typ_template_spec_info (x : Typ.template_spec_info) =
  match x with NoTemplate -> () | Template {mangled= _mangled; args= _args} -> ()


let _pythonprocname_builtin (x : PythonProcname.builtin) =
  match x with
  | AsyncGenValueWrapperNew (* not-applicable *) ->
      ()
  | AttributesOfMatchClass (* not-applicable *) ->
      ()
  | BinaryAdd (* not-applicable *) ->
      ()
  | BinaryAnd (* not-applicable *) ->
      ()
  | BinaryFloorDivide (* not-applicable *) ->
      ()
  | BinaryLshift (* not-applicable *) ->
      ()
  | BinaryMatrixMultiply (* not-applicable *) ->
      ()
  | BinaryModulo (* not-applicable *) ->
      ()
  | BinaryMultiply (* not-applicable *) ->
      ()
  | BinaryOr (* not-applicable *) ->
      ()
  | BinaryPower (* not-applicable *) ->
      ()
  | BinaryRshift (* not-applicable *) ->
      ()
  | BinarySlice (* not-applicable *) ->
      ()
  | BinarySubstract (* not-applicable *) ->
      ()
  | BinaryTrueDivide (* not-applicable *) ->
      ()
  | BinaryXor (* not-applicable *) ->
      ()
  | BoolFalse (* not-applicable *) ->
      ()
  | BoolOfMatchClass (* not-applicable *) ->
      ()
  | Bool (* not-applicable *) ->
      ()
  | BoolTrue (* not-applicable *) ->
      ()
  | BuildClass (* not-applicable *) ->
      ()
  | BuildFrozenSet (* not-applicable *) ->
      ()
  | BuildList (* not-applicable *) ->
      ()
  | BuildMap (* not-applicable *) ->
      ()
  | BuildSet (* not-applicable *) ->
      ()
  | BuildSlice (* not-applicable *) ->
      ()
  | BuildString (* not-applicable *) ->
      ()
  | BuildTuple (* not-applicable *) ->
      ()
  | BuildUnpackList (* not-applicable *) ->
      ()
  | BuildUnpackMap (* not-applicable *) ->
      ()
  | BuildUnpackSet (* not-applicable *) ->
      ()
  | BuildUnpackTuple (* not-applicable *) ->
      ()
  | Call (* not-applicable *) ->
      ()
  | CallFunctionEx (* not-applicable *) ->
      ()
  | CallMethod (* not-applicable *) ->
      ()
  | CompareBad (* not-applicable *) ->
      ()
  | CompareEq (* not-applicable *) ->
      ()
  | CompareException (* not-applicable *) ->
      ()
  | CompareGe (* not-applicable *) ->
      ()
  | CompareGt (* not-applicable *) ->
      ()
  | CompareIn (* not-applicable *) ->
      ()
  | CompareIs (* not-applicable *) ->
      ()
  | CompareIsNot (* not-applicable *) ->
      ()
  | CompareLe (* not-applicable *) ->
      ()
  | CompareLt (* not-applicable *) ->
      ()
  | CompareNeq (* not-applicable *) ->
      ()
  | CompareNotIn (* not-applicable *) ->
      ()
  | CopyFreeVars (* not-applicable *) ->
      ()
  | DeleteAttr (* not-applicable *) ->
      ()
  | DeleteDeref (* not-applicable *) ->
      ()
  | DeleteFast (* not-applicable *) ->
      ()
  | DeleteGlobal (* not-applicable *) ->
      ()
  | DeleteName (* not-applicable *) ->
      ()
  | DeleteSubscr (* not-applicable *) ->
      ()
  | DictMerge (* not-applicable *) ->
      ()
  | DictSetItem (* not-applicable *) ->
      ()
  | DictUpdate (* not-applicable *) ->
      ()
  | Format (* not-applicable *) ->
      ()
  | FormatFnAscii (* not-applicable *) ->
      ()
  | FormatFnRepr (* not-applicable *) ->
      ()
  | FormatFnStr (* not-applicable *) ->
      ()
  | GenStartAsyncGenerator (* not-applicable *) ->
      ()
  | GenStartCoroutine (* not-applicable *) ->
      ()
  | GenStartGenerator (* not-applicable *) ->
      ()
  | GetAiter (* not-applicable *) ->
      ()
  | GetAttr (* not-applicable *) ->
      ()
  | GetAwaitable (* not-applicable *) ->
      ()
  | GetIter (* not-applicable *) ->
      ()
  | GetLen (* not-applicable *) ->
      ()
  | GetPreviousException (* not-applicable *) ->
      ()
  | GetYieldFromIter (* not-applicable *) ->
      ()
  | HasNextIter (* not-applicable *) ->
      ()
  | ImportFrom (* not-applicable *) ->
      ()
  | ImportName (* not-applicable *) ->
      ()
  | ImportStar (* not-applicable *) ->
      ()
  | InplaceAdd (* not-applicable *) ->
      ()
  | InplaceAnd (* not-applicable *) ->
      ()
  | InplaceFloorDivide (* not-applicable *) ->
      ()
  | InplaceLshift (* not-applicable *) ->
      ()
  | InplaceMatrixMultiply (* not-applicable *) ->
      ()
  | InplaceModulo (* not-applicable *) ->
      ()
  | InplaceMultiply (* not-applicable *) ->
      ()
  | InplaceOr (* not-applicable *) ->
      ()
  | InplacePower (* not-applicable *) ->
      ()
  | InplaceRshift (* not-applicable *) ->
      ()
  | InplaceSubstract (* not-applicable *) ->
      ()
  | InplaceTrueDivide (* not-applicable *) ->
      ()
  | InplaceXor (* not-applicable *) ->
      ()
  | InvalidUnicode (* not-applicable *) ->
      ()
  | IterData (* not-applicable *) ->
      ()
  | ListAppend (* not-applicable *) ->
      ()
  | ListExtend (* not-applicable *) ->
      ()
  | ListToTuple (* not-applicable *) ->
      ()
  | LoadAssertionError (* not-applicable *) ->
      ()
  | LoadClassDeref (* not-applicable *) ->
      ()
  | LoadClosure (* not-applicable *) ->
      ()
  | LoadDeref (* not-applicable *) ->
      ()
  | LoadFast (* not-applicable *) ->
      ()
  | LoadFastAndClear (* not-applicable *) ->
      ()
  | LoadFastCheck (* not-applicable *) ->
      ()
  | LoadFromDictOrDeref (* not-applicable *) ->
      ()
  | LoadGlobal (* not-applicable *) ->
      ()
  | LoadName (* not-applicable *) ->
      ()
  | LoadLocals (* not-applicable *) ->
      ()
  | LoadSuperAttr (* not-applicable *) ->
      ()
  | MakeBytes (* not-applicable *) ->
      ()
  | MakeComplex (* not-applicable *) ->
      ()
  | MakeCell (* not-applicable *) ->
      ()
  | MakeFloat (* not-applicable *) ->
      ()
  | MakeFunction (* not-applicable *) ->
      ()
  | MakeInt (* not-applicable *) ->
      ()
  | MakeNone (* not-applicable *) ->
      ()
  | MakeString (* not-applicable *) ->
      ()
  | MatchClass (* not-applicable *) ->
      ()
  | MatchSequence (* not-applicable *) ->
      ()
  | NextIter (* not-applicable *) ->
      ()
  | NullifyLocals (* not-applicable *) ->
      ()
  | PrepReraiseStar (* not-applicable *) ->
      ()
  | SetAdd (* not-applicable *) ->
      ()
  | SetAttr (* not-applicable *) ->
      ()
  | SetUpdate (* not-applicable *) ->
      ()
  | SetupAnnotations (* not-applicable *) ->
      ()
  | StoreDeref (* not-applicable *) ->
      ()
  | StoreFast (* not-applicable *) ->
      ()
  | StoreGlobal (* not-applicable *) ->
      ()
  | StoreName (* not-applicable *) ->
      ()
  | StoreSlice (* not-applicable *) ->
      ()
  | StoreSubscript (* not-applicable *) ->
      ()
  | Subscript (* not-applicable *) ->
      ()
  | SetFunctionTypeParams (* not-applicable *) ->
      ()
  | TypevarWithBound (* not-applicable *) ->
      ()
  | TypevarWithConstraints (* not-applicable *) ->
      ()
  | UnaryInvert (* not-applicable *) ->
      ()
  | UnaryNegative (* not-applicable *) ->
      ()
  | UnaryNot (* not-applicable *) ->
      ()
  | UnaryPos (* not-applicable *) ->
      ()
  | UnaryPositive (* not-applicable *) ->
      ()
  | UnpackEx (* not-applicable *) ->
      ()
  | Yield (* not-applicable *) ->
      ()
  | YieldFrom (* not-applicable *) ->
      ()


let _swiftprocname_builtin (x : SwiftProcname.builtin) =
  match x with
  | DerivedEnumEquals (* not-applicable *) ->
      ()
  | DynamicCall (* not-applicable *) ->
      ()
  | InitTuple (* not-applicable *) ->
      ()
  | Memcpy (* not-applicable *) ->
      ()
  | NonDet (* not-applicable *) ->
      ()
  | ObjcMsgSend (* not-applicable *) ->
      ()
  | ObjcMsgSendSuper2 (* not-applicable *) ->
      ()
  | ObjcAllocFromSwift (* not-applicable *) ->
      ()
  | OptionalInitNone (* not-applicable *) ->
      ()
  | OptionalInitSome (* not-applicable *) ->
      ()
  | OptionalInitSg (* not-applicable *) ->
      ()
  | OptionalInitTuple (* not-applicable *) ->
      ()
  | OptionalUnsafelyUnwrapped (* not-applicable *) ->
      ()
  | OptionalForceUnwrapTrap (* not-applicable *) ->
      ()
  | SwiftAlloc (* not-applicable *) ->
      ()
  | SwiftGetDynamicType (* not-applicable *) ->
      ()
  | MetadataEquals (* not-applicable *) ->
      ()


let _sil_instr (x : Sil.instr) =
  match x with
  | Load {id= _id; e= _e; typ= _typ; loc= _loc} ->
      ()
  | Store {e1= _e1; typ= _typ; e2= _e2; loc= _loc} ->
      ()
  | Prune _ ->
      ()
  | Call _ ->
      ()
  | Metadata _ ->
      ()


let _procdesc_node_destruction_kind (x : Procdesc.Node.destruction_kind) =
  match x with
  | DestrBreakStmt ->
      ()
  | DestrContinueStmt ->
      ()
  | DestrFields ->
      ()
  | DestrGotoStmt ->
      ()
  | DestrReturnStmt ->
      ()
  | DestrScope ->
      ()
  | DestrTemporariesCleanup ->
      ()
  | DestrVirtualBase ->
      ()


let _fieldname_captured_data
    ({Fieldname.capture_mode= _; is_function_pointer= _} : Fieldname.captured_data) =
  ()


let _struct_java_class_kind (x : Struct.java_class_kind) =
  match x with Interface -> () | AbstractClass -> () | NormalClass -> ()


let _pythonclassname_builtin_type (x : PythonClassName.builtin_type) =
  match x with
  | PyBool (* not-applicable *) ->
      ()
  | PyDict (* not-applicable *) ->
      ()
  | PyInt (* not-applicable *) ->
      ()
  | PyNone (* not-applicable *) ->
      ()
  | PyObject ->
      ()
  | PyString (* not-applicable *) ->
      ()
  | PyTuple (* not-applicable *) ->
      ()


let _pythonclassname_builtin_closure (x : PythonClassName.builtin_closure) =
  match x with
  | AwaitAsyncDecorator (* not-applicable *) ->
      ()
  | DictFun (* not-applicable *) ->
      ()
  | IntFun (* not-applicable *) ->
      ()
  | StrFun (* not-applicable *) ->
      ()
  | TypeFun (* not-applicable *) ->
      ()


let _exp_t (x : Exp.t) =
  match x with
  | Var _ ->
      ()
  | UnOp _ ->
      ()
  | BinOp _ ->
      ()
  | Exn _ ->
      ()
  | Closure _ ->
      ()
  | Const _ ->
      ()
  | Cast _ ->
      ()
  | Lvar _ ->
      ()
  | Lfield _ ->
      ()
  | Lindex _ ->
      ()
  | Sizeof _ ->
      ()


let _callflags_t
    ({ CallFlags.cf_assign_last_arg= _cf_assign_last_arg
     ; cf_injected_destructor= _cf_injected_destructor
     ; cf_interface= _cf_interface
     ; cf_is_objc_block= _cf_is_objc_block
     ; cf_is_objc_getter_setter= _cf_is_objc_getter_setter
     ; cf_virtual= _cf_virtual
     ; cf_return_null_checked= _cf_return_null_checked
     ; cf_optional_value_caught= _cf_optional_value_caught
     ; cf_caller_ret_annots= _cf_caller_ret_annots } :
      CallFlags.t ) =
  ()


let _sil_instr_metadata (x : Sil.instr_metadata) =
  match x with
  | Abstract _ ->
      ()
  | CatchEntry {try_id= _try_id; loc= _loc} ->
      ()
  | ExitScope _ ->
      ()
  | Nullify _ ->
      ()
  | LoopBackEdge {header_id= _header_id} ->
      ()
  | LoopEntry {header_id= _header_id} ->
      ()
  | LoopExit {header_id= _header_id} ->
      ()
  | Skip ->
      ()
  | TryEntry {try_id= _try_id; loc= _loc} ->
      ()
  | TryExit {try_id= _try_id; loc= _loc} ->
      ()
  | UnevaluatedMention {pvars= _pvars; loc= _loc} ->
      ()
  | VariableLifetimeBegins
      {pvar= _pvar; typ= _typ; loc= _loc; is_cpp_structured_binding= _is_cpp_structured_binding} ->
      ()


let _typ_template_arg (x : Typ.template_arg) =
  match x with
  | TType _ ->
      ()
  | TInt _ ->
      ()
  | TNull ->
      ()
  | TNullPtr ->
      ()
  | TOpaque ->
      ()
  | TStructuralValue {typ= _typ; value= _value} ->
      ()


let _unop_t (x : Unop.t) = match x with Neg -> () | BNot -> () | LNot -> ()

let _binop_t (x : Binop.t) =
  match x with
  | PlusA _ ->
      ()
  | PlusPI ->
      ()
  | MinusA _ ->
      ()
  | MinusPI ->
      ()
  | MinusPP ->
      ()
  | Mult _ ->
      ()
  | DivI ->
      ()
  | DivF ->
      ()
  | Mod ->
      ()
  | Shiftlt ->
      ()
  | Shiftrt ->
      ()
  | Lt ->
      ()
  | Gt ->
      ()
  | Le ->
      ()
  | Ge ->
      ()
  | Eq ->
      ()
  | Ne ->
      ()
  | BAnd ->
      ()
  | BXor ->
      ()
  | BOr ->
      ()
  | LAnd ->
      ()
  | LOr ->
      ()


let _exp_closure ({Exp.name= _name; captured_vars= _captured_vars} : Exp.closure) = ()

let _const_t (x : Const.t) =
  match x with Cint _ -> () | Cfun _ -> () | Cstr _ -> () | Cfloat _ -> () | Cclass _ -> ()


let _exp_lfield_obj_data ({Exp.exp= _exp; is_implicit= _} : Exp.lfield_obj_data) = ()

let _exp_sizeof_data
    ({ Exp.typ= _typ
     ; nbytes= _nbytes
     ; dynamic_length= _dynamic_length
     ; subtype= _subtype
     ; nullable= _nullable } :
      Exp.sizeof_data ) =
  ()


let _var_t (x : Var.t) = match x with LogicalVar _ -> () | ProgramVar _ -> ()
