(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

type builtin =
  | AsyncGenValueWrapperNew [@pb 0]
  | AttributesOfMatchClass [@pb 1]
  | BinaryAdd [@pb 2]
  | BinaryAnd [@pb 3]
  | BinaryFloorDivide [@pb 4]
  | BinaryLshift [@pb 5]
  | BinaryMatrixMultiply [@pb 6]
  | BinaryModulo [@pb 7]
  | BinaryMultiply [@pb 8]
  | BinaryOr [@pb 9]
  | BinaryPower [@pb 10]
  | BinaryRshift [@pb 11]
  | BinarySlice [@pb 12]
  | BinarySubstract [@pb 13]
  | BinaryTrueDivide [@pb 14]
  | BinaryXor [@pb 15]
  | BoolFalse [@pb 16]
  | BoolOfMatchClass [@pb 17]
  | Bool [@pb 18]
  | BoolTrue [@pb 19]
  | BuildClass [@pb 20]
  | BuildFrozenSet [@pb 21]
  | BuildList [@pb 22]
  | BuildMap [@pb 23]
  | BuildSet [@pb 24]
  | BuildSlice [@pb 25]
  | BuildString [@pb 26]
  | BuildTuple [@pb 27]
  | BuildUnpackList [@pb 28]
  | BuildUnpackMap [@pb 29]
  | BuildUnpackSet [@pb 30]
  | BuildUnpackTuple [@pb 31]
  | Call [@pb 32]
  | CallFunctionEx [@pb 33]
  | CallMethod [@pb 34]
  | CompareBad [@pb 35]
  | CompareEq [@pb 36]
  | CompareException [@pb 37]
  | CompareGe [@pb 38]
  | CompareGt [@pb 39]
  | CompareIn [@pb 40]
  | CompareIs [@pb 41]
  | CompareIsNot [@pb 42]
  | CompareLe [@pb 43]
  | CompareLt [@pb 44]
  | CompareNeq [@pb 45]
  | CompareNotIn [@pb 46]
  | CopyFreeVars [@pb 47]
  | DeleteAttr [@pb 48]
  | DeleteDeref [@pb 49]
  | DeleteFast [@pb 50]
  | DeleteGlobal [@pb 51]
  | DeleteName [@pb 52]
  | DeleteSubscr [@pb 53]
  | DictMerge [@pb 54]
  | DictSetItem [@pb 55]
  | DictUpdate [@pb 56]
  | Format [@pb 57]
  | FormatFnAscii [@pb 58]
  | FormatFnRepr [@pb 59]
  | FormatFnStr [@pb 60]
  | GenStartAsyncGenerator [@pb 61]
  | GenStartCoroutine [@pb 62]
  | GenStartGenerator [@pb 63]
  | GetAiter [@pb 64]
  | GetAttr [@pb 65]
  | GetAwaitable [@pb 66]
  | GetIter [@pb 67]
  | GetLen [@pb 68]
  | GetPreviousException [@pb 69]
  | GetYieldFromIter [@pb 70]
  | HasNextIter [@pb 71]
  | ImportFrom [@pb 72]
  | ImportName [@pb 73]
  | ImportStar [@pb 74]
  | InplaceAdd [@pb 75]
  | InplaceAnd [@pb 76]
  | InplaceFloorDivide [@pb 77]
  | InplaceLshift [@pb 78]
  | InplaceMatrixMultiply [@pb 79]
  | InplaceModulo [@pb 80]
  | InplaceMultiply [@pb 81]
  | InplaceOr [@pb 82]
  | InplacePower [@pb 83]
  | InplaceRshift [@pb 84]
  | InplaceSubstract [@pb 85]
  | InplaceTrueDivide [@pb 86]
  | InplaceXor [@pb 87]
  | InvalidUnicode [@pb 88]
  | IterData [@pb 89]
  | ListAppend [@pb 90]
  | ListExtend [@pb 91]
  | ListToTuple [@pb 92]
  | LoadAssertionError [@pb 93]
  | LoadClassDeref [@pb 94]
  | LoadClosure [@pb 95]
  | LoadDeref [@pb 96]
  | LoadFast [@pb 97]
  | LoadFastAndClear [@pb 98]
  | LoadFastCheck [@pb 99]
  | LoadFromDictOrDeref [@pb 100]
  | LoadGlobal [@pb 101]
  | LoadName [@pb 102]
  | LoadLocals [@pb 103]
  | LoadSuperAttr [@pb 104]
  | MakeBytes [@pb 105]
  | MakeComplex [@pb 106]
  | MakeCell [@pb 107]
  | MakeFloat [@pb 108]
  | MakeFunction [@pb 109]
  | MakeInt [@pb 110]
  | MakeNone [@pb 111]
  | MakeString [@pb 112]
  | MatchClass [@pb 113]
  | MatchSequence [@pb 114]
  | NextIter [@pb 115]
  | NullifyLocals [@pb 116]
  | PrepReraiseStar [@pb 117]
  | SetAdd [@pb 118]
  | SetAttr [@pb 119]
  | SetUpdate [@pb 120]
  | SetupAnnotations [@pb 121]
  | StoreDeref [@pb 122]
  | StoreFast [@pb 123]
  | StoreGlobal [@pb 124]
  | StoreName [@pb 125]
  | StoreSlice [@pb 126]
  | StoreSubscript [@pb 127]
  | Subscript [@pb 128]
  | SetFunctionTypeParams [@pb 129]
  | TypevarWithBound [@pb 130]
  | TypevarWithConstraints [@pb 131]
  | UnaryInvert [@pb 132]
  | UnaryNegative [@pb 133]
  | UnaryNot [@pb 134]
  | UnaryPos [@pb 135]
  | UnaryPositive [@pb 136]
  | UnpackEx [@pb 137]
  | Yield [@pb 138]
  | YieldFrom [@pb 139]
[@@deriving compare, equal, yojson_of, sexp, hash, normalize, enumerate, capture]

let show_builtin = function
  | AsyncGenValueWrapperNew ->
      "py_async_gen_value_wrapper_new"
  | AttributesOfMatchClass ->
      "py_attributes_of_match_class"
  | BinaryAdd ->
      "py_binary_add"
  | BinaryAnd ->
      "py_binary_and"
  | BinaryFloorDivide ->
      "py_binary_floor_divide"
  | BinaryLshift ->
      "py_binary_lshift"
  | BinaryMatrixMultiply ->
      "py_binary_matrix_multiply"
  | BinaryModulo ->
      "py_binary_modulo"
  | BinaryMultiply ->
      "py_binary_multiply"
  | BinaryOr ->
      "py_binary_or"
  | BinaryPower ->
      "py_binary_power"
  | BinaryRshift ->
      "py_binary_rshift"
  | BinarySlice ->
      "py_binary_slice"
  | BinarySubstract ->
      "py_binary_substract"
  | BinaryTrueDivide ->
      "py_binary_true_divide"
  | BinaryXor ->
      "py_binary_xor"
  | BoolFalse ->
      "py_bool_false"
  | BoolOfMatchClass ->
      "py_bool_of_match_class"
  | Bool ->
      "py_bool"
  | BoolTrue ->
      "py_bool_true"
  | BuildClass ->
      "py_build_class"
  | BuildFrozenSet ->
      "py_build_frozen_set"
  | BuildList ->
      "py_build_list"
  | BuildMap ->
      "py_build_map"
  | BuildSet ->
      "py_build_set"
  | BuildSlice ->
      "py_build_slice"
  | BuildString ->
      "py_build_string"
  | BuildTuple ->
      "py_build_tuple"
  | BuildUnpackList ->
      "py_build_unpack_list"
  | BuildUnpackMap ->
      "py_build_unpack_map"
  | BuildUnpackSet ->
      "py_build_unpack_set"
  | BuildUnpackTuple ->
      "py_build_unpack_tuple"
  | Call ->
      "py_call"
  | CallFunctionEx ->
      "py_call_function_ex"
  | CallMethod ->
      "py_call_method"
  | CompareBad ->
      "py_compare_bad"
  | CompareEq ->
      "py_compare_eq"
  | CompareException ->
      "py_compare_exception"
  | CompareGe ->
      "py_compare_ge"
  | CompareGt ->
      "py_compare_gt"
  | CompareIn ->
      "py_compare_in"
  | CompareIs ->
      "py_compare_is"
  | CompareIsNot ->
      "py_compare_is_not"
  | CompareLe ->
      "py_compare_le"
  | CompareLt ->
      "py_compare_lt"
  | CompareNeq ->
      "py_compare_neq"
  | CompareNotIn ->
      "py_compare_not_in"
  | CopyFreeVars ->
      "py_copy_free_vars"
  | DeleteAttr ->
      "py_delete_attr"
  | DeleteDeref ->
      "py_delete_deref"
  | DeleteFast ->
      "py_delete_fast"
  | DeleteGlobal ->
      "py_delete_global"
  | DeleteName ->
      "py_delete_name"
  | DeleteSubscr ->
      "py_delete_subscr"
  | DictMerge ->
      "py_dict_merge"
  | DictSetItem ->
      "py_dict_set_item"
  | DictUpdate ->
      "py_dict_update"
  | Format ->
      "py_format"
  | FormatFnAscii ->
      "py_format_fn_ascii"
  | FormatFnRepr ->
      "py_format_fn_repr"
  | FormatFnStr ->
      "py_format_fn_str"
  | GenStartAsyncGenerator ->
      "py_gen_start_async_generator"
  | GenStartCoroutine ->
      "py_gen_start_coroutine"
  | GenStartGenerator ->
      "py_gen_start_generator"
  | GetAiter ->
      "py_get_aiter"
  | GetAttr ->
      "py_get_attr"
  | GetAwaitable ->
      "py_get_awaitable"
  | GetIter ->
      "py_get_iter"
  | GetLen ->
      "py_get_len"
  | GetPreviousException ->
      "py_get_previous_exception"
  | GetYieldFromIter ->
      "py_get_yield_from_iter"
  | HasNextIter ->
      "py_has_next_iter"
  | ImportFrom ->
      "py_import_from"
  | ImportName ->
      "py_import_name"
  | ImportStar ->
      "py_import_star"
  | InplaceAdd ->
      "py_inplace_add"
  | InplaceAnd ->
      "py_inplace_and"
  | InplaceFloorDivide ->
      "py_inplace_floor_divide"
  | InplaceLshift ->
      "py_inplace_lshift"
  | InplaceMatrixMultiply ->
      "py_inplace_matrix_multiply"
  | InplaceModulo ->
      "py_inplace_modulo"
  | InplaceMultiply ->
      "py_inplace_multiply"
  | InplaceOr ->
      "py_inplace_or"
  | InplacePower ->
      "py_inplace_power"
  | InplaceRshift ->
      "py_inplace_rshift"
  | InplaceSubstract ->
      "py_inplace_substract"
  | InplaceTrueDivide ->
      "py_inplace_true_divide"
  | InplaceXor ->
      "py_inplace_xor"
  | InvalidUnicode ->
      "py_invalid_unicode"
  | IterData ->
      "py_iter_data"
  | ListAppend ->
      "py_list_append"
  | ListExtend ->
      "py_list_extend"
  | ListToTuple ->
      "py_list_to_tuple"
  | LoadAssertionError ->
      "py_load_assertion_error"
  | LoadClassDeref ->
      "py_load_class_deref"
  | LoadClosure ->
      "py_load_closure"
  | LoadDeref ->
      "py_load_deref"
  | LoadFast ->
      "py_load_fast"
  | LoadFastAndClear ->
      "py_load_fast_and_clear"
  | LoadFastCheck ->
      "py_load_fast_check"
  | LoadFromDictOrDeref ->
      "py_load_from_dict_or_deref"
  | LoadGlobal ->
      "py_load_global"
  | LoadName ->
      "py_load_name"
  | LoadLocals ->
      "py_load_locals"
  | LoadSuperAttr ->
      "py_load_super_attr"
  | MakeBytes ->
      "py_make_bytes"
  | MakeComplex ->
      "py_make_complex"
  | MakeCell ->
      "py_make_cell"
  | MakeFloat ->
      "py_make_float"
  | MakeFunction ->
      "py_make_function"
  | MakeInt ->
      "py_make_int"
  | MakeNone ->
      "py_make_none"
  | MakeString ->
      "py_make_string"
  | MatchClass ->
      "py_match_class"
  | MatchSequence ->
      "py_match_sequence"
  | NextIter ->
      "py_next_iter"
  | NullifyLocals ->
      "py_nullify_locals"
  | PrepReraiseStar ->
      "py_prep_reraise_star"
  | SetAdd ->
      "py_set_add"
  | SetAttr ->
      "py_set_attr"
  | SetUpdate ->
      "py_set_update"
  | SetupAnnotations ->
      "py_setup_annotations"
  | StoreDeref ->
      "py_store_deref"
  | StoreFast ->
      "py_store_fast"
  | StoreGlobal ->
      "py_store_global"
  | StoreName ->
      "py_store_name"
  | StoreSlice ->
      "py_store_slice"
  | StoreSubscript ->
      "py_store_subscript"
  | Subscript ->
      "py_subscript"
  | SetFunctionTypeParams ->
      "py_set_function_type_params"
  | TypevarWithBound ->
      "py_typevar_with_bound"
  | TypevarWithConstraints ->
      "py_typevar_with_constraints"
  | UnaryInvert ->
      "py_unary_invert"
  | UnaryNegative ->
      "py_unary_negative"
  | UnaryNot ->
      "py_unary_not"
  | UnaryPos ->
      "py_unary_pos"
  | UnaryPositive ->
      "py_unary_positive"
  | UnpackEx ->
      "py_unpack_ex"
  | Yield ->
      "py_yield"
  | YieldFrom ->
      "py_yield_from"


let builtin_from_string =
  let tbl = IString.Hash.create 100 in
  List.iter all_of_builtin ~f:(fun builtin -> IString.Hash.add tbl (show_builtin builtin) builtin) ;
  fun str -> IString.Hash.find_opt tbl str


type t =
  | Builtin of builtin [@pb 1]
  | Regular of {module_name: PythonClassName.t [@pb 1]; function_name: string [@pb 2]} [@pb 2]
[@@deriving compare, equal, yojson_of, sexp, hash, normalize, capture]

let get_module_type_name = function
  | Builtin _ ->
      None
  | Regular {module_name} ->
      Some (Typ.PythonClass module_name)


let get_module_name_as_a_string = function
  | Builtin _ ->
      "$builtins"
  | Regular {module_name} ->
      PythonClassName.classname module_name


let get_method = function
  | Builtin builtin ->
      show_builtin builtin
  | Regular {function_name} ->
      function_name


let pp fmt = function
  | Builtin builtin ->
      F.fprintf fmt "py_%s" (show_builtin builtin)
  | Regular {module_name; function_name} ->
      F.fprintf fmt "%a.%s" PythonClassName.pp module_name function_name
