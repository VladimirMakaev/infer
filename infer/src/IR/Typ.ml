(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(** The Smallfoot Intermediate Language: Types *)

open! IStd
module Hashtbl = Stdlib.Hashtbl
module L = Logging
module F = Format

(** [memoize_by_identity () f v] is [f v], remembered for [v] by physical identity until the
    normalizers are reset, at most 2048 values at a time. The key hash is bounded and does not
    decide equality. *)
let memoize_by_identity (type a) () =
  let module H = Hashtbl.Make (struct
    type t = a

    let equal = phys_equal

    let hash = Hashtbl.hash
  end) in
  let cache = Domain.DLS.new_key (fun () -> H.create 16) in
  HashNormalizer.register_reset (fun () -> H.reset @@ Domain.DLS.get cache) ;
  fun f value ->
    let table = Domain.DLS.get cache in
    match H.find_opt table value with
    | Some digest ->
        digest
    | None ->
        let digest = f value in
        if H.length table >= 2048 then H.reset table ;
        H.add table value digest ;
        digest


(** Kinds of integers *)
type ikind =
  | IChar  (** [char] *)
  | ISChar  (** [signed char] *)
  | IUChar  (** [unsigned char] *)
  | IBool  (** [bool] *)
  | IInt  (** [int] *)
  | IUInt  (** [unsigned int] *)
  | IShort  (** [short] *)
  | IUShort  (** [unsigned short] *)
  | ILong  (** [long] *)
  | IULong  (** [unsigned long] *)
  | ILongLong  (** [long long] (or [_int64] on Microsoft Visual C) *)
  | IULongLong  (** [unsigned long long] (or [unsigned int64_] on Microsoft Visual C) *)
  | I128  (** [__int128_t] *)
  | IU128  (** [__uint128_t] *)
[@@deriving compare, equal, yojson_of, sexp, hash, normalize, yojson_of]

let ikind_to_string = function
  | IChar ->
      "char"
  | ISChar ->
      "signed char"
  | IUChar ->
      "unsigned char"
  | IBool ->
      "_Bool"
  | IInt ->
      "int"
  | IUInt ->
      "unsigned int"
  | IShort ->
      "short"
  | IUShort ->
      "unsigned short"
  | ILong ->
      "long"
  | IULong ->
      "unsigned long"
  | ILongLong ->
      "long long"
  | IULongLong ->
      "unsigned long long"
  | I128 ->
      "__int128_t"
  | IU128 ->
      "__uint128_t"


let ikind_is_unsigned = function
  | IBool | IUChar | IUShort | IUInt | IULong | IULongLong | IU128 ->
      true
  | ISChar | IChar | IShort | IInt | ILong | ILongLong | I128 ->
      false


let ikind_is_char = function IChar | ISChar | IUChar -> true | _ -> false

(** Kinds of floating-point numbers *)
type fkind = FFloat  (** [float] *) | FDouble  (** [double] *) | FLongDouble  (** [long double] *)
[@@deriving compare, equal, yojson_of, sexp, hash, normalize]

let fkind_to_string = function
  | FFloat ->
      "float"
  | FDouble ->
      "double"
  | FLongDouble ->
      "long double"


(** kind of pointer *)
type ptr_kind =
  | Pk_pointer  (** C/C++, Java, Objc standard/__strong pointer *)
  | Pk_lvalue_reference  (** C++ lvalue reference *)
  | Pk_rvalue_reference  (** C++ rvalue reference *)
  | Pk_objc_weak  (** Obj-C __weak pointer *)
  | Pk_objc_unsafe_unretained  (** Obj-C __unsafe_unretained pointer *)
  | Pk_objc_autoreleasing  (** Obj-C __autoreleasing pointer *)
  | Pk_objc_nullable_block  (** Obj-C block annotated with nullable *)
  | Pk_objc_nonnull_block  (** Obj-C block annotated with nonnull *)
[@@deriving compare, equal, yojson_of, sexp, hash, normalize]

let ptr_kind_string = function
  | Pk_lvalue_reference ->
      "&"
  | Pk_rvalue_reference ->
      "&&"
  | Pk_pointer ->
      "*"
  | Pk_objc_weak ->
      "__weak *"
  | Pk_objc_unsafe_unretained ->
      "__unsafe_unretained *"
  | Pk_objc_autoreleasing ->
      "__autoreleasing *"
  | Pk_objc_nonnull_block ->
      "_Nonnull *"
  | Pk_objc_nullable_block ->
      "_Nullable *"


(* Note that [is_trivially_copyable] is ignored when compare/equal-ing, since it can be
   inconsistent for the same type depending on compilation units. *)
type type_quals =
  { is_const: bool
  ; is_reference: bool
        (** on the source level - ignoring the additional references Infer's frontend adds *)
  ; is_restrict: bool
  ; is_volatile: bool
  ; is_atomic: bool [@hash.ignore]
        (** set only on the load or store an atomic builtin makes through its target operand when
            that is the address of a global or a pointer value; not printed, like [is_reference],
            and left out of the hash so that the hashes of all other types stay as they were *) }
[@@deriving compare, equal, yojson_of, sexp, hash, normalize]

(** types for sil (structured) expressions *)
type t = {desc: desc; quals: type_quals}

and function_prototype = {params_type: t list; return_type: t}
[@@deriving compare, equal, yojson_of, sexp, hash, normalize]

and desc =
  | Tint of ikind  (** integer type *)
  | Tfloat of fkind  (** float type *)
  | Tvoid  (** void type *)
  | Tfun of function_prototype option  (** function type *)
  | Tptr of t * ptr_kind  (** pointer type *)
  | Tstruct of name  (** structured value type name *)
  | TVar of string  (** type variable (ie. C++ template variables) *)
  | Tarray of {elt: t; length: IntLit.t option; stride: IntLit.t option}
      (** array type with statically fixed length and stride, both signed non-pointer integers as
          [IntLit.of_int] builds them: normalization hashes them with [IntLit.hash], which, unlike
          [IntLit.equal], tells signedness and pointerness apart *)

and objc_block_sig = {class_name: name option; name: string; mangled: string}
[@@deriving compare, equal, yojson_of, sexp, hash, normalize]

and c_function_sig =
  {c_name: QualifiedCppName.t; c_mangled: string option; c_template_args: template_spec_info}
[@@deriving compare, equal, yojson_of, sexp, hash, normalize]
[@@normalize.hash
  fun ~default signature ->
    match signature.c_mangled with Some mangled -> String.hash mangled | None -> default signature]

and name =
  | CStruct of QualifiedCppName.t
  | CUnion of QualifiedCppName.t
  | CppClass of
      {name: QualifiedCppName.t; template_spec_info: template_spec_info; is_union: bool [@ignore]}
  | CSharpClass of CSharpClassName.t
  | ErlangType of ErlangTypeName.t
  | HackClass of HackClassName.t
  | JavaClass of JavaClassName.t
  | ObjcClass of QualifiedCppName.t
  | ObjcProtocol of QualifiedCppName.t
  | PythonClass of PythonClassName.t
  | SwiftClass of SwiftClassName.t
  | ObjcBlock of objc_block_sig
  | CFunction of c_function_sig
  | SwiftClosure of Mangled.t
[@@deriving hash, sexp, compare, equal, yojson_of]
[@@normalize.hash
  (* A class template specialization has no mangled name, so its hash composes those of its
     arguments; the frontend shares the argument types, so remember it per value within a
     procedure rather than unfold the shared nesting at every lookup. *)
  let memoized = memoize_by_identity () in
  fun ~default name ->
    match name with
    | CppClass {template_spec_info= Template {mangled= Some mangled}} ->
        String.hash mangled
    | CppClass {template_spec_info= Template {mangled= None}} ->
        memoized default name
    | name ->
        default name]

and template_arg =
  | TType of t
  | TInt of int64
  | TNull
  | TNullPtr
  | TOpaque
  | TStructuralValue of {typ: t; value: string}

and template_spec_info = NoTemplate | Template of {mangled: string option; args: template_arg list}
[@@deriving compare, equal, yojson_of, hash, normalize]
[@@normalize.hash
  fun ~default info ->
    match info with Template {mangled= Some mangled} -> String.hash mangled | info -> default info]

(* The structural hash of a type or name over an unmangled template unfolds the shared argument
   types, so it is remembered per value within a procedure, as for the normalizer hash. *)
let legacy_normalizer_hash =
  let memoized = memoize_by_identity () in
  fun typ ->
    let rec template_hash nested_typ =
      match nested_typ.desc with
      | Tstruct (CppClass {template_spec_info= Template {mangled}}) ->
          Some (match mangled with Some mangled -> String.hash mangled | None -> memoized hash typ)
      | Tptr (elt, _) | Tarray {elt} ->
          template_hash elt
      | _ ->
          None
    in
    match template_hash typ with Some digest -> digest | None -> hash typ


let legacy_normalizer_hash_name =
  let memoized = memoize_by_identity () in
  function
  | CppClass {template_spec_info= Template {mangled= Some mangled}} ->
      String.hash mangled
  | CppClass {template_spec_info= Template {mangled= None}} as name ->
      memoized hash_name name
  | name ->
      hash_name name


let is_const {is_const} = is_const

let is_restrict {is_restrict} = is_restrict

let is_volatile {is_volatile} = is_volatile

let is_atomic {is_atomic} = is_atomic

let escape pe = if Pp.equal_print_kind pe.Pp.kind Pp.HTML then Escape.escape_xml else Fn.id

(** Pretty print a type with all the details, using the C syntax. *)
let rec pp_full pe f typ =
  let pp_quals f {quals} =
    if is_const quals then F.pp_print_string f " const " ;
    if is_restrict quals then F.pp_print_string f " __restrict " ;
    if is_volatile quals then F.pp_print_string f " volatile "
  in
  F.fprintf f "%a%a" (pp_desc pe) typ.desc pp_quals typ


and pp_function_prototype pe f prototype =
  F.fprintf f "[%a] -> %a"
    (Pp.comma_seq (pp_full pe))
    prototype.params_type (pp_full pe) prototype.return_type


and pp_desc pe f desc =
  match desc with
  | Tstruct tname ->
      (pp_name_c_syntax pe) f tname
  | TVar name ->
      F.pp_print_string f name
  | Tint ik ->
      F.pp_print_string f (ikind_to_string ik)
  | Tfloat fk ->
      F.pp_print_string f (fkind_to_string fk)
  | Tvoid ->
      F.pp_print_string f "void"
  | Tfun prototype_opt -> (
    match prototype_opt with
    | Some prototype ->
        F.fprintf f "(_fn_ %a)" (pp_function_prototype pe) prototype
    | None ->
        F.pp_print_string f "_fn_" )
  | Tptr (({desc= Tarray _ | Tfun _} as typ), pk) ->
      F.fprintf f "%a(%s)" (pp_full pe) typ (ptr_kind_string pk |> escape pe)
  | Tptr (typ, pk) ->
      F.fprintf f "%a%s" (pp_full pe) typ (ptr_kind_string pk |> escape pe)
  | Tarray {elt; length; stride} ->
      let pp_int_opt fmt = function Some x -> IntLit.pp fmt x | None -> F.pp_print_char fmt '_' in
      F.fprintf f "%a[%a*%a]" (pp_full pe) elt pp_int_opt length pp_int_opt stride


and pp_name_c_syntax pe f = function
  | CStruct name | CUnion name | ObjcProtocol name ->
      QualifiedCppName.pp f name
  | ObjcClass name ->
      F.fprintf f "%a" QualifiedCppName.pp name
  | CppClass {name; template_spec_info} ->
      F.fprintf f "%a%a" QualifiedCppName.pp name (pp_template_spec_info pe) template_spec_info
  | ErlangType name ->
      ErlangTypeName.pp f name
  | HackClass name ->
      HackClassName.pp f name
  | JavaClass name ->
      JavaClassName.pp f name
  | CSharpClass name ->
      CSharpClassName.pp f name
  | PythonClass name ->
      PythonClassName.pp f name
  | SwiftClass name ->
      SwiftClassName.pp f name
  | ObjcBlock bsig ->
      F.fprintf f "%s" bsig.name
  | CFunction csig ->
      F.fprintf f "%a" QualifiedCppName.pp csig.c_name
  | SwiftClosure swift_procname ->
      F.fprintf f "%a" Mangled.pp swift_procname


and pp_template_spec_info pe f = function
  | NoTemplate ->
      ()
  | Template {args} ->
      let pp_arg_opt f = function
        | TType typ ->
            pp_full pe f typ
        | TInt i ->
            Int64.pp f i
        | TNull ->
            F.pp_print_string f "null"
        | TNullPtr ->
            F.pp_print_string f "NullPtr"
        | TOpaque ->
            F.pp_print_string f "Opaque"
        | TStructuralValue {typ; value} ->
            F.fprintf f "StructuralValue(%a,%s)" (pp_full pe) typ (escape pe (String.escaped value))
      in
      F.fprintf f "%s%a%s" (escape pe "<") (Pp.comma_seq pp_arg_opt) args (escape pe ">")


(** Pretty print a type. Do nothing by default. *)
let pp pe f te = if Config.print_types then pp_full pe f te

let make_cpp_class_matcher ?(non_ptr = true) ?(ptr = true) ?prefix fuzzy_qual_names =
  let matcher = QualifiedCppName.Match.of_fuzzy_qual_names ?prefix fuzzy_qual_names in
  function
  | {desc= Tstruct (CppClass {name})} when non_ptr ->
      QualifiedCppName.Match.match_qualifiers matcher name
  | {desc= Tptr ({desc= Tstruct (CppClass {name})}, _)} when ptr ->
      QualifiedCppName.Match.match_qualifiers matcher name
  | _ ->
      false


let is_std_function = make_cpp_class_matcher ~ptr:false ["std::function"]

let is_cpp_lambda = make_cpp_class_matcher ~ptr:false ~prefix:true ["lambda_"]

let rec equal_ignore_quals t1 t2 = equal_desc_ignore_quals t1.desc t2.desc

and equal_desc_ignore_quals d1 d2 =
  match (d1, d2) with
  | Tint ikind1, Tint ikind2 ->
      equal_ikind ikind1 ikind2
  | Tfloat fkind1, Tfloat fkind2 ->
      equal_fkind fkind1 fkind2
  | Tvoid, Tvoid | Tfun _, Tfun _ ->
      true
  | Tptr (t1, ptr_kind1), Tptr (t2, ptr_kind2) ->
      equal_ptr_kind ptr_kind1 ptr_kind2 && equal_ignore_quals t1 t2
  | Tstruct name1, Tstruct name2 ->
      equal_name name1 name2
  | TVar s1, TVar s2 ->
      String.equal s1 s2
  | Tarray {elt= t1}, Tarray {elt= t2} ->
      equal_ignore_quals t1 t2
  | _, _ ->
      false


let rec strict_compatible_match formal actual =
  (* Check if formal binds actual, excluding the case where const T& binds const T&&, T&& *)
  match (formal.desc, actual.desc) with
  (* T&& binds T&&
     const T&& binds const T&& and T&& *)
  | Tptr (t1, Pk_rvalue_reference), Tptr (t2, Pk_rvalue_reference) ->
      ((not t2.quals.is_const) || t1.quals.is_const) && strict_compatible_match t1 t2
  (* T& binds T& and T&&
     const T& binds const T&, T&. *)
  | Tptr (t1, Pk_lvalue_reference), Tptr (t2, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
      ((not t2.quals.is_const) || t1.quals.is_const) && strict_compatible_match t1 t2
  (* Any non-reference type T binds T&& *)
  | t1, Tptr (t2, Pk_rvalue_reference) ->
      equal_desc_ignore_quals t1 t2.desc
  (* T&& does not bind any l-value references *)
  | Tptr (_, Pk_rvalue_reference), Tptr (_, Pk_lvalue_reference) ->
      false
  (* Any non-reference type T binds T& *)
  | t1, Tptr (t2, Pk_lvalue_reference) ->
      equal_desc_ignore_quals t1 t2.desc
  | Tptr (t1, ptr_kind1), Tptr (t2, ptr_kind2) ->
      equal_ptr_kind ptr_kind1 ptr_kind2 && strict_compatible_match t1 t2
  | Tint ikind1, Tint ikind2 ->
      equal_ikind ikind1 ikind2
  | Tfloat fkind1, Tfloat fkind2 ->
      equal_fkind fkind1 fkind2
  | Tvoid, Tvoid | Tfun _, Tfun _ ->
      true
  | Tstruct name1, Tstruct name2 ->
      equal_name name1 name2 || (is_std_function formal && is_cpp_lambda actual)
  | TVar s1, TVar s2 ->
      String.equal s1 s2
  | Tarray {elt= t1}, Tarray {elt= t2} ->
      equal_ignore_quals t1 t2
  | _, _ ->
      false


let compatible_match formal actual =
  (* Check if formal binds actual, including the case where const T& binds const T&&, T&&. *)
  match (formal.desc, actual.desc) with
  (* const T& binds const T&&, T&&. *)
  | Tptr (t1, Pk_lvalue_reference), Tptr (t2, Pk_rvalue_reference) ->
      t1.quals.is_const && strict_compatible_match t1 t2
  | _ ->
      strict_compatible_match formal actual


let overloading_resolution = [strict_compatible_match; compatible_match]
(* [overloading_resolution] is a list of predicates that compare whether a type T1 binds a type T2.
    It is ordered by priority, from the highest to the lowest one. The current implementation prioritise
    const T&& / T&& in binding a type const T&&/T&&, as done in the standard (13.3.3.2.3) *)

type overload_formal = {formal: t; by_reference: bool}

(* the cv-qualifiers of [q2] are among those of [q1] *)
let cv_included q1 q2 =
  ((not q2.is_const) || q1.is_const) && ((not q2.is_volatile) || q1.is_volatile)


let equal_cv q1 q2 = cv_included q1 q2 && cv_included q2 q1

(* Whether [t] stands for one C++ type only. The clang frontend gives an enum, [wchar_t] and
   [std::nullptr_t] the kind of [int], [char8_t], [char16_t] and [char32_t] those of unsigned
   integers, a plain [char] that is unsigned the kind of [unsigned char], and [__fp16] that of
   [short]; it types an untranslated type as [void], and a function type or an array type loses
   what tells two of them apart. *)
let rec is_unambiguous t =
  match t.desc with
  | Tint (IBool | IChar | ISChar | ILong | IULong | ILongLong | IULongLong | I128 | IU128)
  | Tfloat _
  | Tstruct (CStruct _ | CUnion _ | CppClass _) ->
      true
  | Tptr (t, (Pk_pointer | Pk_lvalue_reference | Pk_rvalue_reference)) ->
      is_unambiguous t
  | Tint (IInt | IUInt | IShort | IUShort | IUChar)
  | Tstruct _
  | Tptr _
  | Tvoid
  | Tfun _
  | TVar _
  | Tarray _ ->
      false


(* the cv-qualifiers of a type and of each type its pointers point to, outermost first, and the
   type that is not a pointer *)
let rec qualification_levels t =
  match t.desc with
  | Tptr (pointee, Pk_pointer) ->
      let levels, base = qualification_levels pointee in
      (t.quals :: levels, base)
  | _ ->
      ([t.quals], t)


(* the qualification levels of [t1] and [t2] when the two types are similar: pointers to the same
   type with the same number of pointers *)
let similar t1 t2 =
  let levels1, base1 = qualification_levels t1 in
  let levels2, base2 = qualification_levels t2 in
  let same_base =
    match (base1.desc, base2.desc) with
    | Tint ikind1, Tint ikind2 ->
        equal_ikind ikind1 ikind2
    | Tfloat fkind1, Tfloat fkind2 ->
        equal_fkind fkind1 fkind2
    | Tstruct name1, Tstruct name2 ->
        equal_name name1 name2
    | _ ->
        false
  in
  Option.some_if
    (same_base && Int.equal (List.length levels1) (List.length levels2))
    (levels1, levels2)


(* each level of [from] has its cv-qualifiers among those of the same level of [to_], and a level
   that gains some has [const] at every level of [to_] above it *)
let rec qualification_levels_convert ~const_above from to_ =
  match (from, to_) with
  | [], [] ->
      true
  | q1 :: from, q2 :: to_ ->
      cv_included q2 q1
      && (const_above || equal_cv q1 q2)
      && qualification_levels_convert ~const_above:(const_above && q2.is_const) from to_
  | _ ->
      false


(* A qualification conversion converts a value with qualification levels [from] to one with
   levels [to_]: the outermost level is the value's own and does not matter. *)
let qualification_converts ~from ~to_ =
  match (from, to_) with
  | _ :: from, _ :: to_ ->
      qualification_levels_convert ~const_above:true from to_
  | _ ->
      false


(* A reference to an object with qualification levels [to_] is reference-compatible with one with
   levels [from] when a pointer to the latter converts to a pointer to the former. *)
let reference_compatible ~from ~to_ = qualification_levels_convert ~const_above:true from to_

let same_below_outermost levels1 levels2 =
  List.equal equal_cv (List.tl_exn levels1) (List.tl_exn levels2)


(** How an argument is converted to initialize a parameter *)
type conversion =
  | Identity  (** none, which includes binding a reference to an object of its type *)
  | Qualification of type_quals list
      (** to the type with these qualification levels, eg [const int*] from [int*] *)
  | Closure  (** a closure converted to [std::function] *)

type reference_kind = Lvalue_reference | Rvalue_reference [@@deriving equal]

(** How an argument initializes a parameter, which is what overload resolution ranks *)
type binding =
  { proven: bool  (** the argument is known to initialize the parameter *)
  ; conversion: conversion
  ; reference: reference_kind option  (** [None] for a parameter taken by value *)
  ; referent: type_quals  (** the qualifiers of the object a reference parameter refers to *) }

type argument_binding =
  | Viable of binding
  | Not_viable  (** the argument cannot initialize the parameter *)
  | Unknown  (** the argument may initialize the parameter, in a way that is not known *)

(* whether a reference of kind [kind] to an object with qualifiers [referent] binds an rvalue or a
   temporary: an lvalue reference only to a const, non-volatile object *)
let binds_temporary kind referent =
  match kind with
  | Rvalue_reference ->
      true
  | Lvalue_reference ->
      referent.is_const && not referent.is_volatile


(* a reference of kind [kind] to [referent] initialized by an argument of type [source], an rvalue
   if [rvalue] *)
let bind_reference kind ~referent ~source ~rvalue =
  let viable conversion =
    Viable {proven= true; conversion; reference= Some kind; referent= referent.quals}
  in
  let rvalue_reference_to_lvalue = (not rvalue) && equal_reference_kind kind Rvalue_reference in
  match similar source referent with
  | None ->
      (* a class derived from the referent's, or a conversion from another type *)
      Unknown
  | Some (from, to_) ->
      if same_below_outermost from to_ then
        (* the type of the argument, maybe with more cv-qualifiers: the reference binds the
           argument itself, or nothing *)
        if
          cv_included referent.quals source.quals
          && ((not rvalue) || binds_temporary kind referent.quals)
          && not rvalue_reference_to_lvalue
        then viable Identity
        else Not_viable
      else if reference_compatible ~from ~to_ || not (cv_included referent.quals source.quals) then
        (* C++20 binds the reference to the argument itself where earlier standards bind it to a
           converted temporary, or rejects a binding they accept *)
        Unknown
      else if (not (qualification_converts ~from ~to_)) || not (binds_temporary kind referent.quals)
      then Not_viable
      else if rvalue_reference_to_lvalue then
        (* to a temporary before C++20, rejected since *)
        Unknown
      else viable (Qualification to_)


(* a parameter of type [typ] taken by value initialized by an argument of type [source] *)
let bind_value typ ~source =
  let viable conversion = Viable {proven= true; conversion; reference= None; referent= typ.quals} in
  match (typ.desc, source.desc) with
  | Tstruct name1, Tstruct name2 ->
      (* an object of the parameter's class initializes it with the identity conversion, whatever
         its cv-qualifiers and the constructors that copy it *)
      if equal_name name1 name2 then viable Identity else Unknown
  | _ -> (
    match similar source typ with
    | None ->
        Unknown
    | Some (from, to_) ->
        if same_below_outermost from to_ then viable Identity
        else if qualification_converts ~from ~to_ then viable (Qualification to_)
        else Not_viable )


let bind_argument {formal; by_reference} actual =
  let source, rvalue =
    match actual.desc with
    | Tptr (source, Pk_lvalue_reference) ->
        (source, false)
    | Tptr (source, Pk_rvalue_reference) ->
        (source, true)
    | _ ->
        (actual, true)
  in
  let parameter =
    match (formal.desc, by_reference) with
    | Tptr (referent, Pk_lvalue_reference), true ->
        Some (Some Lvalue_reference, referent)
    | Tptr (referent, Pk_rvalue_reference), true ->
        Some (Some Rvalue_reference, referent)
    | Tptr (({desc= Tstruct _} as typ), Pk_lvalue_reference), false ->
        (* the frontend types a class parameter taken by value as an lvalue reference *)
        Some (None, typ)
    | (Tptr (_, (Pk_lvalue_reference | Pk_rvalue_reference)) | Tstruct _), _ | _, true ->
        None
    | _, false ->
        Some (None, formal)
  in
  match parameter with
  | None ->
      Unknown
  | Some (reference, referent) -> (
      if is_std_function referent && is_cpp_lambda source then
        (* the type of a [std::function] does not say how it is called, so whether the closure
           converts is not known *)
        if Option.exists reference ~f:(fun kind -> not (binds_temporary kind referent.quals)) then
          Not_viable
        else Viable {proven= false; conversion= Closure; reference; referent= referent.quals}
      else if not (is_unambiguous referent && is_unambiguous source) then Unknown
      else
        match reference with
        | None ->
            bind_value referent ~source
        | Some kind ->
            bind_reference kind ~referent ~source ~rvalue )


type order = Better | Same | Worse | Unordered

(* how [b1] and [b2], two bindings of the same argument, rank; [Same] only when C++ ranks them
   alike *)
let compare_binding b1 b2 =
  match (b1.conversion, b2.conversion) with
  | Closure, Closure ->
      Unordered
  | Closure, _ ->
      Worse
  | _, Closure ->
      Better
  | Identity, Qualification _ ->
      Better
  | Qualification _, Identity ->
      Worse
  | Identity, Identity | Qualification _, Qualification _ -> (
    match (b1.reference, b2.reference, b1.conversion, b2.conversion) with
    | Some Rvalue_reference, Some Lvalue_reference, _, _ ->
        (* an rvalue reference binding an rvalue beats an lvalue reference *)
        Better
    | Some Lvalue_reference, Some Rvalue_reference, _, _ ->
        Worse
    | Some _, Some _, Identity, Identity ->
        (* the reference to the object with fewer cv-qualifiers *)
        if equal_cv b1.referent b2.referent then Same
        else if cv_included b2.referent b1.referent then Better
        else if cv_included b1.referent b2.referent then Worse
        else Same
    | _, _, Identity, Identity ->
        Same
    | None, None, Qualification to1, Qualification to2 ->
        (* the conversion to the type with fewer cv-qualifiers *)
        if same_below_outermost to1 to2 then Same
        else if qualification_converts ~from:to1 ~to_:to2 then Better
        else if qualification_converts ~from:to2 ~to_:to1 then Worse
        else Same
    | Some _, Some _, Qualification to1, Qualification to2 ->
        if same_below_outermost to1 to2 then
          if equal_cv b1.referent b2.referent then Same else Unordered
        else if qualification_converts ~from:to1 ~to_:to2 then Better
        else if qualification_converts ~from:to2 ~to_:to1 then Worse
        else Unordered
    | _ ->
        Unordered )


(* better for one argument and worse for none *)
let beats bindings1 bindings2 =
  List.fold2_exn bindings1 bindings2 ~init:(Some false) ~f:(fun strictly binding1 binding2 ->
      match (strictly, binding1, binding2) with
      | Some strictly, Viable b1, Viable b2 -> (
        match compare_binding b1 b2 with
        | Better ->
            Some true
        | Same ->
            Some strictly
        | Worse | Unordered ->
            None )
      | _ ->
          None )
  |> Option.value ~default:false


let select_overload ?(fallback = overloading_resolution) candidates actuals =
  let binds matches formals =
    match List.for_all2 formals actuals ~f:(fun {formal} actual -> matches formal actual) with
    | Ok binds ->
        binds
    | Unequal_lengths ->
        false
  in
  let first_match candidates =
    List.find_map fallback ~f:(fun matches ->
        List.find_map candidates ~f:(fun (candidate, formals) ->
            Option.some_if (binds matches formals) candidate ) )
  in
  (* the candidates [fallback] may match, but for those an argument cannot initialize: as the
     predicates of [fallback] imply [strict_compatible_match], C++ selects one of them whenever it
     selects one that [fallback] matches *)
  let viable =
    List.filter_map candidates ~f:(fun (candidate, formals) ->
        if not (binds strict_compatible_match formals) then None
        else
          let bindings = List.map2_exn formals actuals ~f:bind_argument in
          if List.exists bindings ~f:(function Not_viable -> true | Viable _ | Unknown -> false)
          then None
          else Some ((candidate, formals), bindings) )
  in
  let proven bindings =
    List.for_all bindings ~f:(function Viable {proven} -> proven | Not_viable | Unknown -> false)
  in
  let best =
    List.find_mapi viable ~f:(fun i ((candidate, _), bindings) ->
        Option.some_if
          ( proven bindings
          && List.for_alli viable ~f:(fun j (_, others) -> Int.equal i j || beats bindings others)
          )
          candidate )
  in
  match best with
  | Some _ ->
      best
  | None -> (
    match first_match (List.map viable ~f:fst) with
    | Some _ as candidate ->
        candidate
    | None ->
        first_match candidates )


let mk_type_quals ?default ?is_const ?is_reference ?is_restrict ?is_volatile () =
  let default_ =
    {is_const= false; is_reference= false; is_restrict= false; is_volatile= false; is_atomic= false}
  in
  let mk_aux ?(default = default_) ?(is_const = default.is_const)
      ?(is_reference = default.is_reference) ?(is_restrict = default.is_restrict)
      ?(is_volatile = default.is_volatile) () =
    {is_const; is_reference; is_restrict; is_volatile; is_atomic= default.is_atomic}
  in
  mk_aux ?default ?is_const ?is_reference ?is_restrict ?is_volatile ()


let is_reference_on_source {is_reference} = is_reference

let is_weak_pointer t =
  match t.desc with Tptr (_, (Pk_objc_weak | Pk_objc_unsafe_unretained)) -> true | _ -> false


let is_block_nonnull_pointer t =
  match t.desc with Tptr (_, Pk_objc_nonnull_block) -> true | _ -> false


let is_strong_pointer t = match t.desc with Tptr (_, Pk_pointer) -> true | _ -> false

let mk ?default ?quals desc : t =
  let default_ = {desc; quals= mk_type_quals ()} in
  let mk_aux ?(default = default_) ?(quals = default.quals) desc = {desc; quals} in
  mk_aux ?default ?quals desc


let set_ptr_to_const ({desc} as typ) =
  match desc with
  | Tptr (t, ptr_kind) ->
      {typ with desc= Tptr ({t with quals= {t.quals with is_const= true}}, ptr_kind)}
  | _ ->
      typ


let set_to_const ({quals} as typ) = {typ with quals= {quals with is_const= true}}

let set_to_atomic ({quals} as typ) = {typ with quals= {quals with is_atomic= true}}

let mk_array ?default ?quals ?length ?stride elt : t =
  mk ?default ?quals (Tarray {elt; length; stride})


let mk_struct name = mk (Tstruct name)

let mk_ptr ?(ptr_kind = Pk_pointer) t = mk (Tptr (t, ptr_kind))

let get_ikind_opt {desc} = match desc with Tint ikind -> Some ikind | _ -> None

(* TODO: size_t should be implementation-dependent. *)
let size_t = IULong

let to_string typ =
  let pp fmt = pp_full Pp.text fmt typ in
  F.asprintf "%t" pp


let desc_to_string desc =
  let pp fmt = pp_desc Pp.text fmt desc in
  F.asprintf "%t" pp


let is_template_spec_info_empty = function
  | NoTemplate | Template {args= []} ->
      true
  | Template {args= _ :: _} ->
      false


module Name = struct
  type t = name [@@deriving compare, equal, yojson_of, sexp, hash, normalize]

  let template_suffix_cache = Domain.DLS.new_key (fun () -> None)

  let () = HashNormalizer.register_reset (fun () -> Domain.DLS.set template_suffix_cache None)

  let template_suffix template_spec_info =
    let render () = F.asprintf "%a" (pp_template_spec_info Pp.text) template_spec_info in
    match template_spec_info with
    | Template {mangled; args= _ :: _} -> (
      match Domain.DLS.get template_suffix_cache with
      | Some (cached_mangled, cached_info, suffix)
        when Option.equal String.equal mangled cached_mangled
             && phys_equal template_spec_info cached_info ->
          suffix
      | _ ->
          let suffix = render () in
          Domain.DLS.set template_suffix_cache (Some (mangled, template_spec_info, suffix)) ;
          suffix )
    | _ ->
        render ()


  let compare_name x y =
    match (x, y) with
    | ( (CStruct name1 | CUnion name1 | CppClass {name= name1})
      , (CStruct name2 | CUnion name2 | CppClass {name= name2}) ) ->
        QualifiedCppName.compare_name name1 name2
    | _ ->
        compare x y


  let qual_name = function
    | CStruct name | CUnion name | ObjcProtocol name | ObjcClass name ->
        name
    | CppClass {name; template_spec_info= NoTemplate}
      when not (QualifiedCppName.equal name QualifiedCppName.empty) ->
        name
    | CppClass {name; template_spec_info} ->
        let template_suffix = template_suffix template_spec_info in
        QualifiedCppName.append_template_args_to_last name ~args:template_suffix
    | JavaClass _
    | CSharpClass _
    | ErlangType _
    | HackClass _
    | PythonClass _
    | SwiftClass _
    | ObjcBlock _
    | CFunction _
    | SwiftClosure _ ->
        QualifiedCppName.empty


  let unqualified_name = function
    | CStruct name | CUnion name | ObjcProtocol name | ObjcClass name ->
        name
    | CppClass {name} ->
        name
    | JavaClass _
    | CSharpClass _
    | ErlangType _
    | HackClass _
    | PythonClass _
    | SwiftClass _
    | ObjcBlock _
    | CFunction _
    | SwiftClosure _ ->
        QualifiedCppName.empty


  let get_template_spec_info = function
    | CppClass {template_spec_info} ->
        Some template_spec_info
    | _ ->
        None


  let name_without_templates n = unqualified_name n |> QualifiedCppName.to_qual_string

  let name n =
    match n with
    | CStruct _ | CUnion _ | CppClass _ | ObjcClass _ | ObjcProtocol _ ->
        qual_name n |> QualifiedCppName.to_qual_string
    | JavaClass name ->
        JavaClassName.to_string name
    | CSharpClass name ->
        CSharpClassName.to_string name
    | ErlangType name ->
        ErlangTypeName.to_string name
    | HackClass name ->
        HackClassName.to_string name
    | PythonClass name ->
        PythonClassName.to_string name
    | SwiftClass name ->
        SwiftClassName.to_string name
    | ObjcBlock bsig ->
        bsig.name
    | CFunction csig ->
        QualifiedCppName.to_qual_string csig.c_name
    | SwiftClosure swift_procname ->
        Mangled.to_string swift_procname


  let pp fmt tname =
    let prefix = function
      | CStruct _ ->
          "struct"
      | CUnion _ ->
          "union"
      | CppClass _ | CSharpClass _ | JavaClass _ | ObjcClass _ | SwiftClass _ ->
          "class"
      | ErlangType _ ->
          "erlang"
      | HackClass _ ->
          "hack"
      | PythonClass _ ->
          "python"
      | ObjcProtocol _ ->
          "protocol"
      | ObjcBlock _ | SwiftClosure _ ->
          ""
      | CFunction _ ->
          "function"
    in
    F.fprintf fmt "%s %a" (prefix tname) (pp_name_c_syntax Pp.text) tname


  let to_string t = F.asprintf "%a" pp t

  let show = to_string

  let is_class = function
    | CppClass _
    | JavaClass _
    | HackClass _
    | ObjcClass _
    | CSharpClass _
    | PythonClass _
    | SwiftClass _ ->
        true
    | CStruct _
    | CUnion _
    | ErlangType _
    | ObjcProtocol _
    | ObjcBlock _
    | CFunction _
    | SwiftClosure _ ->
        false


  let is_union = function CUnion _ -> true | CppClass {is_union} -> is_union | _ -> false

  let is_objc_protocol name = match name with ObjcProtocol _ -> true | _ -> false

  let is_objc_class name = match name with ObjcClass _ -> true | _ -> false

  let is_swift_class name = match name with SwiftClass _ -> true | _ -> false

  let is_objc_block name = match name with ObjcBlock _ -> true | _ -> false

  module C = struct
    let from_qual_name qual_name =
      if Config.struct_as_cpp_class then
        CppClass {name= qual_name; template_spec_info= NoTemplate; is_union= false}
      else CStruct qual_name


    let from_string name_str = QualifiedCppName.of_qual_string name_str |> from_qual_name

    let union_from_qual_name qual_name = CUnion qual_name
  end

  module CSharp = struct
    let from_string name_str = CSharpClass (CSharpClassName.from_string name_str)
  end

  module Hack = struct
    let is_class = function HackClass _ -> true | _ -> false

    let static_companion typename =
      match typename with
      | HackClass class_name ->
          HackClass (HackClassName.static_companion class_name)
      | _ ->
          L.die InternalError "static_companion is only implemented for Hack class names"


    let static_companion_origin typename =
      match typename with
      | HackClass class_name ->
          HackClass (HackClassName.static_companion_origin class_name)
      | _ ->
          L.die InternalError "static_companion_origin is only implemented for Hack class names"


    let is_static_companion typename =
      match typename with
      | HackClass class_name ->
          HackClassName.is_static_companion class_name
      | _ ->
          L.die InternalError "is_static is only implemented for Hack class names"


    let is_generated_curry typename =
      match typename with
      | HackClass class_name ->
          HackClassName.is_generated_curry class_name
      | _ ->
          false


    let extract_curry_info typename =
      match typename with
      | HackClass class_name ->
          HackClassName.extract_curry_info class_name
      | _ ->
          None


    let is_HH_classname typename =
      match typename with
      | HackClass hack_typ ->
          String.equal "HH::classname" (HackClassName.classname hack_typ)
      | _ ->
          false
  end

  module Python = struct
    let is_class name = match name with PythonClass _ -> true | _ -> false

    let is_final name = match name with PythonClass py -> PythonClassName.is_final py | _ -> false

    let is_singleton name =
      match name with PythonClass py -> PythonClassName.is_singleton py | _ -> false


    let split_module_attr name =
      match name with PythonClass py -> PythonClassName.split_module_attr py | _ -> None


    let concatenate_package_name_and_file_name name filename =
      match name with
      | PythonClass py ->
          PythonClassName.concatenate_package_name_and_file_name py filename
          |> Option.map ~f:(fun py_name -> PythonClass py_name)
      | _ ->
          None
  end

  module Java = struct
    let from_string name_str = JavaClass (JavaClassName.from_string name_str)

    let is_class = function JavaClass _ -> true | _ -> false

    let get_java_class_name_opt typename =
      match typename with JavaClass java_class_name -> Some java_class_name | _ -> None


    let get_java_class_name_exn typename =
      match get_java_class_name_opt typename with
      | Some java_class_name ->
          java_class_name
      | None ->
          L.die InternalError "Tried to split a non-java class name into a java split type@."


    let is_anonymous_inner_class_name_opt class_name =
      get_java_class_name_opt class_name
      |> Option.map ~f:JavaClassName.is_anonymous_inner_class_name


    let is_external t =
      get_java_class_name_exn t |> JavaClassName.package
      |> Option.exists ~f:Config.java_package_is_external
  end

  module Cpp = struct
    let from_qual_name template_spec_info ~is_union qual_name =
      CppClass {name= qual_name; template_spec_info; is_union}


    let is_class = function CppClass _ -> true | _ -> false
  end

  module Objc = struct
    let from_qual_name qual_name = ObjcClass qual_name

    let from_string name_str = QualifiedCppName.of_qual_string name_str |> from_qual_name

    let protocol_from_qual_name qual_name = ObjcProtocol qual_name

    let is_class = function ObjcClass _ -> true | _ -> false
  end

  module Set = PrettyPrintable.MakePPSet (struct
    type nonrec t = t [@@deriving compare]

    let pp = pp
  end)

  module Map = PrettyPrintable.MakePPMap (struct
    type nonrec t = t [@@deriving compare]

    let pp = pp
  end)

  module Hash = Hashtbl.Make (struct
    type nonrec t = t [@@deriving equal]

    let hash = hash
  end)
end

let name typ = match typ.desc with Tstruct name -> Some name | _ -> None

(** turn a *T into a T. fails if [typ] is not a pointer type *)
let strip_ptr typ = match typ.desc with Tptr (t, _) -> t | _ -> assert false

let is_ptr_to_ignore_quals t ~ptr =
  match ptr.desc with Tptr (t', _) -> equal_ignore_quals t t' | _ -> false


let is_ptr_to_const typ = match typ.desc with Tptr (t, _) -> is_const t.quals | _ -> false

let is_class_of_kind check_fun typ =
  match typ.desc with Tstruct tname -> check_fun tname | _ -> false


let is_objc_class = is_class_of_kind Name.Objc.is_class

let is_cpp_class = is_class_of_kind Name.Cpp.is_class

let is_pointer typ = match typ.desc with Tptr _ -> true | _ -> false

let is_reference typ =
  match typ.desc with Tptr (_, (Pk_lvalue_reference | Pk_rvalue_reference)) -> true | _ -> false


let is_rvalue_reference typ =
  match typ.desc with Tptr (_, Pk_rvalue_reference) -> true | _ -> false


let is_const_reference_on_source typ =
  is_reference_on_source typ.quals
  && match typ.desc with Tptr ({quals}, Pk_lvalue_reference) -> is_const quals | _ -> false


let is_struct typ = match typ.desc with Tstruct _ -> true | _ -> false

let is_pointer_to_cpp_class typ = match typ.desc with Tptr (t, _) -> is_cpp_class t | _ -> false

let is_pointer_to_const typ = match typ.desc with Tptr ({quals}, _) -> is_const quals | _ -> false

let is_pointer_to_void typ = match typ.desc with Tptr ({desc= Tvoid}, _) -> true | _ -> false

let shared_pointer_qual_names =
  ["std::shared_ptr"; "std::__shared_ptr"; "std::__shared_ptr_access"; "boost::intrusive_ptr"]


let shared_pointer_matcher = QualifiedCppName.Match.of_fuzzy_qual_names shared_pointer_qual_names

let is_pointer_to_smart_pointer =
  make_cpp_class_matcher ~non_ptr:false ("std::unique_ptr" :: shared_pointer_qual_names)


let is_unique_pointer = make_cpp_class_matcher ~ptr:false ["std::unique_ptr"]

let is_pointer_to_unique_pointer = make_cpp_class_matcher ~non_ptr:false ["std::unique_ptr"]

let is_shared_pointer = make_cpp_class_matcher ~ptr:false shared_pointer_qual_names

let is_folly_coro = make_cpp_class_matcher ~prefix:true ["folly::coro"]

let thrift_field_refs =
  [ "field_ref"
  ; "optional_field_ref"
  ; "required_field_ref"
  ; "optional_boxed_field_ref"
  ; "union_field_ref" ]


let is_thrift_field_ref =
  make_cpp_class_matcher
    (List.map thrift_field_refs ~f:(fun field_ref -> "apache::thrift::" ^ field_ref))


let is_thrift_field_ref_str s = List.mem thrift_field_refs s ~equal:String.equal

let is_void typ = match typ.desc with Tvoid -> true | _ -> false

let is_pointer_to_int typ = match typ.desc with Tptr ({desc= Tint _}, _) -> true | _ -> false

let is_pointer_to_function typ = match typ.desc with Tptr ({desc= Tfun _}, _) -> true | _ -> false

let is_int typ = match typ.desc with Tint _ -> true | _ -> false

let is_unsigned_int typ = match typ.desc with Tint ikind -> ikind_is_unsigned ikind | _ -> false

let is_char typ = match typ.desc with Tint ikind -> ikind_is_char ikind | _ -> false

let rec pp_java ~verbose f {desc} =
  let string_of_int = function
    | IInt ->
        JConfig.int_st
    | IBool ->
        JConfig.boolean_st
    | ISChar ->
        JConfig.byte_st
    | IUShort ->
        JConfig.char_st
    | ILong ->
        JConfig.long_st
    | IShort ->
        JConfig.short_st
    | _ ->
        L.die InternalError "pp_java int"
  in
  let string_of_float = function
    | FFloat ->
        JConfig.float_st
    | FDouble ->
        JConfig.double_st
    | _ ->
        L.die InternalError "pp_java float"
  in
  match desc with
  | Tint ik ->
      F.pp_print_string f (string_of_int ik)
  | Tfloat fk ->
      F.pp_print_string f (string_of_float fk)
  | Tvoid ->
      F.pp_print_string f JConfig.void
  | Tptr (typ, _) ->
      pp_java ~verbose f typ
  | Tstruct (JavaClass java_class_name) ->
      JavaClassName.pp_with_verbosity ~verbose f java_class_name
  | Tarray {elt} ->
      F.fprintf f "%a[]" (pp_java ~verbose) elt
  | _ ->
      L.die InternalError "pp_java rec"


let rec pp_cs ~verbose f {desc} =
  let string_of_int = function
    | IInt ->
        JConfig.int_st
    | IBool ->
        JConfig.boolean_st
    | ISChar ->
        JConfig.byte_st
    | IUShort ->
        JConfig.char_st
    | ILong ->
        JConfig.long_st
    | IShort ->
        JConfig.short_st
    | _ ->
        L.die InternalError "pp_cs int"
  in
  let string_of_float = function
    | FFloat ->
        JConfig.float_st
    | FDouble ->
        JConfig.double_st
    | _ ->
        L.die InternalError "pp_cs float"
  in
  match desc with
  | Tint ik ->
      F.pp_print_string f (string_of_int ik)
  | Tfloat fk ->
      F.pp_print_string f (string_of_float fk)
  | Tvoid ->
      F.pp_print_string f JConfig.void
  | Tptr (typ, _) ->
      pp_cs ~verbose f typ
  | Tstruct (CSharpClass cs_class_name) ->
      CSharpClassName.pp_with_verbosity ~verbose f cs_class_name
  | Tarray {elt} ->
      F.fprintf f "%a[]" (pp_cs ~verbose) elt
  | _ ->
      L.die InternalError "pp_cs rec"


let is_csharp_primitive_type {desc} =
  let is_csharp_int = function
    | IInt | IBool | ISChar | IUShort | ILong | IShort ->
        true
    | _ ->
        false
  in
  let is_csharp_float = function FFloat | FDouble -> true | _ -> false in
  match desc with Tint ik -> is_csharp_int ik | Tfloat fk -> is_csharp_float fk | _ -> false


let rec is_csharp_type t =
  match t.desc with
  | Tvoid ->
      true
  | Tint _ | Tfloat _ ->
      is_csharp_primitive_type t
  | Tptr ({desc= Tstruct (CSharpClass _)}, Pk_pointer) ->
      true
  | Tptr ({desc= Tarray {elt}}, Pk_pointer) ->
      is_csharp_type elt
  | _ ->
      false


let is_java_primitive_type {desc} =
  let is_java_int = function
    | IInt | IBool | ISChar | IUShort | ILong | IShort ->
        true
    | _ ->
        false
  in
  let is_java_float = function FFloat | FDouble -> true | _ -> false in
  match desc with Tint ik -> is_java_int ik | Tfloat fk -> is_java_float fk | _ -> false


let rec is_java_type t =
  match t.desc with
  | Tvoid ->
      true
  | Tint _ | Tfloat _ ->
      is_java_primitive_type t
  | Tptr ({desc= Tstruct (JavaClass _)}, Pk_pointer) ->
      true
  | Tptr ({desc= Tarray {elt}}, Pk_pointer) ->
      is_java_type elt
  | _ ->
      false
