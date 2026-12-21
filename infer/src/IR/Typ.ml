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


(* the cv-qualifiers of [q2] are among those of [q1] *)
let cv_included q1 q2 =
  ((not q2.is_const) || q1.is_const) && ((not q2.is_volatile) || q1.is_volatile)


let rec binds_type formal actual =
  (* Check if a formal of type [formal] accepts an actual of type [actual] *)
  match (formal.desc, actual.desc) with
  (* T&& binds T&&
     cv T&& binds T&& with cv-qualifiers among cv *)
  | Tptr (t1, Pk_rvalue_reference), Tptr (t2, Pk_rvalue_reference) ->
      cv_included t1.quals t2.quals && binds_type t1 t2
  (* T& binds T& and T&&
     cv T& binds T& and T&& with cv-qualifiers among cv.
     A T& formal can be a class parameter taken by value, see [bind_argument]. *)
  | Tptr (t1, Pk_lvalue_reference), Tptr (t2, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
      cv_included t1.quals t2.quals && binds_type t1 t2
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
      equal_ptr_kind ptr_kind1 ptr_kind2 && binds_type t1 t2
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


type overload_formal = {formal: t; by_reference: bool}

(** How an argument is converted to bind a formal, from the best to the worst *)
type conversion =
  | Exact  (** the argument's own type *)
  | Qualification  (** a pointer to a more cv-qualified object, eg [const int*] from [int*] *)
  | Converted  (** a closure converted to [std::function] *)

(** How an argument binds a formal, which is what overload resolution ranks *)
type binding =
  { conversion: conversion
  ; reference: [`Lvalue | `Rvalue] option  (** the kind of a reference formal *)
  ; referent: type_quals  (** the qualifiers of the object a reference formal refers to *) }

let rec pointees_qualified_alike t1 t2 =
  let same_cv q1 q2 = cv_included q1 q2 && cv_included q2 q1 in
  match (t1.desc, t2.desc) with
  | Tptr (p1, _), Tptr (p2, _) ->
      same_cv p1.quals p2.quals && pointees_qualified_alike p1 p2
  | _ ->
      true


(** [t1] is the type the formal binds, [t2] the type of the argument *)
let conversion t1 t2 =
  if is_std_function t1 && is_cpp_lambda t2 then Converted
  else if pointees_qualified_alike t1 t2 then Exact
  else Qualification


let bind_argument {formal; by_reference} actual =
  if not (binds_type formal actual) then None
  else
    let value_binding t1 t2 =
      Some {conversion= conversion t1 t2; reference= None; referent= t1.quals}
    in
    match (formal.desc, actual.desc) with
    | Tptr (t1, Pk_rvalue_reference), Tptr (t2, _) ->
        Some {conversion= conversion t1 t2; reference= Some `Rvalue; referent= t1.quals}
    | Tptr (t1, Pk_lvalue_reference), Tptr (t2, kind) ->
        if not by_reference then
          (* the frontend types a class parameter taken by value as an lvalue reference *)
          value_binding t1 t2
        else if
          equal_ptr_kind kind Pk_rvalue_reference
          && not (t1.quals.is_const && not t1.quals.is_volatile)
        then
          (* only a reference to a const, non-volatile object binds an rvalue *)
          None
        else Some {conversion= conversion t1 t2; reference= Some `Lvalue; referent= t1.quals}
    | _, Tptr (t2, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
        value_binding formal t2
    | _ ->
        value_binding formal actual


let is_viable_overload formals actuals =
  match
    List.for_all2 formals actuals ~f:(fun formal actual ->
        Option.is_some (bind_argument formal actual) )
  with
  | Ok viable ->
      viable
  | Unequal_lengths ->
      false


(** Negative when [b1] is a better binding of an argument than [b2]: the argument's own type beats a
    qualification conversion, which beats converting a closure to [std::function]; then, only
    between two reference bindings that convert alike, an rvalue reference binding an rvalue beats
    an lvalue reference, and, without a conversion, a reference to an object with fewer
    cv-qualifiers beats one with more of them. *)
let compare_binding b1 b2 =
  let rank = function Exact -> 0 | Qualification -> 1 | Converted -> 2 in
  match Int.compare (rank b1.conversion) (rank b2.conversion) with
  | 0 -> (
    match (b1.conversion, b1.reference, b2.reference) with
    | (Exact | Qualification), Some r1, Some r2 -> (
        let kind = function `Rvalue -> 0 | `Lvalue -> 1 in
        match (Int.compare (kind r1) (kind r2), b1.conversion) with
        | 0, Exact ->
            if cv_included b1.referent b2.referent then
              if cv_included b2.referent b1.referent then 0 else 1
            else if cv_included b2.referent b1.referent then -1
            else 0
        | order, _ ->
            order )
    | _ ->
        0 )
  | order ->
      order


let select_overload candidates actuals =
  let viable =
    List.filter_map candidates ~f:(fun (candidate, formals) ->
        match List.map2 formals actuals ~f:bind_argument with
        | Ok bindings ->
            Option.all bindings |> Option.map ~f:(fun bindings -> (candidate, bindings))
        | Unequal_lengths ->
            None )
  in
  (* better on one argument and worse on none *)
  let rec better ~strictly bindings1 bindings2 =
    match (bindings1, bindings2) with
    | b1 :: bindings1, b2 :: bindings2 ->
        let order = compare_binding b1 b2 in
        order <= 0 && better ~strictly:(strictly || order < 0) bindings1 bindings2
    | _ ->
        strictly
  in
  match viable with
  | [(candidate, _)] ->
      Some candidate
  | _ ->
      List.find_map viable ~f:(fun (candidate, bindings) ->
          Option.some_if
            (not
               (List.exists viable ~f:(fun (_, others) -> better ~strictly:false others bindings)) )
            candidate )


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
