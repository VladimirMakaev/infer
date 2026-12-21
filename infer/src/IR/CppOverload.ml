(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

type formal = {typ: Typ.t; by_reference: bool}

type 'a candidate =
  | Signature of {candidate: 'a; formals: formal list; variadic: bool}
  | Undecided of 'a
  | Deleted

type cv = {const: bool; volatile: bool}

let cv_of (typ : Typ.t) = {const= Typ.is_const typ.quals; volatile= Typ.is_volatile typ.quals}

(** whether the first cv-qualifiers have none that the second do not have *)
let cv_included cv1 cv2 = ((not cv1.const) || cv2.const) && ((not cv1.volatile) || cv2.volatile)

let equal_cv cv1 cv2 = Bool.equal cv1.const cv2.const && Bool.equal cv1.volatile cv2.volatile

let cv_fewer cv1 cv2 = cv_included cv1 cv2 && not (equal_cv cv1 cv2)

(** whether the class is named after its location: a closure type, whose name the frontend also
    strips of every enclosing scope, so that the closures of all the instantiations of a templated
    context share it, or an unnamed class *)
let named_by_location name =
  match QualifiedCppName.extract_last name with
  | Some (last, _) ->
      String.is_prefix last ~prefix:"lambda_" || String.is_prefix last ~prefix:"anonymous_"
  | None ->
      true


(** Whether the IR may give this type to several C++ types, so that its equality to another type
    does not make the two the same C++ type: the IR keeps the identity of the pointer, reference and
    array types of a known length, of [char], [signed char], [bool], the [long] and 128-bit integer
    types and the floating-point types, of [const] and [volatile], and of named classes and their
    type template arguments. Everything else stands for several C++ types: [int] for every
    enumeration and [std::nullptr_t], the other integer types for character types, [void] for the
    types the frontend does not translate, a function type for those differing in their exception
    specification, ellipsis or qualifiers, an array of unknown length for every length, an integral
    or null pointer template argument for the same value of any type, and a closure type for the
    closures of every instantiation of its templated context. *)
let rec ambiguous (typ : Typ.t) =
  Typ.is_restrict typ.quals || Typ.is_atomic typ.quals
  ||
  match typ.desc with
  | Tint (IChar | ISChar | IBool | ILong | IULong | ILongLong | IULongLong | I128 | IU128)
  | Tfloat _ ->
      false
  | Tint (IInt | IUInt | IShort | IUShort | IUChar) | Tvoid | Tfun _ | TVar _ ->
      true
  | Tptr (typ, (Pk_pointer | Pk_lvalue_reference | Pk_rvalue_reference)) ->
      ambiguous typ
  | Tptr _ ->
      true
  | Tarray {elt; length= Some _} ->
      ambiguous elt
  | Tarray {length= None} ->
      true
  | Tstruct name ->
      ambiguous_name name


and ambiguous_name (name : Typ.name) =
  match name with
  | CppClass {name; template_spec_info} -> (
      named_by_location name
      ||
      match template_spec_info with
      | NoTemplate ->
          false
      | Template {args} ->
          List.exists args ~f:(fun (arg : Typ.template_arg) ->
              match arg with
              | TType typ ->
                  ambiguous typ
              | TInt _ | TNull | TNullPtr | TOpaque | TStructuralValue _ ->
                  true ) )
  | _ ->
      true


(** the same type, but for the top-level cv-qualifiers *)
let rec same_unqualified (t1 : Typ.t) (t2 : Typ.t) =
  match (t1.desc, t2.desc) with
  | Tptr (pointee1, kind1), Tptr (pointee2, kind2) ->
      Int.equal (Typ.compare_ptr_kind kind1 kind2) 0 && same_type pointee1 pointee2
  | Tptr _, _ | _, Tptr _ ->
      false
  | desc1, desc2 ->
      Typ.equal_desc desc1 desc2


and same_type t1 t2 = equal_cv (cv_of t1) (cv_of t2) && same_unqualified t1 t2

(** The cv-qualifiers below the top of a pointer type, from the pointed-to type down to the first
    type that is not a pointer, and that type. *)
let pointer_levels (typ : Typ.t) =
  let rec levels (pointee : Typ.t) rev_levels =
    let rev_levels = cv_of pointee :: rev_levels in
    match pointee.desc with
    | Tptr (pointee, Pk_pointer) ->
        levels pointee rev_levels
    | _ ->
        (List.rev rev_levels, pointee)
  in
  match typ.desc with Tptr (pointee, Pk_pointer) -> Some (levels pointee []) | _ -> None


(** Whether a pointer of type [from] converts to [to_] by a qualification conversion: [None] when
    the two are not pointers that differ in their cv-qualifiers at most, so that another conversion
    may apply, or when the type they point to below the pointers is ambiguous. Each level of [to_]
    has the cv-qualifiers of [from], and when they differ at a level, every level above it in [to_]
    is const. *)
let qualification_convertible ~from ~to_ =
  match (pointer_levels from, pointer_levels to_) with
  | Some (from_levels, from_base), Some (to_levels, to_base)
    when Int.equal (List.length from_levels) (List.length to_levels)
         && Typ.equal_desc from_base.desc to_base.desc
         && (not (ambiguous from_base))
         && match from_base.desc with Tptr _ -> false | _ -> true ->
      let rec convertible ~const_above = function
        | [] ->
            true
        | (from_cv, to_cv) :: levels ->
            cv_included from_cv to_cv
            && (equal_cv from_cv to_cv || const_above)
            && convertible ~const_above:(const_above && to_cv.const) levels
      in
      Some (convertible ~const_above:true (List.zip_exn from_levels to_levels))
  | _ ->
      None


(** C++20 binds a reference to a pointer directly when a pointer to the argument converts to a
    pointer to the referenced type *)
let reference_compatible ~arg ~referent =
  Option.value ~default:false
    (qualification_convertible ~from:(Typ.mk_ptr arg) ~to_:(Typ.mk_ptr referent))


type category = Lvalue | Rvalue | Unknown_category

let argument (actual : Typ.t) =
  match actual.desc with
  | Tptr (arg, Pk_lvalue_reference) ->
      (Lvalue, arg)
  | Tptr (arg, Pk_rvalue_reference) ->
      (Rvalue, arg)
  | _ ->
      (Unknown_category, actual)


(** a reference: what it refers to, and whether it is an rvalue reference binding an rvalue *)
type binding = {referent: Typ.t; rvalue_reference: bool; binds_rvalue: bool}

type conversion =
  | Identity of binding option
      (** the argument as it is, or a reference binding it directly; identity also for a class
          parameter taken by value from an object of its class, whose initialization the standard
          does not count as a conversion *)
  | Qualification of Typ.t * binding option
      (** a pointer converted to the given pointer type, with more cv-qualifiers below the top; the
          reference binds the converted temporary *)
  | Converted
      (** a class initialized from another type, or a non-class type from a class: viable at best
          through a derived-to-base or a user-defined conversion, if at all, so worse than any
          identity or qualification conversion of the same argument; also an argument passed through
          an ellipsis, which is worse than any other conversion. A candidate with such an argument
          is never selected. *)

type verdict = Viable of conversion | Not_viable | Unknown

let binding_of = function
  | Identity binding | Qualification (_, binding) ->
      binding
  | Converted ->
      None


let is_class (typ : Typ.t) = match typ.desc with Tstruct _ -> true | _ -> false

(** a reference parameter, of referenced type [referent], initialized by the argument *)
let bind_reference ~rvalue_reference ~referent (category, arg) =
  (* an rvalue reference, or an lvalue reference to a const, non-volatile type, binds a temporary
     or an rvalue *)
  let binds_temporary =
    rvalue_reference || ((cv_of referent).const && not (cv_of referent).volatile)
  in
  if same_unqualified referent arg then
    if ambiguous arg then
      (* two C++ types: the reference may bind a converted temporary, e.g. an enumerator promoted
         to [int] *)
      Unknown
    else if not (cv_included (cv_of arg) (cv_of referent)) then Not_viable
    else
      match category with
      | Lvalue when rvalue_reference ->
          Not_viable
      | Lvalue ->
          Viable (Identity (Some {referent; rvalue_reference; binds_rvalue= false}))
      | Rvalue when binds_temporary ->
          Viable (Identity (Some {referent; rvalue_reference; binds_rvalue= true}))
      | Rvalue ->
          Not_viable
      | Unknown_category ->
          Unknown
  else if is_class referent || is_class arg then Viable Converted
  else
    match qualification_convertible ~from:arg ~to_:referent with
    | None ->
        Unknown
    | Some false ->
        Not_viable
    | Some true
      when reference_compatible ~arg ~referent || not (cv_included (cv_of arg) (cv_of referent)) ->
        (* C++20 binds directly, or rejects, what C++17 binds as a converted temporary or rejects *)
        Unknown
    | Some true when not binds_temporary ->
        (* neither binds a temporary to an lvalue reference to non-const or volatile *)
        Not_viable
    | Some true -> (
      match category with
      | Rvalue ->
          Viable (Qualification (referent, Some {referent; rvalue_reference; binds_rvalue= true}))
      | Lvalue when not rvalue_reference ->
          Viable (Qualification (referent, Some {referent; rvalue_reference; binds_rvalue= true}))
      | Lvalue | Unknown_category ->
          (* C++20 forbids an rvalue reference to bind an lvalue of a similar type *)
          Unknown )


(** a class parameter of class [class_typ] taken by value, initialized by the argument *)
let by_value_class class_typ (_category, (arg : Typ.t)) =
  match (class_typ.Typ.desc, arg.desc) with
  | Tstruct class_name, Tstruct arg_name when Typ.Name.equal class_name arg_name ->
      if ambiguous class_typ then (* maybe two C++ classes *) Unknown else Viable (Identity None)
  | _ ->
      Viable Converted


(** a parameter of type [formal] that is not a reference, initialized by the argument *)
let by_value (formal : Typ.t) ((_category, (arg : Typ.t)) as argument) =
  match (formal.desc, arg.desc) with
  | Tstruct _, _ ->
      by_value_class formal argument
  | _, Tstruct _ ->
      (* through a conversion function of the class *)
      Viable Converted
  | Tint ikind1, Tint ikind2 when Typ.equal_ikind ikind1 ikind2 && not (ambiguous formal) ->
      Viable (Identity None)
  | Tfloat fkind1, Tfloat fkind2 when Int.equal (Typ.compare_fkind fkind1 fkind2) 0 ->
      Viable (Identity None)
  | Tptr (_, Pk_pointer), Tptr (_, Pk_pointer) -> (
    match qualification_convertible ~from:arg ~to_:formal with
    | None ->
        Unknown
    | Some false ->
        Not_viable
    | Some true ->
        if same_unqualified formal arg then Viable (Identity None)
        else Viable (Qualification (formal, None)) )
  | _ ->
      Unknown


let viability {typ= formal; by_reference} actual =
  let argument = argument actual in
  match formal.desc with
  | Tptr (referent, ((Pk_lvalue_reference | Pk_rvalue_reference) as kind)) -> (
      let rvalue_reference = match kind with Pk_rvalue_reference -> true | _ -> false in
      match referent.desc with
      | _ when by_reference ->
          bind_reference ~rvalue_reference ~referent argument
      | Tstruct _ when not rvalue_reference ->
          (* a class parameter taken by value, typed as an lvalue reference by the frontend:
             initialized by value, so none of the reference rules apply *)
          by_value_class referent argument
      | _ ->
          Unknown )
  | _ ->
      by_value formal argument


type order = Better | Worse | Same | Incomparable

(** how the first conversion of an argument compares with a second one of the same argument, by the
    rules C++ ranks implicit conversion sequences with: the identity before a qualification
    conversion, for an rvalue an rvalue reference before an lvalue reference, the less qualified
    pointer of two qualification conversions, then the reference to the less cv-qualified type.
    [Converted], whose conversion is not known, is worse than an identity or a qualification
    conversion and compares with nothing else. *)
let compare_conversions c1 c2 =
  let rvalue_binding = function
    | Some {rvalue_reference= true; binds_rvalue= true} ->
        `Rvalue
    | Some {rvalue_reference= false} ->
        `Lvalue
    | _ ->
        `Other
  in
  let standard =
    match (c1, c2) with
    | (Identity _ | Qualification _), Converted ->
        Some Better
    | Converted, (Identity _ | Qualification _) ->
        Some Worse
    | Converted, Converted ->
        Some Incomparable
    | Identity _, Qualification _ ->
        (* the identity is a proper subsequence of a qualification conversion *) Some Better
    | Qualification _, Identity _ ->
        Some Worse
    | Identity _, Identity _ | Qualification _, Qualification _ ->
        None
  in
  match standard with
  | Some order ->
      order
  | None -> (
    match (rvalue_binding (binding_of c1), rvalue_binding (binding_of c2)) with
    | `Rvalue, `Lvalue ->
        Better
    | `Lvalue, `Rvalue ->
        Worse
    | _ -> (
      match (c1, c2) with
      | Qualification (t1, _), Qualification (t2, _) when not (same_unqualified t1 t2) ->
          (* the conversion to the less qualified pointer *)
          if Option.value ~default:false (qualification_convertible ~from:t1 ~to_:t2) then Better
          else if Option.value ~default:false (qualification_convertible ~from:t2 ~to_:t1) then
            Worse
          else Same
      | _ -> (
        match (binding_of c1, binding_of c2) with
        | Some {referent= r1}, Some {referent= r2} when same_unqualified r1 r2 ->
            (* the reference to the less cv-qualified type *)
            if cv_fewer (cv_of r1) (cv_of r2) then Better
            else if cv_fewer (cv_of r2) (cv_of r1) then Worse
            else Same
        | _ ->
            Same ) ) )


(** whether a candidate with conversions [convs1] is better than one with [convs2]: no conversion
    worse or incomparable, and one better *)
let better convs1 convs2 =
  let rec better ~some_better convs1 convs2 =
    match (convs1, convs2) with
    | c1 :: convs1, c2 :: convs2 -> (
      match compare_conversions c1 c2 with
      | Worse | Incomparable ->
          false
      | Better ->
          better ~some_better:true convs1 convs2
      | Same ->
          better ~some_better convs1 convs2 )
    | _ ->
        some_better
  in
  better ~some_better:false convs1 convs2


(** A candidate for the arguments: not viable, of undecided viability, or viable with the
    conversions of the arguments when all its parameters are matched. A candidate with parameters
    left over may be viable through default arguments, which the IR does not record: it is then
    ranked by the conversions of the arguments, the only ones C++ ranks, but it is not proven
    viable. An argument beyond the parameters of a variadic candidate goes through the ellipsis. *)
let decide ~variadic formals actuals =
  let rec decide rev_conversions ~unknown formals actuals =
    match (formals, actuals) with
    | formal :: formals, actual :: actuals -> (
      match viability formal actual with
      | Not_viable ->
          `Not_viable
      | Unknown ->
          decide rev_conversions ~unknown:true formals actuals
      | Viable conversion ->
          decide (conversion :: rev_conversions) ~unknown formals actuals )
    | [], _ :: _ when not variadic ->
        `Not_viable
    | _ when unknown ->
        `Undecided
    | [], actuals ->
        let through_ellipsis = List.map actuals ~f:(fun _ -> Converted) in
        `Viable (List.rev_append rev_conversions through_ellipsis, `Proven)
    | _ :: _, [] ->
        `Viable (List.rev rev_conversions, `Default_arguments)
  in
  decide [] ~unknown:false formals actuals


let select candidates actuals =
  (* candidates are forced in order, and none after the first undecided one *)
  let rec viable_candidates viable = function
    | [] ->
        Some viable
    | candidate :: candidates -> (
      match Lazy.force candidate with
      | Undecided _ ->
          None
      | Deleted ->
          viable_candidates viable candidates
      | Signature {candidate; formals; variadic} -> (
        match decide ~variadic formals actuals with
        | `Undecided ->
            None
        | `Not_viable ->
            viable_candidates viable candidates
        | `Viable (conversions, viability) ->
            viable_candidates ((candidate, conversions, viability) :: viable) candidates ) )
  in
  match viable_candidates [] candidates with
  | None | Some [] ->
      None
  | Some (first :: others as viable) ->
      (* the candidate better than all the others, if there is one, is better than each one met
         before it and no candidate met after it is better *)
      let ((candidate, conversions, viability) as best) =
        List.fold others ~init:first
          ~f:(fun ((_, best_conversions, _) as best) ((_, conversions, _) as other) ->
            if better conversions best_conversions then other else best )
      in
      (* only a candidate proven viable is selected, when it is better than any other one may be *)
      let proven =
        List.for_all conversions ~f:(function Converted -> false | _ -> true)
        && match viability with `Proven -> true | `Default_arguments -> false
      in
      Option.some_if
        ( proven
        && List.for_all viable ~f:(fun ((_, other_conversions, _) as other) ->
            phys_equal other best || better conversions other_conversions ) )
        candidate
