(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module IRAttributes = Attributes
open PulseBasicInterface
open PulseDomainInterface
open PulseModelsImport
module DSL = PulseModelsDSL

(* [std::variant] when the library has no body for it, as when its headers are not translated.

   A variant is modelled with two fields:
   - [__infer_variant_index] is the index of the active alternative. A modelled constructor or
     assignment stores one of [0, N); a larger index is a valueless variant. A variant nothing is
     known about can therefore hold every alternative and can be valueless. (The library's sentinel
     [variant_npos] is one of those larger values, but which one is not modelled, so
     [valueless_by_exception() && index() != variant_npos] stays feasible.)
   - [__infer_variant_value] is the address of the contained object of the active alternative.

   The observers - [index()], [valueless_by_exception()], [holds_alternative] and the helpers
   [std::get] calls - read the same two fields, so they agree with each other and with what set
   the variant, and they apply to every variant. Constructions and assignments are modelled only
   when every alternative is a scalar: the contained object is then a value that is copied, and no
   constructor or assignment of a class is selected, whose choice for a given argument is an
   overload resolution that is not modelled. Anything else - class alternatives, [get_if],
   [emplace], [swap], [visit] - stays an unknown call, which havocs both fields of a variant it
   reaches, so the observers read a fresh index afterwards.

   Nothing here applies to a callee that has a body: captured library code keeps its own semantics,
   and its stores and the model's never meet. *)

let index_field = Fieldname.make PulseOperations.pulse_model_type "__infer_variant_index"

let value_field = Fieldname.make PulseOperations.pulse_model_type "__infer_variant_value"

let variant_qual_name = QualifiedCppName.Match.of_fuzzy_qual_names ["std::variant"]

let has_no_body procname =
  not (Option.exists (IRAttributes.load procname) ~f:(fun attrs -> attrs.ProcAttributes.is_defined))


let pointee (typ : Typ.t) = match typ.desc with Tptr (pointee, _) -> pointee | _ -> typ

let alternatives_of_name (name : Typ.Name.t) =
  match name with
  | CppClass {name; template_spec_info= Template {args= _ :: _ as args}}
    when QualifiedCppName.Match.match_qualifiers variant_qual_name name ->
      List.map args ~f:(function Typ.TType typ -> Some typ | _ -> None) |> Option.all
  | _ ->
      None


(** the alternatives of the variant that [typ] is, or points or refers to *)
let alternatives_of_typ typ =
  match (pointee typ).desc with Tstruct name -> alternatives_of_name name | _ -> None


(** the same type up to the cv-qualifiers of the type itself: [const int*] is not [int*] *)
let same_type (t1 : Typ.t) (t2 : Typ.t) = Typ.equal (Typ.mk t1.desc) (Typ.mk t2.desc)

let index_of_alternative alternatives typ =
  match
    List.filter_mapi alternatives ~f:(fun i alternative ->
        Option.some_if (same_type alternative typ) i )
  with
  | [i] ->
      Some i
  | _ ->
      None


(** the alternative that the first template argument of [callee] selects: a type that is exactly one
    of the alternatives, or an index *)
let selected_alternative callee alternatives =
  let first_arg =
    match (callee : Procname.t) with
    | C {c_template_args= Template {args= arg :: _}}
    | ObjC_Cpp {template_args= Template {args= arg :: _}} ->
        Some arg
    | _ ->
        None
  in
  match first_arg with
  | Some (TType typ) ->
      index_of_alternative alternatives typ
  | Some (TInt i) when Int64.(i >= 0L && i < of_int (List.length alternatives)) ->
      Some (Int64.to_int_exn i)
  | _ ->
      None


let is_scalar (typ : Typ.t) =
  match typ.desc with Tint _ | Tfloat _ | Tptr (_, Pk_pointer) -> true | _ -> false


(** a variant of scalars only: constructing or assigning one copies a value, and runs no constructor
    or assignment of a class *)
let scalar_alternatives alternatives = List.for_all alternatives ~f:is_scalar

(** a trivially copyable class has a trivial destructor, so destroying a variant of scalars and of
    such classes runs nothing *)
let trivially_destructible_alternatives tenv alternatives =
  List.for_all alternatives ~f:(fun (typ : Typ.t) ->
      is_scalar typ
      ||
      match typ.desc with
      | Tstruct name -> (
        match Tenv.lookup tenv name with
        | Some {Struct.class_info= Struct.ClassInfo.CppClassInfo {is_trivially_copyable}} ->
            is_trivially_copyable
        | _ ->
            false )
      | _ ->
          false )


let class_alternatives procname =
  Procname.get_class_type_name procname |> Option.bind ~f:alternatives_of_name


(** what a one-argument constructor or assignment of a variant of scalars does with its argument,
    from the type of the callee's formal: copy a variant of the same type, or take the alternative
    whose type is exactly that of the argument (up to its own cv-qualifiers). [None] for a
    conversion, decided by an overload resolution that is not modelled. An in-place tag is a class,
    so it is never the type of a scalar alternative. *)
type set_from = FromVariant | FromAlternative of int

let one_arg_shape procname =
  let open IOption.Let_syntax in
  let* alternatives = class_alternatives procname in
  let* () = Option.some_if (scalar_alternatives alternatives) () in
  match IRAttributes.load_formal_types procname with
  | [this_typ; arg_formal] ->
      let arg_typ = pointee arg_formal in
      if same_type (pointee this_typ) arg_typ then Some FromVariant
      else
        let+ i = index_of_alternative alternatives arg_typ in
        FromAlternative i
  | _ ->
      None


(** the alternatives of the variant that the first formal of [procname] points or refers to, and the
    one its first template argument selects *)
let selection procname =
  let open IOption.Let_syntax in
  let* variant_typ = List.hd (IRAttributes.load_formal_types procname) in
  let* alternatives = alternatives_of_typ variant_typ in
  selected_alternative procname alternatives


open DSL.Syntax

(** An unknown call havocs the fields of the variant that exist when it is made. A field read for
    the first time afterwards would be taken from the precondition, i.e. from the caller as it was
    before that call: if the variant was itself handed to an unknown call, its fields are fresh. *)
let forget_after_unknown_effect variant =
  let* stale =
    exec_pure_operation (fun astate ->
        AddressAttributes.has_unknown_effect (fst variant) astate
        && not
             (Memory.exists_edge (fst variant) astate ~f:(fun (access, _) ->
                  Access.equal access (FieldAccess index_field) ) ) )
  in
  if stale then
    let* index = fresh () in
    let* value = fresh () in
    store_field ~ref:variant index_field index @@> store_field ~ref:variant value_field value
  else ret ()


let read_field variant field =
  let* () = forget_after_unknown_effect variant in
  let* cell = access NoAccess variant (FieldAccess field) in
  load_access ~no_access:true ~deref:false cell Dereference


let read_index variant =
  let* index = read_field variant index_field in
  (* [index()] returns a [size_t] *)
  let* () = exec_partial_command (PulseArithmetic.and_nonnegative (fst index)) in
  ret index


let read_value variant = read_field variant value_field

let prune_index_eq index i = prune_eq_int index (IntLit.of_int i)

let prune_index_ne index i = prune_ne_int index (IntLit.of_int i)

(** [variant.index()] *)
let index variant : model =
  start_named_model "std::variant::index()" @@ fun () -> read_index variant >>= assign_ret


(* The two boolean observers return the comparison itself rather than splitting on it: the
   program's own test of the result then constrains the index, so on a variant from the caller an
   issue in one branch stays latent, as for a test of any field of a parameter. A split here would
   return constants, which the program's test cannot relate to the caller, and the range
   comparison of [valueless_by_exception()] would not even be remembered as a condition. *)

(** [variant.valueless_by_exception()] *)
let valueless_by_exception n variant : model =
  start_named_model "std::variant::valueless_by_exception()"
  @@ fun () ->
  let* index = read_index variant in
  binop_int Ge index (IntLit.of_int n) >>= assign_ret


(** [std::holds_alternative<T>(variant)] *)
let holds_alternative i variant : model =
  start_named_model "std::holds_alternative()"
  @@ fun () ->
  let* index = read_index variant in
  binop_int Eq index (IntLit.of_int i) >>= assign_ret


(** [std::__detail::__variant::__get<I>(variant)], which libstdc++'s [std::get] calls once it has
    checked [index()] itself: the contained object, unchecked *)
let unchecked_get variant : model =
  start_named_model "std::__detail::__variant::__get()"
  @@ fun () -> read_value variant >>= assign_ret


(** [std::__generic_get<I>(variant)], which libc++'s [std::get] calls: the contained object when
    alternative [I] is active, else the exception that [std::get] throws *)
let checked_get i variant : model =
  start_named_model "std::__generic_get()"
  @@ fun () ->
  let* index = read_index variant in
  disj
    [ prune_index_eq index i @@> (read_value variant >>= assign_ret)
    ; prune_index_ne index i @@> throw ]


(** [std::__throw_bad_variant_access()]: the exception is thrown, and a [catch] can handle it *)
let throw_bad_variant_access : model =
  start_named_model "std::__throw_bad_variant_access()" @@ fun () -> throw


let store_index variant i = int i >>= store_field ~ref:variant index_field

(** the scalar that the object at [src] holds; reading it is not a use of it, as copying an object
    is not *)
let scalar_of src = load_access ~no_access:true ~deref:false src Dereference

(** a new contained object for [variant], holding [scalar] if given *)
let store_new_value ?scalar variant =
  let* value = fresh () in
  let* () = and_positive value in
  let* () = match scalar with None -> ret () | Some scalar -> store ~ref:value scalar in
  store_field ~ref:variant value_field value


(** [variant()]: the first alternative is active and value-initialised. For a scalar that is zero, a
    null pointer for a pointer; what the value-initialisation of a class writes is not modelled. *)
let default_constructor alternatives variant : model =
  start_named_model "std::variant::variant()"
  @@ fun () ->
  store_index variant 0 @@> store_new_value variant
  @@>
  match List.hd alternatives with
  | Some {Typ.desc= Tptr (_, Pk_pointer)} ->
      let* value = read_value variant in
      null >>= store ~ref:value
  | Some {Typ.desc= Tint _ | Tfloat _} ->
      let* value = read_value variant in
      int 0 >>= store ~ref:value
  | _ ->
      ret ()


(** [variant] now holds what [other] holds: the same alternative, and a copy of its value *)
let set_from_variant variant other =
  let* index = read_index other in
  let* value = read_value other in
  let* scalar = scalar_of value in
  store_field ~ref:variant index_field index @@> store_new_value ~scalar variant


(** [variant] now holds alternative [i], a copy of the scalar at [src] *)
let set_from_alternative i variant src =
  check_valid (ValueOrigin.unknown src)
  @@> let* scalar = scalar_of src in
      store_index variant i @@> store_new_value ~scalar variant


(** the contained object of [variant] is assigned [scalar] in place, so references to it see it *)
let assign_in_place variant scalar =
  let* value = read_value variant in
  store ~ref:value scalar


(** [variant = other]: when [other] holds the alternative [variant] holds, that object is assigned
    in place; otherwise it is destroyed and a copy of the other one takes its place. A reference to
    the destroyed object is not invalidated. *)
let assign_from_variant variant other =
  let* other_index = read_index other in
  let* other_value = read_value other in
  let* scalar = scalar_of other_value in
  let* index = read_index variant in
  disj
    [ prune_eq index other_index @@> assign_in_place variant scalar
    ; prune_ne index other_index
      @@> store_field ~ref:variant index_field other_index
      @@> store_new_value ~scalar variant ]


(** [variant = t] for alternative [i]: assigned in place when [i] is active, else the alternative
    that is active is destroyed and a copy of [t] takes its place *)
let assign_from_alternative i variant src =
  check_valid (ValueOrigin.unknown src)
  @@> let* scalar = scalar_of src in
      let* index = read_index variant in
      disj
        [ prune_index_eq index i @@> assign_in_place variant scalar
        ; prune_index_ne index i @@> store_index variant i @@> store_new_value ~scalar variant ]


(** [~variant()] when every alternative is trivially destructible: there is nothing to destroy, and
    the variant does not own what its alternatives point to *)
let destructor : model = start_named_model "std::variant::~variant()" @@ fun () -> ret ()

(** [variant(x)] and [variant = x], copying a variant of the same type or the alternative of the
    type of [x] *)
let from_one_arg ~desc ~is_assignment set_from variant arg : model =
  start_named_model desc
  @@ fun () ->
  match (set_from, is_assignment) with
  | FromVariant, false ->
      set_from_variant variant arg
  | FromAlternative i, false ->
      set_from_alternative i variant arg
  | FromVariant, true ->
      assign_from_variant variant arg @@> assign_ret variant
  | FromAlternative i, true ->
      assign_from_alternative i variant arg @@> assign_ret variant


(** the call as ordinary call handling makes it, for a callee without a body: an unknown call *)
let as_unknown_call args : model =
 fun {analysis_data; path; location; callee_procname; ret; call_flags} astate non_disj ->
  let actuals = List.map args ~f:(fun {FuncArg.arg_payload; typ} -> (arg_payload, typ)) in
  let formals_opt =
    Option.map (IRAttributes.load callee_procname) ~f:ProcAttributes.get_pvar_formals
  in
  let results, non_disj, _, _ =
    PulseCallOperations.call analysis_data path location callee_procname ~ret ~actuals ~formals_opt
      ResolvedCall call_flags astate non_disj
  in
  (results, non_disj)


(* Each matcher decides from the callee alone - its name, its template arguments, the types of its
   formals and whether it has a body - whether the call is one that is modelled, so a call that is
   not is left to ordinary call handling before any model runs. *)
let matchers : matcher list =
  let open ProcnameDispatcher.Call in
  (* the frontend appends the template arguments of a function template instantiation to its
     name, e.g. [holds_alternative<A, A, B>] *)
  let named name s =
    String.equal (String.lsplit2 s ~on:'<' |> Option.value_map ~default:s ~f:fst) name
  in
  let undefined name (_, procname) s = named name s && has_no_body procname in
  let selecting name ((_, procname) as context) s =
    undefined name context s && Option.is_some (selection procname)
  in
  let constructing name ((_, procname) as context) s =
    undefined name context s && Option.exists (class_alternatives procname) ~f:scalar_alternatives
  in
  let destroying name ((tenv, procname) as context) s =
    undefined name context s
    && Option.exists (class_alternatives procname) ~f:(trivially_destructible_alternatives tenv)
  in
  let one_arg name ((_, procname) as context) s =
    undefined name context s && Option.is_some (one_arg_shape procname)
  in
  (* what the predicates checked, recomputed for the model, which only falls back to the unknown
     call if the two ever disagree *)
  let with_class_alternatives f ({FuncArg.arg_payload= variant} as arg) : model =
   fun ({callee_procname} as data) astate non_disj ->
    match class_alternatives callee_procname with
    | Some alternatives ->
        f alternatives variant data astate non_disj
    | None ->
        as_unknown_call [arg] data astate non_disj
  in
  let with_selection f ({FuncArg.arg_payload= variant} as arg) : model =
   fun ({callee_procname} as data) astate non_disj ->
    match selection callee_procname with
    | Some i ->
        f i variant data astate non_disj
    | None ->
        as_unknown_call [arg] data astate non_disj
  in
  let with_one_arg ~desc ~is_assignment ({FuncArg.arg_payload= variant} as this)
      ({FuncArg.arg_payload= arg} as other) : model =
   fun ({callee_procname} as data) astate non_disj ->
    match one_arg_shape callee_procname with
    | Some set_from ->
        from_one_arg ~desc ~is_assignment set_from variant arg data astate non_disj
    | None ->
        as_unknown_call [this; other] data astate non_disj
  in
  let variant_member name = -"std" &:: "variant" &::+ name in
  [ variant_member (undefined "index") $ capt_arg_payload $--> index
  ; variant_member (undefined "valueless_by_exception")
    $ capt_arg
    $--> with_class_alternatives (fun alternatives ->
        valueless_by_exception (List.length alternatives) )
  ; -"std" &::+ selecting "holds_alternative" $ capt_arg $--> with_selection holds_alternative
  ; -"std" &:: "__detail" &:: "__variant" &::+ selecting "__get" $ capt_arg
    $--> with_selection (fun _ variant -> unchecked_get variant)
  ; -"std" &::+ selecting "__generic_get" $ capt_arg $--> with_selection checked_get
  ; -"std" &::+ undefined "__throw_bad_variant_access" &--> throw_bad_variant_access
  ; variant_member (constructing "variant")
    $ capt_arg
    $--> with_class_alternatives default_constructor
  ; variant_member (one_arg "variant")
    $ capt_arg $+ capt_arg
    $--> with_one_arg ~desc:"std::variant::variant(x)" ~is_assignment:false
  ; variant_member (one_arg "operator=")
    $ capt_arg $+ capt_arg
    $--> with_one_arg ~desc:"std::variant::operator=(x)" ~is_assignment:true
  ; variant_member (destroying "~variant") $ any_arg $--> destructor ]
  |> List.map ~f:(ProcnameDispatcher.Call.contramap_arg_payload ~f:ValueOrigin.addr_hist)
