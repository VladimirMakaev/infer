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
   - [__infer_variant_index] is the index of the active alternative. A modelled constructor stores
     one of [0, N); a larger index is a valueless variant. A variant nothing is known about can
     therefore hold every alternative and can be valueless;
   - [__infer_variant_value] is the address of the contained object, the one storage that every
     alternative shares.

   Every observer reads the same two fields, so [index()], [valueless_by_exception()],
   [holds_alternative], [get] and [get_if] agree with each other and with the constructor or the
   assignment that set the variant. An unknown call that reaches the variant havocs both fields,
   which is the conservative answer for what is not modelled here: [emplace], [swap], [visit], the
   in-place constructors, and the constructors and assignments of variants whose alternatives are
   not supported (see [count_cells]).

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


let index_of_alternative alternatives typ =
  match
    List.filter_mapi alternatives ~f:(fun i alternative ->
        Option.some_if (Typ.equal_ignore_quals alternative typ) i )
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


(** The modelled constructors copy the contained object cell by cell and share the values, which is
    the trivial copy of a trivially copyable type. A type is supported when that copy is exactly its
    semantics: scalars, pointers, and trivially copyable classes without bases made of those, up to
    a bound. Anything else, an object that owns memory first of all, keeps the unknown call. *)
let max_cells = 64

let rec count_cells tenv (typ : Typ.t) ~depth =
  match typ.desc with
  | Tint _ | Tfloat _ | Tptr (_, Pk_pointer) ->
      Some 1
  | Tstruct name when depth > 0 -> (
    match Tenv.lookup tenv name with
    | Some
        { Struct.fields
        ; supers= []
        ; class_info= Struct.ClassInfo.CppClassInfo {is_trivially_copyable= true} } ->
        List.fold_until fields ~init:0
          ~f:(fun total (field : Struct.field) ->
            match count_cells tenv field.typ ~depth:(depth - 1) with
            | Some n when total + n <= max_cells ->
                Continue (total + n)
            | _ ->
                Stop None )
          ~finish:(fun total -> Some total)
    | _ ->
        None )
  | _ ->
      None


let supported_alternatives tenv alternatives =
  List.for_all alternatives ~f:(fun typ -> Option.is_some (count_cells tenv typ ~depth:4))


let class_alternatives procname =
  Procname.get_class_type_name procname |> Option.bind ~f:alternatives_of_name


(** what a one-argument constructor or assignment of a variant does with its argument, from the type
    of the callee's formal: copy a variant of the same type, or take the alternative whose type is
    exactly that of the argument; [None] when the alternative is decided by an overload resolution
    that is not modelled *)
type set_from = FromVariant | FromAlternative of int * Typ.t

let one_arg_shape tenv procname =
  let open IOption.Let_syntax in
  let* alternatives = class_alternatives procname in
  let* () = Option.some_if (supported_alternatives tenv alternatives) () in
  match IRAttributes.load_formal_types procname with
  | [this_typ; arg_typ] ->
      let arg_typ = pointee arg_typ in
      if Typ.equal_ignore_quals (pointee this_typ) arg_typ then Some (alternatives, FromVariant)
      else
        let+ i = index_of_alternative alternatives arg_typ in
        (alternatives, FromAlternative (i, arg_typ))
  | _ ->
      None


(** the alternatives of the variant that the first formal of [procname] points or refers to, and the
    one its first template argument selects *)
let selection procname =
  let open IOption.Let_syntax in
  let* variant_typ = List.hd (IRAttributes.load_formal_types procname) in
  let* alternatives = alternatives_of_typ variant_typ in
  selected_alternative procname alternatives


(** reach every cell of an object of type [typ] at [addr], so that the copy below also sees the
    values that the object holds in callers *)
let rec materialize tenv path location (typ : Typ.t) addr astate =
  let open PulseResult.Let_syntax in
  match typ.desc with
  | Tint _ | Tfloat _ | Tptr _ ->
      let+ astate, _ = PulseOperations.eval_access path NoAccess location addr Dereference astate in
      astate
  | Tstruct name -> (
    match Tenv.lookup tenv name with
    | Some {Struct.fields} ->
        PulseResult.list_fold fields ~init:astate ~f:(fun astate (field : Struct.field) ->
            let* astate, field_addr =
              PulseOperations.eval_access path NoAccess location addr (FieldAccess field.name)
                astate
            in
            materialize tenv path location field.typ field_addr astate )
    | None ->
        Ok astate )
  | _ ->
      Ok astate


(** [dst] gets a copy of the cells of [src]: the sub-objects are copied and the values they hold are
    shared, and a cell that was never written stays so. Nothing is read: copying an object is not a
    use of its contents, as for a trivial copy. *)
let copy_cells path location src dst astate =
  let rec copy visited src dst astate =
    if AbstractValue.Set.mem src visited then (visited, astate)
    else
      let visited = AbstractValue.Set.add src visited in
      Memory.fold_edges src astate ~init:(visited, astate)
        ~f:(fun (visited, astate) (access, (value, hist)) ->
          match (access : Access.t) with
          | Dereference ->
              (visited, Memory.add_edge path (dst, hist) access (value, hist) location astate)
          | FieldAccess _ | ArrayAccess _ ->
              let cell = AbstractValue.mk_fresh () in
              let astate = Memory.add_edge path (dst, hist) access (cell, hist) location astate in
              let astate =
                match
                  AddressAttributes.find_opt `Post value astate
                  |> Option.bind ~f:Attributes.get_uninitialized
                with
                | Some typ ->
                    AddressAttributes.add_one cell (Uninitialized typ) astate
                | None ->
                    AddressAttributes.initialize cell astate
              in
              copy visited value cell astate )
  in
  copy AbstractValue.Set.empty src dst astate |> snd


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


(** [std::get_if<T>(pointer)]: null when another alternative is active, the contained object
    otherwise. Only the ADDRESS of the contained object is known to be non-null: the alternative it
    holds can be a null pointer.

    The null result needs the active alternative to be KNOWN, i.e. the index to be a constant. Of a
    variant from the caller, or one an unknown call built or changed, nothing says which alternative
    it holds, and a null split on it is a null that the program has no reason to expect: an issue on
    it would be latent at best, and manifest in every caller where the variant is unknown too. The
    result is then the contained object, as unconstrained as the unknown call's result was. Likewise
    a null [pointer] gives null only when it is known to be null: splitting on it would read as a
    null test written by the program, and make every [get_if(&v)] on a reference report that [v]
    could be null. *)
let get_if i pointer : model =
  start_named_model "std::get_if()"
  @@ fun () ->
  let* null_pointer = as_constant_int pointer in
  match null_pointer with
  | Some 0 ->
      null >>= assign_ret
  | _ -> (
      let* index = read_index pointer in
      let* value = read_value pointer in
      let* active = as_constant_int index in
      match active with
      | Some active when Int.equal active i ->
          and_positive value @@> assign_ret value
      | Some _ ->
          null >>= assign_ret
      | None ->
          assign_ret value )


(** [std::__throw_bad_variant_access()]: the exception is thrown, and a [catch] can handle it *)
let throw_bad_variant_access : model =
  start_named_model "std::__throw_bad_variant_access()" @@ fun () -> throw


let store_index variant i = int i >>= store_field ~ref:variant index_field

(** a new contained object for [variant], with a copy of the cells of [src] if given, materialized
    first along [typ] when the type of [src] is known *)
let store_new_value ?src variant =
  let* value = fresh () in
  let* () = and_positive value in
  let* () =
    match src with
    | None ->
        ret ()
    | Some (typ_opt, src) ->
        let* {analysis_data= {tenv}; path; location} = get_data in
        let* () =
          match typ_opt with
          | Some typ ->
              exec_partial_command (fun astate ->
                  Sat (materialize tenv path location typ src astate) )
          | None ->
              ret ()
        in
        exec_command (copy_cells path location (fst src) (fst value))
  in
  store_field ~ref:variant value_field value


(** [variant()]: the first alternative is active; what its value-initialisation wrote is not
    modelled *)
let default_constructor variant : model =
  start_named_model "std::variant::variant()"
  @@ fun () -> store_index variant 0 @@> store_new_value variant


(** [variant] now holds what [other] holds: the same alternative, and a copy of its object *)
let set_from_variant alternatives variant other =
  let* index = read_index other in
  let* value = read_value other in
  let* active = as_constant_int index in
  let alternative = Option.bind active ~f:(List.nth alternatives) in
  store_field ~ref:variant index_field index @@> store_new_value ~src:(alternative, value) variant


(** [variant] now holds alternative [i], a copy of [src] *)
let set_from_alternative i alternative variant src =
  check_valid (ValueOrigin.unknown src)
  @@> store_index variant i
  @@> store_new_value ~src:(Some alternative, src) variant


(** [~variant()] when every alternative is trivially copyable, hence trivially destructible: there
    is nothing to destroy, and the variant does not own what its alternatives point to *)
let destructor : model = start_named_model "std::variant::~variant()" @@ fun () -> ret ()

(** [variant(x)] and [variant = x], copying a variant of the same type or setting the alternative of
    the type of [x]. A reference to the object that an assignment replaces is not invalidated. *)
let from_one_arg ~desc ~returns_variant alternatives set_from variant arg : model =
  start_named_model desc
  @@ fun () ->
  ( match set_from with
    | FromVariant ->
        set_from_variant alternatives variant arg
    | FromAlternative (i, alternative) ->
        set_from_alternative i alternative variant arg )
  @@> if returns_variant then assign_ret variant else ret ()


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
  let constructing name ((tenv, procname) as context) s =
    undefined name context s
    && Option.exists (class_alternatives procname) ~f:(supported_alternatives tenv)
  in
  let one_arg name ((tenv, procname) as context) s =
    undefined name context s && Option.is_some (one_arg_shape tenv procname)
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
  let with_one_arg ~desc ~returns_variant ({FuncArg.arg_payload= variant} as this)
      ({FuncArg.arg_payload= arg} as other) : model =
   fun ({analysis_data= {tenv}; callee_procname} as data) astate non_disj ->
    match one_arg_shape tenv callee_procname with
    | Some (alternatives, set_from) ->
        from_one_arg ~desc ~returns_variant alternatives set_from variant arg data astate non_disj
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
  ; -"std" &::+ selecting "get_if" $ capt_arg $--> with_selection get_if
  ; -"std" &:: "__detail" &:: "__variant" &::+ selecting "__get" $ capt_arg
    $--> with_selection (fun _ variant -> unchecked_get variant)
  ; -"std" &::+ selecting "__generic_get" $ capt_arg $--> with_selection checked_get
  ; -"std" &::+ undefined "__throw_bad_variant_access" &--> throw_bad_variant_access
  ; variant_member (constructing "variant") $ capt_arg_payload $--> default_constructor
  ; variant_member (one_arg "variant")
    $ capt_arg $+ capt_arg
    $--> with_one_arg ~desc:"std::variant::variant(x)" ~returns_variant:false
  ; variant_member (one_arg "operator=")
    $ capt_arg $+ capt_arg
    $--> with_one_arg ~desc:"std::variant::operator=(x)" ~returns_variant:true
  ; variant_member (constructing "~variant") $ any_arg $--> destructor ]
  |> List.map ~f:(ProcnameDispatcher.Call.contramap_arg_payload ~f:ValueOrigin.addr_hist)
