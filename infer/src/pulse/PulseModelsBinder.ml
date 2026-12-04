(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseModelsImport
module DSL = PulseModelsDSL

(** [AStatus], the C status object behind [ndk::ScopedAStatus].

    The [AStatus_*] functions live in a shared library, so a caller only ever sees their
    declarations and every status a factory returns is an unconstrained pointer. A status check is
    then undecided, and both of its branches stay feasible: code that returns early when the call
    failed looks to the analysis like code that may also carry on, and whatever the early return was
    protecting is reported against a path that cannot happen.

    A status is three independent integers - the exception, the service-specific code and the
    transport status - because the accessors read them separately and a caller may branch on any of
    them. They are only known for a status this module built: one that arrived from somewhere else
    keeps unknown values and stays undecided, which is the honest answer. *)
module NdkStatus = struct
  let exception_field =
    Fieldname.make PulseOperations.pulse_model_type "__infer_model_astatus_exception"


  let service_specific_field =
    Fieldname.make PulseOperations.pulse_model_type "__infer_model_astatus_service_specific"


  let status_field = Fieldname.make PulseOperations.pulse_model_type "__infer_model_astatus_status"

  (* from binder_status.h; the analysis only needs the ones a factory stores or a caller compares
     against *)
  let ex_none = 0

  let ex_service_specific = -8

  let ex_transaction_failed = -129

  let status_ok = 0

  (* The accessors take the status by pointer and really do dereference it, so a null status is a
     null dereference in the program. This module does not say so: it reads with [no_access], which
     records no validity requirement, because making the accessors dereference their argument would
     have these models ADD null-dereference reports on every unguarded [getExceptionCode()] - the
     inline C++ wrapper guards only [isOk()]. That is a different change from removing the
     false positives this module is for, and it belongs in its own commit with its own corpus
     evidence. *)
  let read_field status field =
    let open DSL.Syntax in
    load_access ~no_access:true ~deref:false status (FieldAccess field)


  let write_status ~exception_code ~service_specific ~status =
    let open DSL.Syntax in
    let* ptr = fresh () in
    (* every factory is a [new AStatus(...)], which does not return null *)
    prune_ne_zero ptr
    @@> write_field ~ref:ptr exception_field exception_code
    @@> write_field ~ref:ptr service_specific_field service_specific
    @@> write_field ~ref:ptr status_field status
    @@> assign_ret ptr


  let new_ok : model =
    let open DSL.Syntax in
    start_named_model "AStatus_newOk"
    @@ fun () ->
    let* none = int ex_none in
    let* zero = int status_ok in
    write_status ~exception_code:none ~service_specific:zero ~status:zero


  (* the exception is stored as given: a caller that builds a status with one code and then reads
     the code back gets the same one *)
  let from_exception_code exception_code : model =
    let open DSL.Syntax in
    start_named_model "AStatus_fromExceptionCode"
    @@ fun () ->
    let exception_code = to_aval exception_code in
    let* zero = int status_ok in
    write_status ~exception_code ~service_specific:zero ~status:zero


  let from_service_specific_error service_specific : model =
    let open DSL.Syntax in
    start_named_model "AStatus_fromServiceSpecificError"
    @@ fun () ->
    let service_specific = to_aval service_specific in
    let* ex = int ex_service_specific in
    let* zero = int status_ok in
    write_status ~exception_code:ex ~service_specific ~status:zero


  (* [STATUS_OK] is an ok status; any other transport status is a failed transaction that keeps the
     status so the caller can tell which failure it was *)
  let from_status status : model =
    let open DSL.Syntax in
    start_named_model "AStatus_fromStatus"
    @@ fun () ->
    let status = to_aval status in
    let* zero = int status_ok in
    disj
      [ ( prune_eq_int status (IntLit.of_int status_ok)
        @@>
        let* none = int ex_none in
        write_status ~exception_code:none ~service_specific:zero ~status:zero )
      ; ( prune_ne_int status (IntLit.of_int status_ok)
        @@>
        let* failed = int ex_transaction_failed in
        write_status ~exception_code:failed ~service_specific:zero ~status ) ]


  (* [AStatus_isOk] is "the exception is [EX_NONE]" *)
  let is_ok status : model =
    let open DSL.Syntax in
    start_named_model "AStatus_isOk"
    @@ fun () ->
    let status = to_aval status in
    let* exception_code = read_field status exception_field in
    let* none = int ex_none in
    let* is_none = binop Binop.Eq exception_code none in
    assign_ret is_none


  let get_field ~desc field status : model =
    let open DSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let status = to_aval status in
    read_field status field >>= assign_ret


  (* Releasing the status frees it; it does not touch anything else the caller can see. Without a
     model this is an unknown call, which may write through everything it can reach - and because
     [~ScopedAStatus] releases on every scope exit, that unknown call lands in ordinary code all
     the time. Saying "no effect" keeps those facts.

     It deliberately does NOT invalidate the status: that would be the more faithful model, but it
     would make this commit add use-after-free reports rather than remove false positives. *)
  let delete : model =
    let open DSL.Syntax in
    start_named_model "AStatus_delete" @@ fun () -> ret ()
end

(** [android::binder::Status], the C++ status the AIDL C++ backend returns.

    Unlike {!NdkStatus} this class has real fields and inline accessors - [isOk] is
    [mException == EX_NONE] and the callers read [mException] and [mErrorCode] directly - so there
    is nothing to model on the reading side. What is missing is the writing side: every factory and
    the private two-argument constructor are defined in libbinder, so a status arrives with its
    fields unwritten and every check on it decides nothing.

    These models therefore write the class's OWN fields rather than fields of their own invention,
    and the existing inline accessors then produce the right answers by themselves. [mMessage] is
    left alone: the analysis has no use for the text, and writing a string field a factory may not
    have set would claim more than is known. *)
module BinderStatus = struct
  let status_type =
    Typ.CppClass
      { name= QualifiedCppName.of_qual_string "android::binder::Status"
      ; template_spec_info= NoTemplate
      ; is_union= false }


  let exception_field = Fieldname.make status_type "mException"

  let error_code_field = Fieldname.make status_type "mErrorCode"

  (* Status::Exception *)
  let ex_none = 0

  let ex_service_specific = -8

  let ex_transaction_failed = -129

  (* android::status_t; FAILED_TRANSACTION is UNKNOWN_ERROR + 2 *)
  let status_ok = 0

  let failed_transaction = -2147483646

  (* A factory returns by value, so the frontend hands it the object to fill as the last actual and
     these models write through that, the way [std::make_error_code] is modelled. *)
  let write ~exception_code ~error_code result =
    let open DSL.Syntax in
    store_field ~ref:result exception_field exception_code
    @@> store_field ~ref:result error_code_field error_code


  let write_consts ~exception_code ~error_code result =
    let open DSL.Syntax in
    let* ex = int exception_code in
    let* err = int error_code in
    write ~exception_code:ex ~error_code:err result


  let ok result : model =
    let open DSL.Syntax in
    start_named_model "android::binder::Status::ok"
    @@ fun () ->
    let result = to_aval result in
    write_consts ~exception_code:ex_none ~error_code:status_ok result


  (* libbinder special-cases exactly one code: a status built as [EX_TRANSACTION_FAILED] carries
     [FAILED_TRANSACTION] as its error code, so [transactionError()] hands that back rather than
     [OK]. Every other code stores no error code. *)
  let from_exception_code exception_code result : model =
    let open DSL.Syntax in
    start_named_model "android::binder::Status::fromExceptionCode"
    @@ fun () ->
    let exception_code = to_aval exception_code in
    let result = to_aval result in
    disj
      [ ( prune_eq_int exception_code (IntLit.of_int ex_transaction_failed)
        @@>
        let* failed = int failed_transaction in
        write ~exception_code ~error_code:failed result )
      ; ( prune_ne_int exception_code (IntLit.of_int ex_transaction_failed)
        @@>
        let* zero = int status_ok in
        write ~exception_code ~error_code:zero result ) ]


  let from_service_specific_error error_code result : model =
    let open DSL.Syntax in
    start_named_model "android::binder::Status::fromServiceSpecificError"
    @@ fun () ->
    let error_code = to_aval error_code in
    let result = to_aval result in
    let* ex = int ex_service_specific in
    write ~exception_code:ex ~error_code result


  (* [setFromStatusT] is two-way and keeps the status verbatim as the error code:
     [mException = status == NO_ERROR ? EX_NONE : EX_TRANSACTION_FAILED; mErrorCode = status].
     There is no case for any particular status value, so every non-OK status - including
     [UNEXPECTED_NULL] - is a failed transaction that still hands its status back through
     [transactionError()]. *)
  let from_status_t status result : model =
    let open DSL.Syntax in
    start_named_model "android::binder::Status::fromStatusT"
    @@ fun () ->
    let status = to_aval status in
    let result = to_aval result in
    disj
      [ ( prune_eq_int status (IntLit.of_int status_ok)
        @@>
        let* none = int ex_none in
        write ~exception_code:none ~error_code:status result )
      ; ( prune_ne_int status (IntLit.of_int status_ok)
        @@>
        let* failed = int ex_transaction_failed in
        write ~exception_code:failed ~error_code:status result ) ]
end

(** [android::hardware::details::return_status], the base of the HIDL [Return<T>].

    A [Return<T>] carries a transport status that the caller is required to look at. Its destructor
    enforces that: an unchecked return whose transport failed calls [LOG(FATAL)] and the process
    dies, so code placed after the destructor runs only when the call succeeded or was checked.
    Converting a [Return<T>] to its value is the same bargain - it aborts when the transport failed.

    The destructor, [assertOk], [onValueRetrieval] and the move assignment all live in libhidlbase,
    so Infer sees only their declarations and the abort is invisible: every status check stays
    undecided and the code the abort was protecting is reported against a path that cannot happen.
    These models supply the missing aborts by making the dying path unreachable.

    Nothing on the reading side needs a model. [isOk], [isOkUnchecked] and [isDeadObject] are inline
    in the header, so they already read [mStatus] and write [mCheckedStatus] themselves; these
    models therefore read the class's OWN fields and agree with the inline accessors by construction
    rather than by coincidence. *)
module HidlReturn = struct
  let return_status_type =
    Typ.CppClass
      { name= QualifiedCppName.of_qual_string "android::hardware::details::return_status"
      ; template_spec_info= NoTemplate
      ; is_union= false }


  let status_type =
    Typ.CppClass
      { name= QualifiedCppName.of_qual_string "android::hardware::Status"
      ; template_spec_info= NoTemplate
      ; is_union= false }


  let checked_field = Fieldname.make return_status_type "mCheckedStatus"

  let status_field = Fieldname.make return_status_type "mStatus"

  let exception_field = Fieldname.make status_type "mException"

  let ex_none = 0

  (* [mStatus] is an embedded object rather than a pointer, so reaching the exception is a field
     access that is NOT dereferenced followed by one that is - exactly the shape the inline
     [isOkUnchecked] produces. Reading with [no_access] records no validity requirement: the
     receiver of a destructor is live, and demanding more here would make these models add reports
     instead of removing them. *)
  let read_exception this =
    let open DSL.Syntax in
    let* status = load_access ~no_access:true ~deref:false this (FieldAccess status_field) in
    load_access ~no_access:true status (FieldAccess exception_field)


  let read_checked this =
    let open DSL.Syntax in
    load_access ~no_access:true this (FieldAccess checked_field)


  (* [LOG(FATAL)] does not return, so the failing branch simply does not exist for whatever follows *)
  let abort_unless_ok this =
    let open DSL.Syntax in
    let* exception_code = read_exception this in
    disj
      [ prune_eq_int exception_code (IntLit.of_int ex_none) @@> ret ()
      ; prune_ne_int exception_code (IntLit.of_int ex_none) @@> unreachable ]


  (* [~return_status] aborts only when the status was never checked AND the transport failed, so a
     caller that did check keeps both branches - that is what stops this from deciding everything *)
  let destructor this : model =
    let open DSL.Syntax in
    start_named_model "android::hardware::details::return_status::~return_status"
    @@ fun () ->
    let this = to_aval this in
    let* checked = read_checked this in
    disj [prune_ne_zero checked @@> ret (); prune_eq_zero checked @@> abort_unless_ok this]


  let assert_ok ~desc this : model =
    let open DSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let this = to_aval this in
    abort_unless_ok this


  (** A transport call hands back a return it has just built, so its checked flag is false from the
      member initialiser. That one fact is what the destructor is missing: without it the flag is
      unconstrained, the "already checked" case stays feasible and the abort can never be proved.

      The status itself is deliberately left unknown - whether the transport succeeded is exactly
      what the caller still has to decide. *)
  let returns_a_fresh_unchecked_status result : model =
    let open DSL.Syntax in
    start_named_model "a HIDL interface call returns a freshly constructed return_status"
    @@ fun () ->
    let result = to_aval result in
    let* unchecked = int 0 in
    store_field ~ref:result checked_field unchecked


  (** A model REPLACES the call it matches, so the claim above may only be made about a method the
      program has no body for. A generated interface carries defined methods too - the static
      [castFrom], and defaulted helpers - and claiming a freshly built return for one of those would
      discard whatever its body established.

      A static never reaches here at all: the matchers require the first actual to BE the interface,
      and a static has no receiver. A defined instance method does, and then the model steps aside
      and analyses the real body, exactly as Pulse would have without it. Writing an unknown effect
      instead would not be enough: the call would still have been displaced, and the body's facts
      lost with it. *)
  let fresh_return actuals (result : _ FuncArg.t) : model =
   fun ({callee_procname; analysis_data; path; location; ret; call_flags} as model_data) astate
       non_disj ->
    let has_a_body =
      Option.exists (Attributes.load callee_procname) ~f:(fun attrs ->
          attrs.ProcAttributes.is_defined )
    in
    if has_a_body then
      let actuals =
        List.map actuals ~f:(fun {FuncArg.arg_payload; typ} ->
            (PulseValueOrigin.addr_hist arg_payload, typ) )
      in
      let astates, non_disj, _, _ =
        PulseCallOperations.call analysis_data path location callee_procname ~ret ~actuals
          ~formals_opt:None PulseOperations.ResolvedCall call_flags astate non_disj
      in
      (astates, non_disj)
    else returns_a_fresh_unchecked_status result.FuncArg.arg_payload model_data astate non_disj


  let write_exception obj value =
    let open DSL.Syntax in
    let* status = load_access ~no_access:true ~deref:false obj (FieldAccess status_field) in
    store_field ~ref:status exception_field value


  (* [operator=(return_status&&)] first makes the destination give up its own unchecked status -
     the same abort the destructor would have done - and then SWAPS the status and the checked
     flag with the source. The swap is the part that matters: the moved-from object is left
     holding the destination's old state, which is why destroying it does not abort. *)
  let move_assign this other : model =
    let open DSL.Syntax in
    start_named_model "android::hardware::details::return_status::operator=(return_status&&)"
    @@ fun () ->
    let this = to_aval this in
    let other = to_aval other in
    let* this_checked = read_checked this in
    let* () =
      disj
        [prune_ne_zero this_checked @@> ret (); prune_eq_zero this_checked @@> abort_unless_ok this]
    in
    let* this_exception = read_exception this in
    let* other_exception = read_exception other in
    let* other_checked = read_checked other in
    write_exception this other_exception
    @@> write_exception other this_exception
    @@> store_field ~ref:this checked_field other_checked
    @@> store_field ~ref:other checked_field this_checked
    @@> assign_ret this
end

(** The methods of an NDK AIDL interface, [ndk::ICInterface], and of the classes implementing it.

    A transport method returns an [ndk::ScopedAStatus] by value, and every status the generated code
    hands back is built by an [AStatus_*] factory, which does not return null: an implementation
    returning a null status would crash the generated stub that writes it to the reply. When the
    caller cannot see the method's body - a pure virtual interface method, or an implementation
    defined in another file - the call is unknown and the status it hands back is unconstrained, so
    a failure path that describes the status passes null to the [_Nonnull] accessors as far as the
    analysis can tell.

    So such a call keeps every effect of an unknown call, its out-parameters included, and then
    hands back a fresh non-null [AStatus]. Whether the call succeeded is left unknown. A method with
    a body is analysed as it is. *)
module NdkInterface = struct
  let scoped_astatus =
    Typ.CppClass
      { name= QualifiedCppName.of_qual_string "ndk::ScopedAStatus"
      ; template_spec_info= NoTemplate
      ; is_union= false }


  let has_qual_name qual_name (name : Typ.Name.t) =
    String.equal (QualifiedCppName.to_qual_string (Typ.Name.qual_name name)) qual_name


  (** [ndk::ICInterface], and the class templates every generated stub and proxy derives from:
      [ndk::BnCInterface<I>] and [ndk::BpCInterface<I>] override methods of [ndk::ICInterface], so
      they derive from it whatever [I] is. These are checked by name because the type environment of
      a file need not have them: the frontend records only the names of a class's bases, and a base
      whose header is not translated is never added. *)
  let is_ndk_interface_base (name : Typ.Name.t) =
    match name with
    | CppClass {name= qual_name; template_spec_info} -> (
      match (QualifiedCppName.to_qual_string qual_name, template_spec_info) with
      | "ndk::ICInterface", NoTemplate | ("ndk::BnCInterface" | "ndk::BpCInterface"), Template _ ->
          true
      | _ ->
          false )
    | _ ->
        false


  let rec derives_from_icinterface tenv ~visited name =
    is_ndk_interface_base name
    || (not (Typ.Name.Set.mem name visited))
       &&
       match Tenv.lookup tenv name with
       | Some {Struct.supers} ->
           let visited = Typ.Name.Set.add name visited in
           List.exists supers ~f:(derives_from_icinterface tenv ~visited)
       | None ->
           false


  let is_scoped_astatus_pointer (typ : Typ.t) =
    match typ.desc with
    | Tptr ({desc= Tstruct name}, _) ->
        has_qual_name "ndk::ScopedAStatus" name
    | _ ->
        false


  (** a virtual instance method without a body, of a class that is or implements an NDK interface,
      returning an [ndk::ScopedAStatus] through the return parameter the frontend adds *)
  let is_status_call (tenv, (proc_name : Procname.t)) _ =
    match proc_name with
    | ObjC_Cpp {kind= CPPMethod _; class_name} ->
        Option.exists (Attributes.load proc_name)
          ~f:(fun
              ({is_defined; is_cpp_virtual; clang_method_kind; has_added_return_param; formals} :
                ProcAttributes.t )
            ->
            (not is_defined) && is_cpp_virtual
            && ClangMethodKind.equal clang_method_kind CPP_INSTANCE
            && has_added_return_param
            && Option.exists (List.last formals) ~f:(fun (_, typ, _) ->
                is_scoped_astatus_pointer typ )
            && derives_from_icinterface tenv ~visited:Typ.Name.Set.empty class_name )
    | _ ->
        false


  (** the pointer an [ndk::ScopedAStatus] owns, named after the class that declares it: the SDK
      declares it in a base class, whose accessors read it under that name, and the frontend copies
      it into [ndk::ScopedAStatus]'s fields with that name *)
  let status_field tenv =
    Tenv.lookup tenv scoped_astatus
    |> Option.bind ~f:(fun {Struct.fields} ->
        List.find_map fields ~f:(fun ({name} : Struct.field) ->
            Option.some_if (String.equal (Fieldname.get_field_name name) "mT") name ) )


  let fresh_status args : model =
    let open DSL.Syntax in
    start_named_model "an NDK AIDL interface call returns a status built by a factory"
    @@ fun () ->
    let* () =
      lift_to_monad
        (lift_model
           (PulseModelsImport.Basic.skipped_known_call (PulseValueOrigin.addr_hist_args args)) )
    in
    match List.last args with
    | Some {FuncArg.arg_payload= result} -> (
        let* {analysis_data= {tenv}} = get_data in
        match status_field tenv with
        | Some status_field ->
            let* status = fresh () in
            prune_ne_zero status @@> store_field ~ref:(to_aval result) status_field status
        | None ->
            ret () )
    | None ->
        ret ()
end

(* A HIDL interface is generated as [android::hardware::<package>::V<major>_<minor>::I<Name>] and
   its methods are pure virtual, so there is no body for a model to displace. The concrete classes
   generated alongside it - [BpHw...], [BnHw...], [Bs...] - are deliberately NOT matched: those DO
   have bodies in a capture, and a model replacing one would discard the analysis of everything it
   does. *)
let is_hidl_version _ name =
  String.length name >= 2
  && Char.equal name.[0] 'V'
  && String.for_all (String.drop_prefix name 1) ~f:(fun c -> Char.is_digit c || Char.equal c '_')


let is_hidl_interface _ name = String.length name >= 2 && Char.equal name.[0] 'I'

let any_component _ (_ : string) = true

let matchers : matcher list =
  let open ProcnameDispatcher.Call in
  (* The return is handed to the callee as the last actual, and requiring its TYPE here rather
     than testing it inside the model is what keeps this safe: an interface method that returns
     anything else simply does not match, and is analysed exactly as it is today. HIDL methods
     take few parameters, so the arities are enumerated; a longer one is a missed model, never a
     wrong one.

     The RECEIVER's type is required for the same reason, and it is what keeps a static method off
     these matchers: a transport call is dispatched on an interface, while a static has no
     receiver, so its first actual is an ordinary parameter of some other type. Every actual is
     captured rather than eaten because the model needs them all - a method that turns out to have
     a body is handed back to the ordinary analysis, which needs its arguments. *)
  let hidl_return () = -"android" &:: "hardware" &:: "Return" in
  let hidl_iface1 () =
    -"android" &:: "hardware" &::+ any_component &::+ is_hidl_version &::+ is_hidl_interface
  in
  let hidl_iface2 () =
    -"android" &:: "hardware" &::+ any_component &::+ any_component &::+ is_hidl_version
    &::+ is_hidl_interface
  in
  [ +NdkInterface.is_status_call &::.*++> NdkInterface.fresh_status
  ; -"AStatus_newOk" <>--> NdkStatus.new_ok
  ; -"AStatus_fromExceptionCode" <>$ capt_arg_payload $--> NdkStatus.from_exception_code
  ; -"AStatus_fromExceptionCodeWithMessage"
    <>$ capt_arg_payload $+ any_arg $--> NdkStatus.from_exception_code
  ; -"AStatus_fromServiceSpecificError"
    <>$ capt_arg_payload $--> NdkStatus.from_service_specific_error
  ; -"AStatus_fromServiceSpecificErrorWithMessage"
    <>$ capt_arg_payload $+ any_arg $--> NdkStatus.from_service_specific_error
  ; -"AStatus_fromStatus" <>$ capt_arg_payload $--> NdkStatus.from_status
  ; -"AStatus_isOk" <>$ capt_arg_payload $--> NdkStatus.is_ok
  ; -"AStatus_getExceptionCode" <>$ capt_arg_payload
    $--> NdkStatus.get_field ~desc:"AStatus_getExceptionCode" NdkStatus.exception_field
  ; -"AStatus_getServiceSpecificError"
    <>$ capt_arg_payload
    $--> NdkStatus.get_field ~desc:"AStatus_getServiceSpecificError"
           NdkStatus.service_specific_field
  ; -"AStatus_getStatus" <>$ capt_arg_payload
    $--> NdkStatus.get_field ~desc:"AStatus_getStatus" NdkStatus.status_field
  ; -"AStatus_delete" <>$ any_arg $--> NdkStatus.delete
    (* the object a factory returns by value is the last actual *)
  ; -"android" &:: "binder" &:: "Status" &:: "ok" <>$ capt_arg_payload $--> BinderStatus.ok
  ; -"android" &:: "binder" &:: "Status" &:: "fromExceptionCode" <>$ capt_arg_payload
    $+ capt_arg_payload $--> BinderStatus.from_exception_code
  ; -"android" &:: "binder" &:: "Status" &:: "fromExceptionCode" <>$ capt_arg_payload $+ any_arg
    $+ capt_arg_payload $--> BinderStatus.from_exception_code
  ; -"android" &:: "binder" &:: "Status" &:: "fromServiceSpecificError" <>$ capt_arg_payload
    $+ capt_arg_payload $--> BinderStatus.from_service_specific_error
  ; -"android" &:: "binder" &:: "Status" &:: "fromServiceSpecificError" <>$ capt_arg_payload
    $+ any_arg $+ capt_arg_payload $--> BinderStatus.from_service_specific_error
  ; -"android" &:: "binder" &:: "Status" &:: "fromStatusT" <>$ capt_arg_payload $+ capt_arg_payload
    $--> BinderStatus.from_status_t
    (* the destructor Infer actually calls is the inner one it splits out *)
  ; -"android" &:: "hardware" &:: "details" &:: "return_status"
    &:: "__infer_inner_destructor_~return_status" <>$ capt_arg_payload
    $+...$--> HidlReturn.destructor
  ; -"android" &:: "hardware" &:: "details" &:: "return_status" &:: "~return_status"
    <>$ capt_arg_payload $+...$--> HidlReturn.destructor
  ; -"android" &:: "hardware" &:: "details" &:: "return_status" &:: "assertOk" <>$ capt_arg_payload
    $+...$--> HidlReturn.assert_ok ~desc:"android::hardware::details::return_status::assertOk"
  ; -"android" &:: "hardware" &:: "details" &:: "return_status" &:: "onValueRetrieval"
    <>$ capt_arg_payload
    $+...$--> HidlReturn.assert_ok
                ~desc:"android::hardware::details::return_status::onValueRetrieval"
  ; -"android" &:: "hardware" &:: "details" &:: "return_status" &:: "operator=" <>$ capt_arg_payload
    $+ capt_arg_payload $--> HidlReturn.move_assign
    (* one-component package, e.g. android::hardware::sensors::V1_0::ISensors *)
  ; ( -"android" &:: "hardware" &::+ any_component &::+ is_hidl_version &::+ is_hidl_interface
    &::+ any_component
    <>$ capt_arg_of_typ (hidl_iface1 ())
    $+ capt_arg_of_typ (hidl_return ())
    $--> fun this r -> HidlReturn.fresh_return [this; r] r )
  ; ( -"android" &:: "hardware" &::+ any_component &::+ is_hidl_version &::+ is_hidl_interface
    &::+ any_component
    <>$ capt_arg_of_typ (hidl_iface1 ())
    $+ capt_arg
    $+ capt_arg_of_typ (hidl_return ())
    $--> fun this a1 r -> HidlReturn.fresh_return [this; a1; r] r )
  ; ( -"android" &:: "hardware" &::+ any_component &::+ is_hidl_version &::+ is_hidl_interface
    &::+ any_component
    <>$ capt_arg_of_typ (hidl_iface1 ())
    $+ capt_arg $+ capt_arg
    $+ capt_arg_of_typ (hidl_return ())
    $--> fun this a1 a2 r -> HidlReturn.fresh_return [this; a1; a2; r] r )
  ; ( -"android" &:: "hardware" &::+ any_component &::+ is_hidl_version &::+ is_hidl_interface
    &::+ any_component
    <>$ capt_arg_of_typ (hidl_iface1 ())
    $+ capt_arg $+ capt_arg $+ capt_arg
    $+ capt_arg_of_typ (hidl_return ())
    $--> fun this a1 a2 a3 r -> HidlReturn.fresh_return [this; a1; a2; a3; r] r )
  ; ( -"android" &:: "hardware" &::+ any_component &::+ is_hidl_version &::+ is_hidl_interface
    &::+ any_component
    <>$ capt_arg_of_typ (hidl_iface1 ())
    $+ capt_arg $+ capt_arg $+ capt_arg $+ capt_arg
    $+ capt_arg_of_typ (hidl_return ())
    $--> fun this a1 a2 a3 a4 r -> HidlReturn.fresh_return [this; a1; a2; a3; a4; r] r )
    (* two-component package, e.g. android::hardware::graphics::composer::V2_1::IComposer *)
  ; ( -"android" &:: "hardware" &::+ any_component &::+ any_component &::+ is_hidl_version
    &::+ is_hidl_interface &::+ any_component
    <>$ capt_arg_of_typ (hidl_iface2 ())
    $+ capt_arg_of_typ (hidl_return ())
    $--> fun this r -> HidlReturn.fresh_return [this; r] r )
  ; ( -"android" &:: "hardware" &::+ any_component &::+ any_component &::+ is_hidl_version
    &::+ is_hidl_interface &::+ any_component
    <>$ capt_arg_of_typ (hidl_iface2 ())
    $+ capt_arg
    $+ capt_arg_of_typ (hidl_return ())
    $--> fun this a1 r -> HidlReturn.fresh_return [this; a1; r] r )
  ; ( -"android" &:: "hardware" &::+ any_component &::+ any_component &::+ is_hidl_version
    &::+ is_hidl_interface &::+ any_component
    <>$ capt_arg_of_typ (hidl_iface2 ())
    $+ capt_arg $+ capt_arg
    $+ capt_arg_of_typ (hidl_return ())
    $--> fun this a1 a2 r -> HidlReturn.fresh_return [this; a1; a2; r] r )
  ; ( -"android" &:: "hardware" &::+ any_component &::+ any_component &::+ is_hidl_version
    &::+ is_hidl_interface &::+ any_component
    <>$ capt_arg_of_typ (hidl_iface2 ())
    $+ capt_arg $+ capt_arg $+ capt_arg
    $+ capt_arg_of_typ (hidl_return ())
    $--> fun this a1 a2 a3 r -> HidlReturn.fresh_return [this; a1; a2; a3; r] r )
  ; ( -"android" &:: "hardware" &::+ any_component &::+ any_component &::+ is_hidl_version
    &::+ is_hidl_interface &::+ any_component
    <>$ capt_arg_of_typ (hidl_iface2 ())
    $+ capt_arg $+ capt_arg $+ capt_arg $+ capt_arg
    $+ capt_arg_of_typ (hidl_return ())
    $--> fun this a1 a2 a3 a4 r -> HidlReturn.fresh_return [this; a1; a2; a3; a4; r] r ) ]
