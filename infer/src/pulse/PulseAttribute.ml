(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd
module F = Format
module L = Logging
module AbstractValue = PulseAbstractValue
module CallEvent = PulseCallEvent
module ConfigName = FbPulseConfigName
module DecompilerExpr = PulseDecompilerExpr
module Invalidation = PulseInvalidation
module TaintConfig = PulseTaintConfig
module TaintItem = PulseTaintItem
module Timestamp = PulseTimestamp
module Trace = PulseTrace
module ValueHistory = PulseValueHistory

module Attribute = struct
  type allocator =
    | CMalloc
    | CustomMalloc of Procname.t
    | CRealloc
    | CustomRealloc of Procname.t
    | CppNew
    | CppNewArray
    | JavaResource of JavaClassName.t
    | CSharpResource of CSharpClassName.t
    | ObjCAlloc
    | SwiftAlloc
    | HackBuilderResource of HackClassName.t
    | Awaitable (* used for Hack and Python *)
    | FileDescriptor of Procname.t
  [@@deriving compare, equal, yojson_of]

  let pp_allocator fmt = function
    | CMalloc ->
        F.fprintf fmt "malloc"
    | CustomMalloc proc_name ->
        F.fprintf fmt "%a (custom malloc)" Procname.pp proc_name
    | CRealloc ->
        F.fprintf fmt "realloc"
    | CustomRealloc proc_name ->
        F.fprintf fmt "%a (custom realloc)" Procname.pp proc_name
    | CppNew ->
        F.fprintf fmt "new"
    | CppNewArray ->
        F.fprintf fmt "new[]"
    | JavaResource class_name ->
        F.fprintf fmt "java resource %a" JavaClassName.pp class_name
    | CSharpResource class_name ->
        F.fprintf fmt "csharp resource %a" CSharpClassName.pp class_name
    | ObjCAlloc | SwiftAlloc ->
        F.fprintf fmt "alloc"
    | HackBuilderResource class_name ->
        F.fprintf fmt "hack builder %a" HackClassName.pp class_name
    | Awaitable ->
        F.fprintf fmt "awaitable"
    | FileDescriptor _ ->
        F.pp_print_string fmt "file descriptor"


  type taint_in = {v: AbstractValue.t; history: (ValueHistory.t[@ignore])}
  [@@deriving compare, equal]

  let pp_taint_in fmt {v; history} =
    let pp_history fmt =
      if Config.debug_level_analysis >= 3 then F.fprintf fmt "; history= %a" ValueHistory.pp history
    in
    F.fprintf fmt "{@[v= %a%t@]}" AbstractValue.pp v pp_history


  module Tainted = struct
    type t =
      { source: TaintItem.t
      ; time_trace: Timestamp.trace
      ; hist: ValueHistory.t
      ; intra_procedural_only: bool }
    [@@deriving compare, equal]

    let pp fmt {source; hist; time_trace; intra_procedural_only} =
      F.fprintf fmt "(%a, %a, %b, t=%a)" TaintItem.pp source ValueHistory.pp hist
        intra_procedural_only Timestamp.pp_trace time_trace
  end

  module TaintedSet = PrettyPrintable.MakePPSet (Tainted)

  module TaintSink = struct
    type t = {sink: TaintItem.value_tuple; time: Timestamp.t; trace: Trace.t}
    [@@deriving compare, equal]

    let pp fmt {time; sink; trace} =
      F.fprintf fmt "(%a, t=%d)"
        (Trace.pp ~pp_immediate:(fun fmt -> TaintItem.pp_value_tuple_debug fmt sink))
        trace
        (time :> int)
  end

  module TaintSinkMap = PrettyPrintable.MakePPMap (TaintConfig.Kind)

  module TaintSanitized = struct
    type t = {sanitizer: TaintItem.t; time_trace: Timestamp.trace; trace: Trace.t}
    [@@deriving compare, equal]

    let pp fmt {sanitizer; time_trace; trace} =
      F.fprintf fmt "(%a, t=%a)"
        (Trace.pp ~pp_immediate:(fun fmt -> TaintItem.pp fmt sanitizer))
        trace Timestamp.pp_trace time_trace
  end

  module TaintSanitizedSet = PrettyPrintable.MakePPSet (TaintSanitized)

  type taint_propagation_reason = InternalModel | UnknownCall | UserConfig
  [@@deriving compare, equal, show {with_path= false}]

  module CopyOrigin = struct
    type assign_t = Normal | Thrift [@@deriving compare, equal, yojson_of]

    type t = CopyCtor | CopyAssignment of assign_t | CopyToOptional | CopyInGetDefault
    [@@deriving compare, equal, yojson_of]

    let pp fmt = function
      | CopyCtor ->
          F.fprintf fmt "copied"
      | CopyAssignment (Normal | Thrift) ->
          F.fprintf fmt "copy assigned"
      | CopyToOptional ->
          F.fprintf fmt "copied by Optional value construction"
      | CopyInGetDefault ->
          F.fprintf fmt "copied in `folly::get_default`"
  end

  module CopiedInto = struct
    type t =
      | IntoVar of {copied_var: Var.t}
      | IntoIntermediate of {copied_var: Var.t}
      | IntoField of {field: Fieldname.t}
    [@@deriving compare, equal, yojson_of]

    let pp fmt = function
      | IntoVar {copied_var} ->
          Var.pp fmt copied_var
      | IntoIntermediate {copied_var} ->
          F.fprintf fmt "intermediate(%a)" Var.pp copied_var
      | IntoField {field} ->
          Fieldname.pp fmt field


    let is_copied_into_var = function
      | IntoVar _ ->
          true
      | IntoIntermediate _ | IntoField _ ->
          false
  end

  module ConfigUsage = struct
    type t = ConfigName of ConfigName.t | StringParam of {v: AbstractValue.t; config_type: string}
    [@@deriving compare, equal]

    let pp f = function
      | ConfigName config ->
          ConfigName.pp f config
      | StringParam {v; config_type} ->
          F.fprintf f "%s.%a" config_type AbstractValue.pp v
  end

  (* Where a value that stands for a FAILURE came from. A checker that wants to say "the program
     crashed because this call failed" needs to know which call, and that the value means failure
     at all -- neither is recoverable from the value itself once it is just a zero.

     [source] has two cases by design even though only one is produced today. [NullableReturn] is
     a value a callee on the nullable-return list may return as null. [FailureOutcome] is the
     general failure contract that is still held, and it is named here so that adding it later
     extends a match rather than changing this type, its rank, and every summary with it. *)
  module FailureOrigin = struct
    type source = NullableReturn | FailureOutcome [@@deriving compare, equal, yojson_of]

    type t = {source: source; callee: Procname.t; location: Location.t}
    [@@deriving compare, equal, yojson_of]

    let pp_source f = function
      | NullableReturn ->
          F.pp_print_string f "nullable-return"
      | FailureOutcome ->
          F.pp_print_string f "failure-outcome"


    let pp f {source; callee; location} =
      F.fprintf f "%a from %a at %a" pp_source source Procname.pp callee Location.pp location
  end

  module FailureOriginSet = struct
    include PrettyPrintable.MakePPSet (FailureOrigin)

    (* A value can be the failure of at most a handful of calls before the set stops carrying
       information and starts costing summary size on every join. Capped rather than unbounded,
       and the cap is applied in ONE place so that the join and [Attributes.add] cannot disagree
       about what a union means. *)
    let max_origins = 4

    let union_capped set1 set2 =
      let u = union set1 set2 in
      if cardinal u <= max_origins then u
      else
        (* keep a deterministic subset: an arbitrary truncation would make summaries depend on
           iteration order *)
        fold
          (fun origin (acc, n) -> if n >= max_origins then (acc, n) else (add origin acc, n + 1))
          u (empty, 0)
        |> fst
  end

  module Builder = struct
    type t = Discardable | NonDiscardable [@@deriving compare, equal, show]
  end

  module UninitializedTyp = struct
    type t =
      | Value
      | Array of IntLit.t
      | Const of Fieldname.t
      | DictMissingKey of {dict: DecompilerExpr.t; key: Fieldname.t}
    [@@deriving compare, equal, yojson_of]

    let pp f = function
      | Value | Array _ ->
          F.pp_print_string f "value"
      | Const fld ->
          F.fprintf f "const(%a)" Fieldname.pp fld
      | DictMissingKey {dict; key} ->
          F.fprintf f "DictMissingKey(%a, %a)" DecompilerExpr.pp dict Fieldname.pp key
  end

  module ConstKeys = struct
    module Metadata = struct
      (** The metadata contains a timestamp and a trace. The trace is to construct a proper trace of
          an issue when reporting and the timestamp is to choose the firstly found issue when
          deduplicating the same missing key accesses. *)
      type t = Timestamp.t * Trace.t [@@deriving compare, equal]

      let pp fmt (timestamp, trace) =
        let pp_immediate fmt = F.pp_print_string fmt "immediate" in
        F.fprintf fmt "(%a, %a)" Timestamp.pp timestamp (Trace.pp ~pp_immediate) trace
    end

    include PrettyPrintable.MakePPMonoMap (Fieldname) (Metadata)

    let compare = compare Metadata.compare

    let equal = equal Metadata.equal

    let union =
      union (fun _ left right ->
          (if Timestamp.compare (fst left) (fst right) <= 0 then left else right) |> Option.some )


    let inter =
      merge (fun _ left right ->
          Option.both left right
          |> Option.bind ~f:(fun (md1, md2) -> Option.some_if (Metadata.equal md1 md2) md1) )
  end

  type lookup_key = KnownInteger of IntLit.t | SymbolicInteger of AbstractValue.t
  [@@deriving compare, equal, yojson_of]

  type t =
    | AddressOfCppTemporary of Var.t * ValueHistory.t
    | AddressOfStackVariable of Var.t * Location.t * ValueHistory.t
    | Allocated of allocator * Trace.t
    | AlwaysReachable
    | Closure of Procname.t
    | ConfigUsage of (ConfigUsage.t[@yojson.opaque])
    | ContentsOverwritten of ValueHistory.t
    | CopiedInto of CopiedInto.t
    | CopiedReturn of
        { source: AbstractValue.t
        ; is_const_ref: bool
        ; from: CopyOrigin.t
        ; copied_location: Location.t }
    | DerivedFrom of AbstractValue.t
    | DictContainConstKeys
    | DictReadConstKeys of (ConstKeys.t[@yojson.opaque])
    | EndOfCollection
    | GlobalInitializerCalled
    | HackBuilder of (Builder.t[@yojson.opaque])
    | HackConstinitCalled
    | InReportedRetainCycle
    | Initialized
    | Invalid of Invalidation.t * Trace.t
    | LastLookup of AbstractValue.t
    | MustBeAwaited
    | MustBeInitialized of Timestamp.t * Trace.t
    | MustBeNonNull of Timestamp.t * Trace.t * CallEvent.t * int
    | MustBeValid of Timestamp.t * Trace.t * Invalidation.must_be_valid_reason option
    | MustNotBeTainted of (TaintSink.t TaintSinkMap.t[@yojson.opaque])
    | JavaResourceReleased
    | CSharpResourceReleased
    | AwaitedAwaitable
    | PropagateTaintFrom of
        (taint_propagation_reason[@yojson.opaque]) * (taint_in list[@yojson.opaque])
      (* [v -> PropagateTaintFrom \[v1; ..; vn\]] does not
         retain [v1] to [vn], in fact they should be collected
         when they become unreachable *)
    | ReturnedFromUnknown of AbstractValue.t list
    (* [ret_v -> ReturnedFromUnknown \[v1; ..; vn\]] does not
         retain actuals [v1] to [vn] just like PropagateTaintFrom *)
    | SourceOriginOfCopy of {source: AbstractValue.t; is_unmovable_source: bool}
    | StaticType of Typ.Name.t
    | StdMoved
    | StdVectorErased of Trace.t
    | StdVectorReserve
    | Tainted of (TaintedSet.t[@yojson.opaque])
    | TaintSanitized of (TaintSanitizedSet.t[@yojson.opaque])
    | Uninitialized of UninitializedTyp.t
    | UnknownEffect of CallEvent.t * ValueHistory.t
    | UnreachableAt of Location.t
    | UsedAsBranchCond of Procname.t * Location.t * Trace.t
    | WrittenTo of Timestamp.t * Trace.t
    | LastLookupValue of {key: lookup_key; first_key: lookup_key option; known_present: bool}
    | StdVectorCapacity of IntLit.t option
    | AbsentFromContainer
    (* LAST ON PURPOSE: [to_rank] is the constructor's position, and a summary serialises its
       attributes in rank order, so inserting anywhere else renumbers existing attributes and
       rewrites every summary in the corpus without changing a thing. *)
    | OwnershipTransferred of CallEvent.t * ValueHistory.t
      (* [v -> OwnershipTransferred (call, hist)] records that [call] took over the
         obligation to release everything reachable from [v], so the procedure holding
         this attribute no longer has to. Unlike [UnknownEffect] it says nothing about
         the VALUES reachable from [v]: a callee can adopt a pointer it only ever reads,
         so the contents are not havoc'd and no write is recorded. *)
    | CppLifetimeBegun
      (* [v -> CppLifetimeBegun] records that a new C++ object's lifetime began in the
       storage at [v], e.g. by placement new, so a [CppDelete] left there by whoever
       occupied it before is stale. Clearing that invalidation is a REMOVAL, which a
       summary cannot express, so the removal is recorded as this positive attribute and
       the caller redoes it on its own state when it applies the summary. Dropped again
       by [invalidate]: whichever of the two happened last wins.
       ALSO LAST ON PURPOSE, for the rank reason above. *)
    | FileDescriptorOwnershipTransferred of CallEvent.t * ValueHistory.t
      (* An unknown constructor adopted this integral value's descriptor. Reapply the effect
         to descriptors in callers; a cast memory address keeps its allocation obligation.
         Appended to preserve existing attribute ranks. *)
    | FailureOutcome of (FailureOriginSet.t[@yojson.opaque])
      (* [v -> FailureOutcome origins] records that [v] is a value some call produced to mean
         FAILURE. Carried as a set because two paths that reach the same value can come from
         different calls, and the set is what a join has to union rather than drop.
         ALSO LAST ON PURPOSE, for the rank reason above. *)
    | AddressOfAllocatedBlock
      (* A newly computed cell address within a genuine C allocation, never a value loaded
         from the cell. Non-owning and post-only; appended to preserve existing ranks. *)
    | CopiedSomewhereUnseen
      (* Read out of an object by a copy that gave its destination unknown contents, so
         nothing records that the copy holds it. Post-only, payload-free; appended to
         preserve existing ranks. *)
    | MustNotBeEndOfCollection of Timestamp.t * Trace.t
      (* An iterator use requires a non-end value. Appended to preserve existing ranks and
         serialized attribute tags. *)
    | UnionStorageMember of AbstractValue.t
      (* [v -> UnionStorageMember u]: [v] addresses a part of the storage of the union object at
         [u], whose storage is modelled as a whole (see [BuiltinDecl.__infer_union_zero_storage]).
         Set as the parts are reached from [u]. Appended to preserve existing ranks. *)
    | UnionProjected
      (* the value of the cell at this address was read out of union storage known to be all zero
         bytes, the program did not store it there: a write to any part of the storage forgets it.
         On the cell, not on the zero, which other zeros share. Appended to preserve existing
         ranks. *)
    | UnionStorageReplaced
      (* the storage of the union object at this address, or of the union it is part of, was
         replaced as a whole in this procedure: what the precondition says of the old storage says
         nothing of the new one, and a caller applying the summary replaces the storage of its own
         object. Appended to preserve existing ranks. *)
    | WrittenAtOffset
      (* memory this address points into was written through an address computed from it by
         pointer arithmetic, eg a byte at an offset: that address is gone from the summary, so a
         caller learns of the write from this mark (see [UnionStorage]). Appended to preserve
         existing ranks. *)
  [@@deriving compare, equal, variants, yojson_of]

  type rank = int

  let to_rank = Variants.to_rank

  let file_descriptor_ownership_transferred_rank = Variants.filedescriptorownershiptransferred.rank

  let failure_outcome_rank = Variants.failureoutcome.rank

  let address_of_stack_variable_rank = Variants.addressofstackvariable.rank

  let allocated_rank = Variants.allocated.rank

  let always_reachable_rank = Variants.alwaysreachable.rank

  let closure_rank = Variants.closure.rank

  let config_usage_rank = Variants.configusage.rank

  let contents_overwritten_rank = Variants.contentsoverwritten.rank

  let copied_into_rank = Variants.copiedinto.rank

  let copied_return_rank = Variants.copiedreturn.rank

  let copy_origin_rank = Variants.sourceoriginofcopy.rank

  let cpp_lifetime_begun_rank = Variants.cpplifetimebegun.rank

  let union_storage_member_rank = Variants.unionstoragemember.rank

  let union_projected_rank = Variants.unionprojected.rank

  let union_storage_replaced_rank = Variants.unionstoragereplaced.rank

  let written_at_offset_rank = Variants.writtenatoffset.rank

  let dict_contain_const_keys_rank = Variants.dictcontainconstkeys.rank

  let dict_read_const_keys_rank = Variants.dictreadconstkeys.rank

  let end_of_collection_rank = Variants.endofcollection.rank

  let global_initializer_called_rank = Variants.globalinitializercalled.rank

  let hack_builder_rank = Variants.hackbuilder.rank

  let hack_constinit_called_rank = Variants.hackconstinitcalled.rank

  let in_reported_retain_cycle_rank = Variants.inreportedretaincycle.rank

  let initialized_rank = Variants.initialized.rank

  let invalid_rank = Variants.invalid.rank

  let java_resource_released_rank = Variants.javaresourcereleased.rank

  let derived_from_rank = Variants.derivedfrom.rank

  let last_lookup_rank = Variants.lastlookup.rank

  let last_lookup_value_rank = Variants.lastlookupvalue.rank

  let awaited_awaitable_rank = Variants.awaitedawaitable.rank

  let csharp_resource_released_rank = Variants.csharpresourcereleased.rank

  let must_be_awaited_rank = Variants.mustbeawaited.rank

  let must_be_initialized_rank = Variants.mustbeinitialized.rank

  let must_be_non_null_rank = Variants.mustbenonnull.rank

  let must_be_valid_rank = Variants.mustbevalid.rank

  let must_not_be_end_of_collection_rank = Variants.mustnotbeendofcollection.rank

  let must_not_be_tainted_rank = Variants.mustnotbetainted.rank

  let propagate_taint_from_rank = Variants.propagatetaintfrom.rank

  let returned_from_unknown = Variants.returnedfromunknown.rank

  let static_type_rank = Variants.statictype.rank

  let ownership_transferred_rank = Variants.ownershiptransferred.rank

  let std_moved_rank = Variants.stdmoved.rank

  let std_vector_erased_rank = Variants.stdvectorerased.rank

  let std_vector_capacity_rank = Variants.stdvectorcapacity.rank

  let std_vector_reserve_rank = Variants.stdvectorreserve.rank

  let taint_sanitized_rank = Variants.taintsanitized.rank

  let tainted_rank = Variants.tainted.rank

  let uninitialized_rank = Variants.uninitialized.rank

  let unknown_effect_rank = Variants.unknowneffect.rank

  let unreachable_at_rank = Variants.unreachableat.rank

  let used_as_branch_cond_rank = Variants.usedasbranchcond.rank

  let written_to_rank = Variants.writtento.rank

  let pp f attribute =
    let pp_string_if_debug string fmt =
      if Config.debug_level_analysis >= 3 then F.pp_print_string fmt string
    in
    match attribute with
    | AddressOfCppTemporary (var, history) ->
        F.fprintf f "t&%a (%a)" Var.pp var ValueHistory.pp history
    | AddressOfStackVariable (var, location, history) ->
        F.fprintf f "s&%a (%a) at %a" Var.pp var ValueHistory.pp history Location.pp location
    | Allocated (allocator, trace) ->
        F.fprintf f "Allocated%a"
          (Trace.pp ~pp_immediate:(pp_string_if_debug (F.asprintf "(%a)" pp_allocator allocator)))
          trace
    | AddressOfAllocatedBlock ->
        F.pp_print_string f "AddressOfAllocatedBlock"
    | CopiedSomewhereUnseen ->
        F.pp_print_string f "CopiedSomewhereUnseen"
    | AbsentFromContainer ->
        F.pp_print_string f "AbsentFromContainer"
    | AlwaysReachable ->
        F.pp_print_string f "AlwaysReachable"
    | CppLifetimeBegun ->
        F.pp_print_string f "CppLifetimeBegun"
    | UnionStorageMember root ->
        F.fprintf f "UnionStorageMember(%a)" AbstractValue.pp root
    | UnionProjected ->
        F.pp_print_string f "UnionProjected"
    | UnionStorageReplaced ->
        F.pp_print_string f "UnionStorageReplaced"
    | WrittenAtOffset ->
        F.pp_print_string f "WrittenAtOffset"
    | Closure pname ->
        Procname.pp f pname
    | ConfigUsage config ->
        F.fprintf f "ConfigUsage (%a)" ConfigUsage.pp config
    | ContentsOverwritten hist ->
        F.fprintf f "ContentsOverwritten(@[%a@])" ValueHistory.pp hist
    | CopiedInto copied_into ->
        CopiedInto.pp f copied_into
    | CopiedReturn {source; is_const_ref; from; copied_location} ->
        F.fprintf f "CopiedReturn (%a%t by %a at %a)" AbstractValue.pp source
          (fun f -> if is_const_ref then F.pp_print_string f ":const&")
          CopyOrigin.pp from Location.pp copied_location
    | DerivedFrom base ->
        F.fprintf f "DerivedFrom(%a)" AbstractValue.pp base
    | DictContainConstKeys ->
        F.pp_print_string f "DictContainConstKeys"
    | DictReadConstKeys keys ->
        F.fprintf f "DictReadConstKeys(@[%a@])" ConstKeys.pp keys
    | EndOfCollection ->
        F.pp_print_string f "EndOfCollection"
    | GlobalInitializerCalled ->
        F.pp_print_string f "GlobalInitializerCalled"
    | HackBuilder builderstate ->
        F.fprintf f "HackBuilder(%a)" Builder.pp builderstate
    | HackConstinitCalled ->
        F.pp_print_string f "HackConstinitCalled"
    | InReportedRetainCycle ->
        F.pp_print_string f "InReportedRetainCycle"
    | Initialized ->
        F.pp_print_string f "Initialized"
    | Invalid (invalidation, trace) ->
        F.fprintf f "Invalid %a"
          (Trace.pp ~pp_immediate:(fun fmt -> Invalidation.pp fmt invalidation))
          trace
    | LastLookup value ->
        F.fprintf f "LastLookup(%a)" AbstractValue.pp value
    | LastLookupValue {key; first_key; known_present} ->
        let pp_key f = function
          | KnownInteger value ->
              IntLit.pp f value
          | SymbolicInteger value ->
              AbstractValue.pp f value
        in
        F.fprintf f "LastLookupValue(%a, first=%a, present=%b)" pp_key key (Pp.option pp_key)
          first_key known_present
    | MustBeAwaited ->
        F.fprintf f "MustBeAwaited"
    | MustBeInitialized (timestamp, trace) ->
        F.fprintf f "MustBeInitialized(@[@[%a@],@;t=%d@])"
          (Trace.pp ~pp_immediate:(pp_string_if_debug "read"))
          trace
          (timestamp :> int)
    | MustBeNonNull (timestamp, trace, callee, position) ->
        F.fprintf f "MustBeNonNull(@[@[%a@],@;%a #%d,@;t=%d@])"
          (Trace.pp ~pp_immediate:(pp_string_if_debug "passed"))
          trace CallEvent.pp callee position
          (timestamp :> int)
    | MustBeValid (timestamp, trace, reason) ->
        F.fprintf f "MustBeValid(@[@[%a@],@;@[%a@],@;t=%d@])"
          (Trace.pp ~pp_immediate:(pp_string_if_debug "access"))
          trace Invalidation.pp_must_be_valid_reason reason
          (timestamp :> int)
    | MustNotBeTainted sinks ->
        F.fprintf f "MustNotBeTainted%a" (TaintSinkMap.pp ~pp_value:TaintSink.pp) sinks
    | MustNotBeEndOfCollection (timestamp, trace) ->
        F.fprintf f "MustNotBeEndOfCollection(@[@[%a@],@;t=%d@])"
          (Trace.pp ~pp_immediate:(pp_string_if_debug "access"))
          trace
          (timestamp :> int)
    | JavaResourceReleased ->
        F.pp_print_string f "Released"
    | CSharpResourceReleased ->
        F.pp_print_string f "Released"
    | AwaitedAwaitable ->
        F.pp_print_string f "Awaited"
    | PropagateTaintFrom (reason, taints_in) ->
        F.fprintf f "PropagateTaintFrom(%a, [%a])" pp_taint_propagation_reason reason
          (Pp.seq ~sep:";" pp_taint_in) taints_in
    | ReturnedFromUnknown values ->
        F.fprintf f "ReturnedFromUnknown([%a])" (Pp.seq ~sep:";" AbstractValue.pp) values
    | SourceOriginOfCopy {source; is_unmovable_source} ->
        F.fprintf f "copied of source %a" AbstractValue.pp source ;
        if is_unmovable_source then F.pp_print_string f " (unmovable)"
    | StaticType type_name ->
        F.fprintf f "StaticType %a" Typ.Name.pp type_name
    | StdMoved ->
        F.pp_print_string f "std::move()"
    | StdVectorErased trace ->
        F.fprintf f "StdVectorErased(@[%a@])"
          (Trace.pp ~pp_immediate:(pp_string_if_debug "erased"))
          trace
    | StdVectorCapacity capacity ->
        F.fprintf f "StdVectorCapacity(%a)" (Pp.option IntLit.pp) capacity
    | StdVectorReserve ->
        F.pp_print_string f "std::vector::reserve()"
    | Tainted tainted ->
        F.fprintf f "Tainted%a" TaintedSet.pp tainted
    | TaintSanitized taint_sanitized ->
        F.fprintf f "TaintedSanitized%a" TaintSanitizedSet.pp taint_sanitized
    | Uninitialized typ ->
        F.fprintf f "Uninitialized(%a)" UninitializedTyp.pp typ
    | FileDescriptorOwnershipTransferred (call, hist) ->
        F.fprintf f "FileDescriptorOwnershipTransferred(@[%a,@ %a)@]" CallEvent.pp call
          ValueHistory.pp hist
    | OwnershipTransferred (call, hist) ->
        F.fprintf f "OwnershipTransferred(@[%a,@ %a)@]" CallEvent.pp call ValueHistory.pp hist
    | UnknownEffect (call, hist) ->
        F.fprintf f "UnknownEffect(@[%a,@ %a)@]" CallEvent.pp call ValueHistory.pp hist
    | UnreachableAt location ->
        F.fprintf f "UnreachableAt(%a)" Location.pp location
    | FailureOutcome origins ->
        F.fprintf f "FailureOutcome(%a)" FailureOriginSet.pp origins
    | UsedAsBranchCond (pname, location, trace) ->
        F.fprintf f "UsedAsBranchCond(%a, %a, %a)" Procname.pp pname Location.pp location
          (Trace.pp ~pp_immediate:(pp_string_if_debug "used"))
          trace
    | WrittenTo (timestamp, trace) ->
        F.fprintf f "WrittenTo (%d, %a)"
          (timestamp :> int)
          (Trace.pp ~pp_immediate:(pp_string_if_debug "mutation"))
          trace


  let is_suitable_for_pre = function
    | DictReadConstKeys _
    | MustBeAwaited
    | MustBeNonNull _
    | MustBeValid _
    | MustNotBeEndOfCollection _
    | MustBeInitialized _
    | MustNotBeTainted _
    | UsedAsBranchCond _ ->
        true
    | FailureOutcome _
    (* a fact about what a call PRODUCED, so it says nothing about the caller's precondition *)
    | Invalid _
    | AbsentFromContainer
    | Allocated _
    | AddressOfAllocatedBlock
    | CopiedSomewhereUnseen
    | UnionStorageMember _
    | UnionProjected
    | UnionStorageReplaced
    | WrittenAtOffset
    | AddressOfCppTemporary _
    | AddressOfStackVariable _
    | AlwaysReachable
    | Closure _
    | ConfigUsage _
    | ContentsOverwritten _
    | CopiedInto _
    | CopiedReturn _
    | DerivedFrom _
    | DictContainConstKeys
    | EndOfCollection
    | GlobalInitializerCalled
    | HackConstinitCalled
    | InReportedRetainCycle
    | Initialized
    | JavaResourceReleased
    | LastLookup _
    | LastLookupValue _
    | CSharpResourceReleased
    | AwaitedAwaitable
    | HackBuilder _ (* TODO: right choice? Planning on doing on the outside in pulse call/return *)
    | PropagateTaintFrom _
    | ReturnedFromUnknown _
    | SourceOriginOfCopy _
    | StaticType _
    | StdMoved
    | StdVectorErased _
    | StdVectorCapacity _
    | StdVectorReserve
    | Tainted _
    | TaintSanitized _
    | Uninitialized _
    | FileDescriptorOwnershipTransferred _
    | OwnershipTransferred _
    | CppLifetimeBegun
    | UnknownEffect _
    | UnreachableAt _
    | WrittenTo _ ->
        false


  let is_suitable_for_pre_summary = is_suitable_for_pre

  let is_suitable_for_post = function
    | DictReadConstKeys _
    | Invalid (ComparedToNullInThisProcedure _, _)
    | MustBeAwaited
    | MustBeInitialized _
    | MustBeNonNull _
    | MustNotBeTainted _
    | MustBeValid _
    | MustNotBeEndOfCollection _
    | UnreachableAt _
    | UsedAsBranchCond _ ->
        false
    | FailureOutcome _
    | AbsentFromContainer
    | AddressOfCppTemporary _
    | AddressOfStackVariable _
    | Allocated _
    | AddressOfAllocatedBlock
    | CopiedSomewhereUnseen
    | UnionStorageMember _
    | UnionProjected
    | UnionStorageReplaced
    | WrittenAtOffset
    | AlwaysReachable
    | Closure _
    | ConfigUsage _
    | ContentsOverwritten _
    | CopiedInto _
    | CopiedReturn _
    | DerivedFrom _
    | DictContainConstKeys
    | EndOfCollection
    | GlobalInitializerCalled
    | HackConstinitCalled
    | InReportedRetainCycle
    | Initialized
    | Invalid _
    | JavaResourceReleased
    | LastLookup _
    | LastLookupValue _
    | CSharpResourceReleased
    | AwaitedAwaitable
    | HackBuilder _ (* TODO: right choice again? *)
    | PropagateTaintFrom _
    | ReturnedFromUnknown _
    | SourceOriginOfCopy _
    | StaticType _
    | StdMoved
    | StdVectorErased _
    | StdVectorCapacity _
    | StdVectorReserve
    | Tainted _
    | TaintSanitized _
    | Uninitialized _
    | FileDescriptorOwnershipTransferred _
    | OwnershipTransferred _
    | CppLifetimeBegun
    | UnknownEffect _
    | WrittenTo _ ->
        true


  let is_suitable_for_post_summary attr = is_suitable_for_post attr

  let make_suitable_for_summary attr =
    match attr with
    | CopiedInto _ | SourceOriginOfCopy _ ->
        None
    | Tainted tainted ->
        let tainted' =
          TaintedSet.filter (fun {intra_procedural_only} -> not intra_procedural_only) tainted
        in
        if TaintedSet.is_empty tainted' then None else Some (Tainted tainted')
    | AbsentFromContainer
    | AddressOfCppTemporary _
    | AddressOfStackVariable _
    | Allocated _
    | AddressOfAllocatedBlock
    | CopiedSomewhereUnseen
    | UnionStorageMember _
    | UnionProjected
    | UnionStorageReplaced
    | WrittenAtOffset
    | AlwaysReachable
    | Closure _
    | ConfigUsage _
    | ContentsOverwritten _
    | CopiedReturn _
    | CppLifetimeBegun
    | DerivedFrom _
    | DictContainConstKeys
    | DictReadConstKeys _
    | EndOfCollection
    | InReportedRetainCycle
    | Initialized
    | Invalid _
    | JavaResourceReleased
    | LastLookup _
    | LastLookupValue _
    | CSharpResourceReleased
    | AwaitedAwaitable
    | HackBuilder _
    | GlobalInitializerCalled
    | HackConstinitCalled
    | MustBeAwaited
    | MustBeInitialized _
    | MustBeNonNull _
    | MustBeValid _
    | MustNotBeEndOfCollection _
    | MustNotBeTainted _
    | PropagateTaintFrom _
    | ReturnedFromUnknown _
    | StaticType _
    | StdMoved
    | StdVectorErased _
    | StdVectorCapacity _
    | StdVectorReserve
    | TaintSanitized _
    | Uninitialized _
    | FileDescriptorOwnershipTransferred _
    | OwnershipTransferred _
    | UnknownEffect _
    | UnreachableAt _
    | UsedAsBranchCond _
    | FailureOutcome _
    | WrittenTo _ ->
        Some attr


  let add_call_and_subst subst timestamp proc_name call_location caller_history attr =
    let add_call_to_trace in_call =
      Trace.ViaCall {f= Call proc_name; location= call_location; history= caller_history; in_call}
    in
    let add_call_to_history in_call =
      ValueHistory.singleton (Call {f= Call proc_name; location= call_location; in_call; timestamp})
    in
    match attr with
    | Allocated (proc_name, trace) ->
        Allocated (proc_name, add_call_to_trace trace)
    | ConfigUsage (StringParam {v; config_type}) ->
        ConfigUsage (StringParam {v= subst v; config_type})
    | LastLookupValue {key; first_key; known_present} ->
        let subst_key key =
          match key with
          | KnownInteger _ ->
              key
          | SymbolicInteger value ->
              SymbolicInteger (subst value)
        in
        LastLookupValue
          {key= subst_key key; first_key= Option.map first_key ~f:subst_key; known_present}
    | ContentsOverwritten hist ->
        ContentsOverwritten (add_call_to_history hist)
    | CopiedReturn {source; is_const_ref; from; copied_location} ->
        CopiedReturn {source= subst source; is_const_ref; from; copied_location}
    | DerivedFrom base ->
        DerivedFrom (subst base)
    | UnionStorageMember root ->
        UnionStorageMember (subst root)
    | DictReadConstKeys const_keys ->
        DictReadConstKeys
          (ConstKeys.map
             (fun (_timestamp, trace) -> (timestamp, add_call_to_trace trace))
             const_keys )
    | InReportedRetainCycle ->
        InReportedRetainCycle
    | Invalid (invalidation, trace) ->
        Invalid (invalidation, add_call_to_trace trace)
    | MustBeNonNull (_timestamp, trace, callee, position) ->
        MustBeNonNull (timestamp, add_call_to_trace trace, callee, position)
    | MustBeValid (_timestamp, trace, reason) ->
        MustBeValid (timestamp, add_call_to_trace trace, reason)
    | MustNotBeEndOfCollection (_timestamp, trace) ->
        MustNotBeEndOfCollection (timestamp, add_call_to_trace trace)
    | MustBeInitialized (_timestamp, trace) ->
        MustBeInitialized (timestamp, add_call_to_trace trace)
    | MustNotBeTainted sinks ->
        let add_call_to_sink taint_sink =
          TaintSink.{taint_sink with trace= add_call_to_trace taint_sink.trace}
        in
        MustNotBeTainted (TaintSinkMap.map add_call_to_sink sinks)
    | PropagateTaintFrom (reason, taints_in) ->
        let add_propagation_event_to_history hist =
          let hist = add_call_to_history hist in
          let propagation_event = ValueHistory.TaintPropagated (call_location, timestamp) in
          ValueHistory.sequence propagation_event hist
        in
        PropagateTaintFrom
          ( reason
          , List.map taints_in ~f:(fun {v; history} ->
                {v= subst v; history= add_propagation_event_to_history history} ) )
    | ReturnedFromUnknown values ->
        ReturnedFromUnknown (List.map values ~f:subst)
    | Tainted tainted ->
        let add_call_to_tainted Tainted.{source; time_trace; hist; intra_procedural_only} =
          if intra_procedural_only then
            L.die InternalError "Unexpected attribute %a in the summary of %a" pp attr Procname.pp
              proc_name
          else
            Tainted.
              { source
              ; time_trace= Timestamp.add_to_trace time_trace timestamp
              ; hist= add_call_to_history hist
              ; intra_procedural_only }
        in
        Tainted (TaintedSet.map add_call_to_tainted tainted)
    | TaintSanitized taint_sanitized ->
        let add_call_to_taint_sanitized TaintSanitized.{sanitizer; time_trace; trace} =
          TaintSanitized.
            { sanitizer
            ; time_trace= Timestamp.add_to_trace time_trace timestamp
            ; trace= add_call_to_trace trace }
        in
        TaintSanitized (TaintSanitizedSet.map add_call_to_taint_sanitized taint_sanitized)
    | FileDescriptorOwnershipTransferred (call, hist) ->
        FileDescriptorOwnershipTransferred (call, add_call_to_history hist)
    | OwnershipTransferred (call, hist) ->
        OwnershipTransferred (call, add_call_to_history hist)
    | UnknownEffect (call, hist) ->
        UnknownEffect (call, add_call_to_history hist)
    | StdVectorErased trace ->
        StdVectorErased (add_call_to_trace trace)
    | WrittenTo (_timestamp, trace) ->
        WrittenTo (timestamp, add_call_to_trace trace)
    | CopiedInto _ | SourceOriginOfCopy _ ->
        L.die InternalError "Unexpected attribute %a in the summary of %a" pp attr Procname.pp
          proc_name
    | UsedAsBranchCond (pname, location, trace) ->
        UsedAsBranchCond (pname, location, add_call_to_trace trace)
    | ( AddressOfAllocatedBlock
      | CopiedSomewhereUnseen
      | UnionProjected
      | UnionStorageReplaced
      | WrittenAtOffset
      | AbsentFromContainer
      | AddressOfCppTemporary _
      | AddressOfStackVariable _
      | AlwaysReachable
      | Closure _
      | ConfigUsage (ConfigName _)
      | CppLifetimeBegun
      | CSharpResourceReleased
      | DictContainConstKeys
      | EndOfCollection
      | AwaitedAwaitable
      | HackBuilder _
      | GlobalInitializerCalled
      | HackConstinitCalled
      | Initialized
      | JavaResourceReleased
      | LastLookup _
      | MustBeAwaited
      | StaticType _
      | StdMoved
      | StdVectorCapacity _
      | StdVectorReserve
      | Uninitialized _
      | FailureOutcome _
      (* names the callee that produced the value, which a caller applying the summary does
         not change *)
      | UnreachableAt _ ) as attr ->
        attr


  let alloc_free_match allocator (invalidation : (Invalidation.t * Trace.t) option) is_released =
    match (allocator, invalidation) with
    | (CMalloc | CustomMalloc _ | CRealloc | CustomRealloc _), Some (CFree, _)
    | CppNew, Some (CppDelete, _)
    | CppNewArray, Some (CppDeleteArray, _)
    | ObjCAlloc, _
    | SwiftAlloc, _
    | FileDescriptor _, Some ((FClose _ | HandedOverToStream _), _) ->
        true
    | JavaResource _, _ | CSharpResource _, _ | HackBuilderResource _, _ | Awaitable, _ ->
        is_released
    | _ ->
        false


  let is_hack_resource allocator =
    match allocator with
    | Awaitable | HackBuilderResource _ ->
        true
    | CMalloc
    | CustomMalloc _
    | CRealloc
    | CustomRealloc _
    | CppNew
    | CppNewArray
    | ObjCAlloc
    | JavaResource _
    | CSharpResource _
    | FileDescriptor _
    | SwiftAlloc ->
        false


  let is_python_resource allocator =
    match allocator with
    | Awaitable ->
        true
    | HackBuilderResource _
    | CMalloc
    | CustomMalloc _
    | CRealloc
    | CustomRealloc _
    | CppNew
    | CppNewArray
    | ObjCAlloc
    | JavaResource _
    | CSharpResource _
    | FileDescriptor _
    | SwiftAlloc ->
        false


  let filter_unreachable subst f_keep attr =
    let filter_aux things ~get_addr ~set_addr =
      let module Hashtbl = Stdlib.Hashtbl in
      let to_keep = Hashtbl.create 32 in
      let filter_thing thing =
        let addr = get_addr thing in
        if f_keep addr then Hashtbl.replace to_keep thing ()
        else
          match AbstractValue.Map.find_opt addr subst with
          | Some subst_addrs ->
              AbstractValue.Set.iter
                (fun subst_addr ->
                  let thing' = set_addr subst_addr thing in
                  Hashtbl.replace to_keep thing' () )
                subst_addrs
          | None ->
              ()
      in
      List.iter things ~f:filter_thing ;
      if Hashtbl.length to_keep |> Int.equal 0 then None
      else Some (Hashtbl.to_seq_keys to_keep |> Stdlib.List.of_seq)
    in
    match attr with
    | ConfigUsage (StringParam {v= source})
    | CopiedReturn {source}
    | DerivedFrom source
    | UnionStorageMember source ->
        Option.some_if (f_keep source) attr
    | PropagateTaintFrom (reason, taints_in) ->
        filter_aux taints_in ~get_addr:(fun {v} -> v) ~set_addr:(fun v thing -> {thing with v})
        |> Option.map ~f:(fun taints_in -> PropagateTaintFrom (reason, taints_in))
    | ReturnedFromUnknown values ->
        filter_aux values ~get_addr:Fn.id ~set_addr:(fun v _ -> v)
        |> Option.map ~f:(fun values -> ReturnedFromUnknown values)
    | MustNotBeTainted sinks when TaintSinkMap.is_empty sinks ->
        L.die InternalError "Unexpected attribute %a." pp attr
    | Tainted set when TaintedSet.is_empty set ->
        L.die InternalError "Unexpected attribute %a." pp attr
    | TaintSanitized set when TaintSanitizedSet.is_empty set ->
        L.die InternalError "Unexpected attribute %a." pp attr
    | ( AbsentFromContainer
      | AddressOfCppTemporary _
      | AddressOfStackVariable _
      | Allocated _
      | AddressOfAllocatedBlock
      | CopiedSomewhereUnseen
      | UnionProjected
      | UnionStorageReplaced
      | WrittenAtOffset
      | AlwaysReachable
      | Closure _
      | ConfigUsage (ConfigName _)
      | ContentsOverwritten _
      | CopiedInto _
      | CppLifetimeBegun
      | CSharpResourceReleased
      | DictContainConstKeys
      | DictReadConstKeys _
      | EndOfCollection
      | AwaitedAwaitable
      | HackBuilder _
      | GlobalInitializerCalled
      | HackConstinitCalled
      | InReportedRetainCycle
      | Initialized
      | Invalid _
      | JavaResourceReleased
      | LastLookup _
      | LastLookupValue _
      | MustBeAwaited
      | MustBeInitialized _
      | MustBeNonNull _
      | MustBeValid _
      | MustNotBeEndOfCollection _
      | MustNotBeTainted _
      | SourceOriginOfCopy _
      | StaticType _
      | StdMoved
      | StdVectorErased _
      | StdVectorCapacity _
      | StdVectorReserve
      | Tainted _
      | TaintSanitized _
      | Uninitialized _
      | FileDescriptorOwnershipTransferred _
      | OwnershipTransferred _
      | UnknownEffect _
      | UnreachableAt _
      | UsedAsBranchCond _
      | FailureOutcome _
      | WrittenTo _ ) as attr ->
        Some attr


  let is_not_taint_related_attribute = function
    | MustNotBeTainted _ | PropagateTaintFrom _ | Tainted _ | TaintSanitized _ ->
        false
    | _ ->
        true
end

module Attributes = struct
  module Set = struct
    include PrettyPrintable.MakePPUniqRankSet (Int) (Attribute)

    let get_by_rank rank ~dest attrs = find_rank attrs rank |> Option.map ~f:dest

    let get_dict_read_const_keys attrs =
      get_by_rank Attribute.dict_read_const_keys_rank
        ~dest:(function[@warning "-partial-match"] DictReadConstKeys keys -> keys)
        attrs


    let get_tainted attrs =
      get_by_rank Attribute.tainted_rank
        ~dest:(function[@warning "-partial-match"] Tainted tainted -> tainted)
        attrs
      |> Option.value ~default:Attribute.TaintedSet.empty


    let remove_tainted = remove_by_rank Attribute.tainted_rank

    let get_taint_sanitized attrs =
      get_by_rank Attribute.taint_sanitized_rank
        ~dest:(function[@warning "-partial-match"]
          | TaintSanitized taint_sanitized -> taint_sanitized )
        attrs
      |> Option.value ~default:Attribute.TaintSanitizedSet.empty


    let remove_taint_sanitized = remove_by_rank Attribute.taint_sanitized_rank

    let get_must_not_be_tainted attrs =
      get_by_rank Attribute.must_not_be_tainted_rank
        ~dest:(function[@warning "-partial-match"] MustNotBeTainted sinks -> sinks)
        attrs
      |> Option.value ~default:Attribute.TaintSinkMap.empty


    let get_failure_outcome attrs =
      get_by_rank Attribute.failure_outcome_rank
        ~dest:(function[@warning "-partial-match"] FailureOutcome origins -> origins)
        attrs
      |> Option.value ~default:Attribute.FailureOriginSet.empty


    let add attrs value =
      let open Attribute in
      match value with
      | DictReadConstKeys keys ->
          if ConstKeys.is_empty keys then attrs
          else
            let existing_set =
              Option.value ~default:Attribute.ConstKeys.empty (get_dict_read_const_keys attrs)
            in
            update (DictReadConstKeys (ConstKeys.union existing_set keys)) attrs
      | Tainted new_set ->
          if TaintedSet.is_empty new_set then attrs
          else
            let existing_set = get_tainted attrs in
            update (Tainted (TaintedSet.union new_set existing_set)) attrs
      | TaintSanitized new_set ->
          if TaintSanitizedSet.is_empty new_set then attrs
          else
            let existing_set = get_taint_sanitized attrs in
            update (TaintSanitized (TaintSanitizedSet.union new_set existing_set)) attrs
      | MustNotBeTainted new_sinks ->
          if TaintSinkMap.is_empty new_sinks then attrs
          else
            (* If we find the same kind twice we keep the sink for which compare_value_tuple
               is smaller. In particular we want to keep whichever one is Basic. *)
            let sinks = get_must_not_be_tainted attrs in
            let aux _kind (sink1 : TaintSink.t) (sink2 : TaintSink.t) =
              if TaintItem.compare_value_tuple sink1.sink sink2.sink < 0 then Some sink1
              else Some sink2
            in
            update (MustNotBeTainted (TaintSinkMap.union aux new_sinks sinks)) attrs
      | FailureOutcome new_origins ->
          if FailureOriginSet.is_empty new_origins then attrs
          else
            let existing = get_failure_outcome attrs in
            update (FailureOutcome (FailureOriginSet.union_capped new_origins existing)) attrs
      | UnknownEffect _ when Option.is_some (find_rank attrs Attribute.std_vector_capacity_rank) ->
          add (update (StdVectorCapacity None) attrs) value
      | Invalid (OptionalEmpty, _) | WrittenTo _ | StdVectorCapacity _ ->
          update value attrs
      | MustBeValid (_, _, Some Invalidation.FileDescriptorRelease)
        when Option.exists (find_rank attrs must_be_valid_rank) ~f:(function
               | MustBeValid (_, _, Some Invalidation.FileDescriptorUse) ->
                   true
               | _ ->
                   false ) ->
          (* releasing the descriptor is invalid in more cases than using it, e.g. after [fdopen] *)
          update value attrs
      | MustBeValid (_, _, reason)
        when Invalidation.is_relevant_for_every_invalidation reason
             && Option.exists (find_rank attrs must_be_valid_rank) ~f:(function
               | MustBeValid (_, _, Some Invalidation.CppStorageOnly) ->
                   true
               | _ ->
                   false ) ->
          (* an ordinary access needs a live object, which is more than the storage-only
             requirement already recorded here. Only one requirement is kept per address and the
             first one wins, so without this a byte-wise write would excuse every later read of
             the same address in the procedure, for all of its callers. *)
          update value attrs
      | _ ->
          add attrs value


    let remove_must_not_be_tainted ?kinds attrs =
      let open Attribute in
      match kinds with
      | None ->
          remove_by_rank Attribute.must_not_be_tainted_rank attrs
      | Some kinds_to_remove -> (
          let taint_map =
            get_by_rank Attribute.must_not_be_tainted_rank attrs
              ~dest:(function[@warning "-partial-match"] MustNotBeTainted map -> map )
          in
          match taint_map with
          | None ->
              attrs
          | Some taint_map ->
              let filtered_map =
                TaintSinkMap.filter
                  (fun kind _ -> TaintConfig.Kind.Set.mem kind kinds_to_remove |> not)
                  taint_map
              in
              update (MustNotBeTainted filtered_map) attrs )
  end

  let get_by_rank = Set.get_by_rank

  let remove_by_rank = Set.remove_by_rank

  let mem_by_rank rank attrs = Set.find_rank attrs rank |> Option.is_some

  let is_in_reported_retain_cycle = mem_by_rank Attribute.in_reported_retain_cycle_rank

  let get_invalid =
    get_by_rank Attribute.invalid_rank ~dest:(function[@warning "-partial-match"]
        | Invalid (invalidation, trace) -> (invalidation, trace) )


  let get_propagate_taint_from =
    get_by_rank Attribute.propagate_taint_from_rank ~dest:(function[@warning "-partial-match"]
        | PropagateTaintFrom (reason, taints_in) -> (reason, taints_in) )


  let remove_propagate_taint_from = remove_by_rank Attribute.propagate_taint_from_rank

  let get_returned_from_unknown =
    get_by_rank Attribute.returned_from_unknown ~dest:(function[@warning "-partial-match"]
        | ReturnedFromUnknown values -> values )


  let is_java_resource_released = mem_by_rank Attribute.java_resource_released_rank

  let is_cpp_lifetime_begun = mem_by_rank Attribute.cpp_lifetime_begun_rank

  let is_awaited_awaitable = mem_by_rank Attribute.awaited_awaitable_rank

  let get_hack_builder =
    get_by_rank Attribute.hack_builder_rank ~dest:(function[@warning "-partial-match"]
        | Attribute.HackBuilder builderstate -> builderstate )


  let is_hack_builder_discardable s =
    match get_hack_builder s with
    | None ->
        false
    | Some Discardable ->
        true
    | Some NonDiscardable ->
        false


  let remove_hack_builder = remove_by_rank Attribute.hack_builder_rank

  let set_hack_builder_discardable s =
    match get_hack_builder s with
    | Some NonDiscardable ->
        Set.add (remove_hack_builder s) (HackBuilder Discardable)
    | _ ->
        s


  let is_global_initializer_called = mem_by_rank Attribute.global_initializer_called_rank

  let is_hack_constinit_called = mem_by_rank Attribute.hack_constinit_called_rank

  let is_csharp_resource_released = mem_by_rank Attribute.csharp_resource_released_rank

  let is_must_be_awaited = mem_by_rank Attribute.must_be_awaited_rank

  let get_must_be_valid =
    get_by_rank Attribute.must_be_valid_rank ~dest:(function[@warning "-partial-match"]
        | Attribute.MustBeValid (timestamp, trace, reason) -> (timestamp, trace, reason) )


  let remove_must_be_valid = remove_by_rank Attribute.must_be_valid_rank

  let get_must_not_be_end_of_collection =
    get_by_rank Attribute.must_not_be_end_of_collection_rank
      ~dest:(function[@warning "-partial-match"]
        | Attribute.MustNotBeEndOfCollection (timestamp, trace) -> (timestamp, trace) )


  let get_must_be_non_null =
    get_by_rank Attribute.must_be_non_null_rank ~dest:(function[@warning "-partial-match"]
        | Attribute.MustBeNonNull (timestamp, trace, callee, position) ->
        (timestamp, trace, callee, position) )


  let get_written_to =
    get_by_rank Attribute.written_to_rank ~dest:(function[@warning "-partial-match"]
        | WrittenTo (timestamp, trace) -> (timestamp, trace) )


  let get_closure_proc_name =
    get_by_rank Attribute.closure_rank ~dest:(function[@warning "-partial-match"]
        | Closure proc_name -> proc_name )


  let get_config_usage =
    get_by_rank Attribute.config_usage_rank ~dest:(function[@warning "-partial-match"]
        | ConfigUsage config -> config )


  let get_used_as_branch_cond =
    get_by_rank Attribute.used_as_branch_cond_rank ~dest:(function[@warning "-partial-match"]
        | UsedAsBranchCond (pname, location, trace) -> (pname, location, trace) )


  let get_copied_into =
    get_by_rank Attribute.copied_into_rank ~dest:(function[@warning "-partial-match"]
        | CopiedInto copied_into -> copied_into )


  let get_copied_return =
    get_by_rank Attribute.copied_return_rank ~dest:(function[@warning "-partial-match"]
        | CopiedReturn {source; is_const_ref; from; copied_location} ->
        (source, is_const_ref, from, copied_location) )


  let remove_copied_return = remove_by_rank Attribute.copied_return_rank

  let get_source_origin_of_copy =
    get_by_rank Attribute.copy_origin_rank ~dest:(function[@warning "-partial-match"]
        | SourceOriginOfCopy {source; is_unmovable_source} -> (source, is_unmovable_source) )


  let get_address_of_stack_variable =
    get_by_rank Attribute.address_of_stack_variable_rank ~dest:(function[@warning "-partial-match"]
        | AddressOfStackVariable (var, loc, history) -> (var, loc, history) )


  let is_end_of_collection = mem_by_rank Attribute.end_of_collection_rank

  let is_std_moved = mem_by_rank Attribute.std_moved_rank

  let get_std_vector_capacity =
    get_by_rank Attribute.std_vector_capacity_rank ~dest:(function[@warning "-partial-match"]
        | StdVectorCapacity capacity -> capacity )


  let is_std_vector_reserved = mem_by_rank Attribute.std_vector_reserve_rank

  let get_std_vector_erased =
    get_by_rank Attribute.std_vector_erased_rank ~dest:(function[@warning "-partial-match"]
        | StdVectorErased trace -> trace )


  let get_derived_from =
    get_by_rank Attribute.derived_from_rank ~dest:(function[@warning "-partial-match"]
        | DerivedFrom base -> base )


  let get_union_storage_member =
    get_by_rank Attribute.union_storage_member_rank ~dest:(function[@warning "-partial-match"]
        | UnionStorageMember root -> root )


  let is_union_projected = mem_by_rank Attribute.union_projected_rank

  let is_union_storage_replaced = mem_by_rank Attribute.union_storage_replaced_rank

  let is_written_at_offset = mem_by_rank Attribute.written_at_offset_rank

  let get_last_lookup =
    get_by_rank Attribute.last_lookup_rank ~dest:(function[@warning "-partial-match"]
        | LastLookup value -> value )


  let get_last_lookup_value =
    get_by_rank Attribute.last_lookup_value_rank ~dest:(function[@warning "-partial-match"]
        | LastLookupValue {key; first_key; known_present} -> (key, first_key, known_present) )


  let is_modified attrs =
    mem_by_rank Attribute.written_to_rank attrs
    || mem_by_rank Attribute.initialized_rank attrs
    || mem_by_rank Attribute.invalid_rank attrs
    || mem_by_rank Attribute.unknown_effect_rank attrs
    || mem_by_rank Attribute.contents_overwritten_rank attrs
    || mem_by_rank Attribute.java_resource_released_rank attrs
    || mem_by_rank Attribute.awaited_awaitable_rank attrs
    || mem_by_rank Attribute.hack_builder_rank attrs
    || mem_by_rank Attribute.csharp_resource_released_rank attrs
    || mem_by_rank Attribute.propagate_taint_from_rank attrs


  let is_always_reachable = mem_by_rank Attribute.always_reachable_rank

  let get_uninitialized attrs =
    if not (mem_by_rank Attribute.initialized_rank attrs) then
      get_by_rank Attribute.uninitialized_rank
        ~dest:(function[@warning "-partial-match"] Uninitialized typ -> typ)
        attrs
    else None


  let remove_uninitialized = remove_by_rank Attribute.uninitialized_rank

  let remove_initialized = remove_by_rank Attribute.initialized_rank

  let remove_must_be_initialized = remove_by_rank Attribute.must_be_initialized_rank

  let is_address_of_allocated_block attrs =
    Option.is_some (Set.find_rank attrs Attribute.Variants.addressofallocatedblock.rank)


  let is_copied_somewhere_unseen attrs =
    Option.is_some (Set.find_rank attrs Attribute.Variants.copiedsomewhereunseen.rank)


  let get_allocation =
    get_by_rank Attribute.allocated_rank ~dest:(function[@warning "-partial-match"]
        | Allocated (allocator, trace) -> (allocator, trace) )


  let remove_allocation = remove_by_rank Attribute.allocated_rank

  let get_unknown_effect =
    get_by_rank Attribute.unknown_effect_rank ~dest:(function[@warning "-partial-match"]
        | UnknownEffect (call, hist) -> (call, hist) )


  let get_ownership_transferred =
    get_by_rank Attribute.ownership_transferred_rank ~dest:(function[@warning "-partial-match"]
        | OwnershipTransferred (call, hist) -> (call, hist) )


  let get_file_descriptor_ownership_transferred =
    get_by_rank Attribute.file_descriptor_ownership_transferred_rank
      ~dest:(function[@warning "-partial-match"]
        | FileDescriptorOwnershipTransferred (call, hist) -> (call, hist) )


  let get_contents_overwritten =
    get_by_rank Attribute.contents_overwritten_rank ~dest:(function[@warning "-partial-match"]
        | ContentsOverwritten hist -> hist )


  let remove_dict_contain_const_keys = remove_by_rank Attribute.dict_contain_const_keys_rank

  let is_dict_contain_const_keys = mem_by_rank Attribute.dict_contain_const_keys_rank

  let get_must_be_initialized =
    get_by_rank Attribute.must_be_initialized_rank ~dest:(function[@warning "-partial-match"]
        | MustBeInitialized (timestamp, trace) -> (timestamp, trace) )


  let get_static_type =
    get_by_rank Attribute.static_type_rank ~dest:(function[@warning "-partial-match"]
        | StaticType typ -> typ )


  let get_unreachable_at =
    get_by_rank Attribute.unreachable_at_rank ~dest:(function[@warning "-partial-match"]
        | UnreachableAt location -> location )


  let add_call_and_subst subst timestamp proc_name call_location caller_history attrs =
    Set.map attrs ~f:(fun attr ->
        Attribute.add_call_and_subst subst timestamp proc_name call_location caller_history attr )


  let get_allocated_not_freed attributes =
    let allocated_opt = get_allocation attributes in
    Option.value_map ~default:None allocated_opt ~f:(fun (allocator, _) ->
        let invalidation = get_invalid attributes in
        let is_released =
          is_java_resource_released attributes
          || is_csharp_resource_released attributes
          || is_awaited_awaitable attributes
          || is_hack_builder_discardable
               attributes (* Not entirely sure about the definition of this *)
        in
        L.d_printfln ~color:Orange "address is allocated: is_released=%b" is_released ;
        if Attribute.alloc_free_match allocator invalidation is_released then None
        else allocated_opt )


  let make_suitable_for_summary is_ok attributes =
    let f attr = if is_ok attr then Attribute.make_suitable_for_summary attr else None in
    Set.filter_map ~f attributes


  let make_suitable_for_pre_summary attributes =
    make_suitable_for_summary Attribute.is_suitable_for_pre_summary attributes


  let make_suitable_for_post_summary attributes =
    make_suitable_for_summary Attribute.is_suitable_for_post_summary attributes


  let remove_all_taint_related attributes =
    Set.filter attributes ~f:Attribute.is_not_taint_related_attribute


  include Set
end

include Attribute
