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
open PulseOperationResult.Import
open PulseModelsImport
module DSL = PulseModelsDSL

let free deleted_access : model = Basic.free_or_delete `Free CFree deleted_access

(* [+pred] alone is [name_cons_f empty]: the predicate is asked about the LAST name component and
   then [empty] rejects anything with a qualifier left over, so a namespaced C++ function can
   never match a config pattern however the regex is written. Chaining [&::.*] accepts the
   remaining qualifiers, but it hands the model all the arguments as a list rather than capturing
   them positionally, so the pattern-driven entries take this shape. The other config-pattern
   models already do the same (pulse-model-return-first-arg and friends). *)
let free_from_list args : model =
 fun ({analysis_data; path; location; ret; callee_procname; call_flags} as model_data) astate
     non_disj ->
  match args with
  | arg :: _ ->
      free arg model_data astate non_disj
  | [] ->
      (* A free with no pointer argument frees nothing, so matching it buys nothing -- and it
         COSTS something, because a matched model REPLACES the call. Answering with a no-op threw
         the callee's body away, so a zero-arity function whose name happens to match kept its
         effects unperformed: that both invents a report in the caller and deletes one. The list
         form cannot say "at least one argument" in the matcher itself, so the shape this model
         does not apply to is handed to the ordinary interprocedural call instead, which applies
         the real summary -- or treats the callee as unknown when it has none -- exactly as if
         this entry had never matched. ResolvedCall does not re-enter model matching, so this
         cannot recurse back into here. *)
      let formals_opt =
        Option.map (IRAttributes.load callee_procname) ~f:ProcAttributes.get_pvar_formals
      in
      let results, non_disj, _contradiction, _call_status =
        PulseCallOperations.call analysis_data path location callee_procname ~ret ~actuals:[]
          ~formals_opt PulseOperations.ResolvedCall call_flags astate non_disj
      in
      (results, non_disj)


let invalidate path access_path location cause addr_trace : unit DSL.model_monad =
  let open DSL.Syntax in
  PulseOperations.invalidate path access_path location cause addr_trace |> exec_command


let return_null_dsl : unit DSL.model_monad =
  let open DSL.Syntax in
  let* {path; location; ret= ret_id, _} = get_data in
  let* ret_addr = fresh ~more:"(null case)" () in
  assign_ret ret_addr @@> and_eq_int ret_addr IntLit.zero
  @@> invalidate path
        (StackAddress (Var.of_id ret_id, snd ret_addr))
        location (ConstantDereference IntLit.zero) ret_addr


let alloc_common_dsl ~null_case ~initialize allocator size_exp_opt : unit DSL.model_monad =
  let open DSL.Syntax in
  let astate_alloc = Basic.return_alloc_not_null allocator ~initialize size_exp_opt in
  if null_case then disj [astate_alloc; return_null_dsl] else astate_alloc


let alloc_common ~null_case ~initialize ~desc allocator size_exp_opt : model =
  let open DSL.Syntax in
  start_named_model desc @@ fun () -> alloc_common_dsl ~null_case ~initialize allocator size_exp_opt


let malloc ~null_case size_exp =
  alloc_common ~null_case ~initialize:false ~desc:"malloc" CMalloc (Some size_exp)


let custom_malloc ~null_case size_exp model_data astate =
  alloc_common ~null_case ~initialize:false ~desc:"custom malloc"
    (CustomMalloc model_data.callee_procname) (Some size_exp) model_data astate


let custom_alloc_not_null desc model_data astate =
  alloc_common ~initialize:false ~null_case:false ~desc (CustomMalloc model_data.callee_procname)
    None model_data astate


(* Give [new_block] fresh copies of the cells of [old_block] (reached through field and array
   accesses) that hold the same values. The cells of [old_block] cannot be shared since [free]
   invalidates them. *)
let move_block_contents ~old_block ~new_block : unit DSL.model_monad =
  let open DSL.Syntax in
  let* {path; location} = get_data in
  let rec copy_cells visited src dst astate =
    AbductiveDomain.Memory.fold_edges src astate ~init:astate
      ~f:(fun astate (access, ((v, hist) as v_hist)) ->
        match (access : Access.t) with
        | Dereference ->
            AbductiveDomain.Memory.add_edge path dst access v_hist location astate
        | FieldAccess _ | ArrayAccess _ ->
            if AbstractValue.Set.mem v visited then astate
            else
              let cell = (AbstractValue.mk_fresh (), hist) in
              AbductiveDomain.Memory.add_edge path dst access cell location astate
              |> copy_cells (AbstractValue.Set.add v visited) v cell )
  in
  copy_cells (AbstractValue.Set.singleton old_block) old_block new_block |> exec_command


(* A failed realloc returns NULL and leaves the original block allocated, so only the success case
   frees [pointer]. A zero [size] is not special-cased: C17 leaves it implementation-defined (glibc
   and scudo free [pointer] and return NULL) and C23 makes it undefined.

   The success case moves the contents of [pointer] to a new block that is different from
   [pointer]. realloc may also grow the block in place and return [pointer] itself, but Pulse would
   then merge the result with the freed [pointer] and consider both freed. *)
let realloc_common ~null_case ~desc allocator pointer size : model =
  let open DSL.Syntax in
  start_named_model desc
  @@ fun () ->
  let old_block = ValueOrigin.value pointer.FuncArg.arg_payload in
  let success =
    let* () = lift_to_monad (free pointer) in
    let* old_block_is_null =
      exec_pure_operation (fun astate -> PulseArithmetic.is_known_zero astate old_block)
    in
    let* new_block =
      (* [free] splits on whether [pointer] is 0: realloc(NULL, size) is malloc(size), otherwise
         the contents of the new block come from [pointer] *)
      lift_to_monad_and_get_result
        (alloc_common ~null_case:false ~initialize:(not old_block_is_null) ~desc allocator
           (Some size) )
    in
    let* () =
      PulseArithmetic.and_not_equal
        (AbstractValueOperand (fst new_block))
        (AbstractValueOperand old_block)
      |> exec_partial_command
    in
    move_block_contents ~old_block ~new_block @@> assign_ret new_block
  in
  if null_case then disj [success; return_null_dsl] else success


let realloc = realloc_common ~desc:"realloc" CRealloc

let custom_realloc pointer size data astate =
  realloc_common ~desc:"custom realloc" (CustomRealloc data.callee_procname) pointer size data
    astate


let c_function_of_ptr function_ptr astate =
  match PulseArithmetic.get_dynamic_type (ValueOrigin.value function_ptr) astate with
  | Some {typ= {desc= Typ.Tstruct (Typ.CFunction csig)}} ->
      Some (Procname.C csig)
  | _ ->
      None


(** the types of the formals of the callee when the function pointer type gives them: the types of
    the actuals lose the qualifiers that implicit conversions add, eg [const] *)
let formal_types_of_function_ptr (function_ptr_typ : Typ.t) actuals =
  let params_type =
    match function_ptr_typ.desc with Tfun (Some {params_type}) -> params_type | _ -> []
  in
  List.mapi actuals ~f:(fun i {FuncArg.typ} -> List.nth params_type i |> Option.value ~default:typ)


let apply_unknown_callee_effect_on_actuals ~desc hist actuals astate =
  let unknown_effect = Attribute.UnknownEffect (Model desc, hist) in
  let astate =
    List.fold actuals ~init:astate ~f:(fun acc (actual, typ) ->
        let acc =
          if Config.pulse_havoc_arguments && Typ.is_pointer typ && not (Typ.is_ptr_to_const typ)
          then AbductiveDomain.apply_unknown_effect hist actual acc
          else acc
        in
        AddressAttributes.add_one actual unknown_effect acc )
  in
  (* callbacks commonly take ownership of the descriptors they are given *)
  PulseOperations.forget_file_descriptors_passed_by_value actuals astate


let call_c_function_ptr {FuncArg.arg_payload= function_ptr; typ= function_ptr_typ} actuals : model =
 fun { path
     ; analysis_data
     ; location
     ; ret= (ret_id, _) as ret
     ; dispatch_call_eval_args
     ; callee_procname } astate non_disj ->
  match c_function_of_ptr function_ptr astate with
  | Some callee_proc_name ->
      dispatch_call_eval_args analysis_data path ret (Const (Cfun callee_proc_name)) actuals
        location CallFlags.default astate non_disj (Some callee_proc_name)
  | None ->
      (* we don't know what procname this function pointer resolves to *)
      PulseCallOperations.log_fnptr_model location callee_procname ;
      let res =
        (* dereference call expression to catch nil issues *)
        let<+> astate, _ =
          PulseOperations.eval_access path Read location
            (ValueOrigin.addr_hist function_ptr)
            Dereference astate
        in
        let desc = Procname.to_string BuiltinDecl.__call_c_function_ptr in
        let hist = Hist.single_event (Hist.call_event path location desc) in
        let astate = PulseOperations.havoc_id ret_id hist astate in
        let astate =
          AbductiveDomain.add_need_dynamic_type_specialization (ValueOrigin.value function_ptr)
            astate
        in
        apply_unknown_callee_effect_on_actuals ~desc hist
          (List.map2_exn actuals (formal_types_of_function_ptr function_ptr_typ actuals)
             ~f:(fun FuncArg.{arg_payload} typ -> (ValueOrigin.value arg_payload, typ) ) )
          astate
      in
      (res, non_disj)


(* `pthread_once(control, init)` runs the `init` callback exactly once
   across all threads sharing `control`. For Pulse's value-tracking we
   treat it as an unconditional invocation of `init`: the side-effects
   of the initialiser (e.g. setting a global) MUST be visible to
   callers for the canonical lazy-init / singleton pattern to be
   provable. We don't model the once-guard itself.

   The `int` return value (0 on success) is left to whatever
   [call_c_function_ptr] writes for the inner call's return (typically
   void / non-deterministic). Most production callers ignore the
   return; a more precise treatment can be added later if needed. *)
let pthread_once init_func : model = call_c_function_ptr init_func []

(* The latent issues of a thread start routine can become manifest in the callers of the function
   that creates the thread. Its manifest issues were reported when analyzing it and must not stop
   the function that creates the thread. *)
let is_issue : ExecutionDomain.t AccessResult.t -> bool = function
  | FatalError _ ->
      true
  | Ok exec | Recoverable (exec, _) -> (
    match exec with
    | ContinueProgram _ | ExceptionRaised _ | Stopped (ExitProgram _ | AbortProgram _) ->
        false
    | Stopped
        ( LatentAbortProgram _
        | LatentInvalidAccess _
        | LatentSpecializedTypeIssue _
        | ConditionalManifestIssue _ ) ->
        true )


(* Report the issues that [start_routine(arg)] would raise in the new thread, then continue from
   the current state. The thread runs concurrently with the caller so the effects of the routine
   are not applied: the caller would otherwise see, for instance, the final cleanup of the thread
   as soon as it is created. *)
let check_thread_start_routine ~ret_typ {FuncArg.arg_payload= start_routine} arg : model =
 fun {analysis_data; path; location; dispatch_call_eval_args} astate non_disj ->
  let check routine actuals =
    let results, _ =
      dispatch_call_eval_args analysis_data path
        (Ident.create_none (), ret_typ)
        (Const (Cfun routine)) actuals location CallFlags.default astate non_disj (Some routine)
    in
    let issues, others = List.partition_tf results ~f:is_issue in
    let errors =
      List.fold others ~init:[] ~f:(fun errors -> function
        | Recoverable (_, errs) ->
            errs @ errors
        | Ok _ | FatalError _ ->
            errors )
    in
    (PulseResult.append_errors errors (Ok (ContinueProgram astate)) :: issues, non_disj)
  in
  match c_function_of_ptr start_routine astate with
  | None ->
      let astate =
        AbductiveDomain.add_need_dynamic_type_specialization (ValueOrigin.value start_routine)
          astate
      in
      ([Ok (ContinueProgram astate)], non_disj)
  | Some routine when Procname.equal routine (Procdesc.get_proc_name analysis_data.proc_desc) ->
      (* not a recursive call, and the summary of the routine is not known yet anyway *)
      ([Ok (ContinueProgram astate)], non_disj)
  | Some routine -> (
    match IRAttributes.load routine with
    | None | Some {ProcAttributes.formals= [_]} ->
        check routine [arg]
    | Some {ProcAttributes.formals= []} ->
        (* declared without a prototype, e.g. [void *routine()] *)
        check routine []
    | Some _ ->
        ([Ok (ContinueProgram astate)], non_disj) )


(* the result is 0 or an error number for [pthread_create], one of the [thrd_*] codes for
   [thrd_create] *)
let create_thread ~desc ~ret_typ ~start_routine ~arg args : model =
  let unknown_call =
    Basic.unknown_call desc (List.map args ~f:(FuncArg.map_payload ~f:ValueOrigin.addr_hist))
    |> lift_model
  in
  let open DSL.Syntax in
  start_model
  @@ fun () ->
  lift_to_monad (check_thread_start_routine ~ret_typ start_routine arg)
  @@> lift_to_monad unknown_call @@> assign_ret @= fresh_nonneg ()


let pthread_create thread attr start_routine arg : model =
  create_thread ~desc:"pthread_create" ~ret_typ:StdTyp.void_star ~start_routine ~arg
    [thread; attr; start_routine; arg]


let thrd_create thread start_routine arg : model =
  create_thread ~desc:"thrd_create" ~ret_typ:StdTyp.int ~start_routine ~arg
    [thread; start_routine; arg]


(* [pthread_exit(retval)] and [thrd_exit(res)] end the thread only: as with a [return] from the
   start routine, [retval] escapes to the threads that join it, and unlike with [exit] the memory
   that only the thread can reach is leaked *)
let thread_exit ~desc retval : model =
 fun ({analysis_data; path; location} as model_data) astate non_disj ->
  let results =
    let retval = FuncArg.map_payload ~f:ValueOrigin.addr_hist retval in
    let addr, hist = retval.FuncArg.arg_payload in
    let<*> astate =
      PulseOperations.check_address_escape location analysis_data.proc_desc path addr hist astate
    in
    Basic.unknown_call desc [retval] model_data astate
    |> List.filter_map ~f:(fun result ->
        (let+ exec = result in
         PulseSummary.force_exit_program ~ignore_leaks:false
           ~exit:
             { ExecutionDomain.location
             ; kind= NormalExit (* ends this thread in an orderly way *)
             ; fatal_callee= None
             ; failure_origins=
                 Attribute.FailureOriginSet.empty
                 (* [force_exit_program] fills this in from the state it is about to summarise *) }
           analysis_data path location exec
         |> SatUnsat.sat )
        |> PulseResult.of_some )
  in
  (results, non_disj)


(** a few models from (g)libc and beyond *)
include struct
  open DSL.Syntax

  let assume_not_null pointer =
    start_model @@ fun () -> prune_ne_zero (to_aval pointer) @@> assign_ret (to_aval pointer)


  let valid_arg arg : model = start_model @@ fun () -> check_valid arg

  (* [fflush(NULL)] and its like accept a null argument, so both cases are explored. Not once the
     same argument has already been required to be valid on this path though: [check_valid] only
     abduces that as a precondition and leaves the formula free, so the null case would survive an
     [fprintf] on the same stream. The summary would then both require the stream non-null and
     describe it as null, which every caller holding a null pointer of its own reports, all the
     nulls of a path being one value. *)
  let null_or_valid_arg arg =
    start_model
    @@ fun () ->
    let* must_already_be_valid =
      exec_pure_operation (fun astate ->
          AddressAttributes.find_opt `Pre (ValueOrigin.value arg) astate
          |> Option.bind ~f:Attributes.get_must_be_valid
          |> Option.is_some )
    in
    if must_already_be_valid then
      (* only require it again: pruning it non-null here would put that in the path condition, and
         a caller passing null would then contradict the summary and be dropped instead of
         reported *)
      check_valid arg
    else disj [prune_eq_zero (to_aval arg); prune_ne_zero (to_aval arg) @@> check_valid arg]


  let valid_args2 arg1 arg2 : model = start_model @@ fun () -> check_valid arg1 @@> check_valid arg2

  let valid_and_null_or_valid_args arg1 arg2 : model =
    start_model
    @@ fun () -> lift_to_monad (valid_arg arg1) @@> lift_to_monad (null_or_valid_arg arg2)


  let non_det_ret : model = start_model @@ fun () -> assign_ret @= fresh ()

  let nonneg_non_det_ret : model = start_model @@ fun () -> assign_ret @= fresh_nonneg ()

  let ret_arg arg : model = start_model @@ fun () -> assign_ret (to_aval arg)

  let zero_or_minus_one_ret : model =
    start_model @@ fun () -> disj [assign_ret @= int (-1); assign_ret @= int 0]


  let non_det_or_minus_one_ret : model =
    start_model @@ fun () -> disj [assign_ret @= int (-1); assign_ret @= fresh ()]


  let null_or_non_det_ret =
    start_model @@ fun () -> disj [assign_ret @= null; assign_ret @= fresh ()]


  let null_or_nonneg_non_det_ret () : unit DSL.model_monad =
    disj [assign_ret @= null; assign_ret @= fresh_nonneg ()]


  let ret_alloc_or_null allocator =
    disj [assign_ret @= null; Basic.return_alloc_not_null allocator None ~initialize:true]


  let ret_alloc_or_minus_one allocator =
    disj [assign_ret @= int (-1); Basic.return_alloc_not_null allocator None ~initialize:true]


  let file_descriptor_allocator : Attribute.allocator DSL.model_monad =
    let* {callee_procname} = get_data in
    ret (Attribute.FileDescriptor callee_procname)


  let ret_fd_or_minus_one () = file_descriptor_allocator >>= ret_alloc_or_minus_one

  let ret_stream_or_null () = file_descriptor_allocator >>= ret_alloc_or_null

  let release_stream stream =
    let* {callee_procname} = get_data in
    Basic.free (FClose callee_procname) stream


  (* Unlike [free(NULL)], closing a NULL stream is undefined and crashes in common C libraries
     ([closedir(NULL)] fails with [EINVAL] only in glibc and bionic). [check_valid] must come before
     the NULL case of [Basic.free]: when [stream] is a parameter, it is how callers passing NULL get
     reported. *)
  let close_stream stream = check_valid (FuncArg.arg_payload stream) @@> release_stream stream

  let check_fd_not_closed fd = check_valid ~must_be_valid_reason:FileDescriptorUse fd

  let check_fd_not_released fd = check_valid ~must_be_valid_reason:FileDescriptorRelease fd

  (* negative values are not descriptors, and [0] is left valid as it is also the null pointer *)
  let release_fd invalidation fd =
    let fd_val = to_aval fd in
    disj
      [ prune_eq_zero fd_val
      ; ( prune_positive fd_val
        @@> let* {path; location} = get_data in
            invalidate path UntraceableAccess location invalidation (ValueOrigin.addr_hist fd) ) ]


  (* The cells written one by one all end up in the pre and post of the summaries of the callers,
     which gets costly for big objects copied through chains of callees. *)
  let max_cells_written_one_by_one = 64

  let has_few_cells tenv typ =
    let rec remaining budget (typ : Typ.t) =
      if budget < 0 then budget
      else
        match typ.desc with
        | Tint _ | Tfloat _ | Tptr _ ->
            budget - 1
        | Tstruct name -> (
          match Tenv.lookup tenv name with
          | None ->
              budget
          | Some {fields} ->
              List.fold fields ~init:budget ~f:(fun budget ({typ} : Struct.field) ->
                  remaining budget typ ) )
        | Tarray _ | Tvoid | Tfun _ | TVar _ ->
            budget
    in
    remaining max_cells_written_one_by_one typ >= 0


  (** the object at [dest] gets unknown contents: the cells of the object already in the heap get
      fresh values, and so do the other cells when they are read later or seen by callers *)
  let overwrite_contents ?must_be_valid_reason ?keep_allocations_within dest : unit DSL.model_monad
      =
    let* hist = add_model_call ValueHistory.epoch in
    exec_command (AbductiveDomain.overwrite_contents ?keep_allocations_within hist (fst dest))
    @@> store ?must_be_valid_reason ~ref:dest
    @= fresh ()


  (** the first field of [name] when an object of type [typ] at the start of a [name] is exactly
      that field, or nested in it as its first field *)
  let rec first_field_holding tenv name typ =
    match Tenv.lookup tenv name with
    | Some {Struct.fields= ({name= field; typ= field_typ} : Struct.field) :: _} -> (
        if Typ.equal_ignore_quals field_typ typ then Some field
        else
          match field_typ.Typ.desc with
          | Tstruct field_typ_name ->
              first_field_holding tenv field_typ_name typ |> Option.map ~f:(fun _ -> field)
          | _ ->
              None )
    | _ ->
        None


  let rec has_pointer_cell tenv (typ : Typ.t) =
    match typ.desc with
    | Tptr _ ->
        true
    | Tstruct name ->
        Tenv.lookup tenv name
        |> Option.exists ~f:(fun {Struct.fields} ->
            List.exists fields ~f:(fun ({typ} : Struct.field) -> has_pointer_cell tenv typ) )
    | Tint _ | Tfloat _ | Tarray _ | Tvoid | Tfun _ | TVar _ ->
        false


  (** the objects written by [overwrite_cells], as their canonical address and their struct type
      name, or [None] for a scalar *)
  module Visited = Stdlib.Set.Make (struct
    type t = AbstractValue.t * Typ.Name.t option [@@deriving compare]
  end)

  (** write the values of the pointer cells of the object of type [typ] at [src] (fresh values if
      [src] is [None]) into the corresponding cells of [dest], and fresh values into its other
      scalar cells, recursing into struct fields. The cells already at [dest] that are not cells of
      the objects written so far, in [visited], are left alone when they are outside of the object,
      eg the fields after a first field of type [typ], and get unknown contents otherwise. Objects
      are written once: a struct and its first field can be at the same address in the heap when the
      path condition says so. *)
  let rec overwrite_cells ?must_be_valid_reason ~src dest (typ : Typ.t) visited :
      Visited.t DSL.model_monad =
    let* {analysis_data= {tenv}} = get_data in
    let* addr =
      exec_pure_operation (fun astate ->
          (AbductiveDomain.CanonValue.canon' astate (fst dest) :> AbstractValue.t) )
    in
    let overwrite_cell visited =
      let* value =
        match (src, typ.desc) with
        | Some src, Tptr _ ->
            access NoAccess src Dereference
        | _ ->
            fresh ()
      in
      store ?must_be_valid_reason ~ref:dest value @@> ret visited
    in
    let overwrite_field visited {Struct.name= field; typ= field_typ} =
      let* dest_field = access ?must_be_valid_reason NoAccess dest (FieldAccess field) in
      let* src_field =
        match src with
        | Some src when has_pointer_cell tenv field_typ ->
            let* src_field = access NoAccess src (FieldAccess field) in
            ret (Some src_field)
        | _ ->
            ret None
      in
      overwrite_cells ?must_be_valid_reason ~src:src_field dest_field field_typ visited
    in
    let is_written visited (access : Access.t) =
      match access with
      | FieldAccess field ->
          Visited.mem (addr, Some (Fieldname.get_class_name field)) visited
      | Dereference ->
          Visited.mem (addr, None) visited
      | ArrayAccess _ ->
          false
    in
    let overwrite_other_cells visited =
      let* edges =
        exec_pure_operation (fun astate ->
            AbductiveDomain.Memory.fold_edges addr astate ~init:[] ~f:(fun edges edge ->
                edge :: edges ) )
      in
      list_fold edges ~init:visited ~f:(fun visited ((access : Access.t), cell) ->
          if is_written visited access then ret visited
          else
            match access with
            | FieldAccess field -> (
              match first_field_holding tenv (Fieldname.get_class_name field) typ with
              | Some first_field when Fieldname.equal field first_field ->
                  overwrite_cells ?must_be_valid_reason ~src cell typ visited
              | Some _ ->
                  ret visited
              | None ->
                  overwrite_contents ?must_be_valid_reason cell @@> ret visited )
            | ArrayAccess _ ->
                overwrite_contents ?must_be_valid_reason cell @@> ret visited
            | Dereference ->
                (store ?must_be_valid_reason ~ref:dest @= fresh ()) @@> ret visited )
    in
    let visit name_opt ~write =
      if Visited.mem (addr, name_opt) visited then ret visited
      else write (Visited.add (addr, name_opt) visited) >>= overwrite_other_cells
    in
    match typ.desc with
    | Tint _ | Tfloat _ | Tptr _ ->
        visit None ~write:overwrite_cell
    | Tstruct name -> (
      match Tenv.lookup tenv name with
      | None ->
          overwrite_contents ?must_be_valid_reason dest @@> ret visited
      | Some {fields} ->
          let fields =
            List.filter fields ~f:(fun ({name= field} : Struct.field) ->
                not (Fieldname.is_internal field || Fieldname.is_capture_field_in_closure field) )
          in
          visit (Some name) ~write:(fun visited ->
              list_fold fields ~init:visited ~f:overwrite_field ) )
    | Tarray _ | Tvoid | Tfun _ | TVar _ ->
        overwrite_contents ?must_be_valid_reason dest @@> ret visited


  (** [Some T] when [size] is the size of exactly one [T] *)
  let single_object_type (size : Exp.t) =
    match Exp.ignore_cast size with
    | Sizeof {typ} ->
        Some typ
    | BinOp (Mult _, n, m) -> (
      match (Exp.ignore_cast n, Exp.ignore_cast m) with
      | (Const (Cint n), Sizeof {typ} | Sizeof {typ}, Const (Cint n)) when IntLit.isone n ->
          Some typ
      | _ ->
          None )
    | _ ->
        None


  (** the object at [dest] is overwritten, with the contents of the object at [src] if given; when
      the type of the object is known and it has few cells, they are written one by one. [total]
      says the caller guarantees every byte of the object is written: only a caller knows that, eg
      [read] asks for [sizeof (t)] bytes but may transfer fewer and leave the rest of the object,
      and the pointers in it, untouched. *)
  let overwrite_object ?must_be_valid_reason ?src ?(total = false) dest typ_opt :
      unit DSL.model_monad =
    let* {analysis_data= {tenv}} = get_data in
    let dest = to_aval dest in
    match typ_opt with
    | Some typ when has_few_cells tenv typ ->
        overwrite_cells ?must_be_valid_reason ~src:(Option.map src ~f:to_aval) dest typ
          Visited.empty
        |> ignore
    | Some _ | None -> (
        (* the destination gets unknown contents, so nothing will record that it holds what the
           source held: say so, or a later whole-object write over the source would report the
           memory it owned as leaked when this copy is what owns it *)
        let* () =
          match src with
          | Some src ->
              exec_command (AbductiveDomain.mark_copied_unseen (fst (to_aval src)))
          | None ->
              ret ()
        in
        match (total, typ_opt) with
        | true, Some typ ->
            (* too many cells to write one by one, but the type is known and the caller writes
               all of it: the pointers THAT TYPE accounts for are gone and the memory they owned
               really is leaked, unless a copy took the object somewhere unseen first. The
               destination can be a wider object than the copy -- a header written over the
               front of a bigger struct, one element of an array -- so what the type does not
               account for was not written and still gives its allocations up. Only the cost of
               writing the cells one by one is avoided here, not the knowledge of what was
               written. *)
            overwrite_contents ?must_be_valid_reason ~keep_allocations_within:(tenv, typ) dest
        | false, _ | _, None ->
            overwrite_contents ?must_be_valid_reason dest )


  let overwrite_pointee {FuncArg.arg_payload= ptr; typ} =
    let pointee_typ_opt =
      match typ.Typ.desc with Tptr (pointee_typ, _) -> Some pointee_typ | _ -> None
    in
    check_valid ptr @@> overwrite_object ptr pointee_typ_opt


  let calloc ~x nmemb size =
    start_model
    @@ fun () ->
    let total_size_exp = Exp.BinOp (Mult None, nmemb, size) in
    alloc_common_dsl ~null_case:(not x) ~initialize:true CMalloc (Some total_size_exp)


  let close_fd fd =
    check_fd_not_released fd
    @@> disj
          [ prune_lt_int (to_aval fd) IntLit.zero @@> assign_ret @= int (-1)
          ; (let* {callee_procname} = get_data in
             release_fd (FClose callee_procname) fd ) ]


  let close fd : model = start_model @@ fun () -> close_fd fd

  (* Which descriptor a [folly::File] took over, remembered on the [File] itself so that
     [release()] can hand back the same one. A model-only field: folly's [fd_] is written by the
     out-of-line constructor, which Pulse never sees, so it says nothing about what this [File]
     holds. Its presence is also the record that this [File] took a descriptor at all, which is
     what keeps [release()] quiet on a [File] that owns nothing. *)
  let folly_file_owned_fd =
    Fieldname.make PulseOperations.pulse_model_type "__infer_model_folly_file_owned_fd"


  (* folly's own fields. [fd()] and [explicit operator bool()] are inline and read [fd_], but
     every member that sets it is declared out of line, so when a model stands in for one it is
     the only thing that can write it. Writing only this model's own bookkeeping leaves [fd_]
     uninitialized, and those two inline reads are then reported as reads of an uninitialized
     value -- which the unknown call each model replaced never caused, an unknown callee
     initializing everything it can reach. The fields are named through the callee's own class so
     that they are the ones the frontend produced. *)
  let folly_file_fields =
    let* {callee_procname} = get_data in
    match Procname.get_class_type_name callee_procname with
    | Some class_name ->
        ret (Some (Fieldname.make class_name "fd_", Fieldname.make class_name "ownsFd_"))
    | None ->
        ret None


  (* Leave [this] holding what folly would leave it holding. [owns_fd] is [None] where folly
     writes [false] and the call carries no argument for it. *)
  let folly_file_write_fields this ~fd ~owns_fd =
    let* fields = folly_file_fields in
    match fields with
    | None ->
        ret ()
    | Some (fd_field, owns_field) ->
        let* owns_fd = match owns_fd with Some owns -> ret owns | None -> int 0 in
        write_field ~ref:this fd_field fd @@> write_field ~ref:this owns_field owns_fd


  (* [fd_] after a member that gives the descriptor up: folly leaves [-1] behind, and so does the
     bookkeeping below, so keep the two saying the same thing. *)
  let folly_file_write_closed_fields this =
    let* minus_one = int (-1) in
    folly_file_write_fields this ~fd:minus_one ~owns_fd:None


  (* Whether this constructor is one that takes a descriptor, from the callee's own formals rather
     than from the shape of the call: [File(int, bool)] and [File(const char*, int, mode_t)] both
     arrive with three payloads, and [File(File&&)] and a [File(int)] whose defaulted [ownsFd] the
     frontend dropped both arrive with two. Taking a [const char*] for a descriptor would store a
     pointer in [fd_] and drop its allocation. *)
  let folly_file_ctor_takes_fd =
    let* {callee_procname} = get_data in
    match IRAttributes.load_formal_types callee_procname with
    | _this :: first :: _ ->
        ret (Typ.is_int first)
    | _ ->
        ret false


  (* [folly::File(fd, ownsFd)] takes ownership of [fd] when [ownsFd] and closes it in its
     destructor, so the caller stops owning it. The constructor is declared out of line, so
     without this the descriptor looks leaked at every early return. Forget the ownership rather
     than release it: the descriptor stays open and usable for as long as the [File] lives, and
     the code that prompted this reads it with [fstat] right after constructing one. The transfer
     needs a value the formula pins to a non-zero constant, which the literal [true], a [const
     bool] and [1] all are: [ownsFd] defaults to false, and when its value is not known there is
     nothing to decide on, so the descriptor keeps belonging to the caller and a missing close is
     still reported. Whether or not ownership moves, the fields are written: that is what the
     constructor does, and the [File] is read through [fd()] and [operator bool()] right after. *)
  let folly_file_from_fd this fd owns_fd : model =
    start_model
    @@ fun () ->
    let* takes_fd = folly_file_ctor_takes_fd in
    if not takes_fd then ret ()
    else
      let this = to_aval this in
      let fd = to_aval fd in
      let owns_fd = to_aval owns_fd in
      let* owns = as_constant_int owns_fd in
      match owns with
      | Some owns when owns <> 0 ->
          (* the [File] holds this very descriptor, and the ownership has just left the caller,
             so there is nothing on it left for anything to release *)
          remove_allocation_attr_transitively [fd]
          @@> write_field ~ref:this folly_file_owned_fd fd
          @@> folly_file_write_fields this ~fd ~owns_fd:(Some owns_fd)
      | _ ->
          (* The descriptor stays the caller's, so give [fd_] a value of its own instead of the
             caller's descriptor. [~File()] is declared out of line as well, so an unknown call
             stands in for it, and an unknown callee may release whatever it can reach: pointing
             [fd_] at the caller's descriptor would hand it that one, and the leak the caller
             really does have would stop being reported. Nothing here needs [fd_] to be the
             caller's descriptor, only for it not to be uninitialized. *)
          let* opaque = fresh () in
          folly_file_write_fields this ~fd:opaque ~owns_fd:(Some owns_fd)


  (* [folly::File::release()] returns the descriptor and leaves the [File] holding [-1], so the
     destructor closes nothing and the caller owns it again. It is declared out of line like the
     constructor, so nothing gave back the obligation the constructor forgot and a descriptor
     dropped after [release()] went unreported. Give it back to the very value the constructor
     took it from, not to a fresh one, so that closing either the returned descriptor or the
     variable the [File] was built from counts. Leaving [-1] behind matters as much as handing
     the descriptor over: it is what folly does, it stops a second [release()] handing out the
     same descriptor again, and while the [File] still pointed at the descriptor it was
     reachable from a live object and so could not be seen to leak at all. A [File] this model
     did not see take a descriptor has no such field, and then there is nothing to give back and
     nothing is claimed: one reached through a reference and one built in another procedure keep
     their leak unreported. The obligation also goes back without knowing whether something not
     modelled here has already discharged it, so a result passed to an opaque callee is reported,
     as it is without this model. *)
  let folly_file_release this : model =
    start_model
    @@ fun () ->
    let this = to_aval this in
    (* folly leaves [fd_ = -1] and [ownsFd_ = false] whether or not this model was watching *)
    let* () = folly_file_write_closed_fields this in
    let* owned = is_known_field this folly_file_owned_fd in
    if not owned then ret ()
    else
      let* fd = load_access ~deref:false this (FieldAccess folly_file_owned_fd) in
      let* held = as_constant_int fd in
      match held with
      | Some -1 ->
          assign_ret @= int (-1)
      | _ ->
          let* allocator = file_descriptor_allocator in
          let* minus_one = int (-1) in
          allocation allocator fd
          @@> write_field ~ref:this folly_file_owned_fd minus_one
          @@> assign_ret fd


  (* Close a descriptor a [folly::File] is holding. The same thing [close] does to a raw one,
     without its return value: [folly::File::close()] returns nothing. *)
  let discharge_tracked_fd fd =
    let fd_origin = ValueOrigin.unknown fd in
    check_fd_not_released fd_origin
    @@> disj
          [ prune_lt_int fd IntLit.zero
          ; (let* {callee_procname} = get_data in
             release_fd (FClose callee_procname) fd_origin ) ]


  (* The descriptor this [File] is holding right now, or [None] when it is holding none: either
     this model never saw it take one, or a previous [release()] or [close()] left the [-1]
     behind. Keeping the two apart is what stops a second call claiming anything. *)
  let folly_file_held_fd this =
    let* owned = is_known_field this folly_file_owned_fd in
    if not owned then ret None
    else
      let* fd = load_access ~deref:false this (FieldAccess folly_file_owned_fd) in
      let* held = as_constant_int fd in
      match held with Some -1 -> ret None | _ -> ret (Some fd)


  (* [folly::File::close()] closes the descriptor and leaves the [File] holding [-1]. Without it
     the model still believed the [File] held the descriptor, so a later [release()] handed the
     obligation back and a descriptor that had in fact been closed was reported as leaked. Leave
     the same [-1] behind as [release()] does, so a [release()] after a [close()] hands out
     nothing and a second [close()] closes nothing. *)
  let folly_file_close this : model =
    start_model
    @@ fun () ->
    let this = to_aval this in
    let* held = folly_file_held_fd this in
    let* () = folly_file_write_closed_fields this in
    match held with
    | None ->
        ret ()
    | Some fd ->
        let* minus_one = int (-1) in
        discharge_tracked_fd fd @@> write_field ~ref:this folly_file_owned_fd minus_one


  (* Whether two [File]s are the same object, so that the self-move guards below match folly's. *)
  let folly_file_same_object this other =
    exec_pure_operation (fun astate ->
        let canon aval = (AbductiveDomain.CanonValue.canon' astate (fst aval) :> AbstractValue.t) in
        AbstractValue.equal (canon this) (canon other) )


  (* A moved-from [folly::File] gives up its descriptor, so the obligation has to travel with it:
     the destination owns it and the source is left holding [-1]. Without this the field stayed
     on the source, the destination's [release()] found nothing to give back, and a leak after
     the move went unreported. Move ASSIGNMENT also closes whatever the destination was already
     holding, as folly does; on construction there is no field yet and that step does nothing.
     A [File] moved onto itself keeps its descriptor: folly's [operator=] does nothing when the
     two are the same object, and without this guard the model closed the descriptor and then
     moved it back from a source it had just emptied. *)
  (* Carry folly's own fields to the destination and leave the source closed, as folly's move
     does. A field the analysis has no value for is replaced by a fresh one rather than read:
     reading it would put a "must be initialized" obligation on the source onto every caller,
     and all that is needed here is that the destination's [fd_] is not left uninitialized. *)
  let folly_file_move_fields this other =
    let* fields = folly_file_fields in
    match fields with
    | None ->
        ret ()
    | Some (fd_field, owns_field) ->
        let carry field =
          let* known = is_known_field other field in
          let* v = if known then load_access ~deref:false other (FieldAccess field) else fresh () in
          write_field ~ref:this field v
        in
        let* () = carry fd_field in
        let* () = carry owns_field in
        folly_file_write_closed_fields other


  let folly_file_move_dsl this other =
    let* self = folly_file_same_object this other in
    if self then ret ()
    else
      let* overwritten = folly_file_held_fd this in
      let* () = match overwritten with None -> ret () | Some fd -> discharge_tracked_fd fd in
      let* moved = folly_file_held_fd other in
      let* () = folly_file_move_fields this other in
      match moved with
      | None ->
          ret ()
      | Some fd ->
          let* minus_one = int (-1) in
          write_field ~ref:this folly_file_owned_fd fd
          @@> write_field ~ref:other folly_file_owned_fd minus_one


  (* Two payloads is either [File(File&&)] or a [File(int fd)] whose defaulted [ownsFd] the
     frontend dropped; the callee's formals tell them apart. folly does not take ownership
     without [ownsFd], so the second only has fields to write -- but write them it must, for the
     same reason the two-argument constructor does, and with a value of their own for the same
     reason it uses one when it does not take the descriptor. *)
  let folly_file_move_construct this other : model =
    start_model
    @@ fun () ->
    let* takes_fd = folly_file_ctor_takes_fd in
    if takes_fd then
      let* opaque = fresh () in
      folly_file_write_fields (to_aval this) ~fd:opaque ~owns_fd:None
    else folly_file_move_dsl (to_aval this) (to_aval other)


  let folly_file_move_assign this other : model =
    start_model
    @@ fun () ->
    let this = to_aval this in
    folly_file_move_dsl this (to_aval other) @@> assign_ret this


  let unknown_syscall args : model_no_non_disj =
   fun {path; callee_procname; analysis_data= {tenv}; location; ret} astate ->
    let actuals =
      List.map (ValueOrigin.addr_hist_args args) ~f:(fun {FuncArg.arg_payload; typ} ->
          (arg_payload, typ) )
    in
    let<++> astate =
      PulseCallOperations.unknown_call tenv path location
        (SkippedKnownCall (callee_procname, CallEvent.NoSummary))
        (Some callee_procname) ~ret ~actuals ~formals_opt:None astate
    in
    astate


  (* [SYS_close] is 3 on x86_64, 6 on 32-bit x86 and ARM and on Darwin, and 57 on AArch64 and
     RISC-V; none of these targets has another system call with one of these numbers that takes a
     single integer *)
  let syscall number (fd : _ FuncArg.t) : model =
    start_model
    @@ fun () ->
    let* number_value = as_constant_int (to_aval number.FuncArg.arg_payload) in
    match number_value with
    | Some (3 | 6 | 57) when Typ.is_int fd.typ ->
        close_fd fd.arg_payload
    | _ ->
        lift_to_monad (lift_model (unknown_syscall [number; fd]))


  let fclose stream : model =
    start_model
    @@ fun () -> close_stream stream @@> disj [assign_ret @= int (-1 (* EOF *)); assign_ret @= int 0]


  let pclose stream : model =
    start_model
    @@ fun () -> close_stream stream @@> assign_ret (* exit status of the command *) @= fresh ()


  let closedir dirp : model =
    start_model
    @@ fun () ->
    close_stream dirp
    (* pretend [closedir] always succeeds, i.e. [dirp] was a valid stream descriptor or [free]
       above would have caught an error *)
    @@> (int 0 >>= assign_ret)


  let confstr buf size =
    start_model
    @@ fun () ->
    let* () =
      disj
        [ prune_ne_zero (to_aval size) @@> check_valid buf @@> overwrite_contents (to_aval buf)
        ; prune_eq_zero (to_aval size) @@> prune_eq_zero (to_aval buf) ]
    in
    fresh_nonneg () >>= assign_ret


  let fgetpos stream pos =
    start_model
    @@ fun () ->
    check_valid stream @@> overwrite_pointee pos
    @@> disj [assign_ret @= int 0; assign_ret @= int (-1)]


  let getcwd buf _size : model =
    start_model
    @@ fun () ->
    disj
      [ prune_eq_zero (to_aval buf) @@> ret_alloc_or_null CMalloc
      ; prune_ne_zero (to_aval buf)
        @@> check_valid buf
        @@> disj [assign_ret @= null; assign_ret (to_aval buf)] ]


  let gets str : model =
    start_model @@ fun () -> check_valid str @@> disj [assign_ret @= null; assign_ret (to_aval str)]


  let fgets str stream : model =
    start_model
    @@ fun () ->
    check_valid stream @@> check_valid str
    @@> disj [assign_ret @= null; assign_ret (to_aval str)]
    @@> data_dependency str [str; stream]


  let eof_or_count_ret () : unit DSL.model_monad =
    let* res = fresh () in
    prune_ge_int res IntLit.minus_one @@> assign_ret res


  (* the format is not parsed: any pointer argument may receive input *)
  let write_scanf_outputs inputs (args : ValueOrigin.t FuncArg.t list) : unit DSL.model_monad =
    list_iter args ~f:(fun {FuncArg.arg_payload= arg; typ} ->
        if Typ.is_pointer typ then havoc_pointee (to_aval arg) @@> data_dependency arg inputs
        else ret () )


  let has_n_conversion format =
    let len = String.length format in
    let rec after_percent i =
      if i >= len then false
      else
        match format.[i] with
        | 'n' ->
            true
        | '*' | '$' | '\'' | '0' .. '9' | 'h' | 'j' | 'l' | 'L' | 'm' | 'q' | 't' | 'z' ->
            after_percent (i + 1)
        | _ ->
            scan (i + 1)
    and scan i =
      if i >= len then false
      else if Char.equal format.[i] '%' then after_percent (i + 1)
      else scan (i + 1)
    in
    scan 0


  (* The result counts the assigned conversions, each of which consumes an argument. Nothing is
     assigned when it is 0 or EOF, except by [%n], which is not counted. *)
  let scanf_outputs_and_ret format inputs args : unit DSL.model_monad =
    let ret_between low high =
      let* res = fresh () in
      prune_ge_int res (IntLit.of_int low)
      @@> prune_lt_int res (IntLit.of_int (high + 1))
      @@> assign_ret res
    in
    let num_args = List.length args in
    let* format_str = as_constant_string (to_aval format) in
    match format_str with
    | Some format_str when not (has_n_conversion format_str) ->
        disj [ret_between (-1) 0; write_scanf_outputs inputs args @@> ret_between 1 num_args]
    | _ ->
        write_scanf_outputs inputs args @@> ret_between (-1) num_args


  let fscanf input format args : model =
    start_model
    @@ fun () ->
    check_valid input @@> check_valid format @@> scanf_outputs_and_ret format [input] args


  let scanf format args : model =
    start_model @@ fun () -> check_valid format @@> scanf_outputs_and_ret format [] args


  (* the outputs are behind the [va_list] argument, which is not modelled *)
  let vfscanf input format : model =
    start_model @@ fun () -> check_valid input @@> check_valid format @@> eof_or_count_ret ()


  let vscanf format : model = start_model @@ fun () -> check_valid format @@> eof_or_count_ret ()

  (* A NULL [*lineptr] gets a new buffer, which glibc, musl and macOS allocate even when the call
     fails. A non-NULL one may be reallocated, so it is not tracked anymore. *)
  let getdelim lineptr n stream : model =
    let lineptr = to_aval lineptr in
    start_model
    @@ fun () ->
    let* () = check_valid stream in
    let* old_buf = load lineptr in
    let new_buf =
      lift_to_monad_and_get_result
        (start_model @@ fun () -> Basic.return_alloc_not_null CMalloc None ~initialize:true)
    in
    let reallocated_buf =
      let* () = apply_unknown_effect old_buf in
      let* buf = fresh () in
      and_positive buf @@> ret buf
    in
    let* buf =
      disj [prune_eq_zero old_buf @@> new_buf; prune_ne_zero old_buf @@> reallocated_buf]
    in
    store ~ref:lineptr buf
    @@> (store ~ref:(to_aval n) @= fresh_nonneg ())
    @@> data_dependency (ValueOrigin.unknown buf) [stream]
    @@> eof_or_count_ret ()


  (* the stream may use [buf] until it is closed *)
  let setbuf stream buf : model =
    start_model @@ fun () -> check_valid stream @@> apply_unknown_effect (to_aval buf)


  (** What the procedure under analysis does with the addresses of its variables and fields, read
      off its SIL once: the type each identifier was loaded or returned with, and the variables and
      fields it exposes -- whose address it stores, indexes or passes to a call other than the C
      functions [memcpy] and [memmove] when their result is unused, or that it reads or writes with
      another type than theirs -- and whether it takes the address of an array element or does
      pointer arithmetic. Pulse keeps one cell per address whatever the type of the access, so the
      cell of an exposed variable or field may hold bytes another view wrote: after
      [*(unsigned char * )&x = 0] it holds 0, not the other bytes of [x]. The result of [memcpy] is
      its destination, so a used result is such a view. *)
  module CopyIndex = struct
    type t =
      { ident_types: Typ.t Ident.Map.t
      ; var_types: Typ.t Pvar.Map.t
      ; exposed_vars: Pvar.Set.t
      ; exposed_fields: Fieldname.Set.t
      ; interior_pointers: bool
      ; pointer_roots: bool Typ.Name.Hash.t
            (** whether a pointer to an object of a record may be a source, per record *) }

    let field_type tenv field =
      Tenv.lookup tenv (Fieldname.get_class_name field)
      |> Option.bind ~f:(fun {Struct.fields} ->
          List.find_map fields ~f:(fun {Struct.name; typ} ->
              Option.some_if (Fieldname.equal name field) typ ) )


    (** the calls the [memcpy] model below handles: the C functions, with their three arguments *)
    let is_copy (callee : Exp.t) args =
      match callee with
      | Const (Cfun (Procname.C {c_name})) -> (
          Int.equal (List.length args) 3
          &&
          match QualifiedCppName.to_qual_string c_name with
          | "memcpy" | "memmove" ->
              true
          | _ ->
              false )
      | _ ->
          false


    let build proc_desc tenv =
      (* the return variable too: nothing can point into it, and a store of the return type to it
         exposes nothing *)
      let var_types =
        (Procdesc.get_ret_var proc_desc, Procdesc.get_ret_type proc_desc)
        :: Procdesc.get_pvar_formals proc_desc
        @ List.map (Procdesc.get_locals proc_desc) ~f:(fun (local : ProcAttributes.var_data) ->
            (Pvar.mk local.name (Procdesc.get_proc_name proc_desc), local.typ) )
        |> List.fold ~init:Pvar.Map.empty ~f:(fun types (var, typ) -> Pvar.Map.add var typ types)
      in
      (* the identifiers used anywhere: the result of a copy that is one gives a view of its
         destination *)
      let used_idents =
        let used = ref Ident.Set.empty in
        let rec idents (exp : Exp.t) =
          match exp with
          | Var id ->
              used := Ident.Set.add id !used
          | UnOp (_, exp, _) | Exn exp | Cast (_, exp) | Lfield ({exp}, _, _) ->
              idents exp
          | BinOp (_, exp1, exp2) | Lindex (exp1, exp2) ->
              idents exp1 ;
              idents exp2
          | Closure {captured_vars} ->
              List.iter captured_vars ~f:(fun (exp, _) -> idents exp)
          | Sizeof {dynamic_length} ->
              Option.iter dynamic_length ~f:idents
          | Lvar _ | Const _ ->
              ()
        in
        Procdesc.iter_instrs
          (fun _ (instr : Sil.instr) ->
            match instr with
            | Load {e} ->
                idents e
            | Store {e1; e2} ->
                idents e1 ;
                idents e2
            | Prune (exp, _, _, _) ->
                idents exp
            | Call (_, callee, args, _, _) ->
                idents callee ;
                List.iter args ~f:(fun (arg, _) -> idents arg)
            | Metadata _ ->
                () )
          proc_desc ;
        !used
      in
      let ident_types = ref Ident.Map.empty in
      let exposed_vars = ref Pvar.Set.empty in
      let exposed_fields = ref Fieldname.Set.empty in
      let interior_pointers = ref false in
      let expose_var var = exposed_vars := Pvar.Set.add var !exposed_vars in
      let expose_field field = exposed_fields := Fieldname.Set.add field !exposed_fields in
      (* [exp] is a value: the address of every variable or field in it is exposed *)
      let rec value (exp : Exp.t) =
        match exp with
        | Lvar var ->
            expose_var var
        | Lfield ({exp}, field, _) ->
            expose_field field ;
            base exp
        | Lindex (exp, index) ->
            interior_pointers := true ;
            storage exp ;
            value index
        | BinOp ((PlusPI | MinusPI), exp1, exp2) ->
            interior_pointers := true ;
            value exp1 ;
            value exp2
        | UnOp (_, exp, _) | Exn exp | Cast (_, exp) ->
            value exp
        | BinOp (_, exp1, exp2) ->
            value exp1 ;
            value exp2
        | Closure {captured_vars} ->
            List.iter captured_vars ~f:(fun (exp, _) -> value exp)
        | Sizeof {dynamic_length} ->
            Option.iter dynamic_length ~f:value
        | Var _ | Const _ ->
            ()
      (* [exp] is the address of an object one of whose fields or elements is accessed *)
      and base (exp : Exp.t) =
        match exp with
        | Lvar _ ->
            ()
        | Lfield ({exp}, _, _) ->
            base exp
        | Lindex (exp, index) ->
            storage exp ;
            value index
        | _ ->
            value exp
      (* the elements of the array at [exp] are accessed: any of its bytes may be *)
      and storage (exp : Exp.t) =
        match exp with
        | Lvar var ->
            expose_var var
        | Lfield ({exp}, field, _) ->
            expose_field field ;
            base exp
        | _ ->
            base exp
      in
      (* [exp] is the address of a load or a store of type [typ] *)
      let access ~typ (exp : Exp.t) =
        let declared = Option.exists ~f:(Typ.equal_ignore_quals typ) in
        match exp with
        | Lvar var ->
            if not (declared (Pvar.Map.find_opt var var_types)) then expose_var var
        | Lfield ({exp}, field, _) ->
            if not (declared (field_type tenv field)) then expose_field field ;
            base exp
        | _ ->
            base exp
      in
      let define id typ = ident_types := Ident.Map.add id typ !ident_types in
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Load {id; e; typ} ->
              define id typ ;
              access ~typ e
          | Store {e1; typ; e2} ->
              access ~typ e1 ;
              value e2
          | Prune (exp, _, _, _) ->
              value exp
          | Call ((id, typ), callee, args, _, _) ->
              define id typ ;
              value callee ;
              let copy = is_copy callee args && not (Ident.Set.mem id used_idents) in
              List.iteri args ~f:(fun i ((arg : Exp.t), _) ->
                  match arg with
                  | Lvar _ when copy && i < 2 ->
                      ()
                  | Lfield ({exp}, _, _) when copy && i < 2 ->
                      base exp
                  | _ ->
                      value arg )
          | Metadata _ ->
              () )
        proc_desc ;
      { ident_types= !ident_types
      ; var_types
      ; exposed_vars= !exposed_vars
      ; exposed_fields= !exposed_fields
      ; interior_pointers= !interior_pointers
      ; pointer_roots= Typ.Name.Hash.create 4 }


    let key = DLS.new_key (fun () -> None)

    let () =
      if Config.is_checker_enabled Pulse then
        AnalysisGlobalState.register_dls_with_proc_desc_and_tenv key ~init:(fun proc_desc tenv ->
            Some (lazy (build proc_desc tenv)) )


    let get () = Option.map (DLS.get key) ~f:Lazy.force
  end

  (** the type [T] of the objects a copy of [size] bytes covers, when [size] says the count exactly:
      a bare [sizeof(T)] or [1 * sizeof(T)] ([`Size_of T]), or the constant 1 ([`One_byte]). The
      frontend drops a conversion to [_Bool] and keeps only the integer cast after it, so a cast
      around [sizeof] may hide another count; no conversion changes the constant 1. *)
  let exact_count (size : Exp.t) =
    let is_one exp =
      match Exp.ignore_cast exp with Const (Cint n) -> IntLit.isone n | _ -> false
    in
    match size with
    | Sizeof {typ} ->
        Some (`Size_of typ)
    | BinOp (Mult _, n, Sizeof {typ}) when is_one n ->
        Some (`Size_of typ)
    | BinOp (Mult _, Sizeof {typ}, n) when is_one n ->
        Some (`Size_of typ)
    | _ when is_one size ->
        Some `One_byte
    | _ ->
        None


  let scalar_byte_width (typ : Typ.t) =
    match typ.desc with
    | Tint ikind ->
        PulseContext.integer_widths ()
        |> Option.map ~f:(fun widths -> IntegerWidths.width_of_ikind widths ikind / 8)
    | Tfloat FFloat ->
        Some 4
    | Tfloat FDouble ->
        Some 8
    | _ ->
        None


  (** the fields from an object of type [src_typ] to the object of type [typ] that its first bytes
      hold: none for the object itself, else its first field, recursively, when the capture proved
      that this field starts at the first byte and spans its type *)
  let rec leading_fields tenv ~src_typ typ =
    if Typ.equal_ignore_quals src_typ typ then Some []
    else
      match src_typ.Typ.desc with
      | Tstruct name -> (
        match Tenv.lookup tenv name with
        | Some ({Struct.fields= {Struct.name= field; typ= field_typ} :: _} as struct_)
          when Struct.has_first_field_at_offset_zero struct_ ->
            leading_fields tenv ~src_typ:field_typ typ
            |> Option.map ~f:(fun fields -> field :: fields)
        | _ ->
            None )
      | _ ->
          None


  (** whether the cell at the end of [fields] from [root] is the only view of its bytes in the heap:
      no [*] or [[i]] cell at the root or at a record on the way, no field of another record at
      their addresses, and nothing but the [*] cell at the end. A part of the path that is not in
      the heap yet has no other view either. *)
  let path_is_current root fields astate =
    let other_views addr next_field =
      let addr = (AbductiveDomain.CanonValue.canon' astate addr :> AbstractValue.t) in
      AbductiveDomain.Memory.exists_edge addr astate ~f:(fun (access, _) ->
          match ((access : Access.t), next_field) with
          | Dereference, None ->
              false
          | FieldAccess other, Some field ->
              not (Typ.Name.equal (Fieldname.get_class_name other) (Fieldname.get_class_name field))
          | _ ->
              true )
    in
    let rec walk addr fields =
      match fields with
      | [] ->
          not (other_views addr None)
      | field :: fields -> (
          (not (other_views addr (Some field)))
          &&
          match AbductiveDomain.Memory.find_edge_opt addr (FieldAccess field) astate with
          | None ->
              true
          | Some (next, _) ->
              walk next fields )
    in
    walk root fields


  (** whether storage of type [typ] may hold an object of the record [name]: that record, a record
      or an array whose parts may hold it, byte storage or an array of scalars (storage reused
      through a cast), or a type the tenv does not describe; a pointer or another scalar does not *)
  let rec may_contain tenv ~visited (typ : Typ.t) name =
    match typ.desc with
    | Tptr _ | Tfun _ ->
        false
    | Tint (IChar | ISChar | IUChar) | Tvoid | TVar _ ->
        true
    | Tint _ | Tfloat _ ->
        false
    | Tarray {elt= {desc= Tint _ | Tfloat _ | Tvoid}} ->
        true
    | Tarray {elt} ->
        may_contain tenv ~visited elt name
    | Tstruct struct_name -> (
        Typ.Name.equal struct_name name
        || (not (List.mem visited struct_name ~equal:Typ.Name.equal))
           &&
           match Tenv.lookup tenv struct_name with
           | Some {Struct.fields; dummy= false} ->
               List.exists fields ~f:(fun ({typ= field_typ} : Struct.field) ->
                   may_contain tenv ~visited:(struct_name :: visited) field_typ name )
           | _ ->
               true )


  (** the type and the value of the scalar that a copy of [size] bytes from [src] to [dest] reads,
      when it is exactly the copy of one whole scalar object to another:
      - [dest] names a variable or a field of type [T], not a member of a union, that the procedure
        does not expose, and [size] is exactly [sizeof(T)];
      - [src] names a variable or a field of type [T], or an object that begins with a field of type
        [T] whose first byte is the object's (see [leading_fields]), along a path that crosses no
        union; through a pointer only such a field is read, as [p->f] reads it -- the cell of [*p]
        holds the bytes at [p] whatever the type that wrote them, eg [*(unsigned char * )&word] --
        and only when the pointer cannot point inside storage this procedure exposes: it takes no
        element address, does no pointer arithmetic, and exposes nothing that may hold the record;
      - no variable or field on the way is exposed, and no other view of the bytes is in the heap
        (see [path_is_current]). *)
  let read_whole_scalar ~dest_exp ~src ~src_exp size : (Typ.t * DSL.aval) option DSL.model_monad =
    let count =
      match exact_count size with
      | Some (`Size_of typ) when Option.is_none (scalar_byte_width typ) ->
          None
      | count ->
          count
    in
    (* the index is built only for a copy whose count may be a scalar transfer *)
    let index = Option.bind count ~f:(fun _ -> CopyIndex.get ()) in
    match (count, index) with
    | None, _ | _, None ->
        ret None
    | Some count, Some index -> (
        let* {analysis_data= {tenv}} = get_data in
        let unexposed_var var = not (Pvar.Set.mem var index.exposed_vars) in
        let unexposed_field field = not (Fieldname.Set.mem field index.exposed_fields) in
        let in_union field = Typ.Name.is_union (Fieldname.get_class_name field) in
        let var_type var = Pvar.Map.find_opt var index.var_types in
        let pointer_root_ok record_name =
          match Typ.Name.Hash.find_opt index.pointer_roots record_name with
          | Some ok ->
              ok
          | None ->
              let may_hold typ_opt =
                Option.value_map typ_opt ~default:true ~f:(fun typ ->
                    may_contain tenv ~visited:[] typ record_name )
              in
              let ok =
                (not index.interior_pointers)
                && Pvar.Set.for_all (fun var -> not (may_hold (var_type var))) index.exposed_vars
                && Fieldname.Set.for_all
                     (fun field -> not (may_hold (CopyIndex.field_type tenv field)))
                     index.exposed_fields
              in
              Typ.Name.Hash.replace index.pointer_roots record_name ok ;
              ok
        in
        let covers typ =
          match count with
          | `Size_of size_typ ->
              Typ.equal_ignore_quals size_typ typ && Option.is_some (scalar_byte_width typ)
          | `One_byte ->
              Option.exists (scalar_byte_width typ) ~f:(Int.equal 1)
        in
        let dest_typ =
          match (dest_exp : Exp.t) with
          | Lvar var when unexposed_var var ->
              var_type var
          | Lfield (_, field, _) when unexposed_field field && not (in_union field) ->
              CopyIndex.field_type tenv field
          | _ ->
              None
        in
        match Option.filter dest_typ ~f:covers with
        | None ->
            ret None
        | Some typ -> (
            let down obj_typ fields =
              leading_fields tenv ~src_typ:obj_typ typ |> Option.map ~f:(fun more -> fields @ more)
            in
            let source : (DSL.aval DSL.model_monad * Fieldname.t list) option =
              match (src_exp : Exp.t) with
              | Lvar var when unexposed_var var ->
                  Option.bind (var_type var) ~f:(fun var_typ -> down var_typ [])
                  |> Option.map ~f:(fun fields -> (eval_var var, fields))
              | Lfield _ -> (
                  let rec chain (exp : Exp.t) fields =
                    match exp with
                    | Lfield ({exp}, field, _) ->
                        chain exp (field :: fields)
                    | Lvar var when unexposed_var var ->
                        Some (`Declared (eval_var var), fields)
                    | Var _ ->
                        Some (`Pointer (read exp), fields)
                    | _ ->
                        None
                  in
                  match chain src_exp [] with
                  | Some (root, (first :: _ as fields)) when not (List.exists fields ~f:in_union)
                    -> (
                      let path =
                        Option.bind (List.last fields) ~f:(CopyIndex.field_type tenv)
                        |> Option.bind ~f:(fun last_typ -> down last_typ fields)
                      in
                      match (root, path) with
                      | `Declared root, Some path ->
                          Some (root, path)
                      | `Pointer root, Some path
                        when pointer_root_ok (Fieldname.get_class_name first) ->
                          Some (root, path)
                      | _ ->
                          None )
                  | _ ->
                      None )
              | Var id -> (
                match Ident.Map.find_opt id index.ident_types with
                | Some {Typ.desc= Tptr (({Typ.desc= Tstruct record_name} as pointee), _)} -> (
                  match leading_fields tenv ~src_typ:pointee typ with
                  | Some (_ :: _ as fields) when pointer_root_ok record_name ->
                      Some (ret (to_aval src), fields)
                  | _ ->
                      None )
                | _ ->
                    None )
              | _ ->
                  None
            in
            match source with
            | Some (root, fields) when List.for_all fields ~f:unexposed_field ->
                let* root = root in
                let* current = exec_pure_operation (path_is_current (fst root) fields) in
                if current then
                  let* cell =
                    list_fold fields ~init:root ~f:(fun addr field ->
                        access NoAccess addr (FieldAccess field) )
                  in
                  let* value = access NoAccess cell Dereference in
                  ret (Some (typ, value))
                else ret None
            | _ ->
                ret None ) )


  (* The destination is written through a [void *]: it is storage, and an occupant destroyed in
     place leaves the storage behind, so overwriting it is what the destruction was for. The
     source stays an ordinary check: no idiom reads back the bytes of an object someone has just
     destroyed, and that shape is worth keeping.

     A copy of one whole scalar object to another reads the source as a load of it would (see
     [read_whole_scalar]): the read goes into the pre, so repeated calls of a callee that tests the
     copy agree with each other. Every other copy gives the destination unknown contents. *)
  let memcpy {FuncArg.arg_payload= dest; exp= dest_exp} {FuncArg.arg_payload= src; exp= src_exp}
      size : model =
    start_model
    @@ fun () ->
    check_valid ~must_be_valid_reason:CppStorageOnly dest
    @@> check_valid src
    @@> (let* scalar_value = read_whole_scalar ~dest_exp ~src ~src_exp size in
         match scalar_value with
         | Some (typ, value) ->
             overwrite_object ~must_be_valid_reason:CppStorageOnly ~total:true dest (Some typ)
             @@> store ~must_be_valid_reason:CppStorageOnly ~ref:(to_aval dest) value
         | None ->
             overwrite_object ~must_be_valid_reason:CppStorageOnly ~src ~total:true dest
               (single_object_type size) )
    @@> data_dependency dest [src]
    @@> assign_ret (to_aval dest)


  (* [size] names the type of the destination only when it is written as a [sizeof]. Through a
     [void *] the size is usually a parameter instead, and then the bytes written are still
     written: the destination gets unknown contents, as it does for [memcpy]. Leaving it alone
     would keep it uninitialized, which it no longer is. *)
  let fill_object s size value : unit DSL.model_monad =
    check_valid ~must_be_valid_reason:CppStorageOnly s
    @@>
    match single_object_type size with
    | None ->
        overwrite_object ~must_be_valid_reason:CppStorageOnly s None
    | Some typ ->
        let* {path; analysis_data= {tenv}; location} = get_data in
        exec_command
          (AbductiveDomain.fold_pointer_targets tenv path
             (`Malloc (to_aval s))
             typ location
             ~f:(fun cell -> AbductiveDomain.Memory.add_edge path cell Dereference value location) )


  let memset s value size : model =
    start_model @@ fun () -> fill_object s size (to_aval value) @@> assign_ret (to_aval s)


  let bzero s size : model = start_model @@ fun () -> fill_object s size @= null

  let open_ = start_model ret_fd_or_minus_one

  let dup fd : model = start_model @@ fun () -> check_fd_not_closed fd @@> ret_fd_or_minus_one ()

  let unknown_call args =
    PulseModelsImport.Basic.skipped_known_call (ValueOrigin.addr_hist_args args)
    |> lift_model |> lift_to_monad


  (* treat the arguments like those of an unknown call so that [addr] and [addrlen], which receive
     the address of the peer, get havocked *)
  let accept sockfd args : model =
    start_model
    @@ fun () ->
    check_fd_not_closed (FuncArg.arg_payload sockfd)
    @@> unknown_call (sockfd :: args)
    @@> ret_fd_or_minus_one ()


  (* apart from the check of [fd], the call is treated as unknown, e.g. to havoc the buffers that it
     writes to *)
  let use_fd_dsl fd args = check_fd_not_closed (FuncArg.arg_payload fd) @@> unknown_call (fd :: args)

  let use_fd fd args : model = start_model @@ fun () -> use_fd_dsl fd args

  (* Asio's [socket_ops::close] and [descriptor_ops::close] retry: when [::close] fails with
     [EWOULDBLOCK] or [EAGAIN] they put the descriptor back into blocking mode with [::ioctl] and
     close it again. [close] leaves its return value unconstrained on the branch that releases the
     descriptor, and the error code is read through an unknown call, so that retry is a feasible
     path on which the descriptor is used and released a second time.

     Giving the wrapper a model of its own releases the descriptor exactly once and leaves the
     retry unanalysed. It is deliberately the narrowest thing that works: a caller retrying
     [::close] itself still reports, and no raw [::close] changes. The remaining arguments are
     treated as an unknown call would treat them, so the state and error-code out-parameters the
     body writes are havocked rather than left at their incoming values -- a caller that handles a
     close failure keeps both of its branches. *)
  let asio_close fd args : model =
    start_model @@ fun () -> unknown_call args @@> close_fd (FuncArg.arg_payload fd)


  (* [F_DUPFD] is 0 wherever it is defined; [F_DUPFD_CLOEXEC] is 1030 on Linux and 67 on Darwin and
     the BSDs. These two return a descriptor of their own, so the result is not a function of the
     arguments: two calls hand back two different descriptors, and closing both is not a double
     close. The other commands read or set flags, and leaving them alone keeps two reads of the
     same flags equal to each other. *)
  let returns_new_descriptor = function 0 | 67 | 1030 -> true | _ -> false

  let fcntl fd (cmd : _ FuncArg.t) args : model =
    start_model
    @@ fun () ->
    let* cmd_value = as_constant_int (to_aval cmd.FuncArg.arg_payload) in
    let use = use_fd_dsl fd (cmd :: args) in
    match cmd_value with
    | Some command when returns_new_descriptor command ->
        use @@> assign_ret @= fresh ()
    | _ ->
        use


  let fd_pair fds : model =
    start_model
    @@ fun () ->
    (* descriptors stored through the result of pointer arithmetic such as [fds + 2 * i], or through
       a pointer returned by an unknown function such as [std::array::data()], would be unreachable
       for Pulse, i.e. leaked, right away *)
    let* returned_from_unknown =
      AddressAttributes.get_valid_returned_from_unknown (ValueOrigin.value fds)
      |> exec_pure_operation
    in
    let track_fds =
      match (fds : ValueOrigin.t) with
      | Unknown _ ->
          false
      | InMemory _ | OnStack _ ->
          Option.is_none returned_from_unknown
    in
    let new_fd_at index =
      let* index = int index in
      let* cell = access NoAccess (to_aval fds) (ArrayAccess (StdTyp.int, fst index)) in
      let* fd = fresh () in
      let* () =
        if track_fds then
          let* allocator = file_descriptor_allocator in
          allocation allocator fd
        else ret ()
      in
      and_positive fd @@> store ~ref:cell fd
    in
    disj [assign_ret @= int (-1); new_fd_at 0 @@> new_fd_at 1 @@> assign_ret @= int 0]


  let fopen path mode : model =
    start_model
    @@ fun () ->
    check_valid path @@> check_valid mode @@> ret_stream_or_null () @@> data_dependency_to_ret [path]


  let fprintf stream format args =
    start_model
    @@ fun () ->
    check_valid stream @@> check_valid format
    @@> data_dependency stream (format :: args)
    @@> assign_ret (* pretend [fprintf] always succeeds *) @= fresh_nonneg ()


  let sprintf str format args =
    start_model
    @@ fun () ->
    check_valid str @@> check_valid format
    @@> data_dependency str (format :: args)
    @@> assign_ret (* pretend [snprintf] always succeeds *) @= fresh_nonneg ()


  let snprintf str size format args =
    start_model
    @@ fun () ->
    disj
      [ prune_eq_zero (to_aval size) @@> check_valid format @@> assign_ret @= fresh_nonneg ()
      ; prune_ne_zero (to_aval size) @@> lift_to_monad (sprintf str format args) ]


  let vsnprintf str size =
    start_model
    @@ fun () ->
    disj [prune_eq_zero (to_aval size); prune_ne_zero (to_aval size) @@> check_valid str]
    @@> assign_ret @= fresh ()


  let fputs s stream =
    start_model
    @@ fun () ->
    check_valid stream @@> check_valid s @@> data_dependency stream [s] @@> assign_ret
    (* pretend [fputs] always succeeds *) @= fresh_nonneg ()


  (* the new stream owns [fd], which stays open, but a failure leaves [fd] to the caller *)
  let stream_of_fd fd =
    check_fd_not_released fd
    @@> disj
          [ assign_ret @= null
          ; ( (let* {callee_procname} = get_data in
               release_fd (HandedOverToStream callee_procname) fd )
            @@> let* allocator = file_descriptor_allocator in
                Basic.return_alloc_not_null allocator None ~initialize:true ) ]


  let fdopen fd mode : model = start_model @@ fun () -> check_valid mode @@> stream_of_fd fd

  (* the returned stream owns [fd] and [closedir] releases it, but a failure leaves [fd] with the
     caller. This is upstream's model (facebook/infer #2298, commit a07b05c449) written with this
     file's helpers: on frontier [FileDescriptor] and [FClose] carry a [Procname.t], so upstream's
     body does not type-check here; [stream_of_fd] is that same model with the procname threaded
     through. *)
  let fdopendir fd : model = start_model @@ fun () -> stream_of_fd fd

  let opendir path : model = start_model @@ fun () -> check_valid path @@> ret_stream_or_null ()

  let tmpfile : model = start_model ret_stream_or_null

  let putc c stream : model =
    start_model
    @@ fun () ->
    check_valid stream
    @@> disj [assign_ret @= int (-1); assign_ret (to_aval c)]
    @@> data_dependency stream [c]


  let read_common fd buf count size_exp =
    disj
      [ prune_ne_zero (to_aval count)
        @@> check_valid buf
        @@> overwrite_object buf (single_object_type size_exp)
        @@> data_dependency buf [fd] @@> assign_ret @= fresh_nonneg ()
      ; prune_eq_zero (to_aval count) @@> assign_ret @= int 0 ]


  let read_fd fd buf {FuncArg.arg_payload= count; exp= count_exp} =
    start_model @@ fun () -> check_fd_not_closed fd @@> read_common fd buf count count_exp


  let fread ptr size {FuncArg.arg_payload= nmemb; exp= nmemb_exp} stream =
    start_model
    @@ fun () ->
    check_valid stream @@> read_common stream ptr nmemb (Exp.BinOp (Mult None, size, nmemb_exp))


  let shmget : model = start_model @@ fun () -> ret_alloc_or_minus_one CMalloc

  let statfs path buf =
    start_model
    @@ fun () ->
    check_valid path @@> overwrite_pointee buf @@> disj [assign_ret @= int 0; assign_ret @= int (-1)]


  let stpcpy dst src : model =
    start_model
    @@ fun () ->
    (store ~ref:(to_aval dst) @= fresh_nonneg ())
    @@> check_valid src @@> data_dependency dst [src] @@> assign_ret @= fresh_nonneg ()


  let memchr str _c : model =
    start_model @@ fun () -> check_valid str @@> null_or_nonneg_non_det_ret ()


  let strchr str c : model =
    start_model
    @@ fun () ->
    let* () = check_valid str in
    let* needle_is_zero =
      exec_pure_operation (fun astate -> PulseArithmetic.is_known_zero astate (ValueOrigin.value c))
    in
    if needle_is_zero then
      (* The terminating NUL belongs to the searched string. Unlike bounded memory searches,
         strchr and strrchr always find it on a normal return. *)
      let* result = fresh_nonneg () in
      prune_positive result @@> assign_ret result
    else null_or_nonneg_non_det_ret ()


  let strcpy dst src : model =
    start_model
    @@ fun () ->
    (store ~ref:(to_aval dst) @= fresh_nonneg ())
    @@> check_valid src @@> data_dependency dst [src]
    @@> assign_ret (to_aval dst)


  let strdup str : model =
    start_model
    @@ fun () ->
    check_valid str
    @@> alloc_common_dsl ~null_case:true ~initialize:true CMalloc None
    @@> data_dependency_to_ret [str]


  let strpbrk str accept : model =
    start_model
    @@ fun () -> check_valid str @@> check_valid accept @@> null_or_nonneg_non_det_ret ()


  (* [strsep] returns NULL only when [*stringp] is NULL. Otherwise it returns [*stringp] and moves
     [*stringp] past the next delimiter, or to NULL after the last token. An unknown [*stringp] is
     not split on: pruning it to NULL would make dereferencing the result a manifest issue. *)
  let strsep stringp delim : model =
    start_model
    @@ fun () ->
    check_valid delim
    @@>
    let* str = load (to_aval stringp) in
    let* str_value = as_constant_int str in
    match str_value with
    | Some 0 ->
        assign_ret @= null
    | _ ->
        disj [store ~ref:(to_aval stringp) @= null; store ~ref:(to_aval stringp) @= fresh ()]
        @@> assign_ret str


  let strstr haystack needle : model =
    start_model
    @@ fun () -> check_valid haystack @@> check_valid needle @@> null_or_nonneg_non_det_ret ()


  (* [*endptr] gets a fresh non-NULL pointer rather than [str] itself, which would make the usual
     [end == str] check (nothing parsed) always true and prune the success path. *)
  let strtol str endptr : model =
    start_model
    @@ fun () ->
    let* () = check_valid str in
    let* end_ = fresh () in
    let* () =
      disj
        [ prune_eq_zero (to_aval endptr)
        ; prune_ne_zero (to_aval endptr)
          @@> and_positive end_
          @@> store ~ref:(to_aval endptr) end_
          @@> data_dependency (ValueOrigin.unknown end_) [str] ]
    in
    (assign_ret @= fresh ()) @@> data_dependency_to_ret [str]


  let time tloc =
    start_model
    @@ fun () ->
    let* t = fresh () in
    let* () =
      disj
        [prune_eq_zero (to_aval tloc); prune_ne_zero (to_aval tloc) @@> store ~ref:(to_aval tloc) t]
    in
    assign_ret t


  let write fd buf count =
    start_model
    @@ fun () ->
    disj
      [ prune_ne_zero (to_aval count)
        @@> check_valid buf @@> data_dependency fd [buf] @@> assign_ret @= fresh_nonneg ()
      ; prune_eq_zero (to_aval count) @@> assign_ret @= int 0 ]


  let write_fd fd buf count =
    start_model @@ fun () -> check_fd_not_closed fd @@> (write fd buf count |> lift_to_monad)


  let fwrite ptr size stream =
    start_model @@ fun () -> check_valid stream @@> (write stream ptr size |> lift_to_monad)


  let assertion_error _ : model = start_model @@ fun () -> report_assert_error

  let unreachable_path _ : model = start_model @@ fun () -> unreachable

  (* The [va_list] records how many arguments were read so far. The [n]th variadic argument is
     passed by the caller through [PulseOperations.va_args_global n], see
     [PulseCallOperations.bind_variadic_actuals]. *)
  let va_list_cursor =
    Fieldname.make (Typ.CStruct (QualifiedCppName.of_qual_string "__infer_va_list")) "cursor"


  let va_start va_list : model =
    start_model
    @@ fun () ->
    let* zero = int 0 in
    store_field ~ref:(to_aval va_list) va_list_cursor zero


  let va_copy dest src : model =
    start_model
    @@ fun () ->
    let* cursor = load_access (to_aval src) (FieldAccess va_list_cursor) in
    store_field ~ref:(to_aval dest) va_list_cursor cursor


  let va_arg va_list : model =
    start_model
    @@ fun () ->
    let va_list = to_aval va_list in
    let* cursor = load_access va_list (FieldAccess va_list_cursor) in
    let* n_opt = as_constant_int cursor in
    match n_opt with
    | None ->
        assign_ret @= fresh ()
    | Some n ->
        let* next = binop_int (PlusA None) cursor IntLit.one in
        let* () = store_field ~ref:va_list va_list_cursor next in
        let* {ret= _, ret_typ} = get_data in
        if Typ.is_struct ret_typ then assign_ret @= fresh ()
        else
          let* arg = eval_var (PulseOperations.va_args_global n) in
          assign_ret @= load arg
end

(** Reference: https://gcc.gnu.org/onlinedocs/gcc/_005f_005fatomic-Builtins.html

    Model these atomic operations as just their regular, non-concurrency-aware version. *)
module Atomic = struct
  open DSL.Syntax

  let atomic_load_n ptr = start_model @@ fun () -> load (to_aval ptr) >>= assign_ret

  let atomic_load ptr ret = start_model @@ fun () -> load (to_aval ptr) >>= store ~ref:(to_aval ret)

  let atomic_store_n ref obj = start_model @@ fun () -> store ~ref:(to_aval ref) (to_aval obj)

  let atomic_store ref obj =
    start_model @@ fun () -> load (to_aval obj) >>= store ~ref:(to_aval ref)


  (** This built-in function implements an atomic exchange operation. It writes val into *ptr, and
      returns the previous contents of *ptr. *)
  let atomic_exchange_n ptr val_ =
    let ptr = to_aval ptr in
    let val_ = to_aval val_ in
    start_model
    @@ fun () ->
    let* prev_ptr = load ptr in
    store ~ref:ptr val_ @@> assign_ret prev_ptr


  (** This is the generic version of an atomic exchange. It stores the contents of *val into *ptr.
      The original value of *ptr is copied into *ret. *)
  let atomic_exchange ptr val_ ret =
    let ptr = to_aval ptr in
    let val_ = to_aval val_ in
    let ret = to_aval ret in
    start_model
    @@ fun () ->
    let* prev_ptr = load ptr in
    (store ~ref:ptr @= load val_) @@> store ~ref:ret prev_ptr


  (** pretend this always succeeds since we don't model parallelism *)
  let atomic_compare_exchange_n ptr expected desired =
    let ptr = to_aval ptr in
    let desired = to_aval desired in
    start_model @@ fun () -> check_valid expected @@> store ~ref:ptr desired @@> assign_ret @= int 1


  (** The function is virtually identical to __atomic_compare_exchange_n, except the desired value
      is also a pointer. *)
  let atomic_compare_exchange ptr expected desired =
    let ptr = to_aval ptr in
    let desired = to_aval desired in
    start_model
    @@ fun () -> check_valid expected @@> (store ~ref:ptr @= load desired) @@> assign_ret @= int 1


  let do_atomic_op op v1 v2 =
    match op with
    | `Add ->
        binop (PlusA None) v1 v2
    | `Sub ->
        binop (MinusA None) v1 v2
    | `And ->
        binop BAnd v1 v2
    | `Xor ->
        binop BXor v1 v2
    | `Or ->
        binop BOr v1 v2
    | `Nand ->
        unop Neg @= binop BAnd v1 v2


  let atomic_op_fetch pre_or_post op ptr val_ =
    let ptr = to_aval ptr in
    let val_ = to_aval val_ in
    start_model
    @@ fun () ->
    let* pre = load ptr in
    let* result = do_atomic_op op pre val_ in
    store ~ref:ptr result @@> assign_ret @@ match pre_or_post with `Pre -> pre | `Post -> result


  (** This built-in function performs an atomic test-and-set operation on the byte at *ptr. The byte
      is set to some implementation defined nonzero "set" value and the return value is true if and
      only if the previous contents were "set". It should be only used for operands of type bool or
      char. For other types only part of the value may be set. *)
  let atomic_test_and_set ptr =
    let ptr = to_aval ptr in
    start_model
    @@ fun () ->
    let* set = fresh () in
    let* () = prune_gt set @= int 0 in
    store ~ref:ptr set


  (** This built-in function performs an atomic clear operation on *ptr. After the operation, *ptr
      contains 0. *)
  let atomic_clear ptr =
    let ptr = to_aval ptr in
    start_model @@ fun () -> store ~ref:ptr @= int 0
end

module Glib = struct
  open DSL.Syntax

  let g_malloc size =
    start_model
    @@ fun () ->
    disj
      [ prune_eq_zero (to_aval @@ FuncArg.arg_payload size) @@> assign_ret @= null
      ; prune_ne_zero (to_aval @@ FuncArg.arg_payload size)
        @@> lift_to_monad
        @@ alloc_common ~initialize:false ~null_case:false ~desc:"g_malloc" CMalloc
             (Some (FuncArg.exp size)) ]


  let g_realloc pointer size =
    start_model
    @@ fun () ->
    disj
      [ prune_eq_zero (to_aval @@ FuncArg.arg_payload size) @@> assign_ret @= null
      ; prune_ne_zero (to_aval @@ FuncArg.arg_payload size)
        @@> lift_to_monad
        @@ realloc_common ~null_case:false ~desc:"g_realloc" CMalloc pointer (FuncArg.exp size) ]
end

module Xlib = struct
  open DSL.Syntax

  let xGetAtomName =
    alloc_common ~null_case:true ~initialize:false ~desc:"XGetAtomName" CMalloc None


  let xFree pointer =
    start_model
    @@ fun () ->
    prune_ne_zero (to_aval @@ FuncArg.arg_payload pointer) @@> lift_to_monad (free pointer)
end

let matchers : matcher list =
  let open ProcnameDispatcher.Call in
  let open DSL.Syntax in
  let int_ptr_typ = Typ.mk_ptr StdTyp.int in
  (* user code may define functions named like the getline family with other signatures; [size_t]
     is [unsigned long] on LP64 targets and [unsigned int] on ILP32 ones *)
  let getline_family size_t =
    let char_ptr_ptr = Typ.mk_ptr (Typ.mk_ptr StdTyp.char) in
    let size_t_ptr = Typ.mk_ptr (Typ.mk (Tint size_t)) in
    [ -"getdelim"
      <>$ capt_arg_payload_of_prim_typ char_ptr_ptr
      $+ capt_arg_payload_of_prim_typ size_t_ptr
      $+ any_arg_of_prim_typ StdTyp.int $+ capt_arg_payload $--> getdelim
    ; -"getline"
      <>$ capt_arg_payload_of_prim_typ char_ptr_ptr
      $+ capt_arg_payload_of_prim_typ size_t_ptr
      $+ capt_arg_payload $--> getdelim ]
  in
  let match_regexp_opt r_opt (_tenv, proc_name) _ =
    Option.exists r_opt ~f:(fun r ->
        let s = Procname.to_string proc_name in
        Str.string_match r s 0 )
  in
  let rev_compose1 model2 model1 = compose1 model1 model2 in
  let ignore_arg model _arg = model in
  let ignore_args2 model _arg1 _arg2 = model in
  let taint_ret_from_arg arg = start_model @@ fun () -> data_dependency_to_ret [arg] in
  let map_context_tenv f (x, _) = f x in
  [ +BuiltinDecl.(match_builtin free) <>$ capt_arg $--> free
  ; +BuiltinDecl.(match_builtin __builtin_va_start) <>$ capt_arg_payload $+...$--> va_start
  ; +BuiltinDecl.(match_builtin __builtin_va_copy)
    <>$ capt_arg_payload $+ capt_arg_payload $--> va_copy
  ; +BuiltinDecl.(match_builtin __builtin_va_arg) <>$ capt_arg_payload $--> va_arg
  ; +match_regexp_opt Config.pulse_model_free_pattern &::.*++> free_from_list
  ; -"realloc" <>$ capt_arg $+ capt_exp $--> realloc ~null_case:true
  ; +match_regexp_opt Config.pulse_model_realloc_pattern
    <>$ capt_arg $+ capt_exp $+...$--> custom_realloc ~null_case:true
  ; +BuiltinDecl.(match_builtin __call_c_function_ptr) $ capt_arg $++$--> call_c_function_ptr
  ; ( -"accept" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $+ capt_arg
    $--> fun sockfd addr addrlen -> accept sockfd [addr; addrlen] )
  ; ( -"accept4" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $+ capt_arg $+ capt_arg
    $--> fun sockfd addr addrlen flags -> accept sockfd [addr; addrlen; flags] )
  ; -"access" <>$ capt_arg_payload $+ any_arg
    $--> compose1 valid_arg (ignore_arg zero_or_minus_one_ret)
  ; -"android_fdsan_close_with_tag"
    <>$ capt_arg_payload_of_prim_typ StdTyp.int
    $+ any_arg $--> close
    (* both the Boost and the standalone distribution of Asio, and both the socket and the
       descriptor flavour of the wrapper *)
  ; ( -"asio" &:: "detail" &:: "descriptor_ops" &:: "close" <>$ capt_arg_of_prim_typ StdTyp.int
    $++$--> fun fd args -> asio_close fd args )
  ; ( -"asio" &:: "detail" &:: "socket_ops" &:: "close" <>$ capt_arg_of_prim_typ StdTyp.int
    $++$--> fun fd args -> asio_close fd args )
  ; ( -"boost" &:: "asio" &:: "detail" &:: "descriptor_ops" &:: "close"
    <>$ capt_arg_of_prim_typ StdTyp.int
    $++$--> fun fd args -> asio_close fd args )
  ; ( -"boost" &:: "asio" &:: "detail" &:: "socket_ops" &:: "close"
    <>$ capt_arg_of_prim_typ StdTyp.int
    $++$--> fun fd args -> asio_close fd args )
  ; -"asctime" <>$ capt_arg_payload
    $--> compose1 (ignore_arg @@ start_model @@ null_or_nonneg_non_det_ret) taint_ret_from_arg
  ; ( -"__assert_fail" <>$ capt_arg
    $--> if Config.pulse_report_assert then assertion_error else unreachable_path )
  ; -"__atomic_load_n" <>$ capt_arg_payload $+ any_arg $--> Atomic.atomic_load_n
  ; -"__atomic_load" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg $--> Atomic.atomic_load
  ; -"__atomic_store_n" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_store_n
  ; -"__atomic_store" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg $--> Atomic.atomic_store
  ; -"__atomic_exchange_n" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_exchange_n
  ; -"__atomic_exchange" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_exchange
  ; -"__atomic_compare_exchange" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload
    $+ any_arg $+ any_arg $+ any_arg $--> Atomic.atomic_compare_exchange
  ; -"__atomic_compare_exchange_n" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload
    $+ any_arg $+ any_arg $+ any_arg $--> Atomic.atomic_compare_exchange_n
  ; -"__atomic_add_fetch" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_op_fetch `Post `Add
  ; -"__atomic_sub_fetch" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_op_fetch `Post `Sub
  ; -"__atomic_and_fetch" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_op_fetch `Post `And
  ; -"__atomic_xor_fetch" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_op_fetch `Post `Xor
  ; -"__atomic_or_fetch" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_op_fetch `Post `Or
  ; -"__atomic_nand_fetch" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_op_fetch `Post `Nand
  ; -"__atomic_fetch_add" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_op_fetch `Pre `Add
  ; -"__atomic_fetch_sub" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_op_fetch `Pre `Sub
  ; -"__atomic_fetch_and" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_op_fetch `Pre `And
  ; -"__atomic_fetch_xor" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_op_fetch `Pre `Xor
  ; -"__atomic_fetch_or" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_op_fetch `Pre `Or
  ; -"__atomic_fetch_nand" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> Atomic.atomic_op_fetch `Pre `Nand
  ; -"__atomic_test_and_set" <>$ capt_arg_payload $+ any_arg $--> Atomic.atomic_test_and_set
  ; -"__atomic_clear" <>$ capt_arg_payload $+ any_arg $--> Atomic.atomic_clear
  ; -"__builtin_memset" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_exp $--> memset
  ; -"bzero" <>$ capt_arg_payload $+ capt_exp $--> bzero
  ; -"clearerr" <>$ capt_arg_payload $--> valid_arg
  ; -"close" <>$ capt_arg_payload_of_prim_typ StdTyp.int $--> close
  ; -"closedir" <>$ capt_arg $--> closedir
  ; -"confstr" <>$ any_arg $+ capt_arg_payload $+ capt_arg_payload $--> confstr
  ; -"creat" <>$ any_arg $+ any_arg $--> open_
  ; -"creat64" <>$ any_arg $+ any_arg $--> open_
  ; -"ctime" <>$ capt_arg_payload
    $--> compose1 (ignore_arg @@ start_model @@ null_or_nonneg_non_det_ret) taint_ret_from_arg
  ; -"dup" <>$ capt_arg_payload_of_prim_typ StdTyp.int $--> dup
  ; -"epoll_create" <>$ any_arg $--> open_
  ; -"epoll_create1" <>$ any_arg $--> open_
  ; -"eventfd" <>$ any_arg $+ any_arg $--> open_
  ; -"explicit_bzero" <>$ capt_arg_payload $+ capt_exp $--> bzero
  ; -"fclose" <>$ capt_arg $--> fclose
  ; -"fcntl" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $++$--> fcntl
  ; (-"fdatasync" <>$ capt_arg_of_prim_typ StdTyp.int $--> fun fd -> use_fd fd [])
  ; -"fdopen" <>$ capt_arg_payload_of_prim_typ StdTyp.int $+ capt_arg_payload $--> fdopen
  ; -"fdopendir" <>$ capt_arg_payload_of_prim_typ StdTyp.int $--> fdopendir
  ; -"feof" <>$ capt_arg_payload $--> compose1 valid_arg (ignore_arg non_det_ret)
  ; -"ferror" <>$ capt_arg_payload $--> compose1 valid_arg (ignore_arg non_det_ret)
  ; -"fflush" <>$ capt_arg_payload $--> compose1 null_or_valid_arg (ignore_arg non_det_ret)
  ; -"fgetc" <>$ capt_arg_payload
    $--> (valid_arg |> rev_compose1 (ignore_arg non_det_ret) |> rev_compose1 taint_ret_from_arg)
  ; -"fgetpos" <>$ capt_arg_payload $+ capt_arg $--> fgetpos
  ; -"fgets" <>$ capt_arg_payload $+ any_arg $+ capt_arg_payload $--> fgets
  ; -"fileno" <>$ capt_arg_payload $--> compose1 valid_arg (ignore_arg non_det_ret)
  ; -"folly" &:: "File" &:: "File" <>$ capt_arg_payload $+ capt_arg_payload
    $--> folly_file_move_construct
  ; -"folly" &:: "File" &:: "File" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload
    $--> folly_file_from_fd
  ; -"folly" &:: "File" &:: "close" <>$ capt_arg_payload $--> folly_file_close
  ; (* a thin retrying wrapper around [close], declared in a header and defined in another
       translation unit. Without this the descriptor is handed to a callee with no body and no
       model, so an RAII wrapper that closes through it looks like a leak however carefully it
       is written -- and a double close through it is not reported at all. *)
    -"folly" &:: "closeNoInt" <>$ capt_arg_payload_of_prim_typ StdTyp.int $--> close
  ; -"folly" &:: "File" &:: "operator=" <>$ capt_arg_payload $+ capt_arg_payload
    $--> folly_file_move_assign
  ; -"folly" &:: "File" &:: "release" <>$ capt_arg_payload $--> folly_file_release
  ; -"fopen" <>$ capt_arg_payload $+ capt_arg_payload $--> fopen
  ; -"fprintf" <>$ capt_arg_payload $+ capt_arg_payload $+++$--> fprintf
  ; -"fputc" <>$ capt_arg_payload $+ capt_arg_payload $--> putc
  ; -"fputs" <>$ capt_arg_payload $+ capt_arg_payload $--> fputs
  ; -"fread" <>$ capt_arg_payload $+ capt_exp $+ capt_arg $+ capt_arg_payload $--> fread
  ; -"fscanf" <>$ capt_arg_payload $+ capt_arg_payload $++$--> fscanf
  ; -"fsctl" <>$ capt_arg_payload $+ any_arg $+ capt_arg_payload $+ any_arg
    $--> compose2 valid_and_null_or_valid_args (ignore_args2 zero_or_minus_one_ret)
  ; -"fseek" <>$ capt_arg_payload $+ any_arg $+ any_arg
    $--> compose1 valid_arg (ignore_arg zero_or_minus_one_ret)
  ; -"fseeko" <>$ capt_arg_payload $+ any_arg $+ any_arg
    $--> compose1 valid_arg (ignore_arg zero_or_minus_one_ret)
  ; -"fseeko64" <>$ capt_arg_payload $+ any_arg $+ any_arg
    $--> compose1 valid_arg (ignore_arg zero_or_minus_one_ret)
  ; -"fsetpos" <>$ capt_arg_payload $+ any_arg
    $--> compose1 valid_arg (ignore_arg zero_or_minus_one_ret)
  ; -"fsetpos" <>$ capt_arg_payload $+ capt_arg_payload
    $--> compose2 valid_args2 (ignore_args2 zero_or_minus_one_ret)
  ; (-"fstat" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $--> fun fd buf -> use_fd fd [buf])
  ; (-"fsync" <>$ capt_arg_of_prim_typ StdTyp.int $--> fun fd -> use_fd fd [])
  ; -"ftell" <>$ capt_arg_payload $--> compose1 valid_arg (ignore_arg non_det_or_minus_one_ret)
  ; -"ftello" <>$ capt_arg_payload $--> compose1 valid_arg (ignore_arg non_det_or_minus_one_ret)
  ; -"ftello64" <>$ capt_arg_payload $--> compose1 valid_arg (ignore_arg non_det_or_minus_one_ret)
  ; ( -"ftruncate" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg
    $--> fun fd length -> use_fd fd [length] )
  ; -"fwrite" <>$ capt_arg_payload $+ any_arg $+ capt_arg_payload $+ capt_arg_payload $--> fwrite
  ; -"g_free" <>$ capt_arg $--> free
  ; -"g_malloc" <>$ capt_arg $--> Glib.g_malloc
  ; -"g_realloc" <>$ capt_arg $+ capt_arg $--> Glib.g_realloc
  ; -"getc" <>$ capt_arg_payload
    $--> (valid_arg |> rev_compose1 (ignore_arg non_det_ret) |> rev_compose1 taint_ret_from_arg)
  ; -"getcwd" <>$ capt_arg_payload $+ capt_arg_payload $--> getcwd
  ; -"getenv" <>$ capt_arg_payload $--> compose1 valid_arg (ignore_arg null_or_non_det_ret)
  ; -"getlogin" $$--> start_model @@ null_or_nonneg_non_det_ret
  ; -"getpwent" $$--> start_model @@ null_or_nonneg_non_det_ret
  ; -"getpwnam" <>$ any_arg $--> start_model @@ null_or_nonneg_non_det_ret
  ; -"getpwuid" <>$ any_arg $--> start_model @@ null_or_nonneg_non_det_ret
  ; -"gets" <>$ capt_arg_payload $--> gets
  ; -"gmtime" <>$ any_arg $--> start_model @@ null_or_nonneg_non_det_ret
  ; -"gtk_type_check_object_cast" <>$ capt_arg_payload $+ any_arg $--> assume_not_null
  ; -"gzdopen" <>$ capt_arg_payload_of_prim_typ StdTyp.int $+ capt_arg_payload $--> fdopen
  ; -"inotify_init" $$--> open_
  ; -"inotify_init1" <>$ any_arg $--> open_
  ; ( -"ioctl" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg
    $++$--> fun fd request args -> use_fd fd (request :: args) )
  ; -"localtime" <>$ any_arg $--> start_model @@ null_or_nonneg_non_det_ret
  ; -"longjmp" <>$ any_arg $+ any_arg $--> Basic.early_exit ~kind:UnknownExit
  ; ( -"lseek" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $+ capt_arg
    $--> fun fd offset whence -> use_fd fd [offset; whence] )
  ; -"luaL_typeerror" <>$ any_arg $+ any_arg $+ any_arg $--> Basic.early_exit ~kind:UnknownExit
  ; -"luaL_error" <>$ any_arg $+...$--> Basic.early_exit ~kind:UnknownExit
  ; -"lua_error" <>$ any_arg $--> Basic.early_exit ~kind:UnknownExit
  ; -"memchr" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg $--> memchr
  ; -"memcmp" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> compose2 valid_args2 (ignore_args2 non_det_ret)
  ; -"memcpy" <>$ capt_arg $+ capt_arg $+ capt_exp $--> memcpy
  ; -"memfd_create" <>$ any_arg $+ any_arg $--> open_
  ; -"memmove" <>$ capt_arg $+ capt_arg $+ capt_exp $--> memcpy
  ; -"memrchr" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg $--> memchr
  ; -"memset" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_exp $--> memset
  ; -"mkostemp" <>$ any_arg $+ any_arg $--> open_
  ; -"mkstemp" <>$ any_arg $--> open_
  ; -"open" <>$ any_arg $+ any_arg $+? any_arg $--> open_
  ; -"open64" <>$ any_arg $+ any_arg $+? any_arg $--> open_
  ; -"openat" <>$ any_arg $+ any_arg $+ any_arg $+? any_arg $--> open_
  ; -"openat64" <>$ any_arg $+ any_arg $+ any_arg $+? any_arg $--> open_
  ; -"opendir" <>$ capt_arg_payload $--> opendir
  ; (-"pause" $$--> start_model @@ fun () -> assign_ret @= int (-1))
  ; -"pclose" <>$ capt_arg $--> pclose
  ; -"pipe" <>$ capt_arg_payload_of_prim_typ int_ptr_typ $--> fd_pair
  ; -"pipe2" <>$ capt_arg_payload_of_prim_typ int_ptr_typ $+ any_arg $--> fd_pair
  ; -"popen" <>$ capt_arg_payload $+ capt_arg_payload $--> fopen
  ; ( -"pread" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $+ capt_arg $+ capt_arg
    $--> fun fd buf count offset -> use_fd fd [buf; count; offset] )
  ; (-"printf" &--> start_model @@ fun () -> assign_ret @= fresh ())
  ; -"pthread_create" <>$ capt_arg $+ capt_arg $+ capt_arg $+ capt_arg $--> pthread_create
  ; -"pthread_exit" <>$ capt_arg $--> thread_exit ~desc:"pthread_exit"
  ; -"pthread_once" <>$ any_arg $+ capt_arg $--> pthread_once
  ; (* the libc++ runtime function behind [std::call_once], which calls [fn(arg)] *)
    ( -"std" &:: "__call_once" <>$ any_arg $+ capt_arg $+ capt_arg
    $--> fun arg fn -> call_c_function_ptr fn [arg] )
  ; -"putc" <>$ capt_arg_payload $+ capt_arg_payload $--> putc
  ; -"puts" <>$ capt_arg_payload $--> compose1 valid_arg (ignore_arg non_det_ret)
  ; ( -"pwrite" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $+ capt_arg $+ capt_arg
    $--> fun fd buf count offset -> use_fd fd [buf; count; offset] )
  ; -"read" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg $--> read_fd
  ; -"readdir" <>$ capt_arg_payload $--> compose1 valid_arg (ignore_arg null_or_non_det_ret)
  ; -"readline" <>$ capt_arg_payload
    $--> compose1 null_or_valid_arg (ignore_arg null_or_non_det_ret)
  ; ( -"readv" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $+ capt_arg
    $--> fun fd iov iovcnt -> use_fd fd [iov; iovcnt] )
  ; ( -"recv" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $+ capt_arg $+ capt_arg
    $--> fun fd buf len flags -> use_fd fd [buf; len; flags] )
  ; ( -"recvfrom" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $+ capt_arg $+ capt_arg
    $+ capt_arg $+ capt_arg
    $--> fun fd buf len flags addr addrlen -> use_fd fd [buf; len; flags; addr; addrlen] )
  ; ( -"recvmsg" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $+ capt_arg
    $--> fun fd msg flags -> use_fd fd [msg; flags] )
  ; -"remove" <>$ capt_arg_payload $--> compose1 valid_arg (ignore_arg zero_or_minus_one_ret)
  ; -"rename" <>$ capt_arg_payload $+ capt_arg_payload
    $--> compose2 valid_args2 (ignore_args2 zero_or_minus_one_ret)
  ; -"rewind" <>$ capt_arg_payload $--> valid_arg
  ; -"scanf" <>$ capt_arg_payload $++$--> scanf
  ; ( -"send" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $+ capt_arg $+ capt_arg
    $--> fun fd buf len flags -> use_fd fd [buf; len; flags] )
  ; ( -"sendmsg" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $+ capt_arg
    $--> fun fd msg flags -> use_fd fd [msg; flags] )
  ; ( -"sendto" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $+ capt_arg $+ capt_arg $+ capt_arg
    $+ capt_arg
    $--> fun fd buf len flags addr addrlen -> use_fd fd [buf; len; flags; addr; addrlen] )
  ; -"setbuf" <>$ capt_arg_payload $+ capt_arg_payload $--> setbuf
  ; -"setlocale" <>$ any_arg $+ capt_arg_payload
    $--> compose1 null_or_valid_arg (ignore_arg null_or_non_det_ret)
  ; -"setvbuf" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg $+ any_arg
    $--> compose2 setbuf (ignore_args2 non_det_ret)
  ; -"shmget" <>$ any_arg $+ any_arg $+ any_arg $--> shmget
  ; -"snprintf" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload $+++$--> snprintf
  ; -"socket" <>$ any_arg $+ any_arg $+ any_arg $--> open_
  ; -"socketpair" <>$ any_arg $+ any_arg $+ any_arg
    $+ capt_arg_payload_of_prim_typ int_ptr_typ
    $--> fd_pair
  ; -"sprintf" <>$ capt_arg_payload $+ capt_arg_payload $+++$--> sprintf
  ; -"sscanf" <>$ capt_arg_payload $+ capt_arg_payload $++$--> fscanf
  ; -"stat" <>$ capt_arg_payload $+ capt_arg $--> statfs
  ; -"statfs" <>$ capt_arg_payload $+ capt_arg $--> statfs
  ; -"stpcpy" <>$ capt_arg_payload $+ capt_arg_payload $--> stpcpy
  ; -"strcasestr" <>$ capt_arg_payload $+ capt_arg_payload $--> strstr
  ; -"strcat" <>$ capt_arg_payload $+ capt_arg_payload $--> strcpy
  ; ( -"strchr" <>$ capt_arg_payload $+ capt_arg_payload
    $--> fun str c -> observe_model ~rule:"libc.strchr" (strchr str c) )
  ; -"strcmp" <>$ capt_arg_payload $+ capt_arg_payload
    $--> compose2 valid_args2 (ignore_args2 non_det_ret)
  ; -"strcpy" <>$ capt_arg_payload $+ capt_arg_payload $--> strcpy
  ; -"strspn" <>$ capt_arg_payload $+ capt_arg_payload
    $--> compose2 valid_args2 (ignore_args2 non_det_ret)
  ; -"strcspn" <>$ capt_arg_payload $+ capt_arg_payload
    $--> compose2 valid_args2 (ignore_args2 nonneg_non_det_ret)
  ; -"strdup" <>$ capt_arg_payload $--> strdup
  ; -"strecpy" <>$ capt_arg_payload $+ any_arg $+ capt_arg_payload $--> strcpy
  ; -"strlcat" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg $--> strcpy
  ; -"strlcpy" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg $--> strcpy
  ; -"strlen" <>$ capt_arg_payload $--> compose1 valid_arg (ignore_arg non_det_ret)
  ; -"strlwr" <>$ capt_arg_payload $--> compose1 valid_arg ret_arg
  ; -"strncat" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg $--> strcpy
  ; -"strncmp" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
    $--> compose2 valid_args2 (ignore_args2 non_det_ret)
  ; -"strncpy" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg $--> strcpy
  ; -"strpbrk" <>$ capt_arg_payload $+ capt_arg_payload $--> strpbrk
  ; ( -"strrchr" <>$ capt_arg_payload $+ capt_arg_payload
    $--> fun str c -> observe_model ~rule:"libc.strrchr" (strchr str c) )
  ; +(fun _ name -> Config.pulse_nullability_annotations && String.equal name "strsep")
    <>$ capt_arg_payload $+ capt_arg_payload $--> strsep
  ; -"strspn" <>$ capt_arg_payload $+ capt_arg_payload
    $--> compose2 valid_args2 (ignore_args2 non_det_ret)
  ; -"strstr" <>$ capt_arg_payload $+ capt_arg_payload $--> strstr
  ; -"strtcpy" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg $--> strcpy
  ; -"strtod" <>$ capt_arg_payload $+ capt_arg_payload $--> strtol
  ; -"strtol" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg $--> strtol
  ; -"strtoul" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg $--> strtol
  ; -"strupr" <>$ capt_arg_payload $--> compose1 valid_arg ret_arg
  ; -"syscall" <>$ capt_arg $+ capt_arg $--> syscall
  ; -"thrd_create" <>$ capt_arg $+ capt_arg $+ capt_arg $--> thrd_create
  ; -"thrd_exit" <>$ capt_arg $--> thread_exit ~desc:"thrd_exit"
  ; -"time" <>$ capt_arg_payload $--> time
  ; -"timerfd_create" <>$ any_arg $+ any_arg $--> open_
  ; -"tmpfile" $$--> tmpfile
  ; -"ungetc" <>$ any_arg $+ capt_arg_payload $--> compose1 valid_arg (ignore_arg non_det_ret)
  ; -"unlink" <>$ capt_arg_payload $+ any_arg
    $--> compose1 valid_arg (ignore_arg zero_or_minus_one_ret)
  ; -"utimes" <>$ capt_arg_payload $+ any_arg
    $--> compose1 valid_arg (ignore_arg zero_or_minus_one_ret)
  ; -"vfprintf" <>$ capt_arg_payload $+ capt_arg_payload $+++$--> fprintf
  ; -"vfscanf" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg $--> vfscanf
  ; -"vprintf" <>$ capt_arg_payload $+...$--> compose1 valid_arg (ignore_arg non_det_ret)
  ; -"vscanf" <>$ capt_arg_payload $+ any_arg $--> vscanf
  ; -"vsnprintf" <>$ capt_arg_payload $+ capt_arg_payload $+...$--> vsnprintf
  ; -"vsprintf" <>$ capt_arg_payload $+...$--> compose1 valid_arg (ignore_arg non_det_ret)
  ; -"vsscanf" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg $--> vfscanf
  ; -"write" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload $--> write_fd
  ; ( -"writev" <>$ capt_arg_of_prim_typ StdTyp.int $+ capt_arg $+ capt_arg
    $--> fun fd iov iovcnt -> use_fd fd [iov; iovcnt] )
  ; -"XGetAtomName" <>$ any_arg $+ any_arg $--> Xlib.xGetAtomName
  ; -"XFree" <>$ capt_arg $--> Xlib.xFree ]
  @ getline_family IULong @ getline_family IUInt
  @ ( [ +BuiltinDecl.(match_builtin malloc)
        <>$ capt_exp
        $--> malloc ~null_case:(not Config.pulse_unsafe_malloc)
      ; -"calloc" <>$ capt_exp $+ capt_exp $--> calloc ~x:false
      ; -"xmalloc" <>$ capt_exp $--> malloc ~null_case:false
      ; -"xcalloc" <>$ capt_exp $+ capt_exp $--> calloc ~x:true
      ; +match_regexp_opt Config.pulse_model_malloc_pattern
        <>$ capt_exp
        $+...$--> custom_malloc ~null_case:(not Config.pulse_unsafe_malloc)
      ; +map_context_tenv PatternMatch.ObjectiveC.is_core_graphics_create_or_copy
        &--> custom_alloc_not_null "CGCreate/Copy"
      ; +map_context_tenv PatternMatch.ObjectiveC.is_core_foundation_create_or_copy
        &--> custom_alloc_not_null "CFCreate/Copy"
      ; +BuiltinDecl.(match_builtin malloc_no_fail) <>$ capt_exp $--> malloc ~null_case:false
      ; +match_regexp_opt Config.pulse_model_alloc_pattern
        &::.*--> custom_alloc_not_null "custom alloc" ]
    |> List.map ~f:(ProcnameDispatcher.Call.contramap_arg_payload ~f:ValueOrigin.addr_hist) )
