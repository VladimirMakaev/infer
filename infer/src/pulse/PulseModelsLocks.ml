(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface
open PulseOperationResult.Import
open PulseModelsImport

let value = Fieldname.make PulseOperations.pulse_model_type "__infer_mutex"

let value_access = Access.FieldAccess value

(* The mark of a lock object records its state, see [acquired_state]. Every model that gives the
   lock a mutex writes it, as storage can be reused, and so do [release] and the destructor. A lock
   that comes from the caller, from an unknown call or from an unmatched constructor has an unknown
   mark. The states are numbered so that every change that [lock()], [unlock()] and [try_lock()]
   make without throwing is +1 or -1, which they apply to an unknown mark too. *)
let acquired_access = Access.FieldAccess PulseOperations.ModeledField.lock_acquired

(* no mutex, or one that the lock does not own: default constructed, released, moved from,
   destroyed *)
let mark_none = 0

(* owns a mutex that this thread locked through this lock: the only state that proves that no
   caller holds the mutex *)
let mark_acquired = 1

(* has a mutex that it does not own, e.g. [defer_lock]; [lock()] makes it [mark_acquired] *)
let mark_deferred = 2

(* owns a mutex that a caller may have locked: adopted, shared *)
let mark_unproven = 3

(* [mark_unproven] after [unlock()]: [lock()] takes the mutex back, but a caller may hold it again
   by then, so it gives [mark_unproven] back, never [mark_acquired] *)
let mark_unproven_unlocked = 4

let to_internal_value ?(access = value_access) path mode location value astate =
  PulseOperations.eval_access path mode location value access astate


let to_internal_value_deref ?access path mode location value astate =
  let* astate, pointer = to_internal_value ?access path Read location value astate in
  PulseOperations.eval_access path mode location pointer Dereference astate


let read_mark path location lock astate =
  to_internal_value_deref ~access:acquired_access path Read location lock astate


let unknown_mark () = (AbstractValue.mk_fresh (), ValueHistory.epoch)

(** a fresh mark that is the constant [k] *)
let const_mark k astate =
  let mark = AbstractValue.mk_fresh () in
  let++ astate = PulseArithmetic.and_eq_int mark (IntLit.of_int k) astate in
  (astate, (mark, ValueHistory.epoch))


(** the constant mark of [lock], if it has one, without reading it from the pre *)
let mark_constant lock astate =
  let open IOption.Let_syntax in
  let* mark, _ = Memory.find_edge_opt lock acquired_access astate in
  let* value, _ = Memory.find_edge_opt mark Dereference astate in
  PulseArithmetic.as_constant_q astate value


let has_mark lock k astate = mark_constant lock astate |> Option.exists ~f:(Q.equal (Q.of_int k))

let write_field ?access path location this ~value ~desc astate =
  let* astate, pointer = to_internal_value ?access path Read location this astate in
  let value_hist = (fst value, Hist.add_call path location desc (snd value)) in
  let+ astate = PulseOperations.write_deref path location ~ref:pointer ~obj:value_hist astate in
  (astate, (pointer, value_hist))


(** write the lock's mutex, and its mark if given *)
let write_value ?mark path location this ~value ~desc astate =
  let* astate =
    match mark with
    | Some mark ->
        let+ astate, _ =
          write_field ~access:acquired_access path location this ~value:mark ~desc astate
        in
        astate
    | None ->
        Ok astate
  in
  write_field path location this ~value ~desc astate


(** write the mark [k] only *)
let write_mark k path location this ~desc astate =
  let** astate, mark = const_mark k astate in
  let=+ astate, _ =
    write_field ~access:acquired_access path location this ~value:mark ~desc astate
  in
  Ok astate


let assign_value_nullptr ?mark path location this ~desc astate =
  let=* astate, (pointer, value) =
    write_value ?mark path location this
      ~value:(AbstractValue.mk_fresh (), ValueHistory.epoch)
      ~desc astate
  in
  let++ astate = PulseArithmetic.and_eq_int (fst value) IntLit.zero astate in
  PulseOperations.invalidate path
    (MemoryAccess {pointer; access= Dereference; hist_obj_default= snd value})
    location (ConstantDereference IntLit.zero) value astate


(** assign null to the lock's mutex, with the mark [mark_none] *)
let assign_none path location this ~desc astate =
  let** astate, mark = const_mark mark_none astate in
  assign_value_nullptr ~mark path location this ~desc astate


(** return the constant [k] *)
let return_int k {path; location; ret= ret_id, _} ~desc astate =
  let ret = AbstractValue.mk_fresh () in
  let++ astate = PulseArithmetic.and_eq_int ret (IntLit.of_int k) astate in
  PulseOperations.write_id ret_id (ret, Hist.single_call path location desc) astate


(** read the mark of [obj] (from the pre if needed) and continue with it *)
let with_mark path location obj astate f =
  match read_mark path location obj astate with
  | Ok (astate, (mark, _)) ->
      f mark astate
  | result ->
      [Sat (PulseResult.map result ~f:fst)]


let prune_mark binop ~negated mark k astate =
  PulseArithmetic.prune_binop ~negated binop (PulseArithmetic.AbstractValueOperand mark)
    (PulseArithmetic.ConstOperand (Cint (IntLit.of_int k)))
    astate


(** continue with [one] where [mark] is 1 and with [other] where it is not *)
let split_on_one mark astate ~one ~other =
  [ (let** astate = PulseArithmetic.prune_eq_one mark astate in
     one astate )
  ; (let** astate = prune_mark Eq ~negated:true mark 1 astate in
     other astate ) ]


let to_execs results =
  List.concat_map results ~f:(fun result ->
      let<++> astate = result in
      astate )


(* The mark of a MUTEX object (the same model-only field), written by the raw mutex models, by the
   lock objects that lock or unlock it and by std::lock: [mark_acquired] when this thread holds it
   and locked it itself, [mark_unproven] when it holds it again after releasing a hold that a caller
   may have had, [mark_none] after it unlocked its own hold, [mark_unproven_unlocked] after it
   unlocked one that may be a caller's. A mutex that no model wrote in this procedure or its callees
   has an unknown mark: locking it proves that no caller holds it, as a [std::mutex] cannot be
   locked twice by one thread (for [std::recursive_mutex], see [acquired_state]). *)
let mutex_lock_mark mutex astate =
  if has_mark mutex mark_unproven_unlocked astate then mark_unproven else mark_acquired


(** the mark that [mutex] has before a raw mutex call, read before the call's unknown effect
    replaces it: a constant, or the (pre) value of an unknown mark *)
let mutex_mark_before path location mutex astate =
  match mark_constant (fst mutex) astate with
  | Some q ->
      Ok (astate, `Const q)
  | None ->
      let+ astate, (mark, _) = read_mark path location mutex astate in
      (astate, `Unknown mark)


let is_mark k = function `Const q -> Q.equal q (Q.of_int k) | `Unknown _ -> false

(** this thread locks [mutex] itself, which had the mark [before] *)
let lock_mutex_after before path location mutex ~desc astate =
  let k = if is_mark mark_unproven_unlocked before then mark_unproven else mark_acquired in
  write_mark k path location mutex ~desc astate


(** this thread unlocks [mutex], which it holds and which had the mark [before]: an unknown mark is
    1 or a caller's hold *)
let unlock_mutex_after before path location mutex ~desc astate =
  let to_mark k astate = write_mark k path location mutex ~desc astate in
  match before with
  | `Const _ when is_mark mark_acquired before ->
      [to_mark mark_none astate]
  | `Const _ when is_mark mark_unproven before ->
      [to_mark mark_unproven_unlocked astate]
  | `Const _ ->
      [Sat (Ok astate)]
  | `Unknown mark ->
      split_on_one mark astate ~one:(to_mark mark_none) ~other:(to_mark mark_unproven_unlocked)


(** what an unknown call does to [args] (the raw mutex calls have no body), then [f] *)
let after_unknown_call args f : model_no_non_disj =
 fun data astate ->
  Basic.skipped_known_call args data astate
  |> List.concat_map ~f:(fun (result : ExecutionDomain.t AccessResult.t) ->
      match result with
      | Ok (ContinueProgram astate) ->
          f data astate
      | Recoverable (ContinueProgram astate, errors) ->
          List.map (f data astate) ~f:(PulseResult.append_errors errors)
      | _ ->
          [result] )


(** a raw mutex call: read the mutex's mark, do what an unknown call does to [args], then [f] with
    the mark read before *)
let mutex_call args f : model_no_non_disj =
  match args with
  | [] ->
      Basic.skip
  | {FuncArg.arg_payload= mutex} :: _ -> (
      fun ({path; location} as data) astate ->
        match mutex_mark_before path location mutex astate with
        | Ok (astate, before) ->
            after_unknown_call args (f mutex before) data astate
        | result ->
            [PulseResult.map result ~f:(fun (astate, _) -> ContinueProgram astate)] )


let mutex_lock ~desc args : model_no_non_disj =
  mutex_call args (fun mutex before {path; location} astate ->
      let<++> astate = lock_mutex_after before path location mutex ~desc astate in
      astate )


let mutex_unlock ~desc args : model_no_non_disj =
  mutex_call args (fun mutex before {path; location} astate ->
      to_execs (unlock_mutex_after before path location mutex ~desc astate) )


let mutex_try_lock ~desc args : model_no_non_disj =
  mutex_call args (fun mutex before ({path; location} as data) astate ->
      (let<**> astate = lock_mutex_after before path location mutex ~desc astate in
       let<++> astate = return_int 1 data ~desc astate in
       astate )
      @
      let<++> astate = return_int 0 data ~desc astate in
      astate )


(** the mutex of a lock object *)
let lock_mutex_of path location this astate = to_internal_value_deref path Read location this astate

let mutex this ~desc : model_no_non_disj =
 fun {path; location; ret= ret_id, _} astate ->
  let<+> astate, (value_addr, value_hist) =
    to_internal_value_deref path Read location this astate
  in
  PulseOperations.write_id ret_id (value_addr, Hist.add_call path location desc value_hist) astate


let swap this other ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let<*> astate, this_value = to_internal_value_deref path Read location this astate in
  let<*> astate, other_value = to_internal_value_deref path Read location other astate in
  let<*> astate, this_mark = read_mark path location this astate in
  let<*> astate, other_mark = read_mark path location other astate in
  let<*> astate, _ =
    write_value ~mark:other_mark path location this ~value:other_value ~desc astate
  in
  let<+> astate, _ =
    write_value ~mark:this_mark path location other ~value:this_value ~desc astate
  in
  astate


(* the constructors below may run on storage that held a lock before (placement new), so they
   write the mark too *)
let default_constructor this ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let<++> astate = assign_none path location this ~desc astate in
  astate


(** give the lock the mutex [value] with the mark [k] *)
let assign_mutex_t k path location this value ~desc astate =
  let** astate, mark = const_mark k astate in
  let=+ astate, _ = write_value ~mark path location this ~value ~desc astate in
  Ok astate


(** a constructor that gives the lock the mutex [value] with the mark [k] *)
let assign_mutex k this value ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let<++> astate = assign_mutex_t k path location this value ~desc astate in
  astate


(** this thread locks the mutex [value] through the lock: both get the same mark *)
let acquire_t path location this value ~desc astate =
  let k = mutex_lock_mark (fst value) astate in
  let** astate = write_mark k path location value ~desc astate in
  assign_mutex_t k path location this value ~desc astate


(** [adopt_lock]: the lock owns a mutex that this thread holds, proven only when the mutex's mark
    is: an unknown mark is split, so that a caller that locked the mutex itself gets the proof *)
let adopt_mutex this value ~desc : model_no_non_disj =
 fun ({path; location} as model_data) astate ->
  if has_mark (fst value) mark_acquired astate then
    assign_mutex mark_acquired this value ~desc model_data astate
  else if Option.is_some (mark_constant (fst value) astate) then
    assign_mutex mark_unproven this value ~desc model_data astate
  else
    to_execs
      (with_mark path location value astate (fun mark astate ->
           split_on_one mark astate
             ~one:(assign_mutex_t mark_acquired path location this value ~desc)
             ~other:(assign_mutex_t mark_unproven path location this value ~desc) ) )


(** a constructor that gives the lock the mutex [value] with an unknown mark *)
let assign_mutex_unknown this value ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let<+> astate, _ = write_value ~mark:(unknown_mark ()) path location this ~value ~desc astate in
  astate


(** a constructor that tries to lock the mutex [value]: on success this thread locked it *)
let try_assign_mutex this value ~desc : model_no_non_disj =
 fun ({path; location} as model_data) astate ->
  (let<++> astate = acquire_t path location this value ~desc astate in
   astate )
  @ assign_mutex mark_deferred this value ~desc model_data astate


(** the destructor unlocks the mutex that the lock owns *)
let destructor this ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let release_mutex mutex_mark =
    let<*> astate, mutex = lock_mutex_of path location this astate in
    let<**> astate = write_mark mutex_mark path location mutex ~desc astate in
    let<++> astate = write_mark mark_none path location this ~desc astate in
    astate
  in
  if has_mark (fst this) mark_acquired astate then release_mutex mark_none
  else if has_mark (fst this) mark_unproven astate then release_mutex mark_unproven_unlocked
  else
    let<++> astate = write_mark mark_none path location this ~desc astate in
    astate


let release this ~desc : model_no_non_disj =
 fun {path; location; ret= ret_id, _} astate ->
  let<*> astate, (old_value_addr, old_value_hist) =
    to_internal_value_deref path Read location this astate
  in
  let<++> astate = assign_none path location this ~desc astate in
  PulseOperations.write_id ret_id
    (old_value_addr, Hist.add_call path location desc old_value_hist)
    astate


let acquire_mutex this value ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let<++> astate = acquire_t path location this value ~desc astate in
  astate


(** the lock and its mutex get the mark [k]: locking through a lock is locking the mutex *)
let relock_t k path location this ~desc astate =
  let=* astate, mutex = lock_mutex_of path location this astate in
  let k = if Int.equal k mark_acquired then mutex_lock_mark (fst mutex) astate else k in
  let** astate = write_mark k path location mutex ~desc astate in
  write_mark k path location this ~desc astate


(** the lock gets [k] and its mutex [mutex_mark]: unlocking through a lock unlocks the mutex *)
let unlock_t k ~mutex_mark path location this ~desc astate =
  let=* astate, mutex = lock_mutex_of path location this astate in
  let** astate = write_mark mutex_mark path location mutex ~desc astate in
  write_mark k path location this ~desc astate


(** An unknown mark [m] becomes [m + by]: [lock()] and a successful [try_lock()] map 2 to 1 and 4 to
    3 ([by] = -1), [unlock()] maps 1 to 2 and 3 to 4 ([by] = 1). From the other states
    [std::unique_lock] throws (locking a lock that owns its mutex or has none, unlocking one that
    does not own it), so any value is fine there; in particular [m + by] is 1 without a throw only
    when a deferred lock is locked. The change reaches callers through the summary, so a caller's
    constant mark follows what a callee did to the lock. *)
let step_unknown_mark ~by path location this ~desc astate =
  let=* astate, (mark, _) = read_mark path location this astate in
  let** astate, stepped =
    PulseArithmetic.eval_binop (AbstractValue.mk_fresh ()) (PlusA None)
      (PulseArithmetic.AbstractValueOperand mark)
      (PulseArithmetic.ConstOperand (Cint (IntLit.of_int by)))
      astate
  in
  let=+ astate, _ =
    write_field ~access:acquired_access path location this ~value:(stepped, ValueHistory.epoch)
      ~desc astate
  in
  Ok astate


(** [lock()]: a deferred lock now owns a mutex that this thread locked *)
let lock this ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let relock k =
    let<++> astate = relock_t k path location this ~desc astate in
    astate
  in
  if has_mark (fst this) mark_deferred astate then relock mark_acquired
  else if has_mark (fst this) mark_unproven_unlocked astate then relock mark_unproven
  else if Option.is_some (mark_constant (fst this) astate) then Basic.ok_continue astate
  else
    let<++> astate = step_unknown_mark ~by:(-1) path location this ~desc astate in
    astate


let unlock this ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let unlocked k ~mutex_mark =
    let<++> astate = unlock_t k ~mutex_mark path location this ~desc astate in
    astate
  in
  if has_mark (fst this) mark_acquired astate then unlocked mark_deferred ~mutex_mark:mark_none
  else if has_mark (fst this) mark_unproven astate then
    unlocked mark_unproven_unlocked ~mutex_mark:mark_unproven_unlocked
  else if Option.is_some (mark_constant (fst this) astate) then Basic.ok_continue astate
  else
    let<++> astate = step_unknown_mark ~by:1 path location this ~desc astate in
    astate


(** [try_lock()] and its timed variants: on success, as [lock()] *)
let try_lock this ~desc : model_no_non_disj =
 fun ({path; location} as model_data) astate ->
  let outcomes locked =
    (let<**> astate = locked astate in
     let<++> astate = return_int 1 model_data ~desc astate in
     astate )
    @
    let<++> astate = return_int 0 model_data ~desc astate in
    astate
  in
  let to_mark k astate = relock_t k path location this ~desc astate in
  if has_mark (fst this) mark_deferred astate then outcomes (to_mark mark_acquired)
  else if has_mark (fst this) mark_unproven_unlocked astate then outcomes (to_mark mark_unproven)
  else if Option.is_some (mark_constant (fst this) astate) then Basic.ok_continue astate
  else outcomes (step_unknown_mark ~by:(-1) path location this ~desc)


(** [owns_lock()] and [operator bool] *)
let owns_lock this ~desc : model_no_non_disj =
 fun ({path; location} as model_data) astate ->
  let owns k astate = return_int k model_data ~desc astate in
  let lock = fst this in
  if has_mark lock mark_acquired astate || has_mark lock mark_unproven astate then
    to_execs [owns 1 astate]
  else if
    List.exists [mark_none; mark_deferred; mark_unproven_unlocked] ~f:(fun k ->
        has_mark lock k astate )
  then to_execs [owns 0 astate]
  else
    (* an unknown mark m: the lock owns its mutex exactly in the states 1 and 3 *)
    to_execs
      (with_mark path location this astate (fun mark astate ->
           [ (let** astate = prune_mark Ge ~negated:false mark 1 astate in
              let** astate = prune_mark Le ~negated:false mark 3 astate in
              let** astate = prune_mark Eq ~negated:true mark 2 astate in
              owns 1 astate )
           ; (let** astate = prune_mark Eq ~negated:true mark 1 astate in
              let** astate = prune_mark Eq ~negated:true mark 3 astate in
              owns 0 astate ) ] ) )


let std_class (typ : Typ.t) =
  let rec strip (typ : Typ.t) = match typ.desc with Tptr (typ, _) -> strip typ | _ -> typ in
  match (strip typ).desc with
  | Tstruct (CppClass {name}) -> (
    match QualifiedCppName.to_list name with
    | ["std"; cls] | ["std"; "__1"; cls] ->
        Some cls
    | _ ->
        None )
  | _ ->
      None


let mutex_classes =
  [ "mutex"
  ; "timed_mutex"
  ; "recursive_mutex"
  ; "recursive_timed_mutex"
  ; "shared_mutex"
  ; "shared_timed_mutex" ]


(** the lock objects that the models follow: they have the same interface, and a [shared_lock] owns
    its mutex in shared mode, which this thread cannot lock again in any mode either *)
let lock_classes = ["unique_lock"; "shared_lock"]

(** [std::lock(l1, l2, ...)] locks every lockable it is given, through its own lock() or try_lock():
    a lock object as by its lock(), any other lockable (a standard mutex or not) as a mutex *)
let std_lock ~desc args : model_no_non_disj =
 fun data astate ->
  let lock_one ({FuncArg.arg_payload; typ} as arg) data astate =
    match std_class typ with
    | Some cls when List.mem lock_classes cls ~equal:String.equal ->
        lock arg_payload ~desc data astate
    | _ ->
        mutex_lock ~desc [arg] data astate
  in
  List.fold args ~init:(Basic.ok_continue astate) ~f:(fun results arg ->
      List.concat_map results ~f:(fun (result : ExecutionDomain.t AccessResult.t) ->
          match result with
          | Ok (ContinueProgram astate) ->
              lock_one arg data astate
          | Recoverable (ContinueProgram astate, errors) ->
              List.map (lock_one arg data astate) ~f:(PulseResult.append_errors errors)
          | _ ->
              [result] ) )


(** the constructors of [lock_guard] and [scoped_lock] lock their mutexes, whatever their class,
    unless given [adopt_lock]; the guard itself gets what an unknown call does (the constructors
    live in headers, which are not analysed). The destructors stay unknown calls, so a mutex keeps
    the mark [mark_acquired] after its guard is gone: that can only keep a report, e.g. when a
    recursive mutex is adopted again then. *)
let guard_lock ~desc args : model_no_non_disj =
  match args with
  | [] ->
      Basic.skip
  | guard :: rest ->
      let adopts =
        List.exists rest ~f:(fun {FuncArg.typ} ->
            Option.exists (std_class typ) ~f:(String.equal "adopt_lock_t") )
      in
      if adopts then Basic.skipped_known_call args
      else after_unknown_call [guard] (fun data astate -> std_lock ~desc rest data astate)


let is_acquired_access = function
  | Access.FieldAccess field ->
      Fieldname.equal field PulseOperations.ModeledField.lock_acquired
  | _ ->
      false


(** whether the models follow the state of objects of this class *)
let is_followed_class typ =
  Option.exists (std_class typ) ~f:(fun cls ->
      List.mem lock_classes cls ~equal:String.equal
      || List.mem mutex_classes cls ~equal:String.equal )


let acquired_state path location ~typ lock astate =
  let unmarked = Option.is_none (Memory.find_edge_opt (fst lock) acquired_access astate) in
  let+ astate_read, (mark, _) = read_mark path location lock astate in
  let from_pre () =
    Memory.exists_edge ~pre_or_post:`Pre (fst lock) astate_read ~f:(fun (access, _) ->
        is_acquired_access access )
  in
  if unmarked && (not (is_followed_class typ)) && not (from_pre ()) then
    (* created here and its state comes from code that no model sees: keep [astate], so that a
       later wait finds it unmarked too *)
    (astate, `Acquired)
  else
    let state =
      match PulseArithmetic.as_constant_q astate_read mark with
      | Some q when Q.equal q (Q.of_int mark_acquired) ->
          `Acquired
      | Some _ ->
          `NotAcquired
      | None ->
          `Unknown mark
    in
    (astate_read, state)


type lockable_method = Lock | Unlock | TryLock

(** [lock()], [unlock()] or [try_lock()] (or a timed variant) of a C++ class that declares [lock()]
    and [unlock()] *)
let lockable_method tenv (callee : Procname.t) ~n_args =
  match callee with
  | ObjC_Cpp {class_name; kind= CPPMethod _; method_name} -> (
      let kind =
        match (method_name, n_args) with
        | "lock", 1 ->
            Some Lock
        | "unlock", 1 ->
            Some Unlock
        | "try_lock", 1 | ("try_lock_for" | "try_lock_until"), 2 ->
            Some TryLock
        | _ ->
            None
      in
      let declares meth =
        Tenv.lookup tenv class_name
        |> Option.exists ~f:(fun {Struct.methods} ->
            List.exists methods ~f:(fun {Struct.name} ->
                String.equal (Procname.get_method name) meth ) )
      in
      match kind with Some _ when declares "lock" && declares "unlock" -> kind | _ -> None )
  | _ ->
      None


let after_lockable_method_call tenv path location callee func_args ~ret astate =
  match (callee, func_args) with
  | Some callee, {FuncArg.arg_payload= this} :: _ ->
      lockable_method tenv callee ~n_args:(List.length func_args)
      |> Option.map ~f:(fun kind ->
          let desc = Procname.to_simplified_string ~withclass:true callee in
          let before = mark_constant (fst this) astate in
          let was k = Option.exists before ~f:(Q.equal (Q.of_int k)) in
          let to_mark k astate = write_mark k path location this ~desc astate in
          let lock astate =
            to_mark (if was mark_unproven_unlocked then mark_unproven else mark_acquired) astate
          in
          let after astate =
            match kind with
            | Lock ->
                [lock astate]
            | Unlock when was mark_acquired ->
                [to_mark mark_none astate]
            | Unlock when was mark_unproven ->
                [to_mark mark_unproven_unlocked astate]
            | Unlock ->
                [Sat (Ok astate)]
            | TryLock -> (
              match PulseOperations.read_id (fst ret) astate with
              | None ->
                  [Sat (Ok astate)]
              | Some (result, _) ->
                  [ (let** astate = PulseArithmetic.prune_ne_zero result astate in
                     lock astate )
                  ; PulseArithmetic.prune_eq_zero result astate ] )
          in
          List.concat_map ~f:(fun (result : ExecutionDomain.t AccessResult.t) ->
              match result with
              | Ok (ContinueProgram astate) ->
                  to_execs (after astate)
              | Recoverable (ContinueProgram astate, errors) ->
                  List.map (to_execs (after astate)) ~f:(PulseResult.append_errors errors)
              | _ ->
                  [result] ) )
  | _ ->
      None


let move_assignment this other ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let<*> astate, value = to_internal_value_deref path Read location other astate in
  let<*> astate, mark = read_mark path location other astate in
  let<**> astate = assign_none path location other ~desc astate in
  let<+> astate, _ = write_value ~mark path location this ~value ~desc astate in
  astate


let matchers : matcher list =
  let open ProcnameDispatcher.Call in
  let tag name = any_arg_of_typ (-"std" &:: name) in
  let timeout =
    any_arg_of_typ_exists [-"std" &:: "chrono" &:: "duration"; -"std" &:: "chrono" &:: "time_point"]
  in
  (* std::unique_lock and std::shared_lock *)
  let lock_object_matchers cls =
    let desc meth = Printf.sprintf "std::%s::%s" cls meth in
    let mutex_ctor args = desc (Printf.sprintf "%s(Mutex%s)" cls args) in
    let object_arg meth = desc (Printf.sprintf "%s(std::%s<T>)" meth cls) in
    [ -"std" &:: cls &:: cls $ capt_arg_payload $--> default_constructor ~desc:(desc (cls ^ "()"))
    ; -"std" &:: cls &:: cls $ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"std" &:: cls)
      $--> move_assignment ~desc:(object_arg cls)
    ; -"std" &:: cls &:: "operator=" $ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"std" &:: cls)
      $--> move_assignment ~desc:(object_arg "operator=")
    ; -"std" &:: cls &:: cls $ capt_arg_payload $+ capt_arg_payload
      $--> acquire_mutex ~desc:(mutex_ctor "")
    ; -"std" &:: cls &:: cls $ capt_arg_payload $+ capt_arg_payload $+ tag "adopt_lock_t"
      $--> adopt_mutex ~desc:(mutex_ctor ", adopt_lock_t")
    ; -"std" &:: cls &:: cls $ capt_arg_payload $+ capt_arg_payload $+ tag "defer_lock_t"
      $--> assign_mutex mark_deferred ~desc:(mutex_ctor ", defer_lock_t")
    ; -"std" &:: cls &:: cls $ capt_arg_payload $+ capt_arg_payload $+ tag "try_to_lock_t"
      $--> try_assign_mutex ~desc:(mutex_ctor ", try_to_lock_t")
    ; -"std" &:: cls &:: cls $ capt_arg_payload $+ capt_arg_payload $+ timeout
      $--> try_assign_mutex ~desc:(mutex_ctor ", Timeout")
    ; -"std" &:: cls &:: cls $ capt_arg_payload $+ capt_arg_payload
      $+...$--> assign_mutex_unknown ~desc:(mutex_ctor "")
    ; -"std" &:: cls &:: "release" $ capt_arg_payload $--> release ~desc:(desc "release()")
    ; -"std" &:: cls &:: "mutex" $ capt_arg_payload $--> mutex ~desc:(desc "mutex()")
    ; -"std" &:: cls &:: "swap" $ capt_arg_payload $+ capt_arg_payload
      $--> swap ~desc:(desc (Printf.sprintf "swap(std::%s<Mutex>)" cls))
    ; -"std" &:: cls &:: "~" ^ cls $ capt_arg_payload
      $+...$--> destructor ~desc:(desc (Printf.sprintf "~%s()" cls))
    ; -"std" &:: cls &:: "lock" $ capt_arg_payload $--> lock ~desc:(desc "lock()")
    ; -"std" &:: cls &:: "try_lock" $ capt_arg_payload $--> try_lock ~desc:(desc "try_lock()")
    ; -"std" &:: cls &:: "try_lock_for" $ capt_arg_payload
      $+...$--> try_lock ~desc:(desc "try_lock_for()")
    ; -"std" &:: cls &:: "try_lock_until" $ capt_arg_payload
      $+...$--> try_lock ~desc:(desc "try_lock_until()")
    ; -"std" &:: cls &:: "unlock" $ capt_arg_payload $--> unlock ~desc:(desc "unlock()")
    ; -"std" &:: cls &:: "owns_lock" $ capt_arg_payload $--> owns_lock ~desc:(desc "owns_lock()")
    ; -"std" &:: cls &:: "operator_bool" $ capt_arg_payload
      $--> owns_lock ~desc:(desc "operator bool()")
    ; -"std" &:: cls &:: "lock" &::.*--> Basic.skip
    ; -"std" &:: cls &:: "try_lock" &::.*--> Basic.skip
    ; -"std" &:: cls &:: "try_lock_for" &::.*--> Basic.skip
    ; -"std" &:: cls &:: "try_lock_until" &::.*--> Basic.skip
    ; -"std" &:: cls &:: "unlock" &::.*--> Basic.skip
    ; -"std" &:: cls &:: "owns_lock" &::.*--> Basic.skip
    ; -"std" &:: cls &:: "operator_bool" &::.*--> Basic.skip ]
  in
  List.concat_map lock_classes ~f:lock_object_matchers
  @ [ -"std" &:: "lock" &++> std_lock ~desc:"std::lock()"
    ; -"std" &:: "lock_guard" &:: "lock_guard" &++> guard_lock ~desc:"std::lock_guard::lock_guard()"
    ; -"std" &:: "scoped_lock" &:: "scoped_lock"
      &++> guard_lock ~desc:"std::scoped_lock::scoped_lock()" ]
  @ List.concat_map mutex_classes ~f:(fun cls ->
      let exclusive =
        [ ("lock", mutex_lock)
        ; ("unlock", mutex_unlock)
        ; ("try_lock", mutex_try_lock)
        ; ("try_lock_for", mutex_try_lock)
        ; ("try_lock_until", mutex_try_lock) ]
      in
      (* a shared hold is a hold too: this thread cannot lock the mutex again in any mode *)
      let shared =
        [ ("lock_shared", mutex_lock)
        ; ("unlock_shared", mutex_unlock)
        ; ("try_lock_shared", mutex_try_lock)
        ; ("try_lock_shared_for", mutex_try_lock)
        ; ("try_lock_shared_until", mutex_try_lock) ]
      in
      let methods =
        if String.is_prefix cls ~prefix:"shared_" then exclusive @ shared else exclusive
      in
      List.map methods ~f:(fun (meth, model) ->
          -"std" &:: cls &:: meth &++> model ~desc:(Printf.sprintf "std::%s::%s()" cls meth) ) )
  |> List.map ~f:(fun matcher ->
      matcher
      |> ProcnameDispatcher.Call.contramap_arg_payload ~f:ValueOrigin.addr_hist
      |> ProcnameDispatcher.Call.map_matcher ~f:lift_model )
