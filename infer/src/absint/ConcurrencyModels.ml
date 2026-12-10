(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging

type lock_effect =
  | Lock of HilExp.t list
  | Unlock of HilExp.t list
  | LockedIfTrue of HilExp.t list
  | LockedIfZero of HilExp.t list
  | GuardConstruct of {guard: HilExp.t; locks: HilExp.t list; acquire_now: bool}
  | GuardLock of HilExp.t
  | GuardLockedIfTrue of HilExp.t
  | GuardUnlock of HilExp.t
  | GuardDestroy of HilExp.t
  | GuardTransfer of {guard: HilExp.t; from: HilExp.t}
  | NoEffect

let make_lock_action type_str action procname locks =
  if List.is_empty locks then
    L.internal_error "Attempting to %s locks (%a) without arguments.@\n" type_str Procname.pp
      procname ;
  action locks


let make_lock = make_lock_action "acquire" (fun a -> Lock a)

let make_unlock = make_lock_action "release" (fun a -> Unlock a)

let make_trylock = make_lock_action "conditionally acquire" (fun a -> LockedIfTrue a)

let make_zero_trylock = make_lock_action "conditionally acquire" (fun a -> LockedIfZero a)

let make_guard_construct procname = function
  | [_guard] ->
      (* constructor is called without a mutex *)
      NoEffect
  | [guard; lock] ->
      GuardConstruct {guard; locks= [lock]; acquire_now= true}
  | [guard; lock; _defer_lock] ->
      GuardConstruct {guard; locks= [lock]; acquire_now= false}
  | actuals ->
      L.internal_error "Cannot parse guard constructor call %a(%a)@\n" Procname.pp procname
        (PrettyPrintable.pp_collection ~pp_item:HilExp.pp)
        actuals ;
      NoEffect


let make_guard_action type_str action procname = function
  | [guard] ->
      action guard
  | actuals ->
      L.internal_error "Cannot parse guard %s call %a(%a)@\n" type_str Procname.pp procname
        (PrettyPrintable.pp_collection ~pp_item:HilExp.pp)
        actuals ;
      NoEffect


let make_guard_lock = make_guard_action "lock" (fun g -> GuardLock g)

let make_guard_unlock = make_guard_action "unlock" (fun g -> GuardUnlock g)

let make_guard_destructor = make_guard_action "destructor" (fun g -> GuardDestroy g)

let make_guard_trylock = make_guard_action "trylock" (fun g -> GuardLockedIfTrue g)

type thread = BackgroundThread | MainThread | MainThreadIfTrue | UnknownThread

let is_thread_utils_type java_pname =
  let pn = Procname.Java.get_class_name java_pname in
  String.is_suffix ~suffix:"ThreadUtils" pn || String.is_suffix ~suffix:"ThreadUtil" pn


let is_thread_utils_method method_name_str = function
  | Procname.Java java_pname ->
      is_thread_utils_type java_pname
      && String.equal (Procname.Java.get_method java_pname) method_name_str
  | _ ->
      false


let get_thread_assert_effect = function
  | Procname.Java java_pname when is_thread_utils_type java_pname -> (
    match Procname.Java.get_method java_pname with
    | "assertMainThread" | "assertOnUiThread" | "checkOnMainThread" | "checkIsOnMainThread" ->
        MainThread
    | "isMainThread" | "isOnMainThread" | "isUiThread" ->
        MainThreadIfTrue
    | "assertOnBackgroundThread"
    | "assertOnNonUiThread"
    | "checkOnNonUiThread"
    | "checkOnWorkerThread" ->
        BackgroundThread
    | _ ->
        UnknownThread )
  | _ ->
      UnknownThread


module Clang : sig
  val get_lock_effect : Procname.t -> HilExp.t list -> lock_effect

  val get_scoped_capability_lock_effect : Tenv.t -> Procname.t -> HilExp.t list -> lock_effect

  val is_recursive_lock_type : QualifiedCppName.t -> bool

  val lock_type_recursion : QualifiedCppName.t -> bool option

  val is_guard_type : Typ.name -> bool

  val get_unmodelled_mutex_guard : Tenv.t -> Procname.t -> HilExp.t list -> lock_effect option

  val constructor_retains_lock : Procname.t -> bool
end = struct
  type lock_model =
    { classname: string [@default ""]
    ; lock: string list [@default []]
    ; trylock: string list [@default []]
    ; trylock_zero: string list [@default []]  (** trylocks that return zero on success *)
    ; unlock: string list [@default []]
    ; recursive: bool option [@default None] }
  [@@deriving of_yojson]

  type lock_model_cfg = lock_model list [@@deriving of_yojson]

  let lock_models =
    let def =
      { classname= ""
      ; lock= ["lock"]
      ; trylock= ["try_lock"]
      ; trylock_zero= []
      ; unlock= ["unlock"]
      ; recursive= Some false }
    in
    let c_rec = {def with lock= []; trylock= []; unlock= []; recursive= Some true} in
    let shd =
      { def with
        lock= "lock_shared" :: def.lock
      ; trylock= "try_lock_shared" :: def.trylock
      ; unlock= "unlock_shared" :: def.unlock }
    in
    let rwm =
      { def with
        lock= ["acquireRead"; "acquireWrite"]
      ; trylock= ["attemptRead"; "attemptWrite"]
      ; unlock= ["release"] }
    in
    (* a timed mutex's primary interface is its bounded try-locks *)
    let timed = {def with trylock= ["try_lock_for"; "try_lock_until"] @ def.trylock} in
    let shd_timed =
      { shd with
        trylock=
          ["try_lock_for"; "try_lock_until"; "try_lock_shared_for"; "try_lock_shared_until"]
          @ shd.trylock }
    in
    let lock_type = {c_rec with recursive= Some false} in
    let config_locks = lock_model_cfg_of_yojson Config.lock_model in
    [ {c_rec with lock= ["pthread_mutex_lock"]; unlock= ["pthread_mutex_unlock"]}
    ; (* see [RecursiveMutexInit] for recursive ones; [_opaque_pthread_mutex_t] is the Darwin name *)
      {lock_type with classname= "pthread_mutex_t"}
    ; {lock_type with classname= "_opaque_pthread_mutex_t"}
    ; {def with classname= "android::Mutex"; trylock= []; trylock_zero= ["timedLock"; "tryLock"]}
    ; { def with
        classname= "apache::thrift::concurrency::Monitor"
      ; trylock= "timedlock" :: def.trylock }
    ; {def with classname= "apache::thrift::concurrency::Mutex"; trylock= "timedlock" :: def.trylock}
    ; {rwm with classname= "apache::thrift::concurrency::NoStarveReadWriteMutex"}
    ; {rwm with classname= "apache::thrift::concurrency::ReadWriteMutex"}
    ; {shd_timed with classname= "boost::shared_mutex"}
    ; { shd_timed with
        classname= "boost::upgrade_mutex"
      ; lock= "lock_upgrade" :: shd_timed.lock
      ; trylock= "try_lock_upgrade" :: shd_timed.trylock
      ; unlock= "unlock_upgrade" :: shd_timed.unlock }
    ; {def with classname= "boost::mutex"}
    ; {def with classname= "boost::recursive_mutex"; recursive= Some true}
    ; {timed with classname= "boost::timed_mutex"}
    ; {timed with classname= "boost::recursive_timed_mutex"; recursive= Some true}
    ; {def with classname= "folly::detail::distributed_mutex::DistributedMutex"}
    ; {def with classname= "folly::MicroSpinLock"}
    ; {shd with classname= "folly::RWSpinLock"}
    ; {shd with classname= "folly::SharedMutex"}
    ; {shd with classname= "folly::SharedMutexImpl"}
    ; {def with classname= "folly::SpinLock"}
    ; {def with classname= "std::mutex"}
    ; {def with classname= "std::recursive_mutex"; recursive= Some true}
    ; {timed with classname= "std::recursive_timed_mutex"; recursive= Some true}
    ; {shd with classname= "std::shared_mutex"}
    ; {shd_timed with classname= "std::shared_timed_mutex"}
    ; {timed with classname= "std::timed_mutex"} ]
    @ config_locks


  (* user models come last in [lock_models] so their [recursive] overrides the built-in one *)
  let recursive_of_classname =
    lazy
      (List.fold lock_models ~init:IString.Map.empty ~f:(fun acc {classname; recursive} ->
           if String.is_empty classname then acc
           else
             IString.Map.update classname
               (fun previous ->
                 Some (Option.first_some recursive previous |> Option.value ~default:true) )
               acc ) )


  let lock_type_recursion qname =
    IString.Map.find_opt (QualifiedCppName.to_qual_string qname) (Lazy.force recursive_of_classname)


  let is_recursive_lock_type qname =
    match lock_type_recursion qname with
    | None ->
        L.debug Analysis Medium
          "is_recursive_lock_type: Could not find lock type %s, will assume recursive@\n"
          (QualifiedCppName.to_qual_string qname) ;
        true
    | Some recursive ->
        recursive


  (** the classes we have a lock model for, including the ones [--lock-model] adds *)
  let is_known_lock_type =
    let lock_classnames =
      List.fold lock_models ~init:IString.Set.empty ~f:(fun acc {classname} ->
          if String.is_empty classname then acc else IString.Set.add classname acc )
    in
    fun qname -> IString.Set.mem (QualifiedCppName.to_qual_string qname) lock_classnames


  let mk_matcher methods =
    let matcher = QualifiedCppName.Match.of_fuzzy_qual_names methods in
    fun pname -> QualifiedCppName.Match.match_qualifiers matcher (Procname.get_qualifiers pname)


  let is_lock, is_unlock, is_trylock, is_zero_trylock, is_std_lock =
    (* TODO std::try_lock *)
    let mk_model_matcher ~f =
      let lock_methods =
        List.concat_map lock_models ~f:(fun mdl ->
            List.map (f mdl) ~f:(fun mtd -> mdl.classname ^ "::" ^ mtd) )
      in
      mk_matcher lock_methods
    in
    ( mk_model_matcher ~f:(fun mdl -> mdl.lock)
    , mk_model_matcher ~f:(fun mdl -> mdl.unlock)
    , mk_model_matcher ~f:(fun mdl -> mdl.trylock)
    , mk_model_matcher ~f:(fun mdl -> mdl.trylock_zero)
    , mk_matcher ["std::lock"] )


  (** C++ guard classes used for scope-based lock management. NB we pretend all classes below
      implement the mutex interface even though only [shared_lock] and [unique_lock] do, for
      simplicity. The comments summarise which methods are implemented. *)
  let guards =
    [ (* no lock/unlock *)
      "android::Mutex::Autolock"
    ; (* no lock/unlock *)
      "apache::thrift::concurrency::Guard"
    ; (* no lock/unlock *)
      "apache::thrift::concurrency::RWGuard"
    ; (* only unlock *)
      "folly::SharedMutex::ReadHolder"
    ; (* only unlock *)
      "folly::SharedMutexImpl::ReadHolder"
    ; (* only unlock *)
      "folly::SharedMutex::WriteHolder"
    ; (* only unlock *)
      "folly::SharedMutexImpl::WriteHolder"
    ; (* read/write locks under operator() etc *)
      "folly::LockedPtr"
    ; (* no lock/unlock *)
      "folly::SpinLockGuard"
    ; (* no lock/unlock *)
      "std::lock_guard"
    ; (* no lock/unlock, see [make_scoped_lock_construct] for the constructor *)
      "std::scoped_lock"
    ; (* everything *)
      "std::shared_lock"
    ; (* everything *)
      "std::unique_lock" ]


  let ( get_guard_constructor
      , get_guard_destructor
      , get_guard_lock
      , get_guard_unlock
      , get_guard_trylock ) =
    let get_class_and_qual_name guard =
      let qual_name = QualifiedCppName.of_qual_string guard in
      let class_name, _ = Option.value_exn (QualifiedCppName.extract_last qual_name) in
      (class_name, qual_name)
    in
    let make_with_classname ~f guard =
      let class_name, qual_name = get_class_and_qual_name guard in
      let qual = f class_name in
      let qual_constructor = QualifiedCppName.append_qualifier qual_name ~qual in
      QualifiedCppName.to_qual_string qual_constructor
    in
    let make_lock_unlock ~mthd guard =
      let qual_name = QualifiedCppName.of_qual_string guard in
      let qual_mthd = QualifiedCppName.append_qualifier qual_name ~qual:mthd in
      QualifiedCppName.to_qual_string qual_mthd
    in
    let make_trylock ~mthds guard =
      let qual_name = QualifiedCppName.of_qual_string guard in
      List.map mthds ~f:(fun qual ->
          QualifiedCppName.append_qualifier qual_name ~qual |> QualifiedCppName.to_qual_string )
    in
    ( make_with_classname ~f:(fun class_name -> class_name)
    , make_with_classname ~f:(fun class_name -> "~" ^ class_name)
    , make_lock_unlock ~mthd:"lock"
    , make_lock_unlock ~mthd:"unlock"
    , make_trylock ~mthds:["try_lock"; "owns_lock"] )


  let is_guard_constructor, is_guard_destructor, is_guard_unlock, is_guard_lock, is_guard_trylock =
    let make ~f =
      let constructors = List.map guards ~f in
      mk_matcher constructors
    in
    let make_trylock ~f =
      let methods = List.concat_map guards ~f in
      mk_matcher methods
    in
    ( make ~f:get_guard_constructor
    , make ~f:get_guard_destructor
    , make ~f:get_guard_unlock
    , make ~f:get_guard_lock
    , make_trylock ~f:get_guard_trylock )


  (** [folly::LockedPtr] is a guard for a [folly::Synchronized] whatever its mutex, but a
      [Synchronized] whose mutex provides no mutual exclusion locks nothing, so treating it as a
      lock makes the data it guards look protected. So the built-in guard is kept here only when the
      mutex is a type we have a lock model for. For any other mutex, a checker may still take the
      guard when the guard's constructor provably keeps a lock, see [get_unmodelled_mutex_guard].
      The mutex is the second template argument of the [Synchronized] the guard is instantiated
      with; when it cannot be read, keep the guard. *)
  let is_locked_ptr_type_of_unmodelled_mutex =
    let locked_ptr = QualifiedCppName.Match.of_fuzzy_qual_names ["folly::LockedPtr"] in
    function
    | Typ.CppClass {name; template_spec_info= Template {args= TType {desc= Tstruct sync} :: _}}
      when ( match QualifiedCppName.extract_last name with
             | Some ("LockedPtr", _) ->
                 true
             | _ ->
                 false )
           && QualifiedCppName.Match.match_qualifiers locked_ptr name -> (
      match Typ.Name.get_template_spec_info sync with
      | Some (Template {args= _ :: TType {desc= Tstruct (CppClass {name= mutex})} :: _})
      | Some (Template {args= _ :: TType {desc= Tstruct (CStruct mutex | CUnion mutex)} :: _}) ->
          not (is_known_lock_type mutex)
      | _ ->
          false )
    | _ ->
        false


  let is_locked_ptr_of_unmodelled_mutex pname =
    Procname.get_class_type_name pname |> Option.exists ~f:is_locked_ptr_type_of_unmodelled_mutex


  let is_guard_type =
    let matcher = QualifiedCppName.Match.of_fuzzy_qual_names guards in
    function
    | Typ.CppClass {name} as typename ->
        QualifiedCppName.Match.match_qualifiers matcher name
        && not (is_locked_ptr_type_of_unmodelled_mutex typename)
    | _ ->
        false


  let is_scoped_lock_constructor = mk_matcher ["std::scoped_lock::scoped_lock"]

  let is_adopt_lock_tag =
    let matcher = QualifiedCppName.Match.of_fuzzy_qual_names ["std::adopt_lock_t"] in
    function
    | HilExp.AccessExpression access_exp -> (
      (* the tag is passed by value, as (the address of) a temporary copy of [std::adopt_lock] *)
      match HilExp.AccessExpression.get_base access_exp with
      | _, {desc= Tstruct name | Tptr ({desc= Tstruct name}, _)} ->
          QualifiedCppName.Match.match_qualifiers matcher (Typ.Name.qual_name name)
      | _ ->
          false )
    | _ ->
        false


  (** Unlike the other guards, [std::scoped_lock] takes any number of mutexes, optionally preceded
      by [std::adopt_lock] when they are already held. Otherwise it acquires them all at once, with
      the deadlock-avoidance algorithm of [std::lock]. *)
  let make_scoped_lock_construct = function
    | guard :: tag :: (_ :: _ as locks) when is_adopt_lock_tag tag ->
        GuardConstruct {guard; locks; acquire_now= false}
    | guard :: (lock :: _ as locks) when not (is_adopt_lock_tag lock) ->
        GuardConstruct {guard; locks; acquire_now= true}
    | _ ->
        (* [std::scoped_lock<>] holds no mutex *)
        NoEffect


  (** The lock effect of a function that is not defined, from its clang thread safety attributes
      [acquire_capability], [release_capability] and [try_acquire_capability]. A defined function
      gets its effect from its summary instead. A capability is ["this"], a formal [f], a field
      [f->g] or [f.g] of a formal, or a field of [this]. Other capabilities, eg globals, are counted
      as locks but have no lock path. *)
  let get_capability_lock_effect ?(even_if_defined = false) pname actuals =
    (* builtins have no attributes, and missing attributes are not cached *)
    let attributes = if BuiltinDecl.is_declared pname then None else Attributes.load pname in
    match attributes with
    | Some {ProcAttributes.is_defined; formals; ret_annots}
      when (even_if_defined || not is_defined) && not (List.is_empty ret_annots) -> (
        let find_annot class_name =
          List.find ret_annots ~f:(fun {Annot.class_name= name} -> String.equal name class_name)
        in
        let formal_actual name =
          List.findi formals ~f:(fun _ (formal, _, _) ->
              String.equal (Mangled.to_string formal) name )
          |> Option.bind ~f:(fun (index, (_, typ, _)) ->
              List.nth actuals index |> Option.map ~f:(fun actual -> (actual, typ)) )
        in
        let receiver = formal_actual "this" in
        let rec field_address (pointer : HilExp.t) (typ : Typ.t) field_name =
          match (pointer, typ.desc) with
          | Cast (_, pointer), _ ->
              field_address pointer typ field_name
          | AccessExpression pointer, (Tptr ({desc= Tstruct class_name}, _) | Tstruct class_name) ->
              let open IOption.Let_syntax in
              let* obj = HilExp.AccessExpression.add_access pointer MemoryAccess.Dereference in
              let* field =
                HilExp.AccessExpression.add_access obj
                  (MemoryAccess.FieldAccess (Fieldname.make class_name field_name))
              in
              let+ address = HilExp.AccessExpression.add_access field MemoryAccess.TakeAddress in
              HilExp.AccessExpression address
          | _ ->
              None
        in
        let resolve name =
          match name with
          | "this" | "*this" ->
              Option.map receiver ~f:fst
          | _ -> (
            match formal_actual name with
            | Some (actual, _) ->
                Some actual
            | None -> (
                let field_of_formal =
                  List.find_map ["->"; "."] ~f:(fun on ->
                      String.substr_index name ~pattern:on
                      |> Option.map ~f:(fun i ->
                          (String.prefix name i, String.drop_prefix name (i + String.length on)) ) )
                in
                match field_of_formal with
                | Some (formal, field) ->
                    formal_actual formal
                    |> Option.bind ~f:(fun (actual, typ) -> field_address actual typ field)
                | None ->
                    Option.bind receiver ~f:(fun (actual, typ) -> field_address actual typ name) ) )
        in
        let locks {Annot.parameters} =
          List.filter_map parameters ~f:(function
            | {Annot.name= None; value= Annot.Str name} ->
                Some (resolve name |> Option.value ~default:(HilExp.Constant (Const.Cstr name)))
            | _ ->
                None )
        in
        let receiver = Option.map receiver ~f:fst in
        match
          ( find_annot Annotations.acquire_capability
          , find_annot Annotations.release_capability
          , find_annot Annotations.try_acquire_capability )
        with
        | Some acquire, None, None -> (
          match receiver with
          | Some guard when Procname.is_constructor pname ->
              GuardConstruct {guard; locks= locks acquire; acquire_now= true}
          | _ ->
              Lock (locks acquire) )
        | None, Some release, None -> (
          match receiver with
          | Some guard when Procname.is_destructor pname ->
              GuardDestroy guard
          | _ ->
              Unlock (locks release) )
        | None, None, Some try_acquire when not (Procname.is_constructor pname) ->
            let fails_on_true =
              List.exists try_acquire.parameters ~f:(fun {Annot.name} ->
                  Option.exists name ~f:(String.equal Annotations.fails_on_true) )
            in
            if fails_on_true then LockedIfZero (locks try_acquire)
            else LockedIfTrue (locks try_acquire)
        | _ ->
            NoEffect )
    | _ ->
        NoEffect


  (* [std::unique_lock] and [std::shared_lock] can be moved, and their move constructor has
     the same arity as the one taking a mutex. Tell them apart by the argument's type: a guard is
     built from a mutex, never from another guard of its own class. *)
  let guard_moved_from guard from =
    let class_of (exp : HilExp.t) =
      match exp with
      | AccessExpression access_exp -> (
        match HilExp.AccessExpression.get_base access_exp with
        | _, {Typ.desc= Tstruct name | Tptr ({desc= Tstruct name}, _)} ->
            Some name
        | _ ->
            None )
      | _ ->
          None
    in
    match (class_of guard, class_of from) with
    | Some guard_class, Some from_class ->
        Typ.Name.equal guard_class from_class
    | _ ->
        false


  let has_assertion_constructor_body pname =
    Procdesc.load pname
    |> Option.exists ~f:(fun proc_desc ->
        let certified_non_atomic =
          List.exists (Procdesc.get_attributes proc_desc).ret_annots ~f:(fun {Annot.class_name} ->
              String.equal class_name Annotations.non_atomic_constructor )
        in
        Procdesc.is_defined proc_desc
        && Procdesc.fold_instrs proc_desc ~init:true ~f:(fun assertion _ (instr : Sil.instr) ->
            assertion
            &&
            match instr with
            | Call _ ->
                false
            | _ when certified_non_atomic ->
                true
            | Load {e= Lvar pvar} | Store {e1= Lvar pvar} ->
                (* Unmarked captures keep the conservative rule: absence of Call instructions
                   alone does not rule out atomic lock primitives lowered to loads/stores. *)
                not (Pvar.is_global pvar)
            | Metadata _ ->
                true
            | _ ->
                false ) )


  (* A [scoped_lockable] class exists to hold a capability for the lifetime of an instance, so
     what its constructor and destructor DECLARE is a statement about the whole object, and is
     believed even when they are defined. An ordinary annotated method is not that -- it may take
     the lock in one of several branches, or take others besides -- so it keeps being read from
     its body, which is also what keeps the lock names such a method produces unchanged. The
     no-argument [lock] and [unlock] contracts are also available to a caller that has already
     tracked the object as a guard and finds no lock state in the method's body summary.

     Without this, a guard whose constructor is defined in a header acquires nothing: its body
     builds a guard of its own over a member, and guarded locks are dropped from a summary
     because interprocedural handling of guards does not exist. *)
  let get_scoped_capability_lock_effect tenv pname actuals =
    let is_scoped_lockable () =
      Procname.get_class_type_name pname
      |> Option.bind ~f:(Tenv.lookup tenv)
      |> Option.exists ~f:(fun {Struct.annots} ->
          Annotations.ia_ends_with annots Annotations.scoped_lockable )
    in
    if
      ( Procname.is_constructor pname || Procname.is_destructor pname
      || Int.equal (List.length actuals) 1
         && List.mem ["lock"; "unlock"] (Procname.get_method pname) ~equal:String.equal )
      && is_scoped_lockable ()
    then
      match get_capability_lock_effect ~even_if_defined:true pname actuals with
      | GuardConstruct {acquire_now= true; _} when has_assertion_constructor_body pname ->
          (* A constructor without calls or atomic operations only asserts the capability. An
             empty lock summary is not enough: real guards can lock through member guards whose
             acquisitions are dropped from their summary. *)
          NoEffect
      | lock_effect ->
          lock_effect
    else NoEffect


  (* the effect of a method of a built-in guard class, [None] for any other method *)
  let get_builtin_guard_lock_effect pname actuals =
    if is_guard_constructor pname then
      Some
        ( match actuals with
        | [guard; from] when guard_moved_from guard from ->
            GuardTransfer {guard; from}
        | _ ->
            make_guard_construct pname actuals )
    else if is_guard_lock pname then Some (make_guard_lock pname actuals)
    else if is_guard_unlock pname then Some (make_guard_unlock pname actuals)
    else if is_guard_destructor pname then Some (make_guard_destructor pname actuals)
    else if is_guard_trylock pname then Some (make_guard_trylock pname actuals)
    else None


  let get_lock_effect pname actuals =
    let fst_arg = match actuals with x :: _ -> [x] | _ -> [] in
    if is_std_lock pname then make_lock pname actuals
    else if is_lock pname then make_lock pname fst_arg
    else if is_unlock pname then make_unlock pname fst_arg
    else if is_trylock pname then make_trylock pname fst_arg
    else if is_zero_trylock pname then make_zero_trylock pname fst_arg
    else if is_locked_ptr_of_unmodelled_mutex pname then get_capability_lock_effect pname actuals
    else if is_scoped_lock_constructor pname then make_scoped_lock_construct actuals
    else
      match get_builtin_guard_lock_effect pname actuals with
      | Some lock_effect ->
          lock_effect
      | None ->
          get_capability_lock_effect pname actuals


  (** How many more locks a procedure holds when it returns than on entry, on EVERY path that
      returns: [None] when no path returns. A successful try-lock counts on the branch where it
      succeeded, defined callees are followed through their bodies, and a call without a body is
      assumed to leave the locks alone. So a lock taken on only one path, or taken and released
      again, is not retained. *)
  module Retained = struct
    (** [tries]: the variables that hold the result of a try-lock, with whether a non-zero value
        means that the lock was taken *)
    type state = {held: int; tries: (Var.t * bool) list}

    let max_depth = 10

    let bound n = Int.max (-5) (Int.min 5 n)

    let join (lhs : state option) (rhs : state option) =
      match (lhs, rhs) with
      | None, state | state, None ->
          state
      | Some lhs, Some rhs ->
          let in_rhs (var, on_nonzero) =
            List.exists rhs.tries ~f:(fun (var', on_nonzero') ->
                Var.equal var var' && Bool.equal on_nonzero on_nonzero' )
          in
          Some {held= Int.min lhs.held rhs.held; tries= List.filter lhs.tries ~f:in_rhs}


    (* a join only shrinks [tries], so its length tells whether it changed *)
    let equal_state (lhs : state) (rhs : state) =
      Int.equal lhs.held rhs.held && Int.equal (List.length lhs.tries) (List.length rhs.tries)


    (* if [cond] being true says whether a try-lock succeeded: its variable and the answer *)
    let rec try_outcome tries (cond : Exp.t) =
      let negate = Option.map ~f:(fun (var, taken) -> (var, not taken)) in
      let is_zero = function Exp.Const (Const.Cint n) -> IntLit.iszero n | _ -> false in
      let compared_to_zero lhs rhs =
        if is_zero rhs then Some lhs else if is_zero lhs then Some rhs else None
      in
      match cond with
      | Exp.Var id ->
          let var = Var.of_id id in
          List.Assoc.find tries ~equal:Var.equal var |> Option.map ~f:(fun taken -> (var, taken))
      | Exp.Cast (_, cond) ->
          try_outcome tries cond
      | Exp.UnOp (Unop.LNot, cond, _) ->
          negate (try_outcome tries cond)
      | Exp.BinOp (Binop.Ne, lhs, rhs) ->
          compared_to_zero lhs rhs |> Option.bind ~f:(try_outcome tries)
      | Exp.BinOp (Binop.Eq, lhs, rhs) ->
          compared_to_zero lhs rhs |> Option.bind ~f:(try_outcome tries) |> negate
      | _ ->
          None


    let memo : int option Procname.Hash.t = Procname.Hash.create 16

    let rec at_exit depth pname =
      match Procname.Hash.find_opt memo pname with
      | Some result ->
          result
      | None ->
          (* a recursive call is assumed to leave the locks alone *)
          Procname.Hash.replace memo pname (Some 0) ;
          let result =
            match Procdesc.load pname with
            | Some proc_desc when Procdesc.is_defined proc_desc && depth < max_depth ->
                analyze depth proc_desc
            | _ ->
                Some 0
          in
          Procname.Hash.replace memo pname result ;
          result


    and analyze depth proc_desc =
      (* the guards constructed in this body, with the number of locks each was given *)
      let guards = ref [] in
      let exec_instr (state : state option) (instr : Sil.instr) =
        match (state, instr) with
        | None, _ ->
            None
        | Some state, Sil.Call ((ret, _), Exp.Const (Const.Cfun callee), actuals, _, _) -> (
            let actuals =
              List.map actuals ~f:(fun (exp, typ) ->
                  HilExp.of_sil ~include_array_indexes:false
                    ~f_resolve_id:(fun _ -> None)
                    ~add_deref:false exp typ )
            in
            let add n = Some {state with held= bound (state.held + n)} in
            let try_lock on_nonzero =
              Some {state with tries= (Var.of_id ret, on_nonzero) :: state.tries}
            in
            match get_lock_effect callee actuals with
            | Lock locks ->
                add (Int.max 1 (List.length locks))
            | Unlock locks ->
                add (-Int.max 1 (List.length locks))
            | GuardConstruct {guard; locks; acquire_now} ->
                guards := (guard, List.length locks) :: !guards ;
                if acquire_now then add (List.length locks) else Some state
            | GuardLock _ ->
                add 1
            | GuardUnlock _ ->
                add (-1)
            | GuardDestroy guard ->
                List.find_map !guards ~f:(fun (constructed, n) ->
                    Option.some_if (HilExp.equal constructed guard) n )
                |> Option.value ~default:1 |> Int.neg |> add
            | GuardTransfer _ ->
                Some state
            | LockedIfTrue _ | GuardLockedIfTrue _ ->
                try_lock true
            | LockedIfZero _ ->
                try_lock false
            | NoEffect ->
                at_exit (depth + 1) callee |> Option.bind ~f:add )
        | Some state, Sil.Prune (cond, _, _, _) -> (
          match try_outcome state.tries cond with
          | Some (var, taken) ->
              let tries = List.filter state.tries ~f:(fun (var', _) -> not (Var.equal var var')) in
              Some {held= (if taken then bound (state.held + 1) else state.held); tries}
          | None ->
              Some state )
        | Some state, Sil.Store {e1= Exp.Lvar pvar; e2= Exp.Var id} -> (
          match List.Assoc.find state.tries ~equal:Var.equal (Var.of_id id) with
          | Some on_nonzero ->
              Some {state with tries= (Var.of_pvar pvar, on_nonzero) :: state.tries}
          | None ->
              Some state )
        | Some state, Sil.Load {id; e= Exp.Lvar pvar} -> (
          match List.Assoc.find state.tries ~equal:Var.equal (Var.of_pvar pvar) with
          | Some on_nonzero ->
              Some {state with tries= (Var.of_id id, on_nonzero) :: state.tries}
          | None ->
              Some state )
        | Some _, _ ->
            state
      in
      let start = Procdesc.get_start_node proc_desc in
      let inputs =
        ref (Procdesc.IdMap.singleton (Procdesc.Node.get_id start) {held= 0; tries= []})
      in
      let work = Queue.create () in
      Queue.enqueue work start ;
      let rec fixpoint () =
        match Queue.dequeue work with
        | None ->
            ()
        | Some node ->
            let input = Procdesc.IdMap.find_opt (Procdesc.Node.get_id node) !inputs in
            let output = Instrs.fold (Procdesc.Node.get_instrs node) ~init:input ~f:exec_instr in
            if Option.is_some output then
              List.iter (Procdesc.Node.get_succs node) ~f:(fun succ ->
                  let id = Procdesc.Node.get_id succ in
                  let old = Procdesc.IdMap.find_opt id !inputs in
                  match join old output with
                  | Some joined when not (Option.equal equal_state old (Some joined)) ->
                      inputs := Procdesc.IdMap.add id joined !inputs ;
                      Queue.enqueue work succ
                  | _ ->
                      () ) ;
            fixpoint ()
      in
      fixpoint () ;
      Procdesc.IdMap.find_opt (Procdesc.Node.get_id (Procdesc.get_exit_node proc_desc)) !inputs
      |> Option.map ~f:(fun {held} -> held)
  end

  let constructor_retains_lock ctor =
    match Retained.at_exit 0 ctor with Some held -> held > 0 | None -> false


  (* whether a constructor of the [folly::LockedPtr] class keeps a lock on every return *)
  let locked_ptr_retains_lock =
    let memo : bool Typ.Name.Hash.t = Typ.Name.Hash.create 16 in
    fun tenv class_name ->
      match Typ.Name.Hash.find_opt memo class_name with
      | Some retains ->
          retains
      | None ->
          let retains =
            List.exists (Tenv.find_cpp_constructor tenv class_name) ~f:constructor_retains_lock
          in
          Typ.Name.Hash.replace memo class_name retains ;
          retains


  let get_unmodelled_mutex_guard tenv pname actuals =
    match Procname.get_class_type_name pname with
    | Some class_name when is_locked_ptr_type_of_unmodelled_mutex class_name ->
        get_builtin_guard_lock_effect pname actuals
        |> Option.filter ~f:(fun _ -> locked_ptr_retains_lock tenv class_name)
    | _ ->
        None
end

module Java : sig
  val get_lock_effect : Procname.t -> Procname.Java.t -> HilExp.t list -> lock_effect
end = struct
  let std_locks =
    [ "java.util.concurrent.locks.Lock"
    ; "java.util.concurrent.locks.ReentrantLock"
    ; "java.util.concurrent.locks.ReentrantReadWriteLock$ReadLock"
    ; "java.util.concurrent.locks.ReentrantReadWriteLock$WriteLock" ]


  (* Kotlin's coroutine mutex. [withLock] is an inline extension function, so what reaches Infer
     is the body it expands to: [lock(owner, continuation)], the guarded code, and [unlock(owner)]
     in a finally. [lock] is a suspend fun, hence the trailing continuation argument and the
     Object return; [tryLock(owner)] returns a boolean. Named separately from [std_locks] because
     this interface is neither a java.util.concurrent lock nor does it carry that package's
     [lockInterruptibly]. *)
  let coroutine_mutex = "kotlinx.coroutines.sync.Mutex"

  (* Every one of these takes [owner] with a default of null, and omitting it at a Kotlin call
     site does not call the method: kotlinc emits a static synthetic bridge on the interface,
     [unlock$default(Mutex, Object, int, Object)], which fills the defaults in and calls it. The
     receiver is that bridge's FIRST argument, so [fst_arg] is still the mutex and only the name
     differs. [withLock] passes [owner] explicitly from its inlined body and so reaches [lock]
     directly -- which is why matching the declared names alone covers [withLock { }] and misses
     every plain [mutex.unlock()]. *)
  let coroutine_mutex_method classname methodname name =
    String.equal classname coroutine_mutex
    && String.equal
         (String.chop_suffix methodname ~suffix:"$default" |> Option.value ~default:methodname)
         name


  let is_lock classname methodname =
    List.mem std_locks classname ~equal:String.equal
    && List.mem ["lock"; "lockInterruptibly"] methodname ~equal:String.equal
    || coroutine_mutex_method classname methodname "lock"
    || String.equal classname "com.facebook.buck.util.concurrent.AutoCloseableReadWriteUpdateLock"
       && List.mem ["readLock"; "updateLock"; "writeLock"] methodname ~equal:String.equal


  let is_unlock classname methodname =
    (String.equal methodname "unlock" && List.mem std_locks classname ~equal:String.equal)
    || coroutine_mutex_method classname methodname "unlock"


  let is_trylock classname methodname =
    (String.equal methodname "tryLock" && List.mem std_locks classname ~equal:String.equal)
    || coroutine_mutex_method classname methodname "tryLock"


  let get_lock_effect pname java_pname actuals =
    let fst_arg = match actuals with x :: _ -> [x] | _ -> [] in
    if is_thread_utils_method "assertHoldsLock" pname then make_lock pname fst_arg
    else
      let classname = Procname.Java.get_class_name java_pname in
      let methodname = Procname.Java.get_method java_pname in
      if is_lock classname methodname then make_lock pname fst_arg
      else if is_unlock classname methodname then make_unlock pname fst_arg
      else if is_trylock classname methodname then make_trylock pname fst_arg
      else NoEffect
end

let get_lock_effect pname actuals =
  let fst_arg = match actuals with x :: _ -> [x] | _ -> [] in
  match pname with
  | _ when Procname.equal pname BuiltinDecl.__set_locked_attribute ->
      make_lock pname fst_arg
  | _ when Procname.equal pname BuiltinDecl.__delete_locked_attribute ->
      make_unlock pname fst_arg
  | Procname.Java java_pname ->
      Java.get_lock_effect pname java_pname actuals
  | Procname.(ObjC_Cpp _ | C _) ->
      Clang.get_lock_effect pname actuals
  | _ ->
      NoEffect


let get_current_class_and_annotated_superclasses is_annot tenv pname =
  match pname with
  | Procname.Java java_pname ->
      let current_class = Procname.Java.get_class_type_name java_pname in
      let annotated_classes =
        PatternMatch.Java.find_superclasses_with_attributes is_annot tenv current_class
      in
      Some (current_class, annotated_classes)
  | _ ->
      None


let is_android_lifecycle_method tenv pname =
  let package_starts_with_android procname =
    Procname.get_class_type_name procname
    |> Option.exists ~f:(fun typename ->
        match (typename : Typ.Name.t) with
        | CUnion _
        | CStruct _
        | CppClass _
        | CSharpClass _
        | ErlangType _
        | HackClass _
        | ObjcClass _
        | ObjcProtocol _
        | PythonClass _
        | SwiftClass _
        | ObjcBlock _
        | CFunction _
        | SwiftClosure _ ->
            false
        | JavaClass java_class_name ->
            JavaClassName.package java_class_name
            |> Option.exists ~f:(String.is_prefix ~prefix:"android") )
  in
  let overrides_android_method tenv pname =
    PatternMatch.override_exists package_starts_with_android tenv pname
  in
  let method_starts_with_on pname = Procname.get_method pname |> String.is_prefix ~prefix:"on" in
  let is_allow_listed pname =
    match Procname.get_method pname with
    (* [IntentService.onHandleIntent] is an exception *)
    | "onHandleIntent" ->
        true
    | _ ->
        false
  in
  let test_pname pname =
    match (pname : Procname.t) with
    | C _ | Rust _ | Erlang _ | Hack _ | Block _ | ObjC_Cpp _ | CSharp _ | Python _ | Swift _ ->
        false
    | Java _ ->
        method_starts_with_on pname
        && (not (is_allow_listed pname))
        && overrides_android_method tenv pname
  in
  test_pname pname


type annotation_trail = DirectlyAnnotated | Override of Procname.t | SuperClass of Typ.name
[@@deriving compare]

let find_override_or_superclass_annotated is_annot tenv proc_name =
  let is_annotated pn = Annotations.pname_has_return_annot pn is_annot in
  let is_override = Staged.unstage (PatternMatch.has_same_signature proc_name) in
  let find_override_or_superclass_aux class_name =
    Tenv.find_map_supers tenv class_name ~f:(fun name struct_opt ->
        Option.bind struct_opt ~f:(fun ({Struct.methods} as str) ->
            if Annotations.struct_typ_has_annot str is_annot then Some (SuperClass name)
            else
              List.find_map methods ~f:(fun (pn : Struct.tenv_method) ->
                  if is_override pn.name && is_annotated pn.name then Some (Override pn.name)
                  else None ) ) )
  in
  if is_annotated proc_name then Some DirectlyAnnotated
  else Procname.get_class_type_name proc_name |> Option.bind ~f:find_override_or_superclass_aux


let annotated_as predicate tenv pname =
  find_override_or_superclass_annotated predicate tenv pname |> Option.is_some


let annotated_as_worker_thread tenv pname = annotated_as Annotations.ia_is_worker_thread tenv pname

let annotated_as_named_thread pname =
  match Config.starvation_c_named_threads_annot with
  | `Assoc names ->
      let function_name = Procname.to_string pname in
      List.find_map
        ~f:(function
          | fun_name, `String thread_name when String.equal fun_name function_name ->
              Some thread_name
          | _ ->
              None )
        names
  | _ ->
      None


let annotated_as_uithread_equivalent tenv pname =
  annotated_as Annotations.ia_is_uithread_equivalent tenv pname


(** The input-method callback interfaces whose methods the framework delivers on one Looper.

    An editor's [InputConnection] is called by the input method through IPC, and the calls are
    dispatched on the handler the connection belongs to -- the view's Looper, which is the main
    thread unless the editor overrides [getHandler]. So they run on the same thread as the lifecycle
    callbacks and cannot race with them, or with each other.

    [is_android_lifecycle_method] misses them for one reason only: it requires the method name to
    start with "on", and these are [commitText], [setComposingText], [finishComposingText] and so
    on. The result is that in a [@ThreadSafe] editor every IME callback starts at [AnyThread]
    (through [is_marked_thread_safe]) and is reported against the confined lifecycle methods -- the
    false positives this allow-list removes.

    This is an ALLOW-LIST OF NAMED INTERFACES rather than a widening of the rule, and deliberately
    so. Dropping the "on" prefix requirement and confining every [android.*] override would also
    confine [IBinder.DeathRecipient.binderDied], which runs on a BINDER POOL thread and is the
    mechanism behind a known true positive: a service field read and rebound from the pool thread.
    [BinderDeathWatcher] in java/racerd pins that. *)
let input_method_callback_interfaces =
  [ "android.view.inputmethod.InputConnection"
  ; "android.view.inputmethod.InputConnectionWrapper"
  ; "android.view.inputmethod.BaseInputConnection" ]


let overrides_input_method_callback tenv pname =
  let declared_by_ime_interface procname =
    Procname.get_class_type_name procname
    |> Option.exists ~f:(fun typename ->
        match (typename : Typ.Name.t) with
        | JavaClass _ ->
            List.mem input_method_callback_interfaces (Typ.Name.name typename) ~equal:String.equal
        | _ ->
            false )
  in
  match (pname : Procname.t) with
  | Java _ ->
      PatternMatch.override_exists declared_by_ime_interface tenv pname
  | _ ->
      false


let runs_on_ui_thread tenv pname =
  is_android_lifecycle_method tenv pname
  || overrides_input_method_callback tenv pname
  || annotated_as_uithread_equivalent tenv pname


let get_scoped_capability_lock_effect = Clang.get_scoped_capability_lock_effect

let get_unmodelled_mutex_guard tenv pname actuals =
  match pname with
  | Procname.ObjC_Cpp _ ->
      Clang.get_unmodelled_mutex_guard tenv pname actuals
  | _ ->
      None


let constructor_retains_lock = Clang.constructor_retains_lock

let is_guard_type tenv typename =
  Clang.is_guard_type typename
  || Tenv.lookup tenv typename
     |> Option.exists ~f:(fun {Struct.annots} ->
         Annotations.ia_ends_with annots Annotations.scoped_lockable )


let is_recursive_lock_type (typename : Typ.name) =
  match typename with
  | CppClass {name} | CStruct name | CUnion name ->
      Clang.is_recursive_lock_type name
  | _ ->
      true


let lock_type_recursion (typename : Typ.name) =
  match typename with
  | CppClass {name} | CStruct name | CUnion name ->
      Clang.lock_type_recursion name
  | _ ->
      None
