(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2
module F = Format
module AccessExpression = HilExp.AccessExpression
module Domain = Concurrency.RacerDDomain
module LockDomain = Domain.LockDomain
module LockIds = Domain.LockIds

let cpp_class ?(is_union = false) name =
  Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union (QualifiedCppName.of_qual_string name)


let owner = cpp_class "Owner"

let inner_class = cpp_class "Inner"

let union_class = Typ.Name.C.union_from_qual_name (QualifiedCppName.of_qual_string "Locks")

let mutex_class = cpp_class "std::mutex"

let mutex_typ = Typ.mk (Tstruct mutex_class)

(* a wrapper of a lock, that may refer to the lock of another object *)
let wrapper_typ = Typ.mk (Tstruct (cpp_class "std::unique_lock"))

(* a mutex whose state is a member that is a mutex too *)
let android_mutex = cpp_class "android::Mutex"

let pthread_mutex = cpp_class "pthread_mutex_t"

let pointer_to typ = Typ.mk (Tptr (typ, Pk_pointer))

let field ?(class_name = owner) name = Fieldname.make class_name name

let tenv =
  let tenv = Tenv.create () in
  let mk_struct class_name fields =
    Tenv.mk_struct tenv
      ~fields:(List.map fields ~f:(fun (name, typ) -> Struct.mk_field (field ~class_name name) typ))
      class_name
    |> ignore
  in
  mk_struct mutex_class [] ;
  mk_struct owner
    [ ("a", mutex_typ)
    ; ("b", mutex_typ)
    ; ("c", mutex_typ)
    ; ("p", pointer_to mutex_typ)
    ; ("q", pointer_to mutex_typ)
    ; ("w1", wrapper_typ)
    ; ("w2", wrapper_typ)
    ; ("inner", Typ.mk (Tstruct inner_class))
    ; ("locks", Typ.mk (Tstruct union_class))
    ; ("am", Typ.mk (Tstruct android_mutex)) ] ;
  mk_struct pthread_mutex [] ;
  mk_struct android_mutex [("mMutex", Typ.mk (Tstruct pthread_mutex))] ;
  mk_struct inner_class [("m", mutex_typ); ("n", mutex_typ)] ;
  mk_struct union_class [("m", mutex_typ); ("n", mutex_typ)] ;
  tenv


(* a method of [owner] *)
let pname = Procname.from_string_c_fun "method"

let this_typ = pointer_to (Typ.mk (Tstruct owner))

let formals =
  FormalMap.make
    { (ProcAttributes.default (SourceFile.invalid __FILE__) pname) with
      formals=
        [ (Mangled.from_string "this", this_typ, Annot.Item.empty)
        ; (Mangled.from_string "m", pointer_to mutex_typ, Annot.Item.empty) ] }


let this = AccessExpression.base (Var.of_pvar (Pvar.mk (Mangled.from_string "this") pname), this_typ)

(* the formal [m] at position 1, a pointer to a mutex *)
let formal_m =
  AccessExpression.base (Var.of_pvar (Pvar.mk (Mangled.from_string "m") pname), pointer_to mutex_typ)


let deref exp = Option.value_exn (AccessExpression.add_access exp MemoryAccess.Dereference)

let address exp = Option.value_exn (AccessExpression.address_of exp)

(* [&this->f1.f2...] *)
let member fields =
  List.fold fields ~init:(deref this) ~f:(fun exp field -> AccessExpression.field_offset exp field)
  |> address


(* [this->p], the mutex a pointer member points to *)
let pointee name = AccessExpression.field_offset (deref this) (field name)

let source_file = SourceFile.invalid __FILE__

(* [&g], a global mutex defined here unless [declared] *)
let global ?(declared = false) name =
  let translation_unit = if declared then None else Some source_file in
  AccessExpression.base
    (Var.of_pvar (Pvar.mk_global ?translation_unit (Mangled.from_string name)), mutex_typ)
  |> address


let lock exp = Option.value_exn (Domain.LockIdentity.make formals (HilExp.AccessExpression exp))

let a = lock (member [field "a"])

let b = lock (member [field "b"])

let c = lock (member [field "c"])

let ids locks = List.fold locks ~init:LockIds.empty ~f:(fun ids lock -> LockIds.add (Some lock) ids)

let assert_conflict ~expected ids1 ids2 _ =
  assert_equal ~printer:Bool.to_string expected (LockIds.do_not_exclude tenv ids1 ids2) ;
  assert_equal ~printer:Bool.to_string expected (LockIds.do_not_exclude tenv ids2 ids1)


let exclusion_tests =
  [ "distinct members" >:: assert_conflict ~expected:true (ids [a]) (ids [b])
  ; "same member" >:: assert_conflict ~expected:false (ids [a]) (ids [a])
  ; "pointer members"
    >:: assert_conflict ~expected:false (ids [lock (pointee "p")]) (ids [lock (pointee "q")])
  ; "pointer member and member"
    >:: assert_conflict ~expected:false (ids [lock (pointee "p")]) (ids [a])
  ; "wrappers of locks"
    >:: assert_conflict ~expected:false
          (ids [lock (member [field "w1"])])
          (ids [lock (member [field "w2"])])
  ; "nested distinct members"
    >:: assert_conflict ~expected:true
          (ids [lock (member [field "inner"; field ~class_name:inner_class "m"])])
          (ids [lock (member [field "inner"; field ~class_name:inner_class "n"])])
  ; "member and a member inside it"
    >:: assert_conflict ~expected:false
          (ids [lock (member [field "inner"])])
          (ids [lock (member [field "inner"; field ~class_name:inner_class "m"])])
  ; "a mutex and a mutex inside it"
    >:: assert_conflict ~expected:false
          (ids [lock (member [field "am"])])
          (ids [lock (member [field "am"; field ~class_name:android_mutex "mMutex"])])
  ; "a mutex and a mutex beside it"
    >:: assert_conflict ~expected:true
          (ids [lock (member [field "am"; field ~class_name:android_mutex "mMutex"])])
          (ids [a])
  ; "members of a union"
    >:: assert_conflict ~expected:false
          (ids [lock (member [field "locks"; field ~class_name:union_class "m"])])
          (ids [lock (member [field "locks"; field ~class_name:union_class "n"])])
  ; "two globals"
    >:: assert_conflict ~expected:true (ids [lock (global "g1")]) (ids [lock (global "g2")])
  ; "a global that is only declared may be an alias"
    >:: assert_conflict ~expected:false
          (ids [lock (global "g1")])
          (ids [lock (global ~declared:true "g2")])
  ; "same global"
    >:: assert_conflict ~expected:false (ids [lock (global "g1")]) (ids [lock (global "g1")])
  ; "global and member" >:: assert_conflict ~expected:false (ids [lock (global "g1")]) (ids [a])
  ; "formal and member" >:: assert_conflict ~expected:false (ids [lock formal_m]) (ids [a])
  ; "anonymous lock" >:: assert_conflict ~expected:false (LockIds.add None (ids [a])) (ids [b])
  ; "unknown locks" >:: assert_conflict ~expected:false LockIds.unknown (ids [b])
  ; "no lock" >:: assert_conflict ~expected:false LockIds.empty (ids [b])
  ; "one lock in common" >:: assert_conflict ~expected:false (ids [a; b]) (ids [b])
  ; "no lock in common" >:: assert_conflict ~expected:true (ids [a; b]) (ids [c]) ]


let equal_locks locks1 locks2 =
  LockDomain.leq ~lhs:locks1 ~rhs:locks2 && LockDomain.leq ~lhs:locks2 ~rhs:locks1


let equal_ids ids1 ids2 = LockIds.leq ~lhs:ids1 ~rhs:ids2 && LockIds.leq ~lhs:ids2 ~rhs:ids1

let assert_ids expected (astate : Domain.t) =
  assert_bool
    (F.asprintf "expected %a, got %a" LockIds.pp expected LockIds.pp astate.lock_ids)
    (equal_ids expected astate.lock_ids)


(* whether a read holding these locks would be reported against a write holding [a] *)
let assert_excludes_a (astate : Domain.t) =
  assert_bool
    (F.asprintf "%a do not exclude a" LockIds.pp astate.lock_ids)
    (not (LockIds.do_not_exclude tenv astate.lock_ids (ids [a])))


let guard name = Some (Var.of_pvar (Pvar.mk (Mangled.from_string name) pname))

let release ?(only_acquired = false) locks = Domain.release_lock ~only_acquired locks

let not_assigned _ = false

let state_tests =
  [ ( "counts are those computed without identities"
    >:: fun _ ->
    let astate =
      Domain.initial |> Domain.acquire_lock (Some a) |> Domain.acquire_lock None |> release [b]
      |> release [] |> release [a] |> Domain.acquire_lock (Some b) |> release ~only_acquired:true [c]
      |> Domain.may_acquire_locks [Some c; None]
      |> Domain.assume_lock_held ~held:true
      |> Domain.construct_guard (guard "g") [Some a; None] ~acquire_now:true
      |> Domain.construct_guard (guard "h") [Some c] ~acquire_now:false
      |> Domain.lock_guard (guard "h")
      |> Domain.try_lock_guard (guard "h")
      |> Domain.transfer_guard ~guard:(guard "k") ~from:(guard "g")
      |> Domain.unlock_guard ~only_acquired:true (guard "h")
      |> Domain.destroy_guard ~only_acquired:true ~count:2 (guard "g")
      |> Domain.forget_lock_ids
      |> Domain.assume_lock_held ~held:false
    in
    let locks =
      LockDomain.initial |> LockDomain.acquire_lock |> LockDomain.acquire_lock
      |> LockDomain.release_lock |> LockDomain.release_lock |> LockDomain.release_lock
      |> LockDomain.acquire_lock |> LockDomain.release_acquired_lock |> LockDomain.acquire_lock
      |> LockDomain.acquire_lock |> LockDomain.acquire_lock |> LockDomain.acquire_lock
      |> LockDomain.acquire_lock |> LockDomain.release_acquired_lock
      |> LockDomain.release_acquired_lock |> LockDomain.release_acquired_lock
      |> LockDomain.release_acquired_lock
    in
    assert_bool "counts differ" (equal_locks locks astate.locks) )
  ; ( "a release removes the lock it names"
    >:: fun _ ->
    Domain.initial |> Domain.acquire_lock (Some a) |> Domain.acquire_lock (Some b) |> release [a]
    |> assert_ids (ids [b]) )
  ; ( "a recursive lock stays held"
    >:: fun _ ->
    Domain.initial |> Domain.acquire_lock (Some a) |> Domain.acquire_lock (Some a) |> release [a]
    |> assert_ids (ids [a]) )
  ; ( "a release that names no lock keeps every identity"
    >:: fun _ ->
    Domain.initial |> Domain.acquire_lock (Some a) |> Domain.acquire_lock (Some b) |> release []
    |> assert_ids (ids [a; b]) )
  ; ( "a count of zero keeps the identities"
    >:: fun _ ->
    let astate =
      Domain.initial |> Domain.acquire_lock (Some a) |> release [] |> release []
      |> Domain.acquire_lock (Some b)
    in
    assert_ids (ids [a; b]) astate ;
    assert_excludes_a astate )
  ; ( "a failed try-lock keeps the locks held"
    >:: fun _ ->
    Domain.initial |> Domain.acquire_lock (Some a) |> Domain.may_acquire_locks [Some c]
    |> Domain.assume_lock_held ~held:false
    |> Domain.acquire_lock (Some b) |> assert_excludes_a )
  ; ( "a lock held as many times as counted stays held"
    >:: fun _ ->
    let held = Fn.apply_n_times ~n:(LockIds.max_count + 1) (Domain.acquire_lock (Some a)) in
    Domain.initial |> held
    |> Fn.apply_n_times ~n:LockIds.max_count (release [a])
    |> Domain.acquire_lock (Some b) |> assert_excludes_a )
  ; ( "a guard gives back its lock"
    >:: fun _ ->
    Domain.initial
    |> Domain.construct_guard (guard "g") [Some a] ~acquire_now:true
    |> Domain.destroy_guard ~only_acquired:true ~count:1 (guard "g")
    |> Domain.acquire_lock (Some b)
    |> assert_ids (ids [b]) )
  ; ( "a guard that holds nothing gives back nothing"
    >:: fun _ ->
    Domain.initial |> Domain.acquire_lock (Some a)
    |> Domain.construct_guard (guard "g") [Some c] ~acquire_now:false
    |> Domain.destroy_guard ~only_acquired:true ~count:1 (guard "g")
    |> Domain.acquire_lock (Some b)
    |> assert_ids (ids [a; b]) )
  ; ( "an unlocked guard gives back its lock once"
    >:: fun _ ->
    Domain.initial |> Domain.acquire_lock (Some a)
    |> Domain.construct_guard (guard "g") [Some a] ~acquire_now:true
    |> Domain.unlock_guard ~only_acquired:true (guard "g")
    |> Domain.destroy_guard ~only_acquired:true ~count:1 (guard "g")
    |> assert_ids (ids [a]) )
  ; ( "a deferred guard gives back what it locked"
    >:: fun _ ->
    Domain.initial
    |> Domain.construct_guard (guard "g") [Some a] ~acquire_now:false
    |> Domain.lock_guard (guard "g")
    |> Domain.destroy_guard ~only_acquired:true ~count:1 (guard "g")
    |> assert_ids LockIds.empty )
  ; ( "a moved guard gives back its lock once"
    >:: fun _ ->
    let astate =
      Domain.initial
      |> Domain.construct_guard (guard "g") [Some a] ~acquire_now:true
      |> Domain.transfer_guard ~guard:(guard "h") ~from:(guard "g")
      |> Domain.destroy_guard ~only_acquired:true ~count:1 (guard "g")
    in
    assert_excludes_a astate ;
    astate
    |> Domain.destroy_guard ~only_acquired:true ~count:1 (guard "h")
    |> assert_ids LockIds.empty )
  ; ( "a guard passed to a call is forgotten"
    >:: fun _ ->
    let g = Option.value_exn (guard "g") in
    let passed = HilExp.AccessExpression (address (AccessExpression.base (g, mutex_typ))) in
    Domain.initial
    |> Domain.construct_guard (Some g) [Some a] ~acquire_now:true
    |> Domain.forget_guards [passed]
    |> Domain.destroy_guard ~only_acquired:true ~count:1 (Some g)
    |> assert_ids (ids [a]) )
  ; ( "a guard in different states on two paths is forgotten"
    >:: fun _ ->
    let constructed =
      Domain.initial |> Domain.construct_guard (guard "g") [Some a] ~acquire_now:true
    in
    let unlocked = constructed |> Domain.unlock_guard ~only_acquired:true (guard "g") in
    Domain.join constructed unlocked
    |> Domain.destroy_guard ~only_acquired:true ~count:1 (guard "g")
    |> assert_ids (ids [a]) )
  ; ( "an untracked guard takes a lock with no identity"
    >:: fun _ ->
    Domain.initial |> Domain.lock_guard None |> Domain.acquire_lock (Some b) |> assert_excludes_a )
  ; ( "a guard constructed with a tag may hold its lock"
    >:: fun _ ->
    Domain.initial
    |> Domain.construct_guard (guard "g") [Some a] ~acquire_now:false
    |> Domain.acquire_lock (Some b) |> assert_excludes_a )
  ; ( "any lock may be held after a call that is not known"
    >:: fun _ ->
    let astate =
      Domain.initial |> Domain.acquire_lock (Some b) |> Domain.forget_lock_ids |> release [b]
      |> Domain.acquire_lock (Some c)
    in
    assert_ids LockIds.unknown astate ;
    assert_excludes_a astate )
  ; ( "a try-lock is counted where it may lock"
    >:: fun _ ->
    Domain.initial |> Domain.may_acquire_locks [None] |> Domain.acquire_lock (Some b)
    |> assert_excludes_a )
  ; ( "every held lock is counted"
    >:: fun _ ->
    let locks = LockDomain.initial |> LockDomain.acquire_lock |> LockDomain.acquire_lock in
    let normalized = LockIds.normalize locks (ids [b]) in
    assert_bool "complete" (not (LockIds.do_not_exclude tenv normalized (ids [a]))) ) ]


let bound_tests =
  let five =
    [a; b; c; lock (pointee "p"); lock (member [field "inner"; field ~class_name:inner_class "m"])]
  in
  [ ( "too many identities are unknown"
    >:: fun _ -> assert_bool "not unknown" (equal_ids LockIds.unknown (ids five)) )
  ; ( "joins are bounded"
    >:: fun _ ->
    let joined = LockIds.join (ids (List.take five 3)) (ids (List.drop five 2)) in
    assert_bool "not unknown" (equal_ids LockIds.unknown joined) )
  ; ( "the bound is monotone"
    >:: fun _ ->
    let small = ids (List.take five 3) in
    let large = ids (List.take five 4) in
    let e = List.last_exn five in
    assert_bool "not below" (LockIds.leq ~lhs:small ~rhs:large) ;
    assert_bool "not monotone"
      (LockIds.leq ~lhs:(LockIds.add (Some e) small) ~rhs:(LockIds.add (Some e) large)) )
  ; ( "joins keep the identities of both"
    >:: fun _ ->
    let joined = LockIds.join (ids [a]) (ids [c]) in
    assert_bool "excludes b" (LockIds.do_not_exclude tenv joined (ids [b])) ;
    assert_bool "does not exclude a" (not (LockIds.do_not_exclude tenv joined (ids [a]))) )
  ; ( "widening terminates"
    >:: fun _ ->
    let step ids = LockIds.add (Some a) ids |> LockIds.add None in
    let rec iterate n prev =
      let next = LockIds.widen ~prev ~next:(step prev) ~num_iters:n in
      if LockIds.leq ~lhs:next ~rhs:prev then n
      else if n > 3 * LockIds.max_count then assert_failure "no fixpoint"
      else iterate (n + 1) next
    in
    ignore (iterate 0 LockIds.empty) ) ]


let name_tests =
  let stable ?(assigned = []) exp =
    Domain.LockIdentity.is_stable
      ~is_assigned_formal:(List.mem assigned ~equal:Int.equal)
      tenv (lock exp)
  in
  [ ( "members, globals and formals not assigned are stable names"
    >:: fun _ ->
    assert_bool "member" (stable (member [field "a"])) ;
    assert_bool "nested member" (stable (member [field "inner"; field ~class_name:inner_class "m"])) ;
    assert_bool "global" (stable (global "g1")) ;
    assert_bool "formal" (stable formal_m) ;
    assert_bool "assigned formal" (not (stable ~assigned:[1] formal_m)) ;
    assert_bool "pointer member" (not (stable (pointee "p"))) ;
    assert_bool "union member"
      (not (stable (member [field "locks"; field ~class_name:union_class "m"]))) )
  ; ( "a lock named through an assigned formal is not known"
    >:: fun _ ->
    let through = Domain.LockIdentity.is_through_assigned_formal in
    assert_bool "assigned" (through ~is_assigned_formal:(Int.equal 1) (lock formal_m)) ;
    assert_bool "not assigned" (not (through ~is_assigned_formal:not_assigned (lock formal_m))) ;
    assert_bool "receiver" (not (through ~is_assigned_formal:(Int.equal 1) a)) )
  ; ( "locks that can never be told apart are not worth recording"
    >:: fun _ ->
    assert_bool "members" (LockIds.may_not_exclude tenv (ids [a; b])) ;
    assert_bool "formal" (LockIds.may_not_exclude tenv (ids [lock formal_m])) ;
    assert_bool "pointer member" (not (LockIds.may_not_exclude tenv (ids [a; lock (pointee "p")]))) ;
    assert_bool "wrapper" (not (LockIds.may_not_exclude tenv (ids [lock (member [field "w1"])]))) ;
    assert_bool "declared global"
      (not (LockIds.may_not_exclude tenv (ids [lock (global ~declared:true "g")]))) ) ]


let tests =
  "racerd_lock_identities_suite" >::: exclusion_tests @ state_tests @ bound_tests @ name_tests
