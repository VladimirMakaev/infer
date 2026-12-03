(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2
module Guard = Concurrency.RacerDGuardDomain
module Domain = Concurrency.RacerDDomain
module AE = HilExp.AccessExpression

let guard_type = Typ.mk_struct (Typ.Name.C.from_string "guard")

let guard name = AE.base (AccessPathTestUtils.make_base ~typ:guard_type name)

let formal_environment names =
  let pname = Procname.from_string_c_fun "guard_helper" in
  let attrs =
    { (ProcAttributes.default (SourceFile.invalid __FILE__) pname) with
      formals=
        List.map names ~f:(fun name -> (Mangled.from_string name, guard_type, Annot.Item.empty)) }
  in
  let formals = FormalMap.make attrs in
  let bases =
    List.mapi names ~f:(fun index _ ->
        AE.base (Option.value_exn (FormalMap.get_formal_base index formals)) )
  in
  (attrs, formals, bases)


let count expected state = assert_equal ~printer:Int.to_string expected (Guard.held_count state)

let compose formals effects actuals =
  Guard.compose ~callee_formals:formals
    ~actuals:(List.map actuals ~f:(fun guard -> HilExp.AccessExpression guard))
    ~effects


let integrate attrs summary actuals astate =
  let _, caller_formals, _ = formal_environment [] in
  Domain.integrate_summary caller_formals ~callee_proc_attrs:attrs ~callee_guard_evidence:false
    ~callee_critical_helper:false summary (guard "result") attrs.ProcAttributes.proc_name
    (List.map actuals ~f:(fun guard -> HilExp.AccessExpression guard))
    Location.dummy astate


let marshalled_size value = String.length (Marshal.to_string value [])

let tests =
  let first = guard "first" and second = guard "second" in
  let held = Guard.set first ~counted:true Guard.initial in
  "guard_ownership_tests"
  >::: [ ( "repeated query is idempotent"
         >:: fun _ ->
         count 1 (Guard.set first ~counted:true held) ;
         assert_equal (marshalled_size held) (marshalled_size (Guard.set first ~counted:true held))
         )
       ; ( "two guards clear independently"
         >:: fun _ ->
         let state = Guard.set second ~counted:true held in
         count 2 state ;
         count 1 (Guard.set second ~counted:false state) ;
         count 0 (Guard.set second ~counted:false state |> Guard.set first ~counted:false) )
       ; ( "move transfers ownership without acquisition"
         >:: fun _ ->
         let state = Guard.move ~guard:second ~from:first held in
         count 1 state ;
         count 1 (Guard.set first ~counted:false state) ;
         count 0 (Guard.set second ~counted:false state) )
       ; ( "formal query substitutes onto an already counted actual"
         >:: fun _ ->
         let _, formals, bases = formal_environment ["formal"] in
         let formal = List.hd_exn bases in
         let effects = Guard.set formal ~counted:true Guard.initial |> Guard.export formals in
         count 1 (compose formals effects [first] held) ;
         count 1 (compose formals effects [first] Guard.initial) ;
         count 1 (compose formals effects [first] (Guard.set first ~counted:false Guard.initial)) )
       ; ( "formal move substitutes simultaneously"
         >:: fun _ ->
         let _, formals, bases = formal_environment ["from"; "target"] in
         let from = List.nth_exn bases 0 and target = List.nth_exn bases 1 in
         let effects = Guard.move ~guard:target ~from Guard.initial |> Guard.export formals in
         let result = compose formals effects [first; second] held in
         count 1 result ;
         count 1 (Guard.set first ~counted:false result) ;
         count 0 (Guard.set second ~counted:false result) )
       ; ( "callee clear preserves an unrelated caller guard"
         >:: fun _ ->
         let _, formals, bases = formal_environment ["formal"] in
         let effects = Guard.set (List.hd_exn bases) ~counted:false Guard.initial in
         let caller = Guard.set second ~counted:true held in
         count 1 (compose formals effects [first] caller) )
       ; ( "local guard lifetime leaves no exported effect"
         >:: fun _ ->
         let _, formals, _ = formal_environment [] in
         let effects = Guard.set first ~counted:false held |> Guard.export formals in
         assert_bool "local guard is not a summary acquisition" (Guard.is_empty effects) ;
         count 1 (compose formals effects [] (Guard.set second ~counted:true Guard.initial)) )
       ; ( "adopt transfers a raw count into guard ownership"
         >:: fun _ ->
         let state = Domain.acquire_lock Domain.initial |> Domain.guard_adopt first in
         assert_bool "raw acquisition consumed" (not (Domain.LockDomain.is_locked state.locks)) ;
         count 1 state.guards ;
         let state = Domain.guard_clear first state in
         count 0 state.guards ;
         assert_bool "guard destructor is not a raw release"
           (not (Domain.LockDomain.has_released state.locks)) )
       ; ( "raw mutex and guard effects are separate at integration"
         >:: fun _ ->
         let attrs, _, bases = formal_environment ["formal"] in
         let effects = Guard.set (List.hd_exn bases) ~counted:false Guard.initial in
         let summary = {Domain.empty_summary with guards= effects} in
         let caller = Domain.acquire_lock Domain.initial |> Domain.guard_set first ~counted:true in
         let result = integrate attrs summary [first] caller in
         assert_bool "unrelated raw lock remains held" (Domain.LockDomain.is_locked result.locks) ;
         count 0 result.guards )
       ; ( "adopt in a helper consumes the caller raw ownership"
         >:: fun _ ->
         let attrs, formals, bases = formal_environment ["formal"] in
         let callee = Domain.guard_adopt (List.hd_exn bases) Domain.initial in
         let summary =
           { Domain.empty_summary with
             locks= callee.locks
           ; guards= Guard.export formals callee.guards }
         in
         let result = integrate attrs summary [first] (Domain.acquire_lock Domain.initial) in
         assert_bool "no caller raw residue" (not (Domain.LockDomain.is_locked result.locks)) ;
         count 1 result.guards ;
         count 0 (Domain.guard_clear first result).guards )
       ; ( "returned query keeps actual guard identity"
         >:: fun _ ->
         let attrs, _, bases = formal_environment ["formal"] in
         let summary =
           { Domain.empty_summary with
             return_attribute= Domain.Attribute.GuardQuery (List.hd_exn bases) }
         in
         let result = integrate attrs summary [first] Domain.initial in
         match Domain.AttributeMapDomain.get (guard "result") result.attribute_map with
         | GuardQuery actual ->
             assert_bool "formal is replaced" (AE.equal first actual)
         | _ ->
             assert_failure "query attribute was lost" )
       ; ( "clear invalidates a saved observer result"
         >:: fun _ ->
         let result = guard "result" in
         let state = Domain.guard_query result first Domain.initial |> Domain.guard_clear first in
         match Domain.AttributeMapDomain.get result state.attribute_map with
         | Nothing ->
             ()
         | _ ->
             assert_failure "stale query could restore released ownership" )
       ; ( "callee access after a formal clear is not protected by the caller guard"
         >:: fun _ ->
         let attrs, formals, bases = formal_environment ["receiver"; "guard"] in
         let receiver = List.nth_exn bases 0 and formal_guard = List.nth_exn bases 1 in
         let effects =
           Guard.set formal_guard ~counted:false Guard.initial |> Guard.export formals
         in
         let snapshot =
           Domain.AccessSnapshot.make
             { access=
                 Domain.Access.Read
                   {exp= AE.field_offset receiver (AccessPathTestUtils.make_fieldname "value")}
             ; lock= Domain.LockDomain.initial
             ; guard_context= Some {locks= Domain.LockDomain.initial; guards= effects}
             ; thread= Domain.ThreadsDomain.AnyThread
             ; ownership_precondition= Domain.empty_summary.return_ownership }
             Location.dummy
         in
         let summary =
           { Domain.empty_summary with
             accesses= Domain.AccessDomain.singleton snapshot
           ; guards= effects }
         in
         let _, caller_formals, actuals = formal_environment ["actual_receiver"; "actual_guard"] in
         let actual_guard = List.nth_exn actuals 1 in
         let result =
           Domain.integrate_summary caller_formals ~callee_proc_attrs:attrs
             ~callee_guard_evidence:false ~callee_critical_helper:false summary (guard "result")
             attrs.proc_name
             (List.map actuals ~f:(fun actual -> HilExp.AccessExpression actual))
             Location.dummy
             (Domain.guard_set actual_guard ~counted:true Domain.initial)
         in
         assert_equal 1 (Domain.AccessDomain.cardinal result.accesses) ;
         Domain.AccessDomain.iter
           (fun (snapshot : Domain.AccessSnapshot.t) ->
             assert_bool "caller guard was cleared before the access"
               (not (Domain.LockDomain.is_locked snapshot.elem.lock)) )
           result.accesses )
       ; ( "summary serialization footprint"
         >:: fun _ ->
         let old_layout (s : Domain.summary) =
           ( s.threads
           , s.locks
           , s.never_returns
           , s.accesses
           , s.return_ownership
           , s.return_attribute
           , s.return_alias
           , s.attributes
           , s.touches_locks
           , s.uses_locks )
         in
         let _, formals, bases = formal_environment ["formal"] in
         let summary =
           { Domain.empty_summary with
             guards=
               Guard.set (List.hd_exn bases) ~counted:true Guard.initial |> Guard.export formals }
         in
         Printf.printf "guard-summary-bytes empty-old=%d empty-new=%d formal-query-new=%d\n%!"
           (marshalled_size (old_layout Domain.empty_summary))
           (marshalled_size Domain.empty_summary)
           (marshalled_size summary) ) ]
