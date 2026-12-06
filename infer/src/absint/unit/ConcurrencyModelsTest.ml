(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

let cpp_class ?(template = Typ.NoTemplate) qual_name =
  Typ.Name.Cpp.from_qual_name template ~is_union:false (QualifiedCppName.of_qual_string qual_name)


let instance_of guard mutex =
  Typ.mk_struct
    (cpp_class guard ~template:(Template {mangled= None; args= [TType (Typ.mk_struct mutex)]}))


let std_mutex = cpp_class "std::mutex"

let unique_lock = instance_of "std::unique_lock" std_mutex

let template_of lock_types =
  Typ.Template {mangled= None; args= List.map lock_types ~f:(fun typ -> Typ.TType typ)}


let cpp_method ?(template_args = Typ.NoTemplate) class_name method_name =
  Procname.ObjC_Cpp
    (Procname.ObjC_Cpp.make (cpp_class class_name) method_name (CPPMethod None) template_args [])


(* each argument is a string constant naming it, so the output shows which one is the lock *)
let args names = List.map names ~f:(fun name -> HilExp.Constant (Const.Cstr name))

let show pname arg_names =
  let lock_effect =
    match ConcurrencyModels.get_lock_effect pname (args arg_names) with
    | GuardWait lock ->
        F.asprintf "GuardWait %a" HilExp.pp lock
    | NoEffect ->
        "NoEffect"
    | GuardLockedIfTrue _ ->
        "GuardLockedIfTrue"
    | _ ->
        "another effect"
  in
  F.printf "%a/%d: %s@\n" Procname.pp pname (List.length arg_names) lock_effect


let%expect_test "the waits without a predicate or a stop_token release and re-acquire their lock" =
  let cv = "std::condition_variable" in
  show (cpp_method cv "wait") ["this"; "lock"] ;
  show (cpp_method cv "wait") ["this"; "lock"; "pred"] ;
  show (cpp_method cv "wait_for") ["this"; "lock"; "duration"] ;
  show (cpp_method cv "wait_for") ["this"; "lock"; "duration"; "pred"] ;
  show (cpp_method cv "wait_until") ["this"; "lock"; "time_point"] ;
  show (cpp_method cv "wait_until") ["this"; "lock"; "time_point"; "pred"] ;
  [%expect
    {|
    std::condition_variable::wait/2: GuardWait "lock"
    std::condition_variable::wait/3: NoEffect
    std::condition_variable::wait_for/3: GuardWait "lock"
    std::condition_variable::wait_for/4: NoEffect
    std::condition_variable::wait_until/3: GuardWait "lock"
    std::condition_variable::wait_until/4: NoEffect |}]


let%expect_test "condition_variable_any waits only on a lock we know" =
  let any = "std::condition_variable_any" in
  let wait_on ?(mthd = "wait") lock_typ =
    cpp_method any mthd ~template_args:(template_of [lock_typ])
  in
  show (wait_on unique_lock) ["this"; "lock"] ;
  show (wait_on (instance_of "std::shared_lock" (cpp_class "std::shared_mutex"))) ["this"; "lock"] ;
  show (wait_on (Typ.mk_struct std_mutex)) ["this"; "mutex"] ;
  show (wait_on ~mthd:"wait_for" unique_lock) ["this"; "lock"; "duration"] ;
  show (wait_on ~mthd:"wait_until" unique_lock) ["this"; "lock"; "time_point"] ;
  show (wait_on (Typ.mk_struct (cpp_class "mylib::Lock"))) ["this"; "lock"] ;
  show (wait_on (instance_of "std::unique_lock" (cpp_class "mylib::Mutex"))) ["this"; "lock"] ;
  show (cpp_method any "wait") ["this"; "lock"] ;
  show (wait_on unique_lock) ["this"; "lock"; "pred"] ;
  show (wait_on unique_lock) ["this"; "lock"; "stop_token"; "pred"] ;
  show (wait_on ~mthd:"wait_for" unique_lock) ["this"; "lock"; "stop_token"; "duration"; "pred"] ;
  [%expect
    {|
    std::condition_variable_any::wait/2: GuardWait "lock"
    std::condition_variable_any::wait/2: GuardWait "lock"
    std::condition_variable_any::wait/2: GuardWait "mutex"
    std::condition_variable_any::wait_for/3: GuardWait "lock"
    std::condition_variable_any::wait_until/3: GuardWait "lock"
    std::condition_variable_any::wait/2: NoEffect
    std::condition_variable_any::wait/2: NoEffect
    std::condition_variable_any::wait/2: NoEffect
    std::condition_variable_any::wait/3: NoEffect
    std::condition_variable_any::wait/4: NoEffect
    std::condition_variable_any::wait_for/5: NoEffect |}]


let%expect_test "the ownership queries of a guard keep their model" =
  let guard = "std::unique_lock" in
  show (cpp_method guard "owns_lock" ~template_args:(template_of [Typ.mk_struct std_mutex])) ["this"] ;
  show (cpp_method guard "try_lock" ~template_args:(template_of [Typ.mk_struct std_mutex])) ["this"] ;
  [%expect
    {|
    std::unique_lock::owns_lock/1: GuardLockedIfTrue
    std::unique_lock::try_lock/1: GuardLockedIfTrue |}]
