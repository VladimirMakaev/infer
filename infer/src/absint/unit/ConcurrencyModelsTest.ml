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


let template_of types =
  Typ.Template {mangled= None; args= List.map types ~f:(fun typ -> Typ.TType typ)}


let struct_of name = Typ.mk_struct (cpp_class name)

let instance_of class_name types =
  Typ.mk_struct (cpp_class class_name ~template:(template_of types))


let long_long = Typ.mk (Tint ILongLong)

let milli =
  Typ.mk_struct
    (cpp_class "std::ratio" ~template:(Template {mangled= None; args= [TInt 1L; TInt 1000L]}))


let duration rep = instance_of "std::chrono::duration" [rep; milli]

let steady_clock = struct_of "std::chrono::steady_clock"

let unique_lock_of mutex = instance_of "std::unique_lock" [struct_of mutex]

let cpp_method ?(template_args = Typ.NoTemplate) class_name method_name =
  Procname.ObjC_Cpp
    (Procname.ObjC_Cpp.make (cpp_class class_name) method_name (CPPMethod None) template_args [])


(* each argument is a string constant naming it, so that the output shows which one is the lock *)
let args names = List.map names ~f:(fun name -> HilExp.Constant (Const.Cstr name))

let pp_lock_effect fmt (lock_effect : ConcurrencyModels.lock_effect) =
  match lock_effect with
  | GuardWait lock ->
      F.fprintf fmt "GuardWait %a" HilExp.pp lock
  | GuardLockedIfTrue _ ->
      F.pp_print_string fmt "GuardLockedIfTrue"
  | NoEffect ->
      F.pp_print_string fmt "NoEffect"
  | _ ->
      F.pp_print_string fmt "another effect"


(* the wait model alone: a declined call goes on to the rest of [get_lock_effect], whose annotation
   fallback needs the procedure's attributes *)
let show_wait ?(what = "") pname arg_names =
  let result =
    match ConcurrencyModels.condition_variable_wait pname (args arg_names) with
    | Some lock_effect ->
        F.asprintf "%a" pp_lock_effect lock_effect
    | None ->
        "declined"
  in
  F.printf "%a/%d%s: %s@\n" Procname.pp pname (List.length arg_names) what result


let show_lock_effect pname arg_names =
  F.printf "%a/%d: %a@\n" Procname.pp pname (List.length arg_names) pp_lock_effect
    (ConcurrencyModels.get_lock_effect pname (args arg_names))


let cv = "std::condition_variable"

let any = "std::condition_variable_any"

let%expect_test "only the waits without a predicate or a stop_token are modelled" =
  let wait_for = cpp_method cv "wait_for" ~template_args:(template_of [long_long; milli]) in
  let wait_until =
    cpp_method cv "wait_until" ~template_args:(template_of [steady_clock; duration long_long])
  in
  show_wait (cpp_method cv "wait") ["this"; "lock"] ;
  show_wait (cpp_method cv "wait") ["this"; "lock"; "pred"] ;
  show_wait wait_for ["this"; "lock"; "duration"] ;
  show_wait wait_for ["this"; "lock"; "duration"; "pred"] ;
  show_wait wait_until ["this"; "lock"; "time_point"] ;
  show_wait wait_until ["this"; "lock"; "time_point"; "pred"] ;
  show_wait (cpp_method cv "notify_one") ["this"] ;
  show_wait (cpp_method cv "notify_all") ["this"] ;
  show_wait (cpp_method "mylib::condition_variable" "wait") ["this"; "lock"] ;
  [%expect
    {|
    std::condition_variable::wait/2: GuardWait "lock"
    std::condition_variable::wait/3: declined
    std::condition_variable::wait_for/3: GuardWait "lock"
    std::condition_variable::wait_for/4: declined
    std::condition_variable::wait_until/3: GuardWait "lock"
    std::condition_variable::wait_until/4: declined
    std::condition_variable::notify_one/1: declined
    std::condition_variable::notify_all/1: declined
    mylib::condition_variable::wait/2: declined |}]


let%expect_test "a timed wait is modelled only with the library's clocks and arithmetic ticks" =
  let wait_for rep = cpp_method cv "wait_for" ~template_args:(template_of [rep; milli]) in
  let wait_until clock rep =
    cpp_method cv "wait_until" ~template_args:(template_of [clock; duration rep])
  in
  let timed = ["this"; "lock"; "deadline"] in
  show_wait ~what:" long long" (wait_for long_long) timed ;
  show_wait ~what:" double" (wait_for (Typ.mk (Tfloat FDouble))) timed ;
  show_wait ~what:" mylib::Ticks" (wait_for (struct_of "mylib::Ticks")) timed ;
  show_wait ~what:" steady_clock" (wait_until steady_clock long_long) timed ;
  show_wait ~what:" system_clock"
    (wait_until (struct_of "std::chrono::system_clock") long_long)
    timed ;
  show_wait ~what:" high_resolution_clock"
    (wait_until (struct_of "std::chrono::high_resolution_clock") long_long)
    timed ;
  show_wait ~what:" mylib::Clock" (wait_until (struct_of "mylib::Clock") long_long) timed ;
  show_wait ~what:" steady_clock, mylib::Ticks"
    (wait_until steady_clock (struct_of "mylib::Ticks"))
    timed ;
  (* libstdc++'s overloads for its own clocks have the duration as their only template argument *)
  show_wait ~what:" duration only"
    (cpp_method cv "wait_until" ~template_args:(template_of [duration long_long]))
    timed ;
  show_wait ~what:" mylib::Ticks duration only"
    (cpp_method cv "wait_until" ~template_args:(template_of [duration (struct_of "mylib::Ticks")]))
    timed ;
  show_wait ~what:" without template arguments" (cpp_method cv "wait_until") timed ;
  [%expect
    {|
    std::condition_variable::wait_for/3 long long: GuardWait "lock"
    std::condition_variable::wait_for/3 double: GuardWait "lock"
    std::condition_variable::wait_for/3 mylib::Ticks: declined
    std::condition_variable::wait_until/3 steady_clock: GuardWait "lock"
    std::condition_variable::wait_until/3 system_clock: GuardWait "lock"
    std::condition_variable::wait_until/3 high_resolution_clock: GuardWait "lock"
    std::condition_variable::wait_until/3 mylib::Clock: declined
    std::condition_variable::wait_until/3 steady_clock, mylib::Ticks: declined
    std::condition_variable::wait_until/3 duration only: GuardWait "lock"
    std::condition_variable::wait_until/3 mylib::Ticks duration only: declined
    std::condition_variable::wait_until/3 without template arguments: declined |}]


(* a specialization's method name carries its template arguments, spelled out, or as a hash when
   they are long, as the clang frontend names them *)
let%expect_test "the method names of specializations" =
  show_wait
    (cpp_method cv "wait_for<int,_std::ratio<1,_1000>_>"
       ~template_args:(template_of [Typ.mk (Tint IInt); milli]) )
    ["this"; "lock"; "duration"] ;
  show_wait
    (cpp_method cv "wait_until<23e61805e6513ab6>"
       ~template_args:(template_of [steady_clock; duration long_long]) )
    ["this"; "lock"; "time_point"] ;
  show_wait
    (cpp_method cv "wait_until<70c6a43addd06280>"
       ~template_args:(template_of [struct_of "mylib::Clock"; duration long_long]) )
    ["this"; "lock"; "time_point"] ;
  show_wait (cpp_method cv "wait_for<d4756caa8a5550b7>") ["this"; "lock"; "duration"; "pred"] ;
  [%expect
    {|
    std::condition_variable::wait_for<int,_std::ratio<1,_1000>_>/3: GuardWait "lock"
    std::condition_variable::wait_until<23e61805e6513ab6>/3: GuardWait "lock"
    std::condition_variable::wait_until<70c6a43addd06280>/3: declined
    std::condition_variable::wait_for<d4756caa8a5550b7>/4: declined |}]


let%expect_test "condition_variable_any is modelled on the standard mutexes and guards over them" =
  let wait_on ?(mthd = "wait") ?(timing = []) ?(what = "") lock_typ arg_names =
    show_wait ~what
      (cpp_method any mthd ~template_args:(template_of (lock_typ :: timing)))
      arg_names
  in
  let lock = ["this"; "lock"] in
  wait_on ~what:" unique_lock<std::mutex>" (unique_lock_of "std::mutex") lock ;
  wait_on ~what:" shared_lock<std::shared_mutex>"
    (instance_of "std::shared_lock" [struct_of "std::shared_mutex"])
    lock ;
  wait_on ~what:" unique_lock<std::recursive_mutex>" (unique_lock_of "std::recursive_mutex") lock ;
  (* a guard's lock() and unlock() call those of its mutex, here program code *)
  wait_on ~what:" unique_lock<mylib::Mutex>" (unique_lock_of "mylib::Mutex") lock ;
  wait_on ~what:" shared_lock<mylib::SharedMutex>"
    (instance_of "std::shared_lock" [struct_of "mylib::SharedMutex"])
    lock ;
  wait_on ~what:" unique_lock without template arguments" (struct_of "std::unique_lock") lock ;
  wait_on ~what:" std::mutex" (struct_of "std::mutex") lock ;
  wait_on ~what:" std::recursive_mutex" (struct_of "std::recursive_mutex") lock ;
  wait_on ~what:" std::timed_mutex" (struct_of "std::timed_mutex") lock ;
  wait_on ~what:" std::shared_mutex" (struct_of "std::shared_mutex") lock ;
  (* a type that a lock model names may inherit the lock() or unlock() that the wait calls *)
  wait_on ~what:" android::Mutex" (struct_of "android::Mutex") lock ;
  wait_on ~what:" boost::mutex" (struct_of "boost::mutex") lock ;
  wait_on ~what:" folly::SharedMutex" (struct_of "folly::SharedMutex") lock ;
  (* program code *)
  wait_on ~what:" mylib::Lock" (struct_of "mylib::Lock") lock ;
  wait_on ~what:" apache::thrift::concurrency::ReadWriteMutex"
    (struct_of "apache::thrift::concurrency::ReadWriteMutex")
    lock ;
  wait_on ~what:" lock_guard<std::mutex>"
    (instance_of "std::lock_guard" [struct_of "std::mutex"])
    lock ;
  wait_on ~mthd:"wait_for" ~timing:[long_long; milli] (unique_lock_of "std::mutex")
    ["this"; "lock"; "duration"] ;
  wait_on ~mthd:"wait_until"
    ~timing:[steady_clock; duration long_long]
    (unique_lock_of "std::mutex") ["this"; "lock"; "time_point"] ;
  wait_on ~mthd:"wait_until" ~what:" mylib::Clock"
    ~timing:[struct_of "mylib::Clock"; duration long_long]
    (unique_lock_of "std::mutex") ["this"; "lock"; "time_point"] ;
  show_wait ~what:" without template arguments" (cpp_method any "wait") lock ;
  wait_on (unique_lock_of "std::mutex") ["this"; "lock"; "pred"] ;
  wait_on (unique_lock_of "std::mutex") ["this"; "lock"; "stop_token"; "pred"] ;
  wait_on ~mthd:"wait_for" ~timing:[long_long; milli] (unique_lock_of "std::mutex")
    ["this"; "lock"; "stop_token"; "duration"; "pred"] ;
  [%expect
    {|
    std::condition_variable_any::wait/2 unique_lock<std::mutex>: GuardWait "lock"
    std::condition_variable_any::wait/2 shared_lock<std::shared_mutex>: GuardWait "lock"
    std::condition_variable_any::wait/2 unique_lock<std::recursive_mutex>: GuardWait "lock"
    std::condition_variable_any::wait/2 unique_lock<mylib::Mutex>: declined
    std::condition_variable_any::wait/2 shared_lock<mylib::SharedMutex>: declined
    std::condition_variable_any::wait/2 unique_lock without template arguments: declined
    std::condition_variable_any::wait/2 std::mutex: GuardWait "lock"
    std::condition_variable_any::wait/2 std::recursive_mutex: GuardWait "lock"
    std::condition_variable_any::wait/2 std::timed_mutex: GuardWait "lock"
    std::condition_variable_any::wait/2 std::shared_mutex: GuardWait "lock"
    std::condition_variable_any::wait/2 android::Mutex: declined
    std::condition_variable_any::wait/2 boost::mutex: declined
    std::condition_variable_any::wait/2 folly::SharedMutex: declined
    std::condition_variable_any::wait/2 mylib::Lock: declined
    std::condition_variable_any::wait/2 apache::thrift::concurrency::ReadWriteMutex: declined
    std::condition_variable_any::wait/2 lock_guard<std::mutex>: declined
    std::condition_variable_any::wait_for/3: GuardWait "lock"
    std::condition_variable_any::wait_until/3: GuardWait "lock"
    std::condition_variable_any::wait_until/3 mylib::Clock: declined
    std::condition_variable_any::wait/2 without template arguments: declined
    std::condition_variable_any::wait/3: declined
    std::condition_variable_any::wait/4: declined
    std::condition_variable_any::wait_for/5: declined |}]


let%expect_test "get_lock_effect dispatches a modelled wait, and owns_lock keeps its model" =
  show_lock_effect (cpp_method cv "wait") ["this"; "lock"] ;
  show_lock_effect
    (cpp_method any "wait" ~template_args:(template_of [unique_lock_of "std::mutex"]))
    ["this"; "lock"] ;
  let template_args = template_of [struct_of "std::mutex"] in
  show_lock_effect (cpp_method "std::unique_lock" "owns_lock" ~template_args) ["this"] ;
  show_lock_effect (cpp_method "std::unique_lock" "try_lock" ~template_args) ["this"] ;
  [%expect
    {|
    std::condition_variable::wait/2: GuardWait "lock"
    std::condition_variable_any::wait/2: GuardWait "lock"
    std::unique_lock::owns_lock/1: GuardLockedIfTrue
    std::unique_lock::try_lock/1: GuardLockedIfTrue |}]
