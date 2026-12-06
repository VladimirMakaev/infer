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


let instance_of class_name types =
  Typ.mk_struct (cpp_class class_name ~template:(template_of types))


let std_mutex = cpp_class "std::mutex"

let unique_lock = instance_of "std::unique_lock" [Typ.mk_struct std_mutex]

let program_type name = Typ.mk_struct (cpp_class name)

let long_long = Typ.mk (Tint ILongLong)

let milli =
  Typ.mk_struct
    (cpp_class "std::ratio" ~template:(Template {mangled= None; args= [TInt 1L; TInt 1000L]}))


let duration rep = instance_of "std::chrono::duration" [rep; milli]

let steady_clock = program_type "std::chrono::steady_clock"

let cpp_method ?(template_args = Typ.NoTemplate) class_name method_name =
  Procname.ObjC_Cpp
    (Procname.ObjC_Cpp.make (cpp_class class_name) method_name (CPPMethod None) template_args [])


(* each argument is a string constant naming it, so the output shows which one is the lock *)
let args names = List.map names ~f:(fun name -> HilExp.Constant (Const.Cstr name))

let pp_lock_effect fmt (lock_effect : ConcurrencyModels.lock_effect) =
  match lock_effect with
  | GuardWait lock ->
      F.fprintf fmt "GuardWait %a" HilExp.pp lock
  | NoEffect ->
      F.pp_print_string fmt "NoEffect"
  | GuardLockedIfTrue _ ->
      F.pp_print_string fmt "GuardLockedIfTrue"
  | _ ->
      F.pp_print_string fmt "another effect"


(* the wait model alone: [declined] leaves the call to the rest of [get_lock_effect], which needs
   the procedure's attributes for its annotation fallback *)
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


let%expect_test "the waits without a predicate or a stop_token release and re-acquire their lock" =
  let cv = "std::condition_variable" in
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
  [%expect
    {|
    std::condition_variable::wait/2: GuardWait "lock"
    std::condition_variable::wait/3: declined
    std::condition_variable::wait_for/3: GuardWait "lock"
    std::condition_variable::wait_for/4: declined
    std::condition_variable::wait_until/3: GuardWait "lock"
    std::condition_variable::wait_until/4: declined
    std::condition_variable::notify_one/1: declined
    std::condition_variable::notify_all/1: declined |}]


let%expect_test "a timed wait is modelled only when its clock and representation are the library's"
    =
  let cv = "std::condition_variable" in
  let wait_for rep = cpp_method cv "wait_for" ~template_args:(template_of [rep; milli]) in
  let wait_until clock rep =
    cpp_method cv "wait_until" ~template_args:(template_of [clock; duration rep])
  in
  let timed = ["this"; "lock"; "deadline"] in
  show_wait ~what:" long long" (wait_for long_long) timed ;
  show_wait ~what:" double" (wait_for (Typ.mk (Tfloat FDouble))) timed ;
  show_wait ~what:" mylib::Ticks" (wait_for (program_type "mylib::Ticks")) timed ;
  show_wait ~what:" steady_clock" (wait_until steady_clock long_long) timed ;
  show_wait ~what:" system_clock"
    (wait_until (program_type "std::chrono::system_clock") long_long)
    timed ;
  show_wait ~what:" high_resolution_clock"
    (wait_until (program_type "std::chrono::high_resolution_clock") long_long)
    timed ;
  show_wait ~what:" mylib::Clock" (wait_until (program_type "mylib::Clock") long_long) timed ;
  show_wait ~what:" steady_clock, mylib::Ticks"
    (wait_until steady_clock (program_type "mylib::Ticks"))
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
    std::condition_variable::wait_until/3 without template arguments: declined |}]


(* a specialization's method name carries its template arguments, spelled out or as a hash when
   long, as the clang frontend names them *)
let%expect_test "the method names of specializations" =
  let cv = "std::condition_variable" in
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
       ~template_args:(template_of [program_type "mylib::Clock"; duration long_long]) )
    ["this"; "lock"; "time_point"] ;
  show_wait (cpp_method cv "wait_for<d4756caa8a5550b7>") ["this"; "lock"; "duration"; "pred"] ;
  [%expect
    {|
    std::condition_variable::wait_for<int,_std::ratio<1,_1000>_>/3: GuardWait "lock"
    std::condition_variable::wait_until<23e61805e6513ab6>/3: GuardWait "lock"
    std::condition_variable::wait_until<70c6a43addd06280>/3: declined
    std::condition_variable::wait_for<d4756caa8a5550b7>/4: declined |}]


let%expect_test "condition_variable_any waits only on a standard lock" =
  let any = "std::condition_variable_any" in
  let wait_on ?(mthd = "wait") ?(timing = []) lock_typ =
    cpp_method any mthd ~template_args:(template_of (lock_typ :: timing))
  in
  show_wait (wait_on unique_lock) ["this"; "lock"] ;
  show_wait
    (wait_on (instance_of "std::shared_lock" [program_type "std::shared_mutex"]))
    ["this"; "lock"] ;
  show_wait (wait_on (Typ.mk_struct std_mutex)) ["this"; "mutex"] ;
  show_wait
    (wait_on ~mthd:"wait_for" ~timing:[long_long; milli] unique_lock)
    ["this"; "lock"; "duration"] ;
  show_wait
    (wait_on ~mthd:"wait_until" ~timing:[steady_clock; duration long_long] unique_lock)
    ["this"; "lock"; "time_point"] ;
  show_wait ~what:" mylib::Clock"
    (wait_on ~mthd:"wait_until"
       ~timing:[program_type "mylib::Clock"; duration long_long]
       unique_lock )
    ["this"; "lock"; "time_point"] ;
  show_wait ~what:" std::recursive_mutex"
    (wait_on (program_type "std::recursive_mutex"))
    ["this"; "mutex"] ;
  let timed_mutex = program_type "std::timed_mutex" in
  show_wait ~what:" std::timed_mutex" (wait_on timed_mutex) ["this"; "mutex"] ;
  show_wait (wait_on (program_type "mylib::Lock")) ["this"; "lock"] ;
  let program_mutex = program_type "mylib::Mutex" in
  show_wait (wait_on (instance_of "std::unique_lock" [program_mutex])) ["this"; "lock"] ;
  (* a lock model describes the methods it names, not the [lock()] and [unlock()] the wait calls *)
  show_wait ~what:" boost::mutex" (wait_on (program_type "boost::mutex")) ["this"; "lock"] ;
  show_wait ~what:" folly::SharedMutex"
    (wait_on (program_type "folly::SharedMutex"))
    ["this"; "lock"] ;
  show_wait ~what:" unique_lock<boost::mutex>"
    (wait_on (instance_of "std::unique_lock" [program_type "boost::mutex"]))
    ["this"; "lock"] ;
  show_wait (cpp_method any "wait") ["this"; "lock"] ;
  show_wait (wait_on unique_lock) ["this"; "lock"; "pred"] ;
  show_wait (wait_on unique_lock) ["this"; "lock"; "stop_token"; "pred"] ;
  show_wait
    (wait_on ~mthd:"wait_for" ~timing:[long_long; milli] unique_lock)
    ["this"; "lock"; "stop_token"; "duration"; "pred"] ;
  [%expect
    {|
    std::condition_variable_any::wait/2: GuardWait "lock"
    std::condition_variable_any::wait/2: GuardWait "lock"
    std::condition_variable_any::wait/2: GuardWait "mutex"
    std::condition_variable_any::wait_for/3: GuardWait "lock"
    std::condition_variable_any::wait_until/3: GuardWait "lock"
    std::condition_variable_any::wait_until/3 mylib::Clock: declined
    std::condition_variable_any::wait/2 std::recursive_mutex: GuardWait "mutex"
    std::condition_variable_any::wait/2 std::timed_mutex: GuardWait "mutex"
    std::condition_variable_any::wait/2: declined
    std::condition_variable_any::wait/2: declined
    std::condition_variable_any::wait/2 boost::mutex: declined
    std::condition_variable_any::wait/2 folly::SharedMutex: declined
    std::condition_variable_any::wait/2 unique_lock<boost::mutex>: declined
    std::condition_variable_any::wait/2: declined
    std::condition_variable_any::wait/3: declined
    std::condition_variable_any::wait/4: declined
    std::condition_variable_any::wait_for/5: declined |}]


let%expect_test "the ownership queries of a guard keep their model" =
  let guard = "std::unique_lock" in
  let template_args = template_of [Typ.mk_struct std_mutex] in
  show_lock_effect (cpp_method guard "owns_lock" ~template_args) ["this"] ;
  show_lock_effect (cpp_method guard "try_lock" ~template_args) ["this"] ;
  [%expect
    {|
    std::unique_lock::owns_lock/1: GuardLockedIfTrue
    std::unique_lock::try_lock/1: GuardLockedIfTrue |}]
