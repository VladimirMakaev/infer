(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val same_serial_executor : Tenv.t -> Procname.t -> Procname.t -> bool
(** [same_serial_executor tenv p q] holds when, judging from every caller in the captured program,
    all executions of the Java procedures [p] and [q] happen inside tasks of one and the same
    single-thread executor. Such code never runs concurrently with itself, so two lock orders found
    only there cannot deadlock.

    Recognised: a static final field that every path of its class initializer sets to the result of
    [Executors.newSingleThreadExecutor] or [Executors.newSingleThreadScheduledExecutor]; a lambda
    given as the task of a JDK [execute], [submit] or [schedule] call on it, directly or through
    procedures that pass it on and lambdas that capture it and run it with [Runnable.run()] or
    [Callable.call()].

    Deliberately not recognised, so [false]: executors in instance fields or reached through
    parameters, a lambda that escapes into the heap or to unknown code, tasks of any other kind,
    entry points and methods the JVM, a framework or code outside the capture may call (by dynamic
    dispatch through a method without a body in the capture included), and searches past their
    bounds. *)
