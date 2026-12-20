(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val keeps_nothing : PulseSummary.t InterproceduralAnalysis.t -> Procname.t -> bool
(** Whether a call to [callee], which has no body, keeps no information about the arguments it
    receives once it returns, so that the closures among them, and what they capture by reference,
    do not outlive the call. Only a call to [std::visit] can qualify: it calls the visitor on the
    alternatives of its variants before it returns and keeps nothing itself, so it qualifies when
    the visitor and its base classes declare no conversion function and every call operator that
    they declare, any of which overload resolution may select, has the arity of the call and lets no
    information out. Each of them must return nothing, bind the alternatives without running code (a
    class passed by value must be trivially copyable), have no loop and never mention the
    alternatives it receives; then, checked on its own summary, which is never applied to the state
    of the caller, it must apply no other summary, have no dropped paths, unknown callees or
    unresolved dynamic dispatch, never throw and, on every path that returns, write only constants
    into memory and show nothing to unknown code. The type environment must list a call operator for
    every combination of alternatives. The check does not count against the time budget of the
    caller. *)
