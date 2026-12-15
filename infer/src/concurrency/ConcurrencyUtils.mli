(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd

val get_java_class_initializer_summary_of : 'payload InterproceduralAnalysis.t -> 'payload option

val get_java_constructor_summaries_of : 'payload InterproceduralAnalysis.t -> 'payload list

val this_capturing_closures : Procdesc.t -> (Pvar.t * Typ.t) Pvar.Map.t
(** the locals of the procedure that hold a C++ lambda closure literal capturing [this] by
    reference, each mapped to the [this] it captures (the variable and its formal type); only the
    locals whose one store is that literal and that are otherwise only the receiver of calls to
    their lambda, so that the closure called is always the one the literal built *)

val substitute_lambda_receiver :
  (Pvar.t * Typ.t) Pvar.Map.t Lazy.t -> Procname.t -> HilExp.t list -> HilExp.t list option
(** The frontend makes a lambda's [this] capture the same variable as the formal 0 of its call
    operator, the closure, so whatever the lambda does through [this] is keyed on that formal. When
    the callee is a C++ lambda that is not a coroutine and its receiver is the address of a closure
    literal of the caller that captures [this] by reference, [Some] the actuals with that receiver
    replaced by the captured [this], so that the lambda's accesses and locks land on the caller's
    object instead of a local. The body of such a call runs to completion before it returns. *)
