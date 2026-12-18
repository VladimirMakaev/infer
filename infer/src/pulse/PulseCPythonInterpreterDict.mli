(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

(** CPython keeps a dictionary per interpreter ([PyInterpreterState_GetDict]). An extension module
    can store itself there at import time, failing the import otherwise, and look itself up from its
    other functions. The calls have no body, so each lookup returns a fresh value, and a helper that
    returns NULL when the key is missing looks to its callers as if it returned NULL
    unconditionally.

    After the ordinary unknown call, the CPython functions on the current interpreter and on its
    dictionary read and update ghost state. A dictionary that cannot be created, or a lookup that
    the program finds to yield nothing, of a key that a [PyInit_] function of the file stores as a
    literal, is a test of that state: a condition of the procedure doing it, and a condition on
    global state for its callers, which see an issue needing that outcome as latent, as when the
    state is a C global. Lookups of other keys are ordinary unknown calls. Lookups do not split:
    their results are tested lazily ([Attribute.ZeroImpliesNonZero]). Keys are the bytes up to the
    first NUL. Nothing makes a key known to be present or absent. A store or a deletion makes the
    key unknown, and other changes ([PyDict_Clear], keys that are not literals) make every key
    unknown. A change to a dictionary that may be the current one counts too, so changes made by a
    function with a body that is passed the dictionary reach its callers through its summary. Any
    other call, also through a pointer that cannot be resolved, makes every key unknown when the
    dictionary is reachable from its arguments. Creating an interpreter, attaching or swapping a
    thread state, and the start of a module's [PyInit_] function make the current interpreter
    unknown.

    Limitations: code that runs before the module is stored, with nothing in the code showing it,
    gets the same latent issue as when the state is a C global, and so does a lookup of a stored key
    that fails for lack of memory. Other interpreters are left to the ordinary unknown calls. *)

val refine_unknown_call :
     PathContext.t
  -> Location.t
  -> translation_unit:SourceFile.t
  -> pre:AbductiveDomain.t
  -> Procname.t option
  -> ValueOrigin.t FuncArg.t list
  -> Ident.t * Typ.t
  -> ExecutionDomain.t AccessResult.t list
  -> ExecutionDomain.t AccessResult.t list
(** [refine_unknown_call path location ~translation_unit ~pre callee func_args ret results] updates
    the [results] of the ordinary unknown call of [callee] made from [pre] *)

val forget_keys_after_call :
     PathContext.t
  -> Location.t
  -> pre:AbductiveDomain.t
  -> AbstractValue.t list
  -> AbductiveDomain.t
  -> AbductiveDomain.t
(** [forget_keys_after_call path location ~pre pointer_args] is applied to the state after an
    unknown call made from [pre], see above *)

val has_ghost_state : AbductiveDomain.t -> bool
(** whether the state holds any of the above, so it may hold results tested lazily *)

val initial :
  PathContext.t -> Location.t -> ProcAttributes.t -> AbductiveDomain.t -> AbductiveDomain.t
(** the initial state of a procedure, see above for [PyInit_] functions *)
