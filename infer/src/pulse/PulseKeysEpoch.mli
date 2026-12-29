(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

(** The epoch of the keys of a standard associative container is a ghost field of its backing array
    (see [PulseModelsStdContainers]): two lookups of the same key are related only within one epoch.
    This module renews epochs wherever the keys may have changed outside the models of the container
    itself: at calls, at the join points of the changes, and in the containers that may alias a
    changed one. *)

val note_keys_changed : ?hidden:bool -> unit -> unit
(** the call being executed may change the keys of a container that the callers of the procedure can
    see, and, when [hidden], of a container that a global reaches, which a caller may know under
    another name *)

val collect_keys_changed : (unit -> 'a) -> 'a * bool * bool
(** run a call and tell whether it noted a change of keys, and a hidden one, without changing what
    the enclosing call noted *)

val in_cpp : unit -> bool
(** whether the procedure comes from a C++ translation unit: the keys of containers are tracked only
    there *)

val note_change_of : AbductiveDomain.t -> AbstractValue.t -> unit
(** a model changes the keys of the container at this address: the callers see it unless it is a
    variable of the procedure, and it is hidden from them when a global reaches the container or no
    formal does *)

val note_callee_change :
  Tenv.t -> AbductiveDomain.t -> actuals:((AbstractValue.t * ValueHistory.t) * Typ.t) list -> unit
(** a callee changes the keys of containers that its [actuals] reach *)

val note_epochs_seen : unit -> unit
(** a state of the procedure may hold the epoch of the keys of a container: a model read or wrote
    one, or a callee summary held one *)

val has_seen_epochs : unit -> bool
(** whether [note_epochs_seen] was called in the analysis of the current procedure: until then there
    is nothing to renew *)

val is_local_storage : AbductiveDomain.t -> AbstractValue.t -> bool
(** the address of a variable of the procedure that is not a global: no caller sees its contents *)

val opaque_call :
     Tenv.t
  -> PathContext.t
  -> Location.t
  -> ValueHistory.t
  -> ((AbstractValue.t * ValueHistory.t) * Typ.t) list
  -> AbductiveDomain.t
  -> AbductiveDomain.t * AbstractValue.Set.t * bool
(** A call to opaque code, or a virtual call that may run an override the analysis does not see,
    given [actuals]: renews the epochs it may change, and returns the addresses it may keep
    (computed before any havoc of the call, to mark after it with [mark_escaped]) and whether the
    change is hidden from the callers. *)

val mark_escaped : AbstractValue.Set.t -> AbductiveDomain.t -> AbductiveDomain.t
(** mark the addresses that opaque code may have kept: a later opaque call can change the containers
    they reach without being given them *)

val renew_aliases :
     PathContext.t
  -> Location.t
  -> ValueHistory.t
  -> changed:AbstractValue.t list
  -> AbductiveDomain.t
  -> AbductiveDomain.t
(** renew the epochs of the containers that the path condition does not prove distinct from one of
    the [changed] containers *)

val renew_reachable :
     PathContext.t
  -> Location.t
  -> ValueHistory.t
  -> roots:AbstractValue.t list
  -> AbductiveDomain.t
  -> AbductiveDomain.t
(** renew the epochs reachable from [roots], from the globals or from the addresses given to opaque
    code before, through const references too, and those of the containers that may alias the
    containers reached: what a callee that may change keys can reach *)

val renew_non_local :
  PathContext.t -> Location.t -> ValueHistory.t -> AbductiveDomain.t -> AbductiveDomain.t
(** renew the epochs of every container that is not a variable of the procedure: what a callee that
    changes the keys of a container that a global reaches may have changed *)

val renew_at_join_point :
     PulseSummary.t InterproceduralAnalysis.t
  -> PathContext.t
  -> Procdesc.t
  -> Procdesc.Node.t
  -> Sil.instr
  -> AbductiveDomain.t
  -> AbductiveDomain.t
(** at the first instruction of a node where changes of keys made on some paths meet paths without
    them, renew the epochs of the containers changed *)
