(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(** Module to manage the table of attributes. *)

open! IStd

val store :
     ?check_stored_definition:(ProcAttributes.t -> unit)
  -> proc_desc:Procdesc.t option
  -> ProcAttributes.t
  -> analysis:bool
  -> unit
(** Save .attr file for the procedure into the attributes database. [check_stored_definition]
    receives the attributes of the procedure already stored with a CFG under the same name. *)

val load : Procname.t -> ProcAttributes.t option
(** Load the attributes for the procedure from the attributes database. *)

val load_exn : Procname.t -> ProcAttributes.t
(** like [load], but raises an exception if no attributes are found. *)

val is_no_return : Procname.t -> bool

val load_formal_types : Procname.t -> Typ.t list
(** Returns all the formal types of a given procedure. *)

val clear_cache : unit -> unit
(** clear attribute cache *)

val load_declared_nullability : Procname.t -> DeclaredNullability.t list
(** the distinct declarations of the procedure that say something about nullability, over every
    translation unit; see {!DeclaredNullability} *)

val load_declared_nullability_of_unit : Procname.t -> SourceFile.t -> DeclaredNullability.t option
(** what the declaration of the procedure in one translation unit says about nullability, if
    anything *)

val store_declared_nullability : SourceFile.t -> unit
(** write what the declarations of the procedures of a translation unit stored by {!store} say about
    nullability, replacing what an earlier capture of it recorded *)

val set_lru_limit : lru_limit:int option -> unit
