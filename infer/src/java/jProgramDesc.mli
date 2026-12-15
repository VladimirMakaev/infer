(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open Javalib_pack

module Classmap : Stdlib.Hashtbl.S with type key = JBasics.class_name

type classmap = JCode.jcode Javalib.interface_or_class Classmap.t

type t

val get_classmap : t -> classmap

val get_matching_class_names : t -> string -> JBasics.class_name list

val set_java_location : t -> JBasics.class_name -> Location.t -> unit

val get_java_location : t -> JBasics.class_name -> Location.t option

val load : JClasspath.t -> t
(** load a java program *)

val lookup_node : JBasics.class_name -> t -> JCode.jcode Javalib.interface_or_class option
(** retrieve a Java node from the classname *)

val is_platform_class : t -> JBasics.class_name -> bool
(** whether the class, once loaded, was found in a platform entry of the classpath *)

val take_added_classes : t -> JBasics.class_name list
(** the classes added to the class map since the last call *)

type calls = unit JBasics.MethodMap.t JBasics.ClassMap.t

val record_calls : t -> calls ref -> f:(unit -> unit) -> unit
(** add to [calls] the methods of platform classes that the code translated during [f] calls, by the
    class that implements them *)

val add_call : t -> JBasics.class_name -> JBasics.method_signature -> unit
(** record a call while [record_calls] runs *)

val add_missing_callee : t -> Procname.t -> JBasics.class_name -> JBasics.method_signature -> unit
(** add the class name of method signature to the list of callees *)

val set_callee_translated : t -> Procname.t -> unit
(** set that the CFG for the procedure has been created *)

val iter_missing_callees :
  t -> f:(Procname.t -> JBasics.class_name -> JBasics.method_signature -> unit) -> unit
