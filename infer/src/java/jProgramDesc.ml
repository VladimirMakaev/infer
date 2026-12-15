(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open Javalib_pack
module L = Logging

(* the class and the origin of the run of the classpath it is found in, which is the first one that
   has it, as in a single channel *)
let javalib_get_class channels cn =
  let get_class = Utils.suppress_stderr2 Javalib.get_class in
  let rec find = function
    | [] ->
        None
    | (origin, channel) :: channels -> (
      try Some (origin, get_class channel cn) with
      | JBasics.No_class_found _ ->
          find channels
      | (JBasics.Class_structure_error _ | Invalid_argument _ | Failure _) as exn ->
          L.internal_error "ERROR: %s@." (Exn.to_string exn) ;
          None )
  in
  find channels


type callee_status = Translated | Missing of JBasics.class_name * JBasics.method_signature

module Classmap = Stdlib.Hashtbl.Make (struct
  type t = JBasics.class_name

  let equal = JBasics.cn_equal

  let hash = JBasics.cn_hash
end)

type classmap = JCode.jcode Javalib.interface_or_class Classmap.t

module Sourcemap = Stdlib.Hashtbl.Make (String)

type sourcemap = JBasics.class_name list Sourcemap.t

(** We store for each classname the location of its declaration. This map is filled during
    JFrontend.compute_source_icfg and then it is used in JTransType.get_class_struct_typ before we
    lose access to program. At the end, the information seats in each Struct.t (stored in Tenv.t) *)
type java_location_map = Location.t JBasics.ClassMap.t

type calls = unit JBasics.MethodMap.t JBasics.ClassMap.t

type t =
  { classpath_channels: (JClasspath.origin * Javalib.class_path) list
  ; classmap: classmap
  ; platform_classes: unit Classmap.t  (** the classes of [classmap] found in platform entries *)
  ; sourcemap: sourcemap
  ; mutable java_location_map: java_location_map
  ; callees: callee_status Procname.Hash.t
  ; mutable added_classes: JBasics.class_name list  (** added to [classmap] since last taken *)
  ; mutable call_recorder: calls ref option }

let get_classmap program = program.classmap

let is_platform_class program cn = Classmap.mem program.platform_classes cn

let add_class program origin cn jclass =
  Classmap.add program.classmap cn jclass ;
  program.added_classes <- cn :: program.added_classes ;
  match (origin : JClasspath.origin) with
  | Platform ->
      Classmap.replace program.platform_classes cn ()
  | Library ->
      ()


let take_added_classes program =
  let added = program.added_classes in
  program.added_classes <- [] ;
  added


let record_calls program calls ~f =
  program.call_recorder <- Some calls ;
  Exn.protect ~f ~finally:(fun () -> program.call_recorder <- None)


let add_call program cn ms =
  Option.iter program.call_recorder ~f:(fun calls ->
      if is_platform_class program cn then
        let methods =
          try JBasics.ClassMap.find cn !calls with Stdlib.Not_found -> JBasics.MethodMap.empty
        in
        calls := JBasics.ClassMap.add cn (JBasics.MethodMap.add ms () methods) !calls )


let get_matching_class_names program source_file =
  try Sourcemap.find program.sourcemap source_file with Stdlib.Not_found -> []


let set_java_location program cn loc =
  program.java_location_map <- JBasics.ClassMap.add cn loc program.java_location_map


let get_java_location program cn =
  try Some (JBasics.ClassMap.find cn program.java_location_map) with Stdlib.Not_found -> None


let set_callee_translated program pname = Procname.Hash.replace program.callees pname Translated

let add_missing_callee program pname cn ms =
  if not (Procname.Hash.mem program.callees pname) then
    Procname.Hash.add program.callees pname (Missing (cn, ms))


let iter_missing_callees program ~f =
  let select proc_name = function Translated -> () | Missing (cn, ms) -> f proc_name cn ms in
  Procname.Hash.iter select program.callees


let lookup_node cn program =
  try Some (Classmap.find program.classmap cn)
  with Stdlib.Not_found -> (
    match javalib_get_class program.classpath_channels cn with
    | Some (origin, jclass) ->
        add_class program origin cn jclass ;
        Some jclass
    | None ->
        None )


let create_sourcemap classes program =
  let add_source cn jclass =
    match Javalib.get_sourcefile jclass with
    | None ->
        ()
    | Some source_file ->
        let class_names =
          try Sourcemap.find program.sourcemap source_file with Stdlib.Not_found -> []
        in
        Sourcemap.replace program.sourcemap source_file (cn :: class_names)
  in
  let load cn =
    (* [prefix] must be a fresh class name *)
    let prefix = JBasics.cn_name cn ^ Config.java_lambda_marker_infix_generated_by_javalib in
    match javalib_get_class program.classpath_channels cn with
    | None ->
        ()
    | Some (origin, jclass) -> (
      (* we rewrite each class to replace invokedynamic (closure construction)
         with equivalent old-style Java code that implements a suitable Java interface *)
      match Javalib.remove_invokedynamics jclass ~prefix with
      | _, new_classes when JBasics.ClassMap.is_empty new_classes ->
          (* no need to add the unmodified classes to the cache at this level since most of
             them will not be needed for the translation *)
          add_source cn jclass
      | rewritten_jclass, new_classes ->
          add_source cn rewritten_jclass ;
          JBasics.ClassMap.iter add_source new_classes ;
          (* the rewrite will generate new classes and we add them to the program *)
          add_class program origin cn rewritten_jclass ;
          JBasics.ClassMap.iter (add_class program origin) new_classes )
  in
  JBasics.ClassSet.iter load classes


let load JClasspath.{classpath_channels; classes} =
  L.(debug Capture Medium) "loading classes... %!" ;
  let program =
    { classpath_channels
    ; classmap= Classmap.create 128
    ; platform_classes= Classmap.create 128
    ; sourcemap= Sourcemap.create 32
    ; java_location_map= JBasics.ClassMap.empty
    ; callees= Procname.Hash.create 128
    ; added_classes= []
    ; call_recorder= None }
  in
  create_sourcemap classes program ;
  L.(debug Capture Medium) "done@." ;
  program
