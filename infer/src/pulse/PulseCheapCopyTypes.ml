(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

let is_small_type typ tenv = Tenv.is_trivially_copyable tenv typ

let is_pair_small_type typ1 typ2 tenv = is_small_type typ1 tenv && is_small_type typ2 tenv

(** [std::exception_ptr] is a handle to a reference-counted exception object, and copying it only
    increments the count. libc++ declares no move operations for it, so even [std::move] into a
    by-value parameter or a member copies it. The name alone does not identify the library's class:
    a class name leaves inline namespaces out, so a class of the user's can be called the same. The
    matched class must therefore also have the library's shape: not a template specialization,
    copy-only, and holding at least one member, all raw pointers. *)
let is_exception_ptr_handle tenv (typ_name : Typ.Name.t) =
  let is_raw_pointer ({typ} : Struct.field) =
    match typ.Typ.desc with Tptr (_, Pk_pointer) -> true | _ -> false
  in
  match typ_name with
  | CppClass {template_spec_info= NoTemplate; is_union= false} -> (
    match Tenv.lookup tenv typ_name with
    | Some
        { fields= _ :: _ as fields
        ; class_info= CppClassInfo {has_no_move_operations= true}
        ; dummy= false } ->
        List.for_all fields ~f:is_raw_pointer
    | _ ->
        false )
  | _ ->
      false


let dispatch : (unit, Tenv.t -> Typ.Name.t -> bool, unit) ProcnameDispatcher.TypName.dispatcher =
  let open ProcnameDispatcher.TypName in
  (* these entries do not need to look at the class the name matched *)
  let ignoring_name =
    [ (-"folly" &:: "FunctionRef" &--> fun _ -> true)
    ; -"folly" &:: "Optional" < capt_typ >--> is_small_type
    ; (-"std" &:: "filesystem" &:: "directory_iterator" <>--> fun _ -> true)
    ; (-"std" &:: "filesystem" &:: "recursive_directory_iterator" <>--> fun _ -> true)
    ; -"std" &:: "optional" < capt_typ >--> is_small_type
    ; -"std" &:: "pair" < capt_typ &+ capt_typ >--> is_pair_small_type ]
    |> List.map ~f:(map_matcher ~f:(fun f tenv _typ_name -> f tenv))
  in
  make_dispatcher ((-"std" &:: "exception_ptr" <>--> is_exception_ptr_handle) :: ignoring_name)


let is_known_cheap_copy tenv typ_name =
  Option.value_map (dispatch () typ_name) ~default:false ~f:(fun f -> f tenv typ_name)


let are_small_types typs tenv = List.for_all typs ~f:(fun typ -> is_small_type typ tenv)

let tuple_dispatch : (unit, Tenv.t -> bool, unit) ProcnameDispatcher.TypName.dispatcher =
  let open ProcnameDispatcher.TypName in
  make_dispatcher [-"std" &:: "tuple" < capt_all_typs >--> are_small_types]


let is_cheap_tuple tenv typ_name =
  Option.value_map (tuple_dispatch () typ_name) ~default:false ~f:(fun f -> f tenv)


let optional_payload : (unit, Typ.t, unit) ProcnameDispatcher.TypName.dispatcher =
  let open ProcnameDispatcher.TypName in
  make_dispatcher
    [ -"boost" &:: "optional" < capt_typ >--> Fn.id
    ; -"folly" &:: "Optional" < capt_typ >--> Fn.id
    ; -"std" &:: "optional" < capt_typ >--> Fn.id ]


let get_optional_payload typ_name = optional_payload () typ_name
