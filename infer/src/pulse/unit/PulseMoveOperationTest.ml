(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module CopyOrigin = PulseAttribute.CopyOrigin

(* The unnecessary-copy report asks every method of the copied class whether it is the move
   operation that [std::move] would select at the copy site. Loading the attributes of a method
   records it as a dependency of the procedure under analysis, so the attributes of a method that
   cannot be that move operation must not be loaded. *)

let class_name = Typ.CStruct (QualifiedCppName.of_list ["Payload"])

let cpp_method name kind =
  Procname.ObjC_Cpp (Procname.ObjC_Cpp.make class_name name kind Typ.NoTemplate [])


let constructor = cpp_method "Payload" (Procname.ObjC_Cpp.CPPConstructor None)

let destructor = cpp_method "~Payload" (Procname.ObjC_Cpp.CPPDestructor None)

let assignment = cpp_method "operator=" (Procname.ObjC_Cpp.CPPMethod None)

let compound_assignment = cpp_method "operator+=" (Procname.ObjC_Cpp.CPPMethod None)

let size = cpp_method "size" (Procname.ObjC_Cpp.CPPMethod None)

let free_function = Procname.from_string_c_fun "swap"

let constructing = CopyOrigin.[CopyCtor; CopyToOptional; CopyInGetDefault]

let assigning = CopyOrigin.[CopyAssignment Normal; CopyAssignment Thrift]

(** the answer of [Pulse.is_selected_move_operation from method_], and the procedures whose
    attributes it loaded, as recorded in the dependencies of the procedure under analysis *)
let attribute_loads from method_ =
  let caller = Procname.from_string_c_fun "copy_site" in
  DLS.set Dependencies.currently_under_analysis (Some caller) ;
  let dependencies = Dependencies.reset caller in
  (* a unit test has no capture database: a load that gets that far raises once it is recorded *)
  let answer = Result.try_with (fun () -> Pulse.is_selected_move_operation from method_) in
  let {Dependencies.other_proc_names; _} = Dependencies.freeze caller dependencies in
  Dependencies.clear () ;
  (answer, other_proc_names)


let assert_not_loaded from method_ =
  let answer, loaded = attribute_loads from method_ in
  if not (List.is_empty loaded) then
    Logging.die InternalError "%a: the attributes of %a were loaded" CopyOrigin.pp from
      Procname.pp_verbose method_ ;
  match answer with
  | Ok false ->
      ()
  | Ok true ->
      Logging.die InternalError "%a was selected" Procname.pp_verbose method_
  | Error exn ->
      raise exn


let assert_loaded from method_ =
  let _answer, loaded = attribute_loads from method_ in
  if not (List.equal Procname.equal loaded [method_]) then
    Logging.die InternalError "%a: the attributes of %a were not loaded" CopyOrigin.pp from
      Procname.pp_verbose method_


let%test_unit "a copy that constructs loads the attributes of no method but a constructor" =
  List.iter constructing ~f:(fun from ->
      List.iter
        [destructor; assignment; compound_assignment; size; free_function]
        ~f:(assert_not_loaded from) )


let%test_unit "a copy that constructs loads the attributes of a constructor" =
  List.iter constructing ~f:(fun from -> assert_loaded from constructor)


let%test_unit "a copy assignment loads the attributes of no method but operator=" =
  List.iter assigning ~f:(fun from ->
      List.iter
        [constructor; destructor; compound_assignment; size; free_function]
        ~f:(assert_not_loaded from) )


let%test_unit "a copy assignment loads the attributes of operator=" =
  List.iter assigning ~f:(fun from -> assert_loaded from assignment)
