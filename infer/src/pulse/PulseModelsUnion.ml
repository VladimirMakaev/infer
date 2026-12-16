(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module IRAttributes = Attributes
open PulseBasicInterface
open PulseDomainInterface
open PulseModelsImport
module DSL = PulseModelsDSL
open DSL.Syntax

(** The copy and move constructors and assignments that the compiler defines for a union copy its
    object representation, whichever member is active, but in the AST they copy nothing: the copy
    constructor has an empty body and the others are declared only. This model does what their
    translation does, ie nothing or an unknown call, and then copies what
    [PulseOperations.union_copies] finds. *)
let copy ~is_assignment ~(attrs : ProcAttributes.t) union_name (dst : ValueOrigin.t FuncArg.t)
    (src : ValueOrigin.t FuncArg.t) : model =
  start_model
  @@ fun () ->
  let* {analysis_data= {tenv}; path; location; callee_procname; ret= ret_id} = get_data in
  let dst_aval = to_aval dst.arg_payload and src_aval = to_aval src.arg_payload in
  let* copies =
    exec_pure_operation (fun astate ->
        if AbductiveDomain.is_known_equal astate (fst dst_aval) (fst src_aval) then []
        else PulseOperations.union_copies tenv astate union_name ~src:(fst src_aval) )
  in
  let* () =
    if attrs.is_defined then ret ()
    else
      let actuals = [(dst_aval, dst.typ); (src_aval, src.typ)] in
      let formals_opt =
        Some
          (List.map attrs.formals ~f:(fun (mangled, typ, _) ->
               (Pvar.mk mangled callee_procname, typ) ) )
      in
      exec_partial_command
        (PulseCallOperations.unknown_call tenv path location
           (CallEvent.SkippedKnownCall (callee_procname, CallEvent.NoSummary))
           (Some callee_procname) ~ret:ret_id ~actuals ~formals_opt )
  in
  let* () = exec_command (PulseOperations.write_union_copies path location ~dst:dst_aval copies) in
  if is_assignment then assign_ret dst_aval else ret ()


let takes_union_reference union_name (formals : (Mangled.t * Typ.t * Annot.Item.t) list) =
  match formals with
  | [_this; (_, {desc= Tptr (pointee, (Pk_lvalue_reference | Pk_rvalue_reference))}, _)] ->
      Option.exists (Typ.name pointee) ~f:(Typ.Name.equal union_name)
  | _ ->
      false


let dispatch tenv proc_name (args : ValueOrigin.t FuncArg.t list) =
  match (proc_name, args) with
  | Procname.ObjC_Cpp _, [dst; src] -> (
    match Procname.get_class_type_name proc_name with
    | Some union_name when Typ.Name.is_union union_name ->
        let is_assignment = Procname.is_cpp_assignment_operator proc_name in
        if is_assignment || Procname.is_constructor proc_name then
          IRAttributes.load proc_name
          |> Option.bind ~f:(fun (attrs : ProcAttributes.t) ->
              Option.some_if
                ( attrs.is_cpp_implicit
                && takes_union_reference union_name attrs.formals
                && PulseUnionLayout.is_copy_modelled tenv union_name )
                (copy ~is_assignment ~attrs union_name dst src) )
        else None
    | _ ->
        None )
  | _ ->
      None
