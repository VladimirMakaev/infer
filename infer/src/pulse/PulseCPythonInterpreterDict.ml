(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface
open PulseOperationResult.Import

(* What is known of the current interpreter lives in the fields of a ghost global, out of reach of
   the program, so that unknown calls do not havoc it:
   - the current interpreter, and its dictionary once found;
   - a flag that is non-zero when the dictionary could not be created;
   - the generation of what is known of its keys, which a change to keys we cannot name replaces by
     a fresh one, holding for each key a flag that is non-zero when a lookup of the key yields
     nothing.
   A flag is made non-zero by a test: in the procedure doing it, it is a condition like any other,
   and when the flag comes from the precondition it is a condition on global state for callers,
   which then see an issue needing that outcome as latent, as when the state is a C global. It is
   a disequality with 0 because an equality would merge with every other 0 of the path and take the
   depth of its condition. The fields hold values, not sub-objects, which cannot be 0: hence
   internal field names ([Fieldname.is_internal]). Nothing makes a key known to be present or
   absent: a deletion can run a destructor that stores the key again. *)

let ghost_struct = Typ.CStruct (QualifiedCppName.of_qual_string "__infer_cpython_interpreter")

let ghost_field name = Fieldname.make ghost_struct ("__infer_" ^ name)

let ghost_global = Pvar.mk_global (Mangled.from_string "__infer_cpython_current_interpreter")

let current_field = ghost_field "current"

let dict_field = ghost_field "dict"

let dict_missing_field = ghost_field "dict_missing"

let keys_field = ghost_field "keys"

let key_missing_field key = ghost_field ("key_missing_" ^ key)

(* the string-key functions use the bytes up to the first NUL *)
let c_string_key key = String.lsplit2 key ~on:'\000' |> Option.value_map ~default:key ~f:fst

let is_init (proc_name : Procname.t) =
  match proc_name with
  | C _ ->
      String.is_prefix (Procname.get_method proc_name) ~prefix:"PyInit_"
  | _ ->
      false


let rec literal_of_exp (exp : Exp.t) =
  match exp with Const (Cstr s) -> Some s | Cast (_, exp) -> literal_of_exp exp | _ -> None


(* A miss tells that the module is not imported only for a key that the module stores when it is
   imported: a literal key stored by a [PyInit_] function of the file. A lookup of any other key
   can miss, or fail, in an imported module, and is left to the ordinary unknown call. *)
let registered_keys =
  let cache = SourceFile.Hash.create 1 in
  fun file ->
    match SourceFile.Hash.find_opt cache file with
    | Some keys ->
        keys
    | None ->
        let add_stored_key keys _node (instr : Sil.instr) =
          match instr with
          | Call (_, Const (Cfun callee), _ :: (key, _) :: _ :: _, _, _) -> (
            match (Procname.get_method callee, literal_of_exp key) with
            | ("PyMapping_SetItemString" | "PyDict_SetItemString"), Some key ->
                IString.Set.add (c_string_key key) keys
            | _ ->
                keys )
          | _ ->
              keys
        in
        let keys =
          SourceFiles.proc_names_of_source file
          |> List.filter ~f:is_init
          |> List.fold ~init:IString.Set.empty ~f:(fun keys init ->
              Procdesc.load init
              |> Option.value_map ~default:keys
                   ~f:(Procdesc.fold_instrs ~init:keys ~f:add_stored_key) )
        in
        SourceFile.Hash.add cache file keys ;
        keys


(* the ghost is no program state: its accesses add nothing to the histories shown in traces *)
let read path location addr field astate =
  let+ astate, (v, _) =
    PulseOperations.eval_access path NoAccess location (addr, ValueHistory.epoch)
      (FieldAccess field) astate
  in
  (astate, v)


let write path location addr field v astate =
  AbductiveDomain.Memory.add_edge path (addr, ValueHistory.epoch) (FieldAccess field)
    (v, ValueHistory.epoch) location astate


let find addr field astate =
  AbductiveDomain.Memory.find_edge_opt addr (FieldAccess field) astate |> Option.map ~f:fst


let ghost_address path location astate =
  let astate, (ghost, _) = PulseOperations.eval_var path location ghost_global astate in
  (astate, ghost)


let has_ghost_state astate = AbductiveDomain.Stack.mem `Post (Var.of_pvar ghost_global) astate

let read_ghost path location field astate =
  let astate, ghost = ghost_address path location astate in
  read path location ghost field astate


let forget_keys path location astate =
  let astate, ghost = ghost_address path location astate in
  write path location ghost keys_field (AbstractValue.mk_fresh ()) astate


let forget_key path location key astate =
  let+ astate, keys = read_ghost path location keys_field astate in
  write path location keys (key_missing_field key) (AbstractValue.mk_fresh ()) astate


(* the dictionary of the current interpreter, if this procedure has it *)
let current_dict astate =
  AbductiveDomain.Stack.find_opt (Var.of_pvar ghost_global) astate
  |> Option.bind ~f:(fun ghost -> find (ValueOrigin.value ghost) dict_field astate)


let is_current_dict dict astate =
  current_dict astate |> Option.exists ~f:(AbductiveDomain.is_known_equal astate dict)


(* A lookup does not split. Its result is related to the flag of the key, which a test of the
   result finding nothing makes non-zero ([Attribute.ZeroImpliesNonZero]). Finding nothing is a
   miss or a failure, so a found key constrains nothing, and a lookup can still fail after another
   one found the key. *)
let lookup path location key ret astate =
  let=* astate, keys = read_ghost path location keys_field astate in
  let=+ astate, flag = read path location keys (key_missing_field key) astate in
  Ok (AddressAttributes.add_one ret (Attribute.ZeroImpliesNonZero flag) astate)


(* The dictionary is a fresh value, as for an unknown call, so that the program's own test of it
   decides nothing for callers. Once created it stays, so later calls return it without splitting
   again. A dictionary that cannot be created is a prune of the flag. *)
let get_dict path location ret astate =
  let astate, ghost = ghost_address path location astate in
  match find ghost dict_field astate with
  | Some dict ->
      [PulseArithmetic.and_equal (AbstractValueOperand ret) (AbstractValueOperand dict) astate]
  | None ->
      let found =
        let++ astate =
          PulseArithmetic.and_not_equal (AbstractValueOperand ret) (ConstOperand (Cint IntLit.zero))
            astate
        in
        write path location ghost dict_field ret astate
      in
      let missing =
        let** astate = PulseArithmetic.and_eq_int ret IntLit.zero astate in
        let=* astate, flag = read path location ghost dict_missing_field astate in
        PulseArithmetic.prune_ne_zero flag astate
      in
      [found; missing]


(* a current interpreter about which nothing is known *)
let switch_interpreter path location astate =
  let astate, ghost = ghost_address path location astate in
  List.fold [current_field; dict_field; dict_missing_field; keys_field] ~init:astate
    ~f:(fun astate field -> write path location ghost field (AbstractValue.mk_fresh ()) astate )


type operation =
  | GetCurrent
  | GetDict
  | Lookup
  | ChangeKey  (** changes the key named by its second argument *)
  | ChangeKeys  (** changes keys we cannot name *)
  | ReadOnly  (** neither changes the dictionary nor runs code of the program *)
  | SwitchInterpreter  (** may attach a thread state of another interpreter *)

(* names first: arguments are only looked at for a CPython function *)
let operation_of_name name =
  match name with
  | "PyInterpreterState_Get" ->
      Some (GetCurrent, 0)
  | "PyInterpreterState_GetDict" ->
      Some (GetDict, 1)
  | "PyMapping_HasKeyString"
  | "PyMapping_HasKeyStringWithError"
  | "PyDict_ContainsString"
  | "PyMapping_GetItemString"
  | "PyDict_GetItemString" ->
      Some (Lookup, 2)
  | "PyMapping_SetItemString" | "PyDict_SetItemString" ->
      Some (ChangeKey, 3)
  | "PyMapping_DelItemString" | "PyDict_DelItemString" | "PyObject_DelItemString" ->
      Some (ChangeKey, 2)
  | "PyDict_Clear" ->
      Some (ChangeKeys, 1)
  | "PyDict_Update" | "PyDict_DelItem" | "PyObject_DelItem" | "PyMapping_DelItem" ->
      Some (ChangeKeys, 2)
  | "PyDict_Merge"
  | "PyDict_MergeFromSeq2"
  | "PyDict_SetItem"
  | "PyDict_SetDefault"
  | "PyDict_Pop"
  | "PyDict_PopString"
  | "PyObject_SetItem" ->
      Some (ChangeKeys, 3)
  | "PyDict_SetDefaultRef" ->
      Some (ChangeKeys, 4)
  | "PyDict_Size" ->
      Some (ReadOnly, 1)
  | "Py_NewInterpreter" | "PyGILState_Ensure" ->
      Some (SwitchInterpreter, 0)
  | "Py_EndInterpreter"
  | "PyThreadState_Swap"
  | "PyEval_AcquireThread"
  | "PyEval_RestoreThread"
  | "PyGILState_Release" ->
      Some (SwitchInterpreter, 1)
  | "Py_NewInterpreterFromConfig" ->
      Some (SwitchInterpreter, 2)
  | _ ->
      None


let refine path location ~translation_unit operation args ret astate =
  let unchanged = [Sat (Ok astate)] in
  let value n = List.nth args n |> Option.map ~f:ValueOrigin.value in
  let literal_key () =
    Option.bind (value 1) ~f:(PulseArithmetic.as_constant_string astate)
    |> Option.map ~f:c_string_key
  in
  let is_current_dict () = Option.exists (value 0) ~f:(fun dict -> is_current_dict dict astate) in
  match operation with
  | GetCurrent ->
      [ (let=* astate, current = read_ghost path location current_field astate in
         let** astate =
           PulseArithmetic.and_equal (AbstractValueOperand ret) (AbstractValueOperand current)
             astate
         in
         (* it never returns NULL *)
         PulseArithmetic.and_not_equal (AbstractValueOperand ret) (ConstOperand (Cint IntLit.zero))
           astate ) ]
  | GetDict -> (
    match value 0 with
    | Some interp
      when let astate, ghost = ghost_address path location astate in
           find ghost current_field astate
           |> Option.exists ~f:(AbductiveDomain.is_known_equal astate interp) ->
        get_dict path location ret astate
    | _ ->
        (* another interpreter, about which nothing is kept *)
        unchanged )
  | Lookup -> (
    match literal_key () with
    | Some key when is_current_dict () && IString.Set.mem key (registered_keys translation_unit) ->
        [lookup path location key ret astate]
    | _ ->
        unchanged )
  | ChangeKey | ChangeKeys ->
      (* a dictionary we cannot tell from the current one may be it, as in a function passed it *)
      let changed =
        match (operation, literal_key ()) with
        | ChangeKey, Some key ->
            forget_key path location key astate
        | _ ->
            Ok (forget_keys path location astate)
      in
      [Sat changed]
  | ReadOnly ->
      unchanged
  | SwitchInterpreter ->
      [Sat (Ok (switch_interpreter path location astate))]


(* Any other call may change the dictionary, or run code of the program that does, if the
   dictionary is reachable from its arguments before the call, which havocs what they reach. *)
let forget_keys_after_call path location ~pre pointer_args =
  let reachable =
    match current_dict pre with
    | None ->
        false
    | Some dict ->
        (not (List.is_empty pointer_args))
        && AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq pointer_args) pre `Post
           |> AbstractValue.Set.exists (AbductiveDomain.is_known_equal pre dict)
  in
  if reachable then forget_keys path location else Fn.id


let refine_unknown_call path location ~translation_unit ~pre callee_pname_opt func_args (ret_id, _)
    results =
  let operation =
    match callee_pname_opt with
    | Some (Procname.C _ as callee_pname) -> (
      match operation_of_name (Procname.get_method callee_pname) with
      | Some (operation, arity) when Int.equal arity (List.length func_args) ->
          Some operation
      | _ ->
          None )
    | _ ->
        None
  in
  match operation with
  | Some operation ->
      let args = List.map func_args ~f:(fun {FuncArg.arg_payload} -> arg_payload) in
      List.concat_map results ~f:(fun (result : ExecutionDomain.t AccessResult.t) ->
          match result with
          | Ok (ContinueProgram astate) -> (
            match PulseOperations.read_id ret_id astate with
            | None ->
                [result]
            | Some (ret, _) ->
                refine path location ~translation_unit operation args ret astate
                |> List.filter_map ~f:(fun refined ->
                    SatUnsat.sat refined
                    |> Option.map
                         ~f:
                           (PulseResult.map ~f:(fun astate ->
                                ExecutionDomain.ContinueProgram astate ) ) ) )
          | _ ->
              [result] )
  | None ->
      let pointer_args =
        List.filter_map func_args ~f:(fun {FuncArg.arg_payload; typ} ->
            Option.some_if (Typ.is_pointer typ) (ValueOrigin.value arg_payload) )
      in
      let forget = forget_keys_after_call path location ~pre pointer_args in
      List.map results ~f:(fun (result : ExecutionDomain.t AccessResult.t) ->
          match result with
          | Ok (ContinueProgram astate) ->
              Ok (ExecutionDomain.ContinueProgram (forget astate))
          | _ ->
              result )


let initial path location proc_attrs astate =
  if is_init (ProcAttributes.get_proc_name proc_attrs) then
    (* the init function of a module runs before the module can be stored anywhere *)
    switch_interpreter path location astate
  else astate
