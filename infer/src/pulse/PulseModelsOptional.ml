(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging
module IRAttributes = Attributes
module GenericArrayBackedCollection = PulseModelsGenericArrayBackedCollection
open PulseBasicInterface
open PulseDomainInterface
open PulseOperationResult.Import
open PulseModelsImport

(* An optional is modelled with two fields:
   - [__infer_has_value] is 1 when the optional is engaged and 0 when it is empty;
   - [__infer_backing_value] points to the contained object when the optional is engaged, and to a
     marker value invalidated with [OptionalEmpty] when it is empty.

   The marker must never be equal to a constant: values equal to the same constant are merged
   together with their attributes, so the invalidation would also apply to every null pointer on the
   path. *)
let internal_value = Fieldname.make PulseOperations.pulse_model_type "__infer_backing_value"

let internal_value_access = Access.FieldAccess internal_value

let has_value_access =
  Access.FieldAccess (Fieldname.make PulseOperations.pulse_model_type "__infer_has_value")


let to_internal_value path mode location optional astate =
  PulseOperations.eval_access path mode location optional internal_value_access astate


let to_internal_value_deref path mode location optional astate =
  let* astate, pointer = to_internal_value path Read location optional astate in
  PulseOperations.eval_access path mode location pointer Dereference astate


(* The two fields are always read together: an unknown call only havocs the edges that already
   exist, so a field read for the first time after an unknown call would still be taken from the
   precondition while the other one has been havoced. *)
let read_fields path location ~value_mode ~flag_mode optional astate =
  let* astate, value = to_internal_value_deref path value_mode location optional astate in
  let* astate, field =
    PulseOperations.eval_access path Read location optional has_value_access astate
  in
  let+ astate, flag =
    PulseOperations.eval_access path flag_mode location field Dereference astate
  in
  (astate, value, flag)


(* Do not record [flag > 0] as a test made by the program: in callers, it would make every later
   issue latent, as [is_manifest] only ignores such tests on allocated values. *)
let prune_engaged ~flag ~pointer astate =
  PulseArithmetic.and_positive flag astate >>== PulseArithmetic.prune_positive pointer


let is_known_engaged flag astate =
  match PulseArithmetic.prune_eq_zero flag astate with Unsat _ -> true | Sat _ -> false


let must_be_valid_in_pre value astate =
  AddressAttributes.find_opt `Pre value astate |> Option.bind ~f:Attributes.get_must_be_valid


let is_accessed value astate =
  let has_edge pre_or_post = Memory.exists_edge ~pre_or_post value astate ~f:(fun _ -> true) in
  has_edge `Post || has_edge `Pre


let is_empty_marker value astate =
  AddressAttributes.find_opt `Post value astate
  |> Option.bind ~f:Attributes.get_invalid
  |> Option.exists ~f:(fun (invalidation, _) -> Invalidation.equal invalidation OptionalEmpty)


(* The contained value is only accessed when the optional is engaged, so a path where it has been
   accessed but the optional is empty is infeasible, unless the optional comes from the precondition
   and is empty in the caller. Stop with a latent issue on the access then, as Pulse does for pointers
   that are compared to null after being dereferenced. *)
let empty_after_access value astate =
  match must_be_valid_in_pre value astate with
  | Some (_, trace, reason) ->
      Sat
        (AccessResult.of_abductive_result
           (Error (`PotentialInvalidAccess (astate, value, (trace, reason)))) )
  | None ->
      Unsat
        { reason= (fun () -> "the contained value of an empty optional was accessed")
        ; source= __POS__ }


let prune_empty ~flag ~value astate =
  let** astate = PulseArithmetic.prune_eq_zero flag astate in
  if is_accessed value astate then empty_after_access value astate else Sat (Ok astate)


(* Constraining the flag of the precondition instead would make the summary inapplicable to callers
   that pass an empty optional, where the access is reported. Bypass [WrittenTo], as this is not a
   write by the program and must not count as a modification of a copy or of a parameter; marking
   the cell initialized is enough for callers to take the flag from the post. *)
let set_engaged_in_post path location optional ~hist astate =
  let+ astate, (field, _) =
    PulseOperations.eval_access path Read location optional has_value_access astate
  in
  let astate, one = PulseArithmetic.absval_of_int astate IntLit.one in
  AbductiveDomain.set_post_edges field
    (UnsafeMemory.Edges.add Dereference (one, hist) UnsafeMemory.Edges.empty)
    astate
  |> AddressAttributes.initialize field


let write_value path location this ~value ~engaged ~desc astate =
  let* astate, value_field = to_internal_value path Read location this astate in
  let value_hist = (fst value, Hist.add_call path location desc (snd value)) in
  let* astate = PulseOperations.write_deref path location ~ref:value_field ~obj:value_hist astate in
  let* astate, flag_field =
    PulseOperations.eval_access path Read location this has_value_access astate
  in
  let astate, flag =
    PulseArithmetic.absval_of_int astate (if engaged then IntLit.one else IntLit.zero)
  in
  let+ astate =
    PulseOperations.write_deref path location ~ref:flag_field ~obj:(flag, snd value_hist) astate
  in
  (astate, (value_field, value_hist))


let assign_none ?marker history this ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let this = ValueOrigin.addr_hist this in
  let marker = Option.value_or_thunk marker ~default:AbstractValue.mk_fresh in
  let<+> astate, (pointer, value) =
    write_value path location this ~value:(marker, history) ~engaged:false ~desc astate
  in
  PulseOperations.invalidate path
    (MemoryAccess {pointer; access= Dereference; hist_obj_default= snd value})
    location OptionalEmpty value astate


let assign_non_empty_value history this ~desc : model_no_non_disj =
 fun {path; location} astate ->
  (* This model marks the optional object to be non-empty *)
  let<*> astate, (_, value) =
    write_value path location (ValueOrigin.addr_hist this)
      ~value:(AbstractValue.mk_fresh (), history)
      ~engaged:true ~desc astate
  in
  let<++> astate = PulseArithmetic.and_positive (fst value) astate in
  astate


let get_template_arg typ =
  match (Typ.strip_ptr typ).desc with
  | Tstruct (CppClass {template_spec_info= Template {args= [TType typ]}}) ->
      Some typ
  | _ ->
      L.d_printfln "Template argument type is not found." ;
      None


let post_fields optional astate =
  let peek access =
    Memory.find_edge_opt (fst optional) access astate
    |> Option.bind ~f:(fun (cell, _) -> Memory.find_edge_opt cell Dereference astate)
  in
  Option.both (peek internal_value_access) (peek has_value_access)


let std_tag name typ =
  let typ =
    match typ.Typ.desc with
    | Tptr (pointee, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
        pointee
    | _ ->
        typ
  in
  match typ.Typ.desc with
  | Tstruct (CppClass {name= qual_name}) ->
      QualifiedCppName.Match.match_qualifiers
        (QualifiedCppName.Match.of_fuzzy_qual_names ["std::" ^ name])
        qual_name
  | _ ->
      false


let storage_field = Fieldname.make PulseOperations.pulse_model_type "__infer_optional_storage"

let storage_access = Access.FieldAccess storage_field

let renew_storage path location address astate =
  let astate = Basic.begin_cpp_lifetime_in_storage (fst address) astate in
  let storage =
    AbductiveDomain.reachable_addresses_from
      ~edge_filter:(function FieldAccess _ | ArrayAccess _ -> true | Dereference -> false)
      (Seq.return (fst address))
      astate `Post
  in
  let fresh_field vector field astate =
    let pointer = (AbstractValue.mk_fresh (), snd address) in
    let value = (AbstractValue.mk_fresh (), snd address) in
    Memory.add_edge path (vector, snd address) (FieldAccess field) pointer location astate
    |> Memory.add_edge path pointer Dereference value location
    |> AddressAttributes.initialize (fst pointer)
  in
  AbstractValue.Set.fold
    (fun vector astate ->
      let destroyed_buffer =
        let open IOption.Let_syntax in
        let* pointer, _ = Memory.find_edge_opt vector GenericArrayBackedCollection.access astate in
        let* array, _ = Memory.find_edge_opt pointer Dereference astate in
        let* attrs = AddressAttributes.find_opt `Post array astate in
        let+ invalidation, _ = Attributes.get_invalid attrs in
        Invalidation.equal invalidation (StdVector Destructor)
      in
      if Option.value destroyed_buffer ~default:false then
        (* The new vector must not retain its predecessor's buffer. Replace the model cells,
           leaving the old allocation and its invalidation for pre-existing pointers/iterators. *)
        fresh_field vector GenericArrayBackedCollection.field astate
        |> fresh_field vector GenericArrayBackedCollection.last_field
      else astate )
    storage astate


let lifetime_supported typ =
  match typ.Typ.desc with Tstruct _ -> std_tag "unique_ptr" typ | _ -> true


let saved_storage optional astate =
  Option.bind (post_fields optional astate) ~f:(fun (_, (flag, _)) ->
      if PulseArithmetic.is_known_zero astate flag then
        Memory.find_edge_opt (fst optional) storage_access astate
      else None )


let reuse_storage path location optional address astate =
  match PulseOperations.check_addr_access path Read location optional astate with
  | Ok astate ->
      Sat (Ok (renew_storage path location address astate, address))
  | Recoverable (astate, errors) ->
      Sat (Recoverable ((astate, address), errors))
  | FatalError _ as error ->
      Sat error


let assign_precise_value FuncArg.{typ; arg_payload= this_payload}
    (FuncArg.{arg_payload= other_payload} as other) ~desc : model =
 (* This model marks the optional object to be non-empty by storing value. *)
 fun ({callee_procname; path; location} as model_data) astate non_disj ->
  let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
  let ( let<**> ) x f = bind_sat_result non_disj x f in
  match (get_template_arg typ, IRAttributes.load_formal_types callee_procname |> List.last) with
  | Some ({desc= Tstruct class_name} as typ), Some actual ->
      (* A payload constructor initialises only a new or an empty optional. Over an engaged one C++
         assigns the payload, which releases what it held: no constructor model stands for that. *)
      let model_fallback =
        Procname.is_constructor callee_procname
        || Option.exists
             (post_fields (ValueOrigin.addr_hist this_payload) astate)
             ~f:(fun (_, (flag, _)) -> PulseArithmetic.is_known_zero astate flag)
      in
      (* assign the value pointer to the field of the shared_ptr *)
      let saved = saved_storage (ValueOrigin.addr_hist this_payload) astate in
      let<**> astate, value_address =
        match saved with
        | Some address ->
            reuse_storage path location (ValueOrigin.addr_hist this_payload) address astate
        | None ->
            Basic.alloc_value_address ~desc typ model_data astate
      in
      let actual =
        if Option.is_some saved && std_tag "optional" actual then
          match actual.Typ.desc with Tptr (_, kind) -> Typ.mk (Tptr (typ, kind)) | _ -> actual
        else actual
      in
      let<*> astate, _ =
        write_value path location
          (ValueOrigin.addr_hist this_payload)
          ~value:value_address ~engaged:true ~desc astate
      in
      let typ = Typ.mk (Tptr (typ, Pk_pointer)) in
      (* We need an expression corresponding to the value of the argument we pass to
         the constructor. *)
      let fake_exp = Exp.Var (Ident.create_fresh Ident.kprimed) in
      let args : ValueOrigin.t FuncArg.t list =
        {typ; exp= fake_exp; arg_payload= ValueOrigin.unknown value_address} :: [other]
      in
      (* create the list of types of the actual arguments of the constructor *)
      let actuals = [typ; actual] in
      Basic.call_constructor ~model_fallback class_name actuals args fake_exp model_data astate
        non_disj
  | Some _, Some _ ->
      L.d_printfln "Class not found" ;
      let<**> astate, address =
        match saved_storage (ValueOrigin.addr_hist this_payload) astate with
        | None ->
            Basic.deep_copy path location ~value:(ValueOrigin.addr_hist other_payload) ~desc astate
        | Some address ->
            reuse_storage path location (ValueOrigin.addr_hist this_payload) address astate
            >>|= fun (astate, address) ->
            let* astate, value =
              PulseOperations.eval_access path Read location
                (ValueOrigin.addr_hist other_payload)
                Dereference astate
            in
            let+ astate =
              PulseOperations.write_deref path location ~ref:address ~obj:value astate
            in
            (astate, address)
      in
      let<*> astate, _ =
        write_value path location
          (ValueOrigin.addr_hist this_payload)
          ~value:address ~engaged:true ~desc astate
      in
      (Basic.ok_continue astate, non_disj)
  | _, _ ->
      (* if the model cannot find a template argument and/or the formal parameters,
         it just marks the object non-empty *)
      ( assign_non_empty_value
          (snd @@ ValueOrigin.addr_hist other_payload)
          this_payload
          ~desc:(desc ^ " (cannot find template argument and/or formal parameters)")
          model_data astate
      , non_disj )


let assign_value args ~desc : model =
  match args with
  | [this; value] ->
      assign_precise_value this value ~desc:(desc ^ " (precise value)")
  | {FuncArg.arg_payload= this} :: _ ->
      assign_non_empty_value ValueHistory.epoch this ~desc:(desc ^ " (non-empty value)")
      |> lift_model
  | _ ->
      L.internal_error "Not enough arguments to call the constructor for Optional@\n" ;
      Basic.skip |> lift_model


let copy_assignment (FuncArg.{arg_payload= this_payload} as this)
    FuncArg.{typ; arg_payload= other_payload} ~desc : model =
 fun ({path; location} as model_data) astate non_disj ->
  let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
  let ( let<**> ) x f = bind_sat_result non_disj x f in
  let other_payload = ValueOrigin.addr_hist other_payload in
  let<*> astate, ((other_addr, other_hist) as other), (other_flag, _) =
    read_fields path location ~value_mode:Read ~flag_mode:Read other_payload astate
  in
  match get_template_arg typ with
  | Some typ ->
      let assign_none, non_disj =
        let<**> astate = prune_empty ~flag:other_flag ~value:other_addr astate in
        (* share the value of [other] so that accesses to the copy, often a temporary, are reported
           in terms of [other]; only invalidate it when it is already the marker of an empty
           optional, as it may be the contained value of an engaged optional in callers *)
        if is_empty_marker other_addr astate then
          (assign_none ~marker:other_addr other_hist this_payload ~desc model_data astate, non_disj)
        else
          let<*> astate, _ =
            write_value path location
              (ValueOrigin.addr_hist this_payload)
              ~value:other ~engaged:false ~desc astate
          in
          (Basic.ok_continue astate, non_disj)
      in
      let assign_value, non_disj =
        let<**> astate = prune_engaged ~flag:other_flag ~pointer:other_addr astate in
        assign_precise_value this
          {exp= Var (Ident.create_none ()); typ; arg_payload= ValueOrigin.unknown other}
          ~desc model_data astate non_disj
      in
      (assign_none @ assign_value, non_disj)
  | None ->
      (Basic.ok_continue astate, non_disj)


let emplace optional ~desc : model_no_non_disj =
  (* TODO: destroy current object and call move constructor *)
  assign_non_empty_value ValueHistory.epoch optional ~desc


let value optional ~desc : model_no_non_disj =
 fun {path; location; ret= ret_id, _} astate ->
  let optional = ValueOrigin.addr_hist optional in
  let<*> astate, ((value_addr, value_hist) as value), (flag, _) =
    read_fields path location ~value_mode:Write ~flag_mode:NoAccess optional astate
  in
  (* Check dereference to show an error at the callsite of `value()` *)
  let<*> astate, _ = PulseOperations.eval_access path Write location value Dereference astate in
  let astate =
    PulseOperations.write_id ret_id (value_addr, Hist.add_call path location desc value_hist) astate
  in
  if PulseArithmetic.is_known_zero astate flag then
    let<**> astate = empty_after_access value_addr astate in
    Basic.ok_continue astate
  else if is_known_engaged flag astate then Basic.ok_continue astate
  else if Option.is_some (must_be_valid_in_pre value_addr astate) then
    let<+> astate = set_engaged_in_post path location optional ~hist:value_hist astate in
    astate
  else
    let<++> astate = PulseArithmetic.prune_positive flag astate in
    astate


let has_value this ~desc : model_no_non_disj =
 fun {path; location; ret= ret_id, _} astate ->
  let this = ValueOrigin.addr_hist this in
  let<*> astate, (value_addr, _), (flag, _) =
    read_fields path location ~value_mode:NoAccess ~flag_mode:Write this astate
  in
  let hist = Hist.single_call path location desc in
  let empty =
    PulseOperations.write_id ret_id (flag, hist) astate
    |> prune_empty ~flag ~value:value_addr
    >>|| ExecutionDomain.continue
  in
  let engaged =
    (* a constant makes the program's own test of the result trivial, see [prune_engaged] *)
    let astate, one = PulseArithmetic.absval_of_int astate IntLit.one in
    PulseOperations.write_id ret_id (one, hist) astate
    |> PulseArithmetic.and_positive flag >>|| ExecutionDomain.continue
  in
  SatUnsat.to_list empty @ SatUnsat.to_list engaged


let get_pointer optional ~desc : model_no_non_disj =
 fun {path; location; ret= ret_id, _} astate ->
  let optional = ValueOrigin.addr_hist optional in
  let<*> astate, value_addr, (flag, _) =
    read_fields path location ~value_mode:Read ~flag_mode:Read optional astate
  in
  let value_update_hist =
    (fst value_addr, Hist.add_call path location desc ~more:"non-empty case" (snd value_addr))
  in
  let astate_value_addr =
    PulseOperations.write_id ret_id value_update_hist astate
    |> prune_engaged ~flag ~pointer:(fst value_addr)
    >>|| ExecutionDomain.continue
  in
  let nullptr =
    (AbstractValue.mk_fresh (), Hist.single_call path location desc ~more:"empty case")
  in
  let astate_null =
    PulseOperations.write_id ret_id nullptr astate
    |> prune_empty ~flag ~value:(fst value_addr)
    >>== PulseArithmetic.and_eq_int (fst nullptr) IntLit.zero
    >>|| PulseOperations.invalidate path
           (StackAddress (Var.of_id ret_id, snd nullptr))
           location (ConstantDereference IntLit.zero) nullptr
    >>|| ExecutionDomain.continue
  in
  SatUnsat.to_list astate_value_addr @ SatUnsat.to_list astate_null


let value_or_common ~assign_ret optional default ~desc : model_no_non_disj =
 fun {path; location} astate ->
  let optional = ValueOrigin.addr_hist optional in
  let default = ValueOrigin.addr_hist default in
  let<*> astate, value_addr, (flag, _) =
    read_fields path location ~value_mode:Read ~flag_mode:Read optional astate
  in
  let astate_non_empty =
    let** astate_non_empty, value =
      prune_engaged ~flag ~pointer:(fst value_addr) astate
      >>|= PulseOperations.eval_access path Read location value_addr Dereference
    in
    let value_update_hist =
      (fst value, Hist.add_call path location desc ~more:"non-empty case" (snd value))
    in
    assign_ret value_update_hist astate_non_empty >>|| Basic.continue
  in
  let astate_default =
    let=* astate, (default_val, default_hist) =
      PulseOperations.eval_access path Read location default Dereference astate
    in
    let default_value_hist =
      (default_val, Hist.add_call path location desc ~more:"empty case" default_hist)
    in
    prune_empty ~flag ~value:(fst value_addr) astate
    >>== assign_ret default_value_hist >>|| Basic.continue
  in
  SatUnsat.to_list astate_non_empty @ SatUnsat.to_list astate_default


let value_or optional default ~desc : model_no_non_disj =
 fun ({ret= ret_id, _} as model_data) astate ->
  value_or_common
    ~assign_ret:(fun value_hist astate ->
      Sat (Ok (PulseOperations.write_id ret_id value_hist astate)) )
    optional default ~desc model_data astate


let value_or_obj optional default return_param ~desc : model_no_non_disj =
 fun ({analysis_data= {tenv}; path; callee_procname; location; ret} as model_data) astate ->
  value_or_common
    ~assign_ret:(fun _value_hist astate ->
      let {FuncArg.typ; arg_payload} = return_param in
      let addr_hist = ValueOrigin.addr_hist arg_payload in
      (* note: It is ideal to find and run a copy constructor like we do in
         [assign_precise_value]. *)
      PulseCallOperations.unknown_call tenv path location (Call callee_procname)
        (Some callee_procname) ~ret
        ~actuals:[(addr_hist, typ)]
        ~formals_opt:None astate )
    optional default ~desc model_data astate


let destruct FuncArg.{arg_payload= this; typ} ~desc : model =
 fun ({path; location} as model_data) astate non_disj ->
  let this = ValueOrigin.addr_hist this in
  match get_template_arg typ with
  | Some typ ->
      let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
      let ( let<**> ) x f = bind_sat_result non_disj x f in
      let<*> astate, (value_addr, value_hist), (flag, _) =
        read_fields path location ~value_mode:NoAccess ~flag_mode:NoAccess this astate
      in
      let empty, non_disj =
        let<**> astate = prune_empty ~flag ~value:value_addr astate in
        (Basic.ok_continue astate, non_disj)
      in
      let engaged, non_disj =
        let<**> astate = prune_engaged ~flag ~pointer:value_addr astate in
        let value_hist = Hist.add_call path location desc value_hist in
        let deleted_arg =
          { FuncArg.arg_payload= ValueOrigin.Unknown (value_addr, value_hist)
          ; exp= Var (Ident.create_fresh Ident.kprimed)
          ; typ= {desc= Tptr (typ, Pk_pointer); quals= Typ.mk_type_quals ()} }
        in
        Basic.free_or_delete `Delete CppDelete deleted_arg model_data astate non_disj
      in
      (empty @ engaged, non_disj)
  | None ->
      (Basic.ok_continue astate, non_disj)


let std_optional = QualifiedCppName.Match.of_fuzzy_qual_names ["std::optional"]

(* the type of the contained object of a [std::optional] of a value type; a reference [T] binds an
   object outside the optional, and [std::optional] accepts no reference before C++26 *)
let std_optional_value_type (typ : Typ.t) =
  match typ.desc with
  | Tstruct (CppClass {name; template_spec_info= Template {args= [TType contained]}})
    when QualifiedCppName.Match.match_qualifiers std_optional name
         && not (Typ.is_reference contained) ->
      Some contained
  | _ ->
      None


(* The subobjects of an object are its fields and array elements. The fields that models add to an
   object to keep its state may lead to memory shared with other objects instead: the copies of an
   iterator of a vector share the cell holding its position. *)
let is_subobject_access : Access.t -> bool = function
  | FieldAccess field ->
      not (Typ.Name.equal (Fieldname.get_class_name field) Fieldname.pulse_model_class)
  | ArrayAccess _ ->
      true
  | Dereference ->
      false


(* The contained object lives in the storage of the optional and its lifetime ends with it, as
   does that of the contained object of a contained optional. This only invalidates that storage,
   the contained object and its subobjects: it reads nothing, so that it neither reports nor
   requires in a summary that these objects are live. The program may have ended their lifetime
   already, which the trivial destructor does not repeat; the invalidation recorded then stays, as
   the first one recorded on an address is kept.

   This is only done when the optional is known to be engaged: the value of an empty optional may be
   that of another optional, as an empty copy shares the value of its source (see
   [copy_assignment]). The fields of the optional are not materialised either, so that a procedure
   that does not know whether the optional is engaged, such as a function deleting its parameter,
   neither changes nor requires anything of it in its summary. *)
let rec end_contained_lifetime path location ~desc optional contained astate =
  match post_fields optional astate with
  | Some ((value, value_hist), (flag, _)) when is_known_engaged flag astate -> (
      let hist = Hist.add_call path location desc value_hist in
      let storage =
        AbductiveDomain.reachable_addresses_from ~edge_filter:is_subobject_access (Seq.return value)
          astate `Post
      in
      let astate =
        AbstractValue.Set.fold
          (fun addr astate ->
            PulseOperations.invalidate path UntraceableAccess location CppDelete (addr, hist) astate )
          storage astate
      in
      match std_optional_value_type contained with
      | Some inner ->
          end_contained_lifetime path location ~desc (value, hist) inner astate
      | None ->
          astate )
  | _ ->
      astate


(* The destructor of [std::optional<T>] is trivial when [T] is trivially destructible, as it is when
   the optional is trivially copyable, the only case where [Basic.call_destructor] asks for this
   model. It runs no code but ends the lifetime of the contained object. *)
let trivial_destructor class_name FuncArg.{arg_payload= this} =
  Option.map
    (std_optional_value_type (Typ.mk_struct class_name))
    ~f:(fun contained : model ->
      fun {path; location} astate non_disj ->
       let astate =
         end_contained_lifetime path location ~desc:"std::optional::~optional()"
           (ValueOrigin.addr_hist this) contained astate
       in
       (Basic.ok_continue astate, non_disj) )


let forwarded_types ~in_place callee args =
  let formals =
    IRAttributes.load_formal_types callee |> fun xs -> List.drop xs (if in_place then 2 else 1)
  in
  if Int.equal (List.length formals) (List.length args) then formals
  else List.map args ~f:(fun arg -> arg.FuncArg.typ)


let forwarded_type typ =
  match typ.Typ.desc with
  | Tptr
      (({desc= Tptr _ | Tint _ | Tfloat _} as scalar), (Pk_lvalue_reference | Pk_rvalue_reference))
    ->
      scalar
  | _ ->
      typ


let can_construct_contained (model_data : model_data) (FuncArg.{typ} as arg) args ~desc =
  match get_template_arg typ with
  | None ->
      false
  | Some ({desc= Tstruct class_name} as contained_typ) ->
      let formals = forwarded_types ~in_place:false model_data.callee_procname args in
      let formals = List.map formals ~f:forwarded_type in
      let args = List.map2_exn args formals ~f:(fun arg typ -> {arg with FuncArg.typ}) in
      let arg = {arg with FuncArg.typ= Typ.mk_ptr contained_typ} in
      std_tag "unique_ptr" contained_typ
      && Option.is_some
           (PulseModelsSmartPointers.unique_ptr_constructor model_data.analysis_data.tenv arg args
              ~desc )
      || List.exists Typ.overloading_resolution ~f:(fun comparator ->
          List.exists (Tenv.find_cpp_constructor model_data.analysis_data.tenv class_name)
            ~f:(fun constructor ->
              List.equal comparator (IRAttributes.load_formal_types constructor) (arg.typ :: formals) ) )
      || Option.is_some
           (Basic.modelled_constructor model_data class_name (arg.typ :: formals) (arg :: args))
  | Some _ ->
      true


let construct_contained ?existing ?(in_place = false) (FuncArg.{typ; arg_payload= this} as arg) args
    ~desc : model =
 fun ({path; location; callee_procname} as model_data) astate non_disj ->
  let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
  let ( let<**> ) x f = bind_sat_result non_disj x f in
  match get_template_arg typ with
  | None ->
      assign_value (arg :: args) ~desc model_data astate non_disj
  | Some contained_typ ->
      let<**> astate, address =
        match existing with
        | Some address ->
            reuse_storage path location (ValueOrigin.addr_hist this) address astate
        | None ->
            Basic.alloc_value_address contained_typ ~desc model_data astate
      in
      let<*> astate, _ =
        write_value path location (ValueOrigin.addr_hist this) ~value:address ~engaged:true ~desc
          astate
      in
      let this_arg =
        {arg with FuncArg.typ= Typ.mk_ptr contained_typ; arg_payload= ValueOrigin.unknown address}
      in
      let outcomes, non_disj =
        if std_tag "optional" contained_typ then
          match args with
          | [] ->
              (assign_none ValueHistory.epoch this_arg.arg_payload ~desc model_data astate, non_disj)
          | [value] when std_tag "nullopt_t" value.FuncArg.typ ->
              (assign_none ValueHistory.epoch this_arg.arg_payload ~desc model_data astate, non_disj)
          | [value] ->
              assign_precise_value this_arg value ~desc model_data astate non_disj
          | _ ->
              assign_value (this_arg :: args) ~desc model_data astate non_disj
        else
          match contained_typ.desc with
          | Tstruct class_name -> (
              let formals = forwarded_types ~in_place callee_procname args in
              let<*> astate, formals, args =
                PulseResult.list_fold (List.zip_exn formals args) ~init:(astate, [], [])
                  ~f:(fun (astate, types, actuals) (formal, (actual : ValueOrigin.t FuncArg.t)) ->
                    match formal.Typ.desc with
                    | Tptr
                        ( ({desc= Tptr _ | Tint _ | Tfloat _} as scalar)
                        , (Pk_lvalue_reference | Pk_rvalue_reference) ) ->
                        let+ astate, value =
                          PulseOperations.eval_access path Read location
                            (ValueOrigin.addr_hist actual.arg_payload)
                            Dereference astate
                        in
                        ( astate
                        , scalar :: types
                        , {actual with typ= scalar; arg_payload= ValueOrigin.unknown value}
                          :: actuals )
                    | _ ->
                        Ok (astate, formal :: types, actual :: actuals) )
              in
              let actuals = this_arg.typ :: List.rev formals in
              let args = List.rev args in
              match
                PulseModelsSmartPointers.unique_ptr_constructor model_data.analysis_data.tenv
                  this_arg args ~desc
              with
              | Some constructor ->
                  (constructor model_data astate, non_disj)
              | None ->
                  Basic.call_constructor class_name actuals (this_arg :: args)
                    (Var (Ident.create_fresh Ident.kprimed))
                    model_data astate non_disj )
          | _ ->
              let initial =
                match args with
                | [] ->
                    let astate, zero = PulseArithmetic.absval_of_int astate IntLit.zero in
                    Ok (astate, (zero, ValueHistory.epoch))
                | value :: _ ->
                    let value_hist = ValueOrigin.addr_hist value.FuncArg.arg_payload in
                    if Typ.is_pointer value.FuncArg.typ then
                      PulseOperations.eval_access path Read location value_hist Dereference astate
                    else Ok (astate, value_hist)
              in
              let<*> astate, value = initial in
              let<*> astate =
                PulseOperations.write_deref path location ~ref:address ~obj:value astate
              in
              (Basic.ok_continue astate, non_disj)
      in
      let clear_exception astate =
        List.map (assign_none ValueHistory.epoch this ~desc model_data astate) ~f:(fun result ->
            PulseResult.map result ~f:(function
              | ContinueProgram astate ->
                  ExceptionRaised astate
              | state ->
                  state ) )
      in
      ( List.concat_map outcomes ~f:(function
          | Ok (ExceptionRaised astate) ->
              clear_exception astate
          | Recoverable (ExceptionRaised astate, errors) ->
              List.map (clear_exception astate) ~f:(PulseResult.append_errors errors)
          | result ->
              [result] )
      , non_disj )


let std_in_place arg args ~desc = construct_contained ~in_place:true arg args ~desc

let std_reset (FuncArg.{arg_payload= this} as arg) ~desc : model =
 fun model_data astate non_disj ->
  let known_engaged =
    post_fields (ValueOrigin.addr_hist this) astate
    |> Option.exists ~f:(fun (_, (flag, _)) -> is_known_engaged flag astate)
  in
  let supported = Option.exists (get_template_arg arg.typ) ~f:lifetime_supported in
  if not (known_engaged && supported) then
    (assign_none ValueHistory.epoch this ~desc model_data astate, non_disj)
  else
    let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
    let storage = fst (Option.value_exn (post_fields (ValueOrigin.addr_hist this) astate)) in
    let<*> astate =
      PulseOperations.write_field model_data.path model_data.location
        ~ref:(ValueOrigin.addr_hist this) storage_field ~obj:storage astate
    in
    let outcomes, non_disj = destruct arg ~desc model_data astate non_disj in
    ( List.concat_map outcomes ~f:(function
        | Ok (ContinueProgram astate) ->
            assign_none ValueHistory.epoch this ~desc model_data astate
        | Recoverable (ContinueProgram astate, errors) ->
            List.map
              (assign_none ValueHistory.epoch this ~desc model_data astate)
              ~f:(PulseResult.append_errors errors)
        | result ->
            [result] )
    , non_disj )


let std_emplace (FuncArg.{arg_payload= this; typ} as arg) args ~desc : model =
 fun ({path; location; analysis_data= {tenv}; dispatch_call_eval_args} as model_data) astate
     non_disj ->
  (* Resolve the constructor before replacing a class payload. The path below destroys the active
     object and renews its storage before construction; unresolved classes keep the approximation. *)
  if not (can_construct_contained model_data arg args ~desc) then
    (emplace this ~desc model_data astate, non_disj)
  else
    let known = post_fields (ValueOrigin.addr_hist this) astate in
    let active =
      Option.bind known ~f:(fun (value, (flag, _)) ->
          if is_known_engaged flag astate then Some value else None )
    in
    let saved = saved_storage (ValueOrigin.addr_hist this) astate in
    let existing = match active with Some _ -> active | None -> saved in
    let outcomes, non_disj =
      match (active, get_template_arg typ) with
      | Some value, Some {desc= Tstruct class_name} -> (
        match Tenv.find_cpp_destructor tenv class_name with
        | None ->
            (Basic.ok_continue astate, non_disj)
        | Some destructor ->
            (* Explicit-destructor postprocessing evaluates [exp], not [arg_payload]. Bind the
               contained object: retaining the optional's expression would destroy the optional
               itself, and renewing only the payload's storage could not clear that invalidation. *)
            let receiver_id = Ident.create_fresh Ident.kprimed in
            let astate = PulseOperations.write_id receiver_id value astate in
            let deleted =
              { FuncArg.typ= Typ.mk_ptr (Option.value_exn (get_template_arg typ))
              ; arg_payload= ValueOrigin.unknown value
              ; exp= Var receiver_id }
            in
            let outcomes, non_disj =
              dispatch_call_eval_args model_data.analysis_data path model_data.ret
                (Const (Cfun destructor)) [deleted] location CallFlags.default astate non_disj
                (Some destructor)
            in
            let forget_receiver (state : ExecutionDomain.t) =
              match state with
              | ContinueProgram astate ->
                  ContinueProgram (Stack.remove_vars [Var.of_id receiver_id] astate)
              | ExceptionRaised astate ->
                  ExceptionRaised (Stack.remove_vars [Var.of_id receiver_id] astate)
              | Stopped _ ->
                  state
            in
            ( List.map outcomes ~f:(fun result -> PulseResult.map result ~f:forget_receiver)
            , non_disj ) )
      | _ ->
          (Basic.ok_continue astate, non_disj)
    in
    List.fold outcomes ~init:([], non_disj) ~f:(fun (all, non_disj) result ->
        let more, non_disj =
          match result with
          | Ok (ContinueProgram astate) ->
              construct_contained ?existing arg args ~desc model_data astate non_disj
          | Recoverable (ContinueProgram astate, errors) ->
              let outcomes, non_disj =
                construct_contained ?existing arg args ~desc model_data astate non_disj
              in
              (List.map outcomes ~f:(PulseResult.append_errors errors), non_disj)
          | _ ->
              ([result], non_disj)
        in
        (all @ more, non_disj) )


let std_value optional ~desc : model_no_non_disj =
 fun ({path; location; analysis_data= {proc_desc}; call_flags} as model_data) astate ->
  let known_empty =
    post_fields (ValueOrigin.addr_hist optional) astate
    |> Option.exists ~f:(fun (_, (flag, _)) -> PulseArithmetic.is_known_zero astate flag)
  in
  if not (known_empty && call_flags.cf_optional_value_caught) then
    value optional ~desc model_data astate
  else
    let<*> astate =
      PulseOperations.check_addr_access path Read location (ValueOrigin.addr_hist optional) astate
    in
    let exception_addr = AbstractValue.mk_fresh () in
    let name =
      Typ.Name.Cpp.from_qual_name NoTemplate ~is_union:false
        (QualifiedCppName.of_list ["std"; "bad_optional_access"])
    in
    let astate =
      PulseArithmetic.and_dynamic_type_is_unsafe exception_addr (Typ.mk_struct name) location astate
    in
    let astate, ref =
      PulseOperations.eval_var path location (Procdesc.get_ret_var proc_desc) astate
    in
    let<*> astate =
      PulseOperations.write_deref path location ~ref
        ~obj:(exception_addr, Hist.single_call path location desc)
        astate
    in
    [Ok (ExceptionRaised astate)]


let matchers : matcher list =
  let open ProcnameDispatcher.Call in
  [ -"boost" &:: "optional" &:: "optional" <>$ capt_arg_payload
    $+ any_arg_of_typ (-"boost" &:: "none_t")
    $--> assign_none ValueHistory.epoch ~desc:"boost::optional::optional(=none_t)"
    |> with_non_disj
  ; -"boost" &:: "optional" &:: "optional" <>$ capt_arg_payload
    $--> assign_none ValueHistory.epoch ~desc:"boost::optional::optional()"
    |> with_non_disj
  ; -"boost" &:: "optional" &:: "optional" <>$ capt_arg
    $+ capt_arg_of_typ (-"boost" &:: "optional")
    $--> copy_assignment ~desc:"boost::optional::optional(boost::optional<Value> arg)"
  ; -"boost" &:: "optional" &:: "optional"
    &++> assign_value ~desc:"boost::optional::optional(Value arg)"
  ; -"boost" &:: "optional" &:: "operator=" $ capt_arg_payload
    $+ any_arg_of_typ (-"boost" &:: "none_t")
    $--> assign_none ValueHistory.epoch ~desc:"boost::optional::operator=(none_t)"
    |> with_non_disj
  ; -"boost" &:: "optional" &:: "operator=" $ capt_arg
    $+ capt_arg_of_typ (-"boost" &:: "optional")
    $--> copy_assignment ~desc:"boost::optional::operator=(boost::optional<Value> arg)"
  ; -"boost" &:: "optional" &:: "operator="
    &++> assign_value ~desc:"boost::optional::operator=(Value arg)"
  ; -"boost" &:: "optional" &:: "is_initialized" <>$ capt_arg_payload
    $+...$--> has_value ~desc:"boost::optional::is_initialized()"
    |> with_non_disj
    (* [boost::optional] declares neither of these: a call on an optional resolves to the base
       class it inherits them from, which the matchers above do not name. Since the constructor
       is modelled, the real fields of that base were never written, so running the real
       accessor would read uninitialised memory. Model them like the ones declared on the
       optional itself, so that the accessors agree with the constructor. [operator!] needs no
       matcher of its own: its body is [!this->is_initialized()], so it follows from this one. *)
  ; -"boost" &:: "optional_detail" &:: "tc_optional_base" &:: "is_initialized" <>$ capt_arg_payload
    $+...$--> has_value ~desc:"boost::optional::is_initialized()"
    |> with_non_disj
  ; -"boost" &:: "optional_detail" &:: "optional_base" &:: "is_initialized" <>$ capt_arg_payload
    $+...$--> has_value ~desc:"boost::optional::is_initialized()"
    |> with_non_disj
  ; -"boost" &:: "optional_detail" &:: "tc_optional_base" &:: "get_ptr" $ capt_arg_payload
    $+...$--> get_pointer ~desc:"boost::optional::get_ptr()"
    |> with_non_disj
  ; -"boost" &:: "optional_detail" &:: "optional_base" &:: "get_ptr" $ capt_arg_payload
    $+...$--> get_pointer ~desc:"boost::optional::get_ptr()"
    |> with_non_disj
  ; -"boost" &:: "optional" &:: "operator_bool" <>$ capt_arg_payload
    $+...$--> has_value ~desc:"boost::optional::operator_bool()"
    |> with_non_disj
  ; -"boost" &:: "optional" &:: "reset" <>$ capt_arg_payload
    $--> assign_none ValueHistory.epoch ~desc:"boost::optional::reset()"
    |> with_non_disj
  ; -"boost" &:: "optional" &:: "reset" &++> assign_value ~desc:"boost::optional::reset(Value arg)"
  ; -"boost" &:: "optional" &:: "get" <>$ capt_arg_payload
    $+...$--> value ~desc:"boost::optional::get()"
    |> with_non_disj
  ; -"boost" &:: "optional" &:: "value" <>$ capt_arg_payload
    $+...$--> value ~desc:"boost::optional::value()"
    |> with_non_disj
  ; -"boost" &:: "optional" &:: "operator*" <>$ capt_arg_payload
    $+...$--> value ~desc:"boost::optional::operator*()"
    |> with_non_disj
  ; -"boost" &:: "optional" &:: "operator->" <>$ capt_arg_payload
    $+...$--> value ~desc:"boost::optional::operator->()"
    |> with_non_disj
  ; -"boost" &:: "optional" &:: "get_ptr" $ capt_arg_payload
    $+...$--> get_pointer ~desc:"boost::optional::get_ptr()"
    |> with_non_disj
  ; -"boost" &:: "optional" &:: "get_value_or" $ capt_arg_payload $+ capt_arg_payload
    $+...$--> value_or ~desc:"boost::optional::get_value_or()"
    |> with_non_disj
  ; -"boost" &:: "optional" &:: "~optional" $ capt_arg
    $--> destruct ~desc:"boost::optional::~optional()"
  ; -"folly" &:: "Optional" &:: "Optional" <>$ capt_arg_payload
    $+ any_arg_of_typ (-"folly" &:: "None")
    $--> assign_none ValueHistory.epoch ~desc:"folly::Optional::Optional(=None)"
    |> with_non_disj
  ; -"folly" &:: "Optional" &:: "Optional" <>$ capt_arg_payload
    $--> assign_none ValueHistory.epoch ~desc:"folly::Optional::Optional()"
    |> with_non_disj
  ; -"folly" &:: "Optional" &:: "Optional" <>$ capt_arg
    $+ capt_arg_of_typ (-"folly" &:: "Optional")
    $--> copy_assignment ~desc:"folly::Optional::Optional(folly::Optional<Value> arg)"
  ; -"folly" &:: "Optional" &:: "Optional"
    &++> assign_value ~desc:"folly::Optional::Optional(Value arg)"
  ; -"folly" &:: "Optional" &:: "assign" <>$ capt_arg_payload
    $+ any_arg_of_typ (-"folly" &:: "None")
    $--> assign_none ValueHistory.epoch ~desc:"folly::Optional::assign(=None)"
    |> with_non_disj
  ; -"folly" &:: "Optional" &:: "assign" <>$ capt_arg
    $+ capt_arg_of_typ (-"folly" &:: "Optional")
    $--> copy_assignment ~desc:"folly::Optional::assign(folly::Optional<Value> arg)"
  ; -"folly" &:: "Optional" &:: "assign"
    &++> assign_value ~desc:"folly::Optional::assign(Value arg)"
  ; -"folly" &:: "Optional" &:: "emplace" $ capt_arg_payload
    $+...$--> emplace ~desc:"folly::Optional::emplace()"
    |> with_non_disj
  ; -"folly" &:: "Optional" &:: "has_value" <>$ capt_arg_payload
    $+...$--> has_value ~desc:"folly::Optional::has_value()"
    |> with_non_disj
  ; -"folly" &:: "Optional" &:: "reset" <>$ capt_arg_payload
    $+...$--> assign_none ValueHistory.epoch ~desc:"folly::Optional::reset()"
    |> with_non_disj
  ; -"folly" &:: "Optional" &:: "value" <>$ capt_arg_payload
    $+...$--> value ~desc:"folly::Optional::value()"
    |> with_non_disj
  ; -"folly" &:: "Optional" &:: "operator*" <>$ capt_arg_payload
    $+...$--> value ~desc:"folly::Optional::operator*()"
    |> with_non_disj
  ; -"folly" &:: "Optional" &:: "operator->" <>$ capt_arg_payload
    $+...$--> value ~desc:"folly::Optional::operator->()"
    |> with_non_disj
  ; -"folly" &:: "Optional" &:: "get_pointer" $ capt_arg_payload
    $+...$--> get_pointer ~desc:"folly::Optional::get_pointer()"
    |> with_non_disj
  ; -"folly" &:: "Optional" &:: "value_or" $ capt_arg_payload $+ capt_arg_payload
    $+...$--> value_or ~desc:"folly::Optional::value_or()"
    |> with_non_disj
  ; -"folly" &:: "Optional" &:: "~Optional" $ capt_arg
    $--> destruct ~desc:"folly::Optional::~Optional()"
  ; -"std" &:: "optional" &:: "optional" $ capt_arg_payload
    $+ any_arg_of_typ (-"std" &:: "nullopt_t")
    $--> assign_none ValueHistory.epoch ~desc:"std::optional::optional(=nullopt)"
    |> with_non_disj
  ; -"std" &:: "optional" &:: "optional" $ capt_arg_payload
    $--> assign_none ValueHistory.epoch ~desc:"std::optional::optional()"
    |> with_non_disj
  ; -"std" &:: "optional" &:: "optional" $ capt_arg
    $+ capt_arg_of_typ (-"std" &:: "optional")
    $--> copy_assignment ~desc:"std::optional::optional(std::optional<Value> arg)"
  ; -"std" &:: "optional" &:: "optional" $ capt_arg
    $+ any_arg_of_typ (-"std" &:: "in_place_t")
    $++$--> std_in_place ~desc:"std::optional::optional(in_place)"
  ; -"std" &:: "optional" &:: "optional"
    &++> assign_value ~desc:"std::optional::optional(Value arg)"
  ; -"std" &:: "optional" &:: "operator=" $ capt_arg_payload
    $+ any_arg_of_typ (-"std" &:: "nullopt_t")
    $--> assign_none ValueHistory.epoch ~desc:"std::optional::operator=(nullopt_t)"
    |> with_non_disj
  ; -"std" &:: "optional" &:: "operator=" $ capt_arg
    $+ capt_arg_of_typ (-"std" &:: "optional")
    $--> copy_assignment ~desc:"std::optional::operator=(std::optional<Value> arg)"
  ; -"std" &:: "optional" &:: "operator="
    &++> assign_value ~desc:"std::optional::operator=(Value arg)"
  ; -"std" &:: "optional" &:: "emplace" $ capt_arg
    $++$--> std_emplace ~desc:"std::optional::emplace()"
  ; -"std" &:: "optional" &:: "has_value" <>$ capt_arg_payload
    $+...$--> has_value ~desc:"std::optional::has_value()"
    |> with_non_disj
  ; -"std" &:: "__optional_storage_base" &:: "has_value" $ capt_arg_payload
    $+...$--> has_value ~desc:"std::optional::has_value()"
    |> with_non_disj
  ; -"std" &:: "optional" &:: "operator_bool" <>$ capt_arg_payload
    $+...$--> has_value ~desc:"std::optional::operator_bool()"
    |> with_non_disj
  ; -"std" &:: "optional" &:: "reset" <>$ capt_arg
    $+...$--> std_reset ~desc:"std::optional::reset()"
  ; (* libc++ brings [reset] into [std::optional] from this base class with a using-declaration *)
    -"std" &:: "__optional_destruct_base" &:: "reset" <>$ capt_arg
    $+...$--> std_reset ~desc:"std::optional::reset()"
  ; -"std" &:: "optional" &:: "value" <>$ capt_arg_payload
    $+...$--> std_value ~desc:"std::optional::value()"
    |> with_non_disj
  ; -"std" &:: "optional" &:: "operator*" <>$ capt_arg_payload
    $+...$--> value ~desc:"std::optional::operator*()"
    |> with_non_disj
  ; -"std" &:: "optional" &:: "operator->" <>$ capt_arg_payload
    $+...$--> value ~desc:"std::optional::operator->()"
    |> with_non_disj
  ; -"std" &:: "optional" &:: "value_or" $ capt_arg_payload $+ capt_arg_payload
    $--> value_or ~desc:"std::optional::value_or()"
    |> with_non_disj
  ; -"std" &:: "optional" &:: "value_or" $ capt_arg_payload $+ capt_arg_payload $+ capt_arg
    $--> value_or_obj ~desc:"std::optional::value_or()"
    |> with_non_disj
  ; -"std" &:: "optional" &:: "~optional" $ capt_arg
    $--> destruct ~desc:"std::optional::~optional()" ]
