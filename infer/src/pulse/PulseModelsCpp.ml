(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module IRAttributes = Attributes
module L = Logging
open PulseBasicInterface
open PulseDomainInterface
open PulseOperationResult.Import
open PulseModelsImport
module GenericArrayBackedCollection = PulseModelsGenericArrayBackedCollection

(* NOTE: The semantic models do not check overflow for now. *)
let binop_overflow_common binop (x, x_hist) (y, y_hist) res : model_no_non_disj =
 fun {path; location} astate ->
  let bop_addr = AbstractValue.mk_fresh () in
  let<**> astate, bop_addr = PulseArithmetic.eval_binop_absval bop_addr binop x y astate in
  let hist = Hist.binop binop x_hist y_hist in
  let<+> astate = PulseOperations.write_deref path location ~ref:res ~obj:(bop_addr, hist) astate in
  astate


let add_overflow = binop_overflow_common (PlusA None)

let mul_overflow = binop_overflow_common (Mult None)

let sub_overflow = binop_overflow_common (MinusA None)

let delete deleted_arg : model =
 fun model_data astate -> Basic.free_or_delete `Delete CppDelete deleted_arg model_data astate


(* NOTE: [new\[\]] is not yet modelled as allocating an array of objects hence why this model
   deletes only the root address *)
let delete_array deleted_arg : model =
 fun model_data astate -> Basic.free_or_delete `Delete CppDeleteArray deleted_arg model_data astate


let new_ type_exp =
  let open PulseModelsDSL.Syntax in
  start_named_model "new" @@ fun () -> new_ type_exp >>= assign_ret


(* TODO: actually allocate an array  *)
let new_array type_name : model_no_non_disj =
 fun model_data astate ->
  let<++> astate =
    (* Java, Hack and C++ [new\[\]] share the same builtin *)
    let pdesc = Procdesc.get_proc_name model_data.analysis_data.proc_desc in
    if Procname.is_java pdesc || Procname.is_hack pdesc || Procname.is_python pdesc then
      Basic.alloc_no_leak_not_null ~initialize:true (Some type_name) ~desc:"new[]" model_data astate
    else
      (* C++ *)
      Basic.alloc_not_null ~initialize:true ~desc:"new[]" CppNewArray (Some type_name) model_data
        astate
  in
  astate


(** [actuals] are the size of the object followed by the placement arguments of the new-expression.
    The frontend does not call the [operator new] that the new-expression selects, so the object is
    only known to be constructed in place when exactly one placement argument is a [void*], as in
    [new (buf) T]. [cf_return_null_checked] is set when the allocation function may return null. *)
let placement_new =
  let std_nothrow_t_matcher = QualifiedCppName.Match.of_fuzzy_qual_names ["std::nothrow_t"] in
  let is_nothrow_t {FuncArg.typ} =
    match typ.Typ.desc with
    | Tstruct (CppClass {name}) ->
        QualifiedCppName.Match.match_qualifiers std_nothrow_t_matcher name
    | _ ->
        false
  in
  let placement_new_no_alloc ~null_checked actuals : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location "<placement new>()" in
    match List.filter actuals ~f:(fun {FuncArg.typ} -> Typ.is_pointer_to_void typ) with
    | [{FuncArg.arg_payload= address, hist}] ->
        let astate = PulseOperations.write_id ret_id (address, Hist.add_event event hist) astate in
        (* [new (p) T] reuses the storage at [p]: a new object's lifetime begins there, so a
           destructor that ended the PREVIOUS object's lifetime no longer invalidates it. Without
           this the new object's own constructor reads as a use-after-delete -- the
           destroy-then-reconstruct idiom (unifex manual_lifetime, union active-member switches). *)
        let astate = Basic.begin_cpp_lifetime_in_storage address astate in
        (* Under a null check, an unknown storage is assumed not to be null, or the initialization
           would be skipped. Without one, constraining a storage parameter would make callers that
           pass null infeasible instead of reporting the dereference in the constructor. *)
        if null_checked && not (PulseArithmetic.is_known_zero astate address) then
          let<++> astate = PulseArithmetic.and_positive address astate in
          astate
        else Basic.ok_continue astate
    | _ when null_checked && List.exists actuals ~f:is_nothrow_t ->
        (* a non-throwing allocation that may return null, e.g. with an explicit alignment *)
        PulseOperations.havoc_id ret_id (Hist.single_event event) astate |> Basic.ok_continue
    | _ ->
        (* assume that the allocation function succeeds *)
        let ret_addr = AbstractValue.mk_fresh () in
        let<++> astate = PulseArithmetic.and_positive ret_addr astate in
        PulseOperations.write_id ret_id (ret_addr, Hist.single_event event) astate
  in
  fun actuals ({call_flags} as model_data) astate ->
    let null_checked = call_flags.CallFlags.cf_return_null_checked in
    match (actuals : _ FuncArg.t list) with
    | [{exp= size_exp}; nothrow] when null_checked && is_nothrow_t nothrow ->
        let allocator, desc =
          match (size_exp : Exp.t) with
          | BinOp (Mult _, Sizeof _, _) ->
              (Attribute.CppNewArray, "new[](std::nothrow)")
          | _ ->
              (Attribute.CppNew, "new(std::nothrow)")
        in
        PulseModelsC.alloc_common ~null_case:(not Config.pulse_unsafe_malloc) ~initialize:true ~desc
          allocator (Some size_exp) model_data astate
    | _ ->
        lift_model (placement_new_no_alloc ~null_checked actuals) model_data astate


let infer_structured_binding var {FuncArg.exp= arg; arg_payload} _ astate =
  let astate =
    match (var, arg) with
    | Exp.Lvar pvar, Var arg ->
        AbductiveDomain.Stack.remove_vars [Var.of_id arg] astate
        |> AbductiveDomain.Stack.add (Var.of_pvar pvar) (ValueOrigin.unknown arg_payload)
    | _ ->
        L.internal_error "Unexpected arguments for c17_structured_binding: %a, %a@\n" Exp.pp var
          Exp.pp arg ;
        astate
  in
  Basic.ok_continue astate


module AtomicInteger = struct
  let internal_int =
    Fieldname.make
      (Typ.CStruct (QualifiedCppName.of_list ["std"; "atomic"]))
      "__infer_model_backing_int"


  let load_backing_int path location this astate =
    let* astate, obj = PulseOperations.eval_access path Read location this Dereference astate in
    let* astate, int_addr =
      PulseOperations.eval_access path Read location obj (FieldAccess internal_int) astate
    in
    let+ astate, int_val =
      PulseOperations.eval_access path Read location int_addr Dereference astate
    in
    (astate, int_addr, int_val)


  let constructor this_address init_value : model_no_non_disj =
   fun {path; location} astate ->
    let this =
      (AbstractValue.mk_fresh (), Hist.single_call path location "std::atomic::atomic()")
    in
    let<*> astate, int_field =
      PulseOperations.eval_access path Write location this (FieldAccess internal_int) astate
    in
    let<*> astate =
      PulseOperations.write_deref path location ~ref:int_field ~obj:init_value astate
    in
    let<+> astate = PulseOperations.write_deref path location ~ref:this_address ~obj:this astate in
    astate


  let arith_bop path prepost location event ret_id bop this operand astate =
    let=* astate, int_addr, (old_int, old_hist) = load_backing_int path location this astate in
    let hist = Hist.add_event event old_hist in
    let bop_addr = AbstractValue.mk_fresh () in
    let+* astate, bop_addr =
      PulseArithmetic.eval_binop bop_addr bop (AbstractValueOperand old_int) operand astate
    in
    let+ astate =
      PulseOperations.write_deref path location ~ref:int_addr ~obj:(bop_addr, hist) astate
    in
    let ret_int = match prepost with `Pre -> bop_addr | `Post -> old_int in
    PulseOperations.write_id ret_id (ret_int, hist) astate


  let fetch_add this (increment, _) _memory_ordering : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location "std::atomic::fetch_add()" in
    let<++> astate =
      arith_bop path `Post location event ret_id (PlusA None) this (AbstractValueOperand increment)
        astate
    in
    astate


  let fetch_sub this (increment, _) _memory_ordering : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location "std::atomic::fetch_sub()" in
    let<++> astate =
      arith_bop path `Post location event ret_id (MinusA None) this (AbstractValueOperand increment)
        astate
    in
    astate


  let operator_plus_plus_pre this : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location "std::atomic::operator++()" in
    let<++> astate =
      arith_bop path `Pre location event ret_id (PlusA None) this (ConstOperand (Cint IntLit.one))
        astate
    in
    astate


  let operator_plus_plus_post this _int : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location "std::atomic<T>::operator++(T)" in
    let<++> astate =
      arith_bop path `Post location event ret_id (PlusA None) this (ConstOperand (Cint IntLit.one))
        astate
    in
    astate


  let operator_minus_minus_pre this : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location "std::atomic::operator--()" in
    let<++> astate =
      arith_bop path `Pre location event ret_id (MinusA None) this (ConstOperand (Cint IntLit.one))
        astate
    in
    astate


  let operator_minus_minus_post this _int : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location "std::atomic<T>::operator--(T)" in
    let<++> astate =
      arith_bop path `Post location event ret_id (MinusA None) this (ConstOperand (Cint IntLit.one))
        astate
    in
    astate


  let load_instr model_desc this _memory_ordering_opt : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let<+> astate, _int_addr, (int, hist) = load_backing_int path location this astate in
    PulseOperations.write_id ret_id (int, Hist.add_call path location model_desc hist) astate


  let load this memory_ordering_opt = load_instr "std::atomic<T>::load()" this memory_ordering_opt

  let operator_t this memory_ordering_opt =
    load_instr "std::atomic<T>::operator_T()" this memory_ordering_opt


  let store_backing_int ({PathContext.timestamp} as path) location this_address new_value astate =
    let* astate, this =
      PulseOperations.eval_access path Read location this_address Dereference astate
    in
    let astate =
      AddressAttributes.add_one (fst this_address)
        (WrittenTo (timestamp, Trace.Immediate {location; history= ValueHistory.epoch}))
        astate
    in
    let* astate, int_field =
      PulseOperations.eval_access path Write location this (FieldAccess internal_int) astate
    in
    PulseOperations.write_deref path location ~ref:int_field ~obj:new_value astate


  let store this_address (new_value, new_hist) _memory_ordering : model_no_non_disj =
   fun {path; location} astate ->
    let<+> astate =
      store_backing_int path location this_address
        (new_value, Hist.add_call path location "std::atomic::store()" new_hist)
        astate
    in
    astate


  let exchange this_address (new_value, new_hist) _memory_ordering : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location "std::atomic::exchange()" in
    let<*> astate, _int_addr, (old_int, old_hist) =
      load_backing_int path location this_address astate
    in
    let<+> astate =
      store_backing_int path location this_address (new_value, Hist.add_event event new_hist) astate
    in
    PulseOperations.write_id ret_id (old_int, Hist.add_event event old_hist) astate
end

(* Model bookkeeping must not look like a write by the program: [Memory.add_edge] marks its
   source as written, which makes a read-only character access appear to modify a copied string. *)
let set_buffer_edge (buffer, _) access value astate =
  let edges =
    Memory.fold_edges buffer astate ~init:UnsafeMemory.Edges.empty ~f:(fun edges (access, value) ->
        UnsafeMemory.Edges.add access value edges )
    |> UnsafeMemory.Edges.add access value
  in
  AbductiveDomain.set_post_edges buffer edges astate


(** the address of the element at [index] of the buffer [data], kept reachable from [data] so that
    invalidating the buffer invalidates the derived pointers too *)
let buffer_offset ~desc data index : PulseModelsDSL.aval PulseModelsDSL.model_monad =
  let open PulseModelsDSL.Syntax in
  let* {path; location} = get_data in
  exec_partial_operation (fun astate ->
      let astate, element = Memory.eval_edge data (ArrayAccess (StdTyp.void, fst index)) astate in
      let++ astate, address =
        PulseArithmetic.eval_binop (fst element) PlusPI
          (AbstractValueOperand (fst data))
          (AbstractValueOperand (fst index))
          astate
      in
      let element = (address, Hist.add_call path location desc (snd data)) in
      let astate =
        AddressAttributes.find_opt `Post (fst data) astate
        |> Option.bind ~f:Attributes.get_invalid
        |> Option.value_map ~default:astate ~f:(fun (cause, trace) ->
            AddressAttributes.add_one address (Invalid (cause, trace)) astate )
      in
      (set_buffer_edge data (ArrayAccess (StdTyp.void, fst index)) element astate, element) )


module BasicString = struct
  let store_contents_uncertainty this unknown : unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    exec_command (fun astate ->
        (* A scalar marker shared with another object's marker must not make the objects
           alias. Ownership checks stop at dereferences, so give each string its own cell. *)
        let cell =
          Memory.find_edge_opt (fst this) (FieldAccess ModeledField.string_contents_unknown) astate
          |> Option.value ~default:(AbstractValue.mk_fresh (), snd this)
        in
        let astate = set_buffer_edge cell Dereference unknown astate in
        set_buffer_edge this (FieldAccess ModeledField.string_contents_unknown) cell astate )


  let unknown_contents this : unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* unknown = int 1 in
    store_contents_uncertainty this unknown


  (* Derived data pointers stay reachable from the buffer cell, without sharing the character
     contents of independently owned strings. *)
  let invalidate_offsets path location cause buffer astate =
    let rec visit seen buffer astate =
      Memory.fold_edges (fst buffer) astate ~init:(seen, astate)
        ~f:(fun (seen, astate) (access, child) ->
          match access with
          | ArrayAccess _ when not (AbstractValue.Set.mem (fst child) seen) ->
              let seen = AbstractValue.Set.add (fst child) seen in
              let astate =
                PulseOperations.invalidate path
                  (MemoryAccess {pointer= buffer; access; hist_obj_default= snd child})
                  location cause child astate
              in
              visit seen child astate
          | _ ->
              (seen, astate) )
    in
    visit (AbstractValue.Set.singleton (fst buffer)) buffer astate |> snd


  let offset data index = buffer_offset ~desc:"string buffer offset" data index

  let constructor_from_constant_dsl ?(immutable = false) (this, this_hist) init_hist :
      unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* this_hist' = add_model_call this_hist in
    store_field ~ref:(this, this_hist') ModeledField.internal_string init_hist
    @@>
    let* s_opt = as_constant_string init_hist in
    let* len =
      exec_operation (fun astate ->
          match s_opt with
          | Some s ->
              let astate, len =
                String.length s |> IntLit.of_int |> PulseArithmetic.absval_of_int astate
              in
              (len, astate)
          | None ->
              (AbstractValue.mk_fresh_restricted (), astate) )
    in
    write_field ~ref:(this, this_hist') ModeledField.string_length (len, snd init_hist)
    @@> let* unknown = int (if immutable then 0 else 1) in
        store_contents_uncertainty (this, this_hist') unknown


  (** constructor from constant string *)
  let constructor_from_constant ~desc this_hist (init : _ FuncArg.t) : model =
    let open PulseModelsDSL.Syntax in
    let rec immutable = function
      | Exp.Cast (_, exp) ->
          immutable exp
      | Exp.Const (Cstr _) ->
          true
      | _ ->
          false
    in
    start_named_model desc
    @@ fun () ->
    let* {callee_procname} = get_data in
    let full_string =
      match IRAttributes.load_formal_types callee_procname with
      | [_; _] ->
          true
      | [_; _; alloc] -> (
          let open ProcnameDispatcher.TypName in
          let allocator = make_dispatcher [-"std" &:: "allocator" &::.*--> ()] in
          let alloc = match alloc.Typ.desc with Tptr (typ, _) -> typ | _ -> alloc in
          match Typ.name alloc with
          | Some name ->
              Option.is_some (allocator () name)
          | None ->
              false )
      | _ ->
          false
    in
    (* Count and iterator-range overloads do not denote the whole literal. *)
    constructor_from_constant_dsl
      ~immutable:(full_string && immutable init.FuncArg.exp)
      this_hist init.FuncArg.arg_payload


  let default_constructor ~desc this_hist : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* init_hist = string "" in
    constructor_from_constant_dsl ~immutable:true this_hist init_hist


  let fill_constructor ~desc this_hist length : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* contents = fresh () in
    store_field ~ref:this_hist ModeledField.internal_string contents
    @@> write_field ~ref:this_hist ModeledField.string_length length
    @@> let* unknown = int 0 in
        store_contents_uncertainty this_hist unknown


  let copy_constructor_dsl (this, hist) src_hist : unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* this_hist = add_model_call hist in
    let* src_string = load_access src_hist (FieldAccess ModeledField.internal_string) in
    let* src_length = access Read src_hist (FieldAccess ModeledField.string_length) in
    let* unknown =
      load_access ~no_access:true src_hist (FieldAccess ModeledField.string_contents_unknown)
    in
    store_field ~ref:(this, this_hist) ModeledField.internal_string src_string
    @@> write_field ~ref:(this, this_hist) ModeledField.string_length src_length
    @@> store_contents_uncertainty (this, this_hist) unknown


  let copy_constructor ~desc this_hist src_hist : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* {callee_procname} = get_data in
    let exact_copy_or_move =
      Option.exists (IRAttributes.load callee_procname) ~f:(fun (attrs : ProcAttributes.t) ->
          attrs.is_cpp_copy_ctor || attrs.is_cpp_move_ctor )
    in
    let may_move =
      match IRAttributes.load_formal_types callee_procname with
      | _ :: source :: _ ->
          Typ.is_rvalue_reference source && not (Typ.is_pointer_to_const source)
      | _ ->
          true
    in
    copy_constructor_dsl this_hist src_hist
    @@> (if exact_copy_or_move then ret () else unknown_contents this_hist)
    @@> if may_move then unknown_contents src_hist else ret ()


  let data ((this, hist) as this_hist) ~desc : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* this_string, this_string_hist =
      access Read this_hist (FieldAccess ModeledField.internal_string)
    in
    let* () = unknown_contents this_hist in
    let* ret_hist = add_model_call this_string_hist in
    exec_command
      (AbductiveDomain.AddressAttributes.add_one this_string
         (PropagateTaintFrom (InternalModel, [{v= this; history= hist}])) )
    @@> assign_ret (this_string, ret_hist)


  let iterator_common ((this, hist) as this_hist) ((iter, _) as iter_hist) :
      (PulseModelsDSL.aval * PulseModelsDSL.aval) PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* () = unknown_contents this_hist in
    let* backing_ptr = access Read iter_hist (FieldAccess GenericArrayBackedCollection.field) in
    let* internal_string =
      load_access ~deref:false this_hist (FieldAccess ModeledField.internal_string)
    in
    exec_command
      (AbductiveDomain.AddressAttributes.add_one iter
         (PropagateTaintFrom (InternalModel, [{v= this; history= hist}])) )
    @@> ret (backing_ptr, internal_string)


  let begin_ this_hist iter_hist ~desc : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* backing_ptr, (string, hist) = iterator_common this_hist iter_hist in
    let* hist' = add_model_call hist in
    store ~ref:backing_ptr (string, hist')


  let end_ this_hist iter_hist ~desc : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* {path; location} = get_data in
    let* backing_ptr, string_hist = iterator_common this_hist iter_hist in
    let* last, hist =
      exec_partial_operation (fun astate ->
          Sat
            (GenericArrayBackedCollection.eval_pointer_to_last_element path location string_hist
               astate ) )
    in
    let* hist' = add_model_call hist in
    store ~ref:backing_ptr (last, hist')


  let destructor this_hist : model =
    let open PulseModelsDSL.Syntax in
    start_named_model "std::basic_string::~basic_string()"
    @@ fun () ->
    let* {path; location} = get_data in
    let call_event = Hist.call_event path location "std::basic_string::~basic_string()" in
    let* string_addr, string_hist =
      access Read this_hist (FieldAccess ModeledField.internal_string)
    in
    let string_hist = Hist.add_event call_event string_hist in
    exec_partial_command (fun astate ->
        let astate = invalidate_offsets path location CppDelete (string_addr, string_hist) astate in
        Sat
          (PulseOperations.check_and_invalidate path
             (MemoryAccess
                { pointer= this_hist
                ; access= FieldAccess ModeledField.internal_string
                ; hist_obj_default= string_hist } )
             location CppDelete (string_addr, string_hist) astate ) )


  (** Mutating member functions may reallocate the buffer, so the buffer returned by [data()] or
      [c_str()] before the call is invalidated and replaced by a fresh one. The call is otherwise
      treated as unknown, also for taint (see [PulseTaintOperations]), except that the overloads
      returning [basic_string&] return the receiver. *)
  let mutator string_f ({FuncArg.arg_payload= this} as this_arg) args : model_no_non_disj =
   fun {path; callee_procname; analysis_data= {tenv}; location; ret} astate ->
    let internal_string = PulseOperations.ModeledField.internal_string in
    let new_buffer =
      let desc = Format.asprintf "%a()" Invalidation.pp_std_string_function string_f in
      (AbstractValue.mk_fresh (), Hist.single_call path location desc)
    in
    let<*> astate =
      let* astate, buffer =
        PulseOperations.eval_access path NoAccess location this (FieldAccess internal_string) astate
      in
      let astate = invalidate_offsets path location (StdString string_f) buffer astate in
      PulseOperations.invalidate_access path location (StdString string_f) this
        (FieldAccess internal_string) astate
      |> PulseOperations.write_field path location ~ref:this internal_string ~obj:new_buffer
    in
    let actuals =
      List.map (this_arg :: args) ~f:(fun {FuncArg.arg_payload; typ} -> (arg_payload, typ))
    in
    let attrs_opt = IRAttributes.load callee_procname in
    let formals_opt = Option.map attrs_opt ~f:ProcAttributes.get_pvar_formals in
    let returns_this =
      match attrs_opt with
      | Some {ProcAttributes.ret_type= {desc= Tptr ({desc= Tstruct ret_class}, _)}} ->
          Option.exists (Procname.get_class_type_name callee_procname) ~f:(Typ.Name.equal ret_class)
      | _ ->
          false
    in
    let<++> astate =
      PulseCallOperations.unknown_call tenv path location
        (SkippedKnownCall (callee_procname, CallEvent.NoSummary))
        (Some callee_procname) ~ret ~actuals ~formals_opt astate
    in
    if returns_this then PulseOperations.write_id (fst ret) this astate else astate


  let empty this_hist : model =
    let open PulseModelsDSL.Syntax in
    start_named_model "std::basic_string::empty()"
    @@ fun () ->
    let* len = access Read this_hist (FieldAccess ModeledField.string_length) in
    let* string = load_access this_hist (FieldAccess ModeledField.internal_string) in
    let* ret_hist = add_model_call (snd string) in
    disj
      [ prune_eq_zero len @@> prune_eq_string string "" @@> assign_ret @= int ~hist:ret_hist 1
      ; prune_positive len @@> prune_ne_string string "" @@> assign_ret @= int ~hist:ret_hist 0 ]


  let length this_hist : model =
    let open PulseModelsDSL.Syntax in
    start_named_model "std::basic_string::length()"
    @@ fun () ->
    let* {path; location} = get_data in
    let event = Hist.call_event path location "std::basic_string::length()" in
    let* length, hist = access Read this_hist (FieldAccess ModeledField.string_length) in
    assign_ret (length, Hist.add_event event hist)


  let size this : model =
   fun ({path; location; ret= ret_id, _} as model_data) astate non_disj ->
    let known_length =
      Memory.find_edge_opt (fst this) (FieldAccess PulseOperations.ModeledField.string_length)
        astate
      |> Option.exists ~f:(fun (length, _) ->
          Option.is_some (PulseArithmetic.as_constant_q astate length) )
    in
    if known_length then
      let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
      let<*> astate, (length, hist) =
        PulseOperations.eval_access path Read location this
          (FieldAccess PulseOperations.ModeledField.string_length) astate
      in
      ( Basic.ok_continue
          (PulseOperations.write_id ret_id
             (length, Hist.add_call path location "std::basic_string::size()" hist)
             astate )
      , non_disj )
    else lift_model (Basic.nondet ~desc:"std::basic_string::size") model_data astate non_disj


  let address ~desc this index : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* buffer = access Read this (FieldAccess ModeledField.internal_string) in
    (* A character reference may subsequently be written, including through a cast. The
       buffer remains the same, but its old content token cannot prove later equality. *)
    unknown_contents this
    @@> let* element = offset buffer index in
        assign_ret element
end

let string_equal lhs rhs : model =
  let open PulseModelsDSL.Syntax in
  start_named_model "std::basic_string equality"
  @@ fun () ->
  let* left = load_access lhs (FieldAccess ModeledField.internal_string) in
  let* right = load_access rhs (FieldAccess ModeledField.internal_string) in
  let* left_length = access Read lhs (FieldAccess ModeledField.string_length) in
  let* right_length = access Read rhs (FieldAccess ModeledField.string_length) in
  let* left_unknown =
    load_access ~no_access:true lhs (FieldAccess ModeledField.string_contents_unknown)
  in
  let* right_unknown =
    load_access ~no_access:true rhs (FieldAccess ModeledField.string_contents_unknown)
  in
  let* same = binop Eq left right in
  let* same_length = binop Eq left_length right_length in
  let* left_stable = binop_int Eq left_unknown IntLit.zero in
  let* right_stable = binop_int Eq right_unknown IntLit.zero in
  let* proof = binop LAnd same same_length in
  let* proof = binop LAnd proof left_stable in
  let* proof = binop LAnd proof right_stable in
  let* opaque_effects = exec_operation (fun astate -> (astate.unknown_values, astate)) in
  let* proof = if opaque_effects then int 0 else ret proof in
  (* Identical content tokens and lengths prove equality. Distinct tokens can still denote
     equal strings, so equality remains possible in that case. *)
  disj
    [ prune_eq left_length right_length @@> int 1 >>= assign_ret
    ; prune_eq_zero proof @@> int 0 >>= assign_ret ]


(** A [std::basic_string_view] keeps the string value and length of what it views like [BasicString]
    does, and in [data_field] the pointer returned by [data()]: the viewed [char*] or the buffer of
    the viewed [std::basic_string]. Copies of a view share that pointer, so they see the
    invalidation of the viewed buffer. *)
module BasicStringView = struct
  let supports callee =
    match Procname.get_class_type_name callee with
    | Some (CppClass {template_spec_info= Template {args= [TType char; TType traits]}})
      when Typ.equal char StdTyp.char -> (
      match traits.Typ.desc with
      | Tstruct (CppClass {name; template_spec_info= Template {args= [TType trait_char]}}) ->
          String.is_prefix (QualifiedCppName.to_qual_string name) ~prefix:"std::"
          && Option.exists (QualifiedCppName.extract_last name) ~f:(fun (last, _) ->
              String.equal
                (String.lsplit2 last ~on:'<' |> Option.value_map ~default:last ~f:fst)
                "char_traits" )
          && Typ.equal trait_char char
      | _ ->
          false )
    | _ ->
        false


  let data_field = Fieldname.make PulseOperations.pulse_model_type "__infer_model_string_view_data"

  let lifetime_field =
    Fieldname.make PulseOperations.pulse_model_type "__infer_model_string_view_lifetime"


  let store_data this_hist (data, data_hist) : unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* data_hist = add_model_call data_hist in
    store_field ~ref:this_hist data_field (data, data_hist)
    @@> store_field ~ref:this_hist lifetime_field (data, data_hist)


  let default_constructor ~desc this_hist : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* zero = int 0 in
    write_field ~ref:this_hist ModeledField.string_length zero @@> store_data this_hist zero


  let constructor_from_char_ptr ~desc this_hist ptr_hist : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    BasicString.constructor_from_constant_dsl this_hist ptr_hist @@> store_data this_hist ptr_hist


  (** [basic_string_view(const char* s, size_t count)] and the C++20 iterator-pair constructor *)
  let constructor_from_char_ptr_and_size ~desc ((this, hist) as this_hist) ptr_hist
      (size_arg : PulseModelsDSL.aval FuncArg.t) : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    store_data this_hist ptr_hist
    @@>
    if Typ.is_int size_arg.typ then
      let* hist = add_model_call hist in
      write_field ~ref:(this, hist) ModeledField.string_length size_arg.arg_payload
    else ret ()


  let copy_dsl this_hist src_hist : unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    BasicString.copy_constructor_dsl this_hist src_hist
    @@> let* data = load_access src_hist (FieldAccess data_field) in
        store_data this_hist data
        @@> let* lifetime = load_access src_hist (FieldAccess lifetime_field) in
            store_field ~ref:this_hist lifetime_field lifetime


  let copy_constructor ~desc this_hist src_hist : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc @@ fun () -> copy_dsl this_hist src_hist


  let assign ~desc this_hist src_hist : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc @@ fun () -> copy_dsl this_hist src_hist @@> assign_ret this_hist


  (** [std::basic_string::operator basic_string_view()] *)
  let of_string ~desc string_hist this_hist : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    BasicString.unknown_contents string_hist
    @@> BasicString.copy_constructor_dsl this_hist string_hist
    @@> let* buffer =
          load_access ~deref:false string_hist (FieldAccess ModeledField.internal_string)
        in
        store_data this_hist buffer


  let data this_hist ~desc : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* data, data_hist = load_access this_hist (FieldAccess data_field) in
    let* hist = add_model_call data_hist in
    assign_ret (data, hist)


  let length ~desc this_hist : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* length = access Read this_hist (FieldAccess ModeledField.string_length) in
    assign_ret length


  let empty this_hist : model =
    let open PulseModelsDSL.Syntax in
    start_named_model "std::basic_string_view::empty()"
    @@ fun () ->
    let* length = access Read this_hist (FieldAccess ModeledField.string_length) in
    disj
      [prune_eq_zero length @@> assign_ret @= int 1; prune_positive length @@> assign_ret @= int 0]


  let address this_hist index : model =
    let open PulseModelsDSL.Syntax in
    start_named_model "std::basic_string_view::operator[]()"
    @@ fun () ->
    let* lifetime = load_access this_hist (FieldAccess lifetime_field) in
    check_valid (ValueOrigin.unknown lifetime)
    @@> let* data = load_access this_hist (FieldAccess data_field) in
        let* element = BasicString.offset data index in
        assign_ret element


  let substr this_hist pos count result : model =
    let open PulseModelsDSL.Syntax in
    start_named_model "std::basic_string_view::substr()"
    @@ fun () ->
    let* length = access Read this_hist (FieldAccess ModeledField.string_length) in
    disj
      [ prune_gt pos length @@> throw
      ; ( prune_le pos length
        @@> let* remaining = binop (MinusA None) length pos in
            let* data = load_access this_hist (FieldAccess data_field) in
            let* lifetime = load_access this_hist (FieldAccess lifetime_field) in
            let* data = BasicString.offset data pos in
            store_data result data
            @@> store_field ~ref:result lifetime_field lifetime
            @@> disj
                  [ prune_le count remaining
                    @@> write_field ~ref:result ModeledField.string_length count
                  ; prune_gt count remaining
                    @@> write_field ~ref:result ModeledField.string_length remaining ] ) ]


  (** Whether [request] is known to be past [limit]. As for [std::span], only constants are
      compared: assuming a symbolic length is exceeded would report on the many correct programs
      whose extent Pulse cannot see, and would do so in the procedure itself, making the issue
      manifest rather than latent. *)
  let known_past ~request ~limit : bool PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* request = as_constant_q request in
    let* limit = as_constant_q limit in
    match (request, limit) with
    | Some request, Some limit ->
        ret (Q.compare request limit > 0)
    | _ ->
        ret false


  (** The view now starts or ends outside the sequence it was viewing, so reading through it is
      reported. [size()] is unsigned, so it has wrapped around to a huge value as well. *)
  let out_of_bounds this_hist : unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* {path; location} = get_data in
    let* data = fresh () in
    exec_command
      (PulseOperations.invalidate path UntraceableAccess location (OutOfBounds StringView) data)
    @@> let* size = fresh_nonneg () in
        store_data this_hist data @@> write_field ~ref:this_hist ModeledField.string_length size


  (** [std::basic_string_view::remove_prefix(n)] and [remove_suffix(n)]. Both require [n] to be at
      most [size()], and neither is checked nor throws. Removing exactly [size()] is allowed and
      leaves an empty view, so only strictly more than it is reported. *)
  let remove_affix ~desc ~moves_data this_hist n : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* length = access Read this_hist (FieldAccess ModeledField.string_length) in
    let* past_the_end = known_past ~request:n ~limit:length in
    if past_the_end then out_of_bounds this_hist
    else
      let* remaining = binop (MinusA None) length n in
      write_field ~ref:this_hist ModeledField.string_length remaining
      @@>
      if moves_data then
        (* the sequence being viewed is the same one, so keep the lifetime it was borrowed with *)
        let* lifetime = load_access this_hist (FieldAccess lifetime_field) in
        let* data = load_access this_hist (FieldAccess data_field) in
        let* data = BasicString.offset data n in
        store_data this_hist data @@> store_field ~ref:this_hist lifetime_field lifetime
      else ret ()
end

(* A constructor model that represents the object by something other than its own members leaves
   those members with no value at all. That is invisible while every method that reads one is
   modelled too, and becomes a false positive as soon as a read escapes the models: a body Pulse
   does run, or the frontend's field-by-field copy of a [?:] branch temporary.
   Record that the constructor initialised the object's own storage. The walk is the same one that
   marked it uninitialized ([set_uninitialized] -> [fold_pointer_targets] over the declared type),
   so it reaches the same nested cells; an edge walk does not, because the cells need not be
   linked from [this] yet. No value is invented: writing 0 would be wrong for the copy and
   initializer-list constructors, which do not produce an empty buffer, and would invent
   null-dereference paths through the real body.
   NOT AN EXACT INVERSE, and the difference is in the suppressing direction. [set_uninitialized]
   narrows the walk with [filter_name] (skipping unions and [UninitBlocklist] structs) and
   [filter_struct] (skipping single-scalar-field wrappers); this passes neither, so it reaches
   strictly more cells than were ever marked locally. [AddressAttributes.initialize] removes
   [Uninitialized] rather than only adding [Initialized], and that attribute also arrives from a
   callee's summary, so the extra reach can in principle clear a mark this walk did not make. It
   is bounded -- only a union, blocklisted or wrapper member of a modelled class -- and nothing in
   the suite exercises it; folly::Function's [Data data_] is the one such member here, a
   single-scalar-field wrapper [set_uninitialized] stops at. Passing the two filters was measured
   to change nothing (PASS 3/3), so tighten this if the gap ever acquires a reader.
   [owned] keeps the walk inside the classes whose constructors the model stands for: a field
   declared by another class, or of another class's type, is skipped with everything below it.
   Such a subobject -- a caller's hasher or allocator stored by value -- is built by its own
   constructor, which the model does not run, so whatever that constructor leaves unwritten must
   keep its mark. Skipping is only sound if the skipped cells stay where they were, so this walk
   then evaluates missing fields as reads: in a callee it links them to the caller's cells, where a
   field created in the post only would replace the caller's whole subobject on application. *)
let initialize_declared_fields ?owned (this, hist) callee_procname {path; location; analysis_data}
    astate =
  match Procname.get_class_type_name callee_procname with
  | Some class_name ->
      let typ = Typ.mk (Tstruct class_name) in
      let filter_field =
        Option.map owned ~f:(fun owned field -> owned (Fieldname.get_class_name field))
      in
      AbductiveDomain.fold_pointer_targets ?filter_name:owned ?filter_field
        ~abduce:(Option.is_some owned) analysis_data.InterproceduralAnalysis.tenv path
        (`Malloc (this, hist))
        typ location
        ~f:(fun (addr, _) astate -> AbductiveDomain.AddressAttributes.initialize addr astate)
        astate
  | None ->
      astate


module Function = struct
  let call_operator_of_closure tenv lambda astate =
    match PulseArithmetic.get_dynamic_type lambda astate with
    | Some {typ= {desc= Typ.Tstruct name}} -> (
      match Tenv.lookup tenv name with
      | Some tstruct ->
          List.find_map tstruct.Struct.methods ~f:(fun ({name} : Struct.tenv_method) ->
              Option.some_if (Procname.is_cpp_call_operator name) name )
      | None ->
          None )
    | _ ->
        None


  let operator_call ~deref_lambda_ptr FuncArg.{arg_payload= lambda_ptr_hist; typ} actuals : model =
   fun { path
       ; analysis_data
       ; location
       ; callee_procname
       ; ret= (ret_id, _) as ret
       ; dispatch_call_eval_args } astate non_disj ->
    let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
    let<*> astate, (lambda, _) =
      (if deref_lambda_ptr then PulseOperations.eval_deref_access else PulseOperations.eval_access)
        path Read location lambda_ptr_hist Dereference astate
    in
    let<*> astate = PulseOperations.Closures.check_captured_addresses path location lambda astate in
    let callee_proc_name_opt =
      match PulseArithmetic.get_dynamic_type lambda astate with
      | Some {typ= {desc= Typ.Tstruct (CFunction csig)}} ->
          Some (`CFunction (Procname.C csig))
      | _ ->
          call_operator_of_closure analysis_data.tenv lambda astate
          |> Option.map ~f:(fun name -> `CallOperator name)
    in
    match callee_proc_name_opt with
    | Some (`CFunction callee_proc_name) ->
        let actuals = List.map actuals ~f:(FuncArg.map_payload ~f:ValueOrigin.unknown) in
        dispatch_call_eval_args analysis_data path ret (Const (Cfun callee_proc_name)) actuals
          location CallFlags.default astate non_disj (Some callee_proc_name)
    | Some (`CallOperator callee_proc_name) ->
        let actuals =
          (lambda_ptr_hist, typ)
          :: List.map actuals ~f:(fun FuncArg.{arg_payload; typ} -> (arg_payload, typ))
        in
        let astate, non_disj, _, _ =
          PulseCallOperations.call analysis_data path location callee_proc_name ~ret ~actuals
            ~formals_opt:None ResolvedCall CallFlags.default astate non_disj
        in
        (astate, non_disj)
    | _ ->
        (* we don't know what proc name this lambda resolves to *)
        let desc = "std::function::operator()" in
        let hist = Hist.single_event (Hist.call_event path location desc) in
        let astate = PulseOperations.havoc_id ret_id hist astate in
        let astate = AbductiveDomain.add_need_dynamic_type_specialization lambda astate in
        let astate =
          (* the types of the actuals lose the qualifiers that implicit conversions add *)
          let formal_types =
            match IRAttributes.load_formal_types callee_procname with
            | _this :: formal_types when Int.equal (List.length formal_types) (List.length actuals)
              ->
                formal_types
            | _ ->
                List.map actuals ~f:(fun {FuncArg.typ} -> typ)
          in
          PulseModelsC.apply_unknown_callee_effect_on_actuals ~desc hist
            (List.map2_exn actuals formal_types ~f:(fun FuncArg.{arg_payload= actual, _} typ ->
                 (actual, typ) ) )
            astate
        in
        ([Ok (ContinueProgram astate)], non_disj)


  (* As for [pthread_once], the callable is assumed to run: if it does not run now then it ran
     during an earlier call with the same flag. *)
  let call_once flag (FuncArg.{arg_payload= callable; typ} as callable_arg) : model =
   fun ({path; analysis_data; location; ret} as model_data) astate non_disj ->
    let call callee_proc_name actuals astate =
      let astate, non_disj, _, _ =
        PulseCallOperations.call analysis_data path location callee_proc_name ~ret ~actuals
          ~formals_opt:None ResolvedCall CallFlags.default astate non_disj
      in
      (astate, non_disj)
    in
    let c_function v astate =
      match PulseArithmetic.get_dynamic_type v astate with
      | Some {typ= {desc= Tstruct (CFunction csig)}} ->
          Some (Procname.C csig)
      | _ ->
          None
    in
    match c_function (fst callable) astate with
    | Some callee_proc_name ->
        call callee_proc_name [] astate
    | None -> (
        let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
        let<*> astate, (callee, _) =
          PulseOperations.eval_access path Read location callable Dereference astate
        in
        (* a function pointer is passed by reference *)
        match c_function callee astate with
        | Some callee_proc_name ->
            call callee_proc_name [] astate
        | None -> (
          match call_operator_of_closure analysis_data.tenv callee astate with
          | Some callee_proc_name ->
              call callee_proc_name [(callable, typ)] astate
          | None ->
              lift_model (Basic.skipped_known_call [flag; callable_arg]) model_data astate non_disj
          ) )


  (* [std::function] and [folly::Function] are represented by the callable stored at [*this], so
     the object's own members -- [call_], [exec_], [data_] -- are never written. Record that the
     constructor initialised them: a [?:] branch temporary is copied field by field by the
     frontend, and that read is outside every model. *)
  let assign dest FuncArg.{arg_payload= src; typ= src_typ} ~desc : model_no_non_disj =
   fun ({path; location; callee_procname} as model_data) astate ->
    let ret_id = fst model_data.ret in
    let event = Hist.call_event path location desc in
    let astate = initialize_declared_fields dest callee_procname model_data astate in
    let write_target astate target =
      let<+> astate = PulseOperations.write_deref path location ~ref:dest ~obj:target astate in
      PulseOperations.havoc_id ret_id (Hist.single_event event) astate
    in
    let function_ptr_src =
      match src_typ.Typ.desc with
      | Tptr ({desc= Tfun _}, _) ->
          (* also a reference to a function: the address of the function *)
          Some `Value
      | Tptr ({desc= Tptr ({desc= Tfun _}, _)}, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
          Some `Reference
      | _ ->
          None
    in
    let write_empty_target astate =
      write_target astate (AbstractValue.mk_fresh (), Hist.single_event event)
    in
    match function_ptr_src with
    | Some function_ptr_src ->
        (* the function pointer is not dereferenced, and keeps its dynamic type to resolve calls *)
        let<*> astate, function_ptr =
          match function_ptr_src with
          | `Value ->
              Ok (astate, src)
          | `Reference ->
              PulseOperations.eval_access path Read location src Dereference astate
        in
        if PulseArithmetic.is_known_zero astate (fst function_ptr) then write_empty_target astate
        else write_target astate (fst function_ptr, Hist.add_event event (snd function_ptr))
    | None when PulseArithmetic.is_known_zero astate (fst src) ->
        write_empty_target astate
    | None -> (
      (* with ask_specialization:true we make sure we will copy the dynamic type of the closure object *)
      (* TODO: why do we realloc a closure here? Looks useless since closure are immuable values *)
      match src_typ.Typ.desc with
      | Tptr (_, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
          Basic.shallow_copy ~ask_specialization:true path location event ret_id dest src astate
      | _ ->
          Basic.shallow_copy_value ~ask_specialization:true path location event ret_id dest src
            astate )
end

module ConditionVariable = struct
  let is_this_captured_by_ref field =
    Fieldname.is_capture_field_in_closure_by_ref field
    && String.equal (Fieldname.get_field_name field) (Mangled.to_string Mangled.this)


  (** While [wait] has released the lock, other threads can change anything that the predicate can
      reach. Each field of the predicate's closure (or of the function object) is a cell that holds
      a captured value: we havoc what the captured values point to but keep the cells, which belong
      to the predicate. A captured object stays allocated, as the predicate still reads it, unless a
      captured object points to it, directly or not: that object may own it, and the havoc drops the
      reference. [this] is captured by reference, as the address of the [this] variable, which
      cannot be re-bound: we start from the object it points to and keep the variable. *)
  let havoc_predicate_state ~desc hist pred astate =
    let closure = Memory.find_edge_opt pred Dereference astate |> Option.map ~f:fst in
    let kept, roots =
      List.fold (pred :: Option.to_list closure) ~init:(AbstractValue.Set.empty, [])
        ~f:(fun acc obj ->
          Memory.fold_edges obj astate ~init:acc
            ~f:(fun ((kept, roots) as acc) (access, (cell, _)) ->
              match (access, Memory.find_edge_opt cell Dereference astate) with
              | FieldAccess field, Some (this_var, _) when is_this_captured_by_ref field ->
                  let roots =
                    Memory.find_edge_opt this_var Dereference astate
                    |> Option.fold ~init:roots ~f:(fun roots (this, _) -> this :: roots)
                  in
                  (AbstractValue.Set.add cell kept |> AbstractValue.Set.add this_var, roots)
              | FieldAccess _, Some (captured, _) ->
                  (AbstractValue.Set.add cell kept, captured :: roots)
              | _ ->
                  acc ) )
    in
    let havoc_filter addr _ _ = not (AbstractValue.Set.mem addr kept) in
    let unknown_effect = Attribute.UnknownEffect (Model desc, hist) in
    let owned =
      let successors =
        List.concat_map roots ~f:(fun root ->
            Memory.fold_edges root astate ~init:[] ~f:(fun succs (_, (succ, _)) -> succ :: succs) )
      in
      AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq successors) astate `Post
    in
    let allocations =
      List.filter_map roots ~f:(fun root ->
          if AbstractValue.Set.mem root owned then None
          else
            AddressAttributes.get_allocation_attr root astate
            |> Option.map ~f:(fun (allocator, trace) ->
                (root, Attribute.Allocated (allocator, trace)) ) )
    in
    let astate =
      List.fold roots ~init:astate ~f:(fun astate root ->
          AbductiveDomain.apply_unknown_effect ~havoc_filter hist root astate
          |> AddressAttributes.add_one root unknown_effect )
    in
    List.fold allocations ~init:astate ~f:(fun astate (root, allocated) ->
        AddressAttributes.add_one root allocated astate )


  (** [operator()] of the predicate: closures (and [std::function]s holding one) are resolved from
      their dynamic type, other function objects from their static type *)
  let resolve_call_operator tenv pred (typ : Typ.t) astate =
    let open IOption.Let_syntax in
    let dynamic_type =
      let* closure, _ = Memory.find_edge_opt pred Dereference astate in
      PulseArithmetic.get_dynamic_type closure astate
    in
    let* class_name =
      match (dynamic_type, typ.desc) with
      | Some {typ= {desc= Tstruct name}}, _ | None, (Tstruct name | Tptr ({desc= Tstruct name}, _))
        ->
          Some name
      | _ ->
          None
    in
    let* {Struct.methods} = Tenv.lookup tenv class_name in
    List.find_map methods ~f:(fun {Struct.name} ->
        Option.some_if (String.equal (Procname.get_method name) "operator()") name )


  (** the results of [pred()], or [None] if we do not know what [pred] does *)
  let call_predicate {FuncArg.arg_payload= pred; typ}
      ({analysis_data= {tenv} as analysis_data; path; location; ret} : model_data) astate non_disj =
    let open IOption.Let_syntax in
    let* callee = resolve_call_operator tenv (fst pred) typ astate in
    match
      PulseCallOperations.call analysis_data path location callee ~ret
        ~actuals:[(pred, typ)]
        ~formals_opt:None ResolvedCall CallFlags.default astate non_disj
    with
    | (_ :: _ as results), non_disj, _, `KnownCall ->
        Some (results, non_disj)
    | _ ->
        (* the callee is unknown or none of its specs applies *)
        None


  (** split the results of [pred()] into the states where it returned true and those where it
      returned false; results that do not continue the program are returned as they are *)
  let split_on_predicate ret_id results =
    List.fold results ~init:([], [], []) ~f:(fun (holds, fails, stopped) result ->
        let split astate errors =
          let astate, (pred_value, _) = PulseOperations.eval_ident ret_id astate in
          let prune f =
            f pred_value astate |> SatUnsat.to_list
            |> List.map ~f:(PulseResult.append_errors errors)
          in
          ( prune PulseArithmetic.prune_ne_zero @ holds
          , prune PulseArithmetic.prune_eq_zero @ fails
          , stopped )
        in
        match (result : ExecutionDomain.t AccessResult.t) with
        | Ok (ContinueProgram astate) ->
            split astate []
        | Recoverable (ContinueProgram astate, errors) ->
            split astate errors
        | _ ->
            (holds, fails, result :: stopped) )


  (** [wait(lock, pred)] is [while (!pred()) wait(lock);]. We unroll the loop once: where [pred()]
      is false, other threads may change what it reads while the lock is released, so we havoc that
      state and assume that [pred()] holds afterwards. The other overloads return the last value of
      [pred()] instead, as they can stop waiting (on timeout or stop request) at any point. *)
  let wait_with_predicate ~desc ~returns_pred_value lock pred : model =
   fun ({path; location; ret= ret_id, _} as model_data) astate non_disj ->
    let hist = Hist.single_call path location desc in
    (* releasing and re-acquiring the lock writes to it, even though its state does not change *)
    let astate =
      AddressAttributes.add_one (fst lock)
        (WrittenTo (path.PathContext.timestamp, Trace.Immediate {location; history= hist}))
        astate
    in
    let continue = List.map ~f:Basic.map_continue in
    let outcomes holds fails = continue holds @ if returns_pred_value then continue fails else [] in
    let wake_up astate non_disj =
      let astate = havoc_predicate_state ~desc hist (fst pred.FuncArg.arg_payload) astate in
      let unknown_result = Ok (ContinueProgram (PulseOperations.havoc_id ret_id hist astate)) in
      match call_predicate pred model_data astate non_disj with
      | None ->
          ([unknown_result], non_disj)
      | Some (results, non_disj) ->
          let holds, fails, stopped = split_on_predicate ret_id results in
          if List.is_empty holds then
            (* [pred()] only depends on state that we do not havoc, e.g. globals *)
            (unknown_result :: stopped, non_disj)
          else (outcomes holds fails @ stopped, non_disj)
    in
    match call_predicate pred model_data astate non_disj with
    | None ->
        wake_up astate non_disj
    | Some (results, non_disj) ->
        let holds, fails, stopped = split_on_predicate ret_id results in
        let woken_up, non_disj =
          NonDisjDomain.bind (fails, non_disj) ~f:(fun fail non_disj ->
              bind_sat_result non_disj (Sat fail) (fun astate -> wake_up astate non_disj) )
        in
        (outcomes holds fails @ woken_up @ stopped, non_disj)
end

module Std = struct
  let make_move_iterator vector : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let<+> astate, (backing_array, _) =
      PulseOperations.eval_deref_access path NoAccess location vector
        (FieldAccess GenericArrayBackedCollection.field) astate
    in
    let astate = AddressAttributes.add_one backing_array StdMoved astate in
    PulseOperations.write_id ret_id
      (fst vector, Hist.add_call path location "std::make_move_iterator" (snd vector))
      astate


  (* [std::move_iterator] is a class returned by value, so the frontend gives the call a
     temporary of its own to fill in and it is that temporary, not the return value, that the
     caller goes on to use. Writing only the return value leaves the temporary unconstrained,
     and the wrapped iterator's link to the range it came from is lost. *)
  let make_move_iterator_into vector result : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    let event = Hist.call_event path location "std::make_move_iterator" in
    let astate_with_result =
      match
        GenericArrayBackedCollection.Iterator.construct path location event ~init:vector ~ref:result
          astate
      with
      | Ok astate | Recoverable (astate, _) ->
          astate
      | FatalError _ ->
          astate
    in
    make_move_iterator vector model_data astate_with_result
end

(** [std::distance], [std::next], [std::prev] and [std::advance] on raw pointers are pointer
    arithmetic; the iterator classes of the containers have their own models *)
module PointerIterator = struct
  let is_function_on_pointers names (_tenv, (proc_name : Procname.t)) name =
    (* [name] carries the template arguments, e.g. [distance<int_*>] *)
    let name = String.lsplit2 name ~on:'<' |> Option.value_map ~default:name ~f:fst in
    List.mem names name ~equal:String.equal
    &&
    match proc_name with
    | C {c_template_args= Template {args= TType typ :: _}} ->
        Typ.is_pointer typ
    | _ ->
        false


  let distance ~desc first last : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* n = binop MinusPP last first in
    assign_ret n


  let offset ~desc op iter (n : PulseModelsDSL.aval option) : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* res = match n with Some n -> binop op iter n | None -> binop_int op iter IntLit.one in
    assign_ret res


  let advance ~desc iter_ref n : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* iter = load iter_ref in
    let* res = binop PlusPI iter n in
    store ~ref:iter_ref res
end

let rec struct_name_of_type (typ : Typ.t) =
  match typ.desc with
  | Tstruct name ->
      Some name
  | Tptr (typ, _) ->
      struct_name_of_type typ
  | _ ->
      None


module ForwardIterator = struct
  let layouts =
    [ ( QualifiedCppName.Match.of_fuzzy_qual_names ["folly::f14::detail::VectorContainerIterator"]
      , [["current_"]; ["lowest_"]] )
    ; ( QualifiedCppName.Match.of_fuzzy_qual_names
          ["folly::f14::detail::ValueContainerIterator"; "folly::f14::detail::NodeContainerIterator"]
      , [["underlying_"; "itemPtr_"]; ["underlying_"; "index_"]] ) ]


  let copy_source_class procname =
    match List.nth (IRAttributes.load_formal_types procname) 1 with
    | Some {Typ.desc= Tptr ({desc= Tstruct name}, (Pk_lvalue_reference | Pk_rvalue_reference))} ->
        Some name
    | _ ->
        None


  let is_copy_method procname =
    match (Procname.get_class_type_name procname, copy_source_class procname) with
    | Some destination, Some source ->
        QualifiedCppName.equal (Typ.Name.qual_name destination) (Typ.Name.qual_name source)
    | _ ->
        false


  let field_paths tenv name =
    let open IOption.Let_syntax in
    let* _, paths =
      List.find layouts ~f:(fun (matcher, _) ->
          QualifiedCppName.Match.match_qualifiers matcher (Typ.Name.qual_name name) )
    in
    let rec resolve name = function
      | [] ->
          Some []
      | field_name :: rest ->
          let* {Struct.fields} = Tenv.lookup tenv name in
          let* {Struct.name= field; typ} =
            List.find fields ~f:(fun ({Struct.name} : Struct.field) ->
                String.equal (Fieldname.get_field_name name) field_name )
          in
          let+ rest =
            match (rest, typ.Typ.desc) with
            | [], Tptr _ when not (String.equal field_name "index_") ->
                Some []
            | [], Tint _ when String.equal field_name "index_" ->
                Some []
            | _ :: _, Tstruct name ->
                resolve name rest
            | _ ->
                None
          in
          field :: rest
    in
    Option.all (List.map paths ~f:(resolve name))


  let rec field_ref path location obj fields astate =
    match fields with
    | [field] ->
        Ok (astate, obj, field)
    | field :: rest ->
        let* astate, obj =
          PulseOperations.eval_access path NoAccess location obj (FieldAccess field) astate
        in
        field_ref path location obj rest astate
    | [] ->
        assert false


  let load_field path location obj fields astate =
    let* astate, obj, field = field_ref path location obj fields astate in
    PulseOperations.eval_deref_access path Read location obj (FieldAccess field) astate


  let copy_position ~src ~dst : model_no_non_disj =
   fun {analysis_data= {tenv}; path; location; callee_procname} astate ->
    let source_paths = Option.bind (copy_source_class callee_procname) ~f:(field_paths tenv) in
    let destination_paths =
      Option.bind (Procname.get_class_type_name callee_procname) ~f:(field_paths tenv)
    in
    let paths =
      match (source_paths, destination_paths) with
      | Some source, Some destination ->
          List.zip_exn source destination
      | _ ->
          []
    in
    let rec copy astate = function
      | [] ->
          Ok astate
      | (source_fields, destination_fields) :: rest ->
          let* astate, value = load_field path location src source_fields astate in
          let* astate, obj, field = field_ref path location dst destination_fields astate in
          let* astate =
            PulseOperations.write_deref_field path location ~ref:obj field ~obj:value astate
          in
          copy astate rest
    in
    let<+> astate = copy astate paths in
    astate


  let distance ~desc (first : _ FuncArg.t) (last : _ FuncArg.t) : model_no_non_disj =
   fun ({analysis_data= {tenv}; path; location; ret= ret_id, _} as model_data) astate ->
    let position typ =
      Option.bind (struct_name_of_type typ) ~f:(field_paths tenv)
      |> Option.bind ~f:(fun paths -> List.hd paths)
    in
    match (position first.typ, position last.typ) with
    | Some first_fields, Some last_fields ->
        let<*> astate, (first_pos, _) =
          load_field path location first.arg_payload first_fields astate
        in
        let<*> astate, (last_pos, _) =
          load_field path location last.arg_payload last_fields astate
        in
        (* These forward iterators compare their positions. For a valid forward range, equality
           means distance zero and inequality means a positive count, not an arbitrary value.
           In particular, do not subtract F14's pointers: iteration can cross noncontiguous chunks. *)
        let result = AbstractValue.mk_fresh () in
        let astate =
          PulseOperations.write_id ret_id (result, Hist.single_call path location desc) astate
        in
        let constrain comparison =
          PulseArithmetic.prune_binop ~negated:false comparison (AbstractValueOperand first_pos)
            (AbstractValueOperand last_pos)
        in
        let empty =
          PulseArithmetic.prune_eq_zero result astate
          >>== constrain Eq >>|| ExecutionDomain.continue
        in
        let nonempty =
          PulseArithmetic.prune_positive result astate
          >>== constrain Ne >>|| ExecutionDomain.continue
        in
        SatUnsat.to_list empty @ SatUnsat.to_list nonempty
    | _ ->
        Basic.nondet ~desc model_data astate
end

(** The frontend translates [{a, b, c}] into [__infer_initializer_list(&arr)]. The return value
    carries the list's begin/size fields; stores and constructors copy those fields onto the actual
    list object, whose begin pointer still refers to the shared backing array. *)
module InitializerList = struct
  let begin_field = Fieldname.make PulseOperations.pulse_model_type "__infer_init_list_begin"

  let size_field = Fieldname.make PulseOperations.pulse_model_type "__infer_init_list_size"

  let is_type =
    let dispatch : (unit, bool, unit) ProcnameDispatcher.TypName.dispatcher =
      let open ProcnameDispatcher.TypName in
      make_dispatcher [-"std" &:: "initializer_list" &--> true]
    in
    fun typ ->
      match typ.Typ.desc with
      | Tstruct (CppClass _ as name) ->
          Option.value (dispatch () name) ~default:false
      | _ ->
          false


  let copy_value path location ~src ~dst astate =
    let* astate, begin_value =
      PulseOperations.eval_deref_access path Read location src (FieldAccess begin_field) astate
    in
    let* astate, size_value =
      PulseOperations.eval_deref_access path Read location src (FieldAccess size_field) astate
    in
    let* astate =
      PulseOperations.write_deref_field path location ~ref:dst begin_field ~obj:begin_value astate
    in
    PulseOperations.write_deref_field path location ~ref:dst size_field ~obj:size_value astate


  let copy_constructor this source ~desc : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let<+> astate = copy_value path location ~src:source ~dst:this astate in
    PulseOperations.write_id ret_id (fst this, Hist.add_call path location desc (snd this)) astate


  let default_constructor this ~desc : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* first = null in
    let* zero = int 0 in
    store_field ~ref:this begin_field first @@> store_field ~ref:this size_field zero


  let make ({FuncArg.arg_payload= arr; typ} : PulseModelsDSL.aval FuncArg.t) : model =
    let open PulseModelsDSL.Syntax in
    start_named_model "infer_init_list"
    @@ fun () ->
    let* hist = add_model_call (snd arr) in
    let list = (fst arr, hist) in
    let length =
      match typ.Typ.desc with
      | Tarray {length= Some n} | Tptr ({desc= Tarray {length= Some n}}, _) ->
          IntLit.to_int n
      | _ ->
          None
    in
    let* () = store_field ~ref:list begin_field list in
    option_iter length ~f:(fun n ->
        let* size = int n in
        store_field ~ref:list size_field size )
    @@> assign_ret list


  let load_field this field =
    let open PulseModelsDSL.Syntax in
    load_access this (FieldAccess field)


  let size ~desc this : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc @@ fun () -> load_field this size_field >>= assign_ret


  let begin_ ~desc this : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc @@ fun () -> load_field this begin_field >>= assign_ret


  let end_ ~desc this : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* first = load_field this begin_field in
    let* size = load_field this size_field in
    binop PlusPI first size >>= assign_ret
end

(** [std::error_code] carries a category and a message that the analysis has no use for, and an
    integer value that it does: the boolean conversion is exactly "the value is not zero", which is
    how a caller's status check relates to the branch its callee took. Only the value is modelled;
    the category stays unknown. *)
module ErrorCode = struct
  let value_field = Fieldname.make PulseOperations.pulse_model_type "__infer_error_code_value"

  let load_value this =
    let open PulseModelsDSL.Syntax in
    load_access this (FieldAccess value_field)


  let default_constructor ~desc this : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* zero = int 0 in
    store_field ~ref:this value_field zero


  let constructor_of_value ~desc this value : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc @@ fun () -> store_field ~ref:this value_field value


  (* the free function returns by value, so the frontend passes the object to fill as an
     argument; the enum argument's value is the code *)
  let make ~desc value result : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc @@ fun () -> store_field ~ref:result value_field value


  let copy ~desc this source : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* value = load_value source in
    store_field ~ref:this value_field value @@> assign_ret this


  let clear ~desc this : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* zero = int 0 in
    store_field ~ref:this value_field zero


  let value ~desc this : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc @@ fun () -> load_value this >>= assign_ret


  (* [operator bool] splits on the value so that a status check prunes the branch it rules out:
     a nonzero code is an error, a zero one is not. *)
  let operator_bool ~desc this : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let ret_addr = AbstractValue.mk_fresh () in
    let<*> astate, (value_addr, _) =
      PulseOperations.eval_deref_access path Read location this (FieldAccess value_field) astate
    in
    let hist more = Hist.single_call path location ~more desc in
    let is_error =
      PulseArithmetic.prune_ne_zero value_addr astate
      >>== PulseArithmetic.prune_positive ret_addr
      >>|| PulseOperations.write_id ret_id (ret_addr, hist "error case")
      >>|| ExecutionDomain.continue
    in
    let is_success =
      PulseArithmetic.prune_eq_zero value_addr astate
      >>== PulseArithmetic.prune_eq_zero ret_addr
      >>|| PulseOperations.write_id ret_id (ret_addr, hist "success case")
      >>|| ExecutionDomain.continue
    in
    SatUnsat.to_list is_error @ SatUnsat.to_list is_success
end

(** whether destroying a value of this class runs anything: a destructor the program wrote, or one
    the compiler generated for members that have one. A class without destructor effects releases
    nothing, so a container of them reclaims nothing when it dies. *)
let has_destructor_effects tenv class_name =
  Tenv.find_cpp_destructor tenv class_name
  |> Option.exists ~f:(fun proc ->
      Option.exists (IRAttributes.load proc) ~f:(fun (attrs : ProcAttributes.t) ->
          attrs.is_defined || not attrs.is_cpp_implicit ) )


module Vector = struct
  let has_standard_allocator callee =
    let open ProcnameDispatcher.TypName in
    let vector = make_dispatcher [-"std" &:: "vector" &::.*--> ()] in
    let allocator = make_dispatcher [-"std" &:: "allocator" &::.*--> ()] in
    match Procname.get_class_type_name callee with
    | Some
        ( CppClass {template_spec_info= Template {args= TType _ :: TType {desc= Tstruct alloc} :: _}}
          as name ) ->
        Option.is_some (vector () name) && Option.is_some (allocator () alloc)
    | _ ->
        false


  let fbvector_with_standard_allocator callee =
    let open ProcnameDispatcher.TypName in
    let fbvector = make_dispatcher [-"folly" &:: "fbvector" &::.*--> ()] in
    let allocator = make_dispatcher [-"std" &:: "allocator" &::.*--> ()] in
    match Procname.get_class_type_name callee with
    | Some
        ( CppClass {template_spec_info= Template {args= TType _ :: TType {desc= Tstruct alloc} :: _}}
          as name ) ->
        Option.is_some (fbvector () name) && Option.is_some (allocator () alloc)
    | _ ->
        false


  (* the containers whose elements [std::allocator] constructs, with no effect of its own *)
  let constructs_with_standard_allocator callee =
    has_standard_allocator callee || fbvector_with_standard_allocator callee


  (* [dst] gets copies of [src]'s own subobjects -- fields and array elements, nested ones included
     -- holding the very values [src]'s subobjects hold: a copy of the object's bytes. Subobjects are
     copied cells, so a later write to either object stays in that object, while a pointer value is
     the same pointer in both. Only the subobjects [src] already has in the state are copied, at most
     [budget] of them; the others are as unknown in [dst] as they are in [src]. *)
  let copy_subobjects ~hist path location ~src dst astate =
    let rec copy ~depth src dst (astate, budget) =
      Memory.fold_edges src astate ~init:(astate, budget)
        ~f:(fun (astate, budget) (access, ((target, _) as target_hist)) ->
          match (access : Access.t) with
          | Dereference ->
              (Memory.add_edge path dst access target_hist location astate, budget)
          | (FieldAccess _ | ArrayAccess _) when depth > 0 && budget > 0 ->
              let subobject = (AbstractValue.mk_fresh (), hist) in
              let astate = Memory.add_edge path dst access subobject location astate in
              copy ~depth:(depth - 1) target subobject (astate, budget - 1)
          | FieldAccess _ | ArrayAccess _ ->
              (astate, budget) )
    in
    copy ~depth:8 src dst (astate, 64) |> fst


  (* what the array of a vector whose iterators are raw pointers records at each [end]: that
     past-the-end pointer and the size then, for a search over the raw-pointer range
     ([end_pointer], [Algorithm.pointer_range]) *)
  let raw_end_field = Fieldname.make PulseOperations.pulse_model_type "__infer_raw_end"

  let raw_size_field = Fieldname.make PulseOperations.pulse_model_type "__infer_raw_size"

  (* This is a lower bound, not an exact capacity. Only concrete bounds are retained: symbolic
     growth keeps the existing reserved-vector approximation without adding summary preconditions. *)
  let capacity_lower_bound vector astate =
    AddressAttributes.find_opt `Post (fst vector) astate
    |> Option.bind ~f:Attributes.get_std_vector_capacity
    |> Option.join
    |> Option.map ~f:(fun capacity -> Q.of_bigint (IntLit.to_big_int capacity))


  let record_capacity vector capacity astate =
    let capacity =
      Option.bind capacity ~f:(fun capacity ->
          if Z.equal (Q.den capacity) Z.one then Some (IntLit.of_big_int (Q.num capacity)) else None )
    in
    AddressAttributes.add_one (fst vector) (StdVectorCapacity capacity) astate


  let post_size field value astate =
    Memory.find_edge_opt (fst value) (FieldAccess field) astate
    |> Option.bind ~f:(fun (pointer, _) -> Memory.find_edge_opt pointer Dereference astate)


  let tracked_positions vector astate =
    Option.is_some (capacity_lower_bound vector astate)
    && Option.exists (post_size GenericArrayBackedCollection.size_field vector astate)
         ~f:(fun (size, _) ->
           Option.exists (PulseArithmetic.as_constant_q astate size) ~f:(fun size ->
               Q.compare size Q.zero > 0 ) )


  (* The container models keep folly's own storage -- [impl_.b_], [impl_.e_], [impl_.z_] --
     entirely out of the abstract state, representing the vector by [__infer_backing_array] and
     [__infer_size] instead. While every member is modelled that is invisible, because no real
     body ever reads it; [reserve] is not modelled, so folly's body runs and Pulse reports
     [impl_.z_] as read without initialization. [initialize_declared_fields] is the general form
     of that: see its comment. *)
  let initialize_backing_storage = initialize_declared_fields

  let default_constructor vector ~desc : model_no_non_disj =
   fun ({path; location; callee_procname} as model_data) astate ->
    let<**> astate =
      GenericArrayBackedCollection.assign_size_constant path location vector ~constant:IntLit.zero
        ~desc astate
    in
    let astate = initialize_backing_storage vector callee_procname model_data astate in
    record_capacity vector (Some Q.zero) astate |> Basic.ok_continue


  let invalidate_element path location cause element astate =
    let addresses =
      AbductiveDomain.reachable_addresses_from
        ~edge_filter:(function FieldAccess _ | ArrayAccess _ -> true | Dereference -> false)
        (Seq.return (fst element))
        astate `Post
    in
    AbstractValue.Set.fold
      (fun addr astate ->
        PulseOperations.invalidate path UntraceableAccess location cause (addr, snd element) astate )
      addresses astate


  let destroy_storage vector : model_no_non_disj =
   fun {path; location} astate ->
    let astate = record_capacity vector None astate in
    let<+> astate, array = GenericArrayBackedCollection.eval path NoAccess location vector astate in
    invalidate_element path location (StdVector Destructor) array astate


  let element_type callee_procname =
    match Procname.get_class_type_name callee_procname with
    | Some (CppClass {template_spec_info= Template {args= TType typ :: _}}) ->
        Some typ
    | _ ->
        None


  let is_smart_pointer =
    let open ProcnameDispatcher.TypName in
    let dispatch =
      make_dispatcher [-"std" &:: "unique_ptr" &::.*--> (); -"std" &:: "shared_ptr" &::.*--> ()]
    in
    fun name -> Option.is_some (dispatch () name)


  let has_pointer_members tenv class_name =
    let rec visit visited name =
      if is_smart_pointer name then true
      else if Typ.Name.Set.mem name visited || String.is_prefix (Typ.Name.name name) ~prefix:"std::"
      then false
      else
        let visited = Typ.Name.Set.add name visited in
        Option.exists (Tenv.lookup tenv name) ~f:(fun ({fields} : Struct.t) ->
            List.exists fields ~f:(fun ({typ} : Struct.field) ->
                match typ.Typ.desc with
                | Tptr _ ->
                    true
                | Tstruct name ->
                    visit visited name
                | _ ->
                    false ) )
    in
    visit Typ.Name.Set.empty class_name


  (* Only [std::shared_ptr] has a reference count to keep; [std::unique_ptr]'s copy constructor
     is deleted. *)
  let is_shared_ptr =
    let open ProcnameDispatcher.TypName in
    let dispatch = make_dispatcher [-"std" &:: "shared_ptr" &::.*--> ()] in
    fun name -> Option.is_some (dispatch () name)


  (* ... and the same question asked of a source argument's static type, through any reference
     it is passed by. *)
  let rec is_shared_ptr_typ (typ : Typ.t) =
    match typ.desc with
    | Tstruct name ->
        is_shared_ptr name
    | Tptr (pointee, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
        is_shared_ptr_typ pointee
    | _ ->
        false


  let is_unique_ptr =
    let open ProcnameDispatcher.TypName in
    let dispatch = make_dispatcher [-"std" &:: "unique_ptr" &::.*--> ()] in
    fun name -> Option.is_some (dispatch () name)


  (* [std::unique_ptr<T, std::default_delete<T>>]: the deleter moves with nothing to observe *)
  let has_default_delete =
    let open ProcnameDispatcher.TypName in
    let dispatch = make_dispatcher [-"std" &:: "default_delete" &::.*--> ()] in
    fun name ->
      match Typ.Name.get_template_spec_info name with
      | Some (Template {args= [_; TType {desc= Tstruct deleter}]}) ->
          Option.is_some (dispatch () deleter)
      | _ ->
          false


  (* Whether an insertion's source is one the element's move constructor can take. A container
     reaches its element through a FORWARDING reference, which performs no overload resolution of
     its own and keeps the argument's exact type, so [std::move] of a const source arrives as
     [const std::shared_ptr&&]. The move constructor's parameter is [std::shared_ptr&&] and cannot
     bind that, so C++ selects the copy constructor and the source keeps its reference. Answering
     from the source type is that resolution; the value category alone would empty a source the
     program leaves intact. *)
  let is_move_source (typ : Typ.t) =
    match typ.desc with
    | Tptr (pointee, Pk_rvalue_reference) ->
        not (Typ.is_const pointee.Typ.quals)
    | _ ->
        false


  let continue_with f (outcomes, non_disj) =
    List.fold outcomes ~init:([], non_disj) ~f:(fun (prior, non_disj) outcome ->
        let more, non_disj =
          match outcome with
          | Ok (ContinueProgram astate) ->
              f astate non_disj
          | Recoverable (ContinueProgram astate, errors) ->
              let more, non_disj = f astate non_disj in
              (List.map more ~f:(fun state -> PulseResult.append_errors errors state), non_disj)
          | _ ->
              ([outcome], non_disj)
        in
        (prior @ more, non_disj) )


  (* Disposing one element forks the state, so folding over the elements of a vector multiplies
     the outcomes, and a few dozen elements are enough to produce more disjunctions than the
     analysis can get through.  The interpreter bounds disjunctions between nodes, but this
     fan-out happens inside a single model call, where that bound does not apply, so apply the
     same one here.  Outcomes that cannot continue are kept whatever their number: they carry the
     diagnostics, and [continue_with] passes them on instead of forking them again. *)
  let limit_disjuncts outcomes =
    let can_continue = function
      | Ok (ContinueProgram _) | Recoverable (ContinueProgram _, _) ->
          true
      | _ ->
          false
    in
    if List.count outcomes ~f:can_continue <= Config.pulse_max_disjuncts then outcomes
    else
      let continuing, finished = List.partition_tf outcomes ~f:can_continue in
      finished @ List.take continuing Config.pulse_max_disjuncts


  (* An element lives in the storage of its vector, so its address is not null: destroying it is
     the non-null case of [delete] only. Forking the null case as well, as [free_or_delete] does
     for [delete p], equated the address with every other zero of the callee, e.g. with an
     argument the callee tested against null, so a caller passing null there had its null taken
     for an element that the callee dereferenced. *)
  let destroy_element typ element : model =
   fun model_data astate non_disj ->
    if PulseArithmetic.is_known_zero astate (fst element) then (Basic.ok_continue astate, non_disj)
    else
      let arg =
        { FuncArg.arg_payload= ValueOrigin.unknown element
        ; typ= Typ.mk (Tptr (typ, Pk_pointer))
        ; exp= Exp.Var (Ident.create_fresh Ident.kprimed) }
      in
      Basic.free_or_delete_non_null `Delete CppDelete arg model_data astate non_disj


  (* A slot of the backing array at a constant index can be in the state although no element is
     there: [begin()] materializes slot 0 of a vector of unknown size, which may be empty, and a
     slot past the size of a non-empty vector holds nothing either. The elements are destroyed from
     the back, as libc++ does, so the outcomes are, for each slot, the states where it is the last
     element, every slot above it being past the end ([size <= index] of the slot above), which
     then destroy it and every slot below it; plus the state where every slot is past the end,
     which continues as is. An element that the program reached into is there, so no slot at or
     below it is past the end. The continuations are capped at every slot, as one destructor can
     fork. A slot that the state proves past the end is not destroyed; otherwise the destruction
     does not record [index < size]: a test that the program did not make would turn every later
     finding latent in the callers that do not know the size. *)
  let dispose_elements vector : model =
   fun ({path; location; callee_procname} as model_data) astate non_disj ->
    match element_type callee_procname with
    | Some ({desc= Tstruct _} as typ) ->
        let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
        let<*> astate, (size, _) =
          GenericArrayBackedCollection.to_internal_size_deref path Read location vector astate
        in
        if PulseArithmetic.is_known_zero astate size then (Basic.ok_continue astate, non_disj)
        else
          let<*> astate, array =
            GenericArrayBackedCollection.eval path Read location vector astate
          in
          let known_size = PulseArithmetic.as_constant_q astate size in
          let slots =
            Memory.fold_edges (fst array) astate ~init:[] ~f:(fun slots (access, element) ->
                match (access : Access.t) with
                | ArrayAccess (_, index) -> (
                  match PulseArithmetic.as_constant_q astate index with
                  | Some position
                    when Q.compare position Q.zero >= 0
                         && Option.value_map known_size ~default:true ~f:(fun size ->
                             Q.compare position size < 0 ) ->
                      (position, index, element) :: slots
                  | _ ->
                      slots )
                | _ ->
                    slots )
            |> List.sort ~compare:(fun (position1, _, _) (position2, _, _) ->
                Q.compare position2 position1 )
            |> List.fold ~init:(AbstractValue.Set.empty, [])
                 ~f:(fun (seen, slots) ((_, _, (element, _)) as slot) ->
                   if AbstractValue.Set.mem element seen then (seen, slots)
                   else (AbstractValue.Set.add element seen, slot :: slots) )
            |> snd |> List.rev
          in
          (* a known size kept the slots below it only, so none is past the end *)
          let past_the_end index astate =
            if Option.is_some known_size then []
            else
              (* a size is never negative, which the state may not say *)
              PulseArithmetic.prune_nonnegative size astate
              >>== PulseArithmetic.prune_binop ~negated:false Le (AbstractValueOperand size)
                     (AbstractValueOperand index)
              >>|| ExecutionDomain.continue |> SatUnsat.to_list
          in
          let destroy index element astate non_disj =
            if Option.is_some known_size then destroy_element typ element model_data astate non_disj
            else
              match
                PulseArithmetic.prune_binop ~negated:false Lt (AbstractValueOperand index)
                  (AbstractValueOperand size) astate
              with
              | Unsat _ ->
                  ([], non_disj)
              | Sat _ ->
                  destroy_element typ element model_data astate non_disj
          in
          let reached_into (element, _) = Memory.exists_edge element astate ~f:(fun _ -> true) in
          let outcomes, non_disj, above =
            List.fold slots ~init:([], non_disj, `Top)
              ~f:(fun (outcomes, non_disj, above) (_, index, element) ->
                let last =
                  match above with
                  | `Top ->
                      Basic.ok_continue astate
                  | `Absent_from above ->
                      past_the_end above astate
                  | `Present ->
                      []
                in
                let outcomes, non_disj =
                  continue_with (destroy index element) (last @ outcomes, non_disj)
                in
                let above =
                  match above with
                  | `Present ->
                      `Present
                  | `Top | `Absent_from _ ->
                      if reached_into element then `Present else `Absent_from index
                in
                (limit_disjuncts outcomes, non_disj, above) )
          in
          let empty =
            match above with
            | `Absent_from lowest ->
                past_the_end lowest astate
            | `Top | `Present ->
                []
          in
          (limit_disjuncts (empty @ outcomes), non_disj)
    | _ ->
        (Basic.ok_continue astate, non_disj)


  let destructor vector : model =
   fun model_data astate non_disj ->
    dispose_elements vector model_data astate non_disj
    |> continue_with (fun astate non_disj ->
        lift_model (destroy_storage vector) model_data astate non_disj )


  (* A position into a vector is an integer, and the position [end()] stands for is tied to the
     positions of the elements by the arithmetic a loop does on them: after
     [for (auto &x : v) {}] over one element the state holds [end = begin + 1]. That position is
     kept in the vector, so leaving it alone across a reallocation makes the equation relate the
     positions of the NEW buffer to the positions of the old one, and the first element of the
     new buffer comes out equal to the first element of the old one, which the reallocation has
     just invalidated. The positions belong to the buffer, so [end()] is refreshed with it. *)
  let havoc_past_the_end path location vector trace astate =
    PulseOperations.havoc_deref_field path location vector GenericArrayBackedCollection.last_field
      trace astate


  let reallocate_internal_array path trace vector (vector_f : Invalidation.std_vector_function)
      location astate =
    let* astate, array_address =
      GenericArrayBackedCollection.eval path NoAccess location vector astate
    in
    let astate =
      match vector_f with
      | Clear ->
          astate
      | ShrinkToFit ->
          let tracked = Option.is_some (capacity_lower_bound vector astate) in
          let size =
            Memory.find_edge_opt (fst vector) (FieldAccess GenericArrayBackedCollection.size_field)
              astate
            |> Option.bind ~f:(fun (pointer, _) -> Memory.find_edge_opt pointer Dereference astate)
          in
          let capacity =
            if tracked then
              Option.bind size ~f:(fun (size, _) -> PulseArithmetic.as_constant_q astate size)
            else None
          in
          record_capacity vector capacity astate
      | _ ->
          record_capacity vector None astate
    in
    PulseOperations.invalidate_array_elements path location (StdVector vector_f) array_address
      astate
    >>| PulseOperations.invalidate_deref_access path location (StdVector vector_f) vector
          GenericArrayBackedCollection.access
    >>= PulseOperations.havoc_deref_field path location vector GenericArrayBackedCollection.field
          trace
    >>= havoc_past_the_end path location vector trace


  let shallow_copy_init_list path location this init_list ~desc astate =
    let event = Hist.call_event path location desc in
    let* astate, init_copy = PulseOperations.shallow_copy path location init_list astate in
    PulseOperations.write_deref_field path location ~ref:this GenericArrayBackedCollection.field
      ~obj:(fst init_copy, Hist.add_event event (snd init_copy))
      astate


  let init_list_constructor this init_list ~desc : model_no_non_disj =
   fun ({path; location; callee_procname} as model_data) astate ->
    let astate = initialize_backing_storage this callee_procname model_data astate in
    let astate = record_capacity this None astate in
    let size = post_size InitializerList.size_field init_list astate in
    let<**> astate =
      match size with
      | Some size ->
          Sat (GenericArrayBackedCollection.assign_size path location this size ~desc astate)
      | None ->
          GenericArrayBackedCollection.assign_size_constant path location this ~constant:IntLit.zero
            ~desc astate
    in
    let capacity =
      Option.bind size ~f:(fun (size, _) -> PulseArithmetic.as_constant_q astate size)
    in
    let astate = record_capacity this capacity astate in
    let<+> astate = shallow_copy_init_list path location this init_list ~desc astate in
    astate


  let is_move_constructor callee_procname =
    List.nth (IRAttributes.load_formal_types callee_procname) 1
    |> Option.exists ~f:Typ.is_rvalue_reference


  let init_copy_constructor this init_vector ~desc : model_no_non_disj =
   fun ({path; location; callee_procname} as model_data) astate ->
    let move = is_move_constructor callee_procname in
    let astate = initialize_backing_storage this callee_procname model_data astate in
    let astate =
      record_capacity this (if move then capacity_lower_bound init_vector astate else None) astate
    in
    let<*> astate, init_list =
      PulseOperations.eval_deref_access path Read location init_vector
        (FieldAccess GenericArrayBackedCollection.field) astate
    in
    let<*> astate, other_size =
      GenericArrayBackedCollection.to_internal_size_deref path Read location init_vector astate
    in
    let<*> astate =
      PulseOperations.write_deref_field path location ~ref:this
        GenericArrayBackedCollection.size_field ~obj:other_size astate
    in
    (* a move keeps the internal array so references to its elements stay valid; a copy also
       copies the elements, otherwise invalidating those of one vector would invalidate the other's *)
    let<*> astate, (copy, _) =
      if move then Ok (astate, init_list)
      else PulseOperations.deep_copy ~depth_max:1 path location init_list astate
    in
    (* Iterator witnesses belong to the source buffer. A copy gets new elements and must not
       retain witnesses whose invalidation would affect iterators into the source. *)
    let astate =
      if move then astate
      else
        let edges =
          Memory.fold_edges copy astate ~init:UnsafeMemory.Edges.empty
            ~f:(fun edges (access, value) ->
              match (access : Access.t) with
              | FieldAccess field
                when Fieldname.equal field
                       GenericArrayBackedCollection.Iterator.vector_positions_field
                     || Fieldname.equal field raw_end_field
                     || Fieldname.equal field raw_size_field ->
                  edges
              | _ ->
                  UnsafeMemory.Edges.add access value edges )
        in
        AbductiveDomain.set_post_edges copy edges astate
    in
    (* The elements copied above share their own fields with the source's elements: copy those too,
       or a write to a field of one vector's element would change the other vector's. *)
    let astate =
      if move then astate
      else
        Memory.fold_edges (fst init_list) astate ~init:astate
          ~f:(fun astate (access, (element, _)) ->
            match (access : Access.t) with
            | ArrayAccess _ -> (
              match Memory.find_edge_opt copy access astate with
              | Some ((element_copy, _) as element_copy_hist)
                when not (AbstractValue.equal element element_copy) ->
                  AbductiveDomain.set_post_edges element_copy UnsafeMemory.Edges.empty astate
                  |> copy_subobjects ~hist:(snd element_copy_hist) path location ~src:element
                       element_copy_hist
              | _ ->
                  astate )
            | FieldAccess _ | Dereference ->
                astate )
    in
    let<*> astate =
      PulseOperations.write_deref_field path location ~ref:this GenericArrayBackedCollection.field
        ~obj:(copy, Hist.add_call path location desc (snd init_list))
        astate
    in
    if move then
      let astate = record_capacity init_vector None astate in
      let<*> astate =
        PulseOperations.havoc_deref_field path location init_vector
          GenericArrayBackedCollection.field
          (Hist.single_call path location desc)
          astate
      in
      let<++> astate =
        GenericArrayBackedCollection.assign_size_constant path location init_vector
          ~constant:IntLit.zero ~desc astate
      in
      astate
    else Basic.ok_continue astate


  let invalidate_references vector_f vector : model_no_non_disj =
   fun {path; location} astate ->
    let event =
      Hist.call_event path location
        (Format.asprintf "%a()" Invalidation.pp_std_vector_function vector_f)
    in
    let<+> astate =
      reallocate_internal_array path (Hist.single_event event) vector vector_f location astate
    in
    astate


  let havoc_size path location vector ~desc astate =
    GenericArrayBackedCollection.assign_size path location vector
      (AbstractValue.mk_fresh (), ValueHistory.epoch)
      ~desc astate


  let invalidate_references_unknown_size vector_f vector : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    let desc = Format.asprintf "%a()" Invalidation.pp_std_vector_function vector_f in
    let<*> astate = havoc_size path location vector ~desc astate in
    invalidate_references vector_f vector model_data astate


  let invalidate_references_one_more vector_f vector : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    let desc = Format.asprintf "%a()" Invalidation.pp_std_vector_function vector_f in
    let<**> astate = GenericArrayBackedCollection.increase_size path location vector ~desc astate in
    invalidate_references vector_f vector model_data astate


  let assign_known_size vector size ~desc model_data astate =
    match size with
    | Some size ->
        GenericArrayBackedCollection.assign_size model_data.path model_data.location vector size
          ~desc astate
    | None ->
        havoc_size model_data.path model_data.location vector ~desc astate


  let assign_initializer_list vector list : model_no_non_disj =
   fun model_data astate ->
    let size = post_size InitializerList.size_field list astate in
    let<*> astate = assign_known_size vector size ~desc:"std::vector::assign()" model_data astate in
    invalidate_references Assign vector model_data astate


  let insert_count vector (count : _ FuncArg.t) : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    let rec literal = function
      | Exp.Cast (_, exp) ->
          literal exp
      | Exp.Const (Cint _) ->
          true
      | _ ->
          false
    in
    if
      (not (Typ.is_int count.typ))
      || (not (literal count.exp))
      || Option.is_none (capacity_lower_bound vector astate)
    then invalidate_references_unknown_size Insert vector model_data astate
    else
      let<**> astate =
        match post_size GenericArrayBackedCollection.size_field vector astate with
        | None ->
            Sat (havoc_size path location vector ~desc:"std::vector::insert()" astate)
        | Some (old, hist) ->
            let size = AbstractValue.mk_fresh () in
            let** astate, size =
              PulseArithmetic.eval_binop_absval size (PlusA None) old (fst count.arg_payload) astate
            in
            Sat
              (GenericArrayBackedCollection.assign_size path location vector (size, hist)
                 ~desc:"std::vector::insert()" astate )
      in
      invalidate_references Insert vector model_data astate


  let insert_initializer_list vector list : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    let<**> astate =
      match
        ( ( if Option.is_some (capacity_lower_bound vector astate) then
              post_size GenericArrayBackedCollection.size_field vector astate
            else None )
        , post_size InitializerList.size_field list astate )
      with
      | Some (old, hist), Some (count, _) ->
          let size = AbstractValue.mk_fresh () in
          let** astate, size =
            PulseArithmetic.eval_binop_absval size (PlusA None) old count astate
          in
          Sat
            (GenericArrayBackedCollection.assign_size path location vector (size, hist)
               ~desc:"std::vector::insert()" astate )
      | _ ->
          Sat (havoc_size path location vector ~desc:"std::vector::insert()" astate)
    in
    invalidate_references Insert vector model_data astate


  let assign_count vector FuncArg.{arg_payload= count; typ} : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    (* [assign(first, last)] has the same arity *)
    if Typ.is_int typ then
      let<*> astate =
        GenericArrayBackedCollection.assign_size path location vector count
          ~desc:"std::vector::assign()" astate
      in
      invalidate_references Assign vector model_data astate
    else invalidate_references_unknown_size Assign vector model_data astate


  let invalidate_references_with_ret vector_f vector : model_no_non_disj =
   fun ({ret= ret_id, _} as model_data) astate ->
    PulseOperations.write_id ret_id vector astate
    |> invalidate_references vector_f vector model_data


  let assign vector (rhs : _ FuncArg.t) : model =
   fun ({path; location} as model_data) astate non_disj ->
    if is_move_constructor model_data.callee_procname then
      let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
      let<*> astate, array =
        GenericArrayBackedCollection.eval path Read location rhs.arg_payload astate
      in
      let<*> astate, size =
        GenericArrayBackedCollection.to_internal_size_deref path Read location rhs.arg_payload
          astate
      in
      lift_model (invalidate_references Assign vector) model_data astate non_disj
      |> continue_with (fun astate non_disj ->
          let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
          let ( let<**> ) x f = bind_sat_result non_disj x f in
          let<*> astate =
            PulseOperations.write_deref_field path location ~ref:vector
              GenericArrayBackedCollection.field ~obj:array astate
          in
          let<*> astate =
            GenericArrayBackedCollection.assign_size path location vector size
              ~desc:"std::vector::operator=()" astate
          in
          let astate = record_capacity rhs.arg_payload None astate in
          let<*> astate =
            PulseOperations.havoc_deref_field path location rhs.arg_payload
              GenericArrayBackedCollection.field
              (Hist.single_call path location "std::vector::operator=()")
              astate
          in
          let<**> astate =
            GenericArrayBackedCollection.assign_size_constant path location rhs.arg_payload
              ~constant:IntLit.zero ~desc:"std::vector::operator=()" astate
          in
          (Basic.ok_continue (PulseOperations.write_id (fst model_data.ret) vector astate), non_disj) )
    else
      let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
      let rec object_typ typ =
        match typ.Typ.desc with Tptr (typ, _) -> object_typ typ | _ -> typ
      in
      let size =
        if InitializerList.is_type (object_typ rhs.typ) then
          post_size InitializerList.size_field rhs.arg_payload astate
        else if Option.is_some (capacity_lower_bound rhs.arg_payload astate) then
          post_size GenericArrayBackedCollection.size_field rhs.arg_payload astate
        else None
      in
      let<*> astate =
        match size with
        | Some size ->
            GenericArrayBackedCollection.assign_size path location vector size
              ~desc:"std::vector::operator=()" astate
        | None ->
            Ok astate
      in
      lift_model (invalidate_references_with_ret Assign vector) model_data astate non_disj


  let at ~desc vector index : model_no_non_disj =
   fun {path; location; ret} astate ->
    let event = Hist.call_event path location desc in
    let<+> astate, (addr, hist) =
      GenericArrayBackedCollection.element path location vector (fst index) astate
    in
    PulseOperations.write_id (fst ret) (addr, Hist.add_event event hist) astate


  let last_index path location vector astate =
    let=* astate, (size, _) =
      GenericArrayBackedCollection.to_internal_size_deref path Read location vector astate
    in
    PulseArithmetic.eval_binop (AbstractValue.mk_fresh ()) (MinusA None) (AbstractValueOperand size)
      (ConstOperand (Cint IntLit.one)) astate


  (* the return type is checked because [std::vector<bool>] can return its elements by value *)
  let front ~desc vector : model_no_non_disj =
   fun ({ret= _, ret_typ} as model_data) astate ->
    if Typ.is_pointer ret_typ then
      let index_zero = AbstractValue.mk_fresh () in
      let<**> astate = PulseArithmetic.and_eq_int index_zero IntLit.zero astate in
      at ~desc vector (index_zero, ValueHistory.epoch) model_data astate
    else Basic.nondet ~desc model_data astate


  let back ~desc vector : model_no_non_disj =
   fun ({path; location; ret= _, ret_typ} as model_data) astate ->
    if Typ.is_pointer ret_typ then
      let<**> astate, last = last_index path location vector astate in
      at ~desc vector (last, ValueHistory.epoch) model_data astate
    else Basic.nondet ~desc model_data astate


  let data ~desc vector : model_no_non_disj =
   fun {path; location; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<+> astate, (arr_addr, arr_hist) =
      GenericArrayBackedCollection.eval path Read location vector astate
    in
    PulseOperations.write_id ret_id (arr_addr, Hist.add_event event arr_hist) astate


  (* For a container whose iterator is a raw pointer the past-the-end position is the return
     value itself, so there is no iterator object to point into the way [vector_end] does.

     There is no iterator object to record a search range in, so the array, which [begin] returns,
     records the past-the-end pointer [end] returns and the size the vector has then, as
     [vector_end] does in the iterator: a search over the raw-pointer range can then enumerate the
     elements ([Algorithm]). The past-the-end pointer itself gets no edges: an address with edges
     is a cell of its own, distinct from the array's, and an empty vector's begin and end are
     equal. *)
  let end_pointer ~desc vector : model_no_non_disj =
   fun {path; location; callee_procname; ret= ret_id, _} astate ->
    let event = Hist.call_event path location desc in
    let<*> astate, ((pointer_addr, pointer_hist) as pointer) =
      GenericArrayBackedCollection.eval_pointer_to_last_element path location vector astate
    in
    let<+> astate =
      if fbvector_with_standard_allocator callee_procname then
        let* astate, array = GenericArrayBackedCollection.eval path Read location vector astate in
        let+ astate, size =
          GenericArrayBackedCollection.to_internal_size_deref path Read location vector astate
        in
        let record field value astate =
          let cell = (AbstractValue.mk_fresh (), pointer_hist) in
          Memory.add_edge path array (FieldAccess field) cell location astate
          |> Memory.add_edge path cell Dereference value location
        in
        record raw_end_field pointer astate |> record raw_size_field size
      else Ok astate
    in
    PulseOperations.write_id ret_id (pointer_addr, Hist.add_event event pointer_hist) astate


  let vector_begin ~desc vector iter : model_no_non_disj =
   fun {path; location; callee_procname} astate ->
    let event = Hist.call_event path location desc in
    let index_zero = AbstractValue.mk_fresh () in
    let<**> astate = PulseArithmetic.and_eq_int index_zero IntLit.zero astate in
    let<*> astate =
      GenericArrayBackedCollection.Iterator.point_into path location event ~collection:vector ~iter
        ~index:index_zero ~track_vector_index:(tracked_positions vector astate) astate
    in
    let astate =
      if has_standard_allocator callee_procname then
        GenericArrayBackedCollection.Iterator.record_search_index iter (index_zero, snd iter) astate
      else GenericArrayBackedCollection.Iterator.forget_search_index iter astate
    in
    Basic.ok_continue astate


  let vector_end ~desc vector iter : model_no_non_disj =
   fun {path; location; callee_procname} astate ->
    let event = Hist.call_event path location desc in
    let<*> astate, (arr_addr, _) =
      GenericArrayBackedCollection.eval path Read location vector astate
    in
    let<*> astate, (pointer_addr, _) =
      GenericArrayBackedCollection.eval_pointer_to_last_element path location vector astate
    in
    let pointer_hist = Hist.add_event event (snd iter) in
    let pointer_val = (pointer_addr, pointer_hist) in
    let<*> astate =
      PulseOperations.write_deref_field path location ~ref:iter GenericArrayBackedCollection.field
        ~obj:(arr_addr, pointer_hist) astate
    in
    let<*> astate =
      PulseOperations.write_field path location ~ref:iter
        GenericArrayBackedCollection.Iterator.internal_pointer ~obj:pointer_val astate
    in
    let<*> astate =
      if has_standard_allocator callee_procname then
        let* astate, search_size =
          GenericArrayBackedCollection.to_internal_size_deref path Read location vector astate
        in
        let astate =
          GenericArrayBackedCollection.Iterator.record_search_index iter search_size astate
        in
        let+ astate, _ =
          PulseOperations.eval_access path NoAccess location pointer_val Dereference astate
        in
        astate
      else Ok (GenericArrayBackedCollection.Iterator.forget_search_index iter astate)
    in
    match post_size GenericArrayBackedCollection.size_field vector astate with
    | None ->
        Basic.ok_continue astate
    | Some _ when not (tracked_positions vector astate) ->
        Basic.ok_continue astate
    | Some size ->
        let<*> astate, position =
          PulseOperations.eval_access path NoAccess location pointer_val Dereference astate
        in
        let<+> astate =
          GenericArrayBackedCollection.Iterator.record_vector_index path location position size
            astate
        in
        astate


  let clear_storage vector : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    let<**> astate =
      GenericArrayBackedCollection.assign_size_constant path location vector ~constant:IntLit.zero
        ~desc:"std::vector::clear()" astate
    in
    invalidate_references Clear vector model_data astate


  let clear vector : model =
   fun model_data astate non_disj ->
    dispose_elements vector model_data astate non_disj
    |> continue_with (fun astate non_disj ->
        lift_model (clear_storage vector) model_data astate non_disj )


  let rec is_integer_literal = function
    | Exp.Const (Cint _) ->
        true
    | Exp.Cast (_, exp) ->
        is_integer_literal exp
    | _ ->
        false


  let reserve_storage vector (requested : _ FuncArg.t) : model_no_non_disj =
   fun {path; location} astate ->
    let capacity = capacity_lower_bound vector astate in
    (* Other vector models can understate size (notably initializer-list construction). Do not
       prove a no-op from an arithmetic result or establish a growth bound on an untracked size. *)
    let requested_constant =
      if is_integer_literal requested.exp then
        PulseArithmetic.as_constant_q astate (fst requested.arg_payload)
      else None
    in
    let no_reallocation =
      match (capacity, requested_constant) with
      | Some capacity, Some requested ->
          Q.compare requested Q.zero >= 0 && Q.compare requested capacity <= 0
      | _ ->
          false
    in
    if no_reallocation then Basic.ok_continue astate
    else
      let hist = Hist.single_call path location "std::vector::reserve()" in
      let<+> astate =
        reallocate_internal_array path hist vector Reserve location astate
        >>| AddressAttributes.std_vector_reserve (fst vector)
      in
      let bound =
        match (capacity, requested_constant) with Some _, Some _ -> requested_constant | _ -> None
      in
      record_capacity vector bound astate


  (* A direct capacity()+1 argument cannot be a non-reallocating reserve. Recognize only adjacent
     calls in one CFG node with identical receivers and no intervening writes/calls. *)
  let immediate_capacity_growth (model_data : model_data) (requested : _ FuncArg.t) =
    let rec uncast (exp : Exp.t) = match exp with Exp.Cast (_, exp) -> uncast exp | exp -> exp in
    let one exp = match uncast exp with Exp.Const (Cint n) -> IntLit.isone n | _ -> false in
    let capacity_id =
      match uncast requested.exp with
      | Exp.BinOp (PlusA _, left, right) -> (
        match (uncast left, uncast right) with
        | Exp.Var id, _ when one right ->
            Some id
        | _, Exp.Var id when one left ->
            Some id
        | _ ->
            None )
      | _ ->
          None
    in
    Option.exists capacity_id ~f:(fun capacity_id ->
        List.exists (Procdesc.get_nodes model_data.analysis_data.proc_desc) ~f:(fun node ->
            let same_receiver loads (left : Exp.t) (right : Exp.t) =
              let left, right = (uncast left, uncast right) in
              Exp.equal left right
              ||
              match (left, right) with
              | Exp.Var left, Exp.Var right ->
                  Option.exists (Ident.Map.find_opt left loads) ~f:(fun source ->
                      Option.exists (Ident.Map.find_opt right loads) ~f:(Exp.equal source) )
              | _ ->
                  false
            in
            let supported_handler =
              (not
                 (Instrs.exists (Procdesc.Node.get_instrs node) ~f:(function
                   | Sil.Call (_, Exp.Const (Cfun proc), _, _, _) ->
                       Procname.is_destructor proc
                   | _ ->
                       false )) )
              && (not (List.is_empty (Procdesc.Node.get_exn node)))
              &&
              let visited = ref Procdesc.NodeSet.empty in
              let rec clear_path node =
                if Procdesc.NodeSet.mem node !visited then true
                else (
                  visited := Procdesc.NodeSet.add node !visited ;
                  if
                    Instrs.exists (Procdesc.Node.get_instrs node) ~f:(function
                      | Sil.Metadata (TryExit _) ->
                          true
                      | _ ->
                          false )
                  then true
                  else if
                    Instrs.exists (Procdesc.Node.get_instrs node) ~f:(function
                      | Sil.Call (_, Exp.Const (Cfun proc), _, _, _) ->
                          Procname.is_destructor proc
                      | _ ->
                          false )
                  then false
                  else List.for_all (Procdesc.Node.get_succs node) ~f:clear_path )
              in
              List.for_all (Procdesc.Node.get_succs node) ~f:clear_path
            in
            let rec scan loads previous = function
              | [] ->
                  false
              | Sil.Call ((ret, _), Exp.Const (Cfun callee), [(receiver, _); (count, _)], loc, _)
                :: rest
                when Ident.equal ret (fst model_data.ret)
                     && Procname.equal callee model_data.callee_procname
                     && Location.equal loc model_data.location
                     && Exp.equal count requested.exp -> (
                match previous with
                | Some (id, capacity_callee, capacity_receiver)
                  when Ident.equal id capacity_id
                       && String.equal (Procname.get_method capacity_callee) "capacity"
                       && Option.equal Typ.Name.equal
                            (Procname.get_class_type_name capacity_callee)
                            (Procname.get_class_type_name callee)
                       && same_receiver loads receiver capacity_receiver ->
                    true
                | _ ->
                    scan Ident.Map.empty None rest )
              | Sil.Call ((ret, _), Exp.Const (Cfun callee), [(receiver, _)], _, _) :: rest ->
                  if String.equal (Procname.get_method callee) "capacity" then
                    scan loads (Some (ret, callee, receiver)) rest
                  else scan Ident.Map.empty None rest
              | Sil.Load {id; e} :: rest ->
                  scan (Ident.Map.add id e loads) previous rest
              | Sil.Metadata _ :: rest ->
                  scan loads previous rest
              | _ :: rest ->
                  scan Ident.Map.empty None rest
            in
            supported_handler
            && scan Ident.Map.empty None
                 (Array.to_list
                    (Instrs.get_underlying_not_reversed (Procdesc.Node.get_instrs node)) ) ) )


  let relocation_constructor (model_data : model_data) =
    let standard_allocator =
      let open ProcnameDispatcher.TypName in
      make_dispatcher [-"std" &:: "allocator" &::.*--> ()]
    in
    match Procname.get_class_type_name model_data.callee_procname with
    | Some
        (CppClass
           { template_spec_info=
               Template
                 {args= TType ({desc= Tstruct name} as typ) :: TType {desc= Tstruct allocator} :: _}
           } )
      when Option.is_some (standard_allocator () allocator)
           && Option.value_map
                ( Tenv.find_cpp_destructor model_data.analysis_data.tenv name
                |> Option.bind ~f:IRAttributes.load )
                ~default:false
                ~f:(fun attrs -> attrs.ProcAttributes.is_cpp_implicit) -> (
        let rec scalar typ =
          match typ.Typ.desc with
          | Tint _ | Tfloat _ ->
              true
          | Tarray {elt} ->
              scalar elt
          | _ ->
              false
        in
        if
          not
            (Option.exists (Tenv.lookup model_data.analysis_data.tenv name)
               ~f:(fun (info : Struct.t) ->
                 List.is_empty info.supers
                 && List.for_all info.fields ~f:(fun (field : Struct.field) -> scalar field.typ) )
            )
        then None
        else
          let constructors =
            Tenv.find_cpp_constructor model_data.analysis_data.tenv name
            |> List.filter_map ~f:(fun proc ->
                IRAttributes.load proc
                |> Option.map ~f:(fun (attrs : ProcAttributes.t) -> (proc, attrs)) )
          in
          let supported (attrs : ProcAttributes.t) =
            attrs.ProcAttributes.is_defined && (not attrs.is_cpp_deleted)
            && ProcAttributes.equal_access attrs.access Public
            && Int.equal (List.length attrs.formals) 2
            && Option.is_some attrs.cpp_constructor_is_nothrow
          in
          let copies =
            List.filter constructors ~f:(fun (_, (attrs : ProcAttributes.t)) ->
                attrs.is_cpp_copy_ctor && supported attrs
                && List.mem attrs.const_formals 1 ~equal:Int.equal )
          in
          let moves =
            List.filter constructors ~f:(fun (_, (attrs : ProcAttributes.t)) ->
                (not attrs.is_cpp_deleted)
                && ( attrs.is_cpp_move_ctor
                   || List.exists attrs.formals ~f:(fun (_, formal, _) ->
                       Typ.equal formal (Typ.mk (Tptr (typ, Pk_rvalue_reference))) ) ) )
          in
          match (copies, moves) with
          | [copy], [] ->
              Some (typ, copy)
          | [copy], [((_, attrs) as move)] when attrs.is_cpp_move_ctor && supported attrs -> (
            match attrs.cpp_constructor_is_nothrow with
            | Some true ->
                Some (typ, move)
            | Some false ->
                Some (typ, copy)
            | None ->
                None )
          | _ ->
              None )
    | _ ->
        None


  let reserve vector requested : model =
   fun ({path; location} as model_data) astate non_disj ->
    let fallback = lift_model (reserve_storage vector requested) in
    let tracked_singleton =
      Option.is_some (capacity_lower_bound vector astate)
      && Option.exists
           ( Memory.find_edge_opt (fst vector) (FieldAccess GenericArrayBackedCollection.size_field)
               astate
           |> Option.bind ~f:(fun (pointer, _) -> Memory.find_edge_opt pointer Dereference astate)
           )
           ~f:(fun (size, _) ->
             Option.exists (PulseArithmetic.as_constant_q astate size) ~f:(Q.equal Q.one) )
    in
    if (not tracked_singleton) || not (immediate_capacity_growth model_data requested) then
      fallback model_data astate non_disj
    else
      match relocation_constructor model_data with
      | None ->
          fallback model_data astate non_disj
      | Some (typ, (constructor, attrs))
        when Option.exists (Procdesc.load constructor) ~f:(fun desc ->
                 not
                   (Procdesc.fold_instrs desc ~init:false ~f:(fun found _ instr ->
                        found || match instr with Sil.Metadata (TryEntry _) -> true | _ -> false )
                   ) ) ->
          let ( let<**> ) x f = bind_sat_result non_disj x f in
          let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
          let<**> astate, dst =
            Basic.alloc_value_address typ ~desc:"std::vector::reserve()" model_data astate
          in
          let index = AbstractValue.mk_fresh () in
          let<**> astate = PulseArithmetic.and_eq_int index IntLit.zero astate in
          let<*> astate, source =
            GenericArrayBackedCollection.element path location vector index astate
          in
          let<**> astate = PulseArithmetic.and_positive (fst source) astate in
          let arg value typ =
            { FuncArg.arg_payload= ValueOrigin.unknown value
            ; typ
            ; exp= Exp.Var (Ident.create_fresh Ident.kprimed) }
          in
          let this_type, source_type =
            match attrs.formals with
            | [(_, this_type, _); (_, source_type, _)] ->
                (this_type, source_type)
            | _ ->
                assert false
          in
          model_data.dispatch_call_eval_args model_data.analysis_data path model_data.ret
            (Const (Cfun constructor))
            [arg dst this_type; arg source source_type]
            location CallFlags.default astate non_disj (Some constructor)
          |> fun (outcomes, non_disj) ->
          let outcomes =
            if Option.value attrs.cpp_constructor_is_nothrow ~default:false then
              List.concat_map outcomes ~f:(function
                | Ok (ExceptionRaised astate) ->
                    Basic.early_exit ~kind:UnknownExit model_data astate
                | Recoverable (ExceptionRaised astate, errors) ->
                    Basic.early_exit ~kind:UnknownExit model_data astate
                    |> List.map ~f:(fun state -> PulseResult.append_errors errors state)
                | state ->
                    [state] )
            else outcomes
          in
          let unsupported_exit =
            Option.equal Bool.equal attrs.cpp_constructor_is_nothrow (Some false)
            && List.exists outcomes ~f:(function
              | Ok (Stopped (ExitProgram _)) | Recoverable (Stopped (ExitProgram _), _) ->
                  true
              | _ ->
                  false )
          in
          if unsupported_exit then fallback model_data astate non_disj
          else
            continue_with
              (fun astate non_disj ->
                fallback model_data astate non_disj
                |> continue_with (fun astate non_disj ->
                    let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
                    let<*> astate, array =
                      GenericArrayBackedCollection.eval path Read location vector astate
                    in
                    let astate =
                      Memory.add_edge path array
                        (ArrayAccess (StdTyp.void, index))
                        dst location astate
                    in
                    (Basic.ok_continue astate, non_disj) ) )
              (outcomes, non_disj)
      | Some _ ->
          fallback model_data astate non_disj


  let pop_storage vector ~desc : model_no_non_disj =
   fun {path; location} astate ->
    let<**> astate, last = last_index path location vector astate in
    let<*> astate, array = GenericArrayBackedCollection.eval path Read location vector astate in
    let<*> astate, element =
      GenericArrayBackedCollection.eval_element path location array last astate
    in
    let astate = invalidate_element path location (StdVector PopBack) element astate in
    let astate =
      Memory.add_edge path array
        (ArrayAccess (StdTyp.void, last))
        (AbstractValue.mk_fresh (), Hist.single_call path location desc)
        location astate
    in
    let<++> astate = GenericArrayBackedCollection.decrease_size path location vector ~desc astate in
    astate


  let pop_back vector ~desc : model =
   fun ({path; location; callee_procname} as model_data) astate non_disj ->
    let finish astate non_disj = lift_model (pop_storage vector ~desc) model_data astate non_disj in
    match element_type callee_procname with
    | Some ({desc= Tstruct _} as typ) ->
        let ( let<**> ) x f = bind_sat_result non_disj x f in
        let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
        let<**> astate, last = last_index path location vector astate in
        let<*> astate, element =
          GenericArrayBackedCollection.element path location vector last astate
        in
        destroy_element typ element model_data astate non_disj |> continue_with finish
    | _ ->
        finish astate non_disj


  let reallocate_unless_reserved ?size path location vector vector_f ~desc astate =
    match vector_f with
    | None ->
        Ok astate
    | Some vector_f ->
        let capacity = capacity_lower_bound vector astate in
        let* astate, size =
          match size with
          | Some size ->
              Ok (astate, size)
          | None ->
              GenericArrayBackedCollection.to_internal_size_deref path Read location vector astate
        in
        let size_constant = PulseArithmetic.as_constant_q astate (fst size) in
        let reserved = AddressAttributes.is_std_vector_reserved (fst vector) astate in
        let exceeds_bound =
          match (capacity, size_constant) with
          | Some capacity, Some size ->
              Q.compare size capacity > 0
          | _ ->
              false
        in
        let within_bound =
          match (capacity, size_constant) with
          | Some capacity, Some size ->
              Q.compare size capacity <= 0
          | _ ->
              false
        in
        let skip_reallocation = within_bound || (reserved && not exceeds_bound) in
        let* astate =
          if skip_reallocation then
            (* Unknown growth retains the existing reserve approximation. Its capacity proof is
               forgotten below, so a later reserve cannot silently rely on skipped growth. *)
            Ok astate
          else
            reallocate_internal_array path
              (Hist.single_call path location desc)
              vector vector_f location astate
        in
        (* Write even when the callee has no bound: a caller's bound must not survive unsupported
           summary growth. Successful reallocation establishes capacity >= the resulting size. *)
        let bound =
          if skip_reallocation then
            match (capacity, size_constant) with Some _, Some _ -> capacity | _ -> None
          else if Option.is_some capacity then size_constant
          else None
        in
        Ok (record_capacity vector bound astate)


  let is_scalar typ = Typ.is_int typ || Typ.is_pointer typ

  (* The pushed value can be an element of the vector itself, so it is read before the vector
     reallocates. Elements of class type would need their constructor. *)
  let read_pushed_value path location callee_procname (value : _ FuncArg.t option) astate =
    match (Procname.get_class_type_name callee_procname, value) with
    | ( Some (CppClass {template_spec_info= Template {args= TType elem_typ :: _}})
      , Some
          { arg_payload
          ; typ= {Typ.desc= Tptr (value_typ, (Pk_lvalue_reference | Pk_rvalue_reference))} } )
      when is_scalar elem_typ && is_scalar value_typ ->
        let+ astate, v =
          PulseOperations.eval_access path Read location arg_payload Dereference astate
        in
        (astate, Some v)
    | _ ->
        Ok (astate, None)


  (* what the pushed value owns stays reachable from the vector *)
  let write_last_element path location vector pushed astate =
    match pushed with
    | None ->
        Sat (Ok astate)
    | Some v ->
        let** astate, last = last_index path location vector astate in
        Sat
          (let* astate, elem =
             GenericArrayBackedCollection.element path location vector last astate
           in
           PulseOperations.write_deref path location ~ref:elem ~obj:v astate )


  (* When the element could not be constructed -- its constructor is not captured, which is the
     case for [std::unique_ptr], whose pointer-constructor libc++ never exposes to the frontend --
     the model must not go on to claim that the arguments were dropped. With no model at all Pulse
     reports nothing here, because an unknown callee may take ownership of a pointer handed to it;
     a model that summarises the call and silently forgets a pointer argument is strictly LESS
     sound than having none, and that is what reported the new'd object leaked. Keep such an
     argument reachable from the vector, which is the criterion the leak check actually uses --
     the same reasoning [tie_inserted_value] records for the insertions. A reference to a pointer
     and a reference to an object are tied: those are the arguments that can carry ownership, an
     object through the owning wrapper it is or holds. *)
  let tie_unconstructed_args path location vector (args : _ FuncArg.t list) astate =
    List.fold args ~init:(Sat (Ok astate)) ~f:(fun acc (arg : _ FuncArg.t) ->
        let** astate = acc in
        (* a scalar's value is behind the reference; an object's fields hang off its address, so
           that address is what has to be tied *)
        let tied =
          match arg.FuncArg.typ.Typ.desc with
          | Tptr (value_typ, (Pk_lvalue_reference | Pk_rvalue_reference))
            when Typ.is_pointer value_typ ->
              Some `Dereference
          | Tptr ({desc= Tstruct _}, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
              Some `Object
          | _ ->
              None
        in
        match tied with
        | None ->
            Sat (Ok astate)
        | Some tied ->
            Sat
              (let* astate, v =
                 match tied with
                 | `Dereference ->
                     PulseOperations.eval_access path Read location arg.FuncArg.arg_payload
                       Dereference astate
                 | `Object ->
                     Ok (astate, arg.FuncArg.arg_payload)
               in
               let* astate, elem =
                 GenericArrayBackedCollection.element path location vector
                   (AbstractValue.mk_fresh ()) astate
               in
               PulseOperations.write_deref path location ~ref:elem ~obj:v astate ) )


  (* An insertion does not put its value at the end the way [push_back] does, and the position is
     usually not known, so the value is written into an element at an unconstrained index: what
     keeps an owner from looking leaked is that it is reachable from the vector at all, not where
     it sits. The write happens after the wrapped model, because an insertion may reallocate. *)
  let tie_inserted_value vector (value : _ FuncArg.t) (model : model_no_non_disj) :
      model_no_non_disj =
   fun ({path; location; callee_procname} as model_data) astate ->
    let<*> astate, inserted = read_pushed_value path location callee_procname (Some value) astate in
    match inserted with
    | None ->
        (* a class element: keep the argument reachable from the vector, as [emplace_back] does *)
        model model_data astate
        |> List.concat_map ~f:(fun exec_result ->
            match (exec_result : _ AccessResult.t) with
            | Ok (ExecutionDomain.ContinueProgram astate) ->
                tie_unconstructed_args path location vector [value] astate
                >>|| ExecutionDomain.continue |> SatUnsat.to_list
            | _ ->
                [exec_result] )
    | Some v ->
        model model_data astate
        |> List.map ~f:(fun exec_result ->
            let* exec = exec_result in
            match (exec : ExecutionDomain.t) with
            | ContinueProgram astate ->
                let+ astate =
                  let* astate, elem =
                    GenericArrayBackedCollection.element path location vector
                      (AbstractValue.mk_fresh ()) astate
                  in
                  PulseOperations.write_deref path location ~ref:elem ~obj:v astate
                in
                ExecutionDomain.ContinueProgram astate
            | _ ->
                Ok exec )


  let push_back_common ?value vector ~vector_f ~desc : model_no_non_disj =
   fun {path; location; callee_procname; ret= ret_id, _} astate ->
    let<*> astate, pushed = read_pushed_value path location callee_procname value astate in
    let<**> astate = GenericArrayBackedCollection.increase_size path location vector ~desc astate in
    let<*> astate = reallocate_unless_reserved path location vector vector_f ~desc astate in
    let<**> astate = write_last_element path location vector pushed astate in
    (* [pushed] is [None] for a class element whose constructor was not run: keep the argument
       reachable from the vector, as [emplace_back] does, so that what it owns is not left
       without an owner *)
    let<++> astate =
      match (pushed, value) with
      | None, Some value ->
          tie_unconstructed_args path location vector [value] astate
      | _ ->
          Sat (Ok astate)
    in
    PulseOperations.write_id ret_id
      (fst vector, Hist.add_call path location desc (snd vector))
      astate


  (* attach a constructed element [dst] to the vector, which grows by one; the arguments
     [keep_reachable] are then tied to the vector as [push_back_common] ties an unconstructed one,
     after the growth, which would forget them *)
  let place_element ?(keep_reachable = []) vector ~vector_f ~desc ~ret
      ({path; location} as model_data) dst astate non_disj =
    let ( let<**> ) x f = bind_sat_result non_disj x f in
    let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
    let<**> astate = GenericArrayBackedCollection.increase_size path location vector ~desc astate in
    let<*> astate = reallocate_unless_reserved path location vector vector_f ~desc astate in
    let<**> astate, last = last_index path location vector astate in
    let<*> astate, array = GenericArrayBackedCollection.eval path Read location vector astate in
    let astate = Memory.add_edge path array (ArrayAccess (StdTyp.void, last)) dst location astate in
    let<**> astate = tie_unconstructed_args path location vector keep_reachable astate in
    let ret_value =
      match ret with
      | `Vector ->
          vector
      | `Element ->
          (* since C++17 the new element is returned by reference *)
          (fst dst, Hist.add_call path location desc (snd dst))
    in
    (Basic.ok_continue (PulseOperations.write_id (fst model_data.ret) ret_value astate), non_disj)


  (* A trivially copyable element is a copy of its source's bytes: [dst] gets the source's own
     fields, nested records included, and they hold the very values the source's fields hold. The
     fields are copies rather than shared cells, so a later write to either side stays on its side.
     Only the fields the source already has in the state are copied; the others are as unknown in
     the element as they are in the source. *)
  (* [push_back] or [emplace_back] of a trivially copyable class from an object of that class, with
     [std::allocator]: the element is a copy of the object. A [const T&] or [T&&] source selects the
     class's copy or move constructor, which is trivial: it copies the bytes and does nothing else,
     and its declaration is often not in the tenv anyway. A non-const lvalue may select a
     constructor template instead, and another allocator's [construct] may do more, so those keep
     [fallback]. *)
  let copy_trivially_copyable_element vector (args : _ FuncArg.t list) typ ~vector_f ~desc ~ret
      ~fallback : model =
   fun ({path; location; callee_procname} as model_data) astate non_disj ->
    let source_typs =
      match IRAttributes.load_formal_types callee_procname with
      | _this :: formals when Int.equal (List.length formals) (List.length args) ->
          formals
      | _ ->
          List.map args ~f:(fun (arg : _ FuncArg.t) -> arg.FuncArg.typ)
    in
    let selects_trivial_copy_or_move (source_typ : Typ.t) =
      match source_typ.desc with
      | Tptr (source, Pk_lvalue_reference) ->
          Typ.is_const source.Typ.quals && Typ.equal_ignore_quals source typ
      | Tptr (source, Pk_rvalue_reference) ->
          (not (Typ.is_const source.Typ.quals)) && Typ.equal_ignore_quals source typ
      | _ ->
          false
    in
    match (args, source_typs) with
    | [arg], [source_typ]
      when constructs_with_standard_allocator callee_procname
           && selects_trivial_copy_or_move source_typ ->
        let ( let<**> ) x f = bind_sat_result non_disj x f in
        let src = arg.FuncArg.arg_payload in
        let<**> astate = Sat (PulseOperations.check_addr_access path Read location src astate) in
        let<**> astate, dst = Basic.alloc_value_address typ ~desc model_data astate in
        let astate =
          copy_subobjects
            ~hist:(Hist.single_call path location desc)
            path location ~src:(fst src) dst astate
        in
        (* the copy has only the fields the source has in the state, within [copy_subobjects]'
           bounds (a source received by reference in a helper has none yet): the source is tied to
           the vector too, so that what it owns stays reachable from the vector *)
        place_element
          ~keep_reachable:[{arg with FuncArg.typ= source_typ}]
          vector ~vector_f ~desc ~ret model_data dst astate non_disj
    | _ ->
        fallback model_data astate non_disj


  (* Build the new element by running its real C++ constructor on a fresh cell and hanging that
     cell off the array, instead of storing an argument as if it were already the element.
     [read_pushed_value] ties an argument to the new element only when both are scalars -- its own
     comment says "Elements of class type would need their constructor" -- so without this a class
     element is never constructed and whatever the argument owns acquires no owner at all. That is
     why [emplace_back] into a [vector<unique_ptr<T>>] used to report the new'd object leaked.
     [args] are the constructor's arguments: one for [push_back], however many for [emplace_back]
     (none is a default construction). *)
  let construct_element_in_place vector (args : _ FuncArg.t list) ~vector_f ~desc ~ret ~fallback :
      model =
   fun ({path; location; callee_procname; analysis_data= {tenv}} as model_data) astate non_disj ->
    match element_type callee_procname with
    | Some ({desc= Tstruct _} as typ) when Tenv.is_trivially_copyable tenv typ ->
        copy_trivially_copyable_element vector args typ ~vector_f ~desc ~ret ~fallback model_data
          astate non_disj
    | Some ({desc= Tstruct class_name} as typ) ->
        let pointer_typ = Typ.mk (Tptr (typ, Pk_pointer)) in
        (* the callee's own formals give the declared parameter types; fall back to the actuals'
           types when they do not line up *)
        let source_typs =
          match IRAttributes.load_formal_types callee_procname with
          | _this :: formals when Int.equal (List.length formals) (List.length args) ->
              formals
          | _ ->
              List.map args ~f:(fun (arg : _ FuncArg.t) -> arg.FuncArg.typ)
        in
        let actuals = pointer_typ :: source_typs in
        (* shared by the tenv-constructor path and the modelled-constructor paths below *)
        let place_in_vector = place_element vector ~vector_f ~desc ~ret model_data in
        let constructor =
          let exact_reference formal actual =
            Typ.equal_ignore_quals formal actual
            && List.exists Typ.overloading_resolution ~f:(fun matches -> matches formal actual)
          in
          (* A compatible const reference can bind an rvalue, but an exact rvalue-reference
             overload wins. Do not let method order select an undeclared copy constructor. *)
          let comparisons =
            if has_standard_allocator callee_procname then
              exact_reference :: Typ.overloading_resolution
            else Typ.overloading_resolution
          in
          List.find_map comparisons ~f:(fun compare ->
              List.find (Tenv.find_cpp_constructor tenv class_name) ~f:(fun proc ->
                  (not
                     (Option.exists (IRAttributes.load proc) ~f:(fun (attrs : ProcAttributes.t) ->
                          attrs.is_cpp_deleted ) ) )
                  && List.equal compare (IRAttributes.load_formal_types proc) actuals ) )
        in
        let legacy =
          has_destructor_effects tenv class_name && has_pointer_members tenv class_name
        in
        let supported =
          legacy
          ||
          (* Extend construction only to implicit copies/moves of string records. Arbitrary
             user constructors, bases or members may run exception-handling code that the
             existing scalar fallback deliberately does not execute. *)
          has_standard_allocator callee_procname
          &&
          let standard_name expected name =
            String.is_prefix (QualifiedCppName.to_qual_string name) ~prefix:"std::"
            && Option.exists (QualifiedCppName.extract_last name) ~f:(fun (last, _) ->
                String.equal
                  (String.lsplit2 last ~on:'<' |> Option.value_map ~default:last ~f:fst)
                  expected )
          in
          let char_template expected = function
            | { Typ.desc=
                  Tstruct (CppClass {name; template_spec_info= Template {args= [TType char]}}) } ->
                Typ.equal char StdTyp.char && standard_name expected name
            | _ ->
                false
          in
          let supported_field ({Struct.typ} : Struct.field) =
            match typ.Typ.desc with
            | Tint _ | Tfloat _ ->
                true
            | Tstruct
                (CppClass
                   { name
                   ; template_spec_info= Template {args= [TType char; TType traits; TType alloc]} }
                  ) ->
                standard_name "basic_string" name && Typ.equal char StdTyp.char
                && char_template "char_traits" traits
                && char_template "allocator" alloc
            | _ ->
                false
          in
          Option.exists constructor ~f:(fun constructor ->
              Option.exists (IRAttributes.load constructor) ~f:(fun (attrs : ProcAttributes.t) ->
                  attrs.is_defined && attrs.is_cpp_implicit
                  && (attrs.is_cpp_copy_ctor || attrs.is_cpp_move_ctor) ) )
          && Option.exists (Tenv.lookup tenv class_name) ~f:(fun (info : Struct.t) ->
              List.is_empty info.supers && List.for_all info.fields ~f:supported_field )
        in
        (* A [std::unique_ptr] moved in, the only way one gets into a vector: when the tenv cannot
           run its move constructor (the constructor or the destructor is missing, as they often
           are under C++20), the element still takes the pointer and the source is left empty, as
           for shared_ptr below. Otherwise the element would be a fresh unique_ptr owning an
           unknown object, and the moved-in object owned by nothing. Only for a move of the same
           specialization with [std::default_delete] into a vector using [std::allocator], where
           the move does nothing else. *)
        let moves_in_unique_ptr =
          match (args, source_typs) with
          | [_], [({desc= Tptr (source, Pk_rvalue_reference)} as source_typ)] ->
              is_unique_ptr class_name && is_move_source source_typ
              (* the same specialization: a converting move may adjust the pointer or convert the
                 deleter *)
              && Typ.equal_ignore_quals source typ
              && has_default_delete class_name
              && constructs_with_standard_allocator callee_procname
              && ((not supported) || Option.is_none constructor)
          | _ ->
              false
        in
        let move_in_unique_ptr arg =
          let ( let<**> ) x f = bind_sat_result non_disj x f in
          let<**> astate, dst = Basic.alloc_value_address typ ~desc model_data astate in
          let fake_exp = Exp.Var (Ident.create_fresh Ident.kprimed) in
          lift_model
            (PulseModelsSmartPointers.UniquePtr.move_constructor
               {FuncArg.arg_payload= dst; typ= pointer_typ; exp= fake_exp}
               arg.FuncArg.arg_payload ~desc )
            model_data astate non_disj
          |> continue_with (place_in_vector dst)
        in
        if moves_in_unique_ptr then
          match args with
          | [arg] ->
              move_in_unique_ptr arg
          | _ ->
              fallback model_data astate non_disj
        else if not supported then fallback model_data astate non_disj
        else if Option.is_none constructor then
          (* The element's class is not in the tenv. For libstdc++ that is the normal state of
             affairs rather than an anomaly: captures routinely skip its headers. Pulse does model
             these constructors, but the models are keyed on the PROCNAME while the lookup above
             is keyed on the TENV, so the two disagree exactly when the standard library is
             missing. Falling through to [fallback] then stores the element with no copy semantics
             at all and silently drops the ownership effect the model would have applied: for
             [std::shared_ptr] that is the reference-count increment, after which the pushed
             pointer's own destructor sees a count of one, takes its "last reference" branch and
             deletes an object the container still owns.

             Apply the model instead, with the constructor the source type selects, so that
             [push_back(x)] copies and increments while [push_back(std::move(x))] transfers and
             empties the source: running the copy unconditionally would invent a reference the
             moved-from source does not hold.

             BOTH ends have to be a [std::shared_ptr]. A shared_ptr element is also what
             [emplace_back(std::move(a_unique_ptr))] constructs, and running shared_ptr's model
             over a unique_ptr source reads a reference count that source never had and loses
             its deleter. Modelling that conversion is a separate job; until someone does it,
             any source that is not already a shared_ptr keeps the pre-existing behaviour. *)
          match (args, source_typs) with
          | [arg], [source_typ] when is_shared_ptr class_name && is_shared_ptr_typ source_typ ->
              let ( let<**> ) x f = bind_sat_result non_disj x f in
              let<**> astate, dst = Basic.alloc_value_address typ ~desc model_data astate in
              let fake_exp = Exp.Var (Ident.create_fresh Ident.kprimed) in
              lift_model
                (PulseModelsSmartPointers.SharedPtr.copy_or_move_constructor
                   ~move:(is_move_source source_typ)
                   {FuncArg.arg_payload= dst; typ= pointer_typ; exp= fake_exp}
                   arg.FuncArg.arg_payload ~desc )
                model_data astate non_disj
              |> continue_with (place_in_vector dst)
          | _ ->
              fallback model_data astate non_disj
        else
          let ( let<**> ) x f = bind_sat_result non_disj x f in
          let<**> astate, dst = Basic.alloc_value_address typ ~desc model_data astate in
          let fake_exp = Exp.Var (Ident.create_fresh Ident.kprimed) in
          let constructor = Option.value_exn constructor in
          (* An actual the constructor takes BY VALUE has to be read out first. emplace_back's
             own formals are forwarding references, and overloading_resolution deliberately
             matches them against a by-value constructor parameter, so handing the reference
             straight on would store the address of the caller's local in the element -- and
             returning that field then looks like returning the address of a stack variable. *)
          let ctor_formals =
            match IRAttributes.load_formal_types constructor with _this :: fs -> fs | [] -> []
          in
          let is_reference (t : Typ.t) =
            match t.desc with
            | Tptr (_, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
                true
            | _ ->
                false
          in
          let<**> astate, typed_rev =
            match
              List.fold2 args ctor_formals
                ~init:(Sat (Ok (astate, [])))
                ~f:(fun acc (arg : _ FuncArg.t) formal ->
                  let** astate, acc_args = acc in
                  Sat
                    (let* astate, payload, typ =
                       match arg.FuncArg.typ.Typ.desc with
                       | Tptr (pointee, (Pk_lvalue_reference | Pk_rvalue_reference))
                         when not (is_reference formal) ->
                           let+ astate, v =
                             PulseOperations.eval_access path Read location arg.FuncArg.arg_payload
                               Dereference astate
                           in
                           (astate, v, pointee)
                       | _ ->
                           Ok (astate, arg.FuncArg.arg_payload, formal)
                     in
                     Ok
                       ( astate
                       , { FuncArg.arg_payload= ValueOrigin.unknown payload
                         ; typ
                         ; exp= arg.FuncArg.exp }
                         :: acc_args ) ) )
            with
            | Ok res ->
                res
            | Unequal_lengths ->
                Sat
                  (Ok
                     ( astate
                     , List.rev (List.map args ~f:(FuncArg.map_payload ~f:ValueOrigin.unknown)) ) )
          in
          let ctor_args =
            {FuncArg.arg_payload= ValueOrigin.unknown dst; typ= pointer_typ; exp= fake_exp}
            :: List.rev typed_rev
          in
          model_data.dispatch_call_eval_args model_data.analysis_data path model_data.ret
            (Const (Cfun constructor)) ctor_args location CallFlags.default astate non_disj
            (Some constructor)
          |> continue_with (place_in_vector dst)
    | _ ->
        fallback model_data astate non_disj


  let push_back_cpp vector (value : _ FuncArg.t) ~vector_f ~desc : model =
    let fallback = lift_model (push_back_common ~value vector ~vector_f:(Some vector_f) ~desc) in
    construct_element_in_place vector [value] ~vector_f:(Some vector_f) ~desc ~ret:`Vector ~fallback


  let push_back vector ~desc = push_back_common vector ~vector_f:None ~desc

  let emplace_back_no_ctor vector args ~desc : model_no_non_disj =
   fun {path; location; callee_procname; ret= ret_id, _} astate ->
    let<*> astate, pushed =
      match args with
      | [value] ->
          read_pushed_value path location callee_procname (Some value) astate
      | _ ->
          Ok (astate, None)
    in
    let<**> astate = GenericArrayBackedCollection.increase_size path location vector ~desc astate in
    let<*> astate =
      reallocate_unless_reserved path location vector (Some EmplaceBack) ~desc astate
    in
    let<**> astate = write_last_element path location vector pushed astate in
    (* [pushed] is [None] exactly when nothing above tied anything, which for a class element is
       always *)
    let<**> astate =
      if Option.is_none pushed then tie_unconstructed_args path location vector args astate
      else Sat (Ok astate)
    in
    (* since C++17 the new element is returned by reference *)
    let<**> astate, last = last_index path location vector astate in
    let<+> astate, (elem, _) =
      GenericArrayBackedCollection.element path location vector last astate
    in
    PulseOperations.write_id ret_id (elem, Hist.single_call path location desc) astate


  let emplace_back vector args ~desc : model =
    let fallback = lift_model (emplace_back_no_ctor vector args ~desc) in
    construct_element_in_place vector args ~vector_f:(Some EmplaceBack) ~desc ~ret:`Element
      ~fallback


  let resize vector (requested : _ FuncArg.t) : model_no_non_disj =
   fun {path; location} astate ->
    let size = requested.arg_payload in
    let astate =
      if is_integer_literal requested.exp then astate else record_capacity vector None astate
    in
    let desc = "std::vector::resize()" in
    let<*> astate, (old_size, _) =
      GenericArrayBackedCollection.to_internal_size_deref path Read location vector astate
    in
    (* shrinking never reallocates; when the vector may grow, assume that it reallocates without
       splitting the state, as for [push_back] *)
    let may_grow =
      PulseArithmetic.prune_binop ~negated:true Le
        (AbstractValueOperand (fst size))
        (AbstractValueOperand old_size) astate
      |> SatUnsat.sat |> Option.is_some
    in
    let<*> astate =
      if may_grow then
        reallocate_unless_reserved ~size path location vector (Some Resize) ~desc astate
      else Ok astate
    in
    let<+> astate =
      GenericArrayBackedCollection.assign_size path location vector size ~desc astate
    in
    astate


  (* Iterators store the position of [begin()] as the element at index 0 (see [vector_begin]) plus
     an offset, whereas [operator[]] uses the index itself, and an element edge of the internal
     array does not say which of the two it uses, so try both. *)
  let is_before_position astate array_edges index position =
    let logical_position = GenericArrayBackedCollection.Iterator.vector_index position astate in
    let logical_index = GenericArrayBackedCollection.Iterator.vector_index index astate in
    let provably_lt astate lhs =
      PulseArithmetic.prune_binop ~negated:false Ge (AbstractValueOperand lhs)
        (AbstractValueOperand position) astate
      |> SatUnsat.sat |> Option.is_none
    in
    match logical_position with
    | Some (position, _) ->
        let index = Option.value_map logical_index ~default:index ~f:fst in
        PulseArithmetic.prune_binop ~negated:false Ge (AbstractValueOperand index)
          (AbstractValueOperand position) astate
        |> SatUnsat.sat |> Option.is_none
    | None ->
        provably_lt astate index
        || List.exists array_edges ~f:(fun (access, (first, _)) ->
            match (access : Access.t) with
            | ArrayAccess (_, zero) when PulseArithmetic.is_known_zero astate zero -> (
              match
                PulseArithmetic.eval_binop (AbstractValue.mk_fresh ()) (PlusA None)
                  (AbstractValueOperand first) (AbstractValueOperand index) astate
              with
              | Sat (Ok (astate, offset_from_first)) ->
                  provably_lt astate offset_from_first
              | Sat (Recoverable _ | FatalError _) | Unsat _ ->
                  false )
            | _ ->
                false )


  (** [erase] does not reallocate: the elements before [position] stay where they are and the others
      are invalidated; a fresh internal array keeps the old and new iterators apart *)
  let erase_from path location event vector position astate =
    let* astate, old_array =
      GenericArrayBackedCollection.eval path NoAccess location vector astate
    in
    let* astate = PulseOperations.check_addr_access path NoAccess location old_array astate in
    let* astate =
      PulseOperations.havoc_deref_field path location vector GenericArrayBackedCollection.field
        (Hist.single_event event) astate
    in
    let+ astate, new_array =
      GenericArrayBackedCollection.eval path NoAccess location vector astate
    in
    let astate =
      match GenericArrayBackedCollection.Iterator.vector_positions (fst old_array) astate with
      | None ->
          astate
      | Some registry ->
          let astate =
            Memory.fold_edges (fst registry) astate ~init:astate
              ~f:(fun astate (_, (index, hist)) ->
                if is_before_position astate [] index position then astate
                else
                  PulseOperations.invalidate path UntraceableAccess location (StdVector Erase)
                    (index, hist) astate )
          in
          Memory.add_edge path new_array
            (FieldAccess GenericArrayBackedCollection.Iterator.vector_positions_field) registry
            location astate
    in
    let array_edges = Memory.fold_edges (fst old_array) astate ~init:[] ~f:(Fn.flip List.cons) in
    List.fold array_edges ~init:astate ~f:(fun astate (access, elem) ->
        match (access : Access.t) with
        | ArrayAccess (_, index) when is_before_position astate array_edges index position ->
            Memory.add_edge path new_array access elem location astate
        | ArrayAccess _ ->
            PulseOperations.invalidate path
              (MemoryAccess {pointer= old_array; access; hist_obj_default= snd elem})
              location (StdVector Erase) elem astate
        | _ ->
            astate )
    (* for the callers, which do not know which of their elements are before [position] *)
    |> AddressAttributes.add_one (fst old_array)
         (StdVectorErased (Immediate {location; history= snd old_array}))


  let erase ~range vector first iter : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    let desc = "std::vector::erase()" in
    let event = Hist.call_event path location desc in
    let<**> astate =
      if range then SatUnsat.Sat (havoc_size path location vector ~desc astate)
      else GenericArrayBackedCollection.decrease_size path location vector ~desc astate
    in
    let<*> astate, pointer =
      GenericArrayBackedCollection.Iterator.to_internal_pointer path Read location first astate
    in
    let<*> astate, (position, _) =
      PulseOperations.eval_access path Read location pointer Dereference astate
    in
    let logical_position = GenericArrayBackedCollection.Iterator.vector_index position astate in
    let<*> astate = erase_from path location event vector position astate in
    match logical_position with
    | Some (index, _) ->
        let<+> astate =
          GenericArrayBackedCollection.Iterator.point_into path location event ~collection:vector
            ~iter ~index ~track_vector_index:true astate
        in
        astate
    | None ->
        (* The erased position has no index here, which is what happens whenever the iterator
           reaches [erase] as a parameter instead of being built in the same procedure. Returning
           [position] itself would hand back an address in the array this model has just
           invalidated, so a caller applying the summary sees the result of [erase] as already
           invalid, even though it is a valid position in the new array. Point into the collection
           at an unknown index, as the branch above does once the index is known. *)
        if
          AddressAttributes.find_opt `Post position astate
          |> Option.exists ~f:(fun attrs -> Attributes.get_invalid attrs |> Option.is_some)
        then vector_begin ~desc vector iter model_data astate
        else
          (* Hand back a fresh position rather than [position] itself, which is one of the
             caller's elements and so is invalidated along with the rest of the old array when
             the summary is applied. Keep it ordered at or after the erased position, so that an
             iterator the caller proved to be before the erase is still provably before this
             one, which is what [is_before_position] needs when there is no index to compare. *)
          let new_position = AbstractValue.mk_fresh () in
          let<**> astate =
            PulseArithmetic.prune_binop ~negated:false Ge (AbstractValueOperand new_position)
              (AbstractValueOperand position) astate
          in
          let<+> astate =
            GenericArrayBackedCollection.Iterator.point_at path location event ~collection:vector
              ~iter ~position:new_position astate
          in
          astate


  (* An insertion returns an iterator into the new storage even when old references were
     invalidated. Its index is unknown on the conservative paths. *)
  let return_insert_iterator vector iter (model : model_no_non_disj) : model_no_non_disj =
   fun ({path; location; callee_procname} as model_data) astate ->
    model model_data astate
    |> List.map ~f:(fun exec_result ->
        let* exec = exec_result in
        match (exec : ExecutionDomain.t) with
        | ContinueProgram astate ->
            let+ astate =
              GenericArrayBackedCollection.Iterator.point_into path location
                (Hist.call_event path location (Procname.to_string callee_procname))
                ~collection:vector ~iter ~index:(AbstractValue.mk_fresh ()) astate
            in
            ExecutionDomain.ContinueProgram astate
        | _ ->
            Ok exec )


  (* fbvector's iterator is a raw pointer returned by value. Tie it to an element of the new
     storage at an unknown index, as the class-typed iterator above is tied through its fields. *)
  let return_insert_pointer vector (model : model_no_non_disj) : model_no_non_disj =
   fun ({path; location; callee_procname; ret= ret_id, _} as model_data) astate ->
    model model_data astate
    |> List.map ~f:(fun exec_result ->
        let* exec = exec_result in
        match (exec : ExecutionDomain.t) with
        | ContinueProgram astate ->
            let+ astate, (element, history) =
              GenericArrayBackedCollection.element path location vector (AbstractValue.mk_fresh ())
                astate
            in
            let event = Hist.call_event path location (Procname.to_string callee_procname) in
            PulseOperations.write_id ret_id (element, Hist.add_event event history) astate
            |> ExecutionDomain.continue
        | _ ->
            Ok exec )


  let insert_one vector first iter : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    let desc = "std::vector::insert()" in
    let fallback =
      return_insert_iterator vector iter (invalidate_references_one_more Insert vector)
    in
    let no_reallocation =
      match
        ( capacity_lower_bound vector astate
        , post_size GenericArrayBackedCollection.size_field vector astate )
      with
      | Some capacity, Some (size, _) ->
          Option.exists (PulseArithmetic.as_constant_q astate size) ~f:(fun size ->
              Q.compare (Q.add size Q.one) capacity <= 0 )
      | _ ->
          false
    in
    if not no_reallocation then fallback model_data astate
    else
      let<*> astate, pointer =
        GenericArrayBackedCollection.Iterator.to_internal_pointer path Read location first astate
      in
      let<*> astate, position =
        PulseOperations.eval_access path Read location pointer Dereference astate
      in
      let at_end =
        AddressAttributes.is_end_of_collection (fst pointer) astate
        && Option.exists
             (GenericArrayBackedCollection.Iterator.vector_index (fst position) astate)
             ~f:(fun (index, _) ->
               Option.exists (post_size GenericArrayBackedCollection.size_field vector astate)
                 ~f:(fun (size, _) ->
                   PulseArithmetic.prune_binop ~negated:false Ne (AbstractValueOperand index)
                     (AbstractValueOperand size) astate
                   |> SatUnsat.sat |> Option.is_none ) )
      in
      if not at_end then fallback model_data astate
      else
        let old_size =
          post_size GenericArrayBackedCollection.size_field vector astate |> Option.value_exn
        in
        let<**> astate =
          GenericArrayBackedCollection.increase_size path location vector ~desc astate
        in
        (* An insertion at end with spare capacity keeps every element in place. Only the old
           past-the-end iterator is invalidated; a new one has a fresh position. *)
        let astate =
          PulseOperations.invalidate path UntraceableAccess location (StdVector Insert) position
            astate
        in
        let<*> astate =
          PulseOperations.havoc_deref_field path location vector
            GenericArrayBackedCollection.last_field
            (Hist.single_call path location desc)
            astate
        in
        let event = Hist.call_event path location desc in
        let<+> astate =
          GenericArrayBackedCollection.Iterator.point_into path location event ~collection:vector
            ~iter ~index:(fst old_size) ~track_vector_index:true astate
        in
        astate
end

module Algorithm = struct
  module Iterator = GenericArrayBackedCollection.Iterator

  let stored field (value, _) astate =
    Memory.find_edge_opt value (FieldAccess field) astate
    |> Option.bind ~f:(fun (cell, _) -> Memory.find_edge_opt cell Dereference astate)


  let position (iter, _) astate =
    Memory.find_edge_opt iter (FieldAccess Iterator.internal_pointer) astate
    |> Option.bind ~f:(fun (pointer, _) ->
        Memory.find_edge_opt pointer Dereference astate
        |> Option.map ~f:(fun position -> (pointer, position)) )


  (* Only a complete, small vector range with proved logical positions is enumerated. No
     presence fact is inferred from a nonempty range or from the spelling of the predicate. *)
  let range first last astate =
    let open IOption.Let_syntax in
    let* first_array, _ = stored GenericArrayBackedCollection.field first astate in
    let* last_array, _ = stored GenericArrayBackedCollection.field last astate in
    let* _, (first_position, _) = position first astate in
    let* last_pointer, (last_position, _) = position last astate in
    let* first_index, _ = Iterator.search_index first astate in
    let* last_index, _ = Iterator.search_index last astate in
    let* indexed_position, _ =
      Memory.find_edge_opt first_array (ArrayAccess (StdTyp.void, first_index)) astate
    in
    let* first_index = PulseArithmetic.as_constant_q astate first_index in
    if
      AbstractValue.equal first_array last_array
      (* An offset or reassigned iterator can retain old bookkeeping. Its actual pointer must
         still designate the indexed element before that index is used for a search. *)
      && AbstractValue.equal first_position indexed_position
      && AddressAttributes.is_end_of_collection last_pointer astate
      && Z.equal (Q.den first_index) Z.one
      && Q.compare first_index Q.zero >= 0
      && Z.fits_int (Q.num first_index)
    then Some (Z.to_int (Q.num first_index), last_index, last_position)
    else None


  (* The same for a container whose iterators are raw pointers: [first] is the vector's array
     itself, as its [begin] returns it, and [last] the past-the-end pointer of its [end]; the array
     records that pointer and the size the vector had then ([Vector.end_pointer]). *)
  let pointer_range first (last, _) astate =
    let open IOption.Let_syntax in
    let* recorded_end, _ = stored Vector.raw_end_field first astate in
    let* size, _ = stored Vector.raw_size_field first astate in
    let invalid value =
      AddressAttributes.find_opt `Post value astate
      |> Option.bind ~f:Attributes.get_invalid
      |> Option.is_some
    in
    if
      AbstractValue.equal last recorded_end
      && AddressAttributes.is_end_of_collection last astate
      && (not (invalid (fst first)))
      && not (invalid last)
    then Some (0, size, last)
    else None


  let int_rank : Typ.ikind -> int option = function
    | ISChar | IUChar ->
        Some 1
    | IShort | IUShort ->
        Some 2
    | IInt | IUInt ->
        Some 3
    | ILong | IULong ->
        Some 4
    | ILongLong | IULongLong ->
        Some 5
    | I128 | IU128 ->
        Some 6
    | IChar | IBool ->
        None


  (* The predicate has to receive the element itself: through a reference to the element's type,
     or as an integer of a type that holds all the element's values. Any other parameter converts
     the element, which the search does not model, and the elements of [std::vector<bool>] are
     proxies. *)
  let receives_element ~(element : Typ.t) (formal : Typ.t) =
    match (element.desc, formal.desc) with
    | Tint IBool, _ ->
        false
    | _, Tptr (referenced, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
        Typ.equal_ignore_quals referenced element
    | Tint element_kind, Tint formal_kind -> (
        Typ.equal_ikind element_kind formal_kind
        ||
        match (int_rank element_kind, int_rank formal_kind) with
        | Some element_rank, Some formal_rank ->
            let element_unsigned = Typ.ikind_is_unsigned element_kind in
            let formal_unsigned = Typ.ikind_is_unsigned formal_kind in
            (Bool.equal element_unsigned formal_unsigned && formal_rank >= element_rank)
            || (element_unsigned && (not formal_unsigned) && formal_rank > element_rank)
        | _ ->
            false )
    | _ ->
        false


  (* the first template argument of a class type, through one pointer or reference *)
  let template_element (typ : Typ.t) =
    match (match typ.desc with Tptr (typ, _) -> typ | _ -> typ).Typ.desc with
    | Tstruct name -> (
      match Typ.Name.get_template_spec_info name with
      | Some (Template {args= TType element :: _}) ->
          Some element
      | _ ->
          None )
    | _ ->
        None


  (* the element type of a vector iterator: [__wrap_iter<T*>] or [__normal_iterator<T*, C>] *)
  let iterator_element typ =
    match template_element typ with
    | Some {Typ.desc= Tptr (element, Pk_pointer)} ->
        Some element
    | _ ->
        None


  let pointee (typ : Typ.t) =
    match typ.desc with Tptr (element, Pk_pointer) -> Some element | _ -> None


  let predicate tenv ~element (pred : _ FuncArg.t) _astate =
    let open IOption.Let_syntax in
    let* name =
      match pred.FuncArg.typ.Typ.desc with
      | Tstruct name | Tptr ({desc= Tstruct name}, _) ->
          Some name
      | _ ->
          None
    in
    let* {Struct.methods} = Tenv.lookup tenv name in
    let call_operators =
      List.filter_map methods ~f:(fun {Struct.name} ->
          if
            not
              (String.equal
                 ( Procname.get_method name |> String.lsplit2 ~on:'<'
                 |> Option.value_map ~default:(Procname.get_method name) ~f:fst )
                 "operator()" )
          then None
          else
            let* attrs = IRAttributes.load name in
            match IRAttributes.load_formal_types name with
            | [this_typ; element_typ] when attrs.ProcAttributes.is_defined ->
                Some (name, this_typ, element_typ)
            | _ ->
                None )
    in
    let unconverted =
      List.filter call_operators ~f:(fun (_, _, element_typ) ->
          Option.exists element ~f:(fun element -> receives_element ~element element_typ) )
    in
    match unconverted with
    | [callee] ->
        Some callee
    | [] -> (
        (* None takes the element unconverted, e.g. the closure type of a generic lambda, shared by
           the instantiations of its enclosing template, lists the [operator()] of another element
           type: a reference to a record keeps the single call operator, as before this search
           checked the element type *)
        let referencing =
          List.filter call_operators ~f:(fun (_, _, (element_typ : Typ.t)) ->
              Typ.is_int element_typ
              ||
              match element_typ.desc with
              | Tptr (_, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
                  true
              | _ ->
                  false )
        in
        match referencing with
        | [ ( ( _
              , _
              , {Typ.desc= Tptr ({desc= Tstruct _}, (Pk_lvalue_reference | Pk_rvalue_reference))} )
              as callee ) ] ->
            Some callee
        | _ ->
            None )
    | _ ->
        None


  (* The search proper, over the elements [start] to [last_index] (excluded): [element_at] is the
     element at an index, [return_found] and [return_end] build the result. A finish known to be
     at most two elements away is enumerated; an unknown one is split into an empty range, one or
     two elements, and the rest, which keeps [fallback]. Callees see symbolic sizes. Keeping the
     size condition in their precondition lets the caller's size select the applicable result. *)
  let search ~start ~last_index ~element_at ~return_found ~return_end ~fallback
      (callee, this_typ, element_typ) (pred : _ FuncArg.t) : model =
   fun ({path; location; analysis_data} as model_data) astate non_disj ->
    let rec seek finish index astate non_disj =
      if index >= finish then return_end model_data astate non_disj
      else
        let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
        let astate, index_value = PulseArithmetic.absval_of_int astate (IntLit.of_int index) in
        let<*> astate, element = element_at index_value astate in
        let<*> astate, actual =
          if Typ.is_int element_typ then
            PulseOperations.eval_access path Read location element Dereference astate
          else Ok (astate, element)
        in
        let predicate_ret = (Ident.create_fresh Ident.kprimed, Typ.mk (Tint IBool)) in
        match
          PulseCallOperations.call analysis_data path location callee ~ret:predicate_ret
            ~actuals:[(pred.arg_payload, this_typ); (actual, element_typ)]
            ~formals_opt:None ResolvedCall CallFlags.default astate non_disj
        with
        | results, non_disj, _, `KnownCall ->
            let holds, fails, stopped =
              ConditionVariable.split_on_predicate (fst predicate_ret) results
            in
            let found, non_disj =
              NonDisjDomain.bind (holds, non_disj) ~f:(fun holds non_disj ->
                  bind_sat_result non_disj (Sat holds) (fun astate ->
                      return_found index element model_data astate non_disj ) )
            in
            let not_found, non_disj =
              NonDisjDomain.bind (fails, non_disj) ~f:(fun fails non_disj ->
                  bind_sat_result non_disj (Sat fails) (fun astate ->
                      seek finish (index + 1) astate non_disj ) )
            in
            (found @ not_found @ stopped, non_disj)
        | _ ->
            fallback model_data astate non_disj
    in
    let prune_end ~negated finish astate =
      PulseArithmetic.prune_binop ~negated Eq (AbstractValueOperand last_index)
        (ConstOperand (Cint (IntLit.of_int finish)))
        astate
    in
    let concrete_finish =
      PulseArithmetic.as_constant_q astate last_index
      |> Option.bind ~f:(fun finish ->
          if Z.equal (Q.den finish) Z.one && Z.fits_int (Q.num finish) then
            Some (Z.to_int (Q.num finish))
          else None )
    in
    match concrete_finish with
    | Some finish when finish >= start && finish - start <= 2 ->
        seek finish start astate non_disj
    | Some _ ->
        fallback model_data astate non_disj
    | None ->
        (* An empty range is one of the cases: without it a caller's empty vector takes the
           fallback, whose result may be any position, and a lookup that must fail may seem to
           succeed. *)
        let endings = [start; start + 1; start + 2] in
        let results, non_disj =
          List.fold endings ~init:([], non_disj) ~f:(fun (prior, non_disj) finish ->
              let results, non_disj =
                bind_sat_result non_disj (prune_end ~negated:false finish astate) (fun astate ->
                    seek finish start astate non_disj )
              in
              (prior @ results, non_disj) )
        in
        let other, non_disj =
          let ( let<**> ) x f = bind_sat_result non_disj x f in
          let rec prune_all endings astate =
            match endings with
            | [] ->
                fallback model_data astate non_disj
            | finish :: endings ->
                let<**> astate = prune_end ~negated:true finish astate in
                prune_all endings astate
          in
          prune_all endings astate
        in
        (results @ other, non_disj)


  (* a search over iterator objects, [result] the out-parameter receiving the found iterator;
     [unresolved] when no [operator()] of the predicate takes the element unconverted *)
  let find_if_iterators ~desc ~fallback ~unresolved (first : _ FuncArg.t) (last : _ FuncArg.t)
      (pred : _ FuncArg.t) result : model =
   fun ({path; location; analysis_data= {tenv}} as model_data) astate non_disj ->
    let element = iterator_element first.typ in
    match
      (range first.arg_payload last.arg_payload astate, predicate tenv ~element pred astate)
    with
    | Some _, None ->
        unresolved model_data astate non_disj
    | Some (start, last_index, end_position), Some predicate ->
        let event = Hist.call_event path location desc in
        let return_end =
          lift_model (fun _ astate ->
              let<+> astate =
                Iterator.construct path location event ~init:last.arg_payload ~ref:result astate
              in
              astate )
        in
        let return_found index _element =
          lift_model (fun _ astate ->
              let astate, index = PulseArithmetic.absval_of_int astate (IntLit.of_int index) in
              let<*> astate =
                Iterator.point_into path location event ~collection:first.arg_payload ~iter:result
                  ~index astate
              in
              let astate = Iterator.record_search_index result (index, snd result) astate in
              match position result astate with
              | Some (_, (found, _)) ->
                  let<++> astate =
                    PulseArithmetic.prune_binop ~negated:true Eq (AbstractValueOperand found)
                      (AbstractValueOperand end_position) astate
                  in
                  astate
              | None ->
                  Basic.ok_continue astate )
        in
        let element_at index astate =
          GenericArrayBackedCollection.element path location first.arg_payload index astate
        in
        search ~start ~last_index ~element_at ~return_found ~return_end ~fallback predicate pred
          model_data astate non_disj
    | _ ->
        fallback model_data astate non_disj


  (* What a search model does when it cannot enumerate: apply the callee's own summary, as if there
     were no model, with the call's disjunct limit and argument expressions. Dispatching the call
     again would match the model again. *)
  let apply_summary args : model =
   fun {analysis_data; path; location; ret; callee_procname; call_flags; disjunct_limit} astate
       non_disj ->
    let actuals = List.map args ~f:(fun {FuncArg.arg_payload; typ} -> (arg_payload, typ)) in
    let tb_arg_exps = List.map args ~f:(fun {FuncArg.exp} -> exp) in
    let formals_opt =
      Option.map (IRAttributes.load callee_procname) ~f:ProcAttributes.get_pvar_formals
    in
    let results, non_disj, _, _ =
      PulseCallOperations.call ~disjunct_limit analysis_data path location ~tb_arg_exps
        callee_procname ~ret ~actuals ~formals_opt ResolvedCall call_flags astate non_disj
    in
    (results, non_disj)


  (* An unresolved predicate, e.g. a generic lambda whose closure type, shared by the instantiations
     of its enclosing template, lists the [operator()] of another element type, keeps the callee's
     summary: calling that [operator()] on this element would read it as another type. *)
  let find_if (first : _ FuncArg.t) last pred (result : _ FuncArg.t) : model =
    let desc = "std::find_if()" in
    let fallback =
      lift_model (Iterator.position_in_range ~desc first.arg_payload [result.arg_payload])
    in
    find_if_iterators ~desc ~fallback
      ~unresolved:(apply_summary [first; last; pred; result])
      first last pred result.arg_payload


  (* A search whose iterators are raw pointers into [array], which is what [begin] returns: the
     result is [array + i] for the element at index [i], the pointer [begin() + i] is, or the
     past-the-end pointer [end_value]. The elements' contents are read where the vector stores them,
     at their index; a dereference of the result reads the pointer like any other raw pointer. *)
  let find_if_pointers_over ~desc ~fallback ~array ~element ~start ~last_index ~end_value
      (pred : _ FuncArg.t) : model =
   fun ({path; location; analysis_data= {tenv}; ret= ret_id, _} as model_data) astate non_disj ->
    match predicate tenv ~element pred astate with
    | Some predicate ->
        let event = Hist.call_event path location desc in
        let return_end =
          lift_model (fun _ astate ->
              Basic.ok_continue
                (PulseOperations.write_id ret_id
                   (fst end_value, Hist.add_event event (snd end_value))
                   astate ) )
        in
        let return_found index _element =
          lift_model (fun _ astate ->
              let<**> astate, found =
                if Int.equal index 0 then Sat (Ok (astate, fst array))
                else
                  PulseArithmetic.eval_binop (AbstractValue.mk_fresh ()) PlusPI
                    (AbstractValueOperand (fst array))
                    (ConstOperand (Cint (IntLit.of_int index)))
                    astate
              in
              let<++> astate =
                PulseArithmetic.prune_binop ~negated:true Eq (AbstractValueOperand found)
                  (AbstractValueOperand (fst end_value))
                  astate
              in
              PulseOperations.write_id ret_id (found, Hist.add_event event (snd array)) astate )
        in
        let element_at index astate =
          GenericArrayBackedCollection.eval_element path location array index astate
        in
        search ~start ~last_index ~element_at ~return_found ~return_end ~fallback predicate pred
          model_data astate non_disj
    | None ->
        fallback model_data astate non_disj


  (* [first, last) of raw pointers spanning a whole modelled vector ([pointer_range]) *)
  let find_if_raw_range ~desc ~fallback (first : _ FuncArg.t) (last : _ FuncArg.t) pred : model =
   fun model_data astate non_disj ->
    match (pointer_range first.arg_payload last.arg_payload astate, pointee first.typ) with
    | Some (start, last_index, _), Some element ->
        find_if_pointers_over ~desc ~fallback ~array:first.arg_payload ~element:(Some element)
          ~start ~last_index ~end_value:last.arg_payload pred model_data astate non_disj
    | _ ->
        fallback model_data astate non_disj


  (* [std::find_if] over raw pointers: over those of a whole [folly::fbvector], the search; over
     any others, the callee's own summary, as without a model *)
  let find_if_pointers (args : _ FuncArg.t list) : model =
    let desc = "std::find_if()" in
    let fallback = apply_summary args in
    match args with
    | [first; last; pred] when Option.is_some (pointee first.FuncArg.typ) ->
        find_if_raw_range ~desc ~fallback first last pred
    | _ ->
        fallback


  let named_type names =
    let open ProcnameDispatcher.TypName in
    let dispatch =
      make_dispatcher (List.map names ~f:(fun (ns, name) -> -ns &:: name &::.*--> ()))
    in
    fun (typ : Typ.t) ->
      match (match typ.desc with Tptr (typ, _) -> typ | _ -> typ).Typ.desc with
      | Tstruct name ->
          Option.is_some (dispatch () name)
      | _ ->
          false


  let is_identity = named_type [("std", "identity")]

  let is_vector_iterator = named_type [("std", "__wrap_iter"); ("__gnu_cxx", "__normal_iterator")]

  let is_standard_allocator = named_type [("std", "allocator")]

  (* a container of the given name whose second template argument is [std::allocator] *)
  let with_standard_allocator names =
    let is_container = named_type names in
    fun (typ : Typ.t) ->
      is_container typ
      &&
      match (match typ.desc with Tptr (typ, _) -> typ | _ -> typ).Typ.desc with
      | Tstruct name -> (
        match Typ.Name.get_template_spec_info name with
        | Some (Template {args= [_; TType allocator]}) ->
            is_standard_allocator allocator
        | _ ->
            false )
      | _ ->
          false


  let is_std_vector = with_standard_allocator [("std", "vector")]

  let is_fbvector = with_standard_allocator [("folly", "fbvector")]

  let is_raw_pointer (typ : Typ.t) = match typ.desc with Tptr (_, Pk_pointer) -> true | _ -> false

  (* [std::ranges::find_if] ([std::ranges::__find_if] in libc++, [std::ranges::__find_if_fn] in
     libstdc++), whose bodies are not translated: the same search with the identity projection,
     over a pair of vector iterators or raw pointers, or over a whole [std::vector] or
     [folly::fbvector]; the callee's summary otherwise. *)
  let ranges_find_if (args : _ FuncArg.t list) : model =
   fun ({path; location} as model_data) astate non_disj ->
    let desc = "std::ranges::find_if()" in
    let fallback = apply_summary args in
    match args with
    | [_this; first; last; pred; proj; result]
      when is_vector_iterator first.FuncArg.typ && is_identity proj.FuncArg.typ ->
        find_if_iterators ~desc ~fallback ~unresolved:fallback first last pred
          result.FuncArg.arg_payload model_data astate non_disj
    | [_this; first; last; pred; proj]
      when is_raw_pointer first.FuncArg.typ && is_identity proj.FuncArg.typ ->
        find_if_raw_range ~desc ~fallback first last pred model_data astate non_disj
    | [_this; vector; pred; proj; result]
      when is_std_vector vector.FuncArg.typ && is_identity proj.FuncArg.typ
           (* an rvalue range gives [std::ranges::dangling] instead of an iterator *)
           && is_vector_iterator result.FuncArg.typ -> (
        let range_end =
          let* astate, (size, _) =
            GenericArrayBackedCollection.to_internal_size_deref path Read location
              vector.arg_payload astate
          in
          let* astate, end_pointer =
            GenericArrayBackedCollection.eval_pointer_to_last_element path location
              vector.arg_payload astate
          in
          let+ astate, (end_position, _) =
            PulseOperations.eval_access path NoAccess location end_pointer Dereference astate
          in
          (astate, size, end_pointer, end_position)
        in
        bind_sat_result non_disj (Sat range_end)
        @@ fun (astate, size, end_pointer, end_position) ->
        match
          predicate model_data.analysis_data.tenv ~element:(template_element vector.typ) pred astate
        with
        | None ->
            fallback model_data astate non_disj
        | Some predicate ->
            let event = Hist.call_event path location desc in
            let result = result.FuncArg.arg_payload in
            let return_end =
              lift_model (fun _ astate ->
                  let<+> astate =
                    let* astate, (array, array_hist) =
                      GenericArrayBackedCollection.eval path Read location vector.arg_payload astate
                    in
                    let* astate =
                      PulseOperations.write_deref_field path location ~ref:result
                        GenericArrayBackedCollection.field
                        ~obj:(array, Hist.add_event event array_hist)
                        astate
                    in
                    PulseOperations.write_field path location ~ref:result Iterator.internal_pointer
                      ~obj:end_pointer astate
                  in
                  astate )
            in
            let return_found index _element =
              lift_model (fun _ astate ->
                  let astate, index = PulseArithmetic.absval_of_int astate (IntLit.of_int index) in
                  let<*> astate =
                    Iterator.point_into path location event ~collection:vector.arg_payload
                      ~iter:result ~index astate
                  in
                  match position result astate with
                  | Some (_, (found, _)) ->
                      let<++> astate =
                        PulseArithmetic.prune_binop ~negated:true Eq (AbstractValueOperand found)
                          (AbstractValueOperand end_position) astate
                      in
                      astate
                  | None ->
                      Basic.ok_continue astate )
            in
            let element_at index astate =
              GenericArrayBackedCollection.element path location vector.arg_payload index astate
            in
            search ~start:0 ~last_index:size ~element_at ~return_found ~return_end ~fallback
              predicate pred model_data astate non_disj )
    | [_this; vector; pred; proj]
      when is_fbvector vector.FuncArg.typ && is_identity proj.FuncArg.typ ->
        let ( let<*> ) x f = bind_sat_result non_disj (Sat x) f in
        let<*> astate, end_value =
          GenericArrayBackedCollection.eval_pointer_to_last_element path location vector.arg_payload
            astate
        in
        let<*> astate, (size, _) =
          GenericArrayBackedCollection.to_internal_size_deref path Read location vector.arg_payload
            astate
        in
        let<*> astate, array =
          GenericArrayBackedCollection.eval path Read location vector.arg_payload astate
        in
        find_if_pointers_over ~desc ~fallback ~array ~element:(template_element vector.typ) ~start:0
          ~last_index:size ~end_value pred model_data astate non_disj
    | _ ->
        fallback model_data astate non_disj
end

(** A [std::span] is a view of a contiguous sequence it does not own. It gets the representation of
    the array-backed collections, with [GenericArrayBackedCollection.field] holding the array it
    views and [size_field] its extent. That array is the array of the sequence's owner, so
    destroying the owner, or reallocating its storage, invalidates accesses through the span too. *)
let preserves_string_proofs tenv callee =
  let named expected name =
    let open ProcnameDispatcher.TypName in
    let dispatch = make_dispatcher [-"std" &:: expected &::.*--> ()] in
    Option.is_some (dispatch () name)
  in
  let default_string = function
    | Typ.CppClass
        { template_spec_info=
            Template {args= [TType char; TType {desc= Tstruct traits}; TType {desc= Tstruct alloc}]}
        } as name ->
        named "basic_string" name && Typ.equal char StdTyp.char && named "char_traits" traits
        && named "allocator" alloc
    | _ ->
        false
  in
  let safe_type typ =
    let typ = match typ.Typ.desc with Tptr (typ, _) -> typ | _ -> typ in
    match typ.Typ.desc with
    | Tint _ | Tfloat _ | Tvoid ->
        true
    | Tstruct name ->
        default_string name || named "allocator" name
    | _ ->
        false
  in
  let method_name =
    ( match callee with
      | Procname.C {c_name} ->
          QualifiedCppName.extract_last c_name
          |> Option.value_map ~default:(Procname.get_method callee) ~f:fst
      | _ ->
          Procname.get_method callee )
    |> String.lsplit2 ~on:'<'
    |> Option.value_map ~default:(Procname.get_method callee) ~f:fst
  in
  if BuiltinDecl.is_declared callee || Procname.is_std_move callee then true
  else
    match Procname.get_class_type_name callee with
    | Some name when default_string name ->
        let formals = IRAttributes.load_formal_types callee in
        (not (List.is_empty formals)) && List.for_all (List.drop formals 1) ~f:safe_type
    | Some (CppClass {template_spec_info= Template {args= TType {desc= Tptr _} :: _}} as name)
      when named "__wrap_iter" name ->
        true
    | Some name when named "allocator" name ->
        true
    | Some _ when Vector.has_standard_allocator callee -> (
        let access_only =
          List.mem
            [ "begin"
            ; "end"
            ; "cbegin"
            ; "cend"
            ; "size"
            ; "capacity"
            ; "empty"
            ; "data"
            ; "at"
            ; "front"
            ; "back"
            ; "operator[]" ]
            method_name ~equal:String.equal
        in
        if access_only then true
        else if
          String.equal method_name "vector"
          && Int.equal (List.length (IRAttributes.load_formal_types callee)) 1
        then true
        else
          match Vector.element_type callee with
          | Some typ when Tenv.is_trivially_copyable tenv typ ->
              List.mem
                ["push_back"; "reserve"; "~vector"; "clear"; "pop_back"; "shrink_to_fit"]
                method_name ~equal:String.equal
          | Some {desc= Tstruct name} ->
              Option.exists (Tenv.lookup tenv name) ~f:(fun (info : Struct.t) ->
                  List.is_empty info.supers
                  && List.for_all info.fields ~f:(fun ({typ} : Struct.field) -> safe_type typ)
                  && Option.exists (Tenv.find_cpp_destructor tenv name) ~f:(fun destructor ->
                      Option.exists (IRAttributes.load destructor)
                        ~f:(fun (attrs : ProcAttributes.t) -> attrs.is_cpp_implicit ) )
                  && List.for_all (Tenv.find_cpp_constructor tenv name) ~f:(fun constructor ->
                      Option.for_all (IRAttributes.load constructor)
                        ~f:(fun (attrs : ProcAttributes.t) ->
                          (not (attrs.is_cpp_copy_ctor || attrs.is_cpp_move_ctor))
                          || attrs.is_cpp_implicit ) ) )
              && List.mem ["push_back"; "reserve"] method_name ~equal:String.equal
          | _ ->
              false )
    | _ -> (
      match callee with
      | Procname.C {c_name}
        when String.is_prefix (QualifiedCppName.to_qual_string c_name) ~prefix:"std::" ->
          String.equal method_name "find_if"
          || String.equal method_name "operator=="
             && List.for_all (IRAttributes.load_formal_types callee) ~f:safe_type
      | _ ->
          List.mem
            [ "malloc"
            ; "calloc"
            ; "realloc"
            ; "free"
            ; "strlen"
            ; "strcmp"
            ; "strncmp"
            ; "memcpy"
            ; "memmove"
            ; "memset"
            ; "memcmp"
            ; "strcpy"
            ; "strncpy" ]
            method_name ~equal:String.equal )


module Span = struct
  let size_access = Access.FieldAccess GenericArrayBackedCollection.size_field

  let get_array collection : PulseModelsDSL.aval PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    load_access collection (FieldAccess GenericArrayBackedCollection.field)


  let get_size collection : PulseModelsDSL.aval PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* size_pointer = access Read collection size_access in
    load size_pointer


  let set_view this ~array ~size : unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    store_field ~ref:this GenericArrayBackedCollection.field array
    @@> let* size_pointer = access Read this size_access in
        store ~ref:size_pointer size


  (** the extent of [std::span<T, N>], taken from the template arguments of a constructor such as
      [span(T (&)[N])] and [span(std::array<T, N>&)], or from those of the class itself *)
  let static_extent callee_procname =
    let extent_of (template_spec_info : Typ.template_spec_info) =
      match template_spec_info with
      | NoTemplate ->
          None
      | Template {args} ->
          List.find_map args ~f:(function
            | Typ.TInt extent when Int64.is_non_negative extent ->
                Int64.to_int extent
            | _ ->
                None )
    in
    let of_method =
      match (callee_procname : Procname.t) with
      | ObjC_Cpp {template_args} ->
          extent_of template_args
      | _ ->
          None
    in
    match of_method with
    | Some _ as extent ->
        extent
    | None -> (
      match Procname.get_class_type_name callee_procname with
      | Some (CppClass {template_spec_info}) ->
          extent_of template_spec_info
      | _ ->
          None )


  (** the extent of an argument of C array type, as in [span(T (&arr)[N])] *)
  let rec extent_of_typ ({desc} : Typ.t) =
    match desc with
    | Tarray {length= Some length} ->
        IntLit.to_int length
    | Tptr (pointee, _) ->
        extent_of_typ pointee
    | _ ->
        None


  let extent_size extent : PulseModelsDSL.aval PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    match extent with Some extent -> int extent | None -> fresh_nonneg ()


  let default_constructor ~desc this : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* array = fresh () in
    let* size = int 0 in
    set_view this ~array ~size


  let copy_view ~from:collection this : unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* array = get_array collection in
    let* size = get_size collection in
    set_view this ~array ~size


  (** [std::span(C& c)] where [c] is another span or one of the array-backed collections: both view
      the same array, so the span sees the invalidations of the storage of [c] *)
  let constructor_from_collection ~desc this collection : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc @@ fun () -> copy_view ~from:collection this


  let assign ~desc this other : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc @@ fun () -> copy_view ~from:other this @@> assign_ret this


  (** [std::span(It first, size_type count)], and the iterator-pair constructor, whose extent is
      left unknown *)
  let constructor_from_iterator ~desc this first (count : PulseModelsDSL.aval FuncArg.t) : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* size = if Typ.is_int count.typ then ret count.arg_payload else fresh_nonneg () in
    set_view this ~array:first ~size


  (** [std::span(T (&arr)[N])], [std::span(std::array<T, N>& arr)] and the constructors from the
      sequences that Pulse does not model: the span views the argument itself *)
  let constructor_from_array ~desc this (arr : PulseModelsDSL.aval FuncArg.t) : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* {callee_procname} = get_data in
    let extent =
      match extent_of_typ arr.typ with
      | Some _ as extent ->
          extent
      | None ->
          static_extent callee_procname
    in
    let* size = extent_size extent in
    set_view this ~array:arr.arg_payload ~size


  let data ~desc this : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc @@ fun () -> get_array this >>= assign_ret


  (** The one position of an EMPTY span, where both [begin()] and [end()] point.

      It has a field of its own rather than reusing [__infer_past_the_end]. Sharing that value
      looked equivalent - both ends of an empty range are the same position either way - but
      [EndOfCollection] is an attribute of the VALUE, so a later [end()] on the same span marked the
      very value [begin()] had already handed out, after the fact and in either call order.
      Dereferencing it was then an error; and since "the extent is zero" is this model's own
      assumption rather than anything the caller said, the error was reported as MANIFEST in the
      helper. [begin(); end(); *it] over a span of symbolic extent reported against callers that
      only ever pass a non-empty one.

      A separate field keeps the equality and drops the residue: nothing ever marks this value,
      because [eval_pointer_to_last_element] is not reached on the empty branch. *)
  let empty_position_field =
    Fieldname.make PulseOperations.pulse_model_type "__infer_span_empty_position"


  let point_at_empty ~desc this iter : model_no_non_disj =
   fun {path; location} astate ->
    let event = Hist.call_event path location desc in
    let hist = Hist.add_event event (snd iter) in
    let<*> astate, (arr_addr, _) =
      GenericArrayBackedCollection.eval path Read location this astate
    in
    let<*> astate, (pointer_addr, _) =
      PulseOperations.eval_deref_access path Write location this (FieldAccess empty_position_field)
        astate
    in
    let<*> astate =
      PulseOperations.write_deref_field path location ~ref:iter GenericArrayBackedCollection.field
        ~obj:(arr_addr, hist) astate
    in
    let<+> astate =
      PulseOperations.write_field path location ~ref:iter
        GenericArrayBackedCollection.Iterator.internal_pointer ~obj:(pointer_addr, hist) astate
    in
    astate


  (** [std::span::begin()] and [std::span::end()], which share a shape.

      A span is a view over storage it does not own, so its data pointer is whatever the caller
      passed, and for an empty span that is routinely null: an empty [std::initializer_list] hands
      over exactly that. Modelled as the vector [begin()], the iterator is made to point at element
      [0] of the viewed array, so forming it - and then stepping it round a loop - walks storage an
      empty span does not have. Nothing related the iterator to the extent, so the loop-entered path
      was explored even for an extent of zero and a loop over an empty span was reported as a null
      dereference.

      Split on the extent instead. An empty span's [begin()] IS its [end()]: the two compare equal,
      the loop body is unreachable, and no element is ever formed. A non-empty span behaves exactly
      as before, and that branch carries "the extent is not zero" in its pre-condition, so a caller
      passing an empty span cannot instantiate it - while a caller passing a non-empty span over a
      null pointer still can, which is what keeps that report.

      When the extent is a constant one of the two branches is [Unsat] and drops out, so a span of
      known extent costs no extra disjunct.

      [end()] splits the same way, so that the two agree whichever is called first.

      On the empty branch the two meet at one position. WHICH position depends on where the
      emptiness came from, and that is the whole of the difference between a report worth making and
      the [known_past] trap:

      - if the extent is already a constant zero in the state as it stands, the span is empty by the
        CALLER's facts. An empty range's iterator really is past the end, so both ends take the
        ordinary past-the-end pointer and keep [EndOfCollection]: dereferencing it is an error and
        saying so is correct.
      - if the extent is symbolic, emptiness is only this model's assumption on one of two branches.
        Marking there reported in the helper itself, against callers that only ever pass a non-empty
        span, so the two meet instead at [empty_position_field], which nothing marks.

      Either way they meet, so [begin() != end()] is unsatisfiable and the loop body is unreachable.

      Two things make that test harder than it reads. The decision is taken on the state BEFORE this
      call prunes, because afterwards every empty branch looks like a constant zero. And it is not
      enough to look at the extent, because the FIRST of the two calls leaves [extent = 0] pruned
      into the branch, so the second one would see a "constant" zero that this model invented a
      moment earlier - which is how [end(); begin(); *it] kept reporting. The presence of
      [empty_position_field] on the span is the record that an earlier call already assumed
      emptiness here, and it outranks the extent. *)
  let split_on_extent ~desc ~non_empty this iter : model_no_non_disj =
   fun ({path; location} as model_data) astate ->
    let<*> astate, (size, _) =
      GenericArrayBackedCollection.to_internal_size_deref path Read location this astate
    in
    let emptiness_was_already_assumed =
      Memory.find_edge_opt (fst this) (FieldAccess empty_position_field) astate |> Option.is_some
    in
    let emptiness_is_the_callers_fact =
      (not emptiness_was_already_assumed)
      && Option.exists (PulseArithmetic.as_constant_q astate size) ~f:(fun q -> Q.equal q Q.zero)
    in
    let empty =
      let<**> astate = PulseArithmetic.prune_eq_zero size astate in
      if emptiness_is_the_callers_fact then Vector.vector_end ~desc this iter model_data astate
      else point_at_empty ~desc this iter model_data astate
    in
    let non_empty_branch =
      let<**> astate = PulseArithmetic.prune_ne_zero size astate in
      non_empty ~desc this iter model_data astate
    in
    empty @ non_empty_branch


  let begin_ ~desc this iter = split_on_extent ~desc ~non_empty:Vector.vector_begin this iter

  let end_ ~desc this iter = split_on_extent ~desc ~non_empty:Vector.vector_end this iter

  (** a view that starts or ends outside the sequence the span covers: its array is invalid, so
      reading or writing through the view is reported *)
  let out_of_bounds result : unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* {path; location} = get_data in
    let* array = fresh () in
    exec_command
      (PulseOperations.invalidate path UntraceableAccess location (OutOfBounds Span) array)
    @@> let* size = fresh_nonneg () in
        set_view result ~array ~size


  let offset_array array offset : PulseModelsDSL.aval PulseModelsDSL.model_monad =
    buffer_offset ~desc:"std::span offset" array offset


  (** Whether [request] is known to be past [limit]. Only constants are compared: assuming that a
      symbolic range is out of bounds would both report on the many correct programs whose extent
      Pulse cannot see and, because the assumption is made in the procedure itself, report it as a
      manifest issue rather than a latent one. *)
  let known_past ~request ~limit : bool PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* request = as_constant_q request in
    let* limit = as_constant_q limit in
    match (request, limit) with
    | Some request, Some limit ->
        ret (Q.compare request limit > 0)
    | _ ->
        ret false


  (** [std::dynamic_extent], the default [count] of [subspan], is [size_t(-1)] *)
  let is_dynamic_extent count : bool PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* count = as_constant_q count in
    match count with
    | Some count ->
        ret (Q.compare count Q.zero < 0 || Q.compare count (Q.of_bigint Z.(shift_left one 63)) >= 0)
    | None ->
        ret false


  (** [std::span::first(count)] *)
  let first ~desc this count result : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* size = get_size this in
    let* past_the_end = known_past ~request:count ~limit:size in
    if past_the_end then out_of_bounds result
    else
      let* array = get_array this in
      set_view result ~array ~size:count


  (** [std::span::last(count)] *)
  let last ~desc this count result : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* size = get_size this in
    let* past_the_end = known_past ~request:count ~limit:size in
    if past_the_end then out_of_bounds result
    else
      let* array = get_array this in
      let* offset = binop (MinusA None) size count in
      let* array = offset_array array offset in
      set_view result ~array ~size:count


  (** [std::span::subspan(offset, count)] *)
  let subspan ~desc this offset count result : model =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* size = get_size this in
    let* remaining = binop (MinusA None) size offset in
    let* to_the_end = is_dynamic_extent count in
    let* past_the_end = known_past ~request:offset ~limit:size in
    let* past_the_end =
      if past_the_end || to_the_end then ret past_the_end
      else known_past ~request:count ~limit:remaining
    in
    if past_the_end then out_of_bounds result
    else
      let* array = get_array this in
      let* array = offset_array array offset in
      set_view result ~array ~size:(if to_the_end then remaining else count)
end

module GenericMapCollection = struct
  let pair_field = Fieldname.make PulseOperations.pulse_model_type "__infer_map_pair"

  let pair_access = Access.FieldAccess pair_field

  let lookup_key_field = Fieldname.make PulseOperations.pulse_model_type "__infer_map_lookup_key"

  let lookup_present_field =
    Fieldname.make PulseOperations.pulse_model_type "__infer_map_lookup_present"


  let pair_type key_t value_t =
    Typ.CppClass
      { name= QualifiedCppName.of_qual_string "std::pair"
      ; template_spec_info=
          Template {mangled= None; args= [TType (Typ.set_to_const key_t); TType value_t]}
      ; is_union= false }


  let pair_first_field key_t value_t = Fieldname.make (pair_type key_t value_t) "first"

  let pair_first_access key_t value_t = Access.FieldAccess (pair_first_field key_t value_t)

  let pair_second_field key_t value_t = Fieldname.make (pair_type key_t value_t) "second"

  let pair_second_access key_t value_t = Access.FieldAccess (pair_second_field key_t value_t)

  let standard_name name last =
    List.exists ["std"; "std::__1"; "std::__2"; "std::__ndk1"; "std::__Cr"] ~f:(fun prefix ->
        String.equal (QualifiedCppName.to_qual_string name) (prefix ^ "::" ^ last) )


  let default_hash_or_equal expected key = function
    | { Typ.desc=
          Tstruct
            (CppClass
               {name; template_spec_info= Template {args= [TType hash_key; TType {desc= Tvoid}]}} )
      } ->
        String.equal (QualifiedCppName.to_qual_string name) expected && Typ.equal hash_key key
    | _ ->
        false


  let default_allocator key value = function
    | { Typ.desc=
          Tstruct
            (CppClass
               { name
               ; template_spec_info=
                   Template
                     { args=
                         [ TType
                             { desc=
                                 Tstruct
                                   (CppClass
                                      { name= pair_name
                                      ; template_spec_info=
                                          Template
                                            {args= [TType allocated_key; TType allocated_value]} }
                                     ) } ] } } ) } ->
        standard_name name "allocator" && standard_name pair_name "pair"
        && Typ.equal allocated_key (Typ.set_to_const key)
        && Typ.equal allocated_value value
    | _ ->
        false


  let supports_pointer_destruction = function
    | Typ.CppClass
        { template_spec_info=
            Template {args= [TType key; TType value; TType hash; TType equal; TType allocator]} } ->
        let trivial_key = match key.Typ.desc with Tint _ | Tfloat _ -> true | _ -> false in
        let raw_pointer =
          match value.Typ.desc with
          | Tptr ({desc= Tstruct (ObjcClass _)}, _) ->
              false
          | Tptr (_, Pk_pointer) ->
              true
          | _ ->
              false
        in
        trivial_key && raw_pointer
        && default_hash_or_equal "folly::HeterogeneousAccessHash" key hash
        && default_hash_or_equal "folly::HeterogeneousAccessEqualTo" key equal
        && default_allocator key value allocator
    | _ ->
        false


  let bounded_destructor classname (_, procname) method_name =
    String.equal method_name ("~" ^ classname)
    && Option.exists (Procname.get_class_type_name procname) ~f:supports_pointer_destruction


  let extract_key_and_value_types {FuncArg.typ= map_typ} =
    let rec extract_helper {Typ.desc} =
      match desc with
      | Tstruct (CppClass {template_spec_info= Template {args= TType key_t :: TType value_t :: _}})
        ->
          Some (key_t, value_t)
      | Tptr (typ, _) ->
          (* We strip [Tptr] recursively because there can be multiple wrappings of it, e.g. an
             rvalue-ref parameter can be captured by reference in lambda.  Also, the stripping
             semantics is aligned with the [ProcnameDispatcher.match_typ] definition. *)
          extract_helper typ
      | _ ->
          (* This should never happen, as we already know from using [capt_arg_of_typ] that map
             is of some map type, hence it should have a first and second template arguments
             mapping to key and value types respectively. *)
          L.internal_error "Unexpected (key, value) template type: %a@\n" (Typ.pp_full Pp.text)
            map_typ ;
          None
    in
    extract_helper map_typ


  let unwrap_pointer_to_struct_type (typ : Typ.t) =
    match typ.desc with Tptr ({desc= Tstruct pointee}, _) -> pointee | _ -> assert false


  let destructor map_t classname {FuncArg.arg_payload} =
    let open PulseModelsDSL.Syntax in
    start_named_model ("folly::" ^ classname ^ "::~" ^ classname)
    @@ fun () ->
    let* {callee_procname} = get_data in
    let key_t, value_t =
      match Procname.get_class_type_name callee_procname with
      | Some (CppClass {template_spec_info= Template {args= TType key :: TType value :: _}}) ->
          (key, value)
      | _ ->
          L.die InternalError "F14 destructor matcher accepted missing template types"
    in
    let* pair = access NoAccess arg_payload pair_access in
    let cause = Invalidation.CppMap (map_t, Destructor) in
    (* Destroy the entry storage, not what its raw pointer reaches. Keep the original
       allocation obligation for the leak check when the last real root disappears. *)
    invalidate_access cause arg_payload pair_access
    @@> invalidate_access cause pair (pair_first_access key_t value_t)
    @@> invalidate_access cause pair (pair_second_access key_t value_t)


  let has_integral_key map =
    Option.exists (extract_key_and_value_types map) ~f:(fun (key, _) ->
        match key.Typ.desc with Tint _ -> true | _ -> false )


  let forget_lookup_witness_dsl ({FuncArg.arg_payload} as map) =
    let open PulseModelsDSL.Syntax in
    if has_integral_key map then
      let* no_witness = int 0 in
      store_field ~ref:arg_payload lookup_present_field no_witness
    else ret ()


  let set_lookup_witness_dsl arg_payload key_value =
    let open PulseModelsDSL.Syntax in
    match key_value with
    | None ->
        ret ()
    | Some (value, _) ->
        let* present = int 1 in
        store_field ~ref:arg_payload lookup_key_field value
        @@> store_field ~ref:arg_payload lookup_present_field present


  let return_value_reference_dsl ({FuncArg.arg_payload} as map) : unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    Option.value_map (extract_key_and_value_types map) ~default:(ret ()) ~f:(fun (key_t, value_t) ->
        let* pair = access Read arg_payload pair_access in
        let* value_ref = access Read pair (pair_second_access key_t value_t) in
        assign_ret value_ref )


  let return_value_reference desc map =
    let open PulseModelsDSL.Syntax in
    start_named_model desc @@ fun () -> return_value_reference_dsl map


  let return_it_dsl arg_payload it : unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* pair = access Read arg_payload pair_access in
    store ~ref:it pair


  let return_it desc arg_payload it =
    let open PulseModelsDSL.Syntax in
    start_named_model desc @@ fun () -> return_it_dsl arg_payload it


  (* A number of map functions return pair<iterator, bool>. *)
  (* Make an iterator the first field of a pair and return it. *)
  let return_it_pair_first_dsl map_payload FuncArg.{arg_payload; typ} :
      unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* it = fresh () in
    let* pair = access Read map_payload pair_access in
    store ~ref:it pair
    @@> write_field ~ref:arg_payload (Fieldname.make (unwrap_pointer_to_struct_type typ) "first") it


  let reset_backing_fields_dsl ({FuncArg.arg_payload} as map) : unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    Option.value_map (extract_key_and_value_types map) ~default:(ret ()) ~f:(fun (key_t, value_t) ->
        let* first = fresh () in
        let* second = fresh () in
        let* pair = fresh () in
        write_field ~ref:pair (pair_first_field key_t value_t) first
        @@> write_field ~ref:pair (pair_second_field key_t value_t) second
        @@> write_field ~ref:arg_payload pair_field pair )


  let update_last_dsl arg_payload key_payload : unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    AddressAttributes.add_one (fst arg_payload) (LastLookup (fst key_payload)) |> exec_command


  let key_value_dsl map key_payload =
    let open PulseModelsDSL.Syntax in
    match extract_key_and_value_types map with
    | Some ({Typ.desc= Tint _}, _) ->
        let* value = load key_payload in
        let* constant = as_constant_q value in
        let key =
          match constant with
          | Some q when Z.equal (Q.den q) Z.one ->
              Attribute.KnownInteger (IntLit.of_big_int (Q.num q))
          | _ ->
              Attribute.SymbolicInteger (fst value)
        in
        ret (Some (value, key))
    | _ ->
        ret None


  let set_last_value_dsl ~known_present arg_payload key_value =
    let open PulseModelsDSL.Syntax in
    match key_value with
    | None ->
        ret ()
    | Some (_, key) ->
        AddressAttributes.add_one (fst arg_payload)
          (Attribute.LastLookupValue {key; first_key= Some key; known_present})
        |> exec_command


  let forget_key_membership_dsl ({FuncArg.arg_payload} as map) =
    let open PulseModelsDSL.Syntax in
    exec_command (AddressAttributes.forget_last_lookup_presence (fst arg_payload))
    @@> forget_lookup_witness_dsl map


  let update_last ~desc ({FuncArg.arg_payload} as map) key_payload =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* key_value = key_value_dsl map key_payload in
    (* Queries do not prove membership; retain their existing same-source handling. *)
    set_last_value_dsl ~known_present:false arg_payload key_value
    @@> update_last_dsl arg_payload key_payload


  let check_last_dsl arg_payload key_payload key_value : bool PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    let* last_lookup = AddressAttributes.get_last_lookup (fst arg_payload) |> exec_pure_operation in
    let* snapshot =
      exec_pure_operation (fun astate ->
          AddressAttributes.find_opt `Post (fst arg_payload) astate
          |> Option.bind ~f:Attributes.get_last_lookup_value )
    in
    let same_source =
      Option.value_map last_lookup ~default:false ~f:(AbstractValue.equal (fst key_payload))
    in
    match (last_lookup, key_value, snapshot) with
    | Some _, Some (value, _), Some (key, first_key, known_present) ->
        let* equal, equal_first =
          exec_pure_operation (fun astate ->
              let phi = astate.AbductiveDomain.path_condition in
              let matches (key : Attribute.lookup_key) =
                match key with
                | KnownInteger old ->
                    Option.exists
                      (Formula.as_constant_q phi (fst value))
                      ~f:(fun current -> Q.equal current (Q.of_bigint (IntLit.to_big_int old)))
                | SymbolicInteger old ->
                    let repr = Formula.get_var_repr phi in
                    AbstractValue.equal (repr old) (repr (fst value))
                    || Option.exists
                         (Option.both (Formula.as_constant_q phi old)
                            (Formula.as_constant_q phi (fst value)) )
                         ~f:(fun (left, right) -> Q.equal left right)
              in
              (matches key, Option.value_map first_key ~default:true ~f:matches) )
        in
        ret ((equal && known_present) || (same_source && equal_first))
    | _ ->
        ret same_source


  (* The classes of folly's F14 storage whose members every F14 constructor initialises: the table,
     its size, shift and packed-begin state, and the vector policy's value array. Not
     [ObjectHolder], which holds the hasher, key-equal and allocator the map is given (by value, or
     as its base when empty): those are built by their own constructors, whatever namespace declares
     their types. Nor an allocator's fancy pointer type, which is the allocator's. *)
  let f14_storage_classes =
    [ "F14BasicMap"
    ; "F14Table"
    ; "VectorContainerPolicy"
    ; "SizeAndChunkShiftAndPackedBegin"
    ; "PackedSizeAndChunkShift"
    ; "UnpackedSizeAndChunkShift"
    ; "PackedChunkItemPtr" ]


  let is_f14_storage_class name =
    match QualifiedCppName.to_list (Typ.Name.unqualified_name name) with
    | ["folly"; "f14"; "detail"; class_name] ->
        List.mem f14_storage_classes class_name ~equal:String.equal
    | _ ->
        false


  (* The map is represented by [pair_field], so no model writes its own members -- folly's
     [table_.chunks_], [table_.values_] and the rest. Every F14 constructor initialises them, so
     record that, as fbvector and folly::Function do: see [initialize_declared_fields]. Only the
     storage F14 itself guarantees: the map class and [f14_storage_classes]. *)
  let constructor map_t classname map args =
    let open PulseModelsDSL.Syntax in
    let desc = Format.asprintf "%a::%s" Invalidation.pp_map_type map_t classname in
    start_named_model desc
    @@ fun () ->
    let* ({callee_procname} as model_data) = get_data in
    let owned name =
      is_f14_storage_class name
      || Option.exists (Procname.get_class_type_name callee_procname) ~f:(Typ.Name.equal name)
    in
    let* () =
      exec_command
        (initialize_declared_fields ~owned map.FuncArg.arg_payload callee_procname model_data)
    in
    let* () =
      match args with
      | source :: _ ->
          let same_map_type =
            Option.exists
              (Option.both
                 (struct_name_of_type map.FuncArg.typ)
                 (struct_name_of_type source.FuncArg.typ) )
              ~f:(fun (left, right) -> Typ.Name.equal left right)
          in
          let may_move =
            List.nth (IRAttributes.load_formal_types callee_procname) 1
            |> Option.value_map ~default:true ~f:Typ.is_rvalue_reference
          in
          (* A copy leaves its source's witness intact. Missing signature information must not
             justify keeping a witness for a possibly moved source. *)
          if same_map_type && may_move then forget_key_membership_dsl source else ret ()
      | _ ->
          ret ()
    in
    reset_backing_fields_dsl map @@> forget_key_membership_dsl map


  let invalidate_references_dsl map_t map_f ({FuncArg.arg_payload} as map) :
      unit PulseModelsDSL.model_monad =
    let open PulseModelsDSL.Syntax in
    Option.value_map (extract_key_and_value_types map) ~default:(ret ()) ~f:(fun (key_t, value_t) ->
        let cause = Invalidation.CppMap (map_t, map_f) in
        let* pair = access NoAccess arg_payload pair_access in
        invalidate_access cause arg_payload pair_access
        @@> invalidate_access cause pair (pair_first_access key_t value_t)
        @@> invalidate_access cause pair (pair_second_access key_t value_t)
        @@> reset_backing_fields_dsl map )


  let invalidate_references map_t map_f map =
    let open PulseModelsDSL.Syntax in
    let desc =
      Format.asprintf "%a::%a" Invalidation.pp_map_type map_t Invalidation.pp_map_function map_f
    in
    start_named_model desc
    @@ fun () ->
    let* () =
      match (map_f : Invalidation.map_function) with
      | Clear | OperatorEqual ->
          forget_key_membership_dsl map
      | _ ->
          ret ()
    in
    invalidate_references_dsl map_t map_f map


  let operator_bracket desc map_t ({FuncArg.arg_payload} as map) key_payload =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* key_value = key_value_dsl map key_payload in
    let* double_lookup = check_last_dsl arg_payload key_payload key_value in
    let* () =
      match key_value with
      | None ->
          if double_lookup then ret () else invalidate_references_dsl map_t OperatorBracket map
      | Some (key, _) ->
          (* These ordinary heap reads become input conditions in a helper's summary. Keep
             the old backing cells in the stable case, including aliases held by its caller. *)
          let* previous = load_access ~no_access:true arg_payload (FieldAccess lookup_key_field) in
          let* present =
            load_access ~no_access:true arg_payload (FieldAccess lookup_present_field)
          in
          let unmatched =
            if double_lookup then
              (* The legacy same-source shortcut can follow a query or a destructive mutation.
                 Retain that local behavior, but do not turn it into new input evidence. *)
              forget_lookup_witness_dsl map
            else
              invalidate_references_dsl map_t OperatorBracket map
              @@> set_lookup_witness_dsl arg_payload key_value
          in
          disj
            [ prune_eq_int present IntLit.one @@> prune_eq previous key
              @@> set_lookup_witness_dsl arg_payload key_value
            ; prune_ne_int present IntLit.one @@> unmatched
            ; prune_eq_int present IntLit.one @@> prune_ne previous key @@> unmatched ]
    in
    update_last_dsl arg_payload key_payload
    @@> set_last_value_dsl ~known_present:true arg_payload key_value
    @@> return_value_reference_dsl map


  let emplace_hint desc map_t map_f ({FuncArg.arg_payload} as map) args =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    (* We expect the last argument to be the returned iterator. *)
    (* This will only throw if SIL intermediate representation changes. *)
    let it = (List.last_exn args).FuncArg.arg_payload in
    invalidate_references_dsl map_t map_f map @@> return_it_dsl arg_payload it


  let emplace desc map_t map_f ({FuncArg.arg_payload} as map) args =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let last_arg = List.last_exn args in
    invalidate_references_dsl map_t map_f map @@> return_it_pair_first_dsl arg_payload last_arg


  let try_emplace ~hinted map_t map_f map args =
    (* The hinted version returns an iterator, other overloads a pair<iterator, bool>. *)
    let desc =
      Format.asprintf "%a::%a" Invalidation.pp_map_type map_t Invalidation.pp_map_function map_f
    in
    if hinted then emplace_hint desc map_t map_f map args else emplace desc map_t map_f map args


  let insert ~hinted map_t map_f map return_arg = try_emplace ~hinted map_t map_f map [return_arg]

  let find map_t ({FuncArg.arg_payload} as map) key_payload it =
    let open PulseModelsDSL.Syntax in
    let desc = Format.asprintf "%a::find" Invalidation.pp_map_type map_t in
    start_named_model desc
    @@ fun () ->
    let* key_value = key_value_dsl map key_payload in
    update_last_dsl arg_payload key_payload
    @@> set_last_value_dsl ~known_present:false arg_payload key_value
    @@> return_it_dsl arg_payload it


  let swap map_t ({FuncArg.arg_payload} as map) ({FuncArg.arg_payload= other_payload} as other_map)
      =
    let open PulseModelsDSL.Syntax in
    let desc = Format.asprintf "%a::swap" Invalidation.pp_map_type map_t in
    start_named_model desc
    @@ fun () ->
    let* witnesses =
      if has_integral_key map && has_integral_key other_map then
        let* key = load_access ~no_access:true arg_payload (FieldAccess lookup_key_field) in
        let* present = load_access ~no_access:true arg_payload (FieldAccess lookup_present_field) in
        let* other_key = load_access ~no_access:true other_payload (FieldAccess lookup_key_field) in
        let* other_present =
          load_access ~no_access:true other_payload (FieldAccess lookup_present_field)
        in
        ret (Some (key, present, other_key, other_present))
      else ret None
    in
    let* arg_pair = access Read arg_payload pair_access in
    let* other_pair = access Read other_payload pair_access in
    write_field ~ref:arg_payload pair_field other_pair
    @@> write_field ~ref:other_payload pair_field arg_pair
    @@> forget_key_membership_dsl map
    @@> forget_key_membership_dsl other_map
    @@> Option.value_map witnesses ~default:(ret ())
          ~f:(fun (key, present, other_key, other_present) ->
            store_field ~ref:arg_payload lookup_key_field other_key
            @@> store_field ~ref:arg_payload lookup_present_field other_present
            @@> store_field ~ref:other_payload lookup_key_field key
            @@> store_field ~ref:other_payload lookup_present_field present )


  let iterator_star desc it =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* pair = load it in
    assign_ret pair


  let iterator_copy desc it other =
    let open PulseModelsDSL.Syntax in
    start_named_model desc
    @@ fun () ->
    let* pair = load other in
    store ~ref:it pair
    @@> lift_to_monad (lift_model (ForwardIterator.copy_position ~src:other ~dst:it))
end

(** [rbegin] and [rend] return a [std::reverse_iterator] over [end()] and over [begin()]
    respectively, and both standard libraries keep that base iterator in a member called [current].
    Binding it with the container's own [begin] or [end] model is all that is needed: the library's
    [operator*] copies the base iterator, steps it back and dereferences it, and those are modelled,
    so reverse iteration needs no model of its own. Without this the base comes from the container's
    internal array, which is not modelled, and a value stored through a reverse iterator is
    reachable from nothing. *)
let reverse_begin_or_end base_model ~desc collection (ret : _ FuncArg.t) : model_no_non_disj =
 fun ({path; location} as model_data) astate ->
  match ret.FuncArg.typ with
  | {Typ.desc= Tptr ({desc= Tstruct (CppClass {name} as reverse_iterator)}, _)}
    when Option.exists (QualifiedCppName.extract_last name) ~f:(fun (last, _) ->
             String.is_prefix last ~prefix:"reverse_iterator" ) ->
      let<*> astate, base =
        PulseOperations.eval_access path Read location ret.FuncArg.arg_payload
          (FieldAccess (Fieldname.make reverse_iterator "current"))
          astate
      in
      base_model ~desc collection base model_data astate
  | _ ->
      Basic.ok_continue astate


let get_cpp_matchers =
  let cpp_separator_regex = Str.regexp_string "::" in
  fun config ~model ->
    let open ProcnameDispatcher.Call in
    List.filter_map
      ~f:(fun m ->
        match Str.split cpp_separator_regex m with
        | [] ->
            None
        | first :: rest ->
            Some (List.fold rest ~f:( &:: ) ~init:(-first) &--> model m) )
      config


module AbortIfFieldEquals = struct
  (** [field = None]: the argument itself is compared, e.g. the level a fatal log message is
      constructed with *)
  type entry =
    { procedure: string list
    ; arg: int
    ; struct_name: string list option
    ; field: string option
    ; value: IntLit.t }

  let split_qualified =
    let cpp_separator_regex = Str.regexp_string "::" in
    fun s -> Str.split cpp_separator_regex s


  let entry_of_json (json : Yojson.Safe.t) =
    let error () =
      L.die UserError
        "--pulse-model-abort-if-field-equals: expected objects with string fields \"procedure\", \
         \"struct\" and \"field\" and integer fields \"arg\" (0 to 3) and \"value\", got %s"
        (Yojson.Safe.to_string json)
    in
    match json with
    | `Assoc fields -> (
        let string name =
          match List.Assoc.find fields ~equal:String.equal name with
          | Some (`String s) when not (String.is_empty s) ->
              split_qualified s
          | _ ->
              error ()
        in
        let int name =
          match List.Assoc.find fields ~equal:String.equal name with
          | Some (`Int i) ->
              i
          | _ ->
              error ()
        in
        let field =
          match List.Assoc.find fields ~equal:String.equal "field" with
          | Some (`String s) when not (String.is_empty s) ->
              Some s
          | None ->
              None
          | _ ->
              error ()
        in
        let struct_name =
          match (field, List.Assoc.find fields ~equal:String.equal "struct") with
          | None, None ->
              None
          | Some _, _ ->
              Some (string "struct")
          | None, Some _ ->
              error ()
        in
        match int "arg" with
        | arg when arg >= 0 && arg <= 3 ->
            { procedure= string "procedure"
            ; arg
            ; struct_name
            ; field
            ; value= IntLit.of_int (int "value") }
        | _ ->
            error () )
    | _ ->
        error ()


  let entries () =
    match Config.pulse_model_abort_if_field_equals with
    | `Null ->
        []
    | `List entries ->
        List.map entries ~f:entry_of_json
    | json ->
        entry_of_json json |> List.return


  let model ~field_name ~value arg : model =
    let open PulseModelsDSL.Syntax in
    start_model
    @@ fun () ->
    let* field_value =
      match field_name with
      | Some field_name ->
          load_access arg (FieldAccess field_name)
      | None ->
          ret arg
    in
    disj
      [ prune_eq_int field_value value @@> lift_to_monad (Basic.early_exit ~kind:Fatal)
      ; (let* () = prune_ne_int field_value value in
         let* ret = fresh () in
         assign_ret ret ) ]


  let matchers =
    let open ProcnameDispatcher.Call in
    let qualified = function
      | first :: rest ->
          List.fold rest ~f:( &:: ) ~init:(-first)
      | [] ->
          (* [entry_of_json] rejects empty names *)
          assert false
    in
    List.map (entries ()) ~f:(fun {procedure; arg; struct_name; field; value} ->
        let proc = qualified procedure in
        let capt, field_name =
          match (struct_name, field) with
          | Some struct_name, Some field ->
              ( capt_arg_payload_of_typ (qualified struct_name)
              , Some (Fieldname.make (Typ.CStruct (QualifiedCppName.of_list struct_name)) field) )
          | _ ->
              (capt_arg_payload, None)
        in
        let model = model ~field_name ~value in
        match arg with
        | 0 ->
            proc $ capt $+...$--> model
        | 1 ->
            proc $ any_arg $+ capt $+...$--> model
        | 2 ->
            proc $ any_arg $+ any_arg $+ capt $+...$--> model
        | _ ->
            proc $ any_arg $+ any_arg $+ any_arg $+ capt $+...$--> model )
end

module ReturnConstant = struct
  (** A reporter that is declared in a header and defined in a library the analysis does not see
      returns a fresh value, so a guard written as [if (CHECK(c))], which expands to
      [c ? true : report(...)], cannot be proved to hold and the code it guards is analysed with [c]
      false. Where the reporter's contract is to return a constant, [value] says so. *)
  type entry = {procedure: string list; value: int}

  let entry_of_json (json : Yojson.Safe.t) =
    let error () =
      L.die UserError
        "--pulse-model-return-constant: expected objects with a non-empty string field \
         \"procedure\" and an integer field \"value\", got %s"
        (Yojson.Safe.to_string json)
    in
    match json with
    | `Assoc fields -> (
        let procedure =
          match List.Assoc.find fields ~equal:String.equal "procedure" with
          | Some (`String s) when not (String.is_empty s) ->
              AbortIfFieldEquals.split_qualified s
          | _ ->
              error ()
        in
        match List.Assoc.find fields ~equal:String.equal "value" with
        | Some (`Int value) when not (List.is_empty procedure) ->
            {procedure; value}
        | _ ->
            error () )
    | _ ->
        error ()


  let entries () =
    match Config.pulse_model_return_constant with
    | `Null ->
        []
    | `List entries ->
        List.map entries ~f:entry_of_json
    | json ->
        entry_of_json json |> List.return


  let matchers =
    let open ProcnameDispatcher.Call in
    List.filter_map (entries ()) ~f:(fun {procedure; value} ->
        match procedure with
        | [] ->
            (* [entry_of_json] rejects empty names *)
            None
        | first :: rest ->
            let desc =
              Printf.sprintf "%s(), modelled as returning %d due to configuration option"
                (String.concat ~sep:"::" procedure)
                value
            in
            Some
              ( List.fold rest ~f:( &:: ) ~init:(-first)
              &--> lift_model (Basic.return_int ~desc (Int64.of_int value)) ) )
end

let abort_matchers : matcher list =
  (* --pulse-model-abort names functions that abort but are not [[noreturn]], so the only
     thing that makes them fatal is being on that list *)
  get_cpp_matchers ~model:(fun _ -> Basic.early_exit ~kind:Fatal) Config.pulse_model_abort
  |> List.map ~f:(ProcnameDispatcher.Call.map_matcher ~f:lift_model)


module Pair = struct
  let make_pair type1 type2 value1 value2 (return_param, _) : model_no_non_disj =
    let make_pair_field =
      Fieldname.make
        (Typ.CppClass
           { name= QualifiedCppName.of_qual_string "std::pair"
           ; template_spec_info= Template {mangled= None; args= [TType type1; TType type2]}
           ; is_union= false } )
    in
    let first = make_pair_field "first" in
    let second = make_pair_field "second" in
    let desc = "std::make_pair()" in
    fun {path; location} astate ->
      let hist = Hist.single_call path location desc in
      let<**> astate, value1 = Basic.deep_copy path location ~value:value1 ~desc astate in
      let<**> astate, value2 = Basic.deep_copy path location ~value:value2 ~desc astate in
      let<*> astate =
        PulseOperations.write_field path location ~ref:(return_param, hist) first ~obj:value1 astate
      in
      let<+> astate =
        PulseOperations.write_field path location ~ref:(return_param, hist) second ~obj:value2
          astate
      in
      astate
end

module Thrift = struct
  let field_ref ~name tgt src : model =
    let open PulseModelsDSL.Syntax in
    start_named_model ("apache::thrift::" ^ name) @@ fun () -> store ~ref:tgt src


  let field_ref_star ~name this : model =
    let open PulseModelsDSL.Syntax in
    start_named_model ("apache::thrift::" ^ name ^ "::operator*")
    @@ fun () ->
    let* inner = load this in
    assign_ret inner


  let field_ref_arrow ~name this : model =
    let open PulseModelsDSL.Syntax in
    start_named_model ("apache::thrift::" ^ name ^ "::operator->")
    @@ fun () ->
    let* inner = load this in
    assign_ret inner
end

module ProgramOptions = struct
  (** boost::program_options' option-declaration chain ADOPTS the [value_semantic] it is handed.
      [options_description_easy_init::operator()] forwards its argument to [option_description],
      which keeps it in

      {v shared_ptr<const value_semantic> m_value_semantic; v}

      (boost/program_options/options_description.hpp). [po::value<T>()] hands over a raw [new]-ed
      [typed_value<T>*], and from the [operator()] on, boost owns it.

      Pulse cannot see that for itself. The parameter is a POINTER TO CONST, and
      [PulseCallOperations.unknown_call] deliberately does not let a pointer-to-const argument
      escape -- havoc'ing a const pointee would record a [WrittenTo] and destroy
      PULSE_UNNECESSARY_COPY / PULSE_CONST_REFABLE. So every procedure that declares a program
      option is reported as leaking its option values.

      Modelling the adoption by name is exact rather than a guess about unknown callees: const-ness
      alone never implies a transfer, but boost's contract here is visible in the header. Measured
      on 577 real files: this removes 89 false positives and no true positive. *)
  let adopt_value_semantic value : model =
    let open PulseModelsDSL.Syntax in
    start_named_model "boost::program_options adopts the value_semantic"
    @@ fun () -> remove_allocation_attr_transitively [value]
end

let folly_co_yield_co_error : model =
  let open PulseModelsDSL.Syntax in
  start_named_model "folly::coro::detail::*::yield_value(folly::coro::co_error)" @@ fun () -> throw


(* Whether some disjunct of the callee's own summary can return null.

   The list says a function MAY return null; a callee Pulse could analyse has already answered
   that question for itself. If no disjunct of its summary returns null, the body disproves the
   list entry on every path, and applying the model would discard a summary that is known safe
   and report a path the body rules out, which is the false positive this guard removes.

   Only the plain return value is examined. A callee that returns through a hidden parameter is
   left to the model as before: the answer is not in the return variable and guessing it wrong
   would silently drop a real null. *)
let summary_can_return_null callee_procname (summary : PulseSummary.t) =
  let ret_var = Var.of_pvar (Pvar.get_ret_pvar callee_procname) in
  List.exists summary.PulseSummary.main.PulseSummary.pre_post_list ~f:(function
    | ExecutionDomain.ContinueProgram (astate : AbductiveDomain.Summary.t) -> (
        let astate_t : AbductiveDomain.t = (astate :> AbductiveDomain.t) in
        let post = (AbductiveDomain.Summary.get_post astate :> BaseDomain.t) in
        match BaseStack.find_opt ret_var post.BaseDomain.stack with
        | None ->
            (* no binding for the return value: say nothing rather than "cannot be null" *)
            true
        | Some value_origin -> (
            (* The stack binds a variable to its ADDRESS, so the returned value is one dereference
               away and that is where the nullness is recorded. Testing the address instead finds
               nothing and silently concludes the function cannot return null. *)
            let addr = AbductiveDomain.CanonValue.canon astate_t (ValueOrigin.value value_origin) in
            let v =
              match BaseMemory.find_edge_opt addr Dereference post.BaseDomain.heap with
              | Some (value, _) ->
                  AbductiveDomain.CanonValue.downcast
                    (AbductiveDomain.CanonValue.canon astate_t value)
              | None ->
                  AbductiveDomain.CanonValue.downcast addr
            in
            (* Two ways a disjunct says the return is null, and both have to be asked. The formula
               knows it when the body returns a literal; when the null came from a branch on state
               the value carries the invalidation attribute instead, and the return may even be
               aliased to the field that decided it. Asking only the formula misses exactly the
               case the list is for -- a documented null on a live error path. *)
            Formula.is_known_zero (AbductiveDomain.Summary.get_path_condition astate) v
            ||
            match AbductiveDomain.AddressAttributes.find_opt `Post v astate_t with
            | Some attrs -> (
              match Attributes.get_invalid attrs with
              | Some (Invalidation.ConstantDereference i, _) ->
                  IntLit.iszero i
              | _ ->
                  false )
            | None ->
                false ) )
    | _ ->
        false )


(* Can the body produce a null return AT ALL? Answered from the CFG rather than the summary,
   and that is the whole point: the summary is precisely what the disjunct cap truncated, whereas
   every [return] in the procedure is in the CFG whether or not Pulse explored a path reaching it.
   So this question stays decidable exactly where "what did the cap drop" does not.

   Two conditions, and BOTH are needed:

   - every store to the return variable writes something provably non-null. Only an ADDRESS
     counts: [&x] for a program variable cannot be null. A temporary loaded from memory, a call
     result or any other expression is left as "could be null". [&p->f] is deliberately not
     counted -- with a null [p] and a zero offset it is null.

   - every path to the normal exit actually performs one of those stores. Looking only at the
     stores that exist misses a path that falls off the end of a non-void function: it writes
     nothing, so there is no store to find and no store to object to, and the return the caller
     reads is whatever was there. Over the disjunct cap that path can be the one Pulse dropped,
     which is when the summary cannot be consulted about it either -- so the question has to be
     asked of the CFG, like the first one.

   [false] when the procedure cannot be loaded, or when no store to the return variable is found
   at all: both mean "not proven", which keeps the model's existing behaviour. *)
let returns_only_non_null callee_procname =
  match Procdesc.load callee_procname with
  | None ->
      false
  | Some proc_desc ->
      let ret_pvar = Procdesc.get_ret_var proc_desc in
      let is_non_null = function
        | Exp.Lvar _ ->
            (* the address of a global, local or parameter slot *)
            true
        | Exp.Const (Const.Cint i) ->
            not (IntLit.iszero i)
        | Exp.Const (Const.Cfun _) ->
            true
        | _ ->
            false
      in
      let is_ret_store = function
        | Sil.Store {e1= Exp.Lvar pvar} ->
            Pvar.equal pvar ret_pvar
        | _ ->
            false
      in
      let found_a_return, all_stores_non_null =
        Procdesc.fold_instrs proc_desc ~init:(false, true) ~f:(fun (found, non_null) _node instr ->
            match instr with
            | Sil.Store {e1= Exp.Lvar pvar; e2} when Pvar.equal pvar ret_pvar ->
                (true, non_null && is_non_null e2)
            | _ ->
                (found, non_null) )
      in
      (* Backward "every path from here to the normal exit stores the return variable". A node
         that stores is itself the witness; the exit node has not stored; a node with no
         successors other than the exit does not reach it, so it has nothing to answer for.
         Initialising to [true] and intersecting is the greatest fixpoint, which is what makes a
         loop that never returns count as satisfied rather than as a missing store. *)
      let exit_node = Procdesc.get_exit_node proc_desc in
      let nodes = Procdesc.get_nodes proc_desc in
      let stores_on_every_path = ref Procdesc.NodeMap.empty in
      let get node =
        Procdesc.NodeMap.find_opt node !stores_on_every_path |> Option.value ~default:true
      in
      let pass () =
        List.fold nodes ~init:false ~f:(fun changed node ->
            let value =
              if Instrs.exists (Procdesc.Node.get_instrs node) ~f:is_ret_store then true
              else if Procdesc.Node.equal node exit_node then false
              else
                match Procdesc.Node.get_succs node with
                | [] ->
                    true
                | succs ->
                    List.for_all succs ~f:get
            in
            if Bool.equal value (get node) then changed
            else (
              stores_on_every_path := Procdesc.NodeMap.add node value !stores_on_every_path ;
              true ) )
      in
      let rec fixpoint () = if pass () then fixpoint () in
      fixpoint () ;
      found_a_return && all_stores_non_null && get (Procdesc.get_start_node proc_desc)


(* Run as an unknown call first: calls that cannot change the memory they read return the same
   value, so checking one of them checks the others. *)
(* What to do with a call to a function on the nullable-return list. *)
type nullable_action =
  | Apply_summary  (** the body rules null out on every path: run the call, add nothing *)
  | Apply_summary_and_null
      (** the summary is under-approximate, so run the call AND add the list's null case *)
  | Unknown_model  (** no usable summary: the original model *)

let nullable_action (analysis_data : PulseSummary.t InterproceduralAnalysis.t) callee_procname =
  let has_return_param =
    Option.exists (IRAttributes.load callee_procname) ~f:(fun attrs ->
        attrs.ProcAttributes.has_added_return_param )
  in
  if has_return_param then Unknown_model
  else
    match analysis_data.InterproceduralAnalysis.analyze_dependency callee_procname with
    | Ok summary ->
        let disjuncts = summary.PulseSummary.main.PulseSummary.pre_post_list in
        if List.length disjuncts >= Config.pulse_max_disjuncts then
          (* The analysis under-approximates once it reaches the disjunct cap, so this summary may
             have dropped paths -- possibly the one that returns null. "No disjunct returns null"
             then means "none of the ones that survived". Apply the summary anyway, so everything
             else the callee does still happens, and add the null case the list claims. Routing
             the call to the unknown-call model instead loses the callee's writes to globals.

             Unless no [return] in the body can yield null, in which case no dropped path could
             have returned null either and the injection would be pure noise: crossing the cap
             alone would make every caller of such a function report. *)
          if returns_only_non_null callee_procname then Apply_summary else Apply_summary_and_null
        else if summary_can_return_null callee_procname summary then Unknown_model
        else Apply_summary
    | Error _ ->
        (* no summary: a declaration, or a body Pulse could not analyse. This is the case the list
           exists for, so keep today's behaviour. *)
        Unknown_model


(* The null a nullable-list callee may return is a FAILURE value: the list is the statement
   that this callee reports failure by returning null. Record which call produced it, so a
   checker downstream can say what failed rather than only that something is null. *)
let nullable_failure_origin callee_procname location =
  Attribute.FailureOutcome
    (Attribute.FailureOriginSet.singleton
       {Attribute.FailureOrigin.source= NullableReturn; callee= callee_procname; location} )


let nullable_model_unknown args : model =
  let open PulseModelsDSL.Syntax in
  start_model
  @@ fun () ->
  L.d_printfln ~color:Orange "model for matching nullable functions" ;
  let* {analysis_data= {tenv}; callee_procname; path; location; ret= ret_id, _} = get_data in
  let* () = lift_to_monad (lift_model (PulseModelsImport.Basic.skipped_known_call args)) in
  let has_return_param =
    Option.exists (IRAttributes.load callee_procname) ~f:(fun attrs ->
        attrs.ProcAttributes.has_added_return_param )
  in
  match (List.last args, has_return_param) with
  | Some return_param, true -> (
      let desc = Procname.to_string callee_procname in
      match
        PulseModelsSmartPointers.nullable_return
          ~nullable_origin:(nullable_failure_origin callee_procname location)
          tenv return_param ~desc
      with
      | Some model ->
          lift_to_monad (lift_model model)
      | None ->
          ret () )
  | _ ->
      let* ((v, _) as res) = read (Exp.Var ret_id) in
      disj
        [ (let* hist = add_model_call ValueHistory.epoch in
           let null_deref = Invalidation.ConstantDereference IntLit.zero in
           let res =
             ( v
             , ValueHistory.sequence
                 (ValueHistory.Invalidated (null_deref, location, path.timestamp))
                 hist )
           in
           let* () = and_eq_int res IntLit.zero in
           let* () =
             PulseOperations.invalidate path UntraceableAccess location null_deref res
             |> exec_command
           in
           let* () =
             AddressAttributes.add_one (fst res) (nullable_failure_origin callee_procname location)
             |> exec_command
           in
           assign_ret res )
        ; prune_positive res ]


(* One extra disjunct per surviving post, in which the return value is null. It is built FROM an
   applied post rather than from the state before the call, so it carries the callee's side
   effects too: a null disjunct without them is precisely the false positive that replacing the
   call produced -- the caller would see a global the callee writes still holding its old value. *)
let with_null_return_disjuncts path location callee_procname ret_id results =
  let null_return astate =
    (* A FRESH value, not the one the summary returned. The surviving disjuncts of a capped
       summary all return something the formula already knows is non-null -- the address of a
       global, say -- so constraining that value to zero is unsatisfiable and the disjunct is
       simply lost. The point here is a return the summary never produced. *)
    let v = AbstractValue.mk_fresh () in
    let null_deref = Invalidation.ConstantDereference IntLit.zero in
    let value =
      ( v
      , ValueHistory.sequence
          (ValueHistory.Invalidated (null_deref, location, path.PathContext.timestamp))
          (Hist.single_call path location (Procname.to_string callee_procname)) )
    in
    match PulseArithmetic.and_eq_int v IntLit.zero astate with
    | Unsat _ | Sat (FatalError _) ->
        None
    | Sat (Ok astate) | Sat (Recoverable (astate, _)) ->
        Some
          ( PulseOperations.invalidate path UntraceableAccess location null_deref value astate
          |> AddressAttributes.add_one v (nullable_failure_origin callee_procname location)
          |> PulseOperations.write_id ret_id value )
  in
  (* Interleaved rather than appended: a capped callee has as many posts as the cap allows, so
     doubling them takes the caller over its own cap, and whichever end gets truncated would be
     lost wholesale. Alternating keeps both kinds whatever the truncation takes. *)
  List.concat_map results ~f:(fun result ->
      let null_result =
        match result with
        | Ok (ContinueProgram astate) ->
            null_return astate |> Option.map ~f:(fun astate -> Ok (ContinueProgram astate))
        | Recoverable (ContinueProgram astate, errors) ->
            null_return astate
            |> Option.map ~f:(fun astate -> Recoverable (ContinueProgram astate, errors))
        | Ok _ | Recoverable _ | FatalError _ ->
            (* the call did not continue normally, so there is no return value to make null *)
            None
      in
      result :: Option.to_list null_result )


(* A matched model REPLACES the call: there is no interprocedural fallback once we are here
   (Pulse.ml runs the model INSTEAD of the call). So when the body disproves the list entry we
   cannot simply return -- that would drop the call altogether, losing whatever else the callee
   does: an internal null dereference stops being reported at the call site, and an out-parameter
   the callee initialises is left at its stale value, which invents a null dereference in the
   caller. Apply the callee's real summary instead, which is what "keep the summary" means. *)
let nullable_model args : model =
 fun ({analysis_data; path; location; ret; callee_procname; call_flags} as model_data) astate
     non_disj ->
  match nullable_action analysis_data callee_procname with
  | Unknown_model ->
      nullable_model_unknown args model_data astate non_disj
  | (Apply_summary | Apply_summary_and_null) as action ->
      let add_null = match action with Apply_summary_and_null -> true | _ -> false in
      L.d_printfln ~color:Orange "nullable list entry for %a: applying its real summary%s"
        Procname.pp callee_procname
        (if add_null then " plus a null-return disjunct (summary hit the disjunct cap)" else "") ;
      (* Go straight to the interprocedural call rather than re-dispatching the call expression:
         dispatching would run model matching again, this model would match the same procname a
         second time, and the analysis would not terminate. (The dispatching precedent for models
         resolves a function pointer to a DIFFERENT procname, so it cannot recurse; this one can.) *)
      let actuals = List.map args ~f:(fun {FuncArg.arg_payload; typ} -> (arg_payload, typ)) in
      let formals_opt =
        Option.map (IRAttributes.load callee_procname) ~f:ProcAttributes.get_pvar_formals
      in
      let results, non_disj, _contradiction, _call_status =
        PulseCallOperations.call analysis_data path location callee_procname ~ret ~actuals
          ~formals_opt PulseOperations.ResolvedCall call_flags astate non_disj
      in
      let results =
        if add_null then with_null_return_disjuncts path location callee_procname (fst ret) results
        else results
      in
      (results, non_disj)


let matchers : matcher list =
  let open ProcnameDispatcher.Call in
  [ +BuiltinDecl.(match_builtin __delete) <>$ capt_arg $--> delete
  ; +BuiltinDecl.(match_builtin __delete_array) <>$ capt_arg $--> delete_array ]


let map_matchers =
  let open ProcnameDispatcher.Call in
  let value_it_matcher = -"folly" <>:: "f14" <>:: "detail" <>:: "ValueContainerIterator" in
  let vector_it_matcher = -"folly" <>:: "f14" <>:: "detail" <>:: "VectorContainerIterator" in
  let basic_string_matchers =
    let char_ptr_typ = Typ.mk (Tptr (Typ.mk (Tint IChar), Pk_pointer)) in
    let view_method method_name =
      -"std"
      &::+ (fun (_, procname) name ->
      String.equal
        (String.lsplit2 name ~on:'<' |> Option.value_map ~default:name ~f:fst)
        "basic_string_view"
      && BasicStringView.supports procname )
      &:: method_name
    in
    [ -"std" &:: "basic_string" &:: "basic_string" $ capt_arg_payload
      $+ capt_arg_of_prim_typ char_ptr_typ
      $+...$--> BasicString.constructor_from_constant ~desc:"std::basic_string::basic_string()"
    ; -"std" &:: "basic_string" &:: "basic_string" $ capt_arg_payload $+ capt_arg_payload
      $+ any_arg_of_prim_typ (Typ.mk (Tint IChar))
      $+...$--> BasicString.fill_constructor ~desc:"std::basic_string::basic_string()"
    ; -"std" &:: "basic_string" &:: "basic_string" $ capt_arg_payload $+ capt_arg_payload
      $--> BasicString.copy_constructor ~desc:"std::basic_string::basic_string()"
    ; -"std" &:: "basic_string" &:: "basic_string" $ capt_arg_payload
      $--> BasicString.default_constructor ~desc:"std::basic_string::basic_string()"
    ; -"std" &:: "basic_string" &:: "operator_basic_string_view" $ capt_arg_payload
      $+ capt_arg_payload
      $--> BasicStringView.of_string ~desc:"std::basic_string::operator_basic_string_view()"
    ; -"std" &:: "basic_string" &:: "data" <>$ capt_arg_payload
      $--> BasicString.data ~desc:"std::basic_string::data()"
    ; -"std" &:: "basic_string" &:: "c_str" <>$ capt_arg_payload
      $--> BasicString.data ~desc:"std::basic_string::c_str()"
    ; view_method "basic_string_view" $ capt_arg_payload
      $--> BasicStringView.default_constructor ~desc:"std::basic_string_view::basic_string_view()"
    ; -"std" &:: "basic_string_view" &:: "basic_string_view" $ capt_arg_payload
      $+ capt_arg_payload_of_prim_typ char_ptr_typ
      $--> BasicStringView.constructor_from_char_ptr
             ~desc:"std::basic_string_view::basic_string_view()"
    ; -"std" &:: "basic_string_view" &:: "basic_string_view" $ capt_arg_payload
      $+ capt_arg_payload_of_prim_typ char_ptr_typ
      $+ capt_arg
      $--> BasicStringView.constructor_from_char_ptr_and_size
             ~desc:"std::basic_string_view::basic_string_view()"
    ; -"std" &:: "basic_string_view" &:: "basic_string_view" $ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"std" &:: "basic_string_view")
      $--> BasicStringView.copy_constructor ~desc:"std::basic_string_view::basic_string_view()"
    ; -"std" &:: "basic_string_view" &:: "operator=" <>$ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"std" &:: "basic_string_view")
      $--> BasicStringView.assign ~desc:"std::basic_string_view::operator=()"
    ; -"std" &:: "basic_string_view" &:: "data" <>$ capt_arg_payload
      $--> BasicStringView.data ~desc:"std::basic_string_view::data()"
    ; view_method "size" <>$ capt_arg_payload
      $--> BasicStringView.length ~desc:"std::basic_string_view::size()"
    ; view_method "length" <>$ capt_arg_payload
      $--> BasicStringView.length ~desc:"std::basic_string_view::length()"
    ; view_method "empty" <>$ capt_arg_payload $--> BasicStringView.empty
    ; view_method "operator[]" <>$ capt_arg_payload $+ capt_arg_payload $--> BasicStringView.address
    ; view_method "remove_prefix" <>$ capt_arg_payload $+ capt_arg_payload
      $--> BasicStringView.remove_affix ~desc:"std::basic_string_view::remove_prefix()"
             ~moves_data:true
    ; view_method "remove_suffix" <>$ capt_arg_payload $+ capt_arg_payload
      $--> BasicStringView.remove_affix ~desc:"std::basic_string_view::remove_suffix()"
             ~moves_data:false
    ; view_method "substr" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload
      $+ capt_arg_payload $--> BasicStringView.substr
    ; -"std" &:: "basic_string" &:: "begin" <>$ capt_arg_payload $+ capt_arg_payload
      $--> BasicString.begin_ ~desc:"std::basic_string::begin()"
    ; -"std" &:: "basic_string" &:: "cbegin" <>$ capt_arg_payload $+ capt_arg_payload
      $--> BasicString.begin_ ~desc:"std::basic_string::cbegin()"
    ; -"std" &:: "basic_string" &:: "end" <>$ capt_arg_payload $+ capt_arg_payload
      $--> BasicString.end_ ~desc:"std::basic_string::end()"
    ; -"std" &:: "basic_string" &:: "cend" <>$ capt_arg_payload $+ capt_arg_payload
      $--> BasicString.end_ ~desc:"std::basic_string::cend()"
    ; -"std" &:: "basic_string" &:: "empty" <>$ capt_arg_payload $--> BasicString.empty
    ; -"std" &:: "basic_string" &:: "length" <>$ capt_arg_payload $--> BasicString.length
    ; -"std" &:: "basic_string" &:: "~basic_string" <>$ capt_arg_payload $--> BasicString.destructor
    ]
    @ List.map Invalidation.all_std_string_functions ~f:(fun string_f ->
        -"std" &:: "basic_string"
        &:: Invalidation.std_string_method_name string_f
        $ capt_arg $++$--> BasicString.mutator string_f |> with_non_disj )
  in
  let folly_matchers =
    List.concat_map
      [ ("F14ValueMap", Invalidation.FollyF14Value, [value_it_matcher])
      ; ("F14VectorMap", Invalidation.FollyF14Vector, [vector_it_matcher])
      ; ("F14FastMap", Invalidation.FollyF14Fast, [value_it_matcher; vector_it_matcher]) ]
      ~f:(fun (map_s, map_t, it_matchers) ->
        [ -"folly" <>:: map_s &:: map_s
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $++$--> GenericMapCollection.constructor map_t map_s
        ; -"folly" <>:: map_s
          &::+ GenericMapCollection.bounded_destructor map_s
          <>$ capt_arg_of_typ (-"folly" <>:: map_s)
          $--> GenericMapCollection.destructor map_t map_s
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "operator="
          <>$ capt_arg_of_typ (-"folly" <>:: map_s)
          $+...$--> GenericMapCollection.invalidate_references map_t OperatorEqual
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "clear"
          <>$ capt_arg_of_typ (-"folly" <>:: map_s)
          $--> GenericMapCollection.invalidate_references map_t Clear
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "rehash"
          <>$ capt_arg_of_typ (-"folly" <>:: map_s)
          $+...$--> GenericMapCollection.invalidate_references map_t Rehash
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "reserve"
          <>$ capt_arg_of_typ (-"folly" <>:: map_s)
          $+...$--> GenericMapCollection.invalidate_references map_t Reserve
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "at"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $+...$--> GenericMapCollection.return_value_reference
                      (Format.asprintf "folly::%s::at" map_s)
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "emplace_hint"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $++$--> GenericMapCollection.emplace_hint "folly::F14FastMap::emplace_hint" map_t
                    EmplaceHint
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "emplace"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $++$--> GenericMapCollection.emplace "folly::F14FastMap::emplace" map_t Emplace
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "try_emplace_token"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $++$--> GenericMapCollection.emplace "folly::F14FastMap::try_emplace_token" map_t
                    TryEmplaceToken
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "operator[]"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $+ capt_arg_payload
          $+...$--> GenericMapCollection.operator_bracket "folly::F14FastMap::operator[]" map_t
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "find"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $+ capt_arg_payload $+ capt_arg_payload $--> GenericMapCollection.find map_t
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "begin"
          <>$ capt_arg_payload_of_typ (-"folly" <>:: map_s)
          $+ capt_arg_payload
          $--> GenericMapCollection.return_it (Format.asprintf "folly::%s::begin" map_s)
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "cbegin"
          <>$ capt_arg_payload_of_typ (-"folly" <>:: map_s)
          $+ capt_arg_payload
          $--> GenericMapCollection.return_it (Format.asprintf "folly::%s::cbegin" map_s)
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "contains"
          <>$ capt_arg_of_typ (-"folly" <>:: map_s)
          $+ capt_arg_payload
          $--> GenericMapCollection.update_last ~desc:"folly::f14::detail::F14BasicMap::contains"
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "count"
          <>$ capt_arg_of_typ (-"folly" <>:: map_s)
          $+ capt_arg_payload
          $--> GenericMapCollection.update_last ~desc:"folly::f14::detail::F14BasicMap::count"
        ; -"folly" <>:: map_s &:: "swap"
          <>$ capt_arg_of_typ (-"folly" <>:: map_s)
          $+ capt_arg_of_typ (-"folly" <>:: map_s)
          $--> GenericMapCollection.swap map_t
          (* Order matters for the next matchers in this list. *)
          (* insert_or_assign:
              1. Two arguments only: non-hinted case.
              2. Three arguments with the first being a token: non-hinted case.
              3. Else: hinted case.
          *)
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "insert_or_assign"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $+ any_arg $+ any_arg $+ capt_arg
          $--> GenericMapCollection.insert ~hinted:false map_t InsertOrAssign
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "insert_or_assign"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $+ any_arg_of_typ (-"folly" <>:: "F14HashToken")
          $+ any_arg $+ any_arg $+ capt_arg
          $--> GenericMapCollection.insert ~hinted:false map_t InsertOrAssign
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "insert_or_assign"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $+ any_arg $+ any_arg $+ any_arg $+ capt_arg
          $--> GenericMapCollection.insert ~hinted:true map_t InsertOrAssign
          (* try_emplace:
              1. First argument is an iterator: hinted case.
              2. Else: non-hinted case.
          *)
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "try_emplace"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $+ any_arg_of_typ_exists it_matchers
          $++$--> GenericMapCollection.try_emplace ~hinted:true map_t TryEmplace
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "try_emplace"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $++$--> GenericMapCollection.try_emplace ~hinted:false map_t TryEmplace
          (* insert:
              1. One argument and it's std::initializer_list: return void.
              2. Three arguments (including SIL return): return iterator.
              3. Two arguments (including SIL return matching std::pair type):
                   return pair<iterator, bool>.
              4. Else if two arguments: return void.
          *)
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "insert"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $+ any_arg_of_typ (-"std" &:: "initializer_list")
          $--> GenericMapCollection.invalidate_references map_t Insert
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "insert"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $+ any_arg $+ any_arg $+ capt_arg
          $--> GenericMapCollection.insert ~hinted:true map_t Insert
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "insert"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $+ any_arg
          $+ capt_arg_of_typ (-"std" &:: "pair")
          $--> GenericMapCollection.insert ~hinted:false map_t Insert
        ; -"folly" <>:: "f14" <>:: "detail" <>:: "F14BasicMap" &:: "insert"
          $ capt_arg_of_typ (-"folly" <>:: map_s)
          $+ any_arg $+ any_arg
          $--> GenericMapCollection.invalidate_references map_t Insert ] )
  in
  let folly_iterator_matchers =
    List.concat_map ["ValueContainerIterator"; "VectorContainerIterator"] ~f:(fun it ->
        let copy_method method_name (_, procname) name =
          String.equal name method_name && ForwardIterator.is_copy_method procname
        in
        [ -"folly" <>:: "f14" <>:: "detail" <>:: it &::+ copy_method it <>$ capt_arg_payload
          $+ capt_arg_payload_of_typ (-"folly" <>:: "f14" <>:: "detail" <>:: it)
          $--> GenericMapCollection.iterator_copy
                 (Format.asprintf "folly::f14::detail::%s::%s" it it)
        ; -"folly" <>:: "f14" <>:: "detail" <>:: it &::+ copy_method "operator="
          <>$ capt_arg_payload
          $+ capt_arg_payload_of_typ (-"folly" <>:: "f14" <>:: "detail" <>:: it)
          $--> GenericMapCollection.iterator_copy
                 (Format.asprintf "folly::f14::detail::%s::operator=" it)
        ; -"folly" <>:: "f14" <>:: "detail" <>:: it &:: "operator->" <>$ capt_arg_payload
          $--> GenericMapCollection.iterator_star
                 (Format.asprintf "folly::f14::detail::%s::operator->" it)
        ; -"folly" <>:: "f14" <>:: "detail" <>:: it &:: "operator*" <>$ capt_arg_payload
          $--> GenericMapCollection.iterator_star
                 (Format.asprintf "folly::f14::detail::%s::operator*" it)
        ; -"folly" <>:: "f14" <>:: "detail" <>:: it &:: "operator++"
          &++> Basic.unknown_call "folly::f14::detail::it::operator++"
          |> with_non_disj ] )
  in
  let folly_concurrent_hash_map_matchers =
    (* We ignore all [folly::ConcurrentHashMap] methods as of now, because the summaries from the
       actual source code are too imprecise. *)
    [ -"folly" <>:: "ConcurrentHashMap"
      &::+ (fun _ _ -> true)
      &++> Basic.unknown_call "folly::ConcurrentHashMap" ]
    |> List.map ~f:with_non_disj
  in
  let folly_coro =
    [ -"folly" &:: "coro" &:: "detail"
      &::+ (fun _ _ -> true)
      &:: "yield_value" $ any_arg
      $+ any_arg_of_typ (-"folly" &:: "coro" &:: "co_error")
      $+ any_arg $--> folly_co_yield_co_error ]
  in
  basic_string_matchers @ folly_matchers @ folly_iterator_matchers
  @ folly_concurrent_hash_map_matchers @ folly_coro


let thrift_matchers =
  let open ProcnameDispatcher.Call in
  List.concat_map Typ.thrift_field_refs ~f:(fun field_ref ->
      [ -"apache" &:: "thrift" &:: field_ref &:: field_ref $ capt_arg_payload $+ capt_arg_payload
        $+...$--> Thrift.field_ref ~name:field_ref
      ; -"apache" &:: "thrift" &:: field_ref &:: "operator*" $ capt_arg_payload
        $--> Thrift.field_ref_star ~name:field_ref
      ; -"apache" &:: "thrift" &:: field_ref &:: "operator->" <>$ capt_arg_payload
        $--> Thrift.field_ref_arrow ~name:field_ref ] )


let condition_variable_matchers =
  let open ProcnameDispatcher.Call in
  let wait ?(returns_pred_value = true) cv meth =
    ConditionVariable.wait_with_predicate ~returns_pred_value
      ~desc:(Printf.sprintf "std::%s::%s()" cv meth)
  in
  let any = "condition_variable_any" in
  let stop_token_matchers =
    [ -"std" &:: any &:: "wait" $ any_arg $+ capt_arg_payload $+ any_arg $+ capt_arg
      $--> wait any "wait"
    ; -"std" &:: any &:: "wait_for" $ any_arg $+ capt_arg_payload $+ any_arg $+ any_arg $+ capt_arg
      $--> wait any "wait_for"
    ; -"std" &:: any &:: "wait_until" $ any_arg $+ capt_arg_payload $+ any_arg $+ any_arg
      $+ capt_arg $--> wait any "wait_until" ]
  in
  List.concat_map ["condition_variable"; any] ~f:(fun cv ->
      [ -"std" &:: cv &:: "wait" $ any_arg $+ capt_arg_payload $+ capt_arg
        $--> wait cv "wait" ~returns_pred_value:false
      ; -"std" &:: cv &:: "wait_for" $ any_arg $+ capt_arg_payload $+ any_arg $+ capt_arg
        $--> wait cv "wait_for"
      ; -"std" &:: cv &:: "wait_until" $ any_arg $+ capt_arg_payload $+ any_arg $+ capt_arg
        $--> wait cv "wait_until" ] )
  @ stop_token_matchers


(* A FATAL [android::base::LogMessage]'s destructor aborts via a function-pointer
   aborter Pulse can't follow, so model the FATAL construction as non-returning to
   prune the failing branch of [CHECK(x)]. [FATAL] is the last [LogSeverity]
   enumerator (6); [FATAL_WITHOUT_ABORT] (5) must not match. *)
let log_message_fatal severity : model =
  let open PulseModelsDSL.Syntax in
  let fatal = IntLit.of_int 6 in
  start_model
  @@ fun () ->
  disj
    [ prune_eq_int severity fatal @@> lift_to_monad (Basic.early_exit ~kind:Fatal)
    ; prune_ne_int severity fatal ]


let simple_matchers =
  let open ProcnameDispatcher.Call in
  let is_std_string_equality (_tenv, procname) _ =
    match procname with
    | Procname.C
        { c_name
        ; c_template_args=
            Template
              { args=
                  TType char
                  :: TType {desc= Tstruct (CppClass {name})}
                  :: TType {desc= Tstruct (CppClass {name= allocator_name})}
                  :: _ } } -> (
        Typ.equal char StdTyp.char
        && String.is_prefix (QualifiedCppName.to_qual_string name) ~prefix:"std::"
        && Option.exists (QualifiedCppName.extract_last name) ~f:(fun (last, _) ->
            String.equal
              (String.lsplit2 last ~on:'<' |> Option.value_map ~default:last ~f:fst)
              "char_traits" )
        (* Custom allocators can run user code, including mutating another string while
           constructing this one. The stable-content proof assumes the standard allocator. *)
        && String.is_prefix (QualifiedCppName.to_qual_string allocator_name) ~prefix:"std::"
        && Option.exists (QualifiedCppName.extract_last allocator_name) ~f:(fun (last, _) ->
            String.equal
              (String.lsplit2 last ~on:'<' |> Option.value_map ~default:last ~f:fst)
              "allocator" )
        &&
        match QualifiedCppName.to_rev_list c_name with
        | fname :: (_ :: _ as namespaces) ->
            String.equal
              (String.lsplit2 fname ~on:'<' |> Option.value_map ~default:fname ~f:fst)
              "operator=="
            && String.equal (List.last_exn namespaces) "std"
        | _ ->
            false )
    | _ ->
        false
  in
  let match_nullable_fn (_tenv, proc_name) _ =
    Option.exists Config.pulse_model_return_nullable ~f:(fun r ->
        let s = Procname.to_string proc_name in
        Str.string_match r s 0 )
  in
  map_matchers @ thrift_matchers @ condition_variable_matchers @ AbortIfFieldEquals.matchers
  @ ReturnConstant.matchers
  @ [ +is_std_string_equality &:: "operator=="
      $ capt_arg_payload_of_typ (-"std" &:: "basic_string")
      $+ capt_arg_payload_of_typ (-"std" &:: "basic_string")
      $--> string_equal
    ; -"android" &:: "base" &:: "LogMessage" &:: "LogMessage" $ any_arg $+ any_arg $+ any_arg
      $+ capt_arg_payload $+...$--> log_message_fatal
    ; +BuiltinDecl.(match_builtin __builtin_add_overflow)
      <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload $--> add_overflow
      |> with_non_disj
    ; +BuiltinDecl.(match_builtin __builtin_mul_overflow)
      <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload $--> mul_overflow
      |> with_non_disj
    ; +BuiltinDecl.(match_builtin __builtin_sub_overflow)
      <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload $--> sub_overflow
      |> with_non_disj
    ; +BuiltinDecl.(match_builtin __infer_skip)
      &++> Basic.unknown_call "__infer_skip" |> with_non_disj
    ; (* [(void) e] only reads [e]. Modelling it as an unknown call would hand the callee
         ownership of a pointer operand and drop its allocation, so a leak whose pointer passes
         through a discarded-value expression would never be reported. *)
      +BuiltinDecl.(match_builtin __infer_skip_discard_value)
      &++> (fun _args -> Basic.skip)
      |> with_non_disj
    ; +BuiltinDecl.(match_builtin __infer_ptr_to_member_call)
      &++> Basic.unknown_call ~unresolved_callee:true "__infer_ptr_to_member_call"
      |> with_non_disj
    ; +BuiltinDecl.(match_builtin __infer_structured_binding)
      <>$ capt_exp $+ capt_arg $--> infer_structured_binding |> with_non_disj
    ; +BuiltinDecl.(match_builtin __new) <>$ capt_exp $--> new_
    ; +BuiltinDecl.(match_builtin __new_array) <>$ capt_exp $--> new_array |> with_non_disj
    ; +BuiltinDecl.(match_builtin __placement_new) &++> placement_new
    ; -"apache" &:: "thrift"
      &::+ (fun _ s -> Typ.is_thrift_field_ref_str s)
      &:: "operator=" &--> Basic.skip |> with_non_disj
    ; -"std" &:: "basic_string" &:: "substr"
      &--> Basic.nondet ~desc:"std::basic_string::substr"
      |> with_non_disj
      (* The standard comparison functors are pure predicates whose result says nothing about
         the state, so there is nothing to gain from walking into them.  Walking in is expensive:
         a comparator is called once per step of every associative-container lookup, and under
         C++20 its body reaches the three-way comparison, whose result is not modelled, so each
         call multiplies the caller's disjuncts instead of contributing the two it is worth. *)
    ; -"std" &:: "find_if"
      $ capt_arg_of_typ_exists [-"std" &:: "__wrap_iter"; -"__gnu_cxx" &:: "__normal_iterator"]
      $+ capt_arg $+ capt_arg $+ capt_arg $--> Algorithm.find_if
      (* over raw pointers only: other iterators get no model, the call is analysed as before *)
    ; -"std"
      &::+ PointerIterator.is_function_on_pointers ["find_if"]
      &++> Algorithm.find_if_pointers
      (* the function object of std::ranges::find_if: [__find_if] in libc++, [__find_if_fn] in
         libstdc++ *)
    ; -"std" &:: "ranges" &:: "__find_if" &:: "operator()" &++> Algorithm.ranges_find_if
    ; -"std" &:: "ranges" &:: "__find_if_fn" &:: "operator()" &++> Algorithm.ranges_find_if
    ; -"std" &:: "less" &:: "operator()"
      &--> Basic.nondet ~desc:"std::less::operator()"
      |> with_non_disj
    ; -"std" &:: "greater" &:: "operator()"
      &--> Basic.nondet ~desc:"std::greater::operator()"
      |> with_non_disj
    ; -"std" &:: "less_equal" &:: "operator()"
      &--> Basic.nondet ~desc:"std::less_equal::operator()"
      |> with_non_disj
    ; -"std" &:: "greater_equal" &:: "operator()"
      &--> Basic.nondet ~desc:"std::greater_equal::operator()"
      |> with_non_disj
    ; -"std" &:: "basic_string" &:: "size" $ capt_arg_payload $--> BasicString.size
    ; -"std" &:: "basic_string" &:: "operator[]" <>$ capt_arg_payload $+ capt_arg_payload
      $--> BasicString.address ~desc:"std::basic_string::operator[]"
    ; -"std" &:: "function" &:: "function" $ capt_arg_payload $+ capt_arg
      $--> Function.assign ~desc:"std::function::function"
      |> with_non_disj
    ; -"folly" &:: "Function" &:: "Function" $ capt_arg_payload $+ capt_arg
      $--> Function.assign ~desc:"folly::Function::Function"
      |> with_non_disj
    ; -"folly" &:: "Function" &:: "operator=" $ capt_arg_payload $+ capt_arg
      $--> Function.assign ~desc:"folly::Function::operator="
      |> with_non_disj
    ; -"folly" &:: "Function" &:: "operator_bool"
      &--> Basic.nondet ~desc:"folly::Function::operator_bool()"
      |> with_non_disj
    ; -"folly" &:: "Function" &:: "~Function" &--> Basic.skip |> with_non_disj
    ; -"std" &:: "function" &:: "operator()" $ capt_arg
      $++$--> Function.operator_call ~deref_lambda_ptr:false
    ; -"std" &:: "call_once" $ capt_arg $+ capt_arg $--> Function.call_once
    ; -"folly" &:: "detail" &:: "function" &:: "FunctionTraits" &:: "operator()" $ capt_arg
      $++$--> Function.operator_call ~deref_lambda_ptr:true
    ; -"std" &:: "function" &:: "operator=" $ capt_arg_payload $+ capt_arg
      $--> Function.assign ~desc:"std::function::operator="
      |> with_non_disj
    ; -"std" &:: "atomic" &:: "atomic" <>$ capt_arg_payload $+ capt_arg_payload
      $--> AtomicInteger.constructor |> with_non_disj
    ; -"std" &:: "__atomic_base" &:: "fetch_add" <>$ capt_arg_payload $+ capt_arg_payload
      $+ capt_arg_payload $--> AtomicInteger.fetch_add |> with_non_disj
    ; -"std" &:: "__atomic_base" &:: "fetch_sub" <>$ capt_arg_payload $+ capt_arg_payload
      $+ capt_arg_payload $--> AtomicInteger.fetch_sub |> with_non_disj
    ; -"std" &:: "__atomic_base" &:: "exchange" <>$ capt_arg_payload $+ capt_arg_payload
      $+ capt_arg_payload $--> AtomicInteger.exchange |> with_non_disj
    ; -"std" &:: "__atomic_base" &:: "load" <>$ capt_arg_payload $+? capt_arg_payload
      $--> AtomicInteger.load |> with_non_disj
    ; -"std" &:: "__atomic_base" &:: "store" <>$ capt_arg_payload $+ capt_arg_payload
      $+ capt_arg_payload $--> AtomicInteger.store |> with_non_disj
    ; -"std" &:: "__atomic_base" &:: "operator++" <>$ capt_arg_payload
      $--> AtomicInteger.operator_plus_plus_pre |> with_non_disj
    ; -"std" &:: "__atomic_base" &:: "operator++" <>$ capt_arg_payload $+ capt_arg_payload
      $--> AtomicInteger.operator_plus_plus_post |> with_non_disj
    ; -"std" &:: "__atomic_base" &:: "operator--" <>$ capt_arg_payload
      $--> AtomicInteger.operator_minus_minus_pre |> with_non_disj
    ; -"std" &:: "__atomic_base" &:: "operator--" <>$ capt_arg_payload $+ capt_arg_payload
      $--> AtomicInteger.operator_minus_minus_post |> with_non_disj
    ; -"std" &:: "__atomic_base"
      &::+ (fun _ name -> String.is_prefix ~prefix:"operator_" name)
      <>$ capt_arg_payload $+? capt_arg_payload $--> AtomicInteger.operator_t |> with_non_disj
    ; -"std" &:: "as_const" $ capt_arg_payload
      $--> Basic.id_first_arg ~desc:"std::as_const()"
      |> with_non_disj
    ; -"std" &:: "move_if_noexcept" $ capt_arg_payload
      $--> Basic.id_first_arg ~desc:"std::move_if_noexcept()"
      |> with_non_disj
    ; -"std" &:: "make_move_iterator" $ capt_arg_payload $+ capt_arg_payload
      $--> Std.make_move_iterator_into |> with_non_disj
      (* The adaptor is also spelled by naming its constructor, which the helper above does not
         cover: [std::move_iterator<It>(it)]. Same meaning, so same model, with the object
         under construction playing the part of the temporary the helper fills in. *)
    ; -"std" &:: "move_iterator" &:: "move_iterator" <>$ capt_arg_payload $+ capt_arg_payload
      $--> (fun result wrapped -> Std.make_move_iterator_into wrapped result)
      |> with_non_disj
    ; -"std" &:: "make_move_iterator" $ capt_arg_payload $+...$--> Std.make_move_iterator
      |> with_non_disj
    ; -"std" &:: "make_pair" < capt_typ &+ capt_typ >$ capt_arg_payload $+ capt_arg_payload
      $+ capt_arg_payload $--> Pair.make_pair |> with_non_disj
    ; -"std" &:: "vector" &:: "vector" $ capt_arg_payload
      $--> Vector.default_constructor ~desc:"std::vector::vector()"
      |> with_non_disj
      |> observe_matcher ~rule:"std.vector.vector.1"
    ; -"std" &:: "vector" &:: "vector" <>$ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"std" &:: "initializer_list")
      $+...$--> Vector.init_list_constructor ~desc:"std::vector::vector()"
      |> with_non_disj
      |> observe_matcher ~rule:"std.vector.vector.2"
    ; -"std" &:: "vector" &:: "vector" <>$ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"std" &:: "vector")
      $+...$--> Vector.init_copy_constructor ~desc:"std::vector::vector()"
      |> with_non_disj
      |> observe_matcher ~rule:"std.vector.vector.3"
    ; -"std" &:: "vector" &:: "assign" $ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"std" &:: "initializer_list")
      $--> Vector.assign_initializer_list |> with_non_disj
    ; -"std" &:: "vector" &:: "assign" $ capt_arg_payload $+ capt_arg $+ any_arg
      $--> Vector.assign_count |> with_non_disj
    ; -"std" &:: "vector" &:: "assign" $ capt_arg_payload
      $+...$--> Vector.invalidate_references_unknown_size Assign
      |> with_non_disj
    ; -"std" &:: "vector" &:: "at" <>$ capt_arg_payload $+ capt_arg_payload
      $--> Vector.at ~desc:"std::vector::at()"
      |> with_non_disj
    ; -"std" &:: "vector" &:: "back" <>$ capt_arg_payload
      $--> Vector.back ~desc:"std::vector::back()"
      |> with_non_disj
      |> observe_matcher ~rule:"std.vector.back.1"
    ; -"std" &:: "vector" &:: "begin" <>$ capt_arg_payload $+ capt_arg_payload
      $--> Vector.vector_begin ~desc:"std::vector::begin()"
      |> with_non_disj
      |> observe_matcher ~rule:"std.vector.begin.1"
    ; -"std" &:: "vector" &:: "cbegin" <>$ capt_arg_payload $+ capt_arg_payload
      $--> Vector.vector_begin ~desc:"std::vector::cbegin()"
      |> with_non_disj
    ; -"std" &:: "vector" &:: "end" <>$ capt_arg_payload $+ capt_arg_payload
      $--> Vector.vector_end ~desc:"std::vector::end()"
      |> with_non_disj
      |> observe_matcher ~rule:"std.vector.end.1"
    ; -"std" &:: "vector" &:: "cend" <>$ capt_arg_payload $+ capt_arg_payload
      $--> Vector.vector_end ~desc:"std::vector::cend()"
      |> with_non_disj
    ; -"std" &:: "vector" &:: "rbegin" <>$ capt_arg_payload $+ capt_arg
      $--> reverse_begin_or_end Vector.vector_end ~desc:"std::vector::rbegin()"
      |> with_non_disj
    ; -"std" &:: "vector" &:: "crbegin" <>$ capt_arg_payload $+ capt_arg
      $--> reverse_begin_or_end Vector.vector_end ~desc:"std::vector::crbegin()"
      |> with_non_disj
    ; -"std" &:: "vector" &:: "rend" <>$ capt_arg_payload $+ capt_arg
      $--> reverse_begin_or_end Vector.vector_begin ~desc:"std::vector::rend()"
      |> with_non_disj
    ; -"std" &:: "vector" &:: "crend" <>$ capt_arg_payload $+ capt_arg
      $--> reverse_begin_or_end Vector.vector_begin ~desc:"std::vector::crend()"
      |> with_non_disj
    ; -"std" &:: "vector" &:: "clear" <>$ capt_arg_payload $--> Vector.clear
      |> observe_matcher ~rule:"std.vector.clear.1"
    ; -"std" &:: "vector" &:: "~vector" <>$ capt_arg_payload $+...$--> Vector.destructor
      |> observe_matcher ~rule:"std.vector.destructor.1"
    ; -"std" &:: "vector" &:: "data" <>$ capt_arg_payload
      $--> Vector.data ~desc:"std::vector::data()"
      |> with_non_disj
      |> observe_matcher ~rule:"std.vector.data.1"
    ; (* [emplace(pos, value)], the one-value form: the element is the value *)
      -"std" &:: "vector" &:: "emplace" $ capt_arg_payload $+ any_arg $+ capt_arg
      $+ capt_arg_payload
      $--> (fun vector value iter ->
      Vector.tie_inserted_value vector value
        (Vector.return_insert_iterator vector iter
           (Vector.invalidate_references_one_more Emplace vector) ) )
      |> with_non_disj
    ; -"std" &:: "vector" &:: "emplace" $ capt_arg_payload
      $+...$--> Vector.invalidate_references_one_more Emplace
      |> with_non_disj
    ; -"std" &:: "vector" &:: "emplace_back" $ capt_arg_payload
      $++$--> Vector.emplace_back ~desc:"std::vector::emplace_back()"
    ; (* the returned iterator is passed as the last argument *)
      -"std" &:: "vector" &:: "erase" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload
      $--> Vector.erase ~range:false |> with_non_disj
      |> observe_matcher ~rule:"std.vector.erase.1"
    ; -"std" &:: "vector" &:: "erase" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
      $+ capt_arg_payload $--> Vector.erase ~range:true |> with_non_disj
      |> observe_matcher ~rule:"std.vector.erase.2"
    ; -"std" &:: "vector" &:: "front" <>$ capt_arg_payload
      $--> Vector.front ~desc:"std::vector::front()"
      |> with_non_disj
      |> observe_matcher ~rule:"std.vector.front.1"
    ; -"std" &:: "vector" &:: "insert" $ capt_arg_payload $+ any_arg
      $+ capt_arg_payload_of_typ (-"std" &:: "initializer_list")
      $+ capt_arg_payload
      $--> (fun vector list iter ->
      Vector.return_insert_iterator vector iter (Vector.insert_initializer_list vector list) )
      |> with_non_disj
    ; -"std" &:: "vector" &:: "insert" $ capt_arg_payload $+ any_arg $+ capt_arg $+ capt_arg
      $+ capt_arg_payload
      $--> (fun vector count value iter ->
      Vector.tie_inserted_value vector value
        (Vector.return_insert_iterator vector iter (Vector.insert_count vector count)) )
      |> with_non_disj
    ; (* [insert(pos, value)], the returned iterator is passed as the last argument *)
      -"std" &:: "vector" &:: "insert" $ capt_arg_payload $+ capt_arg_payload $+ capt_arg
      $+ capt_arg_payload
      $--> (fun vector first value iter ->
      Vector.tie_inserted_value vector value (Vector.insert_one vector first iter) )
      |> with_non_disj
    ; -"std" &:: "vector" &:: "insert" $ capt_arg_payload
      $+...$--> Vector.invalidate_references_unknown_size Insert
      |> with_non_disj
    ; -"std" &:: "vector" &:: "operator=" <>$ capt_arg_payload $+ capt_arg $+...$--> Vector.assign
      |> observe_matcher ~rule:"std.vector.assign.1"
    ; -"std" &:: "vector" &:: "operator[]" <>$ capt_arg_payload $+ capt_arg_payload
      $--> Vector.at ~desc:"std::vector::at()"
      |> with_non_disj
      |> observe_matcher ~rule:"std.vector.subscript.1"
    ; -"std" &:: "vector" &:: "shrink_to_fit" <>$ capt_arg_payload
      $--> Vector.invalidate_references ShrinkToFit
      |> with_non_disj
      |> observe_matcher ~rule:"std.vector.shrink_to_fit.1"
    ; -"std" &:: "vector" &:: "push_back" <>$ capt_arg_payload $+ capt_arg
      $--> Vector.push_back_cpp ~vector_f:PushBack ~desc:"std::vector::push_back()"
      |> observe_matcher ~rule:"std.vector.push_back.1"
    ; -"std" &:: "vector" &:: "pop_back" <>$ capt_arg_payload
      $+...$--> Vector.pop_back ~desc:"std::vector::pop_back()"
      |> observe_matcher ~rule:"std.vector.pop_back.1"
    ; -"std" &:: "vector" &:: "empty" <>$ capt_arg_payload
      $--> GenericArrayBackedCollection.empty ~desc:"std::vector::is_empty()"
      |> with_non_disj
    ; -"std" &:: "vector" &:: "reserve" <>$ capt_arg_payload $+ capt_arg $+...$--> Vector.reserve
      |> observe_matcher ~rule:"std.vector.reserve.1"
    ; -"std" &:: "vector" &:: "resize" <>$ capt_arg_payload $+ capt_arg $+...$--> Vector.resize
      |> with_non_disj
      |> observe_matcher ~rule:"std.vector.resize.1"
    ; -"std" &:: "vector" &:: "size" $ capt_arg_payload
      $--> GenericArrayBackedCollection.size ~desc:"std::vector::size()"
      |> with_non_disj
      |> observe_matcher ~rule:"std.vector.size.1"
      (* [folly::fbvector] is a drop-in replacement for [std::vector] with the same member
         interface, but it was not modelled, so its own storage pointer was analysed instead: a
         default-constructed one holds a literal null that survives any operation whose body
         cannot be related to its arguments, and a later [begin()] hands that null back. The
         [std::vector] models are reused as they are. The entries are spelled out rather than
         shared with the [std::vector] block above because the two differ where it matters:
         [folly::fbvector] defines [iterator = T*], so [begin], [end], [insert], [erase] and
         [emplace] return the iterator in the return value, while [std::vector]'s class-typed
         iterator arrives through a trailing out-parameter. *)
    ; -"folly" &:: "fbvector" &:: "fbvector" $ capt_arg_payload
      $--> Vector.default_constructor ~desc:"folly::fbvector::fbvector()"
      |> with_non_disj
      |> observe_matcher ~rule:"folly.fbvector.fbvector.1"
    ; -"folly" &:: "fbvector" &:: "fbvector" <>$ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"std" &:: "initializer_list")
      $+...$--> Vector.init_list_constructor ~desc:"folly::fbvector::fbvector()"
      |> with_non_disj
      |> observe_matcher ~rule:"folly.fbvector.fbvector.2"
    ; -"folly" &:: "fbvector" &:: "fbvector" <>$ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"folly" &:: "fbvector")
      $+...$--> Vector.init_copy_constructor ~desc:"folly::fbvector::fbvector()"
      |> with_non_disj
      |> observe_matcher ~rule:"folly.fbvector.fbvector.3"
    ; -"folly" &:: "fbvector" &:: "assign" $ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"std" &:: "initializer_list")
      $--> Vector.assign_initializer_list |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "assign" $ capt_arg_payload $+ capt_arg $+ any_arg
      $--> Vector.assign_count |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "assign" $ capt_arg_payload
      $+...$--> Vector.invalidate_references_unknown_size Assign
      |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "at" <>$ capt_arg_payload $+ capt_arg_payload
      $--> Vector.at ~desc:"folly::fbvector::at()"
      |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "back" <>$ capt_arg_payload
      $--> Vector.back ~desc:"folly::fbvector::back()"
      |> with_non_disj
      |> observe_matcher ~rule:"folly.fbvector.back.1"
    ; -"folly" &:: "fbvector" &:: "front" <>$ capt_arg_payload
      $--> Vector.front ~desc:"folly::fbvector::front()"
      |> with_non_disj
      |> observe_matcher ~rule:"folly.fbvector.front.1"
    ; -"folly" &:: "fbvector" &:: "data" <>$ capt_arg_payload
      $--> Vector.data ~desc:"folly::fbvector::data()"
      |> with_non_disj
      |> observe_matcher ~rule:"folly.fbvector.data.1"
    ; -"folly" &:: "fbvector" &:: "rbegin" <>$ capt_arg_payload $+ capt_arg
      $--> reverse_begin_or_end Vector.vector_end ~desc:"folly::fbvector::rbegin()"
      |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "crbegin" <>$ capt_arg_payload $+ capt_arg
      $--> reverse_begin_or_end Vector.vector_end ~desc:"folly::fbvector::crbegin()"
      |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "rend" <>$ capt_arg_payload $+ capt_arg
      $--> reverse_begin_or_end Vector.vector_begin ~desc:"folly::fbvector::rend()"
      |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "crend" <>$ capt_arg_payload $+ capt_arg
      $--> reverse_begin_or_end Vector.vector_begin ~desc:"folly::fbvector::crend()"
      |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "clear" <>$ capt_arg_payload $--> Vector.clear
      |> observe_matcher ~rule:"folly.fbvector.clear.1"
    ; -"folly" &:: "fbvector" &:: "~fbvector" <>$ capt_arg_payload $+...$--> Vector.destructor
      |> observe_matcher ~rule:"folly.fbvector.destructor.1"
    ; -"folly" &:: "fbvector" &:: "emplace_back" $ capt_arg_payload
      $++$--> Vector.emplace_back ~desc:"folly::fbvector::emplace_back()"
    ; -"folly" &:: "fbvector" &:: "operator=" <>$ capt_arg_payload $+ capt_arg
      $+...$--> Vector.assign
      |> observe_matcher ~rule:"folly.fbvector.assign.1"
    ; -"folly" &:: "fbvector" &:: "operator[]" <>$ capt_arg_payload $+ capt_arg_payload
      $--> Vector.at ~desc:"folly::fbvector::at()"
      |> with_non_disj
      |> observe_matcher ~rule:"folly.fbvector.subscript.1"
    ; -"folly" &:: "fbvector" &:: "shrink_to_fit" <>$ capt_arg_payload
      $--> Vector.invalidate_references ShrinkToFit
      |> with_non_disj
      |> observe_matcher ~rule:"folly.fbvector.shrink_to_fit.1"
    ; -"folly" &:: "fbvector" &:: "push_back" <>$ capt_arg_payload $+ capt_arg
      $--> Vector.push_back_cpp ~vector_f:PushBack ~desc:"folly::fbvector::push_back()"
      |> observe_matcher ~rule:"folly.fbvector.push_back.1"
    ; -"folly" &:: "fbvector" &:: "pop_back" <>$ capt_arg_payload
      $+...$--> Vector.pop_back ~desc:"folly::fbvector::pop_back()"
      |> observe_matcher ~rule:"folly.fbvector.pop_back.1"
    ; -"folly" &:: "fbvector" &:: "empty" <>$ capt_arg_payload
      $--> GenericArrayBackedCollection.empty ~desc:"folly::fbvector::is_empty()"
      |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "resize" <>$ capt_arg_payload $+ capt_arg $+...$--> Vector.resize
      |> with_non_disj
      |> observe_matcher ~rule:"folly.fbvector.resize.1"
    ; -"folly" &:: "fbvector" &:: "size" $ capt_arg_payload
      $--> GenericArrayBackedCollection.size ~desc:"folly::fbvector::size()"
      |> with_non_disj
      |> observe_matcher ~rule:"folly.fbvector.size.1"
      (* [begin] and [end] hand back the storage pointer itself, so they are the [data] model
         and a past-the-end variant of it rather than the iterator-filling ones. *)
    ; -"folly" &:: "fbvector" &:: "begin" <>$ capt_arg_payload
      $--> Vector.data ~desc:"folly::fbvector::begin()"
      |> with_non_disj
      |> observe_matcher ~rule:"folly.fbvector.begin.1"
    ; -"folly" &:: "fbvector" &:: "cbegin" <>$ capt_arg_payload
      $--> Vector.data ~desc:"folly::fbvector::cbegin()"
      |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "end" <>$ capt_arg_payload
      $--> Vector.end_pointer ~desc:"folly::fbvector::end()"
      |> with_non_disj
      |> observe_matcher ~rule:"folly.fbvector.end.1"
    ; -"folly" &:: "fbvector" &:: "cend" <>$ capt_arg_payload
      $--> Vector.end_pointer ~desc:"folly::fbvector::cend()"
      |> with_non_disj
      (* [insert] and [emplace] return raw pointers into the post-operation storage. *)
    ; -"folly" &:: "fbvector" &:: "emplace" $ capt_arg_payload $+ any_arg $+ capt_arg
      $--> (fun vector value ->
      Vector.tie_inserted_value vector value
        (Vector.return_insert_pointer vector (Vector.invalidate_references_one_more Emplace vector)) )
      |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "emplace" $ capt_arg_payload
      $+...$--> (fun vector ->
      Vector.return_insert_pointer vector (Vector.invalidate_references_one_more Emplace vector) )
      |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "insert" $ capt_arg_payload $+ any_arg
      $+ capt_arg_payload_of_typ (-"std" &:: "initializer_list")
      $--> (fun vector list ->
      Vector.return_insert_pointer vector (Vector.insert_initializer_list vector list) )
      |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "insert" $ capt_arg_payload $+ any_arg $+ capt_arg $+ capt_arg
      $--> (fun vector count value ->
      Vector.tie_inserted_value vector value
        (Vector.return_insert_pointer vector (Vector.insert_count vector count)) )
      |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "insert" $ capt_arg_payload $+ any_arg $+ capt_arg
      $--> (fun vector value ->
      Vector.tie_inserted_value vector value
        (Vector.return_insert_pointer vector (Vector.invalidate_references_one_more Insert vector)) )
      |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "insert" $ capt_arg_payload
      $+...$--> (fun vector ->
      Vector.return_insert_pointer vector (Vector.invalidate_references_unknown_size Insert vector) )
      |> with_non_disj
    ; -"folly" &:: "fbvector" &:: "erase" $ capt_arg_payload
      $+...$--> Vector.invalidate_references_unknown_size Erase
      |> with_non_disj
      |> observe_matcher ~rule:"folly.fbvector.erase.1"
      (* [std::span]: the constructors are function templates, so they are matched with any
         template arguments, and the order of the two-argument ones matters. *)
    ; -"std" &:: "span" &:: "span" $ capt_arg_payload
      $+ capt_arg_payload_of_typ_exists [-"std" &:: "span"; -"std" &:: "vector"]
      $--> Span.constructor_from_collection ~desc:"std::span::span()"
    ; -"std" &:: "span" &:: "span" $ capt_arg_payload $+ capt_arg_payload $+ capt_arg
      $--> Span.constructor_from_iterator ~desc:"std::span::span()"
    ; -"std" &:: "span" &:: "span" $ capt_arg_payload $+ capt_arg
      $--> Span.constructor_from_array ~desc:"std::span::span()"
    ; -"std" &:: "span" &:: "span" $ capt_arg_payload
      $--> Span.default_constructor ~desc:"std::span::span()"
    ; -"std" &:: "span" &:: "operator=" <>$ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"std" &:: "span")
      $--> Span.assign ~desc:"std::span::operator=()"
    ; (* a span does not own what it views *)
      -"std" &:: "span" &:: "~span" <>$ any_arg $--> Basic.skip |> with_non_disj
    ; -"std" &:: "span" &:: "data" <>$ capt_arg_payload $--> Span.data ~desc:"std::span::data()"
    ; -"std" &:: "span" &:: "size" <>$ capt_arg_payload
      $--> GenericArrayBackedCollection.size ~desc:"std::span::size()"
      |> with_non_disj
    ; -"std" &:: "span" &:: "empty" <>$ capt_arg_payload
      $--> GenericArrayBackedCollection.empty ~desc:"std::span::empty()"
      |> with_non_disj
    ; -"std" &:: "span" &:: "operator[]" <>$ capt_arg_payload $+ capt_arg_payload
      $--> Vector.at ~desc:"std::span::operator[]()"
      |> with_non_disj
    ; -"std" &:: "span" &:: "front" <>$ capt_arg_payload
      $--> Vector.front ~desc:"std::span::front()"
      |> with_non_disj
    ; -"std" &:: "span" &:: "back" <>$ capt_arg_payload
      $--> Vector.back ~desc:"std::span::back()"
      |> with_non_disj
    ; -"std" &:: "span" &:: "begin" <>$ capt_arg_payload $+ capt_arg_payload
      $--> Span.begin_ ~desc:"std::span::begin()"
      |> with_non_disj
    ; -"std" &:: "span" &:: "end" <>$ capt_arg_payload $+ capt_arg_payload
      $--> Span.end_ ~desc:"std::span::end()"
      |> with_non_disj
    ; -"std" &:: "span" &:: "first" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload
      $--> Span.first ~desc:"std::span::first()"
    ; -"std" &:: "span" &:: "last" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload
      $--> Span.last ~desc:"std::span::last()"
    ; -"std" &:: "span" &:: "subspan" <>$ capt_arg_payload $+ capt_arg_payload $+ capt_arg_payload
      $+ capt_arg_payload
      $--> Span.subspan ~desc:"std::span::subspan()"
    ; -"std"
      &::+ PointerIterator.is_function_on_pointers ["distance"]
      $ capt_arg_payload $+ capt_arg_payload
      $--> PointerIterator.distance ~desc:"std::distance"
    ; -"std" &:: "distance"
      $ capt_arg_payload_of_typ_exists
          [-"std" &:: "__wrap_iter"; -"__gnu_cxx" &:: "__normal_iterator"]
      $+ capt_arg_payload
      $--> GenericArrayBackedCollection.Iterator.distance ~desc:"std::distance"
      |> with_non_disj
    ; -"std"
      &::+ PointerIterator.is_function_on_pointers ["next"]
      $ capt_arg_payload $+? capt_arg_payload
      $--> PointerIterator.offset ~desc:"std::next" PlusPI
    ; -"std"
      &::+ PointerIterator.is_function_on_pointers ["prev"]
      $ capt_arg_payload $+? capt_arg_payload
      $--> PointerIterator.offset ~desc:"std::prev" MinusPI
    ; -"std"
      &::+ PointerIterator.is_function_on_pointers ["advance"]
      $ capt_arg_payload $+ capt_arg_payload
      $--> PointerIterator.advance ~desc:"std::advance"
    ; +BuiltinDecl.(match_builtin __infer_initializer_list)
      <>$ capt_arg $+...$--> InitializerList.make
    ; -"std" &:: "initializer_list" &:: "initializer_list" <>$ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"std" &:: "initializer_list")
      $--> InitializerList.copy_constructor ~desc:"std::initializer_list::initializer_list(copy)"
      |> with_non_disj
    ; -"std" &:: "initializer_list" &:: "operator=" <>$ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"std" &:: "initializer_list")
      $--> InitializerList.copy_constructor ~desc:"std::initializer_list::operator=()"
      |> with_non_disj
    ; -"std" &:: "initializer_list" &:: "initializer_list" <>$ capt_arg_payload
      $--> InitializerList.default_constructor ~desc:"std::initializer_list::initializer_list()"
      (* std::error_code: only the integer value is modelled, see the module comment *)
    ; -"std" &:: "error_code" &:: "error_code" <>$ capt_arg_payload
      $--> ErrorCode.default_constructor ~desc:"std::error_code::error_code()"
    ; -"std" &:: "error_code" &:: "error_code" <>$ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"std" &:: "error_code")
      $--> ErrorCode.copy ~desc:"std::error_code::error_code(copy)"
    ; -"std" &:: "error_code" &:: "error_code" <>$ capt_arg_payload $+ capt_arg_payload $+ any_arg
      $--> ErrorCode.constructor_of_value ~desc:"std::error_code::error_code(value, category)"
    ; -"std" &:: "error_code" &:: "operator=" <>$ capt_arg_payload
      $+ capt_arg_payload_of_typ (-"std" &:: "error_code")
      $--> ErrorCode.copy ~desc:"std::error_code::operator=()"
    ; -"std" &:: "error_code" &:: "operator_bool" <>$ capt_arg_payload
      $--> ErrorCode.operator_bool ~desc:"std::error_code::operator bool()"
      |> with_non_disj
    ; -"std" &:: "error_code" &:: "value" <>$ capt_arg_payload
      $--> ErrorCode.value ~desc:"std::error_code::value()"
    ; -"std" &:: "error_code" &:: "clear" <>$ capt_arg_payload
      $--> ErrorCode.clear ~desc:"std::error_code::clear()"
    ; -"std" &:: "make_error_code" $ capt_arg_payload $+ capt_arg_payload
      $--> ErrorCode.make ~desc:"std::make_error_code()"
    ; -"std" &:: "initializer_list" &:: "size" <>$ capt_arg_payload
      $--> InitializerList.size ~desc:"std::initializer_list::size()"
    ; -"std" &:: "initializer_list" &:: "begin" <>$ capt_arg_payload
      $--> InitializerList.begin_ ~desc:"std::initializer_list::begin()"
    ; -"std" &:: "initializer_list" &:: "end" <>$ capt_arg_payload
      $--> InitializerList.end_ ~desc:"std::initializer_list::end()"
      (* the free overloads in <initializer_list> take the list by value, and the copy does not
         keep the relation between its begin and its end, so a non-empty literal compares equal
         to its own end without these *)
    ; -"std" &:: "begin"
      $ capt_arg_payload_of_typ (-"std" &:: "initializer_list")
      $--> InitializerList.begin_ ~desc:"std::begin(std::initializer_list)"
    ; -"std" &:: "end"
      $ capt_arg_payload_of_typ (-"std" &:: "initializer_list")
      $--> InitializerList.end_ ~desc:"std::end(std::initializer_list)"
    ; -"std" &:: "distance" $ capt_arg $+ capt_arg
      $--> ForwardIterator.distance ~desc:"std::distance"
      |> with_non_disj
    ; -"std" &:: "integral_constant" < any_typ &+ capt_int
      >::+ (fun _ name -> String.is_prefix ~prefix:"operator_" name)
      <>--> Basic.return_int ~desc:"std::integral_constant"
      |> with_non_disj
    ; (* boost::program_options adopts the value_semantic* it is given, into a
         shared_ptr<const value_semantic>. The argument is captured BY TYPE, which both picks
         the right position and keeps the (const char* name, const char* description) overload
         of operator() -- whose second argument is a string, not a value -- out of the model.
         The types listed are the CONCRETE ones the caller is holding: value<T>() returns a
         typed_value<T>*, and the frontend records the actual with that type rather than with
         the pointer-to-const base the parameter is declared as. *)
      -"boost" &:: "program_options" &:: "options_description_easy_init" &:: "operator()" $ any_arg
      $+ any_arg
      $+ capt_arg_payload_of_typ_exists
           [ -"boost" &:: "program_options" &:: "typed_value"
           ; -"boost" &:: "program_options" &:: "untyped_value"
           ; -"boost" &:: "program_options" &:: "value_semantic" ]
      $+...$--> ProgramOptions.adopt_value_semantic
    ; (* the same adoption one layer down, for code that builds an option_description itself
         instead of going through the add_options() chain *)
      -"boost" &:: "program_options" &:: "option_description" &:: "option_description" $ any_arg
      $+ any_arg
      $+ capt_arg_payload_of_typ_exists
           [ -"boost" &:: "program_options" &:: "typed_value"
           ; -"boost" &:: "program_options" &:: "untyped_value"
           ; -"boost" &:: "program_options" &:: "value_semantic" ]
      $+...$--> ProgramOptions.adopt_value_semantic
    ; (* consider that all fbstrings are small strings to avoid false positives due to manual
         ref-counting *)
      -"folly" &:: "fbstring_core" &:: "category"
      &--> Basic.return_int Int64.zero ~desc:"folly::fbstring_core::category"
      |> with_non_disj
    ; -"folly" &:: "DelayedDestruction" &:: "destroy"
      &++> Basic.unknown_call "folly::DelayedDestruction::destroy is modelled as skip"
      |> with_non_disj
    ; -"folly" &:: "SocketAddress" &:: "~SocketAddress"
      &++> Basic.unknown_call "folly::SocketAddress's destructor is modelled as skip"
      |> with_non_disj
    ; -"folly" &:: "detail" &:: "SingletonHolder" &:: "get"
      &++> Basic.unknown_call "folly::detail::SingletonHolder::get"
      |> with_non_disj
    ; -"folly" &:: "detail" &:: "SingletonHolder" &:: "get_weak"
      &++> Basic.unknown_call "folly::detail::SingletonHolder::get_weak"
      |> with_non_disj
    ; -"folly" &:: "detail" &:: "SingletonHolder" &:: "try_get"
      &++> Basic.unknown_call "folly::detail::SingletonHolder::try_get"
      |> with_non_disj
    ; -"folly" &:: "detail" &:: "SingletonHolder" &:: "try_get_fast"
      &++> Basic.unknown_call "folly::detail::SingletonHolder::try_get_fast"
      |> with_non_disj
    ; -"folly" &:: "Try" &:: "emplace"
      &++> Basic.unknown_call "folly::Try::emplace"
      |> with_non_disj
    ; -"folly" &:: "detail" &:: "TryBase" &:: "TryBase"
      &++> Basic.unknown_call "folly::detail::TryBase::TryBase"
      |> with_non_disj
    ; -"folly" &:: "Expected" &:: "hasValue"
      &--> Basic.nondet ~desc:"folly::Expected::hasValue()"
      |> with_non_disj
    ; -"folly" &:: "Expected" &:: "hasError"
      &--> Basic.nondet ~desc:"folly::Expected::hasError()"
      |> with_non_disj
    ; -"folly" &:: "Expected" &:: "value"
      &++> Basic.unknown_call "folly::Expected::value"
      |> with_non_disj
    ; -"folly" &:: "Expected" &:: "operator*"
      &++> Basic.unknown_call "folly::Expected::operator*"
      |> with_non_disj
    ; -"folly" &:: "Expected" &:: "operator_bool"
      &--> Basic.nondet ~desc:"folly::Expected::operator_bool()"
      |> with_non_disj
    ; -"folly" &:: "Expected" &:: "Expected"
      &++> Basic.unknown_call "folly::Expected::Expected"
      |> with_non_disj
    ; -"folly" &:: "Expected" &:: "~Expected" &--> Basic.skip |> with_non_disj
    ; -"folly" &:: "expected_detail" &:: "ExpectedUnion" &:: "ExpectedUnion"
      &++> Basic.unknown_call "folly::expected_detail::ExpectedUnion"
      |> with_non_disj
    ; -"folly" &:: "expected_detail" &:: "ExpectedStorage" &:: "ExpectedStorage"
      &++> Basic.unknown_call "folly::expected_detail::ExpectedStorage"
      |> with_non_disj
    ; +match_nullable_fn &::.*++> nullable_model ]


let matchers =
  matchers
  @ List.map simple_matchers
      ~f:(ProcnameDispatcher.Call.contramap_arg_payload ~f:ValueOrigin.addr_hist)
