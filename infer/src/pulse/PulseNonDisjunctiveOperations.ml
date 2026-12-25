(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging
module IRAttributes = Attributes
open PulseBasicInterface
open PulseDomainInterface
module CheapCopyTypes = PulseCheapCopyTypes

type origin =
  | Copy  (** the copied value *)
  | Source  (** the original source value that has been copied *)
  | Parameter  (** the parameter value that is checked for modifications *)
[@@deriving show {with_path= false}]

let is_param = function Parameter -> true | Source | Copy -> false

let get_modeled_as_returning_copy_opt proc_name =
  let s = Procname.to_string proc_name in
  if String.is_prefix s ~prefix:"folly::get_default" then Some Attribute.CopyOrigin.CopyInGetDefault
  else
    Option.value_map ~default:None Config.pulse_model_returns_copy_pattern ~f:(fun r ->
        if Str.string_match r s 0 then Some Attribute.CopyOrigin.CopyCtor else None )


let to_arg_payloads actuals =
  List.map actuals ~f:(fun (exp, typ) -> {FuncArg.exp; typ; arg_payload= ()})


let is_thrift_field_copy_assignment =
  let dispatch : (unit, unit, unit) ProcnameDispatcher.Call.dispatcher =
    let open ProcnameDispatcher.Call in
    (* HACK: There are `operator=` definitions and the non-templated one is for move
       assignment. Thus, here we check if the funtion is templated.
       https://github.com/facebook/fbthrift/blob/bf6f866e2f4ce7adb35b99c6c126720cd9e2b095/thrift/lib/cpp2/FieldRef.h#L293-L310 *)
    make_dispatcher
      [ -"apache" &:: "thrift"
        &::+ (fun _ s -> Typ.is_thrift_field_ref_str s)
        &:: "operator=" < any_typ >$ any_arg $+ any_arg $--> () ]
  in
  fun pname actuals ->
    let arg_payloads = to_arg_payloads actuals in
    Option.is_some (dispatch () pname arg_payloads)


let copies_rather_than_transfers (attrs : ProcAttributes.t) =
  (* Keep compiler-generated assignments as copies. For user-declared assignments, a non-const
     reference can transfer ownership. The declaration and signature avoid body dependence. *)
  attrs.is_cpp_implicit
  ||
  match attrs.formals with
  | _this :: (_, source_typ, _) :: _ ->
      (* A record-valued return can append a synthetic output formal after the source. *)
      (* By-value records are lowered to synthetic references. Inspect the source qualifier,
         rather than the ABI reference kind, to retain copy-and-swap assignments. *)
      (not (Typ.is_reference_on_source source_typ.Typ.quals))
      || Typ.is_const_reference_on_source source_typ
  | _ ->
      true


let get_copy_origin pname actuals =
  let open IOption.Let_syntax in
  let* attrs = IRAttributes.load pname in
  if attrs.ProcAttributes.is_cpp_copy_ctor then Some Attribute.CopyOrigin.CopyCtor
  else if attrs.ProcAttributes.is_cpp_copy_assignment && copies_rather_than_transfers attrs then
    Some (Attribute.CopyOrigin.CopyAssignment Normal)
  else if is_thrift_field_copy_assignment pname actuals then
    Some (Attribute.CopyOrigin.CopyAssignment Thrift)
  else None


let is_optional_copy_constructor_with_arg_payloads =
  let dispatch : (unit, unit, unit) ProcnameDispatcher.Call.dispatcher =
    let open ProcnameDispatcher.Call in
    make_dispatcher
      [ -"boost" &:: "optional" &:: "optional" $ any_arg
        $+ any_arg_of_typ (-"boost" &:: "optional")
        $--> ()
      ; -"folly" &:: "Optional" &:: "Optional" $ any_arg
        $+ any_arg_of_typ (-"folly" &:: "Optional")
        $--> ()
      ; -"std" &:: "optional" &:: "optional" $ any_arg
        $+ any_arg_of_typ (-"std" &:: "optional")
        $--> () ]
  in
  fun pname arg_payloads ->
    dispatch () pname arg_payloads |> Option.value_map ~default:false ~f:(fun () -> true)


let is_optional_copy_constructor pname actuals =
  is_optional_copy_constructor_with_arg_payloads pname (to_arg_payloads actuals)


let get_element_copy_by_optional =
  let dispatch : (unit, bool, unit) ProcnameDispatcher.Call.dispatcher =
    let open ProcnameDispatcher.Call in
    make_dispatcher
      [ -"boost" &:: "optional" &:: "optional" $ any_arg
        $+ any_arg_of_typ (-"boost" &:: "none_t")
        $--> false
      ; -"boost" &:: "optional" &:: "optional" $ any_arg $+ any_arg $--> true
      ; -"folly" &:: "Optional" &:: "Optional" $ any_arg
        $+ any_arg_of_typ (-"folly" &:: "None")
        $--> false
      ; -"folly" &:: "Optional" &:: "Optional" $ any_arg $+ any_arg $--> true
      ; -"std" &:: "optional" &:: "optional" $ any_arg
        $+ any_arg_of_typ (-"std" &:: "nullopt_t")
        $--> false
      ; -"std" &:: "optional" &:: "optional" $ any_arg $+ any_arg $--> true ]
  in
  let has_rvalue_ref_formal pname =
    match IRAttributes.load pname with
    | Some {formals= [_; (_, t, _)]} ->
        Typ.is_rvalue_reference t
    | _ ->
        false
  in
  fun pname actuals ->
    let arg_payloads = to_arg_payloads actuals in
    if
      is_optional_copy_constructor_with_arg_payloads pname arg_payloads
      || has_rvalue_ref_formal pname
    then None
    else
      dispatch () pname arg_payloads
      |> Option.bind ~f:(fun matched -> Option.some_if matched Attribute.CopyOrigin.CopyToOptional)


let try_eval path location e astate =
  match PulseOperations.eval path NoAccess location e astate with
  | Sat (Ok (astate, (v, _))) ->
      Some (astate, v)
  | Sat (Recoverable _ | FatalError _) ->
      None
  | Unsat unsat_info ->
      SatUnsat.log_unsat unsat_info ;
      None


let get_copied_and_source ({PathContext.timestamp} as path) rest_args node location from
    (astate : AbductiveDomain.t) =
  let heap = (astate.post :> BaseDomain.t).heap in
  let get_copy_spec source_typ source_opt =
    NonDisjDomain.Copied
      {heap; source_typ; source_opt; node; location; copied_location= None; from; timestamp}
  in
  let astate, source_addr_typ_opt =
    match rest_args with
    | (source_arg, source_typ) :: _ -> (
      match try_eval path location source_arg astate with
      | Some (astate, source_addr) ->
          let source_expr = Decompiler.find source_addr astate in
          (astate, Some (source_addr, source_expr, source_typ))
      | None ->
          (astate, None) )
    | _ ->
        (astate, None)
  in
  ( (fun source_opt -> get_copy_spec (Option.map ~f:trd3 source_addr_typ_opt) source_opt)
  , astate
  , source_addr_typ_opt )


let is_modeled_as_cheap_to_copy tenv actual_typ =
  match actual_typ with
  | {Typ.desc= Tptr ({desc= Tstruct actual_name}, _)} ->
      Option.exists Config.pulse_model_cheap_copy_type ~f:(fun cheap_modeled ->
          PatternMatch.supertype_exists tenv
            (fun type_name _struct -> Str.string_match cheap_modeled (Typ.Name.name type_name) 0)
            actual_name )
  | _ ->
      false


let is_known_cheap_copy tenv typ =
  match typ.Typ.desc with
  | Tptr ({desc= Tstruct typename}, _) ->
      CheapCopyTypes.is_known_cheap_copy tenv typename
  | _ ->
      false


(* NOTE: While we calculate width of class here for detecting small types to ignore, this function
   is NOT for precisely calculating the size in general. *)
let get_fixed_size integer_widths tenv name =
  (* The tenv and integer widths are fixed for this query. A local memo avoids repeated DAG
     traversal without retaining stale results across tenv updates or target-width changes. *)
  let memo = Typ.Name.Hash.create 32 in
  let rec visit visited name =
    if Typ.Name.Set.mem name visited then
      (* A cyclic layout has no known finite width; a partial size could look cheap to copy. *)
      None
    else
      match Typ.Name.Hash.find_opt memo name with
      | Some size ->
          size
      | None ->
          let visited = Typ.Name.Set.add name visited in
          let size =
            match Tenv.lookup tenv name with
            | Some {fields; dummy= false} ->
                let open IOption.Let_syntax in
                List.fold fields ~init:(Some 0)
                  ~f:(fun acc ({Struct.typ= {Typ.desc}} : Struct.field) ->
                    let* acc in
                    let+ size =
                      match desc with
                      | Tint ikind ->
                          Some (IntegerWidths.width_of_ikind integer_widths ikind)
                      | Tfloat fkind ->
                          Some (match fkind with FFloat -> 32 | FDouble -> 64 | FLongDouble -> 128)
                      | Tstruct name ->
                          visit visited name
                      | Tvoid | Tfun _ | Tptr _ | TVar _ | Tarray _ ->
                          None
                    in
                    acc + size )
            | Some {dummy= true} | None ->
                None
          in
          (* Cache only completed results, including unknown widths. Shared fields still add
             the cached width once per occurrence; a cycle never caches a partial sum. *)
          Typ.Name.Hash.replace memo name size ;
          size
  in
  visit Typ.Name.Set.empty name


let is_smaller_than_64_bits integer_type_widths tenv typ =
  match typ.Typ.desc with
  | Tptr ({desc= Tstruct name}, _) ->
      Option.exists (get_fixed_size integer_type_widths tenv name) ~f:(fun size -> size <= 64)
  | _ ->
      false


let is_cheap_to_copy_one integer_type_widths tenv typ =
  (Typ.is_pointer typ && Tenv.is_trivially_copyable tenv (Typ.strip_ptr typ))
  || is_modeled_as_cheap_to_copy tenv typ
  || is_known_cheap_copy tenv typ
  || is_smaller_than_64_bits integer_type_widths tenv typ


let is_cheap_to_copy integer_type_widths tenv ~source ~target =
  ( if Typ.is_thrift_field_ref target then
      (* On thrift field copy, it is good enough to check on source only. *)
      false
    else is_cheap_to_copy_one integer_type_widths tenv target )
  || is_cheap_to_copy_one integer_type_widths tenv source


let has_copy_in str = String.is_substring (String.lowercase str) ~substring:"copy"

let has_copy_in_name pname = has_copy_in (Procname.get_method pname)

let get_return_param pdesc =
  let attrs = Procdesc.get_attributes pdesc in
  if attrs.ProcAttributes.has_added_return_param then
    Some (Pvar.get_ret_param_pvar (Procdesc.get_proc_name pdesc))
  else None


let is_copy_into_local copied_var =
  Var.appears_in_source_code copied_var && not (Var.is_global copied_var)


let is_local_variable = function Exp.Lvar pvar -> Pvar.is_local pvar | _ -> false

let continue_bind exec_state ~f =
  match (exec_state : ExecutionDomain.t) with
  | ContinueProgram astate ->
      f astate
  | ExceptionRaised _ | Stopped _ ->
      None


let continue_map exec_state ~f = continue_bind exec_state ~f:(fun astate -> Some (f astate))

let continue_fold astates ~init ~f =
  List.fold astates ~init ~f:(fun acc exec_state ->
      continue_map exec_state ~f:(fun astate -> f acc astate) |> Option.value ~default:acc )


let continue_fold_map astates ~init ~f =
  List.fold_map astates ~init ~f:(fun acc exec_state ->
      continue_bind exec_state ~f:(fun astate -> f acc astate)
      |> Option.value_map ~default:(acc, exec_state) ~f:(fun (acc, astate) ->
          (acc, ExecutionDomain.continue astate) ) )


(* [astates_before] represents the state after we eval the args but before we apply the callee. This is needed so that we can distinguish if source points to an unowned address ( this, global or reference parameter) before the copy is executed. *)
let is_address_reachable_from_unowned source_addr ~astates_before proc_lvalue_ref_parameters : bool
    =
  List.exists astates_before ~f:(fun astate_before ->
      let reachable_addresses_from_source =
        let reachable =
          AbductiveDomain.reachable_addresses_from (Seq.return source_addr)
            ~edge_filter:(function Dereference -> false | _ -> true)
            astate_before `Post
        in
        (* the values of array indices are not part of the source object, and constant indices in
           particular are shared with all the arrays accessed at the same index; this assumes that
           index values are not also used as heap addresses *)
        AbstractValue.Set.fold
          (fun addr reachable ->
            Memory.fold_edges addr astate_before ~init:reachable ~f:(fun reachable (access, _) ->
                match (access : Access.t) with
                | ArrayAccess (_, index) ->
                    AbstractValue.Set.remove index reachable
                | FieldAccess _ | Dereference ->
                    reachable ) )
          reachable reachable
      in
      Stack.exists
        (fun var this_vo ->
          ( Var.is_this var || Var.is_global var
          || List.exists proc_lvalue_ref_parameters ~f:(fun (pvar, _) ->
              Var.equal (Var.of_pvar pvar) var ) )
          &&
          let reachable_addresses_from_unowned =
            AbductiveDomain.reachable_addresses_from
              (Seq.return (ValueOrigin.value this_vo))
              astate_before `Post
          in
          AbstractValue.Set.disjoint reachable_addresses_from_source
            reachable_addresses_from_unowned
          |> not )
        astate_before )


let is_copied_from_address_reachable_from_unowned ~is_captured_by_ref ~is_reached_through_pointer
    ~is_intermediate ~from source_addr_typ_opt proc_lvalue_ref_parameters ~astates_before =
  ( is_intermediate
  ||
  match (from : Attribute.CopyOrigin.t) with
  | CopyAssignment _ | CopyToOptional ->
      true
  | CopyCtor | CopyInGetDefault ->
      false )
  && Option.exists source_addr_typ_opt ~f:(fun (source_addr, source_expr, _) ->
      ( match source_expr with
        | DecompilerExpr.SourceExpr ((PVar pvar, rev_accesses), _) ->
            Pvar.is_this pvar || Pvar.is_global pvar || is_captured_by_ref pvar
            || is_reached_through_pointer pvar rev_accesses source_addr ~astates_before
        | DecompilerExpr.SourceExpr ((ReturnValue (Call pname), _), _)
          when Procname.is_std_move pname ->
            (* When [std::move] is used explicitly, we can say the source is owned. *)
            false
        | _ ->
            (* When the source is unclear, we conservatively conclude it is unowned. *)
            true )
      || is_address_reachable_from_unowned source_addr ~astates_before proc_lvalue_ref_parameters )


(* The attributes of a constructor are only captured when the translation unit uses it, so a
   one-parameter constructor without attributes may be a move constructor (the copy constructor
   being executed has attributes). *)
let has_move_constructor tenv typ =
  let may_be_move_constructor {Struct.name} =
    Procname.is_constructor name
    &&
    match IRAttributes.load name with
    | Some attrs ->
        attrs.ProcAttributes.is_cpp_move_ctor && not attrs.ProcAttributes.is_cpp_deleted
    | None ->
        Int.equal (List.length (Procname.get_parameters name)) 1
  in
  match (Typ.strip_ptr typ).desc with
  | Tstruct name -> (
    match Tenv.lookup tenv name with
    | None | Some {dummy= true} ->
        true
    | Some {methods} ->
        List.exists methods ~f:may_be_move_constructor )
  | _ ->
      true


let is_const_lvalue_reference (typ : Typ.t) =
  match typ.desc with Tptr ({quals}, Pk_lvalue_reference) -> Typ.is_const quals | _ -> false


let returns_const_reference (call : CallEvent.t) =
  match call with
  | Call pname | ModelName pname | SkippedKnownCall (pname, _) ->
      Option.exists (IRAttributes.load pname) ~f:(fun {ProcAttributes.ret_type} ->
          is_const_lvalue_reference ret_type )
  | Model _ | SkippedUnknownCall _ ->
      false


(* Whether [source_expr] denotes a [const] object: a variable declared [const] or a reference to
   [const], or the result of a call returning a reference to [const], or a field of one of them. *)
let is_const_source_expr proc_desc ((base, rev_accesses) : DecompilerExpr.source_expr) =
  let rec strip_fields (rev_accesses : DecompilerExpr.access list) =
    match rev_accesses with
    | FieldAccess _ :: rev_accesses ->
        strip_fields rev_accesses
    | _ ->
        rev_accesses
  in
  let declared_typ pvar =
    let name = Pvar.get_name pvar in
    List.find_map (Procdesc.get_locals proc_desc) ~f:(fun {ProcAttributes.name= local; typ} ->
        Option.some_if (Mangled.equal name local) typ )
    |> IOption.if_none_evalopt ~f:(fun () ->
        List.find_map (Procdesc.get_formals proc_desc) ~f:(fun (formal, typ, _) ->
            Option.some_if (Mangled.equal name formal) typ ) )
  in
  match (base, strip_fields rev_accesses) with
  | _, MethodCall call :: _ | ReturnValue call, [] ->
      returns_const_reference call
  | PVar pvar, [] ->
      Option.exists (declared_typ pvar) ~f:(fun (typ : Typ.t) -> Typ.is_const typ.quals)
  | PVar pvar, [Dereference] ->
      Option.exists (declared_typ pvar) ~f:is_const_lvalue_reference
  | _ ->
      false


(* Moving from a const by-value capture still copies. Unlike a local declaration, its implicit
   const qualification cannot be removed without changing the lambda's call operator. *)
let is_const_captured_source proc_desc source_typ (source_expr : DecompilerExpr.t) =
  Typ.is_pointer_to_const source_typ
  &&
  match source_expr with
  | SourceExpr ((PVar pvar, _), _) ->
      List.exists (Procdesc.get_captured proc_desc)
        ~f:(fun {CapturedVar.pvar= captured; capture_mode} ->
          Pvar.equal pvar captured && CapturedVar.equal_capture_mode capture_mode ByValue )
  | SourceExpr _ | Unknown _ ->
      false


(* When the arms of [?:] do not have the same type and value category, the result is a prvalue that
   one arm copy-constructs: binding a reference to it would still copy, only moving from the arm
   avoids the copy. *)
let is_unmovable_copy_into_conditional_result ~is_captured_by_ref ~is_reached_through_pointer tenv
    proc_desc node (from : Attribute.CopyOrigin.t) source_typ source_addr_typ_opt
    proc_lvalue_ref_parameters ~astates_before =
  match (from, Procdesc.Node.get_kind node) with
  | CopyCtor, Stmt_node ConditionalStmtBranch ->
      (not (has_move_constructor tenv source_typ))
      || Option.exists source_addr_typ_opt ~f:(fun (_, (source_expr : DecompilerExpr.t), _) ->
          match source_expr with
          | SourceExpr (source_expr, _) ->
              is_const_source_expr proc_desc source_expr
          | Unknown _ ->
              false )
      || is_copied_from_address_reachable_from_unowned ~is_captured_by_ref
           ~is_reached_through_pointer ~is_intermediate:true ~from source_addr_typ_opt
           proc_lvalue_ref_parameters ~astates_before
  | _ ->
      false


(* A copy into a field or an intermediate whose source is a part of a variable records where it was
   made on the source, which [NonDisjDomain.record_source_uses] reads. *)
let add_live_copy (copied_into : Attribute.CopiedInto.t) source_opt location source_addr astate =
  match copied_into with
  | (IntoField _ | IntoIntermediate _) when NonDisjDomain.is_part_of_variable source_opt ->
      AddressAttributes.add_live_copy source_addr {Attribute.CopySite.copied_into; location} astate
  | IntoField _ | IntoIntermediate _ | IntoVar _ ->
      astate


let add_copies_to_pvar_or_field ~is_captured_by_ref ~is_reached_through_pointer
    proc_lvalue_ref_parameters integer_type_widths tenv proc_desc node path location from args
    ~astates_before (astate_n, astate) =
  let open IOption.Let_syntax in
  match (args : (Exp.t * Typ.t) list) with
  | ((Lvar copy_pvar | Lindex (Lvar copy_pvar, _)), copy_type) :: ((_, source_typ) :: _ as rest_args)
    when (not (is_cheap_to_copy integer_type_widths tenv ~source:source_typ ~target:copy_type))
         && not (NonDisjDomain.is_locked astate_n) ->
      let copied_var = Var.of_pvar copy_pvar in
      let get_copy_spec, astate, source_addr_typ_opt =
        get_copied_and_source path rest_args node location from astate
      in
      let* _, source_expr, _ = source_addr_typ_opt in
      let* () =
        Option.some_if
          (not
             (is_unmovable_copy_into_conditional_result ~is_captured_by_ref
                ~is_reached_through_pointer tenv proc_desc node from source_typ source_addr_typ_opt
                proc_lvalue_ref_parameters ~astates_before ) )
          ()
      in
      let copy_into_source_opt : (Attribute.CopiedInto.t * DecompilerExpr.source_expr option) option
          =
        (* order matters here  *)
        match (source_expr : DecompilerExpr.t) with
        | SourceExpr (source_expr, _) when is_copy_into_local copied_var ->
            (* case 1: we copy into a local variable that occurs in the code with a known source  *)
            if
              is_copied_from_address_reachable_from_unowned ~is_captured_by_ref
                ~is_reached_through_pointer ~is_intermediate:false source_addr_typ_opt ~from
                proc_lvalue_ref_parameters ~astates_before
            then None
            else Some (IntoVar {copied_var}, Some source_expr)
        | SourceExpr (((PVar pvar, _) as source_expr), _) ->
            (* case 2: we copy into an intermediate that is not a field member/frontend temp/global and source is known. This is the case for intermediate copies of the pass by value arguments. *)
            if
              Pvar.is_frontend_tmp pvar || Pvar.is_this pvar || Pvar.is_global pvar
              || is_copied_from_address_reachable_from_unowned ~is_captured_by_ref
                   ~is_reached_through_pointer ~is_intermediate:true source_addr_typ_opt ~from
                   proc_lvalue_ref_parameters ~astates_before
            then None
            else Some (IntoIntermediate {copied_var}, Some source_expr)
        | Unknown _ when is_copy_into_local copied_var ->
            (* case 3: analogous to case 1 but source is an unknown call that is known to create a copy *)
            Some (IntoVar {copied_var}, None)
        | Unknown _ | SourceExpr ((Block _, _), _) ->
            (* case 4: analogous to case 2 but source is an unknown call that is known to create a copy *)
            Some (IntoIntermediate {copied_var}, None)
        | SourceExpr (((ReturnValue _, _) as source_expr), _) ->
            if Var.is_global copied_var then
              (* We don't want to track copies into globals since they can be modified by any procedure as their lifetime extends till the end of the program*)
              None
            else if
              is_copied_from_address_reachable_from_unowned ~is_captured_by_ref
                ~is_reached_through_pointer ~is_intermediate:true source_addr_typ_opt ~from
                proc_lvalue_ref_parameters ~astates_before
            then None
            else
              (* case 5: analogous to case 2 but source is returned from a call that is known to create a copy into a non-global *)
              Some (IntoIntermediate {copied_var}, Some source_expr)
      in
      let copy_into_source_opt =
        Option.filter copy_into_source_opt ~f:(fun (copy_into, _) ->
            match (copy_into : Attribute.CopiedInto.t) with
            | IntoVar _ ->
                true
            | IntoField _ | IntoIntermediate _ ->
                not (is_const_captured_source proc_desc source_typ source_expr) )
      in
      Option.map copy_into_source_opt ~f:(fun (copy_into, source_opt) ->
          let copy_addr =
            Option.value_exn (Stack.find_opt copied_var astate) |> ValueOrigin.value
          in
          let astate' =
            Option.value_map source_addr_typ_opt ~default:astate
              ~f:(fun (source_addr, _, source_typ) ->
                let is_unmovable_source =
                  Typ.is_const_reference_on_source source_typ
                  ||
                  match (copy_into, source_opt) with
                  | Attribute.CopiedInto.IntoVar _, Some _ ->
                      is_copied_from_address_reachable_from_unowned ~is_captured_by_ref
                        ~is_reached_through_pointer ~is_intermediate:true source_addr_typ_opt ~from
                        proc_lvalue_ref_parameters ~astates_before
                  | _ ->
                      false
                in
                AddressAttributes.add_one source_addr (CopiedInto copy_into) astate
                |> AddressAttributes.add_one copy_addr
                     (SourceOriginOfCopy {source= source_addr; is_unmovable_source})
                |> add_live_copy copy_into source_opt location source_addr )
          in
          ( NonDisjDomain.add_var copy_into ~copy_addr
              ~source_addr_opt:(Option.map source_addr_typ_opt ~f:fst3)
              (get_copy_spec source_opt) astate_n
          , astate' ) )
  | ((Lfield (_, field, _) as exp), copy_type) :: ((_, source_typ) :: _ as rest_args)
    when not (is_cheap_to_copy integer_type_widths tenv ~source:source_typ ~target:copy_type) ->
      (* NOTE: Before running get_copied_and_source, we need to evaluate exp first to update the decompiler map in the abstract state. *)
      try_eval path location exp astate
      |> Option.bind ~f:(fun (astate, copy_addr) ->
          let get_copy_spec, astate, source_addr_typ_opt =
            get_copied_and_source path rest_args node location from astate
          in
          if
            is_copied_from_address_reachable_from_unowned ~is_captured_by_ref
              ~is_reached_through_pointer ~is_intermediate:false source_addr_typ_opt ~from
              proc_lvalue_ref_parameters ~astates_before
            || Typ.is_pointer_to_const source_typ
               && is_copied_from_address_reachable_from_unowned ~is_captured_by_ref
                    ~is_reached_through_pointer ~is_intermediate:true source_addr_typ_opt ~from
                    proc_lvalue_ref_parameters ~astates_before
            || Option.exists source_addr_typ_opt ~f:(fun (_, source_expr, source_typ) ->
                is_const_captured_source proc_desc source_typ source_expr )
            || is_unmovable_copy_into_conditional_result ~is_captured_by_ref
                 ~is_reached_through_pointer tenv proc_desc node from source_typ source_addr_typ_opt
                 proc_lvalue_ref_parameters ~astates_before
          then
            (* An owning field needs its own value: a borrowed const source cannot be moved,
               and replacing the field with a reference changes its ownership. An owned const
               value is different, since its declaration can lose const before its last use. *)
            None
          else
            let astate', source_addr_opt, source_expr_opt =
              Option.value_map source_addr_typ_opt ~default:(astate, None, None)
                ~f:(fun (source_addr, source, _) ->
                  let source_expr_opt =
                    match (source : DecompilerExpr.t) with
                    | SourceExpr (source_expr, _) ->
                        Some source_expr
                    | Unknown _ ->
                        None
                  in
                  ( AddressAttributes.add_one source_addr (CopiedInto (IntoField {field})) astate
                    |> AddressAttributes.add_one copy_addr
                         (SourceOriginOfCopy
                            { source= source_addr
                            ; is_unmovable_source= Typ.is_const_reference_on_source source_typ } )
                    |> add_live_copy (IntoField {field}) source_expr_opt location source_addr
                  , Some source_addr
                  , source_expr_opt ) )
            in
            Some
              ( NonDisjDomain.add_field field ~source_addr_opt (get_copy_spec source_expr_opt)
                  astate_n
              , astate' ) )
  | _ ->
      None


let get_copied_return_addr proc_desc path location copy_var astate =
  let open IOption.Let_syntax in
  let* return_param = get_return_param proc_desc in
  let astate, (return_param_addr, _) = PulseOperations.eval_var path location return_param astate in
  let* copy_addr, _ = PulseOperations.read_id copy_var astate in
  let* return_addr, _ = Memory.find_edge_opt return_param_addr Dereference astate in
  if AbstractValue.equal copy_addr return_addr then Some (copy_addr, astate) else None


let add_copies_to_return integer_type_widths tenv proc_desc path location from args
    (astate_n, astate) =
  let open IOption.Let_syntax in
  match (args : (Exp.t * Typ.t) list) with
  | (Var copy_var, copy_type) :: (source_exp, source_typ) :: _
    when (not (is_cheap_to_copy integer_type_widths tenv ~source:source_typ ~target:copy_type))
         && (not (Typ.is_pointer_to_smart_pointer copy_type))
         && (not (has_copy_in_name (Procdesc.get_proc_name proc_desc)))
         && (not (NonDisjDomain.is_locked astate_n))
         && not (is_local_variable source_exp) ->
      let* copy_addr, astate = get_copied_return_addr proc_desc path location copy_var astate in
      let+ astate, source = try_eval path location source_exp astate in
      let astate =
        AddressAttributes.add_copied_return copy_addr ~source
          ~is_const_ref:(Typ.is_const_reference_on_source source_typ)
          from location astate
      in
      (astate_n, astate)
  | _ ->
      None


let remove_optional_copies_to_return proc_desc path location pname args (astate_n, astate) =
  let open IOption.Let_syntax in
  match (args : (Exp.t * Typ.t) list) with
  | (Var copy_var, _) :: (Lvar source_var, _) :: _ when is_optional_copy_constructor pname args ->
      let+ _, astate = get_copied_return_addr proc_desc path location copy_var astate in
      let astate_n = NonDisjDomain.remove_var (Var.of_pvar source_var) astate_n in
      (astate_n, astate)
  | _ ->
      None


let add_copies integer_type_widths tenv proc_desc node path location pname actuals ~astates_before
    default =
  let is_captured_by_ref =
    let captured_by_ref = Procdesc.get_captured_by_ref proc_desc in
    fun pvar -> List.mem captured_by_ref pvar ~equal:Pvar.equal
  in
  (* The decompiled source dereferences the value of [pvar] first when [pvar] holds a pointer, a
     reference, or a class object passed by value: only the latter, and rvalue references, are
     owned. *)
  let is_reached_through_pointer =
    let owned_pointers =
      Procdesc.get_passed_by_value_formals proc_desc
      @ List.filter (Procdesc.get_passed_by_ref_formals proc_desc) ~f:(fun (_, typ) ->
          Typ.is_rvalue_reference typ )
    in
    let is_local_variable pvar =
      Pvar.is_local pvar
      && (not (Pvar.is_frontend_tmp pvar))
      && not
           (List.exists (Procdesc.get_formals proc_desc) ~f:(fun (formal, _, _) ->
                Mangled.equal formal (Pvar.get_name pvar) ) )
    in
    let is_allocation (value, hist) astate =
      Option.is_some (AddressAttributes.get_allocation_attr value astate)
      (* the attribute is lost when the object is passed to some callees *)
      || ValueHistory.exists hist ~f:(function Allocation _ -> true | _ -> false)
    in
    (* the pointer may point inside an object that the procedure owns, e.g. [T* p = &local] or
       [T* p = new T] *)
    let is_inside_owned_object source_addr astate =
      let owned_roots =
        Stack.fold
          (fun var vo roots ->
            match (var : Var.t) with
            | ProgramVar pvar when is_local_variable pvar -> (
                let cell = ValueOrigin.value vo in
                match Memory.find_edge_opt cell Dereference astate with
                | Some ((pointee, _) as pointee_hist) when is_allocation pointee_hist astate ->
                    cell :: pointee :: roots
                | _ ->
                    cell :: roots )
            | _ ->
                roots )
          astate []
      in
      AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq owned_roots)
        ~edge_filter:(function Dereference -> false | _ -> true)
        astate `Post
      |> AbstractValue.Set.mem source_addr
    in
    let is_model_field field =
      Typ.Name.equal (Fieldname.get_class_name field) PulseOperations.pulse_model_type
    in
    fun pvar (rev_accesses : DecompilerExpr.access list) source_addr ~astates_before ->
      (* the internal pointers of the modelled containers and smart pointers stay in the object *)
      let derefs, _ =
        List.fold (List.rev rev_accesses) ~init:(0, false)
          ~f:(fun (derefs, after_model_field) (access : DecompilerExpr.access) ->
            match access with
            | Dereference ->
                ((if after_model_field then derefs else derefs + 1), false)
            | FieldAccess field ->
                (derefs, is_model_field field)
            | CaptureFieldAccess _ | ArrayAccess _ | MethodCall _ ->
                (derefs, false) )
      in
      let owned_derefs = if List.Assoc.mem owned_pointers ~equal:Pvar.equal pvar then 1 else 0 in
      derefs > owned_derefs
      && not (List.exists astates_before ~f:(is_inside_owned_object source_addr))
  in
  let aux copy_check_fn args_map_fn default =
    Option.bind (copy_check_fn pname) ~f:(fun from ->
        let ( |-> ) = IOption.continue ~default in
        let args = args_map_fn actuals in
        let proc_lvalue_ref_parameters =
          Procdesc.get_passed_by_ref_formals proc_desc
          |> List.filter ~f:(fun (_, typ) -> not (Typ.is_rvalue_reference typ))
        in
        add_copies_to_pvar_or_field ~is_captured_by_ref ~is_reached_through_pointer
          proc_lvalue_ref_parameters integer_type_widths tenv proc_desc node path location from args
          ~astates_before default
        |-> add_copies_to_return integer_type_widths tenv proc_desc path location from args
        (* Ignore optional copies to return value to avoid false positives w.r.t. RVO/NRVO *)
        |-> remove_optional_copies_to_return proc_desc path location pname args )
  in
  let ( |-> ) = IOption.continue ~default in
  aux (fun pname -> get_copy_origin pname actuals) Fn.id default
  (* For functions that return a copy, the last argument is the assigned copy *)
  |-> aux get_modeled_as_returning_copy_opt List.rev
  (* Record a copy of element in optional constructors *)
  |-> aux (fun pname -> get_element_copy_by_optional pname actuals) Fn.id


let is_lock pname =
  let method_name = Procname.get_method pname in
  String.equal method_name "lock" || String.equal method_name "rlock"
  || String.is_suffix method_name ~suffix:"_lock"
  || String.is_suffix method_name ~suffix:"_trylock"


let get_copied_into copied_var : Attribute.CopiedInto.t =
  if is_copy_into_local copied_var then IntoVar {copied_var} else IntoIntermediate {copied_var}


let get_copy_addr (copied_into : Attribute.CopiedInto.t) astate =
  match copied_into with
  | IntoVar {copied_var} | IntoIntermediate {copied_var} ->
      Stack.find_opt copied_var astate |> Option.map ~f:ValueOrigin.value
  | IntoField _ ->
      None


let mark_written_copy ~address astate astate_n =
  let get_repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
  let address = get_repr address in
  List.fold (NonDisjDomain.get_unmodified_copy_vars astate_n) ~init:astate_n ~f:(fun astate_n var ->
      Stack.find_opt var astate
      |> Option.value_map ~default:astate_n ~f:(fun vo ->
          let copy_addr = ValueOrigin.value vo in
          match AddressAttributes.get_source_origin_of_copy copy_addr astate with
          | None ->
              astate_n
          | Some source ->
              (* Use the evaluated destination, including writes through pointer/reference aliases.
                 Retain source writes too: a surviving sibling path must not conceal a necessary
                 snapshot when the modified path is dropped before its scope check. *)
              let reachable =
                AbductiveDomain.reachable_addresses_from
                  (Stdlib.List.to_seq [copy_addr; source])
                  astate `Post
              in
              if AbstractValue.Set.mem address reachable then
                NonDisjDomain.mark_copy_as_modified ~copy_addr ~get_repr
                  ~copied_into:(get_copied_into var) ~source_addr_opt:(Some source)
                  ~is_modified:(fun _ _ -> true)
                  astate_n
              else astate_n ) )


let mark_copies_of_shared_object ~address astate astate_n =
  let get_repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
  let shared =
    AbductiveDomain.reachable_addresses_from (Stdlib.Seq.return address) astate `Post
    |> AbstractValue.Set.map get_repr
  in
  List.fold (NonDisjDomain.get_unmodified_copy_vars astate_n) ~init:astate_n ~f:(fun astate_n var ->
      Stack.find_opt var astate
      |> Option.value_map ~default:astate_n ~f:(fun vo ->
          let copy_addr = ValueOrigin.value vo in
          match AddressAttributes.get_source_origin_of_copy copy_addr astate with
          | Some source when AbstractValue.Set.mem (get_repr source) shared ->
              NonDisjDomain.mark_copy_as_modified ~copy_addr ~get_repr
                ~copied_into:(get_copied_into var) ~source_addr_opt:(Some source)
                ~is_modified:(fun _ _ -> true)
                astate_n
          | _ ->
              astate_n ) )


let add_copied_return node path location pname actuals (astate_n, astate) =
  let open IOption.Let_syntax in
  if is_lock pname then Some (NonDisjDomain.set_locked astate_n, astate)
  else if not (NonDisjDomain.is_locked astate_n) then
    match (IRAttributes.load pname, List.last actuals) with
    | Some attrs, Some ((Exp.Lvar ret_pvar as ret), copy_type) when attrs.has_added_return_param ->
        let copied_var = Var.of_pvar ret_pvar in
        if is_copy_into_local copied_var then
          let* astate, ret_addr = try_eval path location ret astate in
          let+ source, is_const_ref, from, copied_location =
            AddressAttributes.get_copied_return ret_addr astate
          in
          let into = get_copied_into copied_var in
          let source_opt =
            match Decompiler.find source astate with
            | SourceExpr (source_expr, _) ->
                Some source_expr
            | _ ->
                None
          in
          let astate =
            AddressAttributes.remove_copied_return ret_addr astate
            |> AddressAttributes.add_one source (CopiedInto into)
            |> AddressAttributes.add_one ret_addr
                 (SourceOriginOfCopy {source; is_unmovable_source= is_const_ref})
            |> add_live_copy into source_opt location source
          in
          let astate_n =
            NonDisjDomain.add_var into ~copy_addr:ret_addr ~source_addr_opt:(Some source)
              (Copied
                 { heap= (astate.post :> BaseDomain.t).heap
                 ; source_typ= Some (Typ.strip_ptr copy_type)
                 ; source_opt
                 ; node
                 ; location
                 ; copied_location= Some (pname, copied_location)
                 ; from
                 ; timestamp= path.PathContext.timestamp } )
              astate_n
          in
          (astate_n, astate)
        else None
    | _, _ ->
        None
  else None


let is_alive_variable var astate =
  Stack.find_opt var astate
  |> Option.exists ~f:(fun vo ->
      AddressAttributes.find_opt `Post (ValueOrigin.value vo) astate
      |> Option.for_all ~f:(fun attrs -> Option.is_none (Attributes.get_invalid attrs)) )


(* A reference to the source of a copy would see the source moved from, also when the moved object
   contains the source. *)
let mark_copies_of_moved_sources path location pname actuals (astate_n, astate) =
  let open IOption.Let_syntax in
  match actuals with
  | [(arg, _)] when Procname.is_std_move pname ->
      let+ astate, moved = try_eval path location arg astate in
      let moved_objects =
        AbductiveDomain.reachable_addresses_from (Seq.return moved)
          ~edge_filter:(function FieldAccess _ -> true | ArrayAccess _ | Dereference -> false)
          astate `Post
      in
      let astate_n =
        AbstractValue.Set.fold
          (fun source astate_n ->
            match AddressAttributes.get_copied_into source astate with
            | Some (IntoVar {copied_var} as copied_into) when is_alive_variable copied_var astate ->
                NonDisjDomain.mark_copy_as_modified
                  ?copy_addr:(get_copy_addr copied_into astate)
                  ~get_repr:(Formula.get_var_repr astate.AbductiveDomain.path_condition)
                  ~copied_into ~source_addr_opt:(Some source)
                  ~is_modified:(fun _ _ -> true)
                  astate_n
            | Some (IntoIntermediate {copied_var}) ->
                (* An intermediate is gone by the time the source is moved, so there is no live
                   copy to mark modified; record it instead, so that the advice to move at the
                   copy is withheld. Matching on the moved addresses keeps this per field: moving
                   a sibling field does not reach this source. *)
                NonDisjDomain.mark_intermediate_with_moved_source copied_var astate_n
            | Some (IntoVar _ | IntoField _) | None ->
                astate_n )
          moved_objects astate_n
      in
      (astate_n, astate)
  | _ ->
      None


(* [std::basic_string]'s assignments and [clear] give the string a whole new value, and read nothing
   of the old one. *)
let is_string_overwrite =
  let dispatch : (Tenv.t, unit, unit) ProcnameDispatcher.ProcName.dispatcher =
    let open ProcnameDispatcher.ProcName in
    make_dispatcher
      [ -"std" &:: "basic_string" &:: "operator=" &--> ()
      ; -"std" &:: "basic_string" &:: "assign" &--> ()
      ; -"std" &:: "basic_string" &:: "clear" &--> () ]
  in
  fun tenv pname -> Option.is_some (dispatch tenv pname)


(* [std::basic_string], also inside an inline namespace of the library, e.g. [std::__1] *)
let is_std_basic_string (name : Typ.Name.t) =
  match name with
  | CppClass {name} -> (
    match QualifiedCppName.to_list name with
    | "std" :: rest -> (
      match List.rev rest with
      | "basic_string" :: inline_namespaces ->
          List.for_all inline_namespaces ~f:(String.is_prefix ~prefix:"__")
      | _ ->
          false )
    | _ ->
        false )
  | _ ->
      false


(* A compiler-generated copy or move assignment assigns each base and member in turn, so it gives
   the whole object a new value without reading the old one when each of those assignments does: a
   scalar or a pointer, a [std::basic_string], an array of these, or a class whose own assignment
   is compiler-generated too. A user-declared assignment can do anything, read the old value
   included. *)
let rec is_overwritten_by_implicit_assignment tenv ~visited (typ : Typ.t) =
  match typ.desc with
  | Tint _ | Tfloat _ | Tptr _ ->
      true
  | Tarray {elt} ->
      is_overwritten_by_implicit_assignment tenv ~visited elt
  | Tstruct name ->
      is_class_overwritten_by_implicit_assignment tenv ~visited name
  | Tvoid | Tfun _ | TVar _ ->
      false


and is_class_overwritten_by_implicit_assignment tenv ~visited name =
  is_std_basic_string name
  || (not (Typ.Name.Set.mem name visited))
     &&
     match Tenv.lookup tenv name with
     | Some {fields; supers; methods; dummy= false} ->
         let visited = Typ.Name.Set.add name visited in
         List.for_all methods ~f:(fun {Struct.name= method_name} ->
             (not (Procname.is_cpp_assignment_operator method_name))
             || Option.exists (IRAttributes.load method_name) ~f:(fun attrs ->
                 attrs.ProcAttributes.is_cpp_implicit ) )
         && List.for_all supers ~f:(is_class_overwritten_by_implicit_assignment tenv ~visited)
         && List.for_all fields ~f:(fun ({typ} : Struct.field) ->
             is_overwritten_by_implicit_assignment tenv ~visited typ )
     | Some {dummy= true} | None ->
         false


(* Whether the call gives the object its first argument points to a whole new value without reading
   the old one: proved for the assignments of [std::basic_string] and for compiler-generated
   assignments of classes made of such members, never assumed from the name alone. *)
let is_proven_overwrite tenv pname actuals =
  (not (List.is_empty actuals))
  && ( is_string_overwrite tenv pname
     || Procname.is_cpp_assignment_operator pname
        && Option.exists (IRAttributes.load pname) ~f:(fun attrs ->
            attrs.ProcAttributes.is_cpp_implicit )
        && Option.exists
             (Procname.get_class_type_name pname)
             ~f:(is_class_overwritten_by_implicit_assignment tenv ~visited:Typ.Name.Set.empty) )


(* A callee whose body only gives a part of what one of its arguments points to a new value, with
   one call that [is_proven_overwrite] proves, e.g. [void reset() { text.clear(); }]: that argument
   and the fields that lead from it to that part. The other arguments of that call are constants or
   the callee's other arguments, which the caller counts as read as usual. Besides loading its
   arguments, the body may only check that the object of a method call exists, a load whose value
   nothing uses ([_=*n$0.text] before [text.clear()]). *)
let overwrite_wrapper tenv proc_desc =
  let formals = List.map (Procdesc.get_pvar_formals proc_desc) ~f:fst in
  let formal_index pvar =
    List.findi formals ~f:(fun _ formal -> Pvar.equal formal pvar) |> Option.map ~f:fst
  in
  let rec fields_to (exp : Exp.t) fields =
    match exp with
    | Lfield ({exp}, field, _) ->
        fields_to exp (field :: fields)
    | Var id ->
        Some (id, fields)
    | _ ->
        None
  in
  let exception Not_a_wrapper in
  match
    Procdesc.fold_instrs proc_desc ~init:(Ident.Map.empty, [], [])
      ~f:(fun (loaded, checked, calls) _ (instr : Sil.instr) ->
        match instr with
        | Load {id; e= Lvar pvar} -> (
          match formal_index pvar with
          | Some index ->
              (Ident.Map.add id index loaded, checked, calls)
          | None ->
              raise_notrace Not_a_wrapper )
        | Load {id; e} when Ident.is_none id -> (
          match fields_to e [] with
          | Some (root, _) ->
              (loaded, root :: checked, calls)
          | None ->
              raise_notrace Not_a_wrapper )
        | Store {e1= Lvar pvar} when Pvar.is_return pvar ->
            (loaded, checked, calls)
        | Metadata _ ->
            (loaded, checked, calls)
        | Call (_, Const (Cfun pname), actuals, _, _) ->
            (loaded, checked, (pname, actuals) :: calls)
        | Load _ | Store _ | Prune _ | Call _ ->
            raise_notrace Not_a_wrapper )
  with
  | exception Not_a_wrapper ->
      None
  | loaded, checked, [(pname, ((overwritten, _) :: others as actuals))]
    when List.for_all checked ~f:(fun root -> Ident.Map.mem root loaded)
         && is_proven_overwrite tenv pname actuals ->
      let is_other_formal index (exp : Exp.t) =
        match exp with
        | Const _ ->
            true
        | Var id ->
            Option.exists (Ident.Map.find_opt id loaded) ~f:(fun other ->
                not (Int.equal other index) )
        | _ ->
            false
      in
      let open IOption.Let_syntax in
      let* id, fields = fields_to overwritten [] in
      let* index = Ident.Map.find_opt id loaded in
      Option.some_if
        (List.for_all others ~f:(fun (exp, _) -> is_other_formal index exp))
        (index, fields)
  | _ ->
      None


let eval_pointer_actuals path loc actuals astate =
  List.fold_map actuals ~init:astate ~f:(fun astate (actual, (typ : Typ.t)) ->
      match typ.desc with
      | Tptr _ -> (
        match try_eval path loc actual astate with
        | Some (astate, address) ->
            (astate, (actual, Some address))
        | None ->
            (astate, (actual, None)) )
      | _ ->
          (astate, (actual, None)) )


(* the values of the integer arguments: a cast to an integer keeps the address it casts *)
let eval_integer_actuals path loc actuals astate =
  List.fold actuals ~init:(astate, []) ~f:(fun (astate, values) (actual, (typ : Typ.t)) ->
      match typ.desc with
      | Tint _ -> (
        match try_eval path loc actual astate with
        | Some (astate, value) ->
            (astate, value :: values)
        | None ->
            (astate, values) )
      | _ ->
          (astate, values) )


(* An object proved overwritten no longer holds the contents any copy of it, or of a part of it,
   copied: on this path, end its [LiveCopies] so that [NonDisjDomain.record_source_uses] stops
   counting reads of it. Its copied mark stays: an assignment or [clear] keeps the buffer and its
   capacity, which a later move hands on, so a copy whose source is moved later keeps being withheld
   as without the overwrite, and an overwrite never adds a report. Each of these copies is kept as it
   is now first, see [NonDisjDomain.keep_overwritten_copy]. The object is the part [fields] leads to
   from what argument [index] points to. *)
let forget_overwritten_sources path loc copies (index, fields) actuals astate_n astate =
  let part =
    let open IOption.Let_syntax in
    let* actual, _ = List.nth actuals index in
    let* astate, address = try_eval path loc actual astate in
    let+ part =
      List.fold fields ~init:(Some address) ~f:(fun address field ->
          let* address = address in
          AbductiveDomain.Memory.find_edge_opt address (FieldAccess field) astate
          |> Option.map ~f:fst )
    in
    (astate, part)
  in
  match part with
  | Some (astate, part) ->
      let get_repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
      let overwritten =
        AbductiveDomain.reachable_addresses_from (Seq.return part)
          ~edge_filter:(function FieldAccess _ | ArrayAccess _ -> true | Dereference -> false)
          astate `Post
      in
      List.fold copies ~init:(astate_n, astate) ~f:(fun (astate_n, astate) copy ->
          let source = NonDisjDomain.field_source_copy_source copy in
          if AbstractValue.Set.mem (get_repr source) overwritten then
            ( NonDisjDomain.keep_overwritten_copy copy astate astate_n
            , AddressAttributes.remove_live_copies source astate )
          else (astate_n, astate) )
  | None ->
      (astate_n, astate)


let call integer_type_widths tenv proc_desc node path loc ~call_exp ~actuals ~astates_before ~copies
    ~callee_footprints ~overwrite_wrapper astates astate_n =
  match (call_exp : Exp.t) with
  | Const (Cfun pname) | Closure {name= pname} ->
      (* a value copied from a part of a variable that a path before the call still holds *)
      let live =
        (not (List.is_empty copies))
        && List.exists astates_before ~f:(fun astate ->
            List.exists copies ~f:(fun copy ->
                AddressAttributes.get_live_copies
                  (NonDisjDomain.field_source_copy_source copy)
                  astate
                |> Option.is_some ) )
      in
      (* the argument, and the part of what it points to, that the call proves to give a new value
         without reading it: directly, or through a callee that does only that *)
      let overwritten =
        if not live then None
        else if is_proven_overwrite tenv pname actuals then Some (0, [])
        else Lazy.force overwrite_wrapper
      in
      let shares = List.length actuals >= 2 && NonDisjDomain.has_intermediate_copies astate_n in
      let astate_n =
        if (not shares) && not live then astate_n
        else
          List.fold astates_before ~init:astate_n ~f:(fun astate_n astate ->
              let astate, addresses = eval_pointer_actuals path loc actuals astate in
              let astate_n =
                if shares then
                  NonDisjDomain.mark_intermediates_with_shared_source addresses astate astate_n
                else astate_n
              in
              if not live then astate_n
              else
                (* A part of a variable, e.g. a field of a local, is passed by address: a call that
                   reads it neither loads nor takes the variable itself. This runs before the
                   copies this call makes, so that a copy is not a use of its own source. The
                   argument whose part a proven overwrite assigns is not read. *)
                let reads =
                  List.filter_mapi addresses ~f:(fun index (_, address) ->
                      if Option.exists overwritten ~f:(fun (arg, _) -> Int.equal index arg) then
                        None
                      else Option.map address ~f:(fun address -> (index, address)) )
                in
                let astate, integer_reads = eval_integer_actuals path loc actuals astate in
                NonDisjDomain.record_source_uses loc path.PathContext.timestamp call_exp actuals
                  copies ~reads ~integer_reads ~footprints:callee_footprints astate astate_n )
      in
      (* the paths that reach the end of the scope of the copy may not include this assignment,
         e.g. when it is in a loop whose condition is an unknown call on the copy, which Pulse
         assumes returns the same value on every iteration *)
      let astate_n =
        match actuals with
        | (Exp.Lvar pvar, _) :: _ :: _ when Procname.is_cpp_assignment_operator pname ->
            NonDisjDomain.mark_copies_into_var_as_modified (Var.of_pvar pvar) astate_n
        | _ ->
            astate_n
      in
      continue_fold_map astates ~init:astate_n ~f:(fun astate_n astate ->
          (* before the copies this call makes, which record their own sources *)
          let astate_n, astate =
            match overwritten with
            | Some overwritten ->
                forget_overwritten_sources path loc copies overwritten actuals astate_n astate
            | None ->
                (astate_n, astate)
          in
          let default = (astate_n, astate) in
          let ( |-> ) = IOption.continue ~default in
          add_copies integer_type_widths tenv proc_desc node path loc pname actuals ~astates_before
            default
          |-> add_copied_return node path loc pname actuals
          |-> mark_copies_of_moved_sources path loc pname actuals
          (* keep [astate] when none of them applies: it may have forgotten a source *)
          |> Option.value ~default
          |> Option.some )
  | _ ->
      (astate_n, astates)


let init_const_refable_parameters procdesc integer_type_widths tenv astates astate_n =
  if
    Option.exists (Procdesc.get_ret_param_type procdesc) ~f:Typ.is_folly_coro
    (* A by-value parameter of a coroutine is copied into the coroutine frame, and that copy is
       what keeps the argument alive across a suspension: binding a reference instead would read
       the caller's object, which may be gone by the time the coroutine resumes. The return-type
       test above only recognises one library's coroutines, and recognises an ordinary function
       that merely returns one of its types. *)
    || (Procdesc.get_attributes procdesc).ProcAttributes.is_cpp_coroutine
    || Procname.is_lambda_or_block (Procdesc.get_proc_name procdesc)
  then astate_n
  else
    let proc_parameters = Procdesc.get_passed_by_value_formals procdesc in
    let location = Procdesc.get_loc procdesc in
    continue_fold astates ~init:astate_n ~f:(fun astate_n astate ->
        List.fold proc_parameters ~init:astate_n ~f:(fun astate_n (pvar, typ) ->
            let var = Var.of_pvar pvar in
            if
              Var.appears_in_source_code var && Typ.is_reference typ
              && (not (is_cheap_to_copy_one integer_type_widths tenv typ))
              && (not (Var.is_cpp_unnamed_param var))
              && (not (Pvar.is_gmock_param pvar))
              (* [unique_ptr] is ignored since it is not copied. This condition can be removed if
                 we can distinguish whether a class has a copy constructor or not. *)
              && not (Typ.is_pointer_to_unique_pointer typ)
            then
              (* [&] is added by the frontend and type is pass-by-value anyways so strip it *)
              NonDisjDomain.add_parameter var
                (Unmodified
                   {heap= (astate.post :> BaseDomain.t).heap; typ= Typ.strip_ptr typ; location} )
                astate_n
            else astate_n ) )


(* [UnsafeMemory] is legit here as we are going to normalize all the values we need *)
let is_string_model_flag = function
  | Access.FieldAccess field ->
      Fieldname.equal field PulseOperations.ModeledField.string_contents_unknown
  | _ ->
      false


let is_matching_edges ~get_repr ~edges_curr ~edges_orig =
  Option.value_map edges_orig ~default:true ~f:(fun edges_orig ->
      UnsafeMemory.Edges.for_all edges_curr ~f:(fun (access_curr, (addr_curr, _)) ->
          is_string_model_flag access_curr
          ||
          match UnsafeMemory.Edges.find_opt access_curr edges_orig with
          | Some (addr_orig, _) ->
              (* check matching for the addresses on the copy and the current heap. *)
              AbstractValue.equal (get_repr addr_curr) (get_repr addr_orig)
          | None ->
              (* address only occurs on the current heap, most likely it has been read since the
                 copy.  Continue exploring the rest of the edges...*)
              true ) )


(* A [std::weak_ptr] owns neither the object it observes nor the reference count it shares with the
   [std::shared_ptr]s owning that object, so only its own fields are relevant. *)
let is_weak_ptr_field (access : _ Access.access) =
  match access with
  | FieldAccess field ->
      Fieldname.equal field PulseOperations.ModeledField.weak_ptr_pointer
      || Fieldname.equal field PulseOperations.ModeledField.weak_ptr_count
  | ArrayAccess _ | Dereference ->
      false


(* [UnsafeMemory] is legit here as we are going to normalize all the values we need *)
let is_modified_since_detected addr ~is_param ~get_repr ~current_heap astate ~copy_heap
    ~(copy_timestamp : Timestamp.t) ~source_addr_opt =
  let is_written_after_copy addr =
    AddressAttributes.get_written_to addr astate
    |> Option.exists ~f:(fun ((timestamp : Timestamp.t), _) ->
        (copy_timestamp :> int) < (timestamp :> int) )
  in
  let rec aux ~addr_to_explore ~visited =
    match addr_to_explore with
    | [] ->
        false
    | (addr, explore_successors) :: addr_to_explore -> (
        if AbstractValue.Set.mem addr visited then aux ~addr_to_explore ~visited
        else
          let visited = AbstractValue.Set.add addr visited in
          let is_moved =
            (is_param || AddressAttributes.is_copied_from_unmovable_source addr astate)
            && AddressAttributes.is_std_moved addr astate
          in
          is_moved || is_written_after_copy addr
          ||
          match UnsafeMemory.find_opt addr current_heap with
          | None ->
              aux ~addr_to_explore ~visited
          | Some edges_curr ->
              (not
                 (is_matching_edges ~get_repr ~edges_curr
                    ~edges_orig:(UnsafeMemory.find_opt addr copy_heap) ) )
              ||
              let addr_to_explore =
                if explore_successors then
                  UnsafeMemory.Edges.fold edges_curr ~init:addr_to_explore
                    ~f:(fun acc (access, (addr, _)) ->
                      if is_string_model_flag access then acc
                      else (addr, not (is_weak_ptr_field access)) :: acc )
                else addr_to_explore
              in
              aux ~addr_to_explore ~visited )
  in
  (* check for modifications to values coming from valid addresses
     that is returned from unknown calls *)
  let addr_to_explore_opt =
    let open IOption.Let_syntax in
    let* source_addr = source_addr_opt in
    let+ return = AddressAttributes.get_valid_returned_from_unknown source_addr astate in
    addr :: return
  in
  let addr_to_explore = Option.value addr_to_explore_opt ~default:[addr] in
  aux
    ~addr_to_explore:(List.map addr_to_explore ~f:(fun addr -> (addr, true)))
    ~visited:AbstractValue.Set.empty


let is_modified origin ~source_addr_opt address astate copy_heap copy_timestamp =
  let get_repr x = Formula.get_var_repr astate.AbductiveDomain.path_condition x in
  let current_heap = (astate.AbductiveDomain.post :> BaseDomain.t).heap in
  if Config.debug_mode then (
    let reachable_addresses_from_copy =
      AbductiveDomain.reachable_addresses_from (Seq.return address) astate `Post
    in
    let reachable_from heap =
      UnsafeMemory.filter
        (fun address _ -> AbstractValue.Set.mem address reachable_addresses_from_copy)
        heap
    in
    L.d_printfln_escaped "Current reachable heap %a" BaseMemory.pp (reachable_from current_heap) ;
    L.d_printfln_escaped "%a reachable heap %a" pp_origin origin BaseMemory.pp
      (reachable_from copy_heap) ) ;
  is_modified_since_detected address ~is_param:(is_param origin) ~get_repr ~current_heap astate
    ~copy_heap ~copy_timestamp ~source_addr_opt


let mark_modified_address_at ?reached_end ~address ~source_addr_opt origin ~copied_into astate
    (astate_n : NonDisjDomain.t) : NonDisjDomain.t =
  NonDisjDomain.mark_copy_as_modified ?reached_end
    ?copy_addr:(get_copy_addr copied_into astate)
    ~get_repr:(Formula.get_var_repr astate.AbductiveDomain.path_condition)
    ~copied_into ~source_addr_opt astate_n
    ~is_modified:(is_modified origin ~source_addr_opt address astate)


let mark_modified_parameter_at ~address ~var astate (astate_n : NonDisjDomain.t) : NonDisjDomain.t =
  NonDisjDomain.mark_parameter_as_modified ~var astate_n
    ~is_modified:(is_modified Parameter ~source_addr_opt:None address astate)


let mark_modified_copies_eagerly astates astate_n =
  let vars = NonDisjDomain.get_unmodified_copy_vars astate_n in
  continue_fold astates ~init:astate_n ~f:(fun astate_n astate ->
      List.fold vars ~init:astate_n ~f:(fun astate_n var ->
          if NonDisjDomain.is_checked_via_destructor var astate_n then astate_n
          else
            Stack.find_opt var astate
            |> Option.value_map ~default:astate_n ~f:(fun vo ->
                let address = ValueOrigin.value vo in
                match AddressAttributes.get_source_origin_of_copy address astate with
                | None ->
                    astate_n
                | Some source ->
                    let copied_into = get_copied_into var in
                    let source_addr_opt = Some source in
                    mark_modified_address_at ~address ~source_addr_opt ~copied_into Copy astate
                      astate_n
                    |> mark_modified_address_at ~address:source ~source_addr_opt ~copied_into Source
                         astate ) ) )


let mark_modified_copies_and_parameters_on_abductive vars astate astate_n =
  let mark_modified_copy var default =
    Stack.find_opt var astate
    |> Option.value_map ~default ~f:(fun vo ->
        let address = ValueOrigin.value vo in
        let source_addr_opt = AddressAttributes.get_source_origin_of_copy address astate in
        let copied_into = get_copied_into var in
        (* [source_addr_opt] is only known on the paths where the copy was made *)
        let reached_end = Option.is_some source_addr_opt in
        let astate_n =
          mark_modified_address_at ~reached_end ~address ~source_addr_opt ~copied_into Copy astate
            default
        in
        (* a source that is not a variable, e.g. a field or a container element, is not checked
           when it goes out of scope, so check it while the copy is alive: a reference to it would
           see the writes done since the copy, including the ones done by callees *)
        let is_variable_or_invalid addr =
          Stack.exists (fun _ vo -> AbstractValue.equal (ValueOrigin.value vo) addr) astate
          (* e.g. a temporary destroyed since the copy *)
          || AddressAttributes.find_opt `Post addr astate
             |> Option.exists ~f:(fun attrs -> Option.is_some (Attributes.get_invalid attrs))
        in
        Option.filter source_addr_opt ~f:(Fn.non is_variable_or_invalid)
        |> Option.value_map ~default:astate_n ~f:(fun source_addr ->
            mark_modified_address_at ~address:source_addr ~source_addr_opt ~copied_into Source
              astate astate_n ) )
  in
  (* a copy of a field of a C++ temporary that outlives the temporary cannot be replaced by a
     reference, which would dangle *)
  let mark_copies_outliving_temporary var astate_n =
    match (var : Var.t) with
    | ProgramVar pvar when Pvar.is_cpp_temporary pvar ->
        Stack.find_opt var astate
        |> Option.value_map ~default:astate_n ~f:(fun vo ->
            let temporary = ValueOrigin.value vo in
            let fields =
              AbductiveDomain.reachable_addresses_from (Seq.return temporary)
                ~edge_filter:(function
                  | FieldAccess _ -> true | ArrayAccess _ | Dereference -> false )
                astate `Post
              |> AbstractValue.Set.remove temporary
            in
            AbstractValue.Set.fold
              (fun source astate_n ->
                match AddressAttributes.get_copied_into source astate with
                | Some (IntoVar {copied_var} as copied_into)
                  when is_alive_variable copied_var astate ->
                    NonDisjDomain.mark_copy_as_modified
                      ?copy_addr:(get_copy_addr copied_into astate)
                      ~get_repr:(Formula.get_var_repr astate.AbductiveDomain.path_condition)
                      ~copied_into ~source_addr_opt:(Some source)
                      ~is_modified:(fun _ _ -> true)
                      astate_n
                | Some (IntoVar _ | IntoIntermediate _ | IntoField _) | None ->
                    astate_n )
              fields astate_n )
    | LogicalVar _ | ProgramVar _ ->
        astate_n
  in
  let mark_modified_parameter var default =
    Stack.find_opt var astate
    |> Option.value_map ~default ~f:(fun vo ->
        mark_modified_parameter_at ~address:(ValueOrigin.value vo) ~var astate default )
  in
  List.fold vars ~init:astate_n ~f:(fun astate_n var ->
      let astate_n = mark_modified_parameter var astate_n in
      let astate_n = mark_copies_outliving_temporary var astate_n in
      (* mark modified copy when [var] is used as source *)
      let astate_n =
        (let open IOption.Let_syntax in
         let* source_vo = Stack.find_opt var astate in
         let source_addr = ValueOrigin.value source_vo in
         let+ copied_into = AddressAttributes.get_copied_into source_addr astate in
         mark_modified_address_at ~address:source_addr ~source_addr_opt:(Some source_addr) Source
           ~copied_into astate astate_n )
        |> Option.value ~default:astate_n
      in
      (* mark modified copy when [var] is used as target *)
      mark_modified_copy var astate_n )


let mark_modified_copies_and_parameters vars astates astate_n =
  let unchecked_vars =
    List.filter vars ~f:(fun var -> not (NonDisjDomain.is_checked_via_destructor var astate_n))
  in
  continue_fold astates ~init:astate_n ~f:(fun astate_n astate ->
      mark_modified_copies_and_parameters_on_abductive unchecked_vars astate astate_n )
