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
                     (SourceOriginOfCopy {source= source_addr; is_unmovable_source}) )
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
                  ( AddressAttributes.add_one source_addr (CopiedInto (IntoField {field})) astate
                    |> AddressAttributes.add_one copy_addr
                         (SourceOriginOfCopy
                            { source= source_addr
                            ; is_unmovable_source= Typ.is_const_reference_on_source source_typ } )
                  , Some source_addr
                  , match (source : DecompilerExpr.t) with
                    | SourceExpr (source_expr, _) ->
                        Some source_expr
                    | Unknown _ ->
                        None ) )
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


(* The containers whose observers Pulse models from what it knows of their contents, and whose move
   leaves the moved-from object empty. *)
let modeled_containers =
  QualifiedCppName.Match.of_fuzzy_qual_names ["std::basic_string"; "std::vector"]


(* The implicitly-declared move constructor moves each member in turn. A user-written one may leave
   any member as it was, and a class without a move constructor is copied. *)
let has_memberwise_move tenv name =
  match Tenv.lookup tenv name with
  | Some {Struct.methods; dummy= false} ->
      List.exists methods ~f:(fun {Struct.name= constructor} ->
          Procname.is_constructor constructor
          && Option.exists (IRAttributes.load constructor) ~f:(fun (attrs : ProcAttributes.t) ->
              attrs.is_cpp_move_ctor && attrs.is_cpp_implicit && not attrs.is_cpp_deleted ) )
  | _ ->
      false


let declared_field_typ tenv name field =
  if Typ.Name.equal (Fieldname.get_class_name field) name then
    Tenv.lookup tenv name
    |> Option.bind ~f:(fun {Struct.fields} ->
        List.find_map fields ~f:(fun {Struct.name= declared; typ} ->
            Option.some_if (Fieldname.equal declared field) typ ) )
  else None


(* A memberwise move moves a member or an array element only if it is neither const nor volatile:
   a const member is copied. *)
let is_movable_member (typ : Typ.t) = not (Typ.is_const typ.quals || Typ.is_volatile typ.quals)

(* Does moving an object of type [typ] empty the container at [accesses] in it? Only when each
   enclosing level moves memberwise and every member on the way is moved rather than copied. *)
let rec is_emptied_by_move tenv (typ : Typ.t) (accesses : Access.t list) =
  match (accesses, typ.desc) with
  | [], Tstruct (CppClass {name}) ->
      QualifiedCppName.Match.match_qualifiers modeled_containers name
  | FieldAccess field :: accesses, Tstruct (CppClass _ as name) when has_memberwise_move tenv name
    ->
      declared_field_typ tenv name field
      |> Option.exists ~f:(fun typ ->
          is_movable_member typ && is_emptied_by_move tenv typ accesses )
  | ArrayAccess _ :: accesses, Tarray {elt} ->
      is_movable_member elt && is_emptied_by_move tenv elt accesses
  | _ ->
      false


(* the accesses leading from [root] to [target] through the fields and the inline array elements of
   the object at [root], never through a pointer it holds *)
let accesses_within_object astate ~root ~target =
  let get_repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
  let target = get_repr target in
  let rec search visited = function
    | [] ->
        None
    | (addr, rev_accesses) :: to_explore ->
        if AbstractValue.equal (get_repr addr) target then Some (List.rev rev_accesses)
        else if AbstractValue.Set.mem addr visited then search visited to_explore
        else
          let visited = AbstractValue.Set.add addr visited in
          Memory.fold_edges addr astate ~init:to_explore ~f:(fun to_explore (access, (dest, _)) ->
              match (access : Access.t) with
              | FieldAccess _ | ArrayAccess _ ->
                  (dest, access :: rev_accesses) :: to_explore
              | Dereference ->
                  to_explore )
          |> search visited
  in
  search AbstractValue.Set.empty [(root, [])]


(* Does the history record a local event after [after] and before [before]? Its local events are in
   decreasing timestamp order from its head; the timestamps inside the calls it records belong to the
   callees. *)
let rec has_local_event_between ~(after : Timestamp.t) ~(before : Timestamp.t)
    (hist : ValueHistory.t) =
  let is_between (timestamp : Timestamp.t) =
    (after :> int) < (timestamp :> int) && (timestamp :> int) < (before :> int)
  in
  match hist with
  | ValueHistory.Epoch ->
      false
  | Sequence (event, hist) ->
      let timestamp = ValueHistory.timestamp_of_event event in
      is_between timestamp
      || ((before :> int) <= (timestamp :> int) && has_local_event_between ~after ~before hist)
  | UnknownCall {timestamp} ->
      is_between timestamp
  | BinaryOp (_, hist1, hist2) ->
      has_local_event_between ~after ~before hist1 || has_local_event_between ~after ~before hist2
  | FromCellIds (_, hist) ->
      has_local_event_between ~after ~before hist
  | Multiplex hists ->
      List.exists hists ~f:(has_local_event_between ~after ~before)


(* Was anything reachable from [addr] written between the copy and this call? This includes the
   values an unknown call replaced, which get no [WrittenTo] attribute when the callee is a
   constructor or an assignment operator. *)
let is_written_since_copy ~(copied : Timestamp.t) ~(call : Timestamp.t) addr astate =
  AbductiveDomain.reachable_addresses_from (Seq.return addr) astate `Post
  |> AbstractValue.Set.exists (fun addr ->
      Option.exists (AddressAttributes.get_written_to addr astate)
        ~f:(fun ((written : Timestamp.t), _) -> (copied :> int) < (written :> int) )
      || Memory.exists_edge addr astate ~f:(fun (_, (_, hist)) ->
          has_local_event_between ~after:copied ~before:call hist ) )


(* The modeled observers of a container whose result its move changes: the size of a moved-from
   container is zero, and it is empty. *)
let observation_of_callee pname =
  match Procname.get_class_type_name pname with
  | Some (CppClass {name}) when QualifiedCppName.Match.match_qualifiers modeled_containers name -> (
    match Procname.get_method pname with
    | "size" | "length" ->
        Some `Size
    | "empty" ->
        Some `Empty
    | _ ->
        None )
  | _ ->
      None


(* Is the result proven to differ from what the observer gives on a moved-from container? A result
   the model leaves unknown is not. *)
let is_proven_changed observation ret_value astate =
  let is_unsat = function Sat _ -> false | Unsat _ -> true in
  match observation with
  | `Size ->
      is_unsat (PulseArithmetic.prune_eq_zero ret_value astate)
  | `Empty ->
      is_unsat (PulseArithmetic.prune_ne_zero ret_value astate)


(* Is the result assigned to [ret_id] returned as it is by the procedure, in the call's node or in
   the ones that directly follow it? The return type must keep every value apart: an integer as wide
   as the size type for a size, any integer for an emptiness. *)
let is_returned_directly integer_type_widths proc_desc node observation ret_id =
  let rec is_result (exp : Exp.t) =
    match exp with Var id -> Ident.equal id ret_id | Cast (_, exp) -> is_result exp | _ -> false
  in
  let keeps_values =
    match ((Procdesc.get_ret_type proc_desc).desc, observation) with
    | Tint ikind, `Size ->
        IntegerWidths.width_of_ikind integer_type_widths ikind
        >= IntegerWidths.width_of_ikind integer_type_widths IULong
    | Tint _, `Empty ->
        true
    | _ ->
        false
  in
  keeps_values
  && List.exists (node :: Procdesc.Node.get_succs node) ~f:(fun node ->
      Instrs.exists (Procdesc.Node.get_instrs node) ~f:(fun (instr : Sil.instr) ->
          match instr with
          | Store {e1= Lvar pvar; e2} ->
              Pvar.is_return pvar && is_result e2
          | _ ->
              false ) )


(* A copy into an intermediate can be a move only if nothing needs the source after it. Uses of the
   whole variable are checked when reporting. Here we look for one observation of a part of the
   source that the move would surely change: the procedure returns the size or the emptiness of a
   container in the source object that a memberwise move empties, and on every path that made the
   copy and observes the container unwritten since then, the result is proven to differ from a
   moved-from container's. A model that only splits the unknown cases does not prove it. Any other
   read of the source, including one whose result is stored, compared or passed on, leaves the
   advice in place. *)
let mark_copies_with_source_read integer_type_widths tenv proc_desc node path location pname
    ~ret:(ret_id, _) actuals astates astate_n =
  match (observation_of_callee pname, actuals) with
  | Some observation, (this, _) :: _
    when is_returned_directly integer_type_widths proc_desc node observation ret_id ->
      let observes_source (copied_into, _, source, source_typ, copied) astate observed =
        Option.exists
          (AddressAttributes.get_copied_into source astate)
          ~f:(Attribute.CopiedInto.equal copied_into)
        && Option.exists
             (accesses_within_object astate ~root:source ~target:observed)
             ~f:(is_emptied_by_move tenv (Typ.strip_ptr source_typ))
        && not (is_written_since_copy ~copied ~call:path.PathContext.timestamp observed astate)
      in
      let observations =
        List.filter_map astates ~f:(function
          | ExecutionDomain.ContinueProgram astate ->
              try_eval path location this astate
              |> Option.map ~f:(fun (astate, observed) ->
                  let is_changed =
                    PulseOperations.read_id ret_id astate
                    |> Option.exists ~f:(fun (ret_value, _) ->
                        is_proven_changed observation ret_value astate )
                  in
                  (astate, observed, is_changed) )
          | _ ->
              None )
      in
      List.fold (NonDisjDomain.get_copies_of_variables astate_n) ~init:astate_n
        ~f:(fun astate_n ((copied_into, pvar, _, _, _) as copy) ->
          let observing =
            List.filter observations ~f:(fun (astate, observed, _) ->
                observes_source copy astate observed )
          in
          if
            (not (List.is_empty observing))
            && List.for_all observing ~f:(fun (_, _, is_changed) -> is_changed)
          then NonDisjDomain.mark_source_read copied_into pvar astate_n
          else astate_n )
  | _ ->
      astate_n


let call integer_type_widths tenv proc_desc node path loc ~call_exp ~ret ~actuals ~astates_before
    astates astate_n =
  match (call_exp : Exp.t) with
  | Const (Cfun pname) | Closure {name= pname} ->
      let astate_n =
        if List.length actuals < 2 || not (NonDisjDomain.has_intermediate_copies astate_n) then
          astate_n
        else
          List.fold astates_before ~init:astate_n ~f:(fun astate_n astate ->
              let astate, addresses =
                List.fold actuals ~init:(astate, []) ~f:(fun (astate, addresses) (actual, typ) ->
                    let astate, address =
                      match typ.Typ.desc with
                      | Tptr _ -> (
                        match try_eval path loc actual astate with
                        | Some (astate, address) ->
                            (astate, Some address)
                        | None ->
                            (astate, None) )
                      | _ ->
                          (astate, None)
                    in
                    (astate, (actual, address) :: addresses) )
              in
              NonDisjDomain.mark_intermediates_with_shared_source addresses astate astate_n )
      in
      let astate_n =
        mark_copies_with_source_read integer_type_widths tenv proc_desc node path loc pname ~ret
          actuals astates astate_n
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
          let default = (astate_n, astate) in
          let ( |-> ) = IOption.continue ~default in
          add_copies integer_type_widths tenv proc_desc node path loc pname actuals ~astates_before
            default
          |-> add_copied_return node path loc pname actuals
          |-> mark_copies_of_moved_sources path loc pname actuals )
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
