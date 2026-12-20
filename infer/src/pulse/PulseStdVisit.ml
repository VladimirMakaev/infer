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

let is_std_visit = function
  | Procname.C {c_name} -> (
    match QualifiedCppName.to_list c_name with
    | ["std"; name] ->
        String.equal (String.lsplit2 name ~on:'<' |> Option.value_map ~default:name ~f:fst) "visit"
    | _ ->
        false )
  | _ ->
      false


let is_variant =
  let dispatch =
    let open ProcnameDispatcher.TypName in
    make_dispatcher [-"std" &:: "variant" &--> ()]
  in
  fun name -> Option.is_some (dispatch () name)


let referenced (typ : Typ.t) =
  match typ.desc with
  | Tptr (referenced, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
      Some referenced
  | _ ->
      None


(** the alternatives of the variant that an argument of type [typ] refers to *)
let alternatives_of typ =
  match Option.map (referenced typ) ~f:(fun (typ : Typ.t) -> typ.desc) with
  | Some (Tstruct (CppClass {template_spec_info= Template {args= _ :: _ as args}} as name))
    when is_variant name ->
      List.map args ~f:(function Typ.TType typ -> Some typ | _ -> None) |> Option.all
  | _ ->
      None


(** the names and types of the parameters of a call operator other than [this] and the return slot
*)
let params_of (attrs : ProcAttributes.t) =
  match attrs.formals with
  | (this, _, _) :: params when Mangled.is_this this ->
      let params = List.map params ~f:(fun (name, typ, _) -> (name, typ)) in
      if attrs.has_added_return_param then List.drop_last params else Some params
  | _ ->
      None


(** the methods of a class and of its base classes, which an [overloaded{...}] visitor brings into
    scope: every declared method and every instantiation of a templated call operator; [None] if a
    class is missing from the type environment *)
let methods_in_scope tenv name =
  let open IOption.Let_syntax in
  let rec collect ((visited, all) as acc) name =
    if List.mem visited name ~equal:Typ.Name.equal then Some acc
    else
      let* {Struct.methods; supers} = Tenv.lookup tenv name in
      let all = List.fold methods ~init:all ~f:(fun all {Struct.name= method_} -> method_ :: all) in
      List.fold supers
        ~init:(Some (name :: visited, all))
        ~f:(fun acc super ->
          let* acc = acc in
          collect acc super )
  in
  let+ _, methods = collect ([], []) name in
  methods


(** a conversion function, such as one to a pointer to function, through which a call on the object
    may run instead of a call operator *)
let is_conversion_function procname =
  String.is_prefix (Procname.get_method procname) ~prefix:"operator "


(** whether binding the alternatives to the parameters of a call operator runs no code: a parameter
    of class type passed by value, which the frontend types as a reference without listing it among
    the reference formals, is constructed before the call and destroyed after it, which runs no code
    only if the class is trivially copyable *)
let binds_trivially tenv (attrs : ProcAttributes.t) =
  List.for_alli attrs.formals ~f:(fun index (_, (typ : Typ.t), _) ->
      List.mem attrs.reference_formals index ~equal:Int.equal
      ||
      match typ.desc with
      | Tptr ({desc= Tstruct name}, Pk_lvalue_reference) -> (
        match Tenv.lookup tenv name with
        | Some {Struct.class_info= Struct.ClassInfo.CppClassInfo {is_trivially_copyable}} ->
            is_trivially_copyable
        | _ ->
            false )
      | _ ->
          true )


(** bounds the number of call operators and of combinations of alternatives that a call can have *)
let max_cases = 64

(** whether each combination of alternatives has a call operator whose parameters are the
    alternatives up to references and qualifiers, as an instantiation of a template for the
    combination has: then the call operator that the combination calls is listed, even if it is the
    instantiation of a template *)
let covers operators alternatives =
  let count =
    List.fold alternatives ~init:1 ~f:(fun count alternatives ->
        if count > max_cases then count else count * List.length alternatives )
  in
  let matches (_, param) alternative =
    Typ.equal_ignore_quals (Option.value (referenced param) ~default:param) alternative
  in
  let rec covered combination = function
    | [] ->
        let combination = List.rev combination in
        List.exists operators ~f:(fun (_, _, params) ->
            List.for_all2_exn params combination ~f:matches )
    | alternatives :: rest ->
        List.for_all alternatives ~f:(fun alternative -> covered (alternative :: combination) rest)
  in
  count <= max_cases && covered [] alternatives


(** whether, on a path that returns, the procedure writes only constants into memory, creates no
    array element at a non-constant index, and shows nothing to unknown code: then the path lets no
    information out but those constants. A constant that is also a value of the pre-condition, such
    as an address that the path compares to a constant, is not one. *)
let writes_only_constants summary =
  let pre = (AbductiveDomain.Summary.get_pre summary).heap in
  let {BaseDomain.heap= post; attrs} = AbductiveDomain.Summary.get_post summary in
  let formula = AbductiveDomain.Summary.get_path_condition summary in
  let in_pre value =
    UnsafeMemory.exists
      (fun addr edges ->
        AbstractValue.equal addr value
        || UnsafeMemory.Edges.exists edges ~f:(fun (_, (target, _)) ->
            AbstractValue.equal target value ) )
      pre
  in
  let is_constant value = Formula.is_known_constant formula value && not (in_pre value) in
  let is_pre_edge addr access value =
    UnsafeMemory.find_edge_opt addr access pre
    |> Option.exists ~f:(fun (pre_value, _) -> AbstractValue.equal pre_value value)
  in
  UnsafeMemory.for_all
    (fun addr edges ->
      UnsafeMemory.Edges.for_all edges ~f:(fun (access, (value, _)) ->
          is_pre_edge addr access value
          ||
          match (access : UnsafeMemory.Access.t) with
          | Dereference ->
              is_constant value
          | ArrayAccess (_, index) ->
              is_constant index
          | FieldAccess _ ->
              true ) )
    post
  && not
       (UnsafeAttributes.fold
          (fun _ attrs found -> found || Option.is_some (Attributes.get_unknown_effect attrs))
          attrs false )


(** whether the summary covers every path of the procedure, which applies no other summary, and
    every path that returns writes only constants; a path that ends the program lets nothing out *)
let summary_writes_only_constants (summary : PulseSummary.t) =
  let pre_post_list = summary.main.pre_post_list in
  let non_disj = summary.main.non_disj in
  (not (NonDisjDomain.Summary.has_dropped_disjuncts non_disj))
  && Option.exists (NonDisjDomain.Summary.get_transitive_info_if_not_top non_disj)
       ~f:(fun (info : TransitiveInfo.t) ->
         TransitiveInfo.DirectCallee.Set.is_empty info.direct_callees )
  && List.exists pre_post_list ~f:(function
    | ExecutionDomain.ContinueProgram _ ->
        true
    | _ ->
        false )
  && List.for_all pre_post_list ~f:(fun (exec : ExecutionDomain.summary) ->
      match exec with
      | ContinueProgram summary ->
          SkippedCalls.is_empty (AbductiveDomain.Summary.get_skipped_calls summary)
          && Specialization.HeapPath.Map.is_empty
               (AbductiveDomain.Summary.heap_paths_that_need_dynamic_type_specialization summary)
          && writes_only_constants summary
      | ExceptionRaised _ ->
          false
      | Stopped _ ->
          true )


let returns_nothing (attrs : ProcAttributes.t) =
  (not attrs.has_added_return_param) && match attrs.ret_type.desc with Tvoid -> true | _ -> false


(** whether the procedure has no loop, whose later iterations its summary may miss, and never
    mentions its parameters [params], so that nothing that the alternatives hold can get out *)
let ignores_params_without_loops procname params =
  Procdesc.load procname
  |> Option.exists ~f:(fun proc_desc ->
      let params = List.map params ~f:(fun (name, _) -> Pvar.mk name procname) in
      let mentions_param (instr : Sil.instr) =
        match instr with
        | Metadata _ ->
            false
        | Load _ | Store _ | Prune _ | Call _ ->
            List.exists (Sil.exps_of_instr instr) ~f:(fun exp ->
                Sequence.exists (Exp.program_vars exp) ~f:(fun pvar ->
                    List.mem params pvar ~equal:Pvar.equal ) )
      in
      not
        (List.exists (Procdesc.get_nodes proc_desc) ~f:(fun node ->
             Procdesc.is_loop_head proc_desc node
             || Instrs.exists (Procdesc.Node.get_instrs node) ~f:mentions_param ) ) )


let visitor_keeps_nothing {InterproceduralAnalysis.tenv; analyze_dependency} callee =
  let open IOption.Let_syntax in
  (let* (attrs : ProcAttributes.t) = IRAttributes.load callee in
   let* (visitor_typ : Typ.t), variant_typs =
     match List.map attrs.formals ~f:(fun (_, typ, _) -> typ) with
     | visitor :: variants ->
         Some (visitor, variants)
     | [] ->
         None
   in
   let* variant_typs =
     if attrs.has_added_return_param then List.drop_last variant_typs else Some variant_typs
   in
   let* visitor =
     match visitor_typ.desc with Tptr ({desc= Tstruct name}, _) -> Some name | _ -> None
   in
   let* alternatives = List.map variant_typs ~f:alternatives_of |> Option.all in
   let* methods = methods_in_scope tenv visitor in
   (* overload resolution may select any of them, so none is left out: a call operator that cannot
      be inspected, or whose arity differs from that of the call, as with default arguments, keeps
      the call opaque, and so does any conversion function *)
   let* () = Option.some_if (not (List.exists methods ~f:is_conversion_function)) () in
   let* operators =
     List.filter methods ~f:Procname.is_cpp_call_operator
     |> List.map ~f:(fun operator ->
         let* attrs = IRAttributes.load operator in
         let* params = params_of attrs in
         Option.some_if
           (Int.equal (List.length params) (List.length alternatives))
           (operator, attrs, params) )
     |> Option.all
   in
   Option.some_if
     ( (not (List.is_empty operators))
     && List.length operators <= max_cases
     && List.for_all operators ~f:(fun (_, attrs, _) ->
         returns_nothing attrs && binds_trivially tenv attrs )
     && covers operators alternatives
     && List.for_all operators ~f:(fun (operator, _, params) ->
         ignores_params_without_loops operator params )
     && List.for_all operators ~f:(fun (operator, _, _) ->
         Result.ok (analyze_dependency operator) |> Option.exists ~f:summary_writes_only_constants )
     )
     () )
  |> Option.is_some


let keeps_nothing analysis_data callee =
  is_std_visit callee
  &&
  (* like the on-demand analysis of a callee, the work on the call operators is not charged to the
     time budget of the caller, which would otherwise reach fewer of its own findings *)
  let timer = Timer.suspend () in
  Exn.protect
    ~f:(fun () -> visitor_keeps_nothing analysis_data callee)
    ~finally:(fun () -> Timer.resume timer)
