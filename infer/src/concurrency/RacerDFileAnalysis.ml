(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module AccessExpression = HilExp.AccessExpression
module F = Format
module MF = MarkupFormatter

let describe_exp = MF.wrap_monospaced RacerDDomain.pp_exp

let describe_pname = MF.wrap_monospaced (Procname.pp_simplified_string ~withclass:true)

let pp_access fmt (t : RacerDDomain.AccessSnapshot.t) =
  match t.elem.access with
  | Read {exp} | Write {exp} ->
      describe_exp fmt exp
  | ContainerRead {exp; pname} | ContainerWrite {exp; pname} ->
      F.fprintf fmt "container %a via call to %a" describe_exp exp describe_pname pname
  | InterfaceCall _ as access ->
      RacerDDomain.Access.pp fmt access


type reported_access =
  { threads: RacerDDomain.ThreadsDomain.t
  ; snapshot: RacerDDomain.AccessSnapshot.t
  ; tenv: Tenv.t
  ; procname: Procname.t }

(* the accesses come in an order that involves the mangled names of callees, which differ between
   standard libraries, so deduplication goes by source position instead *)
type rank = (int * int * string) list [@@deriving compare]

(** The source positions from the method down to the access, the last one with the callee. *)
let rank {snapshot} =
  let name pname = Procname.to_simplified_string ~withclass:true pname in
  let callee =
    match snapshot.elem.access with
    | ContainerRead {pname} | ContainerWrite {pname} | InterfaceCall {pname} ->
        name pname
    | Read _ | Write _ ->
        ""
  in
  List.map snapshot.trace ~f:(fun call_site ->
      let {Location.line; col; _} = CallSite.loc call_site in
      (line, col, name (CallSite.pname call_site)) )
  @ [(snapshot.loc.line, snapshot.loc.col, callee)]


let sort_by_rank accesses =
  List.map accesses ~f:(fun access -> (rank access, access))
  |> List.stable_sort ~compare:(fun (rank1, _) (rank2, _) -> compare_rank rank1 rank2)
  |> List.map ~f:snd


module ReportedSet : sig
  (** Type for deduplicating and storing reports. *)
  type t

  val reset : t -> t
  (** Reset recorded call sites, writes and reads for the next access path, while maintaining the
      same [IssueLog.t]. *)

  val empty_of_issue_log : IssueLog.t -> t
  (** Create a set of reports containing the given [IssueLog.t] but otherwise having no records of
      previous reports. *)

  val to_issue_log : t -> IssueLog.t
  (** Recover deduplicated [IssueLog.t] from [t]. *)

  val deduplicate :
    f:(reported_access -> IssueLog.t -> IssueLog.t) -> guardedby:bool -> reported_access -> t -> t
  (** Deduplicate [f], keeping the first of the accesses met, so pass them in the order of
      [sort_by_rank]. Whatever the value of [Config.deduplicate], container accesses of the same
      kind on the same line of a method are reported once per location. *)
end = struct
  module ContainerLine = struct
    type t = {procname: Procname.t; line: int; is_write: bool; guardedby: bool} [@@deriving compare]
  end

  module ContainerLineSet = Stdlib.Set.Make (ContainerLine)

  type reported_set =
    { sites: CallSite.Set.t
    ; writes: Procname.Set.t
    ; reads: Procname.Set.t
    ; unannotated_calls: Procname.Set.t
    ; container_lines: ContainerLineSet.t }

  let empty_reported_set =
    { sites= CallSite.Set.empty
    ; reads= Procname.Set.empty
    ; writes= Procname.Set.empty
    ; unannotated_calls= Procname.Set.empty
    ; container_lines= ContainerLineSet.empty }


  type t = reported_set * IssueLog.t

  let empty_of_issue_log issue_log = (empty_reported_set, issue_log)

  let to_issue_log = snd

  let reset (reported_set, issue_log) =
    ( { reported_set with
        sites= CallSite.Set.empty
      ; writes= Procname.Set.empty
      ; reads= Procname.Set.empty
      ; container_lines= ContainerLineSet.empty }
    , issue_log )


  (* calls such as [begin] and [end] on one line differ only by the callee in the message *)
  let container_line ~guardedby {snapshot; procname} =
    match snapshot.elem.access with
    | ContainerRead _ | ContainerWrite _ ->
        let line = (RacerDDomain.AccessSnapshot.get_loc snapshot).line in
        Some
          { ContainerLine.procname
          ; line
          ; is_write= RacerDDomain.AccessSnapshot.is_write snapshot
          ; guardedby }
    | Read _ | Write _ | InterfaceCall _ ->
        None


  let is_duplicate {snapshot; procname} (reported_set, _) =
    let call_site = CallSite.make procname (RacerDDomain.AccessSnapshot.get_loc snapshot) in
    CallSite.Set.mem call_site reported_set.sites
    ||
    match snapshot.elem.access with
    | Write _ | ContainerWrite _ ->
        Procname.Set.mem procname reported_set.writes
    | Read _ | ContainerRead _ ->
        Procname.Set.mem procname reported_set.reads
    | InterfaceCall _ ->
        Procname.Set.mem procname reported_set.unannotated_calls


  let update {snapshot; procname} (reported_set, issue_log) =
    let call_site = CallSite.make procname (RacerDDomain.AccessSnapshot.get_loc snapshot) in
    let sites = CallSite.Set.add call_site reported_set.sites in
    let reported_set = {reported_set with sites} in
    let reported_set =
      match snapshot.elem.access with
      | Write _ | ContainerWrite _ ->
          {reported_set with writes= Procname.Set.add procname reported_set.writes}
      | Read _ | ContainerRead _ ->
          {reported_set with reads= Procname.Set.add procname reported_set.reads}
      | InterfaceCall _ ->
          { reported_set with
            unannotated_calls= Procname.Set.add procname reported_set.unannotated_calls }
    in
    (reported_set, issue_log)


  let deduplicate ~f ~guardedby reported_access ((reported_set, issue_log) as acc) =
    let container_line = container_line ~guardedby reported_access in
    if
      Option.exists container_line ~f:(fun key ->
          ContainerLineSet.mem key reported_set.container_lines )
      || (Config.deduplicate && is_duplicate reported_access acc)
    then acc
    else
      let container_lines =
        Option.fold container_line ~init:reported_set.container_lines ~f:(fun lines key ->
            ContainerLineSet.add key lines )
      in
      update reported_access ({reported_set with container_lines}, f reported_access issue_log)
end

module PathModuloThis : Stdlib.Map.OrderedType with type t = AccessPath.t = struct
  type t = AccessPath.t

  type var_ = Var.t

  let compare_var_ = Var.compare_modulo_this

  (* like [AccessPath.compare], ignore the base type: [this] is [C const *] in const methods *)
  let compare = [%compare: (var_ * (Typ.t[@ignore])) * AccessPath.access list]
end

(** Map containing reported accesses, which groups them in lists, by abstract location. The
    equivalence relation used for grouping them is equality of access paths. This is slightly
    complicated because local variables contain the pname of the function declaring them. Here we
    want a purely name-based comparison, and in particular that [this == this] regardless the method
    declaring it. Hence the redefined comparison functions. *)
module ReportMap : sig
  type t

  val empty : t

  val add : reported_access -> t -> t

  val fold : (reported_access list -> 'a -> 'a) -> t -> 'a -> 'a

  val filter_container_accesses : (PathModuloThis.t -> bool) -> t -> t
end = struct
  module Key = struct
    type t = Location of PathModuloThis.t | Container of PathModuloThis.t | Call of Procname.t
    [@@deriving compare]

    let of_access (access : RacerDDomain.Access.t) =
      match access with
      | Read {exp} | Write {exp} ->
          Location (AccessExpression.to_access_path exp)
      | ContainerRead {exp} | ContainerWrite {exp} ->
          Container (AccessExpression.to_access_path exp)
      | InterfaceCall {pname} ->
          Call pname
  end

  module M = Stdlib.Map.Make (Key)

  type t = reported_access list M.t

  let empty = M.empty

  let add (rep : reported_access) map =
    let access = rep.snapshot.elem.access in
    let k = Key.of_access access in
    M.update k (function None -> Some [rep] | Some reps -> Some (rep :: reps)) map


  let filter_container_accesses f map =
    M.filter (fun k _ -> match k with Container p -> f p | _ -> true) map


  let fold f map a =
    let f _ v acc = f v acc in
    M.fold f map a
end

let should_report_guardedby_violation classname ({snapshot; tenv; procname} : reported_access) =
  let is_uitthread param =
    match String.lowercase param with
    | "ui thread" | "ui-thread" | "ui_thread" | "uithread" ->
        true
    | _ ->
        false
  in
  let field_is_annotated_guardedby field_name {Struct.name= f; annot= a} =
    Fieldname.equal f field_name
    && List.exists a ~f:(fun (annot : Annot.t) ->
        Annotations.annot_ends_with annot Annotations.guarded_by
        &&
        match annot.parameters with
        | [param] ->
            not (Annot.has_matching_str_value ~pred:is_uitthread param.value)
        | _ ->
            false )
  in
  (not (RacerDDomain.LockDomain.is_locked snapshot.elem.lock))
  && RacerDDomain.AccessSnapshot.is_write snapshot
  && (Procname.is_java procname || Procname.is_c_method procname)
  &&
  (* restrict check to access paths of length one *)
  match
    RacerDDomain.Access.get_access_exp snapshot.elem.access
    |> AccessExpression.to_accesses
    |> fun (base, accesses) -> (base, List.filter accesses ~f:MemoryAccess.is_field_or_array_access)
  with
  | AccessExpression.Base (_, base_type), [MemoryAccess.FieldAccess field_name] -> (
    match base_type.desc with
    | Tstruct base_name | Tptr ({desc= Tstruct base_name}, _) ->
        (* is the base class a subclass of the one containing the GuardedBy annotation? *)
        PatternMatch.is_subtype tenv base_name classname
        && Tenv.lookup tenv base_name
           |> Option.exists ~f:(fun ({fields; statics} : Struct.t) ->
               let f fld = field_is_annotated_guardedby field_name fld in
               List.exists fields ~f || List.exists statics ~f )
    | _ ->
        false )
  | _ ->
      false


type report_kind =
  | GuardedByViolation
  | WriteWriteRace of RacerDDomain.AccessSnapshot.t option
      (** one of conflicting access, if there are any *)
  | ReadWriteRace of RacerDDomain.AccessSnapshot.t  (** one of several conflicting accesses *)
  | UnannotatedInterface

let make_trace ~report_kind original_exp =
  let open RacerDDomain in
  let loc_trace_of_path path = AccessSnapshot.make_loc_trace path in
  let original_trace = loc_trace_of_path original_exp in
  let get_end_loc trace = Option.map (List.last trace) ~f:(function {Errlog.lt_loc} -> lt_loc) in
  let original_end = get_end_loc original_trace in
  let make_with_conflicts conflict_sink original_trace ~label1 ~label2 =
    (* create a trace for one of the conflicts and append it to the trace for the original sink *)
    let conflict_trace = loc_trace_of_path conflict_sink in
    let conflict_end = get_end_loc conflict_trace in
    ( Errlog.concat_traces [(label1, original_trace); (label2, conflict_trace)]
    , original_end
    , conflict_end )
  in
  match report_kind with
  | ReadWriteRace conflict ->
      make_with_conflicts conflict original_trace ~label1:"<Read trace>" ~label2:"<Write trace>"
  | WriteWriteRace (Some conflict) ->
      make_with_conflicts conflict original_trace ~label1:"<Write on unknown thread>"
        ~label2:"<Write on background thread>"
  | GuardedByViolation | WriteWriteRace None | UnannotatedInterface ->
      (original_trace, original_end, None)


(** Explain why we are reporting this access, in Java *)
let get_reporting_explanation_java report_kind tenv pname thread =
  (* best explanation is always that the current class or method is annotated thread-safe. try for
     that first. *)
  let annotation_explanation_opt =
    if RacerDModels.is_thread_safe_method pname tenv then
      Some
        (F.asprintf
           "@\n Reporting because current method is annotated %a or overrides an annotated method."
           MF.pp_monospaced "@ThreadSafe" )
    else
      match RacerDModels.get_litho_explanation tenv pname with
      | Some _ as expl_opt ->
          expl_opt
      | None -> (
        match RacerDModels.get_current_class_and_threadsafe_superclasses tenv pname with
        | Some (current_class, (thread_safe_class :: _ as thread_safe_annotated_classes)) ->
            Some
              ( if List.mem ~equal:Typ.Name.equal thread_safe_annotated_classes current_class then
                  F.asprintf "@\n Reporting because the current class is annotated %a"
                    MF.pp_monospaced "@ThreadSafe"
                else
                  F.asprintf "@\n Reporting because a superclass %a is annotated %a"
                    (MF.wrap_monospaced Typ.Name.pp) thread_safe_class MF.pp_monospaced
                    "@ThreadSafe" )
        | _ ->
            None )
  in
  let issue_type, explanation =
    match (report_kind, annotation_explanation_opt) with
    | GuardedByViolation, _ ->
        ( IssueType.guardedby_violation
        , F.asprintf "@\n Reporting because field is annotated %a" MF.pp_monospaced "@GuardedBy" )
    | UnannotatedInterface, Some threadsafe_explanation ->
        (IssueType.interface_not_thread_safe, F.asprintf "%s." threadsafe_explanation)
    | UnannotatedInterface, None ->
        Logging.die InternalError
          "Reporting non-threadsafe interface call, but can't find a @ThreadSafe annotation"
    | _, Some threadsafe_explanation when RacerDDomain.ThreadsDomain.is_any thread ->
        ( IssueType.thread_safety_violation
        , F.asprintf
            "%s, so we assume that this method can run in parallel with other non-private methods \
             in the class (including itself)."
            threadsafe_explanation )
    | _, Some threadsafe_explanation ->
        ( IssueType.thread_safety_violation
        , F.asprintf
            "%s. Although this access is not known to run on a background thread, it may happen in \
             parallel with another access that does."
            threadsafe_explanation )
    | _, None ->
        (* failed to explain based on @ThreadSafe annotation; have to justify using background thread *)
        if RacerDDomain.ThreadsDomain.is_any thread then
          ( IssueType.thread_safety_violation
          , F.asprintf "@\n Reporting because this access may occur on a background thread." )
        else
          ( IssueType.thread_safety_violation
          , F.asprintf
              "@\n\
              \ Reporting because another access to the same memory occurs on a background thread, \
               although this access may not." )
  in
  (issue_type, explanation)


(** Explain why we are reporting this access, in C++ *)
let get_reporting_explanation_cpp = function
  | GuardedByViolation ->
      ( IssueType.guardedby_violation
      , F.asprintf "@\n Reporting because field is annotated %a" MF.pp_monospaced "guarded_by" )
  | WriteWriteRace _ | ReadWriteRace _ | UnannotatedInterface ->
      (IssueType.lock_consistency_violation, "")


(** Explain why we are reporting this access *)
let get_reporting_explanation report_kind tenv pname thread =
  if Procname.is_java pname || Procname.is_csharp pname then
    get_reporting_explanation_java report_kind tenv pname thread
  else get_reporting_explanation_cpp report_kind


(** The field a reported access touches, as structured data rather than only as text inside the
    qualifier. Consumers that group reports by field (one message per declaring class and field)
    would otherwise have to parse the message, which the qualifier is not a stable interface for.

    [None] when there is no single field to name: an [InterfaceCall] has none, and an access rooted
    at a local or a bare array element has none either. *)
let make_racerd_access_extra (snapshot : RacerDDomain.AccessSnapshot.t) =
  let open RacerDDomain in
  let kind_opt =
    match snapshot.elem.access with
    | Access.Read _ ->
        Some "read"
    | Access.Write _ ->
        Some "write"
    | Access.ContainerRead _ ->
        Some "container_read"
    | Access.ContainerWrite _ ->
        Some "container_write"
    | Access.InterfaceCall _ ->
        None
  in
  (* the outermost field of the expression is the one that is accessed: for [this.mgr.state] that
     is [state], declared in [mgr]'s class, not [mgr] declared in [this]'s class *)
  let rec accessed_field (exp : AccessExpression.t) =
    match exp with
    | FieldOffset (_, fieldname) ->
        Some fieldname
    | ArrayOffset (exp, _, _) | AddressOf exp | Dereference exp ->
        accessed_field exp
    | Base _ ->
        None
  in
  let exp = Access.get_access_exp snapshot.elem.access in
  match (kind_opt, accessed_field exp) with
  | Some kind, Some fieldname ->
      Some
        { Jsonbug_t.field_class= Fieldname.get_class_name fieldname |> Typ.Name.name
        ; field_name= Fieldname.get_field_name fieldname
        ; access_path= F.asprintf "%a" pp_exp exp
        ; kind
        ; lock_held= LockDomain.is_locked snapshot.elem.lock
        ; thread=
            ( match snapshot.elem.thread with
            | ThreadsDomain.NoThread ->
                "no_thread"
            | ThreadsDomain.AnyThreadButSelf ->
                "any_but_self"
            | ThreadsDomain.AnyThread ->
                "any" )
        ; related_accesses= None }
  | _, _ ->
      None


let make_extras snapshot =
  match make_racerd_access_extra snapshot with
  | None ->
      None
  | Some _ as racerd_access ->
      Some
        { Jsonbug_t.cost_polynomial= None
        ; cost_degree= None
        ; copy_type= None
        ; config_usage_extra= None
        ; taint_extra= None
        ; racerd_access
        ; may_depend_on_an_unknown_value= None
        ; reachable_from= None
        ; transitive_callees= []
        ; transitive_missed_captures= [] }


let log_issue current_pname ~issue_log ~loc ~ltr ~access ?extras issue_type error_message =
  Reporting.log_issue_external current_pname ~issue_log ~loc ~ltr ~access ?extras issue_type
    error_message


let report_thread_safety_violation ~make_description ~report_kind
    ({threads; snapshot; tenv; procname= pname} : reported_access) issue_log =
  let open RacerDDomain in
  let final_pname = List.last snapshot.trace |> Option.value_map ~default:pname ~f:CallSite.pname in
  let final_sink_site = CallSite.make final_pname snapshot.loc in
  let initial_sink_site = CallSite.make pname (AccessSnapshot.get_loc snapshot) in
  let loc = CallSite.loc initial_sink_site in
  let ltr, original_end, conflict_end = make_trace ~report_kind snapshot in
  (* what the potential bug is *)
  let description = make_description pname final_sink_site initial_sink_site snapshot in
  (* why we are reporting it *)
  let issue_type, explanation = get_reporting_explanation report_kind tenv pname threads in
  let error_message = F.sprintf "%s%s" description explanation in
  let end_locs = Option.to_list original_end @ Option.to_list conflict_end in
  let access = IssueAuxData.encode end_locs in
  let extras = make_extras snapshot in
  log_issue pname ~issue_log ~loc ~ltr ~access ?extras RacerD issue_type error_message


let report_unannotated_interface_violation reported_pname reported_access issue_log =
  match reported_pname with
  | Procname.Java java_pname ->
      let class_name = Procname.Java.get_class_name java_pname in
      let make_description _ _ _ _ =
        F.asprintf
          "Unprotected call to method %a of un-annotated interface %a. Consider annotating the \
           interface with %a or adding a lock."
          describe_pname reported_pname MF.pp_monospaced class_name MF.pp_monospaced "@ThreadSafe"
      in
      report_thread_safety_violation ~make_description ~report_kind:UnannotatedInterface
        reported_access issue_log
  | _ ->
      (* skip reporting on C++ *)
      issue_log


let report_thread_safety_violation ~acc ~make_description ~report_kind reported_access =
  let guardedby = match report_kind with GuardedByViolation -> true | _ -> false in
  ReportedSet.deduplicate
    ~f:(report_thread_safety_violation ~make_description ~report_kind)
    ~guardedby reported_access acc


let report_unannotated_interface_violation ~acc reported_pname reported_access =
  ReportedSet.deduplicate reported_access acc ~guardedby:false
    ~f:(report_unannotated_interface_violation reported_pname)


let make_read_write_race_description ~read_is_sync (conflict : reported_access) pname
    final_sink_site initial_sink_site final_sink =
  let pp_conflict fmt {procname} =
    F.pp_print_string fmt (Procname.to_simplified_string ~withclass:true procname)
  in
  Format.asprintf
    "Read/Write race. Non-private method %a%s reads%s from %a, which races with the%s write in \
     method %a."
    describe_pname pname
    (if CallSite.equal final_sink_site initial_sink_site then "" else " indirectly")
    (if read_is_sync then " with synchronization" else " without synchronization")
    pp_access final_sink
    (if read_is_sync then " unsynchronized" else "")
    (MF.wrap_monospaced pp_conflict) conflict


let make_guardedby_violation_description pname final_sink_site initial_sink_site final_sink =
  Format.asprintf
    "GuardedBy violation. Non-private method %a%s accesses %a outside of synchronization."
    describe_pname pname
    (if CallSite.equal final_sink_site initial_sink_site then "" else " indirectly")
    pp_access final_sink


let make_unprotected_write_description pname final_sink_site initial_sink_site final_sink =
  Format.asprintf "Unprotected write. Non-private method %a%s %s %a outside of synchronization."
    describe_pname pname
    (if CallSite.equal final_sink_site initial_sink_site then "" else " indirectly")
    ( if RacerDDomain.AccessSnapshot.is_container_write final_sink then "mutates"
      else "writes to field" )
    pp_access final_sink


let report_on_write_java_csharp accesses acc (reported_access : reported_access) =
  let open RacerDDomain in
  let conflict =
    if ThreadsDomain.is_any reported_access.threads then
      (* unprotected write in method that may run in parallel with itself. warn *)
      None
    else
      (* unprotected write, but not on a method that may run in parallel with itself
         (i.e., not a self race). find accesses on a background thread this access might
         conflict with and report them *)
      List.find_map accesses ~f:(fun {snapshot= other_snapshot; threads= other_threads} ->
          if AccessSnapshot.is_write other_snapshot && ThreadsDomain.is_any other_threads then
            Some other_snapshot
          else None )
  in
  if
    AccessSnapshot.is_unprotected reported_access.snapshot
    && (Option.is_some conflict || ThreadsDomain.is_any reported_access.threads)
  then
    report_thread_safety_violation ~acc ~make_description:make_unprotected_write_description
      ~report_kind:(WriteWriteRace conflict) reported_access
  else acc


(** unprotected read. report all writes as conflicts for java/csharp. *)
let report_on_unprotected_read_java_csharp accesses acc (reported_access : reported_access) =
  let open RacerDDomain in
  let is_conflict {snapshot; threads= other_threads} =
    AccessSnapshot.is_write snapshot
    && (ThreadsDomain.is_any reported_access.threads || ThreadsDomain.is_any other_threads)
  in
  List.find ~f:is_conflict accesses
  |> Option.value_map ~default:acc ~f:(fun conflict ->
      let make_description = make_read_write_race_description ~read_is_sync:false conflict in
      let report_kind = ReadWriteRace conflict.snapshot in
      report_thread_safety_violation ~acc ~make_description ~report_kind reported_access )


(** protected read. report unprotected writes and opposite protected writes as conflicts *)
let report_on_protected_read_java_csharp accesses acc (reported_access : reported_access) =
  let open RacerDDomain in
  let can_conflict (snapshot1 : AccessSnapshot.t) (snapshot2 : AccessSnapshot.t) =
    if LockDomain.is_locked snapshot1.elem.lock && LockDomain.is_locked snapshot2.elem.lock then
      false
    else ThreadsDomain.can_conflict snapshot1.elem.thread snapshot2.elem.thread
  in
  let is_conflict {snapshot= other_snapshot; threads= other_threads} =
    if AccessSnapshot.is_unprotected other_snapshot then
      AccessSnapshot.is_write other_snapshot && ThreadsDomain.is_any other_threads
    else
      AccessSnapshot.is_write other_snapshot && can_conflict reported_access.snapshot other_snapshot
  in
  List.find accesses ~f:is_conflict
  |> Option.value_map ~default:acc ~f:(fun conflict ->
      (* protected read with conflicting unprotected write(s). warn. *)
      let make_description = make_read_write_race_description ~read_is_sync:true conflict in
      let report_kind = ReadWriteRace conflict.snapshot in
      report_thread_safety_violation ~acc ~make_description ~report_kind reported_access )


(** main reporting hook for Java & C# *)
let report_unsafe_access_java_csharp accesses acc
    ({snapshot; threads; tenv; procname= pname} as reported_access) =
  let open RacerDDomain in
  let open RacerDModels in
  match snapshot.elem.access with
  | InterfaceCall {pname= reported_pname}
    when AccessSnapshot.is_unprotected snapshot
         && ThreadsDomain.is_any threads && is_marked_thread_safe pname tenv ->
      (* un-annotated interface call + no lock in method marked thread-safe. warn *)
      report_unannotated_interface_violation ~acc reported_pname reported_access
  | InterfaceCall _ ->
      acc
  | Write _ | ContainerWrite _ ->
      report_on_write_java_csharp accesses acc reported_access
  | (Read _ | ContainerRead _) when AccessSnapshot.is_unprotected snapshot ->
      report_on_unprotected_read_java_csharp accesses acc reported_access
  | Read _ | ContainerRead _ ->
      report_on_protected_read_java_csharp accesses acc reported_access


(** main reporting hook for C langs *)
let report_unsafe_access_objc_cpp accesses acc ({snapshot; procname} as reported_access) =
  let open RacerDDomain in
  let receiver_index =
    (* the clang frontend names a C++ instance method's receiver [this] and passes it first *)
    Attributes.load procname
    |> Option.bind ~f:(fun {ProcAttributes.formals} -> List.hd formals)
    |> Option.bind ~f:(fun (name, _, _) ->
        if String.equal (Mangled.to_string name) "this" then Some 0 else None )
  in
  if AccessSnapshot.is_conditionally_owned_excluding ~receiver_index snapshot then
    (* the access is to a formal the caller owns unless it shares it: in C++ this covers both a
       by-value class parameter, which the frontend passes by reference so it is indistinguishable
       here from a real reference, and a genuine out-parameter. Either way the callee holds the
       only handle unless some caller passes a shared object, and that caller is where the
       precondition is resolved and the race reported. Accusing the callee reports every such
       method whether or not anything is shared. *)
    acc
  else
    match snapshot.elem.access with
    | InterfaceCall _ | Write _ | ContainerWrite _ ->
        (* Do not report unprotected writes for ObjC_Cpp *)
        acc
    | (Read _ | ContainerRead _) when AccessSnapshot.is_unprotected snapshot ->
        (* unprotected read. for c++ filter out unprotected writes *)
        let is_conflict {snapshot} =
          AccessSnapshot.is_write snapshot && not (AccessSnapshot.is_unprotected snapshot)
        in
        List.find ~f:is_conflict accesses
        |> Option.value_map ~default:acc ~f:(fun conflict ->
            let make_description = make_read_write_race_description ~read_is_sync:false conflict in
            let report_kind = ReadWriteRace conflict.snapshot in
            report_thread_safety_violation ~acc ~make_description ~report_kind reported_access )
    | Read _ | ContainerRead _ ->
        (* Do not report protected reads for ObjC_Cpp *)
        acc


(** report hook dispatching to language specific functions *)
let report_unsafe_access accesses acc ({procname} as reported_access) =
  match (procname : Procname.t) with
  | Java _ | CSharp _ ->
      report_unsafe_access_java_csharp accesses acc reported_access
  | ObjC_Cpp _ ->
      report_unsafe_access_objc_cpp accesses acc reported_access
  | _ ->
      acc


(** Report accesses that may race with each other.

    Principles for race reporting.

    Two accesses are excluded if they are both protected by the same lock or are known to be on the
    same thread. Otherwise they are in conflict. We want to report conflicting accesses one of which
    is a write.

    To cut down on duplication noise we don't always report at both sites (line numbers) involved in
    a race.

    \-- If a protected access races with an unprotected one, we don't report the protected but we do
    report the unprotected one (and we point to the protected from the unprotected one). This way
    the report is at the line number in a race-pair where the programmer should take action.

    \-- Similarly, if a threaded and unthreaded (not known to be threaded) access race, we report at
    the unthreaded site.

    Also, we avoid reporting multiple races at the same line (which can happen a lot in an
    interprocedural scenario) or multiple accesses to the same field in a single method, expecting
    that the programmer already gets signal from one report. To report all the races with separate
    warnings leads to a lot of noise. But note, we never suppress all the potential issues in a
    class: if we don't report any races, it means we didn't find any.

    The above is tempered at the moment by abstractions of "same lock" and "same thread": we are
    currently not distinguishing different locks, and are treating "known to be confined to a
    thread" as if "known to be confined to UI thread". *)
let report_unsafe_accesses ~issue_log classname aggregated_access_map =
  let open RacerDDomain in
  let report_accesses_on_location ~sorted reportable_accesses init =
    (* Don't report on location if all accesses are on non-concurrent contexts *)
    if
      List.for_all reportable_accesses ~f:(fun ({threads} : reported_access) ->
          ThreadsDomain.is_any threads |> not )
    then init
    else List.fold sorted ~init ~f:(report_unsafe_access reportable_accesses)
  in
  let report_guardedby_violations_on_location sorted init =
    if Config.racerd_guardedby then
      List.fold sorted ~init ~f:(fun acc r ->
          if should_report_guardedby_violation classname r then
            report_thread_safety_violation ~acc ~report_kind:GuardedByViolation
              ~make_description:make_guardedby_violation_description r
          else acc )
    else init
  in
  let report grouped_accesses acc =
    (* Select each access path independently so that every racy field is retained. Repeated reads
       or writes of that field in a method still collapse; the file-level pass combines the
       selected field reports at shared call sites. *)
    let sorted = sort_by_rank grouped_accesses in
    ReportedSet.reset acc
    |> report_guardedby_violations_on_location sorted
    |> report_accesses_on_location ~sorted grouped_accesses
  in
  ReportedSet.empty_of_issue_log issue_log
  |> ReportMap.fold report aggregated_access_map
  |> ReportedSet.to_issue_log


(** The properties a Java method could be the generated accessor of. A Kotlin property [clock]
    generates [getClock]/[setClock] over a field [clock]; a [Boolean] property [isReady] generates
    [isReady]/[setReady] over a field [isReady]. From a setter alone the two are indistinguishable,
    so both are offered.

    The name is not enough on its own: a production [isPrime(int)], [getClock(int)] or [setUp()] is
    named like an accessor but cannot be one. The signature a generated accessor must have is
    required first -- a getter takes no parameter and returns non-void, a setter takes exactly one
    and returns void -- which rules all three out whatever they are named. *)
let kotlin_properties_of_accessor java_pname =
  let method_name = Procname.Java.get_method java_pname in
  let takes_n_parameters n = Int.equal (List.length (Procname.Java.get_parameters java_pname)) n in
  let returns_void = Typ.is_void (Procname.Java.get_return_typ java_pname) in
  let has_getter_signature = takes_n_parameters 0 && not returns_void in
  let has_setter_signature = takes_n_parameters 1 && returns_void in
  if has_getter_signature && String.is_prefix method_name ~prefix:"is" then
    (* the getter of a [Boolean] property *)
    [method_name]
  else if has_setter_signature then
    match String.chop_prefix method_name ~prefix:"set" with
    | Some suffix when not (String.is_empty suffix) ->
        [String.uncapitalize suffix; "is" ^ suffix]
    | _ ->
        []
  else if has_getter_signature then
    match String.chop_prefix method_name ~prefix:"get" with
    | Some suffix when not (String.is_empty suffix) ->
        [String.uncapitalize suffix]
    | _ ->
        []
  else []


(** A Kotlin property's [@VisibleForTesting] does not reach its generated accessors, so the setter
    counted as a production write and every read of a test-only property raced with it. Where the
    annotation does land depends on the annotation's own targets: one that allows properties goes to
    a synthetic [<getter>$annotations] method, one that allows fields but not properties -- such as
    androidx's -- goes to the backing field. Neither is an accessor, and the two placements are
    mutually exclusive, so both are checked.

    The annotation describes the property's visibility, so it excuses both accessors, exactly as
    annotating the two Java methods would. It says nothing about the field: a production method
    touching the backing field directly is still reported, and so is any other property of the same
    class. *)
let is_kotlin_test_only_property_accessor tenv proc_name =
  match (proc_name : Procname.t) with
  | Java java_pname -> (
    match kotlin_properties_of_accessor java_pname with
    | [] ->
        false
    | property_names ->
        let synthetic_names =
          List.map property_names ~f:(fun property ->
              if String.is_prefix property ~prefix:"is" then property ^ "$annotations"
              else "get" ^ String.capitalize property ^ "$annotations" )
        in
        Tenv.lookup tenv (Procname.Java.get_class_type_name java_pname)
        |> Option.exists ~f:(fun ({annots; fields; methods} : Struct.t) ->
            (* Only a Kotlin class puts a property's annotation on the backing field. In Java the
               same annotation says the field itself is visible for testing and says nothing about
               a getter that happens to share its name, which stays a production method. *)
            Annotations.ia_ends_with annots "kotlin.Metadata"
            && List.exists fields ~f:(fun ({name; annot} : Struct.field) ->
                List.mem property_names (Fieldname.get_field_name name) ~equal:String.equal
                && Annotations.(ia_ends_with annot visibleForTesting) )
            (* the synthetic is found in the class rather than built from this name: it takes
                  no argument and returns void, so it shares no signature with either accessor *)
            || List.exists methods ~f:(fun tenv_method ->
                let synthetic = Struct.name_of_tenv_method tenv_method in
                List.mem synthetic_names (Procname.get_method synthetic) ~equal:String.equal
                && Attributes.load synthetic
                   |> Option.exists ~f:(fun attrs ->
                       Annotations.(attrs_return_annot_ends_with attrs visibleForTesting) ) ) ) )
  | _ ->
      false


let should_report_on_proc proc_name =
  Attributes.load proc_name
  |> Option.exists ~f:(fun attrs ->
      let tenv = Exe_env.get_proc_tenv proc_name in
      let is_not_private = not ProcAttributes.(equal_access (get_access attrs) Private) in
      match (proc_name : Procname.t) with
      | CSharp _ ->
          is_not_private
      | Java java_pname ->
          (* return true if procedure is at an abstraction boundary or reporting has been explicitly
                requested via @ThreadSafe in java *)
          RacerDModels.is_thread_safe_method proc_name tenv
          || is_not_private
             && (not (Procname.Java.is_class_initializer java_pname))
             && (not (Procname.Java.is_autogen_method java_pname))
             && (not Annotations.(attrs_return_annot_ends_with attrs visibleForTesting))
             && not (is_kotlin_test_only_property_accessor tenv proc_name)
      | ObjC_Cpp _ when Procname.is_cpp_lambda proc_name ->
          (* do not report on lambdas; they are essentially private though do not appear as such *)
          false
      | ObjC_Cpp {kind= CPPMethod _ | CPPConstructor _ | CPPDestructor _} ->
          is_not_private
      | ObjC_Cpp {kind= ObjCClassMethod | ObjCInstanceMethod; class_name} ->
          Tenv.lookup tenv class_name
          |> Option.exists ~f:(fun {Struct.exported_objc_methods} ->
              List.mem ~equal:Procname.equal exported_objc_methods proc_name )
      | _ ->
          false )


let is_protected_cpp_method proc_name =
  match (proc_name : Procname.t) with
  | ObjC_Cpp {kind= CPPMethod _} ->
      Attributes.load proc_name
      |> Option.exists ~f:(fun attrs -> ProcAttributes.(equal_access (get_access attrs) Protected))
  | _ ->
      false


(** Which callees are worth an edge in the caller table. Deliberately the syntactic test and not
    {!is_protected_cpp_method}: deciding that a procedure is protected costs an attribute decode,
    and doing one per callee of the whole estate would put back the cost the table removes. The
    table is therefore wider than the rule needs, and the rule narrows it at lookup time. *)
let may_be_protected_cpp_method proc_name =
  match (proc_name : Procname.t) with ObjC_Cpp {kind= CPPMethod _} -> true | _ -> false


let build_caller_index () = CallerIndex.build ~keep_callee:may_be_protected_cpp_method ()

(** [callee -> the procedures that call it], for the callees given. An indexed lookup in the table
    built once before the analysis, falling back to one pass over the call edges recorded at capture
    when there is no table -- an older results directory, or a run that skipped the build. The
    fallback answers from the same rows, only slower, so a missing table costs time and never an
    answer.

    In the fallback the callee filter is given to the scan rather than applied to its results, so
    that the rows calling none of them, which are nearly all of them, cost one call-edge decode and
    no attribute decode.

    A self-call is left out: a method cannot be the caller that establishes its own precondition. *)
let callers_of callees =
  let scan () =
    Stats.incr_racerd_caller_table_scans () ;
    let calls_one_of_them = List.exists ~f:(fun callee -> Procname.Set.mem callee callees) in
    let callers = ref Procname.Map.empty in
    Attributes.iter_procs_and_callees ~filter_callees:calls_one_of_them
      (fun caller callees_of_caller ->
        List.iter callees_of_caller ~f:(fun callee ->
            if Procname.Set.mem callee callees && not (Procname.equal caller callee) then
              callers :=
                Procname.Map.update callee
                  (fun callers -> Some (caller :: Option.value callers ~default:[]))
                  !callers ) ) ;
    !callers
  in
  if Config.racerd_caller_index then
    match CallerIndex.callers_of callees with Some callers -> callers | None -> scan ()
  else scan ()


(** The transitive caller map over the recorded call edges, starting from [seed]. A round only asks
    about the protected C++ callers found in the previous one, so the number of rounds is the depth
    of the protected-helper chains rather than anything to do with the size of the estate. With the
    caller table a round costs one lookup per method it asks about; without it, a round is a scan of
    every captured procedure, which is what the table exists to stop. Memoised by [resolved]: a
    method whose callers have been looked up once is never queued again, so a cycle terminates.

    The credit rule is a question about a method's callers, and those callers' own credit, so it
    cannot be answered from one file's summaries. This is the global call graph the rule needs. *)
let transitive_callers_of seed =
  let rec loop frontier resolved acc =
    if Procname.Set.is_empty frontier then acc
    else
      let found = callers_of frontier in
      let resolved = Procname.Set.union resolved frontier in
      let acc = Procname.Map.fold Procname.Map.add found acc in
      let next =
        Procname.Map.fold
          (fun _ callers next ->
            List.fold callers ~init:next ~f:(fun next caller ->
                if (not (Procname.Set.mem caller resolved)) && is_protected_cpp_method caller then
                  Procname.Set.add caller next
                else next ) )
          found Procname.Set.empty
      in
      loop next resolved acc
  in
  loop seed Procname.Set.empty Procname.Map.empty


(** Whether a procedure certainly holds a lock at each of its calls, read from the procedure's own
    CFG, for a procedure that has guard objects.

    The lock count in [LockDomain] cannot answer this for a guard. [std::unique_lock::owns_lock] is
    modelled as a try-lock, and the condition-variable waits of libc++ check it, so every wait adds
    an acquisition that the guard's destructor does not cancel: the count stays positive after the
    guard's scope has closed.

    A forward must-analysis that only claims "nothing is held" when it can prove it. The state maps
    each lock held on every path to who may hold it -- a local guard object, a raw [lock()], or
    something not tracked -- and each guard to the locks it manages; a join keeps the locks held on
    both sides, and remembers that something is held when both sides hold different locks. Any
    acquisition counts, and one that cannot be placed counts as a lock held from then on: a callee
    whose summary leaves a lock held, a guard or mutex that cannot be named exactly, a call a guard
    is given to, other than a lock operation, a condition-variable wait (which returns with the lock
    held) or a helper that only asks whether the guard owns its lock. A lock is given up only where
    that is certain: [unlock()], destruction, a move out of or a move assignment over a local guard,
    and a raw unlock of the same non-recursive mutex, named without an array index or a pointer that
    could be rebound. [release()], [swap()] and a move into an object that is not a local guard hand
    the lock to a holder that never gives it up. An ownership query acquires nothing; the outcome of
    a try-lock acquires on the branch where it succeeded. A call that does not return ends its path.

    From any point where "nothing is held" could rest on a confusion it gives up, and the count is
    kept: where two locks may share a name -- an acquisition of a lock already held, or a lock named
    through an array index or through a pointer that may be rebound, a global or thread-local one
    included -- after a join of paths that held different locks, and after a call it cannot see into
    -- through a pointer, virtual, or to a callee with no summary -- that may take a lock: one given
    an object from which a lock is reachable by its type, or any such call in a procedure that locks
    a global mutex. *)
module GuardScopes : sig
  (** a reachable call, the variables each actual is rooted at, and whether a lock is held there *)
  type call = {actuals: Var.t list list; loc: Location.t; held: bool}

  val is_query_helper :
       callee_summary:(Procname.t -> RacerDDomain.summary option)
    -> Procname.t
    -> guard_positions:int list
    -> bool
  (** Whether the procedure only asks the guards it is passed at [guard_positions] whether they own
      their lock, and takes no lock otherwise: the lock its summary may leave held is then the
      inflated count of that question. *)

  val calls :
       tenv:Tenv.t
    -> callee_summary:(Procname.t -> RacerDDomain.summary option)
    -> is_query_helper:(Procname.t -> guard_positions:int list -> bool)
    -> Procdesc.t
    -> call list Procname.Map.t option
  (** The calls of the procedure by callee, or [None] when the procedure has no guard object, whose
      lock count then has no guard in it to be wrong about, or when it keeps the outcome of a
      try-lock or the address of a guard somewhere this analysis does not follow. *)
end = struct
  type call = {actuals: Var.t list list; loc: Location.t; held: bool}

  module Holder = struct
    type t = Guard of Pvar.t | Raw | Other [@@deriving compare, equal]
  end

  module Holders = Stdlib.Set.Make (Holder)

  (** a lock; one that cannot be named; or, after a join, whatever lock each side held *)
  module Key = struct
    type t = Lock of HilExp.AccessExpression.t | Unknown | Joined [@@deriving compare, equal]
  end

  module Keys = Stdlib.Set.Make (Key)
  module Held = Stdlib.Map.Make (Key)

  type state =
    { held: Holders.t Held.t
    ; manages: Keys.t Pvar.Map.t
    ; uncertain: bool
          (** whether "nothing is held" can no longer be trusted on this path: two locks may share a
              name, a lock was named inexactly, or a join merged paths that held different locks *)
    }

  let initial = {held= Held.empty; manages= Pvar.Map.empty; uncertain= false}

  let holders_of held =
    Held.fold (fun _ holders all -> Holders.union holders all) held Holders.empty


  let join s1 s2 =
    let common =
      Held.merge
        (fun _ h1 h2 ->
          match (h1, h2) with Some h1, Some h2 -> Some (Holders.union h1 h2) | _ -> None )
        s1.held s2.held
    in
    let only held other = Held.filter (fun key _ -> not (Held.mem key other)) held in
    let only1 = only s1.held s2.held and only2 = only s2.held s1.held in
    let held =
      if Held.is_empty only1 || Held.is_empty only2 then common
      else
        Held.update Joined
          (fun holders ->
            Some
              (Holders.union
                 (Option.value holders ~default:Holders.empty)
                 (Holders.union (holders_of only1) (holders_of only2)) ) )
          common
    in
    { held
    ; manages= Pvar.Map.union (fun _ k1 k2 -> Some (Keys.union k1 k2)) s1.manages s2.manages
    ; uncertain= s1.uncertain || s2.uncertain || not (Held.equal Holders.equal s1.held s2.held) }


  let equal_state s1 s2 =
    Held.equal Holders.equal s1.held s2.held
    && Pvar.Map.equal Keys.equal s1.manages s2.manages
    && Bool.equal s1.uncertain s2.uncertain


  type query = QueryGuard of Pvar.t | QueryLocks of Keys.t

  type event =
    | Observe of {callee: Procname.t; actuals: Var.t list list; loc: Location.t}
    | Construct of {guard: Pvar.t; locks: Keys.t; holds: bool}
    | Transfer of {dst: Pvar.t option; src: Pvar.t option; over: bool}
        (** a move from [src] into [dst]; [over]: a move assignment, which first gives up what [dst]
            holds. [None] is an object that is not a local guard. *)
    | Acquire of Pvar.t
    | Release of Pvar.t
    | Detach of Pvar.t list  (** the guards' locks go to a holder that never gives them up *)
    | RawAcquire of Key.t
    | RawRelease of Key.t
    | AddUnknown
    | Uncertain  (** a lock named inexactly, so that two locks may share the name *)
    | Branch of {query: query; success: bool}
    | Stop

  (* acquiring a lock already held, by the same holder or another, may be a second lock under the
     same name: two objects the capture names alike, such as the mutexes of two base classes *)
  let add holder key state =
    let holders = Held.find_opt key state.held in
    let collides = Option.is_some holders in
    { state with
      held=
        Held.add key (Holders.add holder (Option.value holders ~default:Holders.empty)) state.held
    ; uncertain= state.uncertain || collides }


  let add_all holder keys state = Keys.fold (add holder) keys state

  let release_guard guard held =
    Held.filter (fun _ holders -> not (Holders.mem (Guard guard) holders)) held


  let hand_over ~from ~to_ state =
    let collides =
      Held.exists
        (fun _ holders ->
          Holders.mem from holders && Holders.mem to_ holders && not (Holder.equal from to_) )
        state.held
    in
    { state with
      held=
        Held.map
          (fun holders ->
            if Holders.mem from holders then Holders.add to_ (Holders.remove from holders)
            else holders )
          state.held
    ; uncertain= state.uncertain || collides }


  let exec_event state event =
    Option.bind state ~f:(fun ({held; manages} as state) ->
        let locks_of guard =
          match Pvar.Map.find_opt guard manages with
          | Some locks when not (Keys.is_empty locks) ->
              locks
          | _ ->
              Keys.singleton Unknown
        in
        match event with
        | Observe _ ->
            Some state
        | Construct {guard; locks; holds} ->
            let state =
              {state with held= release_guard guard held; manages= Pvar.Map.add guard locks manages}
            in
            Some
              ( if holds then
                  add_all (Guard guard)
                    (if Keys.is_empty locks then Keys.singleton Unknown else locks)
                    state
                else state )
        | Transfer {dst; src; over} -> (
            let state =
              match dst with
              | Some dst when over ->
                  {state with held= release_guard dst held}
              | _ ->
                  state
            in
            match (src, dst) with
            | Some src, Some dst ->
                let manages =
                  match Pvar.Map.find_opt src manages with
                  | Some locks ->
                      Pvar.Map.add dst locks manages
                  | None ->
                      Pvar.Map.remove dst manages
                in
                Some {(hand_over ~from:(Guard src) ~to_:(Guard dst) state) with manages}
            | Some src, None ->
                Some (hand_over ~from:(Guard src) ~to_:Other state)
            | None, Some dst ->
                Some
                  { (add (Guard dst) Unknown state) with
                    manages= Pvar.Map.add dst (Keys.singleton Unknown) manages }
            | None, None ->
                Some (add Other Unknown state) )
        | Acquire guard ->
            Some (add_all (Guard guard) (locks_of guard) state)
        | Release guard ->
            Some {state with held= release_guard guard held}
        | Detach guards ->
            Some
              (List.fold guards ~init:state ~f:(fun state guard ->
                   hand_over ~from:(Guard guard) ~to_:Other state ) )
        | RawAcquire key ->
            Some (add Raw key state)
        | RawRelease key ->
            Some {state with held= Held.remove key held}
        | AddUnknown ->
            Some (add Other Unknown state)
        | Uncertain ->
            Some {state with uncertain= true}
        | Branch {success= false} ->
            Some state
        | Branch {query= QueryGuard guard; success= true} ->
            Some (add_all (Guard guard) (locks_of guard) state)
        | Branch {query= QueryLocks locks; success= true} ->
            Some (add_all Raw locks state)
        | Stop ->
            None )


  let tag_matcher tag =
    let matcher = QualifiedCppName.Match.of_fuzzy_qual_names [tag] in
    fun (_, (typ : Typ.t)) ->
      match typ.desc with
      | Tstruct name | Tptr ({desc= Tstruct name}, _) ->
          QualifiedCppName.Match.match_qualifiers matcher (Typ.Name.qual_name name)
      | _ ->
          false


  (** the tag argument of a guard that does not lock its mutex *)
  let is_defer_lock_tag = tag_matcher "std::defer_lock_t"

  let is_condition_variable_wait =
    let waits =
      List.concat_map ["std::condition_variable"; "std::condition_variable_any"] ~f:(fun cv ->
          List.map ["wait"; "wait_for"; "wait_until"] ~f:(fun wait -> cv ^ "::" ^ wait) )
      |> QualifiedCppName.Match.of_fuzzy_qual_names
    in
    fun callee -> QualifiedCppName.Match.match_qualifiers waits (Procname.get_qualifiers callee)


  let is_ownership_query callee = String.equal (Procname.get_method callee) "owns_lock"

  let rec key_of (exp : HilExp.t) : Key.t =
    match exp with AccessExpression lock -> Lock lock | Cast (_, exp) -> key_of exp | _ -> Unknown


  (** identifiers resolved through the loads that define them, as the HIL translation does, so that
      a lock named at two calls compares equal; one defined twice is left unresolved *)
  let load_bindings proc_desc =
    let resolve bindings var =
      Option.bind (Var.get_ident var) ~f:(fun id -> Ident.Map.find_opt id bindings)
    in
    let bindings, ambiguous =
      Procdesc.fold_instrs proc_desc ~init:(Ident.Map.empty, Ident.Set.empty)
        ~f:(fun ((bindings, ambiguous) as acc) _node (instr : Sil.instr) ->
          match instr with
          | Load {id; e; typ} -> (
              let ambiguous =
                if Ident.Map.mem id bindings then Ident.Set.add id ambiguous else ambiguous
              in
              match
                HilExp.access_expr_of_exp ~include_array_indexes:false
                  ~f_resolve_id:(resolve bindings) e typ
              with
              | Some access ->
                  (Ident.Map.add id access bindings, ambiguous)
              | None ->
                  (bindings, ambiguous) )
          | _ ->
              acc )
    in
    Ident.Set.fold Ident.Map.remove ambiguous bindings


  let resolved_hil bindings (exp, typ) =
    HilExp.of_sil ~include_array_indexes:false
      ~f_resolve_id:(fun var ->
        Option.bind (Var.get_ident var) ~f:(fun id -> Ident.Map.find_opt id bindings) )
      ~add_deref:false exp typ


  let rec polarity (exp : Exp.t) =
    match exp with
    | Var id ->
        Some (id, true)
    | Cast (_, exp) ->
        polarity exp
    | UnOp (Unop.LNot, exp, _) ->
        Option.map (polarity exp) ~f:(fun (id, positive) -> (id, not positive))
    | BinOp (Binop.Ne, exp, Const (Const.Cint zero)) when IntLit.iszero zero ->
        polarity exp
    | BinOp (Binop.Eq, exp, Const (Const.Cint zero)) when IntLit.iszero zero ->
        Option.map (polarity exp) ~f:(fun (id, positive) -> (id, not positive))
    | _ ->
        None


  let is_assignment callee = String.equal (Procname.get_method callee) "operator="

  let mentions_ident ids exp =
    Sequence.exists (Exp.free_vars exp) ~f:(fun id -> Ident.Set.mem id ids)


  let rec is_query_helper_at ~depth ~callee_summary callee ~guard_positions =
    depth > 0
    &&
    match Procdesc.load callee with
    | Some proc_desc when Procdesc.is_defined proc_desc ->
        Stats.incr_racerd_guard_scope_cfg_loads () ;
        let formals =
          Procdesc.get_pvar_formals proc_desc
          |> List.filter_mapi ~f:(fun index (formal, _) ->
              Option.some_if (List.mem guard_positions index ~equal:Int.equal) formal )
          |> Pvar.Set.of_list
        in
        let bindings = load_bindings proc_desc in
        let on_formal exp =
          List.exists (HilExp.get_access_exprs exp) ~f:(fun access ->
              match HilExp.AccessExpression.get_base access with
              | ProgramVar pvar, _ ->
                  Pvar.Set.mem pvar formals
              | LogicalVar _, _ ->
                  false )
        in
        Procdesc.fold_instrs proc_desc ~init:true ~f:(fun helper _node (instr : Sil.instr) ->
            helper
            &&
            match instr with
            | Store {e2} ->
                (* the guard is not kept anywhere *)
                not (on_formal (resolved_hil bindings (e2, StdTyp.void_star)))
            | Call (_, Const (Cfun inner), actuals, _, _) -> (
                let hil_actuals = List.map actuals ~f:(resolved_hil bindings) in
                let inner_positions =
                  List.filter_mapi hil_actuals ~f:(fun index exp ->
                      Option.some_if (on_formal exp) index )
                in
                match ConcurrencyModels.get_lock_effect inner hil_actuals with
                | GuardLockedIfTrue _ ->
                    is_ownership_query inner
                | NoEffect -> (
                    if not (List.is_empty inner_positions) then
                      is_condition_variable_wait inner
                      || is_query_helper_at ~depth:(depth - 1) ~callee_summary inner
                           ~guard_positions:inner_positions
                    else
                      match (callee_summary inner : RacerDDomain.summary option) with
                      | Some {locks} ->
                          not (RacerDDomain.LockDomain.is_locked locks)
                      | None ->
                          true )
                | _ ->
                    false )
            | Call _ ->
                false
            | Load _ | Prune _ | Metadata _ ->
                true )
    | _ ->
        false


  let is_query_helper ~callee_summary callee ~guard_positions =
    is_query_helper_at ~depth:3 ~callee_summary callee ~guard_positions


  let calls ~tenv ~callee_summary ~is_query_helper proc_desc =
    let direct_hil (exp, typ) =
      HilExp.of_sil ~include_array_indexes:false
        ~f_resolve_id:(fun _ -> None)
        ~add_deref:false exp typ
    in
    (* a guard only ever comes from a constructor call on a local, so look at those first *)
    let has_guard =
      Procdesc.fold_instrs proc_desc ~init:false ~f:(fun found _node (instr : Sil.instr) ->
          found
          ||
          match instr with
          | Call (_, Const (Cfun callee), ((Lvar pvar, _) :: _ as actuals), _, _)
            when Procname.is_constructor callee && not (Pvar.is_global pvar) -> (
            match ConcurrencyModels.get_lock_effect callee (List.map actuals ~f:direct_hil) with
            | GuardConstruct _ | GuardTransfer _ ->
                true
            | _ ->
                false )
          | _ ->
              false )
    in
    if not has_guard then None
    else
      let bindings = load_bindings proc_desc in
      (* the values stored into each local, and the locals whose address is used for anything but
         storing into them or loading from them *)
      let stores, escaped =
        Procdesc.fold_instrs proc_desc ~init:(Pvar.Map.empty, Pvar.Set.empty)
          ~f:(fun (stores, escaped) _node (instr : Sil.instr) ->
            let escape exps escaped =
              List.fold exps ~init:escaped ~f:(fun escaped exp ->
                  Sequence.fold (Exp.program_vars exp) ~init:escaped ~f:(Fn.flip Pvar.Set.add) )
            in
            match instr with
            | Store {e1= Lvar pvar; e2} when not (Pvar.is_global pvar) ->
                ( Pvar.Map.update pvar
                    (fun values -> Some (e2 :: Option.value values ~default:[]))
                    stores
                , escape [e2] escaped )
            | Store {e1; e2} ->
                (stores, escape [e1; e2] escaped)
            | Load {e= Lvar _} ->
                (stores, escaped)
            | Load {e} ->
                (stores, escape [e] escaped)
            | Call (_, callee, actuals, _, _) ->
                (stores, escape (callee :: List.map actuals ~f:fst) escaped)
            | Prune (condition, _, _, _) ->
                (stores, escape [condition] escaped)
            | Metadata _ ->
                (stores, escaped) )
      in
      (* references and pointers to a local, only ever assigned its address, whose own address is
         never used otherwise *)
      let aliases =
        Pvar.Map.filter_map
          (fun pvar values ->
            match values with
            | Exp.Lvar target :: rest
              when (not (Pvar.is_global target))
                   && (not (Pvar.Set.mem pvar escaped))
                   && List.for_all rest ~f:(fun value -> Exp.equal value (Exp.Lvar target)) ->
                Some target
            | _ ->
                None )
          stores
      in
      let decoded =
        List.map (Procdesc.get_nodes proc_desc) ~f:(fun node ->
            ( node
            , Instrs.fold (Procdesc.Node.get_instrs node) ~init:[]
                ~f:(fun acc (instr : Sil.instr) ->
                  match instr with
                  | Call ((ret, _), Const (Cfun callee), actuals, _, _) ->
                      let hil_actuals = List.map actuals ~f:(resolved_hil bindings) in
                      ( instr
                      , Some
                          ( ret
                          , callee
                          , actuals
                          , hil_actuals
                          , ConcurrencyModels.get_lock_effect callee hil_actuals ) )
                      :: acc
                  | _ ->
                      (instr, None) :: acc )
              |> List.rev ) )
      in
      let decoded_calls =
        List.concat_map decoded ~f:(fun (_, instrs) -> List.filter_map instrs ~f:snd)
      in
      (* the identifiers holding [std::move] or [std::forward] of a local object *)
      let moved =
        List.fold decoded_calls ~init:Ident.Map.empty ~f:(fun moved (ret, callee, actuals, _, _) ->
            match actuals with
            | [(Exp.Lvar pvar, _)]
              when (Procname.is_std_move callee || Procname.is_std_forward callee)
                   && not (Pvar.is_global pvar) ->
                Ident.Map.add ret pvar moved
            | _ ->
                moved )
      in
      let rec local_object (exp : HilExp.t) =
        match exp with
        | AccessExpression (AddressOf (Base (ProgramVar pvar, _))) when not (Pvar.is_global pvar) ->
            Some pvar
        | AccessExpression (Base (ProgramVar pvar, _)) ->
            Pvar.Map.find_opt pvar aliases
        | AccessExpression (Base (LogicalVar id, _)) ->
            Ident.Map.find_opt id moved
        | Cast (_, exp) ->
            local_object exp
        | _ ->
            None
      in
      (* the local objects that some call constructs as a guard, moves a guard into, or assigns a
         guard to *)
      let guards =
        let direct =
          List.fold decoded_calls ~init:Pvar.Set.empty ~f:(fun guards (_, _, _, _, call_effect) ->
              match (call_effect : ConcurrencyModels.lock_effect) with
              | GuardConstruct {guard} | GuardTransfer {guard} ->
                  Option.fold (local_object guard) ~init:guards ~f:(Fn.flip Pvar.Set.add)
              | _ ->
                  guards )
        in
        let rec close guards =
          let guards' =
            List.fold decoded_calls ~init:guards ~f:(fun guards (_, callee, _, hil_actuals, _) ->
                match hil_actuals with
                | [dst; src] when is_assignment callee -> (
                  match (local_object dst, local_object src) with
                  | Some dst, Some src when Pvar.Set.mem src guards ->
                      Pvar.Set.add dst guards
                  | _ ->
                      guards )
                | _ ->
                    guards )
          in
          if Pvar.Set.equal guards guards' then guards else close guards'
        in
        close direct
      in
      let guard exp = local_object exp |> Option.filter ~f:(fun pvar -> Pvar.Set.mem pvar guards) in
      (* A lock is named exactly when its expression denotes the same object everywhere in the
         body: the address of a variable or of a field reached from one, or the value of a pointer
         that is never stored to and whose address never escapes. Never through a global or
         thread-local pointer, which any call may rebind, nor through an array index, which the
         names here do not keep. *)
      let value_fixed pvar =
        (* [this] cannot be rebound; a closure capturing it by reference does not change that *)
        (Pvar.is_this pvar && not (Pvar.Map.mem pvar stores))
        || (not (Pvar.is_global pvar))
           && not (Pvar.Map.mem pvar stores || Pvar.Set.mem pvar escaped)
      in
      let rec object_fixed (access : HilExp.AccessExpression.t) =
        match access with
        | Base (ProgramVar _, _) ->
            true
        | FieldOffset (inner, _) ->
            object_fixed inner
        | Dereference (Base (ProgramVar pvar, _)) ->
            value_fixed pvar
        | Base (LogicalVar _, _) | Dereference _ | ArrayOffset _ | AddressOf _ ->
            false
      in
      let concrete (access : HilExp.AccessExpression.t) =
        match access with
        | AddressOf inner ->
            object_fixed inner
        | Base (ProgramVar pvar, _) ->
            value_fixed pvar
        | _ ->
            false
      in
      let concrete_key (exp : HilExp.t) : Key.t option =
        match key_of exp with Lock access as key when concrete access -> Some key | _ -> None
      in
      (* Whether a callee given a value of this type may reach a lock through it, judged by the
         type alone: a lock, an object with a lock among its fields or bases (a guard, or a class
         holding a mutex), or a pointer to one of those or to an object the type does not describe
         (an untyped pointer, an incomplete class, or a polymorphic one with no fields or bases,
         such as an interface; not an empty tag such as [std::defer_lock_t]). *)
      let may_reach_lock =
        let memo = ref Typ.Name.Map.empty in
        let rec of_struct visited name =
          match Typ.Name.Map.find_opt name !memo with
          | Some reaches ->
              reaches
          | None ->
              let reaches =
                Option.is_some (ConcurrencyModels.lock_type_recursion name)
                || (not (Typ.Name.Set.mem name visited))
                   &&
                   match Tenv.lookup tenv name with
                   | None ->
                       true
                   | Some {dummy= true} ->
                       true
                   | Some {fields; supers} ->
                       let visited = Typ.Name.Set.add name visited in
                       List.exists supers ~f:(of_struct visited)
                       || List.exists fields ~f:(fun ({typ} : Struct.field) -> of_typ visited typ)
              in
              (* a result reached by cutting a cycle is not a fact about the type alone *)
              if Typ.Name.Set.is_empty visited then memo := Typ.Name.Map.add name reaches !memo ;
              reaches
        and of_typ visited (typ : Typ.t) =
          match typ.desc with
          | Tstruct name ->
              of_struct visited name
          | Tptr ({desc= Tvoid}, _) ->
              true
          | Tptr (({desc= Tstruct name} as pointee), _) -> (
            match Tenv.lookup tenv name with
            | Some {fields= []; supers= []; class_info= CppClassInfo {is_trivially_copyable= false}}
              ->
                true
            | _ ->
                of_typ visited pointee )
          | Tptr (pointee, _) ->
              of_typ visited pointee
          | Tarray {elt} ->
              of_typ visited elt
          | Tint _ | Tfloat _ | Tvoid | Tfun _ | TVar _ ->
              false
        in
        of_typ Typ.Name.Set.empty
      in
      (* any call it cannot see into may take a global mutex the procedure itself locks *)
      let locks_a_global =
        let global (exp : HilExp.t) =
          List.exists (HilExp.get_access_exprs exp) ~f:(fun access ->
              HilExp.AccessExpression.get_base access
              |> fst |> Var.get_pvar |> Option.exists ~f:Pvar.is_global )
        in
        List.exists decoded_calls
          ~f:(fun (_, _, _, _, (call_effect : ConcurrencyModels.lock_effect)) ->
            match call_effect with
            | Lock locks | Unlock locks | LockedIfTrue locks | LockedIfZero locks ->
                List.exists locks ~f:global
            | GuardConstruct {locks} ->
                List.exists locks ~f:global
            | _ ->
                false )
      in
      (* an acquisition this analysis cannot see: a call through a pointer, a virtual call, or a
         call to a callee with no summary, which may take a lock it is given or a global one *)
      let may_take_lock (sil_actuals : (Exp.t * Typ.t) list) =
        locks_a_global || List.exists sil_actuals ~f:(fun (_, typ) -> may_reach_lock typ)
      in
      (* the try-locks, by the identifier holding their outcome, with the value meaning success *)
      let try_locks =
        List.fold decoded_calls ~init:Ident.Map.empty
          ~f:(fun queries (ret, callee, _, _, (call_effect : ConcurrencyModels.lock_effect)) ->
            let add target success_when = Ident.Map.add ret (target, success_when) queries in
            match call_effect with
            | GuardLockedIfTrue _ when is_ownership_query callee ->
                queries
            | GuardLockedIfTrue exp -> (
              match guard exp with
              | Some guard ->
                  add (QueryGuard guard) true
              | None ->
                  add (QueryLocks (Keys.singleton Unknown)) true )
            | LockedIfTrue locks ->
                add (QueryLocks (Keys.of_list (List.map locks ~f:key_of))) true
            | LockedIfZero locks ->
                add (QueryLocks (Keys.of_list (List.map locks ~f:key_of))) false
            | _ ->
                queries )
      in
      let try_lock_ids =
        Ident.Map.fold (fun id _ ids -> Ident.Set.add id ids) try_locks Ident.Set.empty
      in
      (* a try-lock outcome used for anything but a branch on it is not followed, nor is the address
         of a guard kept anywhere but in an alias *)
      let followed =
        Procdesc.fold_instrs proc_desc ~init:true ~f:(fun followed _node (instr : Sil.instr) ->
            followed
            &&
            match instr with
            | Prune (condition, _, _, _) -> (
                (not (mentions_ident try_lock_ids condition))
                ||
                match polarity condition with
                | Some (id, _) ->
                    Ident.Map.mem id try_locks
                | None ->
                    false )
            | Store {e1= Lvar pvar; e2= Lvar _} when Pvar.Map.mem pvar aliases ->
                true
            | Store {e2} ->
                (not (mentions_ident try_lock_ids e2))
                && not
                     (Sequence.exists (Exp.program_vars e2) ~f:(fun pvar ->
                          Pvar.Set.mem pvar guards ) )
            | Call (_, _, actuals, _, _) ->
                not (List.exists actuals ~f:(fun (exp, _) -> mentions_ident try_lock_ids exp))
            | Load {e} ->
                not (mentions_ident try_lock_ids e)
            | Metadata _ ->
                true )
      in
      if not followed then None
      else
        let call_events ~virtual_call callee sil_actuals hil_actuals
            (call_effect : ConcurrencyModels.lock_effect) =
          (* the guards passed where the callee may change them: not to a const formal, nor as the
             receiver of a const method *)
          let mutable_guards () =
            let read_only =
              match Attributes.load callee with
              | Some {const_formals; is_cpp_const_member_fun} ->
                  fun index ->
                    List.mem const_formals index ~equal:Int.equal
                    || (is_cpp_const_member_fun && Int.equal index 0)
              | None ->
                  fun _ -> false
            in
            List.filter_mapi hil_actuals ~f:(fun index exp ->
                if read_only index then None
                else Option.map (guard exp) ~f:(fun guard -> (index, guard)) )
          in
          match call_effect with
          | GuardConstruct {guard= exp; locks= lock_exps; acquire_now} -> (
              let locks = Keys.of_list (List.map lock_exps ~f:key_of) in
              let holds =
                (not (Keys.is_empty locks))
                && (acquire_now || not (List.exists sil_actuals ~f:is_defer_lock_tag))
              in
              let inexact =
                if List.for_all lock_exps ~f:(fun lock -> Option.is_some (concrete_key lock)) then
                  []
                else [Uncertain]
              in
              match guard exp with
              | Some guard ->
                  Construct {guard; locks; holds} :: inexact
              | None ->
                  if holds then AddUnknown :: inexact else inexact )
          | GuardTransfer {guard= dst; from} ->
              [Transfer {dst= guard dst; src= guard from; over= false}]
          | GuardLock exp -> (
            match guard exp with Some guard -> [Acquire guard] | None -> [AddUnknown] )
          | GuardUnlock exp | GuardDestroy exp ->
              Option.to_list (guard exp) |> List.map ~f:(fun guard -> Release guard)
          | Lock locks ->
              List.map locks ~f:(fun lock ->
                  match (guard lock, concrete_key lock) with
                  | Some guard, _ ->
                      Acquire guard
                  | None, Some key ->
                      RawAcquire key
                  | None, None ->
                      Uncertain )
          | Unlock locks ->
              let non_recursive =
                Procname.get_class_type_name callee
                |> Option.bind ~f:ConcurrencyModels.lock_type_recursion
                |> Option.exists ~f:not
              in
              List.filter_map locks ~f:(fun lock ->
                  match (guard lock, concrete_key lock) with
                  | Some guard, _ ->
                      Some (Release guard)
                  | None, Some key when non_recursive ->
                      Some (RawRelease key)
                  | None, _ ->
                      None )
          | GuardLockedIfTrue _ | LockedIfTrue _ | LockedIfZero _ ->
              (* a try-lock acquires at the branch on its outcome; an ownership query, never *)
              []
          | NoEffect -> (
            match hil_actuals with
            | receiver :: _ when Procname.is_destructor callee ->
                Option.to_list (guard receiver) |> List.map ~f:(fun guard -> Release guard)
            | [dst; src]
              when is_assignment callee && (Option.is_some (guard dst) || Option.is_some (guard src))
              ->
                let src = match guard dst with Some _ -> local_object src | None -> guard src in
                [Transfer {dst= guard dst; src; over= true}]
            | _ when Procname.is_std_move callee || Procname.is_std_forward callee ->
                []
            | _ -> (
                let summary : RacerDDomain.summary option = callee_summary callee in
                let leaves_lock_held =
                  Option.exists summary ~f:(fun ({locks} : RacerDDomain.summary) ->
                      RacerDDomain.LockDomain.is_locked locks )
                in
                let passed = mutable_guards () in
                let guards = List.map passed ~f:snd in
                let unseen =
                  if
                    (Option.is_none summary || virtual_call)
                    && ( (not (BuiltinDecl.is_declared callee))
                       (* how the frontend calls through a function pointer *)
                       || Procname.equal callee BuiltinDecl.__call_c_function_ptr )
                    && (not (is_condition_variable_wait callee))
                    && may_take_lock
                         (* a constructor's receiver is the object it makes, holding nothing yet *)
                         ( if Procname.is_constructor callee then
                             List.tl sil_actuals |> Option.value ~default:[]
                           else sil_actuals )
                  then [Uncertain]
                  else []
                in
                unseen
                @
                match (summary, guards) with
                | Some {never_returns= true}, _ ->
                    [Stop]
                | _, [] ->
                    if leaves_lock_held then [AddUnknown] else []
                | _, guards
                  when List.mem ["release"; "swap"] (Procname.get_method callee) ~equal:String.equal
                  ->
                    [Detach guards]
                | _, _ when is_condition_variable_wait callee ->
                    []
                | _, _ when is_query_helper callee ~guard_positions:(List.map passed ~f:fst) ->
                    []
                | _, guards ->
                    [Detach guards; AddUnknown] ) )
        in
        let events_of_instr ((instr : Sil.instr), call) =
          match (instr, call) with
          | Call (_, _, _, loc, flags), Some (_, callee, sil_actuals, hil_actuals, call_effect) ->
              let actuals =
                List.map hil_actuals ~f:(fun exp ->
                    HilExp.get_access_exprs exp
                    |> List.map ~f:(fun access -> fst (HilExp.AccessExpression.get_base access)) )
              in
              let observe = Observe {callee; actuals; loc} in
              if Attributes.is_no_return callee then [observe; Stop]
              else
                observe
                :: call_events ~virtual_call:flags.CallFlags.cf_virtual callee sil_actuals
                     hil_actuals call_effect
          | Call (_, _, actuals, _, _), None -> (
              (* a call through a pointer may do anything to the guards and locks it is given *)
              let unseen = if may_take_lock actuals then [Uncertain] else [] in
              match
                List.filter_map actuals ~f:(fun actual -> guard (resolved_hil bindings actual))
              with
              | [] ->
                  unseen
              | guards ->
                  unseen @ [Detach guards; AddUnknown] )
          | Prune (condition, _, _, _), _ -> (
            match polarity condition with
            | Some (id, positive) -> (
              match Ident.Map.find_opt id try_locks with
              | Some (query, success_when) ->
                  [Branch {query; success= Bool.equal positive success_when}]
              | None ->
                  [] )
            | None ->
                [] )
          | Metadata (ExitScope (vars, _)), _ ->
              List.filter_map vars ~f:(fun var ->
                  Option.bind (Var.get_pvar var) ~f:(fun pvar ->
                      Option.some_if (Pvar.Set.mem pvar guards) (Release pvar) ) )
          | _ ->
              []
        in
        let events = Procdesc.NodeHash.create 16 in
        List.iter decoded ~f:(fun (node, instrs) ->
            Procdesc.NodeHash.replace events node (List.concat_map instrs ~f:events_of_instr) ) ;
        let exec_node state node =
          List.fold (Procdesc.NodeHash.find events node) ~init:(Some state) ~f:exec_event
        in
        (* the state on entry to each node reached, by a worklist over the normal edges *)
        let pre = Procdesc.NodeHash.create 16 in
        let worklist = Queue.create () in
        let start = Procdesc.get_start_node proc_desc in
        Procdesc.NodeHash.replace pre start initial ;
        Queue.enqueue worklist start ;
        while not (Queue.is_empty worklist) do
          let node = Queue.dequeue_exn worklist in
          exec_node (Procdesc.NodeHash.find pre node) node
          |> Option.iter ~f:(fun post ->
              List.iter (Procdesc.Node.get_succs node) ~f:(fun succ ->
                  let old = Procdesc.NodeHash.find_opt pre succ in
                  let joined = Option.value_map old ~default:post ~f:(join post) in
                  if not (Option.exists old ~f:(equal_state joined)) then (
                    Procdesc.NodeHash.replace pre succ joined ;
                    Queue.enqueue worklist succ ) ) )
        done ;
        let calls = ref Procname.Map.empty in
        Procdesc.NodeHash.iter
          (fun node state ->
            List.fold (Procdesc.NodeHash.find events node) ~init:(Some state) ~f:(fun state event ->
                ( match (state, event) with
                | Some {held; uncertain}, Observe {callee; actuals; loc} ->
                    let call = {actuals; loc; held= uncertain || not (Held.is_empty held)} in
                    calls :=
                      Procname.Map.update callee
                        (fun calls -> Some (call :: Option.value calls ~default:[]))
                        !calls
                | _ ->
                    () ) ;
                exec_event state event )
            |> ignore )
          pre ;
        Some !calls
end

(** The protected C++ methods of the class that are called by other methods of the class, and only
    with a lock held. The accesses that a method inlines from a callee start with the call to the
    callee in their traces. *)
let protected_methods_with_locked_callers ~analyze summaries =
  let open RacerDDomain in
  let protected_methods =
    List.filter_map summaries ~f:(fun (procname, _) ->
        Option.some_if (is_protected_cpp_method procname) procname )
    |> Procname.Set.of_list
  in
  if Procname.Set.is_empty protected_methods then Procname.Set.empty
  else
    (* The rule is a question about a method's callers and about those callers' own credit, and
       one file's summaries cannot answer it: a same-class caller in another translation unit had
       no say, so the helper was credited and fell silent while its unlocked caller went
       unreported too, because in its own file the class has no concurrent method. These are the
       edges the capture already recorded, so nothing is discovered by analysing. *)
    let recorded_callers = transitive_callers_of protected_methods in
    let in_file_summaries =
      List.fold summaries ~init:Procname.Map.empty ~f:(fun acc (procname, summary) ->
          Procname.Map.add procname summary acc )
    in
    (* A caller outside this file has to be analysed to say whether it holds the lock. Memoised
       because one caller commonly calls several helpers of the same class, and on-demand analysis
       is far and away the dearest thing here. *)
    let summary_of =
      let memo = ref Procname.Map.empty in
      fun procname ->
        match Procname.Map.find_opt procname in_file_summaries with
        | Some summary ->
            Some summary
        | None -> (
          match Procname.Map.find_opt procname !memo with
          | Some result ->
              result
          | None ->
              let result = analyze procname |> AnalysisResult.to_option in
              memo := Procname.Map.add procname result !memo ;
              result )
    in
    (* A caller may only hand its own credit to a callee if it never touches a lock itself. The
       credit means "my callers hold the lock for the whole of my body"; a body that unlocks and
       relocks around the call breaks that, and the counts in [LockDomain] cannot see it -- an
       unlock cancels an earlier acquire before it records a release, so a helper holding an
       unrelated guard while giving back the caller's lock is indistinguishable from one that
       touches no lock at all. Asking whether the helper has any lock effect at all is coarse, but
       it is answerable, and it only ever withholds credit. A caller we cannot analyse is taken to
       touch locks, which is the same direction. *)
    let touches_locks caller =
      match summary_of caller with Some summary -> summary.touches_locks | None -> true
    in
    (* Which locks the caller holds at its calls, for a caller with guard objects. Read from its
       CFG once, and only for a caller whose count says it is locked at a call to a candidate. *)
    let is_query_helper =
      let memo = ref Procname.Map.empty in
      fun callee ~guard_positions ->
        let known = Procname.Map.find_opt callee !memo |> Option.value ~default:[] in
        match List.Assoc.find known guard_positions ~equal:(List.equal Int.equal) with
        | Some helper ->
            helper
        | None ->
            let helper =
              GuardScopes.is_query_helper ~callee_summary:summary_of callee ~guard_positions
            in
            memo := Procname.Map.add callee ((guard_positions, helper) :: known) !memo ;
            helper
    in
    let guard_scopes_of =
      let memo = ref Procname.Map.empty in
      fun caller ->
        match Procname.Map.find_opt caller !memo with
        | Some scopes ->
            scopes
        | None ->
            Stats.incr_racerd_guard_scope_cfg_loads () ;
            let scopes =
              Procdesc.load caller
              |> Option.bind
                   ~f:
                     (GuardScopes.calls ~tenv:(Exe_env.get_proc_tenv caller)
                        ~callee_summary:summary_of ~is_query_helper )
            in
            memo := Procname.Map.add caller scopes !memo ;
            scopes
    in
    (* A lock count is not to be believed at a call where no lock is held, in a caller with guards:
       there the count is partly the guards', and it can outlive them. A caller with no guard
       keeps its count, and so does a caller entered with a capability it requires. This only ever
       withholds credit.

       The calls asked about are those that can pass the access out: the ones whose actual at the
       position the access came through, at the call the access names, is rooted where the access
       is. Not only that one call, since a summary keeps its accesses modulo the call site and two
       calls passing out the same access leave one snapshot naming one of them; and not every call,
       since a call on another object, such as a fresh local, passes out nothing of this one. When
       that position cannot be told -- the access is not rooted at one actual of its call -- the
       count is kept. *)
    let held_by_guards ~locks_held_on_entry ~callee caller ({elem; trace} : AccessSnapshot.t) =
      locks_held_on_entry > 0
      ||
      match (guard_scopes_of caller, trace) with
      | None, _ | _, [] ->
          true
      | Some calls_of, call_site :: _ -> (
          let calls = Procname.Map.find_opt callee calls_of |> Option.value ~default:[] in
          let base = Access.get_access_exp elem.access |> AccessExpression.get_base |> fst in
          let rooted_at_base actual = List.mem actual base ~equal:Var.equal in
          let positions =
            List.concat_map calls ~f:(fun {GuardScopes.actuals; loc} ->
                if Location.equal loc (CallSite.loc call_site) then
                  List.filter_mapi actuals ~f:(fun index actual ->
                      Option.some_if (rooted_at_base actual) index )
                else [] )
            |> List.dedup_and_sort ~compare:Int.compare
          in
          match positions with
          | [position] ->
              List.for_all calls ~f:(fun {GuardScopes.actuals; held} ->
                  held || not (Option.exists (List.nth actuals position) ~f:rooted_at_base) )
          | _ ->
              true )
    in
    (* The sites at which [caller] passes an access out of [callee]: one per snapshot it inlined
       through that call, kept with the caller it came from rather than collapsed to a boolean. A
       helper reached only from another protected helper is locked exactly when that one is, which
       is a question about the caller that cannot be answered until the caller has been decided.

       A caller with no summary yields one unlocked site: it cannot establish the precondition, and
       recording it denies credit instead of letting it vanish. *)
    let sites_at ~callee caller =
      match summary_of caller with
      | None ->
          [(caller, false)]
      | Some {accesses; touches_locks} ->
          let locks_held_on_entry = RacerDModels.num_required_capabilities ~touches_locks caller in
          AccessDomain.fold
            (fun snapshot sites ->
              let ({elem; trace} as snapshot : AccessSnapshot.t) =
                AccessSnapshot.with_locks_held_on_entry locks_held_on_entry snapshot
              in
              match trace with
              | call_site :: _ when Procname.equal (CallSite.pname call_site) callee ->
                  let is_locked =
                    LockDomain.is_locked elem.lock
                    && held_by_guards ~locks_held_on_entry ~callee caller snapshot
                  in
                  (caller, is_locked) :: sites
              | _ ->
                  sites )
            accesses []
    in
    let call_sites =
      Procname.Map.mapi
        (fun callee callers -> List.concat_map callers ~f:(sites_at ~callee))
        recorded_callers
    in
    (* Least fixpoint, so a helper is credited only once something justifies it. A method with no
       recorded caller never enters [call_sites] and so is never credited, and neither is a cycle
       of protected helpers with no locked caller outside it: starting from the empty set, neither
       member can be the one that justifies the other.

       The empty-site case is credited by nobody. A method can have a recorded caller that passes
       no access out of it, and the rule as stated would credit it on that caller alone; requiring
       a site as well keeps the behaviour the per-file version had, and only ever withholds. *)
    let rec loop locked =
      let locked' =
        Procname.Map.fold
          (fun callee sites acc ->
            if Procname.Set.mem callee acc || List.is_empty sites then acc
            else if
              List.for_all sites ~f:(fun (caller, is_locked) ->
                  is_locked || ((not (touches_locks caller)) && Procname.Set.mem caller locked) )
            then Procname.Set.add callee acc
            else acc )
          call_sites locked
      in
      if Int.equal (Procname.Set.cardinal locked') (Procname.Set.cardinal locked) then locked
      else loop locked'
    in
    (* The walk credits the protected callers it had to decide on the way; only this file's are
       asked about downstream. *)
    Procname.Set.inter protected_methods (loop Procname.Set.empty)


(* create a map from [abstraction of a memory loc] -> accesses that
   may touch that memory loc. the abstraction of a location is an access
   path like x.f.g whose concretization is the set of memory cells
   that x.f.g may point to during execution *)
let make_results_table ~analyze summaries =
  let open RacerDDomain in
  let locked_protected_methods = protected_methods_with_locked_callers ~analyze summaries in
  let aggregate_post tenv procname acc {threads; accesses; touches_locks} =
    (* report on the procedure as if its callers held the locks it requires, but leave its summary
       alone so that callers that do not hold them are reported *)
    let locks_held_on_entry = RacerDModels.num_required_capabilities ~touches_locks procname in
    (* An entry lock also makes the method concurrent for the per-location reporting gate.
       Its summary keeps the original context so unguarded callers remain checked. *)
    let threads =
      if locks_held_on_entry > 0 then ThreadsDomain.update_for_lock_use threads else threads
    in
    (* like a private method, since its callers carry its accesses with their lock held *)
    let drop_unprotected = Procname.Set.mem procname locked_protected_methods in
    AccessDomain.fold
      (fun snapshot acc ->
        let snapshot = AccessSnapshot.with_locks_held_on_entry locks_held_on_entry snapshot in
        if drop_unprotected && AccessSnapshot.is_unprotected snapshot then acc
        else ReportMap.add {threads; snapshot; tenv; procname} acc )
      accesses acc
  in
  List.fold summaries ~init:ReportMap.empty ~f:(fun acc (procname, summary) ->
      if should_report_on_proc procname then
        let tenv = Exe_env.get_proc_tenv procname in
        aggregate_post tenv procname acc summary
      else acc )


(* A caller-supplied capability can protect an externally synchronized component without making
   its public methods concurrent entry points. Only a simple, unshadowed receiver field provides
   new class-level evidence here. Other requirements still apply when reporting activated classes. *)
let num_required_receiver_capabilities procname =
  match Attributes.load procname with
  | Some {ProcAttributes.is_defined= true; formals; ret_annots} -> (
    match
      List.find ret_annots ~f:(fun {Annot.class_name} ->
          String.equal class_name Annotations.requires_capability )
    with
    | Some {Annot.parameters} ->
        Procname.get_class_type_name procname
        |> Option.bind ~f:(Tenv.lookup (Exe_env.get_proc_tenv procname))
        |> Option.value_map ~default:0 ~f:(fun {Struct.fields} ->
            List.count parameters ~f:(fun {Annot.value} ->
                match value with
                | Annot.Str name ->
                    (not
                       (List.exists formals ~f:(fun (formal, _, _) ->
                            String.equal (Mangled.to_string formal) name ) ) )
                    && List.exists fields ~f:(fun ({name= field} : Struct.field) ->
                        String.equal (Fieldname.get_field_name field) name )
                | _ ->
                    false ) )
    | None ->
        0 )
  | _ ->
      0


let class_has_concurrent_method class_summaries =
  let open RacerDDomain in
  let method_has_concurrent_context (procname, summary) =
    match (summary.threads : ThreadsDomain.t) with
    | NoThread ->
        let locks_held_on_entry = num_required_receiver_capabilities procname in
        locks_held_on_entry > 0
        && AccessDomain.exists
             (fun snapshot ->
               AccessSnapshot.is_write snapshot
               &&
               let snapshot =
                 AccessSnapshot.with_locks_held_on_entry locks_held_on_entry snapshot
               in
               LockDomain.is_locked snapshot.elem.lock )
             summary.accesses
    | _ ->
        true
  in
  List.exists class_summaries ~f:method_has_concurrent_context


let should_report_on_class (classname : Typ.Name.t) class_summaries =
  (not (RacerDModels.class_is_ignored_by_racerd classname))
  &&
  match classname with
  | JavaClass _ ->
      (* don't do top-level reports on classes generated when compiling Kotlin coroutines *)
      not (RacerDModels.is_kotlin_coroutine_generated classname)
  | CSharpClass _ ->
      true
  | CppClass _ | ObjcClass _ | ObjcProtocol _ | CStruct _ ->
      class_has_concurrent_method class_summaries
  | CUnion _
  | ErlangType _
  | HackClass _
  | PythonClass _
  | SwiftClass _
  | ObjcBlock _
  | CFunction _
  | SwiftClosure _ ->
      false


(** aggregate all of the procedures in the file env by their declaring class. this lets us analyze
    each class individually *)
let aggregate_by_class {InterproceduralAnalysis.procedures; analyze_file_dependency} =
  List.fold procedures ~init:Typ.Name.Map.empty ~f:(fun acc procname ->
      Procname.get_class_type_name procname
      |> Option.bind ~f:(fun classname ->
          analyze_file_dependency procname |> AnalysisResult.to_option
          |> Option.map ~f:(fun summary ->
              Typ.Name.Map.update classname
                (fun summaries_opt ->
                  Some ((procname, summary) :: Option.value ~default:[] summaries_opt) )
                acc ) )
      |> Option.value ~default:acc )
  |> Typ.Name.Map.filter should_report_on_class


let get_synchronized_container_fields_of analyze tenv classname =
  let open RacerDDomain in
  let last_field_of_access_expression acc_exp =
    let _, path = HilExp.AccessExpression.to_access_path acc_exp in
    List.last path
    |> Option.bind ~f:(function AccessPath.FieldAccess fieldname -> Some fieldname | _ -> None)
  in
  let add_synchronized_container_field acc_exp attr acc =
    match attr with
    | Attribute.Synchronized ->
        last_field_of_access_expression acc_exp
        |> Option.fold ~init:acc ~f:(fun acc fieldname -> Fieldname.Set.add fieldname acc)
    | _ ->
        acc
  in
  Tenv.lookup tenv classname
  |> Option.value_map ~default:[] ~f:(fun (tstruct : Struct.t) ->
      List.map ~f:Struct.name_of_tenv_method tstruct.methods
      |> List.rev_filter ~f:(function
        | Procname.Java j ->
            Procname.Java.(is_class_initializer j || is_constructor j)
        | _ ->
            false ) )
  |> List.rev_filter_map ~f:(fun proc_name -> analyze proc_name |> AnalysisResult.to_option)
  |> List.rev_map ~f:(fun (summary : summary) -> summary.attributes)
  |> List.fold ~init:Fieldname.Set.empty ~f:(fun acc attributes ->
      AttributeMapDomain.fold add_synchronized_container_field attributes acc )


module TypeNameCache = Concurrent.MakeCache (Typ.Name)

let get_synchronized_container_fields_of =
  let cache = TypeNameCache.create ~name:"racerd_sync_fields" in
  let () = TypeNameCache.set_lru_mode cache ~lru_limit:(Some 50) in
  fun analyze tenv classname ->
    match TypeNameCache.lookup cache classname with
    | Some fieldset ->
        fieldset
    | None ->
        let fieldset = get_synchronized_container_fields_of analyze tenv classname in
        TypeNameCache.add cache classname fieldset ;
        fieldset


let should_keep_container_access analyze tenv ((_base, path) : PathModuloThis.t) =
  let should_keep_access_ending_at_field fieldname =
    let classname = Fieldname.get_class_name fieldname in
    let sync_container_fields = get_synchronized_container_fields_of analyze tenv classname in
    not (Fieldname.Set.mem fieldname sync_container_fields)
  in
  let rec should_keep_container_access_inner rev_path =
    match rev_path with
    | [] ->
        true
    | AccessPath.ArrayAccess _ :: rest ->
        should_keep_container_access_inner rest
    | AccessPath.FieldAccess fieldname :: _ ->
        should_keep_access_ending_at_field fieldname
  in
  List.rev path |> should_keep_container_access_inner


module CallSiteIssueType = struct
  type t = CallSite.t * string [@@deriving compare]
end

module CallSiteMap = Stdlib.Map.Make (CallSiteIssueType)

type report_entry = {key: Errlog.err_key; data: Errlog.err_data}

let compare_report_entries first second =
  let compare_step first second = Location.compare first.Errlog.lt_loc second.Errlog.lt_loc in
  let compared = List.compare compare_step first.data.loc_trace second.data.loc_trace in
  if not (Int.equal compared 0) then compared
  else
    let compared = Errlog.compare_err_key first.key second.key in
    if not (Int.equal compared 0) then compared else Errlog.compare_err_data first.data second.data


let field_access_of_report {data} =
  Option.bind data.Errlog.extras ~f:(fun extra -> extra.Jsonbug_t.racerd_access)


(* Keep the field-level reporting decisions, including issue-type and suppression filters. Only
   reports that made it into the issue log are combined, so a protected or suppressed field cannot
   acquire a warning just because another field is reported at the same call site. *)
let combine_call_site_reports issue_log =
  if not Config.deduplicate then issue_log
  else
    let groups = ref CallSiteMap.empty in
    IssueLog.iter issue_log ~f:(fun procname errlog ->
        Errlog.iter
          (fun key data ->
            let site = (CallSite.make procname data.Errlog.loc, key.Errlog.issue_type.unique_id) in
            groups :=
              CallSiteMap.update site
                (fun entries -> Some ({key; data} :: Option.value entries ~default:[]))
                !groups )
          errlog ) ;
    let emit (site, _issue_type_id) entries issue_log =
      (* Errlog iteration is not a source order. Pick the same representative and trace order
         regardless of the order in which the individual field reports were collected. *)
      let entries = List.sort entries ~compare:compare_report_entries in
      match entries with
      | [] ->
          issue_log
      | first :: rest ->
          let primary =
            List.fold rest ~init:first ~f:(fun primary entry ->
                if IssueType.compare_severity entry.key.severity primary.key.severity > 0 then entry
                else primary )
          in
          let entries =
            primary :: List.filter entries ~f:(fun entry -> not (phys_equal entry primary))
          in
          let accesses = List.filter_map entries ~f:field_access_of_report in
          let description, ltr, access, extras =
            match rest with
            | [] ->
                ( primary.key.err_desc
                , primary.data.loc_trace
                , primary.data.access
                , primary.data.extras )
            | _ ->
                let paths =
                  List.map accesses ~f:(fun (access : Jsonbug_t.racerd_access) ->
                      let ambiguous =
                        List.exists accesses ~f:(fun (other : Jsonbug_t.racerd_access) ->
                            String.equal access.access_path other.Jsonbug_t.access_path
                            && not (String.equal access.field_class other.field_class) )
                      in
                      if ambiguous then
                        F.asprintf "%a (declared in %a)" MF.pp_monospaced access.access_path
                          MF.pp_monospaced access.field_class
                      else F.asprintf "%a" MF.pp_monospaced access.access_path )
                  |> List.dedup_and_sort ~compare:String.compare
                in
                let summary =
                  if List.is_empty paths then []
                  else
                    [ F.asprintf "Fields involved at this call site: %a."
                        (Pp.seq ~sep:", " F.pp_print_string)
                        paths ]
                in
                let description =
                  { primary.key.err_desc with
                    descriptions=
                      summary
                      @ List.concat_map entries ~f:(fun entry -> entry.key.err_desc.descriptions) }
                in
                let trace entry =
                  let label =
                    match field_access_of_report entry with
                    | Some access ->
                        F.asprintf "<Access to %a>" MF.pp_monospaced access.access_path
                    | None ->
                        "<Related access>"
                  in
                  (label, entry.data.loc_trace)
                in
                let ltr = Errlog.concat_traces (List.map entries ~f:trace) in
                let end_locs =
                  List.concat_map entries ~f:(fun entry ->
                      Option.value_map entry.data.access ~default:[] ~f:IssueAuxData.decode )
                in
                let access = Some (IssueAuxData.encode end_locs) in
                let extras =
                  match (List.find_map entries ~f:(fun entry -> entry.data.extras), accesses) with
                  | Some extra, first_access :: related_accesses ->
                      Some
                        { extra with
                          racerd_access=
                            Some {first_access with related_accesses= Some related_accesses} }
                  | extra, _ ->
                      extra
                in
                (description, ltr, access, extras)
          in
          let issue_log, errlog = IssueLog.get_or_add ~proc:(CallSite.pname site) issue_log in
          let node =
            Option.value_map primary.data.node_key ~default:Errlog.UnknownNode ~f:(fun node_key ->
                Errlog.FrontendNode {node_key} )
          in
          let error =
            { IssueToReport.issue_type= primary.key.issue_type
            ; description
            ; ocaml_pos= primary.data.loc_in_ml_source }
          in
          Errlog.log_issue ~severity_override:primary.key.severity errlog ~loc:(CallSite.loc site)
            ~node ~session:primary.data.session ~ltr ~access ~extras
            ~autofix:(List.concat_map entries ~f:(fun entry -> entry.data.autofix))
            RacerD error
          |> ignore ;
          issue_log
    in
    CallSiteMap.fold emit !groups IssueLog.empty


(** Gathers results by analyzing all the methods in a file, then post-processes the results to check
    an (approximation of) thread safety *)
let analyze ({InterproceduralAnalysis.analyze_file_dependency} as file_t) =
  let synchronized_container_filter = function
    | Typ.JavaClass _ ->
        let tenv = Tenv.Global.load () |> Option.value_exn in
        ReportMap.filter_container_accesses
          (should_keep_container_access analyze_file_dependency tenv)
    | _ ->
        Fn.id
  in
  let class_map = aggregate_by_class file_t in
  Typ.Name.Map.fold
    (fun classname methods issue_log ->
      make_results_table ~analyze:analyze_file_dependency methods
      |> synchronized_container_filter classname
      |> report_unsafe_accesses ~issue_log classname )
    class_map IssueLog.empty
  |> combine_call_site_reports
