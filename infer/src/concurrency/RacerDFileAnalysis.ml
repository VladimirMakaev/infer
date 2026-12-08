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


(** the receiver's index among the formals of a C++ instance method: the clang frontend names it
    [this] and passes it first *)
let cpp_receiver_index formals =
  List.hd formals
  |> Option.bind ~f:(fun (name, _, _) ->
      if String.equal (Mangled.to_string name) "this" then Some 0 else None )


(** main reporting hook for C langs *)
let report_unsafe_access_objc_cpp accesses acc ({snapshot; procname} as reported_access) =
  let open RacerDDomain in
  let receiver_index =
    Attributes.load procname
    |> Option.bind ~f:(fun {ProcAttributes.formals} -> cpp_receiver_index formals)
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


let iter_captured_cpp_methods ~f =
  SourceFiles.get_all ~filter:(fun _ -> true) ()
  |> List.concat_map ~f:SourceFiles.proc_names_of_source
  |> Procname.Set.of_list
  |> Procname.Set.iter (fun procname ->
      match procname with
      | Procname.ObjC_Cpp {kind= CPPMethod _} ->
          Attributes.load procname
          |> Option.iter ~f:(fun attrs -> if attrs.ProcAttributes.is_defined then f procname attrs)
      | _ ->
          () )


let same_access_kind (access : RacerDDomain.Access.t) (access' : RacerDDomain.Access.t) =
  match (access, access') with
  | Read _, Read _ | Write _, Write _ ->
      true
  | ContainerRead {pname}, ContainerRead {pname= pname'}
  | ContainerWrite {pname}, ContainerWrite {pname= pname'}
  | InterfaceCall {pname}, InterfaceCall {pname= pname'} ->
      Procname.equal pname pname'
  | _ ->
      false


(** Which callees are worth an edge in the caller table. Deliberately the syntactic test: deciding
    that a procedure is protected or private costs an attribute decode, and doing one per callee of
    the whole program would put back the cost the table removes. The table is therefore wider than
    the rule needs, and the rule narrows it at lookup time. *)
let may_pass_lock_question_on proc_name =
  match (proc_name : Procname.t) with ObjC_Cpp {kind= CPPMethod _} -> true | _ -> false


(** The calls through a pointer to member are indexed too: such a call may run any method of its
    object's class, so the procedures making one are asked before a helper gets new credit. *)
let build_caller_index () =
  CallerIndex.build
    ~keep_callee:(fun proc_name ->
      may_pass_lock_question_on proc_name
      || Procname.equal proc_name BuiltinDecl.__infer_ptr_to_member_call )
    ()


(** [callee -> the procedures that call it], for the callees given, from the call edges recorded at
    capture: an indexed lookup in the table built once before the analysis, or one pass over the
    edges when there is no table (RacerD was not enabled when the analysis started). The pass
    answers from the same rows, only slower. A self-call is left out. *)
let callers_of callees =
  match CallerIndex.callers_of callees with
  | Some callers ->
      callers
  | None ->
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


(** A protected or private C++ method, or a lambda: whether it runs with a lock held is a question
    about its own callers. *)
let passes_lock_question_on proc_name =
  match (proc_name : Procname.t) with
  | ObjC_Cpp {kind= CPPMethod _} ->
      Procname.is_cpp_lambda proc_name
      || Attributes.load proc_name
         |> Option.exists ~f:(fun attrs ->
             match ProcAttributes.get_access attrs with
             | ProcAttributes.(Protected | Private) ->
                 true
             | _ ->
                 false )
  | _ ->
      false


(** The transitive caller map over the recorded call edges, from [seed]. A round only asks about the
    callers found in the previous one that pass the question on, so the number of rounds is the
    depth of those chains. Memoised by [resolved], so a cycle terminates. *)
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
                if (not (Procname.Set.mem caller resolved)) && passes_lock_question_on caller then
                  Procname.Set.add caller next
                else next ) )
          found Procname.Set.empty
      in
      loop next resolved acc
  in
  loop seed Procname.Set.empty Procname.Map.empty


(* A public or default-access method that is not a constructor, a destructor or a lambda: anyone may
   call it, with no lock held. *)
let is_cpp_entry_point proc_name =
  match (proc_name : Procname.t) with
  | ObjC_Cpp {kind= CPPMethod _}
    when not
           ( Procname.is_cpp_lambda proc_name || Procname.is_constructor proc_name
           || Procname.is_destructor proc_name ) ->
      Attributes.load proc_name
      |> Option.exists ~f:(fun attrs ->
          match ProcAttributes.get_access attrs with
          | ProcAttributes.(Public | Default) ->
              true
          | _ ->
              false )
  | _ ->
      false


(** [entry -> the helpers among [helpers] it reaches], over the recorded call edges, for every entry
    point that reaches one through procedures that pass the lock question on only. *)
let entries_reaching helpers =
  let callers = transitive_callers_of helpers in
  let add_entry helper entry entries =
    Procname.Map.update entry
      (fun reached ->
        Some (Procname.Set.add helper (Option.value reached ~default:Procname.Set.empty)) )
      entries
  in
  let rec up helper visited entries = function
    | [] ->
        entries
    | proc :: rest ->
        let visited, entries, rest =
          Procname.Map.find_opt proc callers
          |> Option.value ~default:[]
          |> List.fold ~init:(visited, entries, rest) ~f:(fun (visited, entries, rest) caller ->
              if Procname.Set.mem caller visited then (visited, entries, rest)
              else
                let visited = Procname.Set.add caller visited in
                if is_cpp_entry_point caller then (visited, add_entry helper caller entries, rest)
                else if passes_lock_question_on caller then (visited, entries, caller :: rest)
                else (visited, entries, rest) )
        in
        up helper visited entries rest
  in
  Procname.Set.fold
    (fun helper entries -> up helper (Procname.Set.singleton helper) entries [helper])
    helpers Procname.Map.empty


(** [helper_exp], read from the helper's own formal or global, takes the same fields, indices and
    dereferences as the end of [caller_exp]: it can be the access that a call inlined into the
    caller as [caller_exp]. *)
let rec inlines_as ~(helper_exp : HilExp.AccessExpression.t)
    ~(caller_exp : HilExp.AccessExpression.t) =
  match (helper_exp, caller_exp) with
  | Base (var, _), Base (var', _) when Var.is_global var ->
      Var.equal var var'
  | Base (var, _), _ ->
      not (Var.is_global var)
  | FieldOffset (helper_exp, field), FieldOffset (caller_exp, field') ->
      Fieldname.equal field field' && inlines_as ~helper_exp ~caller_exp
  | ArrayOffset (helper_exp, _, _), ArrayOffset (caller_exp, _, _)
  | AddressOf helper_exp, AddressOf caller_exp
  | Dereference helper_exp, Dereference caller_exp ->
      inlines_as ~helper_exp ~caller_exp
  | _ ->
      false


let rec count_dereferences (exp : HilExp.AccessExpression.t) =
  match exp with
  | Base _ ->
      0
  | FieldOffset (exp, _) | ArrayOffset (exp, _, _) | AddressOf exp ->
      count_dereferences exp
  | Dereference exp ->
      1 + count_dereferences exp


(** The lock-typed fields of the class and of its superclasses: a field whose type, or the type it
    points to, has a lock model or is a [capability] class; and among them those that are pointers,
    which a store can make denote another mutex. *)
let lock_typed_fields tenv class_name =
  let is_lock_class name =
    Option.is_some (ConcurrencyModels.lock_type_recursion name)
    || Tenv.lookup tenv name
       |> Option.exists ~f:(fun {Struct.annots} ->
           Annotations.ia_ends_with annots Annotations.capability )
  in
  let rec collect ((visited, fields, pointers) as acc) name =
    if Typ.Name.Set.mem name visited then acc
    else
      let visited = Typ.Name.Set.add name visited in
      match Tenv.lookup tenv name with
      | None ->
          (visited, fields, pointers)
      | Some {Struct.fields= struct_fields; supers} ->
          let fields, pointers =
            List.fold struct_fields ~init:(fields, pointers)
              ~f:(fun (fields, pointers) {Struct.name; typ} ->
                match typ.desc with
                | Tstruct lock when is_lock_class lock ->
                    (Fieldname.Set.add name fields, pointers)
                | Tptr ({desc= Tstruct lock}, _) when is_lock_class lock ->
                    (Fieldname.Set.add name fields, Fieldname.Set.add name pointers)
                | _ ->
                    (fields, pointers) )
          in
          List.fold supers ~init:(visited, fields, pointers) ~f:collect
  in
  let _, fields, pointers =
    collect (Typ.Name.Set.empty, Fieldname.Set.empty, Fieldname.Set.empty) class_name
  in
  (fields, pointers)


(** The protected C++ methods of the class that are called by other methods of the class, and only
    with a lock held, and for each of them the accesses that a public method of the class still
    reaches without the lock. The accesses that a method inlines from a callee start with the call
    to the callee in their traces. *)
let protected_methods_with_locked_callers ~analyze summaries =
  let open RacerDDomain in
  let protected_methods =
    List.filter_map summaries ~f:(fun (procname, _) ->
        Option.some_if (is_protected_cpp_method procname) procname )
    |> Procname.Set.of_list
  in
  (* A caller may only hand its own credit to a callee if it never touches a lock itself. The
     credit means "my callers hold the lock for the whole of my body"; a body that unlocks and
     relocks around the call breaks that, and the counts in [LockDomain] cannot see it -- an
     unlock cancels an earlier acquire before it records a release, so a helper holding an
     unrelated guard while giving back the caller's lock is indistinguishable from one that
     touches no lock at all. Asking whether the helper has any lock effect at all is coarse, but
     it is answerable, and it only ever withholds credit. *)
  let touches_locks =
    List.filter_map summaries ~f:(fun (procname, (summary : summary)) ->
        Option.some_if summary.touches_locks procname )
    |> Procname.Set.of_list
  in
  if Procname.Set.is_empty protected_methods then (Procname.Set.empty, Procname.Map.empty)
  else
    (* Each call site is kept with the caller it came from, not collapsed to a boolean. A helper
       reached only from another protected helper is locked exactly when that one is, and that is
       a question about the caller which cannot be answered until the caller has been decided. *)
    let add_call_site caller ({elem; trace} : AccessSnapshot.t) call_sites =
      match trace with
      | call_site :: _
        when Procname.Set.mem (CallSite.pname call_site) protected_methods
             && not (Procname.equal (CallSite.pname call_site) caller) ->
          let is_locked = LockDomain.is_locked elem.lock in
          Procname.Map.update (CallSite.pname call_site)
            (fun sites -> Some ((caller, is_locked) :: Option.value sites ~default:[]))
            call_sites
      | _ ->
          call_sites
    in
    let call_sites =
      List.fold summaries ~init:Procname.Map.empty
        ~f:(fun acc (caller, {accesses; touches_locks}) ->
          let locks_held_on_entry = RacerDModels.num_required_capabilities ~touches_locks caller in
          AccessDomain.fold
            (fun snapshot acc ->
              AccessSnapshot.with_locks_held_on_entry locks_held_on_entry snapshot
              |> fun snapshot -> add_call_site caller snapshot acc )
            accesses acc )
    in
    (* Least fixpoint, so a helper is credited with a lock only once something justifies it. A
       method with no call site at all never enters the map and so is never credited, and a cycle
       of protected helpers with no locked caller outside it is never credited either: starting
       from the empty set, neither member can be the one that justifies the other. *)
    let close_under_locked_callers ~undermined initial =
      let rec loop locked =
        let locked' =
          Procname.Map.fold
            (fun callee sites acc ->
              if Procname.Set.mem callee acc || Procname.Set.mem callee undermined then acc
              else if
                List.for_all sites ~f:(fun (caller, is_locked) ->
                    is_locked
                    || (not (Procname.Set.mem caller touches_locks))
                       && Procname.Set.mem caller locked )
              then Procname.Set.add callee acc
              else acc )
            call_sites locked
        in
        if Int.equal (Procname.Set.cardinal locked') (Procname.Set.cardinal locked) then locked
        else loop locked'
      in
      loop initial
    in
    (* New credit, beyond the per-file rule: a protected helper of this file is also credited when
       every call to it recorded at capture, from any file and from any kind of caller, is made with
       the helper's lock definitely held. The helper's lock is the one lock of its class: the class
       has exactly one lock-typed field, and its methods in this file lock no other field and
       nothing but fields of [this]; otherwise a lock held at a call need not be the one its
       accesses race under. A call grants when its caller holds that field of the receiver on every
       path to the call -- an entry contract, a lock taken under a condition, a moved guard or a
       callee that may release a lock do not count -- or when the caller passes the question on to
       its own callers, makes every such call on its own receiver, touches no lock and is itself
       covered. Neither holds for a caller that tested whether a guard owns its lock. A recorded
       caller with no summary, or whose summary records no call to the helper, vetoes: nothing
       then shows what the call holds.

       The held lock must also be the one at the helper's accesses, and the helper must have no
       caller the table cannot see: a helper that touches a lock itself, or is virtual, gets no new
       credit; nor does one taken as a value by this file or a recorded caller, or whose class (or a
       base or derived class) is the object class of a call through a pointer to member anywhere,
       or of one whose object class is unknown. *)
    let extend_with_recorded_callers ~undermined per_file =
      let in_file_summaries =
        List.fold summaries ~init:Procname.Map.empty ~f:(fun acc (procname, summary) ->
            Procname.Map.add procname summary acc )
      in
      let lock_free_and_not_virtual helper =
        Procname.Map.find_opt helper in_file_summaries
        |> Option.exists ~f:(fun (summary : summary) -> not summary.touches_locks)
        && not
             ( Attributes.load helper
             |> Option.exists ~f:(fun attrs -> attrs.ProcAttributes.is_cpp_virtual) )
      in
      let candidates =
        Procname.Set.diff (Procname.Set.diff protected_methods per_file) undermined
        |> Procname.Set.filter lock_free_and_not_virtual
      in
      if Procname.Set.is_empty candidates then per_file
      else
        let recorded_callers = transitive_callers_of candidates in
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
        let lock_of_class =
          let memo = ref Typ.Name.Map.empty in
          fun helper ->
            Procname.get_class_type_name helper
            |> Option.bind ~f:(fun class_name ->
                match Typ.Name.Map.find_opt class_name !memo with
                | Some lock ->
                    lock
                | None ->
                    let methods =
                      List.filter summaries ~f:(fun (procname, _) ->
                          Procname.get_class_type_name procname
                          |> Option.exists ~f:(Typ.Name.equal class_name) )
                    in
                    let lock =
                      if
                        List.exists methods ~f:(fun (_, {grant_summary}) ->
                            grant_summary.GrantEvidence.other_locks )
                      then None
                      else
                        (* the one lock must be a mutex embedded in the object: a held path cannot
                           tell [o->mu] from [*(o->mu)], and a pointer can be made to denote another
                           mutex while one is held *)
                        let typed, pointers =
                          lock_typed_fields (Exe_env.get_proc_tenv helper) class_name
                        in
                        List.fold methods ~init:typed ~f:(fun fields (_, {grant_summary}) ->
                            Fieldname.Set.union fields grant_summary.GrantEvidence.lock_fields )
                        |> Fieldname.Set.elements
                        |> function
                        | [field]
                          when Fieldname.Set.mem field typed
                               && not (Fieldname.Set.mem field pointers) ->
                            Some field
                        | _ ->
                            None
                    in
                    memo := Typ.Name.Map.add class_name lock !memo ;
                    lock )
        in
        let grants ~field ~covered ~callee caller =
          match summary_of caller with
          | None ->
              false
          | Some {touches_locks; tests_lock_ownership; grant_summary} -> (
            match Procname.Map.find_opt callee grant_summary.GrantEvidence.call_locks with
            | None ->
                false
            | Some {held_fields; on_this} ->
                (not tests_lock_ownership)
                && ( Fieldname.Set.mem field held_fields
                   || (on_this && (not touches_locks) && Procname.Set.mem caller covered) ) )
        in
        let covered_under field =
          let rec loop covered =
            let covered' =
              Procname.Map.fold
                (fun callee callers acc ->
                  if
                    Procname.Set.mem callee acc
                    || Procname.Set.mem callee undermined
                    || List.is_empty callers
                  then acc
                  else if List.for_all callers ~f:(grants ~field ~covered:acc ~callee) then
                    Procname.Set.add callee acc
                  else acc )
                recorded_callers covered
            in
            if Int.equal (Procname.Set.cardinal covered') (Procname.Set.cardinal covered) then
              covered
            else loop covered'
          in
          loop Procname.Set.empty
        in
        let covered =
          let memo = ref Fieldname.Map.empty in
          fun field ->
            match Fieldname.Map.find_opt field !memo with
            | Some covered ->
                covered
            | None ->
                let covered = covered_under field in
                memo := Fieldname.Map.add field covered !memo ;
                covered
        in
        (* the methods taken as values by this file or by a recorded caller *)
        let function_values =
          let of_summary values (summary : summary) =
            Procname.Set.union values summary.grant_summary.GrantEvidence.indirect.function_values
          in
          let values =
            List.fold summaries ~init:Procname.Set.empty ~f:(fun values (_, s) ->
                of_summary values s )
          in
          Procname.Map.fold
            (fun _ callers values ->
              List.fold callers ~init:values ~f:(fun values caller ->
                  Option.fold (summary_of caller) ~init:values ~f:of_summary ) )
            recorded_callers values
        in
        (* the object classes of every call through a pointer to member; [None] when one of them
           is unknown or its procedure has no summary *)
        let member_pointer_classes =
          let builtin = BuiltinDecl.__infer_ptr_to_member_call in
          callers_of (Procname.Set.singleton builtin)
          |> Procname.Map.find_opt builtin |> Option.value ~default:[]
          |> List.fold ~init:(Some Typ.Name.Set.empty) ~f:(fun classes caller ->
              Option.bind classes ~f:(fun classes ->
                  match summary_of caller with
                  | Some
                      { grant_summary=
                          { GrantEvidence.indirect=
                              {member_pointer_unknown= false; member_pointer_classes} } } ->
                      Some (Typ.Name.Set.union classes member_pointer_classes)
                  | _ ->
                      None ) )
        in
        let reachable_through_member_pointer helper =
          match (member_pointer_classes, Procname.get_class_type_name helper) with
          | Some classes, _ when Typ.Name.Set.is_empty classes ->
              false
          | Some classes, Some helper_class ->
              let tenv = Exe_env.get_proc_tenv helper in
              Typ.Name.Set.exists
                (fun name ->
                  Typ.Name.equal name helper_class
                  || PatternMatch.is_subtype tenv name helper_class
                  || PatternMatch.is_subtype tenv helper_class name )
                classes
          | _ ->
              true
        in
        Procname.Set.filter
          (fun helper ->
            (not (Procname.Set.mem helper function_values))
            && (not (reachable_through_member_pointer helper))
            && lock_of_class helper
               |> Option.exists ~f:(fun field -> Procname.Set.mem helper (covered field)) )
          candidates
        |> Procname.Set.union per_file
    in
    let locked_methods =
      close_under_locked_callers ~undermined:Procname.Set.empty Procname.Set.empty
      |> extend_with_recorded_callers ~undermined:Procname.Set.empty
    in
    if Procname.Set.is_empty locked_methods then (locked_methods, Procname.Map.empty)
    else
      (* The call sites above are those of the class's methods in this file, and only the helper
         each access calls first. Two kinds of methods can still run a credited helper without its
         lock, from any translation unit and through any chain of calls, so check every captured
         one before dropping the helper's accesses:
         - a method of a derived class, on the same receiver: its accesses are aggregated
           separately, and the derived class need not have any concurrent method of its own. Any
           unprotected access through the helper takes the helper's credit away;
         - a public method of the helper's own class, the class's entry points. An unprotected
           access to a possibly shared object through the helper keeps that one access of the
           helper from being dropped; the helper's other accesses stay credited. A protected or
           private method of the class is not asked: it may itself be credited, which only its own
           callers can tell, and when one of them is public the unprotected chain is in that public
           method's trace.
         This check only withdraws credit, never grants it. *)
      (* Collected rather than removed in place, then fed back into the fixpoint: a helper that
         was credited only because its caller was credited has to lose the lock too when the
         caller turns out to have an unprotected caller of its own. Removing from the finished
         set would leave the dependent behind. A public method's witness names the helpers along
         the chain itself, so it needs no fixpoint. *)
      let undermined = ref Procname.Set.empty in
      let witnessed = ref Procname.Map.empty in
      let summary_of =
        List.fold summaries ~init:Procname.Map.empty ~f:(fun acc (procname, summary) ->
            Procname.Map.add procname summary acc )
      in
      (* Keep the accesses of [helper] that the call chain [rest] inlined into a caller as
         [snapshot]: those reached through the same calls from the same line where the helper's
         summary kept that path, otherwise every access of the helper to the same location. *)
      let witness helper ~rest (snapshot : AccessSnapshot.t) =
        Procname.Map.find_opt helper summary_of
        |> Option.iter ~f:(fun {RacerDDomain.accesses; touches_locks} ->
            let locks_held_on_entry =
              RacerDModels.num_required_capabilities ~touches_locks helper
            in
            let caller_exp = Access.get_access_exp snapshot.elem.access in
            let inlined =
              AccessDomain.filter
                (fun (access : AccessSnapshot.t) ->
                  same_access_kind access.elem.access snapshot.elem.access
                  && inlines_as ~helper_exp:(Access.get_access_exp access.elem.access) ~caller_exp
                  && AccessSnapshot.is_unprotected
                       (AccessSnapshot.with_locks_held_on_entry locks_held_on_entry access) )
                accesses
            in
            let same_path =
              AccessDomain.filter
                (fun (access : AccessSnapshot.t) ->
                  Location.equal access.loc snapshot.loc
                  && List.equal Procname.equal
                       (List.map access.trace ~f:CallSite.pname)
                       (List.map rest ~f:CallSite.pname) )
                inlined
            in
            let kept = if AccessDomain.is_empty same_path then inlined else same_path in
            if not (AccessDomain.is_empty kept) then
              witnessed :=
                Procname.Map.update helper
                  (fun previous ->
                    Some (Option.value_map previous ~default:kept ~f:(AccessDomain.union kept)) )
                  !witnessed )
      in
      (* A class object taken by value is a fresh copy: the frontend passes it as a reference, but
         does not list it among the reference formals. An access owned unless such copies are
         shared is private to the caller while it stays inside the copy, behind the one dereference
         of that reference; a pointer read from the copy can lead to a shared object. *)
      let stays_in_copy caller_attrs (snapshot : AccessSnapshot.t) =
        let is_by_value_formal index =
          (not (List.mem caller_attrs.ProcAttributes.reference_formals index ~equal:Int.equal))
          && List.nth caller_attrs.ProcAttributes.formals index
             |> Option.exists ~f:(fun (_, (typ : Typ.t), _) ->
                 match typ.desc with Typ.Tptr (_, Typ.Pk_lvalue_reference) -> true | _ -> false )
        in
        match snapshot.elem.ownership_precondition with
        | OwnershipAbstractValue.Unowned ->
            false
        | OwnershipAbstractValue.OwnedIf formals ->
            (not (IInt.Set.is_empty formals))
            && IInt.Set.for_all is_by_value_formal formals
            && Int.equal 1 (count_dereferences (Access.get_access_exp snapshot.elem.access))
      in
      let defined_here = List.map summaries ~f:fst |> Procname.Set.of_list in
      iter_captured_cpp_methods ~f:(fun caller caller_attrs ->
          match Procname.get_class_type_name caller with
          | None ->
              ()
          | Some caller_class -> (
              let is_public attrs = ProcAttributes.(equal_access (get_access attrs) Public) in
              let is_own_class callee =
                Procname.get_class_type_name callee
                |> Option.exists ~f:(Typ.Name.equal caller_class)
              in
              let own_class_caller =
                is_public caller_attrs && Procname.Set.exists is_own_class locked_methods
              in
              let checked_methods =
                if own_class_caller then Procname.Set.filter is_own_class locked_methods
                else
                  Procname.Set.filter
                    (fun callee ->
                      Procname.get_class_type_name callee
                      |> Option.exists ~f:(fun callee_class ->
                          (not (Typ.Name.equal caller_class callee_class))
                          && PatternMatch.is_subtype (Exe_env.get_proc_tenv caller) caller_class
                               callee_class ) )
                    locked_methods
              in
              (* An unprotected access of a public method of the class in this file is aggregated
                 with the helper's and reported on the method, unless the reporter leaves it to the
                 callers because it is owned when a formal other than the receiver is. Then only the
                 positions before another public method of the class count: past it the access is
                 reported on that method, or on this one when that method requires the lock and is
                 called without it. A caller in another file is reported only where it is analysed,
                 so every position counts. *)
              let receiver_index = cpp_receiver_index caller_attrs.ProcAttributes.formals in
              let checked_positions (snapshot : AccessSnapshot.t) =
                if
                  Procname.Set.mem caller defined_here
                  && not (AccessSnapshot.is_conditionally_owned_excluding ~receiver_index snapshot)
                then
                  List.take_while snapshot.trace ~f:(fun call_site ->
                      let callee = CallSite.pname call_site in
                      not
                        (is_own_class callee && Option.exists (Attributes.load callee) ~f:is_public) )
                  |> List.length
                else List.length snapshot.trace
              in
              let stays_in_copy = stays_in_copy caller_attrs in
              if (not (Procname.Set.is_empty checked_methods)) && should_report_on_proc caller then
                match analyze caller |> AnalysisResult.to_option with
                | None ->
                    (* A missing summary of a derived method cannot establish the lock precondition.
                       A public method of the class only withdraws credit with an access it is
                       known to make. *)
                    if not own_class_caller then
                      undermined := Procname.Set.union !undermined checked_methods
                | Some {RacerDDomain.accesses; touches_locks} ->
                    let locks_held_on_entry =
                      RacerDModels.num_required_capabilities ~touches_locks caller
                    in
                    AccessDomain.iter
                      (fun snapshot ->
                        let snapshot =
                          AccessSnapshot.with_locks_held_on_entry locks_held_on_entry snapshot
                        in
                        if AccessSnapshot.is_unprotected snapshot then
                          if not own_class_caller then
                            List.iter snapshot.trace ~f:(fun call_site ->
                                let callee = CallSite.pname call_site in
                                if Procname.Set.mem callee checked_methods then
                                  undermined := Procname.Set.add callee !undermined )
                          else if not (stays_in_copy snapshot) then
                            let rec visit positions trace =
                              match trace with
                              | call_site :: rest when positions > 0 ->
                                  let callee = CallSite.pname call_site in
                                  if Procname.Set.mem callee checked_methods then
                                    witness callee ~rest snapshot ;
                                  visit (positions - 1) rest
                              | _ ->
                                  ()
                            in
                            visit (checked_positions snapshot) snapshot.trace )
                      accesses ) ) ;
      (* The entry points of other classes, in any file: every one that reaches a credited helper
         through protected or private methods and lambdas only, as the recorded call edges show --
         e.g. a public method of a nested class holding a pointer to the object. The helper's own
         class and its derived classes were asked above. An unprotected access through the helper,
         not owned through another formal and not inside a copy taken by value, keeps that access
         from being dropped. A missing summary takes the helper's credit away: nothing then shows
         what the entry point does. This only withdraws credit, never grants it. *)
      Procname.Map.iter
        (fun entry reached ->
          let asked_above helper =
            match (Procname.get_class_type_name entry, Procname.get_class_type_name helper) with
            | Some entry_class, Some helper_class ->
                Typ.Name.equal entry_class helper_class
                || PatternMatch.is_subtype (Exe_env.get_proc_tenv entry) entry_class helper_class
            | _ ->
                false
          in
          let reached = Procname.Set.filter (fun helper -> not (asked_above helper)) reached in
          if (not (Procname.Set.is_empty reached)) && should_report_on_proc entry then
            match (analyze entry |> AnalysisResult.to_option, Attributes.load entry) with
            | Some {RacerDDomain.accesses; touches_locks}, Some entry_attrs ->
                let locks_held_on_entry =
                  RacerDModels.num_required_capabilities ~touches_locks entry
                in
                let receiver_index = cpp_receiver_index entry_attrs.ProcAttributes.formals in
                AccessDomain.iter
                  (fun snapshot ->
                    let snapshot =
                      AccessSnapshot.with_locks_held_on_entry locks_held_on_entry snapshot
                    in
                    if
                      AccessSnapshot.is_unprotected snapshot
                      && (not
                            (AccessSnapshot.is_conditionally_owned_excluding ~receiver_index
                               snapshot ) )
                      && not (stays_in_copy entry_attrs snapshot)
                    then
                      let rec visit = function
                        | call_site :: rest ->
                            let callee = CallSite.pname call_site in
                            if Procname.Set.mem callee reached then witness callee ~rest snapshot ;
                            if not (is_cpp_entry_point callee) then visit rest
                        | [] ->
                            ()
                      in
                      visit snapshot.trace )
                  accesses
            | _ ->
                undermined := Procname.Set.union !undermined reached )
        (entries_reaching locked_methods) ;
      let locked =
        if Procname.Set.is_empty !undermined then locked_methods
        else
          close_under_locked_callers ~undermined:!undermined Procname.Set.empty
          |> extend_with_recorded_callers ~undermined:!undermined
      in
      (locked, !witnessed)


(* create a map from [abstraction of a memory loc] -> accesses that
   may touch that memory loc. the abstraction of a location is an access
   path like x.f.g whose concretization is the set of memory cells
   that x.f.g may point to during execution *)
let make_results_table ~analyze ~on_credit summaries =
  let open RacerDDomain in
  let locked_protected_methods, witnessed_accesses =
    protected_methods_with_locked_callers ~analyze summaries
  in
  if not (Procname.Set.is_empty locked_protected_methods) then on_credit () ;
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
    let witnessed =
      Procname.Map.find_opt procname witnessed_accesses |> Option.value ~default:AccessDomain.empty
    in
    AccessDomain.fold
      (fun snapshot acc ->
        let is_witnessed = AccessDomain.mem snapshot witnessed in
        let snapshot = AccessSnapshot.with_locks_held_on_entry locks_held_on_entry snapshot in
        if drop_unprotected && AccessSnapshot.is_unprotected snapshot && not is_witnessed then acc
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
let analyze ({InterproceduralAnalysis.analyze_file_dependency; source_file} as file_t) =
  (* a credited helper makes this file's results depend on other files: see
     [CallerIndex.record_credit_file] *)
  let recorded = ref false in
  let on_credit () =
    if not !recorded then (
      recorded := true ;
      CallerIndex.record_credit_file source_file )
  in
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
      make_results_table ~analyze:analyze_file_dependency ~on_credit methods
      |> synchronized_container_filter classname
      |> report_unsafe_accesses ~issue_log classname )
    class_map IssueLog.empty
  |> combine_call_site_reports
