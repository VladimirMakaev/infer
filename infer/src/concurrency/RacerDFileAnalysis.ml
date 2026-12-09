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


(** Where the closure of a lambda reported as a stored callback is created. *)
type creation = {creator: Procname.t; excused: Location.t list}

type reported_access =
  { threads: RacerDDomain.ThreadsDomain.t
  ; snapshot: RacerDDomain.AccessSnapshot.t
  ; tenv: Tenv.t
  ; procname: Procname.t
  ; stored: creation option  (** when [procname] is a lambda reported as a stored callback *) }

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
let get_reporting_explanation_cpp ~stored = function
  | GuardedByViolation ->
      ( IssueType.guardedby_violation
      , F.asprintf "@\n Reporting because field is annotated %a" MF.pp_monospaced "guarded_by" )
  | WriteWriteRace _ | ReadWriteRace _ | UnannotatedInterface -> (
    match stored with
    | None ->
        (IssueType.lock_consistency_violation, "")
    | Some {creator} ->
        ( IssueType.lock_consistency_violation
        , F.asprintf
            "@\n\
            \ Reporting because %a starts a thread with the lambda or publishes it as a callback, \
             so it may run in parallel with the methods of the class."
            describe_pname creator ) )


(** Explain why we are reporting this access *)
let get_reporting_explanation ~stored report_kind tenv pname thread =
  if Procname.is_java pname || Procname.is_csharp pname then
    get_reporting_explanation_java report_kind tenv pname thread
  else get_reporting_explanation_cpp ~stored report_kind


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
    ({threads; snapshot; tenv; procname= pname; stored} : reported_access) issue_log =
  let open RacerDDomain in
  let final_pname = List.last snapshot.trace |> Option.value_map ~default:pname ~f:CallSite.pname in
  let final_sink_site = CallSite.make final_pname snapshot.loc in
  let initial_sink_site = CallSite.make pname (AccessSnapshot.get_loc snapshot) in
  let loc = CallSite.loc initial_sink_site in
  let ltr, original_end, conflict_end = make_trace ~report_kind snapshot in
  (* what the potential bug is *)
  let description = make_description pname final_sink_site initial_sink_site snapshot in
  (* why we are reporting it *)
  let issue_type, explanation = get_reporting_explanation ~stored report_kind tenv pname threads in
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


(* only a lambda stored as a callback is reported on *)
let describe_reported_procedure fmt pname =
  F.fprintf fmt "%s %a"
    (if Procname.is_cpp_lambda pname then "Lambda" else "Non-private method")
    describe_pname pname


let make_read_write_race_description ~read_is_sync (conflict : reported_access) pname
    final_sink_site initial_sink_site final_sink =
  let pp_conflict fmt {procname} =
    F.pp_print_string fmt (Procname.to_simplified_string ~withclass:true procname)
  in
  Format.asprintf
    "Read/Write race. %a%s reads%s from %a, which races with the%s write in method %a."
    describe_reported_procedure pname
    (if CallSite.equal final_sink_site initial_sink_site then "" else " indirectly")
    (if read_is_sync then " with synchronization" else " without synchronization")
    pp_access final_sink
    (if read_is_sync then " unsynchronized" else "")
    (MF.wrap_monospaced pp_conflict) conflict


let make_guardedby_violation_description pname final_sink_site initial_sink_site final_sink =
  Format.asprintf "GuardedBy violation. %a%s accesses %a outside of synchronization."
    describe_reported_procedure pname
    (if CallSite.equal final_sink_site initial_sink_site then "" else " indirectly")
    pp_access final_sink


let make_unprotected_write_description pname final_sink_site initial_sink_site final_sink =
  Format.asprintf "Unprotected write. %a%s %s %a outside of synchronization."
    describe_reported_procedure pname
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
        (* A callback is reported on for its own accesses only: its writes race with nothing here,
           as the only writer it may well run under a lock of its own. Neither do the writes its
           creator makes where every execution runs them before creating its closure and never
           after: they happen before it can run. *)
        let is_conflict {snapshot= other; procname= writer; stored= writer_stored} =
          AccessSnapshot.is_write other
          && (not (AccessSnapshot.is_unprotected other))
          && Option.is_none writer_stored
          && not
               (Option.exists reported_access.stored ~f:(fun {creator; excused} ->
                    Procname.equal writer creator
                    && List.mem excused (AccessSnapshot.get_loc other) ~equal:Location.equal ) )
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
let report_unsafe_accesses ~issue_log ~methods_reported classname aggregated_access_map =
  let open RacerDDomain in
  let report_accesses_on_location ~sorted reportable_accesses init =
    (* The methods of the class are reported as if there were no callback, a callback (which is
       concurrent by itself) for its own accesses, which race with the writes of the methods. *)
    let is_method ({stored} : reported_access) = Option.is_none stored in
    let methods = List.filter reportable_accesses ~f:is_method in
    let init =
      if
        (not methods_reported)
        ||
        (* Don't report on location if all accesses are on non-concurrent contexts *)
        List.for_all methods ~f:(fun ({threads} : reported_access) ->
            ThreadsDomain.is_any threads |> not )
      then init
      else List.fold (List.filter sorted ~f:is_method) ~init ~f:(report_unsafe_access methods)
    in
    List.fold
      (List.filter sorted ~f:(fun access -> not (is_method access)))
      ~init ~f:(report_unsafe_access methods)
  in
  let report_guardedby_violations_on_location sorted init =
    if Config.racerd_guardedby && methods_reported then
      List.fold sorted ~init ~f:(fun acc ({stored} as r) ->
          if Option.is_none stored && should_report_guardedby_violation classname r then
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
          |> Option.iter ~f:(fun attrs -> if attrs.ProcAttributes.is_defined then f procname)
      | _ ->
          () )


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
  if Procname.Set.is_empty protected_methods then Procname.Set.empty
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
    let locked_methods =
      close_under_locked_callers ~undermined:Procname.Set.empty Procname.Set.empty
    in
    if Procname.Set.is_empty locked_methods then locked_methods
    else
      (* A derived class can call a protected helper on the same receiver without the base
         class's lock. Its accesses are aggregated separately, and the derived class need not
         have any concurrent method of its own. Check captured derived callers, including those
         defined in another translation unit, before dropping the base helper's accesses. *)
      (* Collected rather than removed in place, then fed back into the fixpoint: a helper that
         was credited only because its caller was credited has to lose the lock too when the
         caller turns out to have an unprotected derived caller. Removing from the finished set
         would leave the dependent behind. *)
      let undermined = ref Procname.Set.empty in
      iter_captured_cpp_methods ~f:(fun caller ->
          match Procname.get_class_type_name caller with
          | None ->
              ()
          | Some caller_class -> (
              let derived_methods =
                Procname.Set.filter
                  (fun callee ->
                    Procname.get_class_type_name callee
                    |> Option.exists ~f:(fun callee_class ->
                        (not (Typ.Name.equal caller_class callee_class))
                        && PatternMatch.is_subtype (Exe_env.get_proc_tenv caller) caller_class
                             callee_class ) )
                  locked_methods
              in
              if (not (Procname.Set.is_empty derived_methods)) && should_report_on_proc caller then
                match analyze caller |> AnalysisResult.to_option with
                | None ->
                    (* A missing caller summary cannot establish the lock precondition. *)
                    undermined := Procname.Set.union !undermined derived_methods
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
                          List.iter snapshot.trace ~f:(fun call_site ->
                              let callee = CallSite.pname call_site in
                              if Procname.Set.mem callee derived_methods then
                                undermined := Procname.Set.add callee !undermined ) )
                      accesses ) ) ;
      if Procname.Set.is_empty !undermined then locked_methods
      else close_under_locked_callers ~undermined:!undermined Procname.Set.empty


(** A lambda capturing [this] by reference that runs as a callback, in parallel with the methods of
    the class whose [this] it captures, although no analysed procedure calls it. The procedure that
    creates its closure gives the evidence:
    - it passes the closure, or an object built from it, to a thread's constructor; or
    - it publishes it: stores it, directly or through an object built from it (a [std::function],
      the [std::unique_ptr] of a [std::make_unique]), in a field of an object reached through a
      pointer or reference parameter, the receiver included, or through a global. Not when the
      procedure overwrites that field before anything can see it, nor when the methods of the class
      visible here only call it with a lock held and never hand it out.

    The lambda is then reported on for its own accesses, like a method that may run in parallel with
    the others. The reporting on the methods of the class stays as it was. *)
module StoredLambda = struct
  type t = {owner: Typ.Name.t; creation: creation}

  (* [[*this]] captures a copy of the object, which nothing else can reach *)
  let owner_of_lambda lambda =
    if not (Procname.is_cpp_lambda lambda) then None
    else
      Attributes.load lambda
      |> Option.bind ~f:(fun {ProcAttributes.captured} ->
          List.find_map captured ~f:(fun {CapturedVar.pvar; typ; capture_mode} ->
              match (capture_mode, typ.Typ.desc) with
              | ByReference, Tptr ({desc= Tstruct owner}, _) when Pvar.is_this pvar ->
                  Some owner
              | _ ->
                  None ) )


  (** A step from a variable to the memory an expression designates. *)
  type step = Deref | Field of Fieldname.t | Index [@@deriving equal]

  let rec is_prefix ~prefix steps =
    match (prefix, steps) with
    | [], _ ->
        true
    | p :: prefix, s :: steps ->
        equal_step p s && is_prefix ~prefix steps
    | _ :: _, [] ->
        false


  let fields steps = List.filter_map steps ~f:(function Field f -> Some f | Deref | Index -> None)

  let without_derefs steps =
    List.filter steps ~f:(function Deref -> false | Field _ | Index -> true)


  (** Where an expression of a procedure points. [Own] is a local variable, or a class parameter
      passed by value, which is the procedure's own copy, with what is selected in it. [Shared] is
      reached through a pointer or a reference parameter, the receiver included, or a global: it
      outlives the call. *)
  type place = Own of Pvar.t * step list | Shared of Pvar.t * step list

  type resolver = {resolve: Exp.t -> (Pvar.t * step list) option; place: Exp.t -> place option}

  let resolver proc_desc =
    let formals = Procdesc.get_pvar_formals proc_desc in
    let reference_formals = (Procdesc.get_attributes proc_desc).ProcAttributes.reference_formals in
    let is_formal pvar = List.exists formals ~f:(fun (formal, _) -> Pvar.equal formal pvar) in
    let is_reference (typ : Typ.t) =
      match typ.desc with
      | Tptr (_, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
          true
      | _ ->
          false
    in
    (* the clang frontend passes a class parameter by value as a reference to the callee's copy *)
    let is_by_value_formal pvar =
      List.findi formals ~f:(fun _ (formal, _) -> Pvar.equal formal pvar)
      |> Option.exists ~f:(fun (index, (_, typ)) ->
          is_reference typ && not (List.mem reference_formals index ~equal:Int.equal) )
    in
    let reference_locals =
      List.filter_map (Procdesc.get_locals proc_desc) ~f:(fun {ProcAttributes.name; typ} ->
          Option.some_if (is_reference typ) name )
    in
    let loads = ref Ident.Map.empty in
    let moves = ref Ident.Map.empty in
    (* a reference is bound once, to what its only store gives it *)
    let bound = ref Pvar.Map.empty in
    Procdesc.iter_instrs
      (fun _ (instr : Sil.instr) ->
        match instr with
        | Load {id; e} ->
            loads := Ident.Map.add id e !loads
        | Call ((id, _), Exp.Const (Const.Cfun callee), [(arg, _)], _, _)
          when Procname.is_std_move callee || Procname.is_std_forward callee ->
            moves := Ident.Map.add id arg !moves
        | Store {e1= Lvar pvar; e2}
          when (not (is_formal pvar))
               && List.mem reference_locals (Pvar.get_name pvar) ~equal:Mangled.equal ->
            bound :=
              Pvar.Map.update pvar (function None -> Some (Some e2) | Some _ -> Some None) !bound
        | _ ->
            () )
      proc_desc ;
    let rec resolve fuel (exp : Exp.t) =
      if fuel <= 0 then None
      else
        match exp with
        | Lvar pvar ->
            Some (pvar, [])
        | Lfield ({exp}, field, _) ->
            resolve (fuel - 1) exp
            |> Option.map ~f:(fun (pvar, steps) -> (pvar, steps @ [Field field]))
        | Lindex (exp, _) ->
            resolve (fuel - 1) exp |> Option.map ~f:(fun (pvar, steps) -> (pvar, steps @ [Index]))
        | Cast (_, exp) ->
            resolve (fuel - 1) exp
        | Var id -> (
          match Ident.Map.find_opt id !moves with
          | Some moved ->
              (* [std::move(x)] is [x] *)
              resolve (fuel - 1) moved
          | None -> (
            match Ident.Map.find_opt id !loads with
            | Some (Exp.Lvar pvar) when Option.is_some (Pvar.Map.find_opt pvar !bound |> Option.join)
              ->
                (* loading a reference gives the address of what it is bound to *)
                Pvar.Map.find_opt pvar !bound |> Option.join |> Option.bind ~f:(resolve (fuel - 1))
            | Some loaded ->
                resolve (fuel - 1) loaded
                |> Option.map ~f:(fun (pvar, steps) -> (pvar, steps @ [Deref]))
            | None ->
                None ) )
        | _ ->
            None
    in
    let resolve = resolve 32 in
    let place exp =
      resolve exp
      |> Option.bind ~f:(fun (pvar, steps) ->
          if Pvar.is_global pvar then Some (Shared (pvar, steps))
          else if is_by_value_formal pvar then
            match steps with
            | Deref :: steps ->
                Some (Own (pvar, steps))
            | _ ->
                Some (Own (pvar, steps))
          else if is_formal pvar then
            (* a member of an object the caller shares, not the parameter's own slot *)
            Option.some_if
              ( List.mem steps Deref ~equal:equal_step
              && List.exists steps ~f:(function Field _ -> true | Deref | Index -> false) )
              (Shared (pvar, steps))
          else if List.mem steps Deref ~equal:equal_step then (* through a local pointer *) None
          else Some (Own (pvar, steps)) )
    in
    {resolve; place}


  let thread_constructors =
    QualifiedCppName.Match.of_fuzzy_qual_names ["std::thread::thread"; "std::jthread::jthread"]


  (* the result of these factories is built from their arguments *)
  let factories =
    QualifiedCppName.Match.of_fuzzy_qual_names
      ["std::make_unique"; "std::make_shared"; "std::allocate_shared"]


  (* the name of a template's instance carries its arguments, as in [std::function]'s
     [operator=<F>] taking any callable *)
  let is_assignment (callee : Procname.t) =
    match callee with
    | ObjC_Cpp {method_name} ->
        String.equal method_name "operator=" || String.is_prefix method_name ~prefix:"operator=<"
    | _ ->
        false


  (** What a constructor, an assignment or a factory fills, and from what. *)
  let into_from callee (call_flags : CallFlags.t) args =
    if Procname.is_constructor callee || is_assignment callee then
      match args with into :: from -> Some (into, from) | [] -> None
    else if
      call_flags.cf_assign_last_arg
      && QualifiedCppName.Match.match_qualifiers factories (Procname.get_qualifiers callee)
    then match List.rev args with into :: from -> Some (into, from) | [] -> None
    else None


  type position = {node: Procdesc.Node.t; index: int}

  let iter_positions proc_desc ~f =
    Procdesc.iter_nodes
      (fun node ->
        Instrs.foldi (Procdesc.Node.get_instrs node) ~init:() ~f:(fun index () instr ->
            f {node; index} instr ) )
      proc_desc


  (** [reaches p1 p2]: an execution can go from the instruction at [p1] to the one at [p2]. *)
  let reachability () =
    let memo = Procdesc.NodeHash.create 16 in
    let successors node =
      match Procdesc.NodeHash.find_opt memo node with
      | Some reached ->
          reached
      | None ->
          let rec close reached = function
            | [] ->
                reached
            | next :: todo ->
                if Procdesc.NodeSet.mem next reached then close reached todo
                else close (Procdesc.NodeSet.add next reached) (Procdesc.Node.get_succs next @ todo)
          in
          let reached = close Procdesc.NodeSet.empty (Procdesc.Node.get_succs node) in
          Procdesc.NodeHash.add memo node reached ;
          reached
    in
    fun p1 p2 ->
      (Procdesc.Node.equal p1.node p2.node && p1.index < p2.index)
      || Procdesc.NodeSet.mem p2.node (successors p1.node)


  (** What a procedure creating closures shows: the lambdas whose closure goes to a thread; the
      publications (lambda, variable, steps to the field) nothing overwrites before they can be
      seen; and, for a lambda, the locations of the instructions every execution runs before it
      creates the closure and never after. *)
  type evidence =
    { launched: Procname.Set.t
    ; published: (Procname.t * Pvar.t * step list) list
    ; excused: Procname.t -> Location.t list }

  let scan proc_desc lambdas =
    let {resolve; place} = resolver proc_desc in
    let holders = ref [] in
    let launched = ref Procname.Set.empty in
    let published = ref [] in
    let changed = ref false in
    let held (exp : Exp.t) =
      match exp with
      | Closure {name} ->
          if Procname.Set.mem name lambdas then Procname.Set.singleton name else Procname.Set.empty
      | _ -> (
        (* the value of a local is what it holds *)
        match resolve exp with
        | Some (pvar, steps) when not (Pvar.is_global pvar) ->
            let key = without_derefs steps in
            List.fold !holders ~init:Procname.Set.empty ~f:(fun acc ((holder, held_at), names) ->
                if
                  Pvar.equal holder pvar
                  && (is_prefix ~prefix:held_at key || is_prefix ~prefix:key held_at)
                then Procname.Set.union names acc
                else acc )
        | _ ->
            Procname.Set.empty )
    in
    let equal_key = [%equal: Pvar.t * step list] in
    let hold key names =
      match List.Assoc.find !holders key ~equal:equal_key with
      | Some old when Procname.Set.subset names old ->
          ()
      | old ->
          changed := true ;
          let names = Option.fold old ~init:names ~f:Procname.Set.union in
          holders := (key, names) :: List.Assoc.remove !holders key ~equal:equal_key
    in
    let publish position (pvar, steps) names =
      Procname.Set.iter
        (fun lambda ->
          let same (other, pvar', steps', position') =
            Procname.equal lambda other && Pvar.equal pvar pvar'
            && [%equal: step list] steps steps'
            && Procdesc.Node.equal position.node position'.node
            && Int.equal position.index position'.index
          in
          if not (List.exists !published ~f:same) then (
            changed := true ;
            published := (lambda, pvar, steps, position) :: !published ) )
        names
    in
    let flow position ~into names =
      if not (Procname.Set.is_empty names) then
        match place into with
        | Some (Own (pvar, steps)) ->
            hold (pvar, without_derefs steps) names
        | Some (Shared (pvar, steps)) ->
            publish position (pvar, steps) names
        | None ->
            ()
    in
    let step position (instr : Sil.instr) =
      match instr with
      | Store {e1; e2} ->
          flow position ~into:e1 (held e2)
      | Call (_, Exp.Const (Const.Cfun callee), args, _, call_flags) -> (
          let args = List.map args ~f:fst in
          ( if
              Procname.is_constructor callee
              && QualifiedCppName.Match.match_qualifiers thread_constructors
                   (Procname.get_qualifiers callee)
            then
              let names =
                List.fold
                  (List.tl args |> Option.value ~default:[])
                  ~init:Procname.Set.empty
                  ~f:(fun acc arg -> Procname.Set.union acc (held arg))
              in
              if not (Procname.Set.subset names !launched) then (
                changed := true ;
                launched := Procname.Set.union names !launched ) ) ;
          match into_from callee call_flags args with
          | Some (into, from) ->
              flow position ~into
                (List.fold from ~init:Procname.Set.empty ~f:(fun acc exp ->
                     Procname.Set.union acc (held exp) ) )
          | None ->
              () )
      | _ ->
          ()
    in
    (* the frontend does not number the nodes in execution order *)
    let rec fixpoint fuel =
      changed := false ;
      iter_positions proc_desc ~f:step ;
      if !changed && fuel > 0 then fixpoint (fuel - 1)
    in
    fixpoint 8 ;
    (* Overwritten before anything can see it: on the straight-line run of instructions after the
       store, the field is assigned again from something else before any instruction touches it or
       the object holding it, and before the run ends. *)
    let killed (lambda, pvar, steps, position) =
      let touches ~inside exp =
        match resolve exp with
        | Some (pvar', steps') when Pvar.equal pvar pvar' ->
            is_prefix ~prefix:steps steps' || ((not inside) && is_prefix ~prefix:steps' steps)
        | _ ->
            false
      in
      let same exp =
        match place exp with
        | Some (Shared (pvar', steps')) ->
            Pvar.equal pvar pvar' && [%equal: step list] steps steps'
        | _ ->
            false
      in
      let rec walk node index =
        let instrs = Procdesc.Node.get_instrs node in
        if Instrs.nth_exists instrs index then
          match (Instrs.nth_exn instrs index : Sil.instr) with
          | Call (_, Exp.Const (Const.Cfun callee), args, _, call_flags) -> (
              let args = List.map args ~f:fst in
              match into_from callee call_flags args with
              | Some (into, from) when same into ->
                  not (List.exists from ~f:(fun exp -> Procname.Set.mem lambda (held exp)))
              | _ ->
                  (not (List.exists args ~f:(touches ~inside:false))) && walk node (index + 1) )
          | Call _ ->
              false
          | Load {e} ->
              (not (touches ~inside:true e)) && walk node (index + 1)
          | Store {e1; e2} ->
              (not (touches ~inside:false e1 || touches ~inside:false e2)) && walk node (index + 1)
          | Prune _ | Metadata _ ->
              walk node (index + 1)
        else
          match Procdesc.Node.get_succs node with
          | [next] when Int.equal (List.length (Procdesc.Node.get_preds next)) 1 ->
              walk next 0
          | _ ->
              false
      in
      walk position.node (position.index + 1)
    in
    let published =
      List.filter_map !published ~f:(fun ((lambda, pvar, steps, _) as publication) ->
          Option.some_if (not (killed publication)) (lambda, pvar, steps) )
    in
    let created = ref [] in
    let positions = ref [] in
    iter_positions proc_desc ~f:(fun position (instr : Sil.instr) ->
        positions := (position, Sil.location_of_instr instr) :: !positions ;
        let create (exp : Exp.t) =
          match exp with
          | Closure {name} when Procname.Set.mem name lambdas ->
              created := (name, position) :: !created
          | _ ->
              ()
        in
        match instr with
        | Store {e2} ->
            create e2
        | Call (_, _, args, _, _) ->
            List.iter args ~f:(fun (arg, _) -> create arg)
        | _ ->
            () ) ;
    let reaches = reachability () in
    let excused lambda =
      let creations =
        List.filter_map !created ~f:(fun (name, position) ->
            Option.some_if (Procname.equal name lambda) position )
      in
      if List.is_empty creations then []
      else
        let before position =
          List.for_all creations ~f:(fun creation ->
              reaches position creation && not (reaches creation position) )
        in
        List.fold !positions ~init:Location.Map.empty ~f:(fun acc (position, loc) ->
            Location.Map.update loc
              (fun excused -> Some (before position && Option.value excused ~default:true))
              acc )
        |> fun excused ->
        Location.Map.fold (fun loc excused acc -> if excused then loc :: acc else acc) excused []
    in
    {launched= !launched; published; excused}


  let is_query (callee : Procname.t) =
    match callee with
    | ObjC_Cpp {method_name} ->
        List.mem
          ["operator_bool"; "operator bool"; "operator!"; "operator=="; "operator!="]
          method_name ~equal:String.equal
    | _ ->
        false


  (* the read of the field the frontend records for passing it to the call at [loc] *)
  let locked_at ~analyze member loc fields =
    match analyze member |> AnalysisResult.to_option with
    | None ->
        false
    | Some {RacerDDomain.accesses} ->
        RacerDDomain.AccessDomain.exists
          (fun (snapshot : RacerDDomain.AccessSnapshot.t) ->
            List.is_empty snapshot.trace && Location.equal snapshot.loc loc
            && RacerDDomain.LockDomain.is_locked snapshot.elem.lock
            &&
            let base, accesses =
              HilExp.AccessExpression.to_accesses
                (RacerDDomain.Access.get_access_exp snapshot.elem.access)
            in
            Var.is_this (fst (HilExp.AccessExpression.get_base base))
            && [%equal: Fieldname.t list]
                 (List.filter_map accesses ~f:(function
                   | MemoryAccess.FieldAccess field ->
                       Some field
                   | _ ->
                       None ))
                 fields )
          accesses


  (** The methods of the class seen here call the callback held in the field of [this] at [fields],
      all with a lock held, and never hand it, or the object holding it, out: it runs on their
      callers' threads, under the lock. *)
  let called_only_under_lock ~analyze ~members owner held_in =
    let invocations = ref [] in
    let escapes = ref false in
    List.iter members ~f:(fun (member, proc_desc) ->
        let {resolve} = resolver proc_desc in
        let fields_of exp =
          match resolve exp with
          | Some (pvar, steps) when Pvar.is_this pvar ->
              Some (fields steps)
          | _ ->
              None
        in
        let equal_fields = [%equal: Fieldname.t list] in
        let strictly_inside ~outer inner =
          List.is_prefix inner ~prefix:outer ~equal:Fieldname.equal
          && not (equal_fields inner outer)
        in
        Procdesc.iter_instrs
          (fun _ (instr : Sil.instr) ->
            match instr with
            | Call (_, Exp.Const (Const.Cfun callee), args, loc, _) ->
                List.iteri args ~f:(fun index (arg, _) ->
                    match fields_of arg with
                    | Some found when equal_fields found held_in ->
                        if Int.equal index 0 && Procname.is_cpp_call_operator callee then
                          invocations := (member, loc) :: !invocations
                        else if
                          Int.equal index 0
                          && ( Procname.is_constructor callee || is_assignment callee
                             || Procname.is_destructor callee || is_query callee )
                        then ()
                        else escapes := true
                    | Some found when strictly_inside ~outer:found held_in ->
                        (* a method of the class is seen here itself *)
                        let own_method =
                          Int.equal index 0
                          && Procname.get_class_type_name callee
                             |> Option.exists ~f:(Typ.Name.equal owner)
                        in
                        if not own_method then escapes := true
                    | _ ->
                        () )
            | Load {e} -> (
              match fields_of e with
              | Some found when strictly_inside ~outer:held_in found ->
                  escapes := true
              | _ ->
                  () )
            | _ ->
                () )
          proc_desc ) ;
    (not !escapes)
    && (not (List.is_empty !invocations))
    && List.for_all !invocations ~f:(fun (member, loc) -> locked_at ~analyze member loc held_in)


  (** The callbacks among the lambdas of [procedures], which hold their creators too: a closure
      capturing [this] is created in a method of the class of [this], or in a lambda nested in one.
  *)
  let find ~analyze procedures =
    let owners =
      List.filter_map procedures ~f:(fun lambda ->
          owner_of_lambda lambda |> Option.map ~f:(fun owner -> (lambda, owner)) )
    in
    if List.is_empty owners then Procname.Map.empty
    else
      let lambdas = Procname.Set.of_list (List.map owners ~f:fst) in
      let owner_of = Procname.Map.of_seq (Stdlib.List.to_seq owners) in
      let class_of procname =
        match Procname.Map.find_opt procname owner_of with
        | Some owner ->
            Some owner
        | None ->
            Procname.get_class_type_name procname
      in
      let owner_classes = Typ.Name.Set.of_list (List.map owners ~f:snd) in
      (* the procedures of the owner classes, with their bodies, by class *)
      let members =
        List.fold procedures ~init:Typ.Name.Map.empty ~f:(fun acc procname ->
            match class_of procname with
            | Some owner when Typ.Name.Set.mem owner owner_classes -> (
              match Procdesc.load procname with
              | Some proc_desc ->
                  Typ.Name.Map.update owner
                    (fun others -> Some ((procname, proc_desc) :: Option.value others ~default:[]))
                    acc
              | None ->
                  acc )
            | _ ->
                acc )
      in
      let concurrent_in owner (creator, (evidence : evidence)) lambda =
        let members = Typ.Name.Map.find_opt owner members |> Option.value ~default:[] in
        let concurrent =
          Procname.Set.mem lambda evidence.launched
          || List.exists evidence.published ~f:(fun (published, pvar, steps) ->
              Procname.equal published lambda
              && not
                   ( Pvar.is_this pvar
                   && called_only_under_lock ~analyze ~members owner (fields steps) ) )
        in
        Option.some_if concurrent creator
      in
      Typ.Name.Map.fold
        (fun owner owner_members acc ->
          let evidences =
            List.map owner_members ~f:(fun (creator, proc_desc) ->
                (creator, scan proc_desc lambdas) )
          in
          List.fold owners ~init:acc ~f:(fun acc (lambda, lambda_owner) ->
              if not (Typ.Name.equal owner lambda_owner) then acc
              else
                (* the least creator, so that the result does not depend on the order *)
                List.filter_map evidences ~f:(fun evidence -> concurrent_in owner evidence lambda)
                |> List.min_elt ~compare:Procname.compare
                |> Option.value_map ~default:acc ~f:(fun creator ->
                    let evidence = List.Assoc.find_exn evidences creator ~equal:Procname.equal in
                    let creation = {creator; excused= evidence.excused lambda} in
                    Procname.Map.add lambda {owner; creation} acc ) ) )
        members Procname.Map.empty


  (** The summary of a callback as a method that may run in parallel with the others. A thread the
      lambda itself confines an access to is kept. *)
  let as_concurrent_entry (summary : RacerDDomain.summary) =
    let open RacerDDomain in
    let concurrent : ThreadsDomain.t -> ThreadsDomain.t = function
      | AnyThreadButSelf ->
          AnyThreadButSelf
      | NoThread | AnyThread ->
          AnyThread
    in
    let accesses =
      AccessDomain.map
        (AccessSnapshot.map ~f:(fun (elem : AccessSnapshot.AccessSnapshotElem.t) ->
             {elem with thread= concurrent elem.thread} ) )
        summary.accesses
    in
    {summary with threads= concurrent summary.threads; accesses}
end

(* create a map from [abstraction of a memory loc] -> accesses that
   may touch that memory loc. the abstraction of a location is an access
   path like x.f.g whose concretization is the set of memory cells
   that x.f.g may point to during execution *)
let make_results_table ~analyze ~stored_lambdas summaries =
  let open RacerDDomain in
  let locked_protected_methods =
    (* the credit stays a matter of the methods of the class: a stored lambda calling a protected
       helper without the lock is reported itself, at the call *)
    List.filter summaries ~f:(fun (procname, _) -> not (Procname.Map.mem procname stored_lambdas))
    |> protected_methods_with_locked_callers ~analyze
  in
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
    let stored =
      Procname.Map.find_opt procname stored_lambdas
      |> Option.map ~f:(fun {StoredLambda.creation} -> creation)
    in
    AccessDomain.fold
      (fun snapshot acc ->
        let snapshot = AccessSnapshot.with_locks_held_on_entry locks_held_on_entry snapshot in
        if drop_unprotected && AccessSnapshot.is_unprotected snapshot then acc
        else ReportMap.add {threads; snapshot; tenv; procname; stored} acc )
      accesses acc
  in
  List.fold summaries ~init:ReportMap.empty ~f:(fun acc (procname, summary) ->
      if should_report_on_proc procname || Procname.Map.mem procname stored_lambdas then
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
    each class individually. A callback goes with the class whose [this] it captures, which is kept
    for it; whether the methods of the class are reported is decided without it. *)
let aggregate_by_class ~stored_lambdas {InterproceduralAnalysis.procedures; analyze_file_dependency}
    =
  List.fold procedures ~init:Typ.Name.Map.empty ~f:(fun acc procname ->
      let stored = Procname.Map.find_opt procname stored_lambdas in
      ( match stored with
        | Some {StoredLambda.owner} ->
            Some owner
        | None ->
            Procname.get_class_type_name procname )
      |> Option.bind ~f:(fun classname ->
          analyze_file_dependency procname |> AnalysisResult.to_option
          |> Option.map ~f:(fun summary ->
              let summary =
                if Option.is_some stored then StoredLambda.as_concurrent_entry summary else summary
              in
              Typ.Name.Map.update classname
                (fun summaries_opt ->
                  Some ((procname, summary) :: Option.value ~default:[] summaries_opt) )
                acc ) )
      |> Option.value ~default:acc )
  |> Typ.Name.Map.filter_map (fun classname summaries ->
      let is_callback (procname, _) = Procname.Map.mem procname stored_lambdas in
      let methods_reported =
        should_report_on_class classname
          (List.filter summaries ~f:(fun summary -> not (is_callback summary)))
      in
      Option.some_if
        (methods_reported || List.exists summaries ~f:is_callback)
        (summaries, methods_reported) )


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
let analyze ({InterproceduralAnalysis.procedures; analyze_file_dependency} as file_t) =
  let synchronized_container_filter = function
    | Typ.JavaClass _ ->
        let tenv = Tenv.Global.load () |> Option.value_exn in
        ReportMap.filter_container_accesses
          (should_keep_container_access analyze_file_dependency tenv)
    | _ ->
        Fn.id
  in
  let stored_lambdas = StoredLambda.find ~analyze:analyze_file_dependency procedures in
  let class_map = aggregate_by_class ~stored_lambdas file_t in
  Typ.Name.Map.fold
    (fun classname (methods, methods_reported) issue_log ->
      make_results_table ~analyze:analyze_file_dependency ~stored_lambdas methods
      |> synchronized_container_filter classname
      |> report_unsafe_accesses ~issue_log ~methods_reported classname )
    class_map IssueLog.empty
  |> combine_call_site_reports
