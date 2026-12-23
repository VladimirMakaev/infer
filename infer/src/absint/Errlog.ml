(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module Hashtbl = Stdlib.Hashtbl
module L = Logging
module F = Format

type node_tag =
  | Condition of bool
  | Exception of Typ.name
  | Procedure_start of Procname.t
  | Procedure_end of Procname.t
[@@deriving compare]

(** Element of a loc trace *)
type loc_trace_elem =
  { lt_level: int  (** nesting level of procedure calls *)
  ; lt_loc: Location.t  (** source location at the current step in the trace *)
  ; lt_description: string  (** description of the current step in the trace *)
  ; lt_node_tags: node_tag list  (** tags describing the node at the current location *) }
[@@deriving compare]

let pp_loc_trace_elem fmt {lt_level; lt_loc} = F.fprintf fmt "%d %a" lt_level Location.pp lt_loc

let pp_loc_trace fmt l = PrettyPrintable.pp_collection ~pp_item:pp_loc_trace_elem fmt l

let make_trace_element lt_level lt_loc lt_description lt_node_tags =
  {lt_level; lt_loc; lt_description; lt_node_tags}


(** Trace of locations *)
type loc_trace = loc_trace_elem list [@@deriving compare]

let concat_traces labelled_traces =
  List.fold_right labelled_traces ~init:[] ~f:(fun labelled_trace res ->
      match labelled_trace with
      | _, [] ->
          res
      | "", trace ->
          trace @ res
      | label, ({lt_loc} :: _ as trace) ->
          (make_trace_element 0 lt_loc label [] :: trace) @ res )


type node =
  | UnknownNode
  | FrontendNode of {node_key: Procdesc.NodeKey.t}
  | BackendNode of {node: Procdesc.Node.t}

type err_key = {severity: IssueType.severity; issue_type: IssueType.t; err_desc: Localise.error_desc}
[@@deriving compare]

type origin =
  { shown: string list option
        (* the value the trace of this entry shows, when the report that made it named one *)
  ; values: string list list
        (* the values of every report this entry stands for: [shown], then those of the reports
           merged into it *)
  ; protected: bool
        (* the entry names a value, but a report merged into it named none, or was made at another
           node or in another procedure: where that report was made cannot be checked, so the entry
           is never dropped *)
  }

let no_origin = {shown= None; values= []; protected= false}

(** Data associated to a specific error *)
type err_data =
  { node_id: int
  ; node_key: Procdesc.NodeKey.t option
  ; session: int
  ; loc: Location.t
  ; loc_in_ml_source: L.ocaml_pos option
  ; loc_trace: loc_trace
  ; visibility: IssueType.visibility
  ; access: string option
  ; extras: Jsonbug_t.extra option (* NOTE: Please consider adding new fields as part of extras *)
  ; autofix: Jsonbug_t.autofix list
  ; dedup_key: string list option
        (* Which finding this entry is about, when several entries can be the same one. Reporting
           is per analysis, and one procedure is analysed once per specialization, so a finding
           the analyses describe differently -- a leak reported at a different way out each time
           -- reaches the log as several entries that the log cannot tell are one, because it
           keys an entry on its message. Entries that carry an equal key are collapsed when the
           report is written. This field is deliberately NOT part of [extras]: it is internal
           bookkeeping and is never written to report.json. *)
  ; origin: origin
        (* Which values this entry reports, when the checker names them. The log keeps one entry per
           message and location however many paths reported there, so an entry stands for the
           values of all of them, and the report writer drops an entry only when other entries show
           each of these values (JsonReports). Internal bookkeeping, never written to report.json. *)
  }

(* [kept] stays, with its trace, and now also stands for the report [absorbed]. Physically unchanged
   when that adds nothing. *)
let absorb ~same_procedure kept absorbed =
  if phys_equal kept absorbed && same_procedure then kept
  else
    let {shown; values; protected} = kept.origin in
    let protected =
      protected || absorbed.origin.protected
      || Option.is_some shown
         && ( Option.is_none absorbed.origin.shown
            || (not same_procedure)
            || not (Int.equal kept.node_id absorbed.node_id) )
    in
    let fresh =
      List.fold absorbed.origin.values ~init:[] ~f:(fun fresh value ->
          if
            List.mem values value ~equal:[%equal: string list]
            || List.mem fresh value ~equal:[%equal: string list]
          then fresh
          else value :: fresh )
    in
    if Bool.equal protected kept.origin.protected && List.is_empty fresh then kept
    else {kept with origin= {shown; values= values @ List.rev fresh; protected}}


let compare_err_data =
  let compare_err_data_by_location err_data1 err_data2 =
    Location.compare err_data1.loc err_data2.loc
  in
  let compare_err_data_by_trace err_data1 err_data2 =
    compare_loc_trace err_data1.loc_trace err_data2.loc_trace
  in
  match Config.deduplicate_by with
  | `Location ->
      compare_err_data_by_location
  | `Trace ->
      compare_err_data_by_trace


module ErrDataSet =
(* set err_data with no repeated loc *)
Stdlib.Set.Make (struct
  type t = err_data [@@deriving compare]
end)

(** Hash table to implement error logs *)
module ErrLogHash = struct
  module Key = struct
    type t = err_key

    (* NOTE: changing the hash function can change the order in which issues are reported. *)
    let hash key = Hashtbl.hash (key.severity, key.issue_type, Localise.error_desc_hash key.err_desc)

    let equal key1 key2 =
      [%equal: IssueType.severity * IssueType.t] (key1.severity, key1.issue_type)
        (key2.severity, key2.issue_type)
      && Localise.error_desc_equal key1.err_desc key2.err_desc
  end

  include Hashtbl.Make (Key)
end

(** Type of the error log, to be reset once per function. Map severity, footprint / re - execution
    flag, error name, error description, severity, to set of err_data. *)
type t = ErrDataSet.t ErrLogHash.t

(** Empty error log *)
let empty () = ErrLogHash.create 16

(** type of the function to be passed to iter *)
type iter_fun = err_key -> err_data -> unit

(** Apply f to nodes and error names *)
let iter (f : iter_fun) (err_log : t) =
  ErrLogHash.iter
    (fun err_key set -> ErrDataSet.iter (fun err_data -> f err_key err_data) set)
    err_log


let fold (f : err_key -> err_data -> 'a -> 'a) t acc =
  ErrLogHash.fold
    (fun err_key set acc -> ErrDataSet.fold (fun err_data acc -> f err_key err_data acc) set acc)
    t acc


(** Print errors from error log *)
let pp_errors fmt (errlog : t) =
  let f key _ =
    if IssueType.equal_severity key.severity Error then
      F.fprintf fmt "%a@ " IssueType.pp key.issue_type
  in
  ErrLogHash.iter f errlog


(** Print warnings from error log *)
let pp_warnings fmt (errlog : t) =
  let f key _ =
    if IssueType.equal_severity key.severity Warning then
      F.fprintf fmt "%a %a@ " IssueType.pp key.issue_type Localise.pp_error_desc key.err_desc
  in
  ErrLogHash.iter f errlog


(** Print an error log in html format *)
let pp_html source path_to_root fmt (errlog : t) =
  let pp_eds fmt err_datas =
    let pp_nodeid_session_loc fmt err_data =
      Io_infer.Html.pp_session_link source path_to_root fmt
        (err_data.node_id, err_data.session, err_data.loc.Location.line)
    in
    ErrDataSet.iter (pp_nodeid_session_loc fmt) err_datas
  in
  let pp_err_log ek key err_datas =
    if IssueType.equal_severity key.severity ek then
      F.fprintf fmt "<br>%a %a %a" IssueType.pp key.issue_type Localise.pp_error_desc key.err_desc
        pp_eds err_datas
  in
  let pp severity =
    F.fprintf fmt "%a%s DURING FOOTPRINT@\n" Io_infer.Html.pp_hline ()
      (IssueType.string_of_severity severity) ;
    ErrLogHash.iter (pp_err_log severity) errlog
  in
  List.iter IssueType.all_of_severity ~f:pp


(* [kept] holds one entry for each entry of [new_eds] and of [current_eds], the one of the two that
   is kept where both have one; the entry kept also stands for the report of the other, which
   nothing will show *)
let keep_origins kept ~new_eds ~current_eds =
  ErrDataSet.fold
    (fun new_ed kept ->
      match (ErrDataSet.find_opt new_ed current_eds, ErrDataSet.find_opt new_ed kept) with
      | Some current_ed, Some kept_ed ->
          let absorbed = if phys_equal kept_ed new_ed then current_ed else new_ed in
          let kept_ed' = absorb ~same_procedure:true kept_ed absorbed in
          if phys_equal kept_ed' kept_ed then kept
          else ErrDataSet.add kept_ed' (ErrDataSet.remove kept_ed kept)
      | _ ->
          kept )
    new_eds kept


(** Add an error description to the error log unless there is one already at the same location (or
    with the same trace, depending on Config.deduplicate_by); return true if added *)
let add_issue tbl err_key (err_datas : ErrDataSet.t) : bool =
  match ErrLogHash.find_opt tbl err_key with
  | None ->
      ErrLogHash.add tbl err_key err_datas ;
      true
  | Some current_eds ->
      let added = not (ErrDataSet.subset err_datas current_eds) in
      let kept = if added then ErrDataSet.union err_datas current_eds else current_eds in
      let kept = keep_origins kept ~new_eds:err_datas ~current_eds in
      if not (phys_equal kept current_eds) then ErrLogHash.replace tbl err_key kept ;
      added


(** Update an old error log with a new one *)
let update errlog_old errlog_new =
  ErrLogHash.iter (fun err_key l -> ignore (add_issue errlog_old err_key l)) errlog_new


let log_issue ?severity_override err_log ~loc ~node ~session ~ltr ~access ~extras ?(autofix = [])
    ?dedup_key ?origin checker (error : IssueToReport.t) =
  if not (IssueType.checker_can_report checker error.issue_type) then
    L.die InternalError
      "Issue type \"%s\" cannot be reported by the checker \"%s\". The only checker that is \
       allowed to report this issue type is \"%s\". If this is incorrect please either update the \
       issue in IssueType or create a new issue type for \"%s\"."
      error.issue_type.unique_id (Checker.get_id checker)
      (Checker.get_id error.issue_type.checker)
      (Checker.get_id checker) ;
  let severity = Option.value severity_override ~default:error.issue_type.default_severity in
  let hide_java_loc_zero =
    (* hide java errors at location zero unless in -developer_mode *)
    (not Config.developer_mode) && Language.curr_language_is Java && Int.equal loc.Location.line 0
  in
  let hide_memory_error =
    match Localise.error_desc_get_bucket error.description with
    | Some bucket when String.equal bucket Mleak_buckets.ml_bucket_unknown_origin ->
        true
    | _ ->
        false
  in
  let should_report =
    IssueType.equal_visibility error.issue_type.visibility User
    || (Config.developer_mode && IssueType.equal_visibility error.issue_type.visibility Developer)
  in
  if not (should_report && (not hide_java_loc_zero) && not hide_memory_error) then false
  else
    let added =
      let node_id, node_key =
        match node with
        | UnknownNode ->
            (0, None)
        | FrontendNode {node_key} ->
            (0, Some node_key)
        | BackendNode {node} ->
            ((Procdesc.Node.get_id node :> int), Some (Procdesc.Node.compute_key node))
      in
      let err_data =
        { node_id
        ; node_key
        ; session
        ; loc
        ; loc_in_ml_source= error.ocaml_pos
        ; loc_trace= ltr
        ; visibility= error.issue_type.visibility
        ; access
        ; extras
        ; autofix
        ; dedup_key
        ; origin=
            Option.value_map origin ~default:no_origin ~f:(fun value ->
                {shown= Some value; values= [value]; protected= false} ) }
      in
      let err_key = {severity; issue_type= error.issue_type; err_desc= error.description} in
      add_issue err_log err_key (ErrDataSet.singleton err_data)
    in
    if added then (
      L.debug Analysis Medium "@\n%a@\n@?"
        (IssueToReport.pp_err ~severity_override:severity loc error.issue_type error.description
           error.ocaml_pos )
        () ;
      if not (IssueType.equal_severity severity Error) then (
        let warn_str =
          let pp fmt =
            Format.fprintf fmt "%s %a" error.issue_type.unique_id Localise.pp_error_desc
              error.description
          in
          F.asprintf "%t" pp
        in
        let d =
          match (severity : IssueType.severity) with
          | Error ->
              L.d_error
          | Warning ->
              L.d_warning
          | Info | Advice ->
              L.d_info
        in
        d warn_str ;
        L.d_ln () ) ) ;
    added


let merge ~into x =
  let modified = ref false in
  ErrLogHash.iter
    (fun k v ->
      match ErrLogHash.find_opt into k with
      | None ->
          modified := true ;
          ErrLogHash.add into k v
      | Some current_eds ->
          (* the entries of [x] are not added, but those at a place [into] has an entry for are
             reported there too: that entry stands for their values as well *)
          let kept = keep_origins current_eds ~new_eds:v ~current_eds in
          if not (phys_equal kept current_eds) then (
            modified := true ;
            ErrLogHash.replace into k kept ) )
    x ;
  if !modified then `Modified else `Intact


let loc_trace_length loc_trace = List.length loc_trace

let loc_trace_max_depth loc_trace =
  List.fold loc_trace ~init:0 ~f:(fun max {lt_level} -> if lt_level > max then lt_level else max)


let issue_type_override err_data =
  let open IOption.Let_syntax in
  let* extras = err_data.extras in
  let* taint_extras = extras.Jsonbug_t.taint_extra in
  taint_extras.Jsonbug_t.report_as_issue_type


let category_override err_data =
  let open IOption.Let_syntax in
  let* extras = err_data.extras in
  let* taint_extras = extras.Jsonbug_t.taint_extra in
  taint_extras.Jsonbug_t.report_as_category
