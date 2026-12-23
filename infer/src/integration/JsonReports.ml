(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd
module L = Logging
module F = Format

let error_desc_to_qualifier_string error_desc =
  let pp fmt = Localise.pp_error_qualifier fmt error_desc in
  let s = F.asprintf "%t" pp in
  let s = String.strip s in
  (* end error description with a dot *)
  if String.is_suffix ~suffix:"." s then s else s ^ "."


let error_desc_to_suggestion_string error_desc =
  Option.map error_desc.Localise.suggestion ~f:(fun suggestion ->
      let s = F.asprintf "%s" suggestion in
      (* end error suggestion with a dot *)
      if String.is_suffix ~suffix:"." s then s else s ^ "." )


let error_desc_to_dotty_string error_desc = Localise.error_desc_get_dotty error_desc

let compute_key (bug_type : string) (proc_name : Procname.t) (filename : string) =
  let base_filename = Filename.basename filename
  and simple_procedure_name = Procname.get_method proc_name in
  String.concat ~sep:"|" [base_filename; simple_procedure_name; bug_type]


let sanitize_qualifier qualifier =
  (* Removing the line,column, line and column in lambda's name
     (e.g. test::lambda.cpp:10:15::operator()),
     and infer temporary variable (e.g., n$67) information from the
     error message as well as the index of the annonymmous class to make the hash invariant
     when moving the source code in the file *)
  let qualifier_regexp =
    Re.(
      seq
        [ alt (["line"; "column"; "parameter"; "argument"; "$"; ":"] |> List.map ~f:str)
        ; str " " |> rep
        ; opt @@ char '`'
        ; opt @@ char '#'
        ; rep1 digit
        ; opt @@ char '`' ]
      |> no_case |> compile )
  in
  Re.replace_string qualifier_regexp ~by:"$_" qualifier


let compute_hash =
  let num_regexp = Str.regexp ":[0-9]+\\(_[0-9a-f]+\\)?" in
  let hack_closure_num_regexp = Str.regexp "[0-9]*\\.__invoke$" in
  fun ~(severity : string)
    ~(bug_type : string)
    ~(proc_name : Procname.t)
    ~(file : string)
    ~(qualifier : string)
  ->
    let base_filename = Filename.basename file in
    let hashable_procedure_name = Procname.hashable_name proc_name in
    let location_independent_proc_name =
      Str.global_replace num_regexp "$_" hashable_procedure_name
      |> Str.replace_first hack_closure_num_regexp ".__invoke"
    in
    let location_independent_qualifier = sanitize_qualifier qualifier in
    Utils.better_hash
      ( severity
      , bug_type
      , location_independent_proc_name
      , base_filename
      , location_independent_qualifier )
    |> Stdlib.Digest.to_hex


let loc_trace_to_jsonbug_record trace_list =
  let trace_item_to_record trace_item =
    let loc : Location.t = trace_item.Errlog.lt_loc in
    let trace =
      { Jsonbug_j.level= trace_item.Errlog.lt_level
      ; filename= SourceFile.to_string ~force_relative:Config.report_force_relative_path loc.file
      ; line_number= loc.line
      ; column_number= loc.col
      ; description= trace_item.Errlog.lt_description }
    in
    Location.get_macro_file_line_opt trace_item.Errlog.lt_loc
    |> Option.value_map ~default:[trace] ~f:(fun (macro_source, macro_line) ->
        let trace = {trace with Jsonbug_j.description= "macro expanded here"} in
        let macro_trace =
          { Jsonbug_j.level= trace_item.Errlog.lt_level
          ; filename=
              SourceFile.to_string ~force_relative:Config.report_force_relative_path macro_source
          ; line_number= macro_line
          ; column_number= -1
          ; description= trace_item.Errlog.lt_description }
        in
        [trace; macro_trace] )
  in
  let record_list = List.concat_map ~f:trace_item_to_record trace_list in
  record_list


let should_not_censor ~issue_id =
  List.exists Config.no_censor_report ~f:(fun issue_type_re ->
      Str.string_match issue_type_re issue_id 0 )


(* The reason an issue should be censored (that is, not reported). The empty
   string (that is "no reason") means that the issue should be reported. *)
let censored_reason ~issue_id source_file =
  if should_not_censor ~issue_id then None
  else
    let filename = SourceFile.to_rel_path source_file in
    let rejected_by ((issue_type_polarity, issue_type_re), (filename_polarity, filename_re), reason)
        =
      let accepted =
        (* matches issue_type_re implies matches filename_re *)
        (not (Bool.equal issue_type_polarity (Str.string_match issue_type_re issue_id 0)))
        || Bool.equal filename_polarity (Str.string_match filename_re filename 0)
      in
      Option.some_if (not accepted) reason
    in
    List.find_map Config.censor_report ~f:rejected_by


let potential_exception_message = "potential exception at line"

module type Printer = sig
  type elt

  val pp_open : F.formatter -> unit -> unit

  val pp_close : F.formatter -> unit -> unit

  val pp : F.formatter -> elt -> unit
end

module MakeJsonListPrinter (P : sig
  type elt

  val to_string : elt -> string option
end) : Printer with type elt = P.elt = struct
  include P

  let is_first_item = ref true

  let pp_open fmt () =
    is_first_item := true ;
    F.fprintf fmt "[@?"


  let pp_close fmt () = F.fprintf fmt "]@\n@?"

  let pp fmt elt =
    match to_string elt with
    | Some s ->
        if !is_first_item then is_first_item := false else F.pp_print_char fmt ',' ;
        F.fprintf fmt "%s@?" s
    | None ->
        ()
end

type json_issue_printer_typ =
  { error_filter: SourceFile.t -> IssueType.t -> bool
  ; proc_name: Procname.t
  ; proc_location_opt: Location.t option
  ; err_key: Errlog.err_key
  ; err_data: Errlog.err_data }

let procedure_id_of_procname proc_name =
  match Procname.get_language proc_name with
  | Language.Java ->
      Procname.to_unique_id proc_name
  | _ ->
      Procname.to_string proc_name


let is_in_clang_header source_file =
  String.is_substring
    (SourceFile.to_string source_file)
    ~substring:"/facebook-clang-plugins/clang/install/include/"


let issue_in_report_block_list_specs ~file ~issue ~proc =
  let is_in_report_block_list_spec ~file ~issue ~proc report_block_list_spec =
    let filter_class =
      match
        (Procname.get_class_name proc, report_block_list_spec.Report_block_list_spec_t.class_name)
      with
      | Some class_name, Some fp_class_name ->
          String.is_substring ~substring:fp_class_name class_name
      | _ ->
          true
    in
    let filter_proc =
      let proc_name = Procname.get_method proc in
      String.is_substring ~substring:report_block_list_spec.Report_block_list_spec_t.procedure_name
        proc_name
    in
    let filter_file =
      String.is_substring ~substring:report_block_list_spec.Report_block_list_spec_t.file
        (SourceFile.to_rel_path file)
    in
    let filter_error =
      String.equal issue.IssueType.unique_id
        report_block_list_spec.Report_block_list_spec_t.bug_type
    in
    filter_class && filter_proc && filter_file && filter_error
  in
  List.exists ~f:(is_in_report_block_list_spec ~file ~issue ~proc) Config.report_block_list_spec


(** The file an issue is attributed to: the procedure's file when we know where the procedure is,
    otherwise the file the issue itself points at.

    An [Invalid] file means something went wrong before reporting, and this is where we say which
    issue it was. The check lives here, with the lookup, rather than next to the code that formats
    the issue: anything that inspects the path dies on [Invalid] anyway -- the report filters reach
    [SourceFile.is_matching], which resolves the path before it so much as looks at its pattern list
    -- and those deaths name only the OCaml call site that tripped over it. Naming the issue and its
    trace instead is the whole point of this message. *)
let source_file_of_issue ~proc_location_opt ~(err_key : Errlog.err_key) ~(err_data : Errlog.err_data)
    =
  let source_file =
    match proc_location_opt with Some {Location.file} -> file | None -> err_data.loc.Location.file
  in
  if SourceFile.is_invalid source_file then
    L.(die InternalError)
      "Invalid source file for %a %a@.Trace: %a@." IssueType.pp err_key.issue_type
      Localise.pp_error_desc err_key.err_desc Errlog.pp_loc_trace err_data.loc_trace ;
  source_file


(** Whether an issue passes the per-issue report filters. Apply this before de-duplicating issues:
    de-duplication merges issues that differ only by procedure name and keeps an arbitrary one of
    them, so filtering afterwards lets a filter that names one procedure delete a finding that
    another procedure reports at the same place. *)
let is_reportable ~error_filter ~proc_name ~proc_location_opt ~(err_key : Errlog.err_key) ~err_data
    =
  let source_file = source_file_of_issue ~proc_location_opt ~err_key ~err_data in
  error_filter source_file err_key.issue_type
  && (not (is_in_clang_header source_file))
  && not
       (issue_in_report_block_list_specs ~file:source_file ~issue:err_key.issue_type ~proc:proc_name)


module SourceSuppressions = struct
  let cache = ref SourceFile.Map.empty

  let unreadable_files = ref 0

  let is_suppressed source_file ~issue_type ~line =
    let suppressions =
      match SourceFile.Map.find_opt source_file !cache with
      | Some s ->
          s
      | None -> (
          let filename = SourceFile.to_abs_path source_file in
          L.debug Report Verbose "Parsing suppressions for %s@\n" filename ;
          match Utils.read_file filename with
          | Error _ ->
              L.debug Report Quiet "Could not read file %s, not applying its suppressions@\n"
                filename ;
              incr unreadable_files ;
              IString.Map.empty
          | Ok lines ->
              let suppressions, errors = Suppressions.parse_lines ~file:filename lines in
              List.iter errors ~f:(fun (Suppressions.UserError error) ->
                  L.user_error "%s" (error ()) ) ;
              suppressions )
    in
    cache := SourceFile.Map.add source_file suppressions !cache ;
    Suppressions.is_suppressed ~suppressions ~issue_type ~line


  let warn_unreadable_files () =
    if !unreadable_files > 0 then
      L.user_warning
        "Could not read %d source file(s) with issues: their in-source suppressions were not \
         applied. See --suppressions.@\n"
        !unreadable_files
end

(** Regex pattern to extract policy name out of a pulse qualifier message. *)
let policy_pattern = Str.regexp {|\([^.]+\)\.|}

(** If configured using Config.pulse_taint_policy_as_issue_type, for pulse taint issues extracts the
    policy name out of the qualifier message. Otherwise the default issue_type.hum is provided. *)
let get_hum (issue_type : IssueType.t) qualifier : string =
  if Config.pulse_taint_policy_as_issue_type && IssueType.(equal taint_error) issue_type then
    try
      ignore (Str.search_forward policy_pattern qualifier 0) ;
      Str.matched_group 1 qualifier
    with Stdlib.Not_found -> issue_type.hum
  else issue_type.hum


(** If configured using Config.pulse_taint_policy_as_issue_type, for pulse taint issues converts hum
    to uppercase and replaces special characters by `_`. Otherwise the default issue_type.unique_id
    is provided. *)
let get_unique_id (issue_type : IssueType.t) hum : string =
  if Config.pulse_taint_policy_as_issue_type && IssueType.(equal taint_error) issue_type then
    Str.global_replace (Str.regexp "[, -]") "_" (String.uppercase hum)
  else issue_type.unique_id


(** the bug type an issue is written out with, and its human-readable name *)
let bug_type_and_hum ~(err_key : Errlog.err_key) ~err_data =
  let qualifier = error_desc_to_qualifier_string err_key.err_desc in
  let bug_type_hum = get_hum err_key.issue_type qualifier in
  (* an issue type explicitly set on the taint policy takes precedence over the issue type derived
     from the policy name by [--pulse-taint-policy-as-issue-type] *)
  let bug_type =
    Option.value
      (Errlog.issue_type_override err_data)
      ~default:(get_unique_id err_key.issue_type bug_type_hum)
  in
  (bug_type, bug_type_hum)


(** whether an issue written out is suppressed in the source, by an [@infer-ignore] comment *)
let is_suppressed_in_source source_file ~bug_type ~(err_data : Errlog.err_data) =
  Config.suppressions
  && SourceSuppressions.is_suppressed source_file ~issue_type:bug_type
       ~line:err_data.loc.Location.line


(** Whether a reportable issue is shown to the user: neither censored nor suppressed in the source,
    as [TextReport] decides from what [JsonIssuePrinter] writes. *)
let is_shown ~proc_location_opt ~err_key ~err_data =
  let source_file = source_file_of_issue ~proc_location_opt ~err_key ~err_data in
  let bug_type, _ = bug_type_and_hum ~err_key ~err_data in
  Option.is_none (censored_reason ~issue_id:bug_type source_file)
  && not (is_suppressed_in_source source_file ~bug_type ~err_data)


module JsonIssuePrinter = MakeJsonListPrinter (struct
  type elt = json_issue_printer_typ

  (* Temporary function that will be deleted once we migrate to the new autofix format *)
  let get_autofixes (err_data : Errlog.err_data) proc_name =
    let autofix_require_post_filter = Language.equal (Procname.get_language proc_name) Hack in
    match err_data.autofix with
    | [] ->
        (None, None, None)
    | autofix_fst :: _ ->
        let autofixes_converted =
          List.map err_data.autofix ~f:(fun (autofix : Jsonbug_t.autofix) ->
              let transformations =
                match autofix.additional with
                | None ->
                    []
                | Some additional ->
                    List.map additional ~f:(fun (additional_field : Jsonbug_t.additional_autofix) ->
                        let transformation : Jsonbug_t.transformation =
                          { column= additional_field.column
                          ; file= SourceFile.to_string err_data.loc.Location.file
                          ; line= additional_field.line
                          ; original= additional_field.original
                          ; replacement= additional_field.replacement }
                        in
                        transformation )
              in
              match (autofix.original, autofix.replacement) with
              | Some original, Some replacement ->
                  let new_transformation : Jsonbug_t.transformation =
                    { column= err_data.loc.Location.col
                    ; file= SourceFile.to_string err_data.loc.Location.file
                    ; line= err_data.loc.Location.line
                    ; original
                    ; replacement }
                  in
                  transformations @ [new_transformation]
              | _, _ ->
                  transformations )
        in
        if autofix_require_post_filter then (None, None, Some autofixes_converted)
        else (Some autofix_fst, Some autofixes_converted, None)


  let to_string ({error_filter; proc_name; proc_location_opt; err_key; err_data} : elt) =
    let source_file = source_file_of_issue ~proc_location_opt ~err_key ~err_data in
    let procedure_start_line =
      match proc_location_opt with Some proc_loc -> proc_loc.Location.line | None -> 0
    in
    if is_reportable ~error_filter ~proc_name ~proc_location_opt ~err_key ~err_data then
      let severity = IssueType.string_of_severity err_key.severity in
      let category =
        Option.value
          (Errlog.category_override err_data)
          ~default:(IssueType.string_of_category err_key.issue_type.category)
      in
      let file =
        SourceFile.to_string ~force_relative:Config.report_force_relative_path source_file
      in
      let json_ml_loc =
        match err_data.loc_in_ml_source with
        | Some (file, lnum, cnum, enum) when Config.reports_include_ml_loc ->
            Some Jsonbug_j.{file; lnum; cnum; enum}
        | _ ->
            None
      in
      let qualifier = error_desc_to_qualifier_string err_key.err_desc in
      (* the hash follows the identity of the error, which a reworded message keeps *)
      let hash_qualifier =
        Localise.identity_desc err_key.err_desc
        |> Option.value_map ~default:qualifier ~f:error_desc_to_qualifier_string
      in
      let suggestion = error_desc_to_suggestion_string err_key.err_desc in
      let autofix, autofixes, autofix_candidates = get_autofixes err_data proc_name in
      let bug_type, bug_type_hum = bug_type_and_hum ~err_key ~err_data in
      let suppressed = is_suppressed_in_source source_file ~bug_type ~err_data in
      let bug =
        { Jsonbug_j.bug_type
        ; qualifier
        ; severity
        ; category
        ; suggestion
        ; autofix
        ; autofixes
        ; autofix_candidates
        ; line= err_data.loc.Location.line
        ; column= err_data.loc.Location.col
        ; procedure= procedure_id_of_procname proc_name
        ; procedure_start_line
        ; file
        ; bug_trace= loc_trace_to_jsonbug_record err_data.loc_trace
        ; bug_trace_length= Errlog.loc_trace_length err_data.loc_trace
        ; bug_trace_max_depth= Errlog.loc_trace_max_depth err_data.loc_trace
        ; node_key= Option.map ~f:Procdesc.NodeKey.to_string err_data.node_key
        ; key= compute_key bug_type proc_name file
        ; hash= compute_hash ~severity ~bug_type ~proc_name ~file ~qualifier:hash_qualifier
        ; dotty= error_desc_to_dotty_string err_key.err_desc
        ; infer_source_loc= json_ml_loc
        ; bug_type_hum
        ; traceview_id= None
        ; censored_reason= censored_reason ~issue_id:bug_type source_file
        ; access= err_data.access
        ; extras= err_data.extras
        ; suppressed }
      in
      Some (Jsonbug_j.string_of_jsonbug bug)
    else None
end)

module NoQualifierHashProcInfo = struct
  type t = {hash: string; loc: Jsonbug_t.loc; procedure_name: string; procedure_id: string}

  let get loc proc_name =
    let file =
      SourceFile.to_string ~force_relative:Config.report_force_relative_path loc.Location.file
    in
    let hash = compute_hash ~severity:"" ~bug_type:"" ~proc_name ~file ~qualifier:"" in
    let loc = {Jsonbug_t.file; lnum= loc.Location.line; cnum= loc.Location.col; enum= -1} in
    let procedure_name = Procname.get_method proc_name in
    let procedure_id = procedure_id_of_procname proc_name in
    {hash; loc; procedure_name; procedure_id}
end

module JsonCostsPrinterElt = struct
  type elt = {loc: Location.t; proc_name: Procname.t; cost_opt: CostDomain.summary option}

  let to_string {loc; proc_name; cost_opt} =
    match cost_opt with
    | Some {post; is_on_ui_thread}
      when (not (Procname.is_java_access_method proc_name)) && not (is_in_clang_header loc.file) ->
        let hum cost =
          let degree_with_term = CostDomain.BasicCost.get_degree_with_term cost in
          { Jsoncost_t.hum_polynomial= Format.asprintf "%a" CostDomain.BasicCost.pp_hum cost
          ; hum_degree=
              Format.asprintf "%a"
                (CostDomain.BasicCost.pp_degree ~only_bigO:false)
                degree_with_term
          ; big_o=
              Format.asprintf "%a" (CostDomain.BasicCost.pp_degree ~only_bigO:true) degree_with_term
          }
        in
        let cost_info cost =
          { Jsoncost_t.polynomial_version= CostDomain.BasicCost.version
          ; polynomial= CostDomain.BasicCost.encode cost
          ; degree=
              Option.map (CostDomain.BasicCost.degree cost) ~f:Polynomials.Degree.encode_to_int
          ; hum= hum cost
          ; trace= loc_trace_to_jsonbug_record (CostDomain.BasicCost.polynomial_traces cost) }
        in
        let cost_item =
          let {NoQualifierHashProcInfo.hash; loc; procedure_name; procedure_id} =
            NoQualifierHashProcInfo.get loc proc_name
          in
          { Jsoncost_t.hash
          ; loc
          ; procedure_name
          ; procedure_id
          ; is_on_ui_thread
          ; exec_cost= cost_info (CostDomain.get_cost_kind CostKind.OperationCost post).cost }
        in
        Some (Jsoncost_j.string_of_item cost_item)
    | _ ->
        None
end

module JsonCostsPrinter = MakeJsonListPrinter (JsonCostsPrinterElt)

module JsonConfigImpactPrinterElt = struct
  type elt =
    { loc: Location.t
    ; proc_name: Procname.t
    ; config_impact_opt: ConfigImpactAnalysis.Summary.t option
    ; mode: Jsonconfigimpact_t.config_impact_mode }

  let to_string {loc; proc_name; config_impact_opt; mode} =
    if is_in_clang_header loc.file then None
    else
      Option.map config_impact_opt ~f:(fun config_impact ->
          let {NoQualifierHashProcInfo.hash; loc; procedure_name; procedure_id} =
            NoQualifierHashProcInfo.get loc proc_name
          in
          let unchecked_callees =
            ConfigImpactAnalysis.Summary.get_unchecked_callees config_impact
            |> ConfigImpactAnalysis.UncheckedCallees.encode
          in
          Jsonconfigimpact_j.string_of_item
            {Jsonconfigimpact_t.hash; loc; procedure_name; procedure_id; unchecked_callees; mode} )
end

module JsonConfigImpactPrinter = MakeJsonListPrinter (JsonConfigImpactPrinterElt)

let is_in_files_to_analyze {Location.file} =
  match SourceFile.read_config_files_to_analyze () with
  | None ->
      (* when Config.changed_files_index is not given *)
      true
  | Some changed_files ->
      SourceFile.Set.mem file changed_files


let mk_error_filter filters proc_name file error_name =
  filters.Inferconfig.path_filter file
  && filters.Inferconfig.error_filter error_name
  && filters.Inferconfig.proc_filter proc_name


let collect_issues proc_name proc_location_opt err_log issues_acc =
  Errlog.fold
    (fun err_key err_data acc -> {Issue.proc_name; proc_location_opt; err_key; err_data} :: acc)
    err_log issues_acc


(* Several entries can be the same finding. One procedure is analysed once per specialization,
   each analysis with its own memory of what it has reported, so a leak can be described by more
   than one of them, at a different way out each time; the error log keys an entry on its message
   and so cannot tell those apart. An entry that knows which finding it is about carries a
   [dedup_key], and here, where every procedure's entries have been brought together in one
   process, the ones that carry an EQUAL key become one.

   Only an equal key merges. Nothing is inferred from how alike two entries look -- same file,
   nearby lines, similar text -- because two allocations really can sit at one place, and merging
   those would delete a finding rather than de-duplicate one.

   The survivor is the one at the earliest place, by file then line then column, so that where
   the warning lands follows the source rather than the order the analyses happened to run in.
   The tie-break is the entry's own trace, which is stable across runs, so that two entries at one
   location still resolve the same way every time. *)
module SameFinding = Stdlib.Map.Make (struct
  (* The procedure, the severity, the issue type, and which finding inside the procedure. Kept as
     a value rather than printed into one string: a procedure name or a part of the key can
     contain whatever character a join would use, and two findings sharing a key become one. *)
  type t = string * string * string * string list [@@deriving compare]
end)

let collapse_same_finding issues =
  let key_of ({proc_name; err_key; err_data} : Issue.t) =
    Option.map err_data.Errlog.dedup_key ~f:(fun dedup_key ->
        ( Procname.to_unique_id proc_name
        , IssueType.string_of_severity err_key.Errlog.severity
        , err_key.Errlog.issue_type.IssueType.unique_id
        , dedup_key ) )
  in
  (* Earliest by file, then line, then column; then everything else that is written out about
     the issue. [Errlog.compare_err_data] is no use here: despite the [@@deriving compare] in
     the interface it is written by hand and reads a flag, comparing only the location by
     default, which this point has already found equal.

     What follows covers every argument [JsonIssuePrinter] is given -- the key, which is where
     the message, the suggestion and the hash come from, the trace, and the rest of the entry --
     bar the procedure, which these all share. Two entries left equal by it are written out
     identically, so which of them survives cannot be observed, and nothing depends on the order
     the analyses of the procedure were merged in, which with several workers is whichever one
     wrote first. The message is compared and not made part of the key: entries that describe
     one leak at a different way out are exactly what this collapses, and they differ by it. *)
  let printed_apart (issue : Issue.t) =
    let {Errlog.node_key; loc_in_ml_source; access; extras; autofix; _} = issue.err_data in
    ( issue.proc_location_opt
    , Option.map node_key ~f:Procdesc.NodeKey.to_string
    , loc_in_ml_source
    , access
    , Option.map extras ~f:Jsonbug_j.string_of_extra
    , List.map autofix ~f:Jsonbug_j.string_of_autofix )
  in
  let compare_printed_apart =
    [%compare:
      Location.t option
      * string option
      * (string * int * int * int) option
      * string option
      * string option
      * string list]
  in
  let earlier (a : Issue.t) (b : Issue.t) =
    let c = Location.compare a.err_data.Errlog.loc b.err_data.Errlog.loc in
    if c <> 0 then c < 0
    else
      let c = Errlog.compare_err_key a.err_key b.err_key in
      if c <> 0 then c < 0
      else
        let c = Errlog.compare_loc_trace a.err_data.Errlog.loc_trace b.err_data.Errlog.loc_trace in
        if c <> 0 then c < 0 else compare_printed_apart (printed_apart a) (printed_apart b) <= 0
  in
  let best = ref SameFinding.empty in
  (* the entries of each key: the one kept stands for them all ([Errlog.absorb]) *)
  let members = ref SameFinding.empty in
  let keep_order = ref [] in
  List.iter issues ~f:(fun (issue : Issue.t) ->
      match key_of issue with
      | None ->
          keep_order := `Kept issue :: !keep_order
      | Some k -> (
          members :=
            SameFinding.update k
              (fun prev -> Some (issue :: Option.value prev ~default:[]))
              !members ;
          match SameFinding.find_opt k !best with
          | Some previous when not (earlier issue previous) ->
              ()
          | Some _ ->
              best := SameFinding.add k issue !best
          | None ->
              best := SameFinding.add k issue !best ;
              keep_order := `Merged k :: !keep_order ) ) ;
  List.rev !keep_order
  |> List.filter_map ~f:(function
    | `Kept issue ->
        Some issue
    | `Merged k ->
        SameFinding.find_opt k !best
        |> Option.map ~f:(fun (kept : Issue.t) ->
            let err_data =
              SameFinding.find_opt k !members |> Option.value ~default:[] |> List.rev
              |> List.fold ~init:kept.err_data ~f:(fun err_data (other : Issue.t) ->
                  if phys_equal other kept then err_data
                  else
                    Errlog.absorb
                      ~same_procedure:(Procname.equal kept.proc_name other.proc_name)
                      err_data other.err_data )
            in
            if phys_equal err_data kept.err_data then kept else {kept with err_data} ) )


(* A report can repeat one shown earlier: an uninitialized value is reported wherever it is read,
   so a value read by several calls is reported at each. A checker names the value each report is
   about ([Errlog.origin]), and here, after filtering, merging and with suppressions known, an
   entry is dropped when every value it stands for is shown by another entry the user sees, of the
   same procedure and issue type, at a node that strictly dominates its own, that entry SHOWING the
   value: one whose trace names no value, or another one, is never a witness. So every path to a
   dropped entry runs the node of an entry the user sees showing each of its values, though that
   node may read the value on other paths than this one. An entry that is not shown is never
   dropped, nor is one that a report naming no value, or made at another node or in another
   procedure, was merged into ([Errlog.origin.protected]): where those were made is not known here.
   Nor is any entry of a procedure without a dominator tree, such as one with a try block.

   The decision is made against all the entries shown, without an order. That is enough: if the
   entry showing a value is itself dropped, another entry showing that value strictly dominates
   it, and so strictly dominates the first entry too, and strict dominance cannot go on forever.
   The witness named for a value is the first of them on the chain of dominators, which is kept.

   Cost: the dominator tree of each procedure with a candidate, then for each value of each
   candidate a walk over the entries showing that value in the order of the tree, which stops at
   the first entry that dominates the candidate or comes after it: at most as many comparisons as
   there are entries showing the value. *)
let drop_repeated_values ~is_shown ~dominators issues =
  let module Group = Stdlib.Map.Make (struct
    type t = string * string * string [@@deriving compare]
  end) in
  let group_of {Issue.proc_name; err_key} =
    ( Procname.to_unique_id proc_name
    , IssueType.string_of_severity err_key.Errlog.severity
    , err_key.Errlog.issue_type.IssueType.unique_id )
  in
  let is_candidate (issue : Issue.t) =
    let {Errlog.shown; protected; _} = issue.err_data.Errlog.origin in
    Option.is_some shown && (not protected) && is_shown issue
  in
  let groups =
    List.foldi issues ~init:Group.empty ~f:(fun index groups (issue : Issue.t) ->
        if Option.is_some issue.err_data.Errlog.origin.shown then
          Group.update (group_of issue)
            (fun prev -> Some ((index, issue) :: Option.value prev ~default:[]))
            groups
        else groups )
  in
  let position_of dominators (issue : Issue.t) =
    (* an entry logged without a node has id 0, which names no node of its own *)
    if Option.is_none issue.err_data.Errlog.node_key then None
    else Dominators.Tree.position dominators issue.err_data.Errlog.node_id
  in
  let drops_in_group members =
    match members with
    | (_, (first : Issue.t)) :: _ when List.exists members ~f:(fun (_, issue) -> is_candidate issue)
      -> (
      match dominators first.proc_name with
      | None ->
          []
      | Some dominators ->
          (* the entries showing each value, in the order the walk of the tree enters them *)
          let witnesses = Hashtbl.Poly.create () in
          List.iter members ~f:(fun (_, (issue : Issue.t)) ->
              match (issue.err_data.Errlog.origin.shown, position_of dominators issue) with
              | Some value, Some position when is_shown issue ->
                  Hashtbl.add_multi witnesses ~key:value ~data:(position, issue)
              | _ ->
                  () ) ;
          Hashtbl.map_inplace witnesses
            ~f:(List.sort ~compare:(fun ((pre1, _), _) ((pre2, _), _) -> Int.compare pre1 pre2)) ;
          List.filter_map members ~f:(fun (index, (issue : Issue.t)) ->
              match position_of dominators issue with
              | Some (pre, post) when is_candidate issue ->
                  let witness_of value =
                    Hashtbl.find witnesses value |> Option.value ~default:[]
                    |> List.fold_until ~init:None ~finish:Fn.id
                         ~f:(fun _ ((witness_pre, witness_post), witness) ->
                           if witness_pre >= pre then Stop None
                           else if post < witness_post then Stop (Some (value, witness))
                           else Continue None )
                  in
                  List.map issue.err_data.Errlog.origin.values ~f:witness_of
                  |> Option.all
                  |> Option.map ~f:(fun witnesses -> (index, issue, witnesses))
              | _ ->
                  None ) )
    | _ ->
        []
  in
  let drops = Group.fold (fun _ members drops -> drops_in_group members @ drops) groups [] in
  if List.is_empty drops then issues
  else
    let describe (issue : Issue.t) =
      let file =
        source_file_of_issue ~proc_location_opt:issue.proc_location_opt ~err_key:issue.err_key
          ~err_data:issue.err_data
        |> SourceFile.to_string ~force_relative:Config.report_force_relative_path
      in
      let bug_type, _ = bug_type_and_hum ~err_key:issue.err_key ~err_data:issue.err_data in
      let qualifier = error_desc_to_qualifier_string issue.err_key.err_desc in
      let hash_qualifier =
        Localise.identity_desc issue.err_key.err_desc
        |> Option.value_map ~default:qualifier ~f:error_desc_to_qualifier_string
      in
      let severity = IssueType.string_of_severity issue.err_key.severity in
      [ ("procedure", `String (procedure_id_of_procname issue.proc_name))
      ; ("file", `String file)
      ; ("line", `Int issue.err_data.loc.Location.line)
      ; ("column", `Int issue.err_data.loc.Location.col)
      ; ("node", `Int issue.err_data.node_id)
      ; ("bug_type", `String bug_type)
      ; ("qualifier", `String qualifier)
      ; ( "hash"
        , `String
            (compute_hash ~severity ~bug_type ~proc_name:issue.proc_name ~file
               ~qualifier:hash_qualifier ) ) ]
    in
    let value_json value = `List (List.map value ~f:(fun part -> `String part)) in
    List.iter drops ~f:(fun (_, (issue : Issue.t), witnesses) ->
        (* one record per dropped entry: every value it stands for, and the witness of each *)
        let record =
          `Assoc
            ( describe issue
            @ [ ("values", `List (List.map issue.err_data.Errlog.origin.values ~f:value_json))
              ; ( "witnesses"
                , `List
                    (List.map witnesses ~f:(fun (value, witness) ->
                         `Assoc (("value", value_json value) :: describe witness) ) ) ) ] )
        in
        L.debug Report Quiet "Dropped a repeated report: %s@\n" (Yojson.Safe.to_string record) ) ;
    StatsLogging.log_count ~label:"reports_repeated_value_dropped" ~value:(List.length drops) ;
    let dropped = Array.create ~len:(List.length issues) false in
    List.iter drops ~f:(fun (index, _, _) -> dropped.(index) <- true) ;
    List.filteri issues ~f:(fun index _ -> not dropped.(index))


(* Over the procedure as captured. The analysis ran on it after the preanalysis, which only removes
   nodes and edges, or sends a node that does not return to the exit, and keeps the ids, so a path
   the analysis took to a node is a path here and dominance here implies dominance there. Node keys
   are no use for this: they hash the neighbours, which those changes change.

   None for a procedure with an exceptional edge, such as one with a try block. No graph says there
   where an exception goes: the frontend joins a try block to its handlers only from its end and
   from a few calls, not from where it throws, and an exception that leaves a node in the middle
   skips the rest of it, so even a node on every path may not have run. *)
let dominators =
  let cache = Procname.Hash.create 16 in
  fun proc_name ->
    match Procname.Hash.find_opt cache proc_name with
    | Some dominators ->
        dominators
    | None ->
        let has_exceptional_edge proc_desc =
          Procdesc.fold_nodes proc_desc ~init:false ~f:(fun found node ->
              found || not (List.is_empty (Procdesc.Node.get_exn node)) )
        in
        let dominators =
          Procdesc.load proc_name
          |> Option.filter ~f:(fun proc_desc -> not (has_exceptional_edge proc_desc))
          |> Option.map ~f:Dominators.Tree.of_proc_desc
        in
        Procname.Hash.add cache proc_name dominators ;
        dominators


let write_costs =
  let sil_regexp = lazy (Str.regexp ".*.sil.*") in
  fun proc_name loc cost_opt (outfile : Utils.outfile) ->
    if
      (not (Cost.is_report_suppressed proc_name))
      && is_in_files_to_analyze loc
      && (not (Procname.is_hack_builtins proc_name))
      && not (SourceFile.is_matching [Lazy.force sil_regexp] loc.Location.file)
    then JsonCostsPrinter.pp outfile.fmt {loc; proc_name; cost_opt}


let write_config_impact proc_name loc config_impact_opt (outfile : Utils.outfile) =
  if
    Config.is_checker_enabled Checker.ConfigImpactAnalysis
    && ( (Config.config_impact_strict_mode && List.is_empty Config.config_impact_strict_mode_paths)
       || ConfigImpactAnalysis.is_in_strict_mode_paths loc.Location.file
       || ExternalConfigImpactData.is_in_config_data_file proc_name )
    && is_in_files_to_analyze loc
  then
    if
      (* Ignore reporting methods of gated classes or anonymous classes *)
      ConfigImpactPostProcess.is_in_gated_classes proc_name
      || Procname.is_java_anonymous_inner_class_method proc_name
    then ()
    else
      let config_impact_opt =
        Option.map config_impact_opt ~f:ConfigImpactPostProcess.instantiate_unchecked_callees_cond
      in
      JsonConfigImpactPrinter.pp outfile.fmt
        {loc; proc_name; config_impact_opt; mode= ConfigImpactAnalysis.mode}


let process_summary proc_name loc ~cost:(cost_opt, costs_outf)
    ~config_impact:(config_impact_opt, config_impact_outf) err_log issues_acc =
  write_costs proc_name loc cost_opt costs_outf ;
  write_config_impact proc_name loc config_impact_opt config_impact_outf ;
  collect_issues proc_name (Some loc) err_log issues_acc


let process_all_summaries_and_issues ~issues_outf ~costs_outf ~config_impact_outf =
  let filters = Inferconfig.create_filters () in
  let all_issues = ref [] in
  Summary.OnDisk.iter_report_summaries_from_config
    ~f:(fun proc_name loc cost_opt config_impact_opt err_log ->
      all_issues :=
        process_summary proc_name loc ~cost:(cost_opt, costs_outf)
          ~config_impact:(config_impact_opt, config_impact_outf)
          err_log !all_issues ) ;
  (* Issues that are generated and stored outside of summaries, eg file or class-level issues *)
  IssueLog.iter_all_issues ~f:(fun _checker proc_name errlog ->
      all_issues := collect_issues proc_name None errlog !all_issues ) ;
  (* Filter before de-duplicating: [Issue.sort_filter_issues] merges issues that differ only by
     procedure name and keeps an arbitrary one of them, so a filter applied afterwards would
     silently depend on which procedure happened to win. *)
  let reportable_issues =
    List.filter !all_issues ~f:(fun {Issue.proc_name; proc_location_opt; err_key; err_data} ->
        is_reportable
          ~error_filter:(mk_error_filter filters proc_name)
          ~proc_name ~proc_location_opt ~err_key ~err_data )
  in
  let all_issues = Issue.sort_filter_issues (collapse_same_finding reportable_issues) in
  let all_issues =
    (* like the de-duplication above, part of what --no-filtering turns off *)
    if Config.filtering then
      drop_repeated_values all_issues ~dominators
        ~is_shown:(fun ({proc_location_opt; err_key; err_data} : Issue.t) ->
          is_shown ~proc_location_opt ~err_key ~err_data )
    else all_issues
  in
  let n_issues = List.length all_issues in
  StatsLogging.log_count ~label:"reports_unfiltered" ~value:n_issues ;
  List.iter all_issues ~f:(fun {Issue.proc_name; proc_location_opt; err_key; err_data} ->
      let error_filter = mk_error_filter filters proc_name in
      JsonIssuePrinter.pp issues_outf.Utils.fmt
        {error_filter; proc_name; proc_location_opt; err_key; err_data} ) ;
  ()


let write_reports ~issues_json ~costs_json ~config_impact_json =
  let mk_outfile fname =
    match Utils.create_outfile fname with
    | None ->
        L.die InternalError "Could not create '%s'." fname
    | Some outf ->
        outf
  in
  let open_outfile_and_fmt json =
    let outf = mk_outfile json in
    JsonIssuePrinter.pp_open outf.fmt () ;
    outf
  in
  let close_fmt_and_outfile outf =
    JsonIssuePrinter.pp_close outf.Utils.fmt () ;
    Utils.close_outf outf
  in
  let issues_outf = open_outfile_and_fmt issues_json in
  let costs_outf = open_outfile_and_fmt costs_json in
  let config_impact_outf = open_outfile_and_fmt config_impact_json in
  process_all_summaries_and_issues ~issues_outf ~costs_outf ~config_impact_outf ;
  SourceSuppressions.warn_unreadable_files () ;
  close_fmt_and_outfile config_impact_outf ;
  close_fmt_and_outfile costs_outf ;
  close_fmt_and_outfile issues_outf
