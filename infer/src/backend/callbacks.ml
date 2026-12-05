(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging
module F = Format

type proc_callback_args = {summary: Summary.t; proc_desc: Procdesc.t}

type proc_callback_t = proc_callback_args -> Summary.t

type proc_callback_with_specialization_t = ?specialization:Specialization.t -> proc_callback_t

type file_callback_args = {procedures: Procname.t list; source_file: SourceFile.t}

type file_callback_t = file_callback_args -> IssueLog.t

type procedure_callback =
  { checker: Checker.t
  ; dynamic_dispatch: bool
  ; language: Language.t
  ; callback: proc_callback_with_specialization_t
  ; is_already_specialized: Specialization.t -> Summary.t -> bool
  ; mark_specialization_failed: Specialization.t -> Summary.t -> Summary.t }

type file_callback = {checker: Checker.t; language: Language.t; callback: file_callback_t}

let procedure_callbacks_rev = ref []

let file_callbacks_rev = ref []

let register_procedure_callback checker ?(dynamic_dispatch = false) language
    (callback : proc_callback_t) =
  let callback ?specialization ({summary} as arg) =
    if Option.is_some specialization then summary else callback arg
  in
  let is_already_specialized _ _ = true in
  let mark_specialization_failed _ summary = summary in
  procedure_callbacks_rev :=
    { checker
    ; dynamic_dispatch
    ; language
    ; callback
    ; is_already_specialized
    ; mark_specialization_failed }
    :: !procedure_callbacks_rev


let register_procedure_callback_with_specialization checker ?(dynamic_dispatch = false) language
    (callback : proc_callback_with_specialization_t) ~is_already_specialized
    ~mark_specialization_failed =
  procedure_callbacks_rev :=
    { checker
    ; dynamic_dispatch
    ; language
    ; callback
    ; is_already_specialized
    ; mark_specialization_failed }
    :: !procedure_callbacks_rev


let register_file_callback checker language (callback : file_callback_t) =
  file_callbacks_rev := {checker; language; callback} :: !file_callbacks_rev


(** Measurement only: when the [M1_STEPS_DIR] environment variable names a directory, one line per
    checker run with the steps a deterministic per-procedure budget would charge (see
    {!Timer.steps}). Nothing is enforced and nothing else changes. One file per process. *)
let steps_channel : (int * Out_channel.t) option ref = ref None

(** read once at module initialisation, see [Timer.sample_resources] *)
let steps_dir = Sys.getenv "M1_STEPS_DIR"

(** set when writing failed once: the error is printed once and recording stops in this process, so
    a partial harvest is visible instead of silently thinned *)
let steps_failed = ref false

let steps_out () =
  match steps_dir with
  | None ->
      None
  | Some _ when !steps_failed ->
      None
  | Some dir -> (
      let pid = Pid.to_int (IUnix.getpid ()) in
      match !steps_channel with
      | Some (p, oc) when Int.equal p pid ->
          Some oc
      | _ ->
          let file =
            Printf.sprintf "%s/steps-%s-%d.tsv" dir (Utils.string_crc_hex32 Config.results_dir) pid
          in
          let oc = Out_channel.create ~append:true file in
          Out_channel.output_string oc
            (Printf.sprintf "#results_dir\t%s\targv\t%s\n" Config.results_dir
               (String.concat ~sep:" " (Array.to_list (Sys.get_argv ()))) ) ;
          steps_channel := Some (pid, oc) ;
          Some oc )


let one_field s = String.map s ~f:(function '\t' | '\n' -> ' ' | c -> c)

let record_steps analysis_req checker proc_name source_file pp_specialization (steps : Timer.steps)
    =
  try
    Option.iter (steps_out ()) ~f:(fun oc ->
        Out_channel.output_string oc
          (F.asprintf "%s\t%s\t%d\t%d\t%d\t%.6f\t%.6f\t%.0f\t%s\t%s\t%s\t%s\t%s\t%d\t%d\n"
             (Checker.get_id checker) steps.outcome steps.disjunct_instr steps.instr
             steps.callee_pre_post steps.wall_s steps.cpu_s steps.minor_words
             (one_field (SourceFile.to_string source_file))
             (Utils.string_crc_hex32 (Procname.to_unique_id proc_name))
             (one_field (Procname.to_string proc_name))
             (one_field (F.asprintf "%t" pp_specialization))
             (one_field (AnalysisRequest.show analysis_req))
             steps.bo_mem_locs steps.bo_callee_locs ) ;
        Out_channel.flush oc )
  with (Sys_error _ | Unix.Unix_error _) as exn ->
    steps_failed := true ;
    prerr_endline
      (F.asprintf "M1_STEPS_DIR: recording stopped in process %d: %a"
         (Pid.to_int (IUnix.getpid ()))
         Exn.pp exn )


let iterate_procedure_callbacks analysis_req ?specialization ({Summary.proc_name} as summary)
    proc_desc =
  let procedure_language = Procname.get_language proc_name in
  Language.set_language procedure_language ;
  let is_specialized = Procdesc.is_specialized proc_desc in
  let is_requested =
    let is_dependency_of checker =
      let dependencies = Checker.get_dependencies checker in
      fun dependency -> Checker.Set.mem dependency dependencies
    in
    match (analysis_req : AnalysisRequest.t) with
    | All ->
        fun _ -> true
    | One payload_id ->
        is_dependency_of (PayloadId.to_checker payload_id)
    | CheckerWithoutPayload LoopHoisting ->
        is_dependency_of LoopHoisting
  in
  let pp_specialization fmt =
    Option.iter specialization ~f:(F.fprintf fmt " (specialization %a)" Specialization.pp)
  in
  List.fold_right ~init:summary !procedure_callbacks_rev
    ~f:(fun {checker; dynamic_dispatch; language; callback; mark_specialization_failed} summary ->
      if
        Language.equal language procedure_language
        && (dynamic_dispatch || not is_specialized)
        && is_requested checker
      then (
        PerfEvent.(
          log (fun logger ->
              log_begin_event logger ~name:(Checker.get_id checker) ~categories:["backend"]
                ~arguments:[("proc", `String (Procname.to_string proc_name))]
                () ) ) ;
        let summary =
          Timer.time (Checker checker)
            ~on_steps:
              (record_steps analysis_req checker proc_name
                 (Procdesc.get_attributes proc_desc).translation_unit pp_specialization )
            ~f:(fun () -> callback ?specialization {summary; proc_desc})
            ~on_timeout:(fun span ->
              L.debug Analysis Quiet "TIMEOUT in %s after %fs of CPU time analyzing %a:%a%t@\n"
                (Checker.get_id checker) span SourceFile.pp
                (Procdesc.get_attributes proc_desc).translation_unit Procname.pp proc_name
                pp_specialization ;
              Option.value_map specialization ~default:summary ~f:(fun specialization ->
                  mark_specialization_failed specialization summary ) )
        in
        PerfEvent.(log (fun logger -> log_end_event logger ())) ;
        summary )
      else summary )


let is_specialized_for specialization summary =
  List.for_all !procedure_callbacks_rev ~f:(fun {is_already_specialized} ->
      is_already_specialized specialization summary )


let iterate_file_callbacks_and_store_issues procedures source_file =
  if not (List.is_empty !file_callbacks_rev) then
    let environment = {procedures; source_file} in
    let language_matches language =
      match procedures with
      | procname :: _ ->
          Language.equal language (Procname.get_language procname)
      | _ ->
          true
    in
    List.iter (List.rev !file_callbacks_rev) ~f:(fun {checker; language; callback} ->
        if language_matches language then (
          Language.set_language language ;
          if not (IssueLog.is_stored ~checker ~file:source_file) then
            let issue_log = callback environment in
            IssueLog.store ~checker ~file:source_file issue_log ) )
