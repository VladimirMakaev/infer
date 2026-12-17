(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

(* The test below runs a process pool in a process of its own started from this executable, with
   infer's arguments in INFER_ARGS, as infer runs; without fork, the pool starts its workers from
   this executable too, with --run-as-child added to INFER_ARGS. *)

let pool_env_var = "PROCESS_POOL_TEST_RUN_POOL"

(* each worker fails on a procedure of its own *)
let record_failure (worker : ProcessPool.Worker.id) =
  let file = SourceFile.create (F.asprintf "file_of_worker_%d" (worker :> int)) in
  AnalysisFailures.record ~translation_unit:file
    ~loc:{(Location.none file) with line= 1}
    (Procname.from_string_c_fun (F.asprintf "procedure_of_worker_%d" (worker :> int)))
    None (Failure "failed")


let subprocess_pid_file worker = Config.results_dir ^/ F.asprintf "subprocess_of_worker_%d" worker

(* a subprocess that keeps the standard descriptors of the worker that starts it, as a careless
   analysis subprocess would, and outlives that worker *)
let start_subprocess worker =
  let pid =
    Unix.create_process ~prog:"/bin/sleep" ~args:[|"sleep"; "30"|] ~stdin:Unix.stdin
      ~stdout:Unix.stdout ~stderr:Unix.stderr
  in
  Out_channel.write_all (subprocess_pid_file worker) ~data:(Int.to_string pid)


(** each worker, in its first task, starts a subprocess, then waits until the other worker has
    started its own, so that both do whichever of them takes the tasks *)
let start_subprocess_once worker =
  if not (ISys.file_exists (subprocess_pid_file worker)) then (
    start_subprocess worker ;
    let rec wait_for_the_other tries =
      if tries > 0 && not (ISys.file_exists (subprocess_pid_file (1 - worker))) then (
        Unix.sleepf 0.1 ;
        wait_for_the_other (tries - 1) )
    in
    wait_for_the_other 600 )


let report_subprocesses () =
  List.iter [0; 1] ~f:(fun worker ->
      match In_channel.read_all (subprocess_pid_file worker) |> Int.of_string with
      | exception Sys_error _ ->
          F.printf "worker %d started no subprocess@." worker
      | pid ->
          let alive =
            match Unix.kill ~pid ~signal:0 with () -> true | exception Unix.Unix_error _ -> false
          in
          F.printf "the subprocess of worker %d outlived the pool: %b@." worker alive ;
          if alive then Unix.kill ~pid ~signal:Stdlib.Sys.sigkill )


(** [scenario] is one of:
    - [final-messages]: the workers send large final messages;
    - [worker-exits]: a worker exits in the middle of the run;
    - [descendants]: each worker starts a subprocess that inherits its standard descriptors (in a
      task, so after a spawned worker has moved its pipes off them); then worker 1 dies while
      writing its final message, which is larger than a pipe buffer and blocks until the parent
      reads it, as the parent reads worker 0's first, which comes only later. *)
let run_pool ~scenario =
  ResultsDir.create_results_dir () ;
  let descendants = String.equal scenario "descendants" in
  let results = ref [] in
  let tasks () =
    TaskGenerator.of_list
      ~finish:(fun result _ ->
        Option.iter result ~f:(fun result -> results := result :: !results) ;
        None )
      (List.init 8 ~f:Fn.id)
  in
  let this_worker = ref 0 in
  let child_prologue (worker : ProcessPool.Worker.id) =
    this_worker := (worker :> int) ;
    AnalysisFailures.reset () ;
    record_failure worker
  in
  let f n =
    if String.equal scenario "worker-exits" && Int.equal n 3 then Unix._exit 3 ;
    if descendants then start_subprocess_once !this_worker ;
    Some (n * 10)
  in
  let child_epilogue (worker : ProcessPool.Worker.id) =
    if descendants then
      if Int.equal (worker :> int) 0 then Unix.sleepf 3.
      else
        (* killed while it waits for the parent to read its final message *)
        ignore (Unix.alarm 1 : int) ;
    (* larger than a pipe buffer: the worker can finish writing only once its pipe is read *)
    (AnalysisFailures.get (), String.make 1_000_000 'x')
  in
  let pool =
    ProcessPool.create ~with_primary_db:false ~jobs:2 ~child_prologue ~f ~child_epilogue ~tasks ()
  in
  let finals = ProcessPool.run pool in
  F.printf "task results: %s@."
    (List.sort !results ~compare:Int.compare |> List.map ~f:Int.to_string |> String.concat ~sep:" ") ;
  Array.iteri finals ~f:(fun i final ->
      F.printf "worker %d: %s@." i
        (Option.value_map final ~default:"none" ~f:(fun (_, padding) ->
             F.sprintf "%d bytes of padding" (String.length padding) ) ) ) ;
  AnalysisFailures.summarize ~ondemand_procs_failed:2
    ~workers_without_stats:(Array.count finals ~f:Option.is_none)
    (Array.to_list finals |> List.filter_map ~f:(Option.map ~f:fst))
  |> AnalysisFailures.to_json |> Yojson.Safe.pretty_to_string |> F.printf "%s@." ;
  if descendants then report_subprocesses ()


let () =
  if Option.is_some Config.run_as_child then never_returns (ProcessPool.run_as_child ())
  else
    Sys.getenv pool_env_var
    |> Option.iter ~f:(fun scenario ->
        ( try run_pool ~scenario
          with Die.InferExit code -> F.printf "the pool ended the analysis: exit %d@." code ) ;
        Stdlib.exit 0 )


(** the output of [fd] until its end, or [None] after [seconds] *)
let read_with_deadline fd ~seconds =
  let deadline = Unix.gettimeofday () +. seconds in
  let output = Buffer.create 4096 in
  let chunk = Bytes.create 4096 in
  let rec loop () =
    let left = deadline -. Unix.gettimeofday () in
    if Float.(left <= 0.) then None
    else
      match Unix.select ~read:[fd] ~write:[] ~except:[] ~timeout:left with
      | [], _, _ ->
          None
      | _ ->
          let n = Unix.read fd ~buf:chunk ~pos:0 ~len:(Bytes.length chunk) in
          if Int.equal n 0 then Some (Buffer.contents output)
          else (
            Buffer.add_subbytes output chunk ~pos:0 ~len:n ;
            loop () )
  in
  loop ()


let run_pool_in_a_process ?(scenario = "final-messages") ~unix_fork () =
  let dir = IFilename.temp_dir "process_pool_test" "" in
  let infer_args =
    [ "--keep-going"
    ; (if unix_fork then "--unix-fork" else "--no-unix-fork")
    ; "--no-progress-bar"
    ; "--results-dir"
    ; dir ^/ "infer-out" ]
    |> String.concat ~sep:(String.of_char CommandLineOption.env_var_sep)
  in
  (* none of the variables infer passes to its subprocesses (INFER_ARGS, INFER_CWD,
     INFER_TOP_RESULTS_DIR, ...): the process starts as a new infer invocation, and its results
     directory, logs included, is its own *)
  let env =
    Unix.environment ()
    |> Array.filter ~f:(fun binding -> not (String.is_prefix binding ~prefix:"INFER_"))
    |> Array.append [|"INFER_ARGS=" ^ infer_args; pool_env_var ^ "=" ^ scenario|]
  in
  let prog = (Sys.get_argv ()).(0) in
  let output_r, output_w = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process_env ~prog ~args:[|prog|] ~env ~stdin:Unix.stdin ~stdout:output_w
      ~stderr:output_w
  in
  Unix.close output_w ;
  (* a worker that cannot exit would block the pool forever *)
  let output = read_with_deadline output_r ~seconds:300. in
  if Option.is_none output then Unix.kill ~pid ~signal:Stdlib.Sys.sigkill ;
  let _, status = Unix.waitpid ~mode:[] pid in
  Unix.close output_r ;
  Utils.rmtree dir ;
  print_string (Option.value output ~default:"timed out\n") ;
  match status with
  | Unix.WEXITED code ->
      F.printf "exit code %d@." code
  | Unix.WSIGNALED signal | Unix.WSTOPPED signal ->
      F.printf "signal %d@." signal


let%expect_test "spawned workers: one dies writing its final message, its subprocess lives on" =
  (* the subprocesses inherit the workers' standard descriptors, which no longer hold the pipes *)
  run_pool_in_a_process ~scenario:"descendants" ~unix_fork:false () ;
  [%expect
    {|
    task results: 0 10 20 30 40 50 60 70
    worker 0: 1000000 bytes of padding
    worker 1: none
    {
      "version": 1,
      "ondemand_procs_failed": 2,
      "workers_without_stats": 1,
      "failed_procedures": [
        {
          "procedure": "procedure_of_worker_0",
          "procedure_id": "procedure_of_worker_0",
          "specialization": null,
          "file": "file_of_worker_0",
          "line": 1,
          "translation_unit": "file_of_worker_0",
          "times": 1,
          "exception": "(Failure failed)"
        }
      ]
    }
    the subprocess of worker 0 outlived the pool: true
    the subprocess of worker 1 outlived the pool: true
    error reading 1th final values from childrenError in infer subprocess 1: died after receiving signal number -2
    exit code 0
    |}]


let%expect_test "forked workers: one dies writing its final message, a subprocess lives on" =
  (* worker 0 is forked before the pipe of worker 1 is made, so neither it nor its subprocess has
     that pipe *)
  run_pool_in_a_process ~scenario:"descendants" ~unix_fork:true () ;
  [%expect
    {|
    task results: 0 10 20 30 40 50 60 70
    worker 0: 1000000 bytes of padding
    worker 1: none
    {
      "version": 1,
      "ondemand_procs_failed": 2,
      "workers_without_stats": 1,
      "failed_procedures": [
        {
          "procedure": "procedure_of_worker_0",
          "procedure_id": "procedure_of_worker_0",
          "specialization": null,
          "file": "file_of_worker_0",
          "line": 1,
          "translation_unit": "file_of_worker_0",
          "times": 1,
          "exception": "(Failure failed)"
        }
      ]
    }
    the subprocess of worker 0 outlived the pool: true
    the subprocess of worker 1 outlived the pool: true
    error reading 1th final values from childrenError in infer subprocess 1: died after receiving signal number -2
    exit code 0
    |}]


let%expect_test "forked workers: the final messages of all the workers are read" =
  run_pool_in_a_process ~unix_fork:true () ;
  [%expect
    {|
    task results: 0 10 20 30 40 50 60 70
    worker 0: 1000000 bytes of padding
    worker 1: 1000000 bytes of padding
    {
      "version": 1,
      "ondemand_procs_failed": 2,
      "workers_without_stats": 0,
      "failed_procedures": [
        {
          "procedure": "procedure_of_worker_0",
          "procedure_id": "procedure_of_worker_0",
          "specialization": null,
          "file": "file_of_worker_0",
          "line": 1,
          "translation_unit": "file_of_worker_0",
          "times": 1,
          "exception": "(Failure failed)"
        },
        {
          "procedure": "procedure_of_worker_1",
          "procedure_id": "procedure_of_worker_1",
          "specialization": null,
          "file": "file_of_worker_1",
          "line": 1,
          "translation_unit": "file_of_worker_1",
          "times": 1,
          "exception": "(Failure failed)"
        }
      ]
    }
    exit code 0
    |}]


let%expect_test "a worker that exits in the middle of the run still ends the analysis" =
  (* the end of its pipe tells that it has exited, which ends the analysis as before *)
  run_pool_in_a_process ~scenario:"worker-exits" ~unix_fork:false () ;
  [%expect {|
    the pool ended the analysis: exit 1
    exit code 0
    |}]
