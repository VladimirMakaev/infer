(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd

let with_input bytes f =
  let filename = Stdlib.Filename.temp_file "biniou_input" ".bin" in
  Exn.protect
    ~finally:(fun () -> Stdlib.Sys.remove filename)
    ~f:(fun () ->
      Out_channel.write_all filename ~data:bytes ;
      In_channel.with_file filename ~binary:true ~f )


let read_bytes input length =
  let position = Bi_inbuf.read input length in
  Stdlib.Bytes.sub_string input.Bi_inbuf.i_s position length


let buffer_growth _ =
  let large = String.make 70001 'x' in
  let larger = String.make 131080 'y' in
  with_input
    ("abc" ^ large ^ "tail" ^ larger ^ "z")
    (fun channel ->
      let input = Capture.biniou_input ~len:8 channel in
      OUnit2.assert_equal 7 (Bi_inbuf.try_preread input 7) ;
      List.iter ["abc"; large; "tail"; larger; "z"] ~f:(fun expected ->
          OUnit2.assert_equal ~cmp:String.equal expected (read_bytes input (String.length expected)) ) ;
      OUnit2.assert_equal (3 + 70001 + 4 + 131080 + 1) (input.i_offs + input.i_pos) ;
      OUnit2.assert_raises Bi_inbuf.End_of_input (fun () -> ignore (Bi_inbuf.read input 1)) )


let truncated_large_token _ =
  with_input "short input" (fun channel ->
      let input = Capture.biniou_input ~len:8 channel in
      OUnit2.assert_raises Bi_inbuf.End_of_input (fun () -> ignore (Bi_inbuf.read input 70001)) )


(* the frontend raises a lower OCaml stack limit to 1 GiB and keeps a higher one *)
let stack_limit _ =
  let control = Gc.get () in
  let assert_raised ~from expected =
    Gc.set {(Gc.get ()) with stack_limit= from} ;
    Capture.raise_stack_limit () ;
    OUnit2.assert_equal ~msg:(Int.to_string from) ~printer:Int.to_string expected
      (Gc.get ()).stack_limit
  in
  Exn.protect
    ~finally:(fun () -> Gc.set control)
    ~f:(fun () ->
      let limit = Capture.min_stack_limit_words in
      OUnit2.assert_equal ~printer:Int.to_string (1 lsl 30) (limit * (Sys.word_size_in_bits / 8)) ;
      assert_raised ~from:(limit / 2) limit ;
      assert_raised ~from:(limit - 1) limit ;
      assert_raised ~from:limit limit ;
      assert_raised ~from:(limit + 1) (limit + 1) ;
      assert_raised ~from:(2 * limit) (2 * limit) )


(* what [f] writes to stderr, where the logs go when there is no log file *)
let stderr_of f =
  let filename = Stdlib.Filename.temp_file "stderr" ".txt" in
  let flush () =
    Logging.flush_formatters () ;
    Format.pp_print_flush (Format.get_err_formatter ()) () ;
    Out_channel.flush stderr
  in
  Exn.protect
    ~finally:(fun () -> Stdlib.Sys.remove filename)
    ~f:(fun () ->
      (* what earlier tests left in the buffers is not [f]'s *)
      flush () ;
      let saved = Unix.dup Unix.stderr in
      Exn.protect
        ~finally:(fun () ->
          flush () ;
          IUnix.dup2 ~src:saved ~dst:Unix.stderr () ;
          Unix.close saved )
        ~f:(fun () ->
          let file = IUnix.openfile filename ~mode:[O_WRONLY; O_TRUNC] in
          IUnix.dup2 ~src:file ~dst:Unix.stderr () ;
          Unix.close file ;
          f () ) ;
      In_channel.read_all filename )


let assert_contains ~text expected =
  OUnit2.assert_bool
    (Printf.sprintf "%S does not contain %S" text expected)
    (String.is_substring text ~substring:expected)


(* raises itself, so that the raise is a frame of this function even after a tail call *)
let[@inline never] translate_and_raise () = raise (Failure "controlled raise")

(* a controlled raise in a protected translation: with keep-going it is recovered and the log has
   the backtrace of the raise; without, it goes through with that backtrace *)
let protect_recovers _ =
  Stdlib.Printexc.record_backtrace true ;
  let recovered = ref false in
  let protect ~keep_going =
    CFrontend_errors.protect_with ~keep_going ~f:translate_and_raise
      ~recover:(fun () -> recovered := true)
      ~pp_context:(fun fmt () -> Format.pp_print_string fmt "translating f in file a.c")
  in
  let text = stderr_of (fun () -> protect ~keep_going:true) in
  OUnit2.assert_bool "recovered with keep-going" !recovered ;
  List.iter
    [ "translating f in file a.c"
    ; "controlled raise"
    ; "Backtrace of the frontend error"
    ; "translate_and_raise" ]
    ~f:(assert_contains ~text) ;
  recovered := false ;
  ( match protect ~keep_going:false with
  | () ->
      OUnit2.assert_failure "the raise did not go through without keep-going"
  | exception Failure message ->
      let backtrace = Stdlib.Printexc.(raw_backtrace_to_string (get_raw_backtrace ())) in
      OUnit2.assert_equal ~printer:Fn.id "controlled raise" message ;
      assert_contains ~text:backtrace "translate_and_raise" ) ;
  OUnit2.assert_bool "recovered without keep-going" (not !recovered)


let with_argfile args f =
  let filename = Stdlib.Filename.temp_file "clang_arguments" ".rsp" in
  Exn.protect
    ~finally:(fun () -> Stdlib.Sys.remove filename)
    ~f:(fun () ->
      Out_channel.write_all filename ~data:(String.concat ~sep:"\n" args ^ "\n") ;
      f ("@" ^ filename) )


let assert_filtered expected args =
  let actual =
    ClangCommand.mk ~is_driver:false ClangQuotes.SingleQuotes ~prog:"clang" ~args
    |> ClangCommand.get_orig_argv
  in
  OUnit2.assert_equal ~cmp:(List.equal String.equal) ~printer:(String.concat ~sep:" ")
    ("clang" :: expected) actual


let kept_flags = ["-Ikept"; "-DKEEP=1"; "-std=c++17"]

let direct_pair _ = assert_filtered kept_flags (["-mllvm"; "-inline-threshold=7"] @ kept_flags)

let contained_pair _ =
  with_argfile
    (["-mllvm"; "-inline-threshold=7"] @ kept_flags)
    (fun file -> assert_filtered kept_flags [file])


let response_flag_direct_value _ =
  with_argfile ["-mllvm"] (fun file ->
      assert_filtered kept_flags ([file; "-inline-threshold=7"] @ kept_flags) )


let direct_flag_response_value _ =
  with_argfile ("-inline-threshold=7" :: kept_flags) (fun file ->
      assert_filtered kept_flags ["-mllvm"; file] )


let response_flag_response_value _ =
  with_argfile ["-mllvm"] (fun first ->
      with_argfile ("-inline-threshold=7" :: kept_flags) (fun second ->
          assert_filtered kept_flags [first; second] ) )


let forwarded_response_value _ =
  with_argfile ["-Xclang"; "-mllvm"] (fun first ->
      with_argfile
        (["-Xclang"; "-inline-threshold=7"] @ kept_flags)
        (fun second -> assert_filtered kept_flags [first; second]) )


let nested_response_value _ =
  with_argfile ["-inline-threshold=7"; "-Ikept"] (fun inner ->
      with_argfile (inner :: List.tl_exn kept_flags) (fun outer ->
          assert_filtered kept_flags ["-mllvm"; outer] ) )


let repeated_response_value _ =
  with_argfile ("-inline-threshold=7" :: kept_flags) (fun file ->
      assert_filtered
        (kept_flags @ ["-DKEEP=0"] @ kept_flags)
        ["-mllvm"; file; "-DKEEP=0"; "-mllvm"; file] )


let blank_lines_before_value _ =
  with_argfile
    ([""; "  "; "-inline-threshold=7"] @ kept_flags)
    (fun file -> assert_filtered kept_flags ["-mllvm"; file])


let quoted_empty_value _ =
  with_argfile ("\"\"" :: kept_flags) (fun file ->
      assert_filtered kept_flags ["-index-store-path"; file] )


let unchanged_response _ =
  with_argfile kept_flags (fun file -> assert_filtered [file; file] [file; file])


let recursive_response_terminates _ =
  with_argfile [] (fun file ->
      let filename = String.chop_prefix_exn file ~prefix:"@" in
      Out_channel.write_all filename ~data:(file ^ "\n-Ikept\n") ;
      assert_filtered [file] [file] )


let assert_args expected actual =
  OUnit2.assert_equal ~cmp:(List.equal String.equal) ~printer:(String.concat ~sep:" ") expected
    actual


let cc1 =
  [ "-cc1"
  ; "-triple"
  ; "aarch64-unknown-linux-android24"
  ; "-emit-obj"
  ; "-main-file-name"
  ; "a.c"
  ; "-fdebug-compilation-dir=/build/a"
  ; "-I"
  ; "include/a"
  ; "-Iinclude/b"
  ; "-isystem"
  ; "sys/a"
  ; "-Wall"
  ; "-Wno-unused-parameter"
  ; "-fcolor-diagnostics"
  ; "-O2"
  ; "-std=gnu11"
  ; "-D"
  ; "FOO=1"
  ; "-DBAR"
  ; "-U"
  ; "NDEBUG"
  ; "-include"
  ; "pre.h"
  ; "-dependency-file"
  ; "a.d"
  ; "-MT"
  ; "a.o"
  ; "-sys-header-deps"
  ; "-o"
  ; "a.o"
  ; "-x"
  ; "c"
  ; "a.c" ]


(* the input, the output, the action, the dependency outputs and the forced include go, and so do the
   flags that cannot change the predefined macros (file name, include paths, warnings, diagnostics,
   debug paths); the target flags, -O, -std and the language stay *)
let macro_args_keep_flags _ =
  assert_args
    [ "-cc1"
    ; "-triple"
    ; "aarch64-unknown-linux-android24"
    ; "-O2"
    ; "-std=gnu11"
    ; "-D"
    ; "FOO=1"
    ; "-DBAR"
    ; "-U"
    ; "NDEBUG"
    ; "-x"
    ; "c"
    ; "-E"
    ; "-dM"
    ; "/dev/null" ]
    (ClangCommand.Target.macro_args ~baseline:false cc1)


(* the baseline drops the -D and -U flags, joined or separate, and nothing else *)
let macro_args_baseline _ =
  assert_args
    [ "-cc1"
    ; "-triple"
    ; "aarch64-unknown-linux-android24"
    ; "-O2"
    ; "-std=gnu11"
    ; "-x"
    ; "c"
    ; "-E"
    ; "-dM"
    ; "/dev/null" ]
    (ClangCommand.Target.macro_args ~baseline:true cc1)


let parse_defines _ =
  OUnit2.assert_equal
    ~cmp:(List.equal (fun (a, b) (c, d) -> String.equal a c && String.equal b d))
    [("__x86_64__", "1"); ("EMPTY", ""); ("F(x,y)", "((x) + (y))"); ("S", "\"a b\"")]
    (TargetInfo.parse_defines
       [ "#define __x86_64__ 1"
       ; "#define EMPTY"
       ; "#define F(x,y) ((x) + (y))"
       ; "#define S \"a b\""
       ; "not a define" ] )


let pp_macros macros =
  List.map macros ~f:(fun (n, v) -> n ^ "=" ^ Option.value v ~default:"<undef>")
  |> String.concat ~sep:" "


(* allowlisted predefined macros, plus what the -D/-U changed against the baseline *)
let make_diff _ =
  let baseline =
    [ ("__clang__", "1")
    ; ("__clang_major__", "18")
    ; ("__clang_minor__", "1")
    ; ("__clang_patchlevel__", "8")
    ; ("__aarch64__", "1")
    ; ("__ANDROID__", "1")
    ; ("__ANDROID_API__", "24")
    ; ("NDEBUG", "1")
    ; ("__SOME_UNLISTED__", "1") ]
  in
  let defined =
    ("FOO", "1") :: ("BAR", "1")
    :: List.filter baseline ~f:(fun (n, _) -> not (String.equal n "NDEBUG"))
  in
  let t =
    TargetInfo.make ~triple:"aarch64-unknown-linux-android24" ~defined ~baseline
      ~undefined_by_command_line:["NDEBUG"]
  in
  OUnit2.assert_equal ~cmp:String.equal "18.1.8" t.compiler.version ;
  OUnit2.assert_equal ~cmp:String.equal ~printer:Fn.id
    "BAR=1 FOO=1 NDEBUG=<undef> __ANDROID_API__=24 __ANDROID__=1 __aarch64__=1 __clang__=1 \
     __clang_major__=18 __clang_minor__=1 __clang_patchlevel__=8"
    (pp_macros t.macros)


(* two units with different -D sets get different command-line macros *)
let make_two_units _ =
  let baseline = [("__x86_64__", "1")] in
  let a =
    TargetInfo.make ~triple:"x86_64-unknown-linux-gnu" ~defined:(("A", "1") :: baseline) ~baseline
      ~undefined_by_command_line:[]
  in
  let b =
    TargetInfo.make ~triple:"x86_64-unknown-linux-gnu" ~defined:(("B", "2") :: baseline) ~baseline
      ~undefined_by_command_line:[]
  in
  OUnit2.assert_equal ~cmp:String.equal ~printer:Fn.id "A=1 __x86_64__=1" (pp_macros a.macros) ;
  OUnit2.assert_equal ~cmp:String.equal ~printer:Fn.id "B=2 __x86_64__=1" (pp_macros b.macros)


(* -DX -UX: clang's last flag wins, X is not defined at the end, and the name is only in
   [undefined] although the baseline does not define it either; -UY -DY=1: only in [macros] *)
let make_last_flag_wins _ =
  let baseline = [("__x86_64__", "1")] in
  let t =
    TargetInfo.make ~triple:"x86_64-unknown-linux-gnu" ~defined:(("Y", "1") :: baseline) ~baseline
      ~undefined_by_command_line:["X"; "Y"]
  in
  OUnit2.assert_equal ~cmp:String.equal ~printer:Fn.id "X=<undef> Y=1 __x86_64__=1"
    (pp_macros t.macros)


let replace ~old ~by args = List.map args ~f:(fun arg -> if String.equal arg old then by else arg)

(* another unit of the same target: another file, output, dependency file, -I set and debug dir *)
let cc1_other_file =
  List.map cc1 ~f:(function
    | "a.c" ->
        "b.c"
    | "a.o" ->
        "b.o"
    | "a.d" ->
        "b.d"
    | "include/a" ->
        "include/c"
    | "-fdebug-compilation-dir=/build/a" ->
        "-fdebug-compilation-dir=/build/b"
    | arg ->
        arg )


(* the probe key (the probe's own arguments) is the same for units that differ only where the
   predefined macros cannot, and differs for a flag that can change them *)
let probe_key _ =
  let key ~baseline args = String.concat ~sep:" " (ClangCommand.Target.macro_args ~baseline args) in
  List.iter [false; true] ~f:(fun baseline ->
      OUnit2.assert_equal ~msg:"another file of the same target" ~printer:Fn.id (key ~baseline cc1)
        (key ~baseline cc1_other_file) ) ;
  List.iter
    [ ("another -D", replace ~old:"FOO=1" ~by:"FOO=2" cc1)
    ; ( "another triple"
      , replace ~old:"aarch64-unknown-linux-android24" ~by:"x86_64-unknown-linux-gnu" cc1 )
    ; ("another -O", replace ~old:"-O2" ~by:"-O0" cc1)
    ; ("another -std", replace ~old:"-std=gnu11" ~by:"-std=c17" cc1) ]
    ~f:(fun (msg, other) ->
      OUnit2.assert_bool msg
        (not (String.equal (key ~baseline:false cc1) (key ~baseline:false other))) )


(* a fake clang for the probe in a fresh directory: it records each run in [dir/runs], then runs
   [script] *)
let with_fake_clang ~script f =
  let dir = IFilename.temp_dir "clang_target" "" in
  let runs_file = dir ^/ "runs" in
  let prog = dir ^/ "probe.sh" in
  Out_channel.write_all prog ~data:("#!/bin/sh\necho run >> " ^ runs_file ^ "\n" ^ script) ;
  Unix.chmod prog ~perm:0o755 ;
  let cache_dir = dir ^/ "cache" in
  Unix.mkdir cache_dir ~perm:0o755 ;
  let runs () =
    if ISys.file_exists runs_file then List.length (In_channel.read_lines runs_file) else 0
  in
  Exn.protect ~f:(fun () -> f ~prog ~cache_dir ~runs) ~finally:(fun () -> Utils.rmtree dir)


let mk_cc1 prog args = ClangCommand.mk ~is_driver:false ClangQuotes.SingleQuotes ~prog ~args

let defines_script =
  "printf '#define __clang__ 1\\n#define __x86_64__ 1\\n'\n\
   for a in \"$@\"; do case \"$a\" in -D?*) echo \"#define ${a#-D} 1\" ;; esac; done\n"


(* by default (no --summary-export-target) a capture runs no probe at all: the fake clang never
   runs, nothing is cached, and every unit is recorded as not probed *)
let capture_without_flag_runs_no_probe _ =
  with_fake_clang ~script:defines_script (fun ~prog ~cache_dir ~runs ->
      List.iter
        [ cc1
        ; cc1_other_file
        ; replace ~old:"aarch64-unknown-linux-android24" ~by:"x86_64-unknown-linux-gnu" cc1 ]
        ~f:(fun args ->
          match ClangCommand.Target.at_capture ~cache_dir ~enabled:false (mk_cc1 prog args) with
          | TargetInfo.Unknown why ->
              OUnit2.assert_equal ~printer:Fn.id TargetInfo.not_probed_at_capture why
          | TargetInfo.Known _ ->
              OUnit2.assert_failure "a target was probed without --summary-export-target" ) ;
      OUnit2.assert_equal ~msg:"probe runs" ~printer:Int.to_string 0 (runs ()) ;
      OUnit2.assert_equal ~msg:"cache files" ~printer:Int.to_string 0
        (Array.length (Stdlib.Sys.readdir cache_dir)) )


(* one probe per distinct flag set in a capture: a second unit of the same target runs nothing; a
   unit with another -D set runs only the with-flags half (the baseline is the same); a unit for
   another target runs a whole probe *)
let probe_once_per_flag_set _ =
  with_fake_clang ~script:defines_script (fun ~prog ~cache_dir ~runs ->
      let capture args =
        match ClangCommand.Target.at_capture ~cache_dir ~enabled:true (mk_cc1 prog args) with
        | TargetInfo.Known _ ->
            ()
        | TargetInfo.Unknown why ->
            OUnit2.assert_failure ("target unknown: " ^ why)
      in
      let assert_runs n = OUnit2.assert_equal ~printer:Int.to_string n (runs ()) in
      capture cc1 ;
      assert_runs 2 ;
      capture cc1_other_file ;
      assert_runs 2 ;
      capture cc1 ;
      assert_runs 2 ;
      capture (replace ~old:"FOO=1" ~by:"FOO=2" cc1) ;
      assert_runs 3 ;
      capture (replace ~old:"aarch64-unknown-linux-android24" ~by:"x86_64-unknown-linux-gnu" cc1) ;
      assert_runs 5 )


(* a probe that fails never raises: the target is [Unknown] with the reason (the capture goes on,
   the export marks the unit), and nothing is cached *)
let assert_probe_fails ?timeout_s ?(args = cc1) ~script reason =
  with_fake_clang ~script (fun ~prog ~cache_dir ~runs:_ ->
      match ClangCommand.Target.probe ~cache_dir ?timeout_s (mk_cc1 prog args) with
      | TargetInfo.Known _ ->
          OUnit2.assert_failure ("the target is known; expected unknown: " ^ reason)
      | TargetInfo.Unknown why ->
          OUnit2.assert_bool
            (Printf.sprintf "%S does not name %S" why reason)
            (String.is_substring why ~substring:reason) ;
          OUnit2.assert_equal ~msg:"nothing cached" ~printer:(String.concat ~sep:" ") []
            (Stdlib.Sys.readdir cache_dir |> Array.to_list) )


let probe_exit_non_zero _ =
  assert_probe_fails ~script:"echo '#define __clang__ 1'\nexit 3\n" "exited with code 3"


let probe_timeout _ =
  assert_probe_fails ~timeout_s:0.5 ~script:"exec sleep 30\n" "timed out after 0.5s"


let probe_unparsable _ =
  assert_probe_fails ~script:"echo 'error: unknown argument'\n" "unparsable output" ;
  assert_probe_fails ~script:"true\n" "unparsable output: no #define line"


let probe_no_triple _ =
  assert_probe_fails ~script:defines_script
    ~args:(List.filter cc1 ~f:(fun a -> not (String.is_substring a ~substring:"triple")))
    "has no -triple"


let target_tests =
  let open OUnit2 in
  "clang_target"
  >::: [ "macro_args_keep_flags" >:: macro_args_keep_flags
       ; "macro_args_baseline" >:: macro_args_baseline
       ; "probe_key" >:: probe_key
       ; "capture_without_flag_runs_no_probe" >:: capture_without_flag_runs_no_probe
       ; "probe_once_per_flag_set" >:: probe_once_per_flag_set
       ; "probe_exit_non_zero" >:: probe_exit_non_zero
       ; "probe_timeout" >:: probe_timeout
       ; "probe_unparsable" >:: probe_unparsable
       ; "probe_no_triple" >:: probe_no_triple
       ; "parse_defines" >:: parse_defines
       ; "make_diff" >:: make_diff
       ; "make_two_units" >:: make_two_units
       ; "make_last_flag_wins" >:: make_last_flag_wins ]


let tests =
  let open OUnit2 in
  [ QualifiedCppNameTests.tests
  ; target_tests
  ; "biniou_input"
    >::: [ "growth_preserves_bytes" >:: buffer_growth
         ; "truncated_large_token" >:: truncated_large_token ]
  ; "frontend_stack_limit" >::: ["raised_not_lowered" >:: stack_limit]
  ; "frontend_errors" >::: ["protect_recovers" >:: protect_recovers]
  ; "clang_command_args"
    >::: [ "direct_pair" >:: direct_pair
         ; "contained_pair" >:: contained_pair
         ; "response_flag_direct_value" >:: response_flag_direct_value
         ; "direct_flag_response_value" >:: direct_flag_response_value
         ; "response_flag_response_value" >:: response_flag_response_value
         ; "forwarded_response_value" >:: forwarded_response_value
         ; "nested_response_value" >:: nested_response_value
         ; "repeated_response_value" >:: repeated_response_value
         ; "blank_lines_before_value" >:: blank_lines_before_value
         ; "quoted_empty_value" >:: quoted_empty_value
         ; "unchanged_response" >:: unchanged_response
         ; "recursive_response_terminates" >:: recursive_response_terminates ] ]
