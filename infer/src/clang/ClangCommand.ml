(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging

type t =
  { exec: string
  ; argv: string list
  ; orig_argv: string list
  ; quoting_style: ClangQuotes.style
  ; is_driver: bool }

(** name of the plugin to use *)
let plugin_name = "BiniouASTExporter"

let value_of_argv_option argv opt_name =
  List.fold
    ~f:(fun (prev_arg, result) arg ->
      let result' =
        if Option.is_some result then result
        else if String.equal opt_name prev_arg then Some arg
        else None
      in
      (arg, result') )
    ~init:("", None) argv
  |> snd


(** Like [value_of_argv_option] but also searches inside @argfiles recursively. *)
let rec value_of_argv_option_deep argv opt_name =
  let strip s =
    String.strip s |> Utils.strip_balanced_once ~drop:(function '"' | '\'' -> true | _ -> false)
  in
  let rec aux prev_arg = function
    | [] ->
        None
    | at_argfile :: tl when String.is_prefix at_argfile ~prefix:"@" -> (
        let argfile = String.chop_prefix_exn ~prefix:"@" at_argfile in
        match In_channel.read_lines argfile with
        | lines ->
            let result = value_of_argv_option_deep (List.map ~f:strip lines) opt_name in
            if Option.is_some result then result else aux "" tl
        | exception _ ->
            aux "" tl )
    | arg :: _ when String.equal opt_name prev_arg ->
        Some arg
    | arg :: tl ->
        aux arg tl
  in
  aux "" argv


let value_of_option {orig_argv} = value_of_argv_option orig_argv

let has_flag {orig_argv} flag = List.exists ~f:(String.equal flag) orig_argv

let can_attach_ast_exporter cmd =
  let is_supported_language cmd =
    match value_of_option cmd "-x" with
    | None ->
        if cmd.is_driver then (* let's continue and ask clang -### *) true
        else (
          L.external_warning "malformed -cc1 command has no \"-x\" flag!" ;
          false )
    | Some "cuda" ->
        false
    | Some lang when String.is_prefix ~prefix:"assembler" lang ->
        false
    | Some _ ->
        true
  in
  (* -Eonly is -cc1 flag that gets produced by 'clang -M -### ...' *)
  let is_preprocessor_only cmd = has_flag cmd "-E" || has_flag cmd "-Eonly" in
  (cmd.is_driver || has_flag cmd "-cc1")
  && is_supported_language cmd
  && not (is_preprocessor_only cmd)


let may_capture cmd = can_attach_ast_exporter cmd

let argv_cons a b = a :: b

let argv_do_if cond action x = if cond then action x else x

let file_arg_cmd_sanitizer cmd =
  let file = ClangQuotes.mk_arg_file "clang_command_" cmd.quoting_style cmd.argv in
  {cmd with argv= [Format.sprintf "@%s" file]}


let libcxx_include_to_override_regex =
  Option.map ~f:Str.regexp Config.clang_libcxx_include_to_override_regex


let fcp_clang_resource_include_dir =
  let clang_lib_dir = Config.fcp_dir ^/ "clang" ^/ "install" ^/ "lib" ^/ "clang" in
  lazy
    ( match Stdlib.Sys.readdir clang_lib_dir |> Array.to_list with
    | [version] ->
        let include_dir = clang_lib_dir ^/ version ^/ "include" in
        if ISys.file_exists include_dir then Some include_dir
        else (
          L.external_warning "Clang resource include directory does not exist: %s@\n" include_dir ;
          None )
    | versions ->
        L.external_warning "Expected exactly one version directory in %s, found: [%s]@\n"
          clang_lib_dir
          (String.concat ~sep:", " versions) ;
        None
    | exception Sys_error msg ->
        L.external_warning "Cannot read clang resource directory %s: %s@\n" clang_lib_dir msg ;
        None )


(** Filter arguments from [args], looking into argfiles too. [replace_options_arg prev arg] returns
    [arg'], where [arg'] is the new version of [arg] given the preceding arguments (in reverse
    order) [prev]. *)
let filter_and_replace_unsupported_args ?(replace_options_arg = fun _ s -> s) ?(post_args = [])
    ?(pre_args = []) args =
  let drop_xclang = function "-Xclang" :: tl -> tl | args -> args in
  (* A block listed entry ending in [=] matches every argument starting with it, for flags whose
     values cannot be enumerated. *)
  let is_block_listed flag =
    List.exists Config.clang_block_listed_flags ~f:(fun blocked ->
        String.equal blocked flag
        || (String.is_suffix blocked ~suffix:"=" && String.is_prefix flag ~prefix:blocked) )
  in
  (* [pending_arg] records whether a removed flag still needs its direct or forwarded argument
     removed; [res_rev] is the reversed result, [changed] records any change. *)
  let rec aux in_argfiles (pending_arg, res_rev, changed) args =
    match args with
    | [] ->
        (pending_arg, res_rev, changed)
    (* Expand before consuming a pending argument: the file's first argument is the value,
       and its remaining arguments must survive. Track only active files so later occurrences
       of the same response file are filtered too. *)
    | at_argfile :: tl
      when String.is_prefix at_argfile ~prefix:"@" && not (IString.Set.mem at_argfile in_argfiles)
      -> (
        let in_argfiles' = IString.Set.add at_argfile in_argfiles in
        let argfile = String.slice at_argfile 1 (String.length at_argfile) in
        match In_channel.read_lines argfile with
        | lines ->
            (* poor parsing of arguments with some stripping supported; hope that tools generating
               argfiles more or less put one argument per line *)
            let strip s =
              let s = String.strip s in
              if String.is_empty s then None
              else
                Some
                  (Utils.strip_balanced_once ~drop:(function '"' | '\'' -> true | _ -> false) s)
            in
            let pending_arg_after_file, rev_res_with_file_args, changed_file =
              List.filter_map ~f:strip lines |> aux in_argfiles' (pending_arg, res_rev, false)
            in
            let ends_with_xclang =
              match rev_res_with_file_args with "-Xclang" :: _ -> true | _ -> false
            in
            (* Expose a trailing wrapper so a blocked argument after the file can remove it. *)
            if changed_file || ends_with_xclang then
              aux in_argfiles (pending_arg_after_file, rev_res_with_file_args, true) tl
            else
              (* keep the same argfile if we haven't needed to change anything in it *)
              aux in_argfiles (pending_arg_after_file, at_argfile :: res_rev, changed) tl
        | exception e ->
            L.external_warning "Error reading argument file '%s': %s@\n" at_argfile
              (Exn.to_string e) ;
            aux in_argfiles (None, at_argfile :: res_rev, changed) tl )
    | arg :: tl when Option.is_some pending_arg ->
        (* in the unlikely event that a block listed flag with arg sits as the last option in some
         arg file, we need to remove its argument now *)
        let pending_arg =
          match (pending_arg, arg) with Some `Forwarded, "-Xclang" -> Some `Direct | _ -> None
        in
        aux in_argfiles (pending_arg, res_rev, true) tl
    | flag :: tl
      when is_block_listed flag
           || String.lsplit2 ~on:'=' flag
              |> function
              | Some (flag, _arg) ->
                  List.mem ~equal:String.equal Config.clang_block_listed_flags_with_arg flag
              | None ->
                  false ->
        aux in_argfiles (None, drop_xclang res_rev, true) tl
    | flag :: tl when List.mem ~equal:String.equal Config.clang_block_listed_flags_with_arg flag ->
        (* remove the flag and its arg separately in case we are at the end of an argfile *)
        let pending_arg = match res_rev with "-Xclang" :: _ -> `Forwarded | _ -> `Direct in
        aux in_argfiles (Some pending_arg, drop_xclang res_rev, true) tl
    | arg :: tl ->
        let arg' = replace_options_arg res_rev arg in
        aux in_argfiles (None, arg' :: res_rev, changed || not (phys_equal arg arg')) tl
  in
  match aux IString.Set.empty (None, [], false) args with
  | _, res_rev, _ ->
      (* return non-reversed list *)
      List.append pre_args (List.rev_append res_rev post_args)


(** Work around various path or library issues occurring when one tries to substitute Apple's
    version of clang with a different version. Also mitigate version discrepancies in clang's fatal
    warnings. *)
let clang_cc1_cmd_sanitizer cmd =
  let replace_args arg = function
    | Some override_regex when Str.string_match override_regex arg 0 ->
        Lazy.force fcp_clang_resource_include_dir |> Option.value ~default:arg
    | _ ->
        arg
  in
  (* command line options not supported by the opensource compiler or the plugins *)
  let replace_options_arg options arg =
    match (options, arg) with
    | [], _ ->
        arg
    | "-arch" :: _, "armv7k" ->
        (* replace armv7k arch with armv7 *) "armv7"
    | _, arg when String.is_suffix arg ~suffix:"dep.tmp" ->
        (* compilation-database Buck integration produces path to `dep.tmp` file that doesn't exist. Create it *)
        IUnix.mkdir_p (Filename.dirname arg) ;
        arg
    | "-dependency-file" :: _, _
      when Option.exists Config.buck_mode ~f:BuckMode.is_clang_compilation_db ->
        (* In compilation database mode, dependency files are not assumed to exist *)
        "/dev/null"
    | "-idirafter" :: _, arg ->
        replace_args arg Config.clang_idirafter_to_override_regex
    | "-isystem" :: _, arg ->
        replace_args arg Config.clang_isystem_to_override_regex
    | "-I" :: _, arg -> (
      match libcxx_include_to_override_regex with
      | Some libcxx_include_to_override_regex
        when Str.string_match libcxx_include_to_override_regex arg 0 ->
          Config.fcp_dir ^/ "clang" ^/ "install" ^/ "include" ^/ "c++" ^/ "v1"
      | _ ->
          arg )
    | _ ->
        arg
  in
  let explicit_sysroot_passed = has_flag cmd "-isysroot" in
  (* supply isysroot only when SDKROOT is not set up and explicit isysroot is not provided,
     cf. https://lists.apple.com/archives/xcode-users/2005/Dec/msg00524.html
     for details on the effects of setting SDKROOT *)
  let implicit_sysroot =
    if not explicit_sysroot_passed then
      Option.map Config.implicit_sdk_root ~f:(fun x -> ["-isysroot"; x]) |> Option.value ~default:[]
    else []
  in
  let pre_args_rev = [] |> List.rev_append implicit_sysroot in
  let post_args_rev =
    []
    |> List.rev_append ["-include"; Config.lib_dir ^/ "clang_wrappers" ^/ "global_defines.h"]
    |>
    (* Never error on warnings. Clang is often more strict than Apple's version.  These arguments
          are appended at the end to override previous opposite settings.  How it's done: suppress
          all the warnings, since there are no warnings, compiler can't elevate them to error
          level. *)
    argv_cons "-Wno-everything"
  in
  let clang_arguments =
    filter_and_replace_unsupported_args ~replace_options_arg ~post_args:(List.rev post_args_rev)
      ~pre_args:(List.rev pre_args_rev) cmd.argv
  in
  (* When the bundled clang is used as the driver for -### expansion, it discovers its own libc++
     headers but may omit the SDK's C++ headers (e.g., cxxabi.h). We cannot simply add the SDK's
     c++/v1 directory to the include path because this breaks the #include_next chain for
     stdatomic.h: the clang resource dir's stdatomic.h does #include_next and finds the SDK's
     c++/v1/stdatomic.h (guarded by _LIBCPP_STDATOMIC_H, already defined), swallowing the C
     atomics definitions. Instead, we create a temporary directory containing only the needed
     headers (cxxabi.h and __cxxabi_config.h) symlinked from the SDK, avoiding the conflict.
     Only for C++ compilations; these headers are not needed for plain C.
     Note: -isysroot is typically nested inside @argfiles so we must search them recursively. *)
  let clang_arguments =
    if cmd.is_driver then
      let lang = value_of_argv_option_deep clang_arguments "-x" in
      let is_cxx_compilation =
        match lang with
        | Some l ->
            String.is_prefix l ~prefix:"c++" || String.is_suffix l ~suffix:"++"
        | None ->
            (* No explicit -x flag; check if source file extension implies C++/ObjC++ *)
            List.exists clang_arguments ~f:(fun arg ->
                List.exists [".mm"; ".cpp"; ".cc"; ".cxx"; ".c++"; ".C"] ~f:(fun suffix ->
                    String.is_suffix arg ~suffix ) )
      in
      if is_cxx_compilation then
        match value_of_argv_option_deep clang_arguments "-isysroot" with
        | Some sysroot ->
            let sdk_cxx_include = sysroot ^/ "usr" ^/ "include" ^/ "c++" ^/ "v1" in
            let cxxabi_h = sdk_cxx_include ^/ "cxxabi.h" in
            if ISys.file_exists cxxabi_h then (
              let sdk_cxx_include_abs =
                if Filename.is_relative sdk_cxx_include then Unix.getcwd () ^/ sdk_cxx_include
                else sdk_cxx_include
              in
              let tmp_dir = IFilename.temp_dir "infer_cxxabi" "" in
              let symlink src dst =
                let src_path = sdk_cxx_include_abs ^/ src in
                if ISys.file_exists src_path then
                  try IUnix.symlink ~target:src_path ~link_name:(tmp_dir ^/ dst) ()
                  with Unix.Unix_error _ -> ()
              in
              symlink "cxxabi.h" "cxxabi.h" ;
              symlink "__cxxabi_config.h" "__cxxabi_config.h" ;
              clang_arguments @ ["-Xclang"; "-internal-isystem"; "-Xclang"; tmp_dir] )
            else clang_arguments
        | None ->
            clang_arguments
      else clang_arguments
    else clang_arguments
  in
  file_arg_cmd_sanitizer {cmd with argv= clang_arguments}


let mk ~is_driver quoting_style ~prog ~args =
  (* Some arguments break the compiler so they need to be removed even before the normalization step *)
  let sanitized_args = filter_and_replace_unsupported_args args in
  let sanitized_args =
    if is_driver then sanitized_args @ Config.clang_extra_flags else sanitized_args
  in
  {exec= prog; orig_argv= sanitized_args; argv= sanitized_args; quoting_style; is_driver}


let to_unescaped_args cmd =
  let mk_exec_argv normalizer =
    let {exec; argv} = normalizer cmd in
    exec :: argv
  in
  if can_attach_ast_exporter cmd then mk_exec_argv clang_cc1_cmd_sanitizer
  else if String.is_prefix ~prefix:"clang" (Filename.basename cmd.exec) then
    (* `clang` supports argument files and the commands can be longer than the maximum length of the
       command line, so put arguments in a file *)
    mk_exec_argv file_arg_cmd_sanitizer
  else (* other commands such as `ld` do not support argument files *)
    mk_exec_argv (fun x -> x)


let pp f cmd = to_unescaped_args cmd |> Pp.cli_args f

let command_to_run cmd =
  to_unescaped_args cmd
  |> List.map ~f:(ClangQuotes.quote cmd.quoting_style)
  |> String.concat ~sep:" "


let with_plugin_args args =
  let plugin_arg_flag = "-plugin-arg-" ^ plugin_name in
  let args_before_rev =
    []
    |>
    (* -cc1 has to be the first argument or clang will think it runs in driver mode *)
    argv_cons "-cc1"
    |> List.rev_append
         [ "-load"
         ; Config.clang_plugin_path
         ; (* (t7400979) this is a workaround to avoid that clang crashes when the -fmodules flag and the
           YojsonASTExporter plugin are used. Since the -plugin argument disables the generation of .o
           files, we invoke apple clang again to generate the expected artifacts. This will keep
           xcodebuild plus all the sub-steps happy. *)
           (if has_flag args "-fmodules" then "-plugin" else "-add-plugin")
         ; plugin_name
         ; plugin_arg_flag
         ; "-"
         ; plugin_arg_flag
         ; "PREPEND_CURRENT_DIR=1"
         ; plugin_arg_flag
         ; "MAX_STRING_SIZE=" ^ string_of_int CFrontend_config.biniou_buffer_size
         ; plugin_arg_flag
         ; (* the names of specializations local to a unit carry its main file, relative to the
              workspace, or else to the project root, as source files are: they do not depend on
              where the project is, nor on which project root of the workspace captured it *)
           "UNIT_ROOT=" ^ Option.value Config.workspace ~default:Config.project_root ]
  in
  (* -O0 keeps the optimiser from running, which is all this capture wants from it: the AST is
     built before any optimisation, so the optimisation level cannot rewrite what gets exported.
     What it does rewrite is the preprocessor. -O0 is appended after the original arguments and
     the last level wins, so a translation unit the build compiles optimised is preprocessed here
     as an unoptimised one. Source that asserts the level it needs stops compiling and is not
     analysed at all, and source that merely branches on the level is analysed in a form that is
     never built. Keep -O0 for the optimiser, and put the macros of the original level back. *)
  (* A command that names one of these macros itself has already said what it wants of it, and a
     -D or -U on the original line is not ours to overrule: a build that compiles optimised and
     then removes __OPTIMIZE__ gets a preprocessor without it, here as in the real compile. Both
     the joined and the separate spelling count. *)
  let macro_name s = match String.lsplit2 s ~on:'=' with Some (name, _) -> name | None -> s in
  let macros_named_by_command =
    let rec collect acc = function
      | [] ->
          acc
      | ("-D" | "-U") :: value :: rest ->
          collect (macro_name value :: acc) rest
      | arg :: rest ->
          if String.is_prefix arg ~prefix:"-D" || String.is_prefix arg ~prefix:"-U" then
            collect (macro_name (String.drop_prefix arg 2) :: acc) rest
          else collect acc rest
    in
    collect [] args.orig_argv
  in
  let left_to_the_command flag =
    List.mem macros_named_by_command (macro_name (String.drop_prefix flag 2)) ~equal:String.equal
  in
  let optimize_macros =
    let last_o_level =
      List.fold args.orig_argv ~init:None ~f:(fun acc arg ->
          match arg with
          | "-O0" ->
              Some `None
          | "-O" | "-O1" | "-O2" | "-O3" | "-Ofast" | "-Og" ->
              Some `Speed
          | "-Os" | "-Oz" ->
              Some `Size
          | _ ->
              acc )
    in
    match last_o_level with
    | None | Some `None ->
        []
    | Some `Speed ->
        ["-U__NO_INLINE__"; "-D__OPTIMIZE__=1"]
    | Some `Size ->
        ["-U__NO_INLINE__"; "-D__OPTIMIZE__=1"; "-D__OPTIMIZE_SIZE__=1"]
  in
  let optimize_macros = List.filter optimize_macros ~f:(fun f -> not (left_to_the_command f)) in
  let args_after_rev =
    List.rev optimize_macros |> argv_cons "-O0" |> argv_cons "-fno-builtin"
    |> argv_do_if Config.fcp_syntax_only (argv_cons "-fsyntax-only")
  in
  {args with argv= List.rev_append args_before_rev (args.argv @ List.rev args_after_rev)}


let prepend_arg arg clang_args = {clang_args with argv= arg :: clang_args.argv}

let append_args args clang_args = {clang_args with argv= clang_args.argv @ args}

let get_orig_argv {exec; orig_argv} = exec :: orig_argv

let get_exec {exec} = exec

let with_args cmd args = {cmd with argv= args; orig_argv= args}

(** the target a unit is analysed for (TargetInfo), from its -cc1 command *)
module Target = struct
  (* flags followed by a value that name the input, an output, or a file the command would write or
     force-include (the macros of a forced include are a header's, not the target's) *)
  let dropped_with_value =
    [ "-o"
    ; "-dependency-file"
    ; "-MT"
    ; "-MQ"
    ; "-MF"
    ; "-include"
    ; "-include-pch"
    ; "-imacros"
    ; "-serialize-diagnostic-file" ]


  (* the command's action and its dependency outputs; [-emit-*] actions are matched by prefix *)
  let dropped_alone =
    [ "-fsyntax-only"
    ; "-S"
    ; "-E"
    ; "-Eonly"
    ; "-c"
    ; "-dM"
    ; "-sys-header-deps"
    ; "-MD"
    ; "-MMD"
    ; "-MG"
    ; "-MP"
    ; "-module-file-deps" ]


  (* flags that cannot change the predefined macros of an empty input with no forced include: the
     main file's name, include search paths, diagnostics, and debug-info and coverage paths. They
     differ from unit to unit (the file name, a target's -I set) without changing the target, so
     dropping them lets such units share one probe: with a value ... *)
  let no_predefines_with_value =
    [ "-main-file-name"
    ; "-I"
    ; "-isystem"
    ; "-iquote"
    ; "-idirafter"
    ; "-internal-isystem"
    ; "-internal-externc-isystem"
    ; "-iprefix"
    ; "-iwithprefix"
    ; "-iwithprefixbefore"
    ; "-ivfsoverlay"
    ; "-fdebug-compilation-dir"
    ; "-fcoverage-compilation-dir"
    ; "-dwarf-debug-flags"
    ; "-split-dwarf-file"
    ; "-split-dwarf-output"
    ; "-coverage-notes-file"
    ; "-coverage-data-file"
    ; "-ferror-limit"
    ; "-fmessage-length" ]


  (* ... joined to their value, warnings ... *)
  let no_predefines_prefixes =
    [ "-I"
    ; "-isystem"
    ; "-iquote"
    ; "-idirafter"
    ; "-fdebug-compilation-dir="
    ; "-fcoverage-compilation-dir="
    ; "-fdebug-prefix-map="
    ; "-ffile-prefix-map="
    ; "-fmacro-prefix-map="
    ; "-fcoverage-prefix-map="
    ; "-ferror-limit="
    ; "-fmessage-length="
    ; "-fdiagnostics-"
    ; "-W" ]


  (* ... or alone *)
  let no_predefines_alone = ["-w"; "-fcolor-diagnostics"; "-fno-color-diagnostics"]

  let is_macro_flag arg =
    String.length arg > 2 && (String.is_prefix arg ~prefix:"-D" || String.is_prefix arg ~prefix:"-U")


  let macro_args ~baseline args =
    (* the main input is the last argument that is not a flag, as [Capture.cc1_capture] takes it *)
    let without_input =
      match List.rev args with
      | [] ->
          []
      | rev_args -> (
        match List.findi rev_args ~f:(fun _ arg -> not (String.is_prefix arg ~prefix:"-")) with
        | Some (i, _) ->
            List.rev (List.filteri rev_args ~f:(fun j _ -> j <> i))
        | None ->
            args )
    in
    let rec drop acc = function
      | [] ->
          List.rev acc
      | flag :: _ :: tl
        when List.mem dropped_with_value flag ~equal:String.equal
             || List.mem no_predefines_with_value flag ~equal:String.equal ->
          drop acc tl
      | ("-D" | "-U") :: _ :: tl when baseline ->
          drop acc tl
      | arg :: tl when baseline && is_macro_flag arg ->
          drop acc tl
      | arg :: tl
        when List.mem dropped_alone arg ~equal:String.equal
             || List.mem no_predefines_alone arg ~equal:String.equal
             || String.is_prefix arg ~prefix:"-emit-"
             || List.exists no_predefines_prefixes ~f:(fun prefix -> String.is_prefix arg ~prefix)
        ->
          drop acc tl
      | arg :: tl ->
          drop (arg :: acc) tl
    in
    drop [] without_input @ ["-E"; "-dM"; "/dev/null"]


  exception Probe_failed of string

  let probe_timeout_s = 60.

  let default_cache_dir () =
    let dir = ResultsDir.get_path Temporary ^/ "clang-target" in
    Utils.create_dir dir ;
    dir


  (* run [prog args] and read its standard output within [timeout_s] seconds; [Error why] when it
     exits non-zero, is killed by a signal or times out (then it is killed) *)
  let run_probe ~timeout_s prog args =
    let {IUnix.Process_info.pid; stdin; stdout; stderr} = IUnix.create_process ~prog ~args in
    Unix.close stdin ;
    let out = Buffer.create 65536 in
    let buf = Bytes.create 65536 in
    let deadline = Unix.gettimeofday () +. timeout_s in
    let rec read_all fds =
      if List.is_empty fds then `Done
      else
        let left = deadline -. Unix.gettimeofday () in
        if Float.(left <= 0.) then `Timed_out
        else
          let {IUnix.Select_fds.read; _} =
            IUnix.select ~restart:true ~read:fds ~write:[] ~except:[]
              ~timeout:(`After (Time_ns.Span.of_sec left))
              ()
          in
          List.fold read ~init:fds ~f:(fun fds fd ->
              let n = IUnix.read ~pos:0 ~len:(Bytes.length buf) fd ~buf in
              if Int.equal n 0 then List.filter fds ~f:(fun fd' -> not (phys_equal fd fd'))
              else (
                if phys_equal fd stdout then Buffer.add_subbytes out buf ~pos:0 ~len:n ;
                fds ) )
          |> read_all
    in
    let outcome = read_all [stdout; stderr] in
    ( match outcome with
    | `Timed_out -> (
      try Unix.kill ~pid:(Pid.to_int pid) ~signal:(Signal.to_caml_int Signal.kill)
      with Unix.Unix_error _ -> () )
    | `Done ->
        () ) ;
    let status = IUnix.waitpid pid in
    Unix.close stdout ;
    Unix.close stderr ;
    match (outcome, status) with
    | `Timed_out, _ ->
        Error (Printf.sprintf "timed out after %gs" timeout_s)
    | `Done, Ok () ->
        Ok (String.split_lines (Buffer.contents out))
    | `Done, (Error _ as status) ->
        Error (IUnix.Exit_or_signal.to_string_hum status)


  (* [-E -dM] prints only [#define] lines, and always some: anything else is not a macro list *)
  let check_defines lines =
    match List.filter lines ~f:(fun line -> not (String.is_empty (String.strip line))) with
    | [] ->
        Error "unparsable output: no #define line"
    | lines -> (
      match List.find lines ~f:(fun line -> not (String.is_prefix line ~prefix:"#define ")) with
      | Some line ->
          Error (Printf.sprintf "unparsable output: %S is not a #define line" line)
      | None ->
          Ok lines )


  (* the [-E -dM] output of [cmd]'s program run with [args]. The cache key is the exact probe:
     the program and every argument it runs with, so units with the same flag set run it once per
     capture (concurrent capture processes share the files). [Error why] when the probe fails;
     nothing is cached then. *)
  let defines ~cache_dir ~timeout_s cmd args =
    let key =
      String.concat ~sep:"\000" (get_exec cmd :: args)
      |> Stdlib.Digest.string |> Stdlib.Digest.to_hex
    in
    let cached = cache_dir ^/ key in
    if ISys.file_exists cached then Ok (In_channel.read_lines cached)
    else
      let run = with_args cmd args in
      let probe =
        match to_unescaped_args run with
        | prog :: args ->
            run_probe ~timeout_s prog args
        | [] ->
            Error "empty command"
      in
      match Result.bind probe ~f:check_defines with
      | Ok lines ->
          (* written to a temporary file and renamed, so a unit captured concurrently reads all of
             it or none *)
          Utils.with_intermediate_temp_file_out cached ~f:(fun oc ->
              Out_channel.output_lines oc lines ) ;
          Ok lines
      | Error why ->
          (* the command goes to the log only: the reason reaches the export, which must not carry the
             command's paths *)
          L.external_warning "Target probe failed (%s): %a@\n" why pp run ;
          Error why


  (* the names of the command's -U flags, separate or joined *)
  let undefined_names args =
    let rec go acc = function
      | "-U" :: name :: tl ->
          go (name :: acc) tl
      | arg :: tl when String.length arg > 2 && String.is_prefix arg ~prefix:"-U" ->
          go (String.drop_prefix arg 2 :: acc) tl
      | _ :: tl ->
          go acc tl
      | [] ->
          acc
    in
    go [] args


  let of_command ~cache_dir ~timeout_s cmd =
    let args = List.tl (get_orig_argv cmd) |> Option.value ~default:[] in
    let triple =
      List.find_mapi args ~f:(fun i arg ->
          if String.equal arg "-triple" then List.nth args (i + 1) else None )
    in
    let triple =
      match triple with
      | Some triple ->
          triple
      | None ->
          raise (Probe_failed "the -cc1 command has no -triple")
    in
    let defines args =
      match defines ~cache_dir ~timeout_s cmd args with
      | Ok lines ->
          TargetInfo.parse_defines lines
      | Error why ->
          raise (Probe_failed why)
    in
    let defined = defines (macro_args ~baseline:false args) in
    let baseline = defines (macro_args ~baseline:true args) in
    TargetInfo.make ~triple ~defined ~baseline ~undefined_by_command_line:(undefined_names args)


  (* a unit whose target cannot be read is captured and analysed exactly as any other: only its
     export record says the target is unknown, and why *)
  let probe ?cache_dir ?(timeout_s = probe_timeout_s) cmd =
    let cache_dir = match cache_dir with Some dir -> dir | None -> default_cache_dir () in
    match of_command ~cache_dir ~timeout_s cmd with
    | target ->
        TargetInfo.Known target
    | exception Probe_failed why ->
        L.(debug Capture Quiet)
          "Target of the unit unknown, its export record is marked so: %s@\n" why ;
        TargetInfo.Unknown why


  (* the probe runs only when the capture is asked for it ([--summary-export-target]); otherwise
     nothing runs and the export marks the unit as not probed *)
  let at_capture ?cache_dir ?timeout_s ~enabled cmd =
    if enabled then probe ?cache_dir ?timeout_s cmd
    else TargetInfo.Unknown TargetInfo.not_probed_at_capture
end
