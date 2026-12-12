(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging
module F = Format

(* The arguments [compile] gives kotlinc: argument files and [-J] arguments on the command line,
   and the others in an argument file of its own, one quoted argument per line. *)
let command_args args =
  let cli_args, file_args =
    let args = "-d" :: Config.javac_classes_out :: args in
    List.partition_tf args ~f:(fun arg ->
        (* Similarly to javac, argument files must not contain certain arguments. *)
        String.is_prefix ~prefix:"-J" arg || String.is_prefix ~prefix:"@" arg )
  in
  let quoted_file_args =
    List.map file_args ~f:(fun arg ->
        if String.contains arg '\'' then arg else F.sprintf "'%s'" arg )
  in
  (cli_args, quoted_file_args)


let compile prog args =
  let cli_args, quoted_file_args = command_args args in
  (* Pass non-special args via a file to avoid exceeding the command line size limit. *)
  let args_file =
    let file = IFilename.temp_file ~in_dir:(ResultsDir.get_path Temporary) "kotlinc_args" "" in
    Out_channel.with_file file ~f:(fun oc -> Out_channel.output_lines oc quoted_file_args) ;
    file
  in
  let args = cli_args @ ["@" ^ args_file] in
  L.debug Capture Quiet "Current working directory: '%s'@." (Stdlib.Sys.getcwd ()) ;
  let run cmd =
    let shell_cmd = List.map ~f:Escape.escape_shell cmd |> String.concat ~sep:" " in
    L.debug Capture Quiet "Trying to execute: %s@." shell_cmd ;
    match Utils.with_process_in shell_cmd In_channel.input_all with
    | log, Error err ->
        L.(die UserError)
          "@\n\
           *** Failed to execute compilation command: %s@\n\
           *** Command: %s@\n\
           *** Output:@\n\
           *** Infer needs a working compilation command to run.@."
          (IUnix.Exit_or_signal.to_string_hum (Error err))
          shell_cmd log
    | log, Ok () ->
        L.(debug Capture Quiet) "*** Success. Logs:@\n%s" log
  in
  run (prog :: args)


let kotlin_sources_from_args args =
  let is_kotlin_source_file arg =
    let stripped_arg = String.strip ~drop:(fun char -> Char.equal char '\"') arg in
    String.is_suffix ~suffix:".kt" stripped_arg
  in
  let source_files = ref [] in
  List.iter args ~f:(fun arg ->
      (* Expand arg files *)
      match String.chop_prefix ~prefix:"@" arg with
      | None ->
          if is_kotlin_source_file arg then source_files := arg :: !source_files
      | Some arg_file ->
          List.iter (In_channel.read_lines arg_file) ~f:(fun arg ->
              if is_kotlin_source_file arg then source_files := arg :: !source_files ) ) ;
  !source_files


(* The arguments in the text of an argument file, split as kotlinc splits them: on whitespace
   outside quotes. A single- or double-quoted part keeps its whitespace and, inside it only, a
   backslash escapes the next character; [''] is an empty argument, and an [@file] argument in the
   file is not expanded. *)
let split_arg_file text =
  let args = ref [] and arg = Buffer.create 64 and in_arg = ref false and quote = ref None in
  let length = String.length text in
  let end_arg () =
    if !in_arg then args := Buffer.contents arg :: !args ;
    Buffer.clear arg ;
    in_arg := false
  in
  let rec loop i =
    if i < length then
      let char = text.[i] in
      match !quote with
      | Some quote_char when Char.equal char quote_char ->
          quote := None ;
          loop (i + 1)
      | Some _ when Char.equal char '\\' ->
          if i + 1 < length then Buffer.add_char arg text.[i + 1] ;
          loop (i + 2)
      | Some _ ->
          Buffer.add_char arg char ;
          loop (i + 1)
      | None when Char.is_whitespace char ->
          end_arg () ;
          loop (i + 1)
      | None ->
          if Char.equal char '\'' || Char.equal char '"' then quote := Some char
          else Buffer.add_char arg char ;
          in_arg := true ;
          loop (i + 1)
  in
  loop 0 ;
  end_arg () ;
  List.rev !args


(* The arguments kotlinc reads, in its order: the command line [compile] runs, each argument file
   replaced by the arguments in it. *)
let effective_args args =
  let cli_args, quoted_file_args = command_args args in
  List.concat_map cli_args ~f:(fun arg ->
      match String.chop_prefix ~prefix:"@" arg with
      | Some arg_file ->
          split_arg_file (In_channel.read_all arg_file)
      | None ->
          [arg] )
  @ split_arg_file (String.concat ~sep:"\n" quoted_file_args)


(* kotlinc's options that take a value. kotlinc takes it from the next argument, whatever it looks
   like, or after [=] in the same one. An advanced option, [-X...], takes its value after [=]
   only: kotlinc reads the next argument too but warns that the form is obsolete, and which of these
   options take a value depends on the compiler version. *)
let options_with_value =
  [ "-api-version"
  ; "-classpath"
  ; "-cp"
  ; "-d"
  ; "-e"
  ; "-expression"
  ; "-jdk-home"
  ; "-jvm-default"
  ; "-jvm-target"
  ; "-kotlin-home"
  ; "-language-version"
  ; "-module-name"
  ; "-opt-in"
  ; "-P"
  ; "-script-templates" ]


type options =
  {classpath: string option; kotlin_home: string option; no_stdlib: bool; no_reflect: bool}

(* The options among [args] that tell kotlinc where its classes are, read as kotlinc reads them:
   from left to right, an option's value is never an option itself, the last value of a repeated
   option is the one used, a flag is on unless given [=false], and the arguments after [--] are
   not options. *)
let parse_options args =
  let set options name value =
    let on = match value with `Flag -> true | `Value value -> not (String.equal value "false") in
    match (name, value) with
    | ("-cp" | "-classpath"), `Value value ->
        {options with classpath= Some value}
    | "-kotlin-home", `Value value ->
        {options with kotlin_home= Some value}
    | "-no-stdlib", _ ->
        {options with no_stdlib= on}
    | "-no-reflect", _ ->
        {options with no_reflect= on}
    | _ ->
        options
  in
  let rec loop options = function
    | [] | "--" :: _ ->
        options
    | arg :: rest when List.mem options_with_value arg ~equal:String.equal -> (
      match rest with value :: rest -> loop (set options arg (`Value value)) rest | [] -> options )
    | arg :: rest -> (
      match String.lsplit2 arg ~on:'=' with
      | Some (name, value) when String.is_prefix name ~prefix:"-" ->
          loop (set options name (`Value value)) rest
      | _ ->
          loop (set options arg `Flag) rest )
  in
  loop {classpath= None; kotlin_home= None; no_stdlib= false; no_reflect= false} args


let separator = if Sys.win32 then ';' else ':'

let realpath path =
  match Utils.realpath ~warn_on_error:false path with
  | real ->
      Some real
  | exception Unix.Unix_error _ ->
      None


(* [path] as kotlinc opens it, as an absolute path the Java frontend reads the same way; [None] if
   there is nothing there or the frontend cannot take it. kotlinc takes a relative path from the
   directory it runs in and lets the file system follow symbolic links and [..], but the frontend
   joins a relative path to the project root and drops [..] itself. The path is kept as given
   otherwise: the frontend opens a file as an archive only if its name ends in [.jar] or [.zip],
   and a link with such a name can point at a file without one. The frontend's class path is one
   string of paths separated by [separator], which a path containing it cannot be part of. *)
let resolve path =
  let path = if Filename.is_relative path then Stdlib.Sys.getcwd () ^/ path else path in
  let resolved =
    if not (List.mem (String.split path ~on:'/') Filename.parent_dir_name ~equal:String.equal) then
      Option.some_if (ISys.file_exists path) path
    else
      match Filename.basename path with
      | "." | ".." ->
          realpath path
      | name ->
          Option.bind
            (realpath (Filename.dirname path))
            ~f:(fun dir -> Option.some_if (ISys.file_exists (dir ^/ name)) (dir ^/ name))
  in
  Option.filter resolved ~f:(fun path -> not (String.mem path separator))


let classpaths_from_args args =
  let options = parse_options (effective_args args) in
  let explicit =
    (* the entries kotlinc found, as it found them; any other entry is left to the Java frontend *)
    Option.value_map options.classpath ~default:[] ~f:(String.split ~on:separator)
    |> List.map ~f:(fun entry -> Option.value (resolve entry) ~default:entry)
  in
  let libraries =
    (if options.no_stdlib then [] else ["kotlin-stdlib.jar"; "kotlin-script-runtime.jar"])
    @ if options.no_stdlib || options.no_reflect then [] else ["kotlin-reflect.jar"]
  in
  let implicit =
    match options.kotlin_home with
    | None ->
        (* without [-kotlin-home] kotlinc finds its home from where the compiler is installed,
           which the launcher Infer runs need not show *)
        []
    | Some home ->
        (* the file an entry is, whatever names lead to it *)
        let identity path = Option.value (realpath path) ~default:path in
        let explicit_files = lazy (List.map explicit ~f:identity) in
        List.filter_map libraries ~f:(fun library ->
            resolve (home ^/ "lib" ^/ library)
            |> Option.filter ~f:(fun jar ->
                (* a library kotlinc was given already is not repeated; the frontend opens every
                   archive on its classpath, and one it cannot read aborts the capture *)
                (not (List.mem (Lazy.force explicit_files) (identity jar) ~equal:String.equal))
                && Utils.zip_can_open jar ) )
  in
  (explicit, implicit)


let capture ~prog ~args =
  compile prog args ;
  if not (InferCommand.equal Config.command Compile) then (
    let sources = kotlin_sources_from_args args in
    let classpath, fallback_classpath = classpaths_from_args args in
    L.debug Capture Quiet "kotlinc's own libraries: %a@." (Pp.seq F.pp_print_string)
      fallback_classpath ;
    JMain.from_arguments ~classpath ~fallback_classpath Config.javac_classes_out ~sources )
