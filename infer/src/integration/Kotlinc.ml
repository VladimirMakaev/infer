(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging
module F = Format

let compile prog args =
  let cli_args, file_args =
    let args = "-d" :: Config.javac_classes_out :: args in
    List.partition_tf args ~f:(fun arg ->
        (* Similarly to javac, argument files must not contain certain arguments. *)
        String.is_prefix ~prefix:"-J" arg || String.is_prefix ~prefix:"@" arg )
  in
  (* Pass non-special args via a file to avoid exceeding the command line size limit. *)
  let args_file =
    let file = IFilename.temp_file ~in_dir:(ResultsDir.get_path Temporary) "kotlinc_args" "" in
    let quoted_file_args =
      List.map file_args ~f:(fun arg ->
          if String.contains arg '\'' then arg else F.sprintf "'%s'" arg )
    in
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


let expand_arg_files args =
  List.concat_map args ~f:(fun arg ->
      match String.chop_prefix ~prefix:"@" arg with
      | None ->
          [arg]
      | Some arg_file ->
          In_channel.read_lines arg_file )


let strip_quotes = String.strip ~drop:(fun char -> Char.equal char '"')

(* The classpath kotlinc was given. Unlike javac, kotlinc is not run with a flag that reports the
   library classes it loaded, so this is the only way the Java frontend learns where to find
   them; without it every library class becomes a dummy entry with no supertypes. *)
let kotlin_classpath_from_args args =
  let rec find = function
    | ("-cp" | "-classpath") :: classpath :: _ ->
        Some (strip_quotes classpath)
    | _ :: rest ->
        find rest
    | [] ->
        None
  in
  find (expand_arg_files args)


(* The Kotlin distribution a kotlinc launcher belongs to. A distribution's launcher is
   [<home>/bin/kotlinc] and finds [<home>] from its own location with symbolic links resolved, so
   a [kotlinc] found on the PATH, or linked from another directory, leads to its distribution. *)
let distribution_home prog =
  let is_executable path =
    PolyVariantEqual.(ISys.is_file path = `Yes)
    && match Unix.access path ~perm:[X_OK] with () -> true | exception Unix.Unix_error _ -> false
  in
  let launcher =
    if String.mem prog '/' then Some prog
    else
      let open IOption.Let_syntax in
      let* path = Sys.getenv "PATH" in
      List.find_map (String.split path ~on:':') ~f:(fun dir ->
          let dir = if String.is_empty dir then Filename.current_dir_name else dir in
          Option.some_if (is_executable (dir ^/ prog)) (dir ^/ prog) )
  in
  Option.bind launcher ~f:(fun launcher ->
      match Utils.realpath ~warn_on_error:false launcher with
      | real ->
          Some (Filename.dirname (Filename.dirname real))
      | exception Unix.Unix_error _ ->
          None )


let implicit_classpath_from_args ~prog args =
  let args = expand_arg_files args in
  let given flag = List.mem args flag ~equal:String.equal in
  let libraries =
    (if given "-no-stdlib" then [] else ["kotlin-stdlib.jar"; "kotlin-script-runtime.jar"])
    @ if given "-no-stdlib" || given "-no-reflect" then [] else ["kotlin-reflect.jar"]
  in
  (* kotlinc keeps the last [-kotlin-home] it is given *)
  let rec explicit_home last = function
    | "-kotlin-home" :: home :: rest ->
        explicit_home (Some (strip_quotes home)) rest
    | arg :: rest ->
        let home = String.chop_prefix arg ~prefix:"-kotlin-home=" |> Option.map ~f:strip_quotes in
        explicit_home (Option.first_some home last) rest
    | [] ->
        last
  in
  let home () =
    match explicit_home None args with
    | Some home ->
        (* relative to the directory kotlinc runs in, which is not where the Java frontend
           resolves relative classpath entries *)
        Some (Utils.filename_to_absolute ~root:(Stdlib.Sys.getcwd ()) home)
    | None ->
        distribution_home prog
  in
  match if List.is_empty libraries then None else home () with
  | None ->
      []
  | Some home ->
      (* kotlinc only warns about a library its home lacks, and compiles without it *)
      List.filter_map libraries ~f:(fun library ->
          let path = home ^/ "lib" ^/ library in
          Option.some_if (ISys.file_exists path) path )


let capture ~prog ~args =
  compile prog args ;
  if not (InferCommand.equal Config.command Compile) then (
    let sources = kotlin_sources_from_args args in
    let implicit = implicit_classpath_from_args ~prog args in
    L.debug Capture Quiet "kotlinc's own libraries: %a@." (Pp.seq F.pp_print_string) implicit ;
    (* after the classpath kotlinc was given, so that a library the build names explicitly, such
       as its own kotlin-stdlib, is the one the Java frontend resolves *)
    let classpath =
      match Option.to_list (kotlin_classpath_from_args args) @ implicit with
      | [] ->
          None
      | paths ->
          Some (String.concat ~sep:(if Sys.win32 then ";" else ":") paths)
    in
    JMain.from_arguments ?classpath Config.javac_classes_out ~sources )
