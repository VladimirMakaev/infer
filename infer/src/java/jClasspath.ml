(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open Javalib_pack
module F = Format
module L = Logging

let split_classpath = String.split ~on:JFile.sep

let classpath_of_paths paths =
  let of_path path =
    let full_path = Utils.filename_to_absolute ~root:Config.project_root path in
    if ISys.file_exists full_path then Some full_path
    else (
      L.debug Capture Medium "Path %s not found" full_path ;
      None )
  in
  let string_sep = Char.to_string JFile.sep in
  List.filter_map paths ~f:of_path |> String.concat ~sep:string_sep


type file_entry = Singleton of SourceFile.t | Duplicate of (string list * SourceFile.t) list

type origin = Platform | Library [@@deriving equal]

type t =
  { classpath_channels: (origin * Javalib.class_path) list
  ; sources: file_entry IString.Map.t
  ; classes: JBasics.ClassSet.t }

(* [f] on the archive at [path], or [None] if it is not one that can be read *)
let with_zip path ~f =
  match Zip.open_in path with
  | zip -> (
    match Exn.protect ~f:(fun () -> f zip) ~finally:(fun () -> Zip.close_in zip) with
    | result ->
        Some result
    | exception (Zip.Error _ | Sys_error _) ->
        None )
  | exception (Zip.Error _ | Sys_error _) ->
      None


let has_zip_entry zip name =
  match Zip.find_entry zip name with _ -> true | exception Stdlib.Not_found -> false


(* The Java release a class file was compiled for, from the major version in its header. *)
let release_of_class_header header =
  if String.length header < 8 then None
  else Some ((Char.to_int header.[6] * 256) + Char.to_int header.[7] - 44)


let class_file_release path =
  try
    In_channel.with_file ~binary:true path ~f:(fun ic ->
        let header = Bytes.create 8 in
        In_channel.really_input_exn ic ~buf:header ~pos:0 ~len:8 ;
        release_of_class_header (Bytes.to_string header) )
  with Sys_error _ | End_of_file -> None


let jar_release jar =
  with_zip jar ~f:(fun zip ->
      List.find_map (Zip.entries zip) ~f:(fun (entry : Zip.entry) ->
          if Filename.check_suffix entry.filename ".class" then
            release_of_class_header (Zip.read_entry zip entry)
          else None ) )
  |> Option.join


let max_release release1 release2 = Option.merge release1 release2 ~f:Int.max

(* The classes a multi-release jar has for [release]: for each class, the entry under
   META-INF/versions/<n> with the highest n from 9 up to [release], unpacked into a directory that
   is searched before the jar, as the runtime of that release would pick them over the jar's base
   entries. *)
let versioned_classes ~release jar =
  let versions_prefix = "META-INF/versions/" in
  let is_multi_release zip =
    match Zip.find_entry zip "META-INF/MANIFEST.MF" with
    | exception Stdlib.Not_found ->
        false
    | manifest ->
        String.split_lines (Zip.read_entry zip manifest)
        |> List.exists ~f:(fun line ->
            match String.lsplit2 line ~on:':' with
            | Some (name, value) ->
                String.Caseless.equal (String.strip name) "Multi-Release"
                && String.Caseless.equal (String.strip value) "true"
            | None ->
                false )
  in
  let versioned zip =
    List.fold (Zip.entries zip) ~init:IString.Map.empty ~f:(fun classes (entry : Zip.entry) ->
        let open IOption.Let_syntax in
        (let* path = String.chop_prefix entry.filename ~prefix:versions_prefix in
         let* version, name = String.lsplit2 path ~on:'/' in
         let* version = Int.of_string_opt version in
         let+ () =
           Option.some_if
             (Filename.check_suffix name ".class" && version >= 9 && version <= release)
             ()
         in
         match IString.Map.find_opt name classes with
         | Some (version', _) when version' >= version ->
             classes
         | _ ->
             IString.Map.add name (version, entry) classes )
        |> Option.value ~default:classes )
  in
  with_zip jar ~f:(fun zip ->
      if not (is_multi_release zip) then None
      else
        let classes = versioned zip in
        if IString.Map.is_empty classes then None
        else
          let dir = IFilename.temp_dir "java_versioned_classes" "" in
          Epilogues.register
            ~f:(fun () -> Utils.rmtree dir)
            ~description:("Remove the temp dir for versioned classes: " ^ dir) ;
          IString.Map.iter
            (fun name (_, entry) ->
              let file = dir ^/ name in
              IUnix.mkdir_p (Filename.dirname file) ;
              Zip.copy_entry_to_file zip entry file )
            classes ;
          Some dir )
  |> Option.join


(* The classpath as runs of consecutive entries of the same origin, in classpath order: a class is
   looked up in the same order as in one channel, and comes from the run it is found in. [release]
   is the one the program was compiled for, which selects the classes of multi-release jars. *)
let channels_of_paths ?release paths =
  let paths =
    match release with
    | Some release when release >= 9 ->
        List.concat_map paths ~f:(fun (origin, path) ->
            let full_path = Utils.filename_to_absolute ~root:Config.project_root path in
            match ISys.is_file full_path with
            | `Yes ->
                Option.to_list (versioned_classes ~release full_path)
                |> List.map ~f:(fun dir -> (origin, dir))
                |> Fn.flip List.append [(origin, path)]
            | `No | `Unknown ->
                [(origin, path)] )
    | _ ->
        paths
  in
  let rec group = function
    | [] ->
        []
    | (origin, path) :: paths -> (
      match group paths with
      | (origin', run) :: runs when equal_origin origin origin' ->
          (origin, path :: run) :: runs
      | runs ->
          (origin, [path]) :: runs )
  in
  List.filter_map (group paths) ~f:(fun (origin, run) ->
      match classpath_of_paths run with
      | "" ->
          None
      | classpath ->
          Some (origin, Javalib.class_path classpath) )


(* The entries a Java 8 runtime brings: the boot class path it builds from its own lib directory,
   i.e. the one with an rt.jar that defines java.lang.Object, its classes directory, and the
   extensions in lib/ext. Other jars, even next to its rt.jar, are not the runtime's. Later
   runtimes bring a module image instead, which [read_modules] marks. *)
let mark_runtime_entries paths =
  let boot_jars =
    ["resources.jar"; "rt.jar"; "sunrsasign.jar"; "jsse.jar"; "jce.jar"; "charsets.jar"; "jfr.jar"]
  in
  let runtime_libs =
    List.filter_map paths ~f:(fun (_, path) ->
        let defines_object () =
          with_zip (Utils.filename_to_absolute ~root:Config.project_root path) ~f:(fun zip ->
              has_zip_entry zip "java/lang/Object.class" )
          |> Option.value ~default:false
        in
        Option.some_if
          (String.equal (Filename.basename path) "rt.jar" && defines_object ())
          (Filename.dirname path) )
  in
  let is_runtime_entry path =
    let dir = Filename.dirname path in
    List.exists runtime_libs ~f:(fun lib ->
        (String.equal dir lib && List.mem boot_jars (Filename.basename path) ~equal:String.equal)
        || String.equal dir (lib ^/ "ext")
        || String.equal path (Filename.dirname lib ^/ "classes") )
  in
  List.map paths ~f:(fun (origin, path) ->
      ((if is_runtime_entry path then Platform else origin), path) )


(* Open the source file and search for the package declaration.
   Only the case where the package is declared in a single line is supported *)
let read_package_declaration source_file =
  let path = SourceFile.to_abs_path source_file in
  let process_line line =
    String.strip line |> String.lsplit2 ~on:';' |> Option.map ~f:fst
    |> Option.bind ~f:(String.chop_prefix ~prefix:"package")
    |> Option.map ~f:String.strip
    |> Option.map ~f:(String.split ~on:'.')
  in
  let rec loop file_in =
    match In_channel.input_line file_in with
    | None ->
        None
    | Some line -> (
      match process_line line with Some package -> Some package | None -> loop file_in )
  in
  Utils.with_file_in path ~f:loop |> Option.value ~default:[]


let add_source_file =
  let cwd = lazy (Stdlib.Sys.getcwd ()) in
  let convert_to_absolute p =
    if Filename.is_relative p then Filename.concat (Lazy.force cwd) p else p
  in
  fun path map ->
    let basename = Filename.basename path in
    let entry =
      let current_source_file = SourceFile.from_abs_path (convert_to_absolute path) in
      match IString.Map.find_opt basename map with
      | None ->
          (* Most common case: there is no conflict with the base name of the source file *)
          Singleton current_source_file
      | Some (Singleton previous_source_file) ->
          (* Another source file with the same base name has been found.
             Reading the package from the source file to resolve the ambiguity
             only happens in this case *)
          let previous_package = read_package_declaration previous_source_file
          and current_package = read_package_declaration current_source_file in
          let source_list =
            [(current_package, current_source_file); (previous_package, previous_source_file)]
          in
          Duplicate source_list
      | Some (Duplicate previous_source_files) ->
          (* Two or more source file with the same base name have been found *)
          let current_package = read_package_declaration current_source_file in
          Duplicate ((current_package, current_source_file) :: previous_source_files)
    in
    IString.Map.add basename entry map


let add_root_path path roots = IString.Set.add path roots

let read_modules_1 path =
  let temp_dir = IFilename.temp_dir "java_modules_lib" "" in
  Epilogues.register
    ~f:(fun () -> Utils.rmtree temp_dir)
    ~description:("Remove the temp dir for java modules: " ^ temp_dir) ;
  let jimage_cmd = ["jimage"; "extract"; F.sprintf "--dir=%s" temp_dir; path] in
  L.debug Capture Medium "reading Java modules with: %a@\n" Pp.cli_args jimage_cmd ;
  let jimage_succeeded =
    match
      UnixLabels.create_process ~prog:"jimage" ~args:(Array.of_list jimage_cmd) ~stdin:Unix.stdin
        ~stdout:Unix.stdout ~stderr:Unix.stderr
    with
    | pid ->
        Result.is_ok (IUnix.waitpid (IUnix.Pid.of_int pid))
    | exception Unix.Unix_error _ ->
        false
  in
  let root_paths = ref [] in
  if jimage_succeeded then
    Utils.iter_dir temp_dir ~f:(fun path -> root_paths := path :: !root_paths)
  else L.debug Capture Medium "Failed to run jimage for reading java modules.@\n" ;
  !root_paths


(* a module image is the platform's: what it unpacks to is too *)
let read_modules paths =
  let suffix = Filename.dir_sep ^ "modules" in
  List.concat_map paths ~f:(fun (origin, path) ->
      if String.is_suffix path ~suffix then
        List.map (read_modules_1 path) ~f:(fun root -> (Platform, root))
      else [(origin, path)] )


(* The module image of the JDK that provides [jimage], which [read_modules] needs anyway. *)
let jdk_modules () =
  let open IOption.Let_syntax in
  let* path = Sys.getenv "PATH" in
  List.find_map (String.split path ~on:':') ~f:(fun dir ->
      if String.is_empty dir then None
      else
        let modules = dir ^/ Filename.parent_dir_name ^/ "lib" ^/ "modules" in
        (* [modules] has to be the image itself. A directory of that name -- the one Linux keeps
           its kernel modules in sits next to the [jimage] a distribution installs -- would
           otherwise end the search here, and the JDK further along the path never be tried. *)
        match (ISys.file_exists (dir ^/ "jimage"), ISys.is_file modules) with
        | true, `Yes ->
            Some modules
        | _ ->
            None )


(* Whether a classpath can resolve the platform classes that models match on. *)
let has_platform_classes classpath =
  let channel = Javalib.class_path classpath in
  let found =
    match
      Utils.suppress_stderr2 Javalib.get_class channel (JBasics.make_cn "java.io.Closeable")
    with
    | _ ->
        true
    | exception _ ->
        false
  in
  Javalib.close_class_path channel ;
  found


let load_from_verbose_output =
  let class_filename_re =
    Printf.sprintf
      (* the unreadable regexp below captures 3 possible forms:
         1. [wrote DirectoryFileObject[/path/to/classes_out:path/to/File.java]], leaves `path/to/File.java` in match group 2
         2. [wrote RegularFileObject[path/to/File.java]], leaves `path/to/File.java` in match group 5
         3. [wrote SimpleFileObject[path/to/File.java]], also leaves `path/to/File.java` in match group 5
         4. [wrote path/to/File.java] leaves `path/to/File.java` in match group 6 (from java 11)*)
      "\\[wrote \
       \\(DirectoryFileObject\\[%s:\\(.*\\)\\|\\(\\(Regular\\|Simple\\)FileObject\\[\\(.*\\)\\)\\]\\|\\(.*\\)\\)\\]"
      (* the classes directory is a filesystem path (defaults to the project root), so it must be
         quoted before being embedded in a regex, otherwise paths containing regex metacharacters
         such as '+' (e.g. a project named [c++]) make [Str.regexp] raise [Parse_error] *)
      (Str.quote Config.javac_classes_out)
    |> Str.regexp
  in
  let source_filename_re =
    Str.regexp "\\[parsing started \\(Regular\\|Simple\\)FileObject\\[\\(.*\\)\\]\\]"
  in
  let classpath_re = Str.regexp "\\[search path for class files: \\(.*\\)\\]" in
  (* [release]: the highest one that the classes javac wrote were compiled for *)
  let rec loop paths roots sources classes release file_in =
    match In_channel.input_line file_in with
    | None ->
        (paths, roots, sources, classes, release)
    | Some line when Str.string_match class_filename_re line 0 -> (
        let path =
          try Str.matched_group 5 line
          with Stdlib.Not_found -> (
            try Config.javac_classes_out ^/ Str.matched_group 2 line
            with Stdlib.Not_found ->
              (* either matched group 5, 6, or 2 is found, see doc for [class_filename_re] above *)
              Str.matched_group 6 line )
        in
        match Javalib.extract_class_name_from_file path with
        | exception (JBasics.Class_structure_error _ | Invalid_argument _) ->
            loop paths roots sources classes release file_in
        | cn, root_info ->
            let root_dir =
              if String.equal root_info "" then Filename.current_dir_name else root_info
            in
            loop paths (add_root_path root_dir roots) sources (JBasics.ClassSet.add cn classes)
              (max_release release (class_file_release path))
              file_in )
    | Some line when Str.string_match source_filename_re line 0 ->
        let path = Str.matched_group 2 line in
        loop paths roots (add_source_file path sources) classes release file_in
    | Some line when Str.string_match classpath_re line 0 ->
        let classpath = Str.matched_group 1 line in
        let parsed_paths = String.split ~on:',' classpath in
        loop parsed_paths roots sources classes release file_in
    | _ ->
        (* skip this line *)
        loop paths roots sources classes release file_in
  in
  fun ~boot_classpath javac_verbose_out ->
    let paths, roots, sources, classes, release =
      Utils.with_file_in javac_verbose_out
        ~f:(loop [] IString.Set.empty IString.Map.empty JBasics.ClassSet.empty None)
    in
    (* javac lists the boot class path it was given among all the entries it searches *)
    let absolute = Utils.filename_to_absolute ~root:(Stdlib.Sys.getcwd ()) in
    let boot =
      List.concat_map boot_classpath ~f:split_classpath
      |> List.map ~f:absolute |> IString.Set.of_list
    in
    let origin path = if IString.Set.mem (absolute path) boot then Platform else Library in
    let paths = mark_runtime_entries (List.map paths ~f:(fun path -> (origin path, path))) in
    let paths = if Config.java_read_modules then read_modules paths else paths in
    let roots = List.map (IString.Set.elements roots) ~f:(fun root -> (Library, root)) in
    {classpath_channels= channels_of_paths ?release (roots @ paths); sources; classes}


let collect_classnames init jar_filename =
  let f acc _ zip_entry =
    match Filename.split_extension zip_entry.Zip.filename with
    | class_filename, Some "class" ->
        let classname =
          JBasics.make_cn (String.map ~f:(function '/' -> '.' | c -> c) class_filename)
        in
        JBasics.ClassSet.add classname acc
    | _ ->
        acc
  in
  Utils.zip_fold ~init ~f ~zip_filename:jar_filename


(* the roots and classes under [path], and the highest release those were compiled for *)
let search_classes path =
  let add_class roots classes class_filename =
    let cn, root_dir = Javalib.extract_class_name_from_file class_filename in
    (add_root_path root_dir roots, JBasics.ClassSet.add cn classes)
  in
  Utils.directory_fold
    (fun accu p ->
      let paths, classes, release = accu in
      match Filename.split_extension p with
      | _, Some "class" ->
          let paths, classes = add_class paths classes p in
          (paths, classes, max_release release (class_file_release p))
      | _, Some ("jar" | "war") ->
          (add_root_path p paths, collect_classnames classes p, max_release release (jar_release p))
      | _ ->
          accu )
    (IString.Set.empty, JBasics.ClassSet.empty, None)
    path


let is_valid_source_file path =
  ( Filename.check_suffix path ".java"
  || (Config.kotlin_capture && Filename.check_suffix path Config.kotlin_source_extension) )
  && PolyVariantEqual.(ISys.is_file path <> `No)


let search_sources sources =
  let initial_map =
    List.fold sources ~init:IString.Map.empty ~f:(fun map path ->
        if is_valid_source_file path then add_source_file path map
        else (
          L.external_warning "'%s' does not appear to be a valid source file, skipping@\n" path ;
          map ) )
  in
  match Config.sourcepath with
  | None ->
      initial_map
  | Some sourcepath ->
      Utils.directory_fold
        (fun map path -> if is_valid_source_file path then add_source_file path map else map)
        initial_map sourcepath


let load_from_arguments ?classpath:compiler_classpath classes_out_path sources =
  let roots, classes, release = search_classes classes_out_path in
  let split origin cp_option =
    Option.value_map ~default:[] cp_option ~f:(fun cp ->
        List.map (split_classpath cp) ~f:(fun path -> (origin, path)) )
  in
  let paths =
    (* order follows https://docs.oracle.com/javase/7/docs/technotes/tools/windows/classpath.html.
       [compiler_classpath] is what the compiler itself was given: without it a capture that does
       not go through javac's verbose output, such as a Kotlin one, cannot resolve any library
       class, and records it in the type environment as a supertype-less dummy instead. *)
    split Platform Config.bootclasspath
    @ split Library Config.classpath @ split Library compiler_classpath
    @ List.map (IString.Set.elements roots) ~f:(fun root -> (Library, root))
    |> mark_runtime_entries
  in
  (* a module image is not an archive javalib can read, so a caller that points at one on the
     classpath was silently getting nothing from it. Unpack it, as the capture that runs the
     compiler does with the image the compiler's search path names. *)
  let paths = if Config.java_read_modules then read_modules paths else paths in
  let classpath = classpath_of_paths (List.map paths ~f:snd) in
  (* [load_from_verbose_output] learns where the platform classes live from the compiler's own
     search path, which names the JDK's module image. A capture built from arguments has no such
     output, and a build system usually passes only the libraries its target compiles against. The
     platform classes are then placeholders with no supertypes, which silently switches off every
     model that matches on a supertype, [close()] releasing a resource among them. Fall back to
     the JDK's own module image, after everything the caller gave us so an explicit platform jar
     still wins. *)
  let paths =
    if Config.java_read_modules && not (has_platform_classes classpath) then
      Option.value_map (jdk_modules ()) ~default:paths ~f:(fun modules ->
          paths @ read_modules [(Platform, modules)] )
    else paths
  in
  {classpath_channels= channels_of_paths ?release paths; sources= search_sources sources; classes}


type source =
  | FromVerboseOut of {verbose_out_file: string; boot_classpath: string list}
  | FromArguments of {path: string; sources: string list; classpath: string option}

let with_classpath ~f source =
  let classpath =
    match source with
    | FromVerboseOut {verbose_out_file; boot_classpath} ->
        load_from_verbose_output ~boot_classpath verbose_out_file
    | FromArguments {path; sources; classpath} ->
        load_from_arguments ?classpath path sources
  in
  if IString.Map.is_empty classpath.sources then
    L.user_warning "No Java source code loaded. Analyzing JAR/WAR files directly" ;
  if IString.Map.is_empty classpath.sources && JBasics.ClassSet.is_empty classpath.classes then
    L.(die InternalError) "Failed to load any Java source or class files" ;
  L.(debug Capture Quiet)
    "Translating %d source files (%d classes)@."
    (IString.Map.cardinal classpath.sources)
    (JBasics.ClassSet.cardinal classpath.classes) ;
  f classpath ;
  List.iter classpath.classpath_channels ~f:(fun (_, channel) -> Javalib.close_class_path channel)
