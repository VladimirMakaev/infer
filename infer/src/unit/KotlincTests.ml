(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2

let pp = String.concat ~sep:"|"

let check_split ~msg text expected =
  assert_equal ~msg ~cmp:(List.equal String.equal) ~printer:pp expected
    (Kotlinc.split_arg_file text)


let check ~msg ?(explicit = []) args implicit =
  let explicit', implicit' = Kotlinc.classpaths_from_args args in
  assert_equal ~msg:(msg ^ ": -cp") ~cmp:(List.equal String.equal) ~printer:pp explicit explicit' ;
  assert_equal
    ~msg:(msg ^ ": kotlinc's own libraries")
    ~cmp:(List.equal String.equal) ~printer:pp implicit implicit'


(* an empty zip archive: its end of central directory record alone *)
let write_jar path = Out_channel.write_all path ~data:("PK\005\006" ^ String.make 18 '\000')

let all_libraries = ["kotlin-stdlib.jar"; "kotlin-script-runtime.jar"; "kotlin-reflect.jar"]

let in_lib home names = List.map names ~f:(fun name -> home ^/ "lib" ^/ name)

(* [home]/lib holding [libraries] *)
let make_kotlin_home ?(libraries = all_libraries) home =
  IUnix.mkdir_p (home ^/ "lib") ;
  List.iter libraries ~f:(fun library -> write_jar (home ^/ "lib" ^/ library))


(* the same, returning the paths of libraries there with [home] spelled as given *)
let kotlin_home ?libraries home =
  make_kotlin_home ?libraries home ;
  in_lib home


let in_dir dir ~f =
  let cwd = Stdlib.Sys.getcwd () in
  Exn.protect
    ~finally:(fun () -> Stdlib.Sys.chdir cwd)
    ~f:(fun () ->
      Stdlib.Sys.chdir dir ;
      f () )


let split_tests _ =
  check_split ~msg:"one per line" "-cp\na.jar\n" ["-cp"; "a.jar"] ;
  check_split ~msg:"several per line, quoted" "'-no-reflect' \"-kotlin-home\" '/a b'"
    ["-no-reflect"; "-kotlin-home"; "/a b"] ;
  check_split ~msg:"a backslash escapes inside quotes only" "\"a\\ b\" c\\ d" ["a b"; "c\\"; "d"] ;
  check_split ~msg:"an empty quoted argument" "a '' b" ["a"; ""; "b"] ;
  check_split ~msg:"a quoted part inside an argument" "-kotlin-home='/a b'/c" ["-kotlin-home=/a b/c"] ;
  check_split ~msg:"no nested argument file" "@other" ["@other"]


let classpath_tests _ =
  let tmp = IFilename.temp_dir "kotlinc_tests" "" in
  let home = tmp ^/ "home" in
  let libs = kotlin_home home in
  check ~msg:"-kotlin-home" ["-kotlin-home"; home; "A.kt"] (libs all_libraries) ;
  check ~msg:"-kotlin-home=" ["-kotlin-home=" ^ home; "A.kt"] (libs all_libraries) ;
  check ~msg:"-no-reflect"
    ["-kotlin-home"; home; "-no-reflect"; "A.kt"]
    (libs ["kotlin-stdlib.jar"; "kotlin-script-runtime.jar"]) ;
  check ~msg:"-no-stdlib" ["-kotlin-home"; home; "-no-stdlib"; "A.kt"] [] ;
  check ~msg:"no -kotlin-home: the compiler's own home is not known" ["A.kt"] [] ;
  (* a home with one usable library, one missing and one that is not a jar *)
  let partial = tmp ^/ "partial" in
  let partial_libs = kotlin_home ~libraries:["kotlin-stdlib.jar"] partial in
  Out_channel.write_all (partial ^/ "lib" ^/ "kotlin-reflect.jar") ~data:"not a jar" ;
  check ~msg:"missing and broken libraries" ["-kotlin-home"; partial; "A.kt"]
    (partial_libs ["kotlin-stdlib.jar"]) ;
  (* a truncated archive: the signature of a zip entry, but no central directory to open *)
  let truncated = tmp ^/ "truncated" in
  let truncated_libs =
    kotlin_home ~libraries:["kotlin-stdlib.jar"; "kotlin-script-runtime.jar"] truncated
  in
  Out_channel.write_all
    (truncated ^/ "lib" ^/ "kotlin-reflect.jar")
    ~data:("PK\003\004" ^ String.make 30 '\000') ;
  check ~msg:"a truncated library"
    ["-kotlin-home"; truncated; "A.kt"]
    (truncated_libs ["kotlin-stdlib.jar"; "kotlin-script-runtime.jar"]) ;
  (* libraries that are links to files without a .jar name keep their own names *)
  let store = tmp ^/ "store" in
  IUnix.mkdir_p store ;
  write_jar (store ^/ "artifact-1") ;
  let linked = tmp ^/ "linked" in
  let linked_libs = kotlin_home ~libraries:[] linked in
  List.iter all_libraries ~f:(fun library ->
      IUnix.symlink ~target:(store ^/ "artifact-1") ~link_name:(linked ^/ "lib" ^/ library) () ) ;
  check ~msg:"libraries linked to files without a .jar name" ["-kotlin-home"; linked; "A.kt"]
    (linked_libs all_libraries) ;
  check ~msg:"a home with no libraries" ["-kotlin-home"; tmp; "A.kt"] [] ;
  check ~msg:"the last -kotlin-home"
    ["-kotlin-home"; home; "-kotlin-home=" ^ partial; "A.kt"]
    (partial_libs ["kotlin-stdlib.jar"]) ;
  (* argument files: quoting, several arguments per line, and the order kotlinc reads them in *)
  let arg_file name text =
    Out_channel.write_all (tmp ^/ name) ~data:text ;
    "@" ^ tmp ^/ name
  in
  let quoted = arg_file "quoted" (Printf.sprintf "'-kotlin-home' \"%s\"\nA.kt" home) in
  check ~msg:"-kotlin-home in an argument file" [quoted] (libs all_libraries) ;
  let no_stdlib = arg_file "no_stdlib" "'-no-stdlib' A.kt" in
  check ~msg:"a quoted -no-stdlib in an argument file" ["-kotlin-home"; home; no_stdlib] [] ;
  let other_home = arg_file "other_home" (Printf.sprintf "-kotlin-home %s" partial) in
  check ~msg:"an argument file is read before the other arguments"
    ["-kotlin-home"; home; other_home; "A.kt"]
    (libs all_libraries) ;
  (* explicit classpath *)
  let cp = tmp ^/ "cp" in
  IUnix.mkdir_p cp ;
  check ~msg:"-classpath=" ~explicit:[cp] ["-classpath=" ^ cp; "A.kt"] [] ;
  check ~msg:"the last -cp" ~explicit:[cp] ["-cp"; tmp ^/ "missing"; "-cp"; cp; "A.kt"] [] ;
  check ~msg:"an entry that does not exist"
    ~explicit:[tmp ^/ "missing"]
    ["-cp"; tmp ^/ "missing"; "A.kt"]
    [] ;
  IUnix.symlink ~target:(home ^/ "lib" ^/ "kotlin-stdlib.jar") ~link_name:(tmp ^/ "stdlib.jar") () ;
  check ~msg:"a library already on the -cp, under another name"
    ~explicit:[cp; tmp ^/ "stdlib.jar"]
    ["-kotlin-home"; home; "-cp"; String.concat ~sep:":" [cp; tmp ^/ "stdlib.jar"]; "A.kt"]
    (libs ["kotlin-script-runtime.jar"; "kotlin-reflect.jar"]) ;
  (* an entry that is a link to a file without a .jar name keeps its own name *)
  IUnix.symlink ~target:(store ^/ "artifact-1") ~link_name:(tmp ^/ "alias.jar") () ;
  check ~msg:"an entry linked to a file without a .jar name"
    ~explicit:[tmp ^/ "alias.jar"]
    ["-no-stdlib"; "-cp"; tmp ^/ "alias.jar"; "A.kt"]
    [] ;
  (* the frontend's class path is one string of paths separated by ':', so a path that contains
     one is kept out of it, and a link without one keeps its own spelling *)
  make_kotlin_home (tmp ^/ "home:colon") ;
  IUnix.symlink ~target:(tmp ^/ "home:colon") ~link_name:(tmp ^/ "home-alias") () ;
  check ~msg:"a -cp entry linked into a directory whose name has a ':'"
    ~explicit:[tmp ^/ "home-alias" ^/ "lib" ^/ "kotlin-stdlib.jar"]
    ["-no-stdlib"; "-cp"; tmp ^/ "home-alias" ^/ "lib" ^/ "kotlin-stdlib.jar"; "A.kt"]
    [] ;
  check ~msg:"a -kotlin-home whose name has a ':'" ["-kotlin-home"; tmp ^/ "home:colon"; "A.kt"] [] ;
  check ~msg:"a -kotlin-home linked to a directory whose name has a ':'"
    ["-kotlin-home"; tmp ^/ "home-alias"; "A.kt"]
    (in_lib (tmp ^/ "home-alias") all_libraries) ;
  (* option values are read in their place: an option's value is never an option itself *)
  check ~msg:"-cp as the value of -module-name" ~explicit:[cp]
    ["-no-stdlib"; "-cp"; cp; "-module-name"; "-cp"; tmp ^/ "missing"; "A.kt"]
    [] ;
  check ~msg:"-no-stdlib as the value of -module-name"
    ["-kotlin-home"; home; "-module-name"; "-no-stdlib"; "A.kt"]
    (libs all_libraries) ;
  check ~msg:"-no-stdlib=false"
    ["-kotlin-home"; home; "-no-stdlib=false"; "A.kt"]
    (libs all_libraries) ;
  check ~msg:"-no-stdlib=true" ["-kotlin-home"; home; "-no-stdlib=true"; "A.kt"] [] ;
  check ~msg:"an advanced flag before -cp" ~explicit:[cp]
    ["-Xallow-kotlin-package"; "-cp"; cp; "-Xjvm-default=all"; "A.kt"]
    [] ;
  check ~msg:"no options after --" ["-kotlin-home"; home; "--"; "-no-stdlib"] (libs all_libraries) ;
  (* relative paths: from the directory kotlinc runs in, as the file system resolves them *)
  IUnix.mkdir_p (tmp ^/ "real" ^/ "sub") ;
  make_kotlin_home (tmp ^/ "real" ^/ "home") ;
  let real_home = Utils.realpath (tmp ^/ "real" ^/ "home") in
  IUnix.symlink ~target:(tmp ^/ "real" ^/ "sub") ~link_name:(tmp ^/ "link") () ;
  in_dir tmp ~f:(fun () ->
      let cwd = Stdlib.Sys.getcwd () in
      check ~msg:"relative paths"
        ~explicit:[cwd ^/ "cp"]
        ["-kotlin-home"; "link/../home"; "-cp"; "cp"; "A.kt"]
        (in_lib real_home all_libraries) ;
      check ~msg:"a relative -cp entry linked into a directory whose name has a ':'"
        ~explicit:[cwd ^/ "home-alias" ^/ "lib" ^/ "kotlin-stdlib.jar"]
        ["-no-stdlib"; "-cp"; "home-alias/lib/kotlin-stdlib.jar"; "A.kt"]
        [] ) ;
  Utils.rmtree tmp


let tests =
  "kotlinc_integration_suite"
  >::: ["split_arg_file" >:: split_tests; "classpaths_from_args" >:: classpath_tests]
