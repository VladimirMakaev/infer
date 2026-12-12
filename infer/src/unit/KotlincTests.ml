(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2

let all_libraries = ["kotlin-stdlib.jar"; "kotlin-script-runtime.jar"; "kotlin-reflect.jar"]

let touch ?(perm = 0o644) path =
  Out_channel.write_all path ~data:"" ;
  Unix.chmod path ~perm


(* [root] laid out like a Kotlin distribution: the [bin/kotlinc] launcher, and [libraries] in
   [lib]. Returns [root] with its symbolic links resolved, as the launcher finds it. *)
let distribution ?(libraries = all_libraries) root =
  IUnix.mkdir_p (root ^/ "bin") ;
  IUnix.mkdir_p (root ^/ "lib") ;
  touch ~perm:0o755 (root ^/ "bin" ^/ "kotlinc") ;
  List.iter libraries ~f:(fun library -> touch (root ^/ "lib" ^/ library)) ;
  Utils.realpath root


let check ~msg ~prog args expected =
  let pp = String.concat ~sep:":" in
  assert_equal ~msg ~cmp:(List.equal String.equal) ~printer:pp expected
    (Kotlinc.implicit_classpath_from_args ~prog args)


let with_path path ~f =
  let saved = Sys.getenv "PATH" in
  IUnix.putenv ~key:"PATH" ~data:path ;
  Exn.protect ~f ~finally:(fun () ->
      IUnix.putenv ~key:"PATH" ~data:(Option.value saved ~default:"") )


let tests_wrapper _test_ctxt =
  let tmp = IFilename.temp_dir "kotlinc_tests" "" in
  let home = distribution (tmp ^/ "dist") in
  let launcher = home ^/ "bin" ^/ "kotlinc" in
  let libs names = List.map names ~f:(fun name -> home ^/ "lib" ^/ name) in
  check ~msg:"the distribution of the launcher" ~prog:launcher ["A.kt"] (libs all_libraries) ;
  check ~msg:"-no-reflect" ~prog:launcher ["-no-reflect"; "A.kt"]
    (libs ["kotlin-stdlib.jar"; "kotlin-script-runtime.jar"]) ;
  check ~msg:"-no-stdlib" ~prog:launcher ["-no-stdlib"; "A.kt"] [] ;
  let arg_file = tmp ^/ "args" in
  Out_channel.write_lines arg_file ["-no-stdlib"; "A.kt"] ;
  check ~msg:"-no-stdlib in an argument file" ~prog:launcher ["@" ^ arg_file] [] ;
  (* a wrapper script that runs kotlinc from elsewhere: nothing next to it *)
  IUnix.mkdir_p (tmp ^/ "wrapper" ^/ "bin") ;
  let wrapper = tmp ^/ "wrapper" ^/ "bin" ^/ "kotlinc" in
  touch ~perm:0o755 wrapper ;
  check ~msg:"a wrapper outside any distribution" ~prog:wrapper ["A.kt"] [] ;
  let other = tmp ^/ "other" in
  ignore (distribution ~libraries:["kotlin-stdlib.jar"] other) ;
  let other_stdlib = [other ^/ "lib" ^/ "kotlin-stdlib.jar"] in
  check ~msg:"-kotlin-home, and a library it lacks" ~prog:wrapper ["-kotlin-home"; other; "A.kt"]
    other_stdlib ;
  check ~msg:"-kotlin-home=" ~prog:wrapper ["-kotlin-home=" ^ other; "A.kt"] other_stdlib ;
  let cwd = Stdlib.Sys.getcwd () in
  Exn.protect
    ~finally:(fun () -> Stdlib.Sys.chdir cwd)
    ~f:(fun () ->
      Stdlib.Sys.chdir tmp ;
      check ~msg:"a relative -kotlin-home, from where kotlinc runs" ~prog:wrapper
        ["-kotlin-home"; "other"; "A.kt"]
        [Utils.realpath tmp ^/ "other" ^/ "lib" ^/ "kotlin-stdlib.jar"] ) ;
  check ~msg:"the last -kotlin-home" ~prog:launcher
    ["-kotlin-home"; tmp ^/ "wrapper"; "-kotlin-home"; other; "A.kt"]
    other_stdlib ;
  check ~msg:"-no-stdlib with -kotlin-home" ~prog:launcher
    ["-kotlin-home"; other; "-no-stdlib"; "A.kt"]
    [] ;
  IUnix.mkdir_p (tmp ^/ "links") ;
  IUnix.symlink ~target:launcher ~link_name:(tmp ^/ "links" ^/ "kotlinc") () ;
  check ~msg:"a symbolic link to the launcher"
    ~prog:(tmp ^/ "links" ^/ "kotlinc")
    ["A.kt"] (libs all_libraries) ;
  (* the shell skips a file it cannot execute *)
  IUnix.mkdir_p (tmp ^/ "noexec") ;
  touch (tmp ^/ "noexec" ^/ "kotlinc") ;
  with_path
    (String.concat ~sep:":" [tmp ^/ "noexec"; tmp ^/ "links"])
    ~f:(fun () ->
      check ~msg:"a launcher found on the PATH" ~prog:"kotlinc" ["A.kt"] (libs all_libraries) ) ;
  Utils.rmtree tmp


let tests = "kotlinc_integration_suite" >:: tests_wrapper
