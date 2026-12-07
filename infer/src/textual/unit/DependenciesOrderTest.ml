(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A summary records the procedures whose summaries its analysis loaded, the procedures whose
   attributes it loaded, and the source files of the types it looked up. They are sets, collected
   in hash sets. Frozen into the summary, they must not depend on the order in which the analysis
   met them, nor on the hashes of their names: a source file's hash covers the absolute path of the
   install its headers come from, so two installs of the same analysis would store different bytes.
   This is what the Textual round trip, whose analysis can meet the same types in another order, is
   compared on. *)

open! IStd
module F = Format

let analysed = Procname.from_string_c_fun "analysed"

type dep = Src of string | Other of string | Load of string

let freeze deps =
  let partial = Dependencies.reset analysed in
  DLS.set Dependencies.currently_under_analysis (Some analysed) ;
  List.iter deps ~f:(function
    | Src file ->
        Dependencies.record_srcfile_dep (SourceFile.create ~check_abs_path:false file)
    | Other name ->
        Dependencies.record_pname_dep Other (Procname.from_string_c_fun name)
    | Load name ->
        Dependencies.record_pname_dep SummaryLoad (Procname.from_string_c_fun name) ) ;
  let complete = Dependencies.freeze analysed partial in
  DLS.set Dependencies.currently_under_analysis None ;
  Dependencies.clear () ;
  complete


let pp_complete fmt (complete : Dependencies.complete) = Dependencies.pp fmt (Complete complete)

let%expect_test "the same dependencies met in another order are frozen the same" =
  (* enough files and procedures for a 16-bucket table to put several in one bucket *)
  let deps =
    List.init 60 ~f:(fun i ->
        match i % 3 with
        | 0 ->
            Src (F.asprintf "/install/tree-%d/include/h%d.h" (i * 7919) i)
        | 1 ->
            Other (F.asprintf "f%d" i)
        | _ ->
            Load (F.asprintf "callee%d" i) )
  in
  let forward = freeze deps and backward = freeze (List.rev deps) in
  F.printf "same: %b@\n"
    ( List.equal SourceFile.equal forward.used_tenv_sources backward.used_tenv_sources
    && List.equal Procname.equal forward.other_proc_names backward.other_proc_names
    && List.equal Procname.equal forward.summary_loads backward.summary_loads ) ;
  let small =
    [ Src "unique_ptr.h"
    ; Load "load_b"
    ; Src "/abs/shared_ptr.h"
    ; Src "b.cpp"
    ; Other "g"
    ; Load "load_a"
    ; Other "f" ]
  in
  F.printf "%a@\n%a@\n" pp_complete (freeze small) pp_complete (freeze (List.rev small)) ;
  [%expect
    {|
    same: true
    summary_loads= load_a, load_b
    recursion_edges= { }
    other_proc_names= f, g
    type environments from sources= /abs/shared_ptr.h, b.cpp, unique_ptr.h

    summary_loads= load_a, load_b
    recursion_edges= { }
    other_proc_names= f, g
    type environments from sources= /abs/shared_ptr.h, b.cpp, unique_ptr.h
    |}]
