(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

(* Reports with one message at one place are one entry of the error log. What the entry says about
   the values of those reports decides whether the report writer can drop it: it shows the value of
   the report whose trace it keeps, and it is protected when another report merged into it names no
   value or was made at another node. *)
let%test_module "merged entries" =
  ( module struct
    let pdesc =
      Procdesc.from_proc_attributes
        (ProcAttributes.default (SourceFile.invalid __FILE__) (Procname.from_string_c_fun "f"))


    let node1 = Procdesc.create_node pdesc Location.dummy (Skip_node "first") []

    let node2 = Procdesc.create_node pdesc Location.dummy (Skip_node "second") []

    let entry reports =
      let err_log = Errlog.empty () in
      List.iter reports ~f:(fun (node, origin) ->
          Errlog.log_issue err_log ~loc:Location.dummy
            ~node:(BackendNode {node})
            ~session:0 ~ltr:[] ~access:None ~extras:None ?origin Pulse
            { IssueToReport.issue_type= IssueType.uninitialized_value_pulse
            ; description= Localise.verbatim_desc "`c.x` is read without initialization."
            ; ocaml_pos= None }
          |> ignore ) ;
      Errlog.iter
        (fun _ {Errlog.origin= {shown; values; protected}; _} ->
          let pp_value fmt value = F.pp_print_string fmt (String.concat ~sep:"|" value) in
          F.printf "shown=%s values=[%s] protected=%b@\n"
            (Option.value_map shown ~default:"none" ~f:(F.asprintf "%a" pp_value))
            (String.concat ~sep:"; " (List.map values ~f:(F.asprintf "%a" pp_value)))
            protected )
        err_log


    let%expect_test "a report naming no value protects one naming a value" =
      entry [(node1, Some ["k"]); (node1, None)] ;
      [%expect {| shown=k values=[k] protected=true |}]


    let%expect_test "an entry whose trace names no value shows no value" =
      entry [(node1, None); (node1, Some ["k"])] ;
      [%expect {| shown=none values=[k] protected=false |}]


    let%expect_test "a report made at another node protects the entry" =
      entry [(node1, Some ["k"]); (node2, Some ["k"])] ;
      [%expect {| shown=k values=[k] protected=true |}]


    let%expect_test "reports at one node of two values: the entry stands for both" =
      entry [(node1, Some ["k"]); (node1, Some ["l"])] ;
      [%expect {| shown=k values=[k; l] protected=false |}]
  end )
