(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd
open Graph
module L = Logging
module CFG = ProcCfg.Normal

(* Use ocamlgraph's dominators functor to get the dominators *)
module GDoms = Dominator.Make (ProcCfg.MakeOcamlGraph (CFG))

let print_dominators cfg idom =
  L.(debug Analysis Medium) "@\n ----- **** Dominators TABLE **** -------@\n" ;
  Procdesc.get_nodes cfg
  |> List.iter ~f:(fun n ->
      L.(debug Analysis Medium) "@\n   Node: %a   Dominators:\n" Procdesc.Node.pp n ;
      List.iter
        ~f:(L.(debug Analysis Medium) "%a;" Procdesc.Node.pp)
        (GDoms.idom_to_dominators idom n) )


(* Computes the dominator tree, using ocamlgraph's Lengauer-Tarjan algorithm.
      [compute_idom cfg node] returns a function [idom : Procdesc.Node.t -> Procdesc.Node.t] s.t.
      [idom n] returns the immediate dominator of [n]. *)
let get_idoms pdesc =
  let idom = GDoms.compute_idom pdesc (ProcCfg.Normal.start_node pdesc) in
  print_dominators pdesc idom ;
  idom


(* make each node to be dominated by itself, i.e reflexive, unlike ocamlgraph *)
let dominates idom x y = GDoms.idom_to_dom idom x y || Procdesc.Node.equal x y

(** The dominator tree over the normal edges, numbered by a depth-first walk so that dominance is a
    comparison: a node strictly dominates another iff the walk enters it before and leaves it after
    the other. *)
module Tree = struct
  (** node id -> when the walk enters and leaves the node *)
  type t = (int * int) Int.Table.t

  let of_proc_desc proc_desc : t =
    let start = CFG.start_node proc_desc in
    let idom = GDoms.compute_idom proc_desc start in
    let children = Int.Table.create () in
    CFG.fold_nodes proc_desc ~init:() ~f:(fun () node ->
        match idom node with
        | parent ->
            Hashtbl.add_multi children ~key:(Procdesc.Node.get_id parent :> int) ~data:node
        | exception Stdlib.Not_found ->
            (* the start node, and the nodes it does not reach *)
            () ) ;
    let positions = Int.Table.create () in
    let clock = ref 0 in
    let tick () =
      incr clock ;
      !clock
    in
    (* a loop and not a recursion: a straight-line procedure has a tree as deep as it is long *)
    let rec walk = function
      | [] ->
          ()
      | `Enter node :: rest ->
          let id = (Procdesc.Node.get_id node :> int) in
          let entered = tick () in
          let below = Hashtbl.find_multi children id |> List.map ~f:(fun child -> `Enter child) in
          walk (below @ (`Leave (id, entered) :: rest))
      | `Leave (id, entered) :: rest ->
          Hashtbl.set positions ~key:id ~data:(entered, tick ()) ;
          walk rest
    in
    walk [`Enter start] ;
    positions


  (** of the node with this id, the times the walk enters and leaves it; [None] when the start node
      does not reach it *)
  let position (positions : t) id = Hashtbl.find positions id
end
