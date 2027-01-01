(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
open PulseBasicInterface

(* {3 Heap domain } *)

module Access = PulseAccess

module AddrTrace = struct
  type t = AbstractValue.t * ValueHistory.t [@@deriving compare, yojson_of]

  let pp fmt addr_trace =
    if Config.debug_level_analysis >= 3 then
      Pp.pair ~fst:AbstractValue.pp ~snd:ValueHistory.pp fmt addr_trace
    else AbstractValue.pp fmt (fst addr_trace)
end

module Edges = struct
  module M =
    RecencyMap.Make (Access) (AddrTrace)
      (struct
        let limit = Config.pulse_recency_limit
      end)

  let yojson_of_t edges = [%yojson_of: (Access.t * AddrTrace.t) list] (M.bindings edges)

  let canonicalize ~get_var_repr edges =
    let changed = ref false in
    let edges' =
      M.rebuild edges ~f:(fun ((access, (addr, hist)) as binding) ->
          let addr' = get_var_repr addr in
          let access' = Access.canonicalize ~get_var_repr access in
          if AbstractValue.equal addr addr' && phys_equal access access' then binding
          else (
            changed := true ;
            (access', (addr', hist)) ) )
    in
    if !changed then edges' else edges


  let subst_var (v, v') edges =
    M.map edges ~f:(fun ((addr, hist) as addr_hist) ->
        if AbstractValue.equal addr v then (v', hist) else addr_hist )


  include M
end

module Graph = PrettyPrintable.MakePPMonoMap (AbstractValue) (Edges)

let register_address addr memory =
  if Graph.mem addr memory then memory else Graph.add addr Edges.empty memory


(** the address of the variable [this] of the constructor being analysed, if any *)
let constructor_this = AnalysisGlobalState.make_dls ~init:(fun () -> None)

let set_constructor_this this_addr = DLS.set constructor_this this_addr

(** The object that a constructor builds keeps all its edges in the post, whatever the recency
    limit: the constructor writes every member, and a member it forgot having written would, when
    read again, become a requirement of its precondition that the uninitialized object of a caller
    fails. The pre keeps the limit (see [add_edge_within_limit]). *)
let object_under_construction memory =
  match DLS.get constructor_this with
  | None ->
      None
  | Some this_addr ->
      Graph.find_opt this_addr memory
      |> Option.bind ~f:(Edges.find_opt Access.Dereference)
      |> Option.map ~f:fst


let is_object_under_construction memory addr =
  Option.exists (object_under_construction memory) ~f:(AbstractValue.equal addr)


let add_edge addr_src access value memory =
  let old_edges = Graph.find_opt addr_src memory |> Option.value ~default:Edges.empty in
  let keep_all = is_object_under_construction memory addr_src in
  let new_edges = Edges.add ~keep_all access value old_edges in
  if phys_equal old_edges new_edges then memory else Graph.add addr_src new_edges memory


let add_edge_within_limit addr_src access value memory =
  let old_edges = Graph.find_opt addr_src memory |> Option.value ~default:Edges.empty in
  let new_edges = Edges.add access value old_edges in
  if phys_equal old_edges new_edges then memory else Graph.add addr_src new_edges memory


let is_edge_kept_beyond_limit addr access memory =
  Option.is_some (DLS.get constructor_this)
  && Graph.find_opt addr memory
     |> Option.exists ~f:(fun edges -> Option.is_some (Edges.find_kept_opt access edges))


(** accessing an edge that was kept beyond the limit makes it one of the most recent again, as
    accessing it again after the limit threw it away would have *)
let refresh_edge_kept_beyond_limit addr access memory =
  if Option.is_none (DLS.get constructor_this) then memory
  else
    match Graph.find_opt addr memory with
    | None ->
        memory
    | Some edges -> (
      match Edges.find_kept_opt access edges with
      | None ->
          memory
      | Some value ->
          Graph.add addr (Edges.add ~keep_all:true access value edges) memory )


let forget_kept_edges_of addr memory =
  match Graph.find_opt addr memory with
  | None ->
      memory
  | Some edges ->
      let edges' = Edges.forget_kept edges in
      if phys_equal edges edges' then memory else Graph.add addr edges' memory


(** the post of a summary has the limit on every address, so that callers get the most recent edges
    of the object that the constructor built, as with the limit all along *)
let forget_edges_kept_beyond_limit memory =
  (* only the constructor being analysed keeps edges beyond the limit *)
  if Option.is_none (DLS.get constructor_this) then memory
  else
    Graph.fold
      (fun addr edges memory ->
        let edges' = Edges.forget_kept edges in
        if phys_equal edges edges' then memory else Graph.add addr edges' memory )
      memory memory


let forget_edges_of_object_kept_beyond_limit memory =
  Option.value_map (object_under_construction memory) ~default:memory ~f:(fun obj ->
      forget_kept_edges_of obj memory )


let find_edge_opt ?get_var_repr addr access memory =
  let open Option.Monad_infix in
  Graph.find_opt addr memory
  >>= fun edges ->
  let res = Edges.find_opt access edges in
  match res with
  | Some _ ->
      res
  | None -> (
    match (access, get_var_repr) with
    | Access.ArrayAccess _, Some get_var_repr ->
        let access = Access.canonicalize ~get_var_repr access in
        let edges = Edges.canonicalize ~get_var_repr edges in
        Edges.find_opt access edges
    | _, _ ->
        res )


let has_edge addr access memory = find_edge_opt addr access memory |> Option.is_some

let yojson_of_t g = [%yojson_of: (AbstractValue.t * Edges.t) list] (Graph.bindings g)

let is_allocated memory v =
  Graph.find_opt v memory |> Option.exists ~f:(fun edges -> not (Edges.is_empty edges))


let canonicalize ~get_var_repr memory =
  let exception AliasingContradiction of SatUnsat.unsat_info in
  try
    let memory', changed =
      Graph.fold
        (fun addr edges (g, changed) ->
          if Edges.is_empty edges then (g, true)
          else
            let addr' = get_var_repr addr in
            if is_allocated g addr' then
              let reason () =
                F.asprintf "CONTRADICTION: %a = %a, which is already allocated in %a@\n"
                  AbstractValue.pp addr AbstractValue.pp addr' Graph.pp g
              in
              raise_notrace (AliasingContradiction {reason; source= __POS__})
            else
              let edges' = Edges.canonicalize ~get_var_repr edges in
              let changed =
                changed || not (AbstractValue.equal addr addr' && phys_equal edges edges')
              in
              (Graph.add addr' edges' g, changed) )
        memory (Graph.empty, false)
    in
    if changed then Sat memory' else Sat memory
  with AliasingContradiction unsat_info -> Unsat unsat_info


let subst_var ~for_summary (v, v') memory =
  (* subst in edges only if we are computing the summary; otherwise avoid this expensive rewriting
     as values are normalized when going out of the edges (on reads) on the fly which is
     functionally equivalent *)
  let memory =
    if for_summary then
      let v_appears_in_edges =
        Graph.exists
          (fun _ edges -> Edges.exists ~f:(fun (_, (dest, _)) -> AbstractValue.equal v dest) edges)
          memory
      in
      if v_appears_in_edges then Graph.map (Edges.subst_var (v, v')) memory else memory
    else memory
  in
  (* subst in the domain of the graph, already substituted in edges above *)
  match Graph.find_opt v memory with
  | None ->
      Sat memory
  | Some edges -> (
      let memory = Graph.remove v memory in
      match Graph.find_opt v' memory with
      | None ->
          Sat (Graph.add v' edges memory)
      | Some edges' ->
          if Edges.is_empty edges then Sat memory
          else if Edges.is_empty edges' then Sat (Graph.add v' edges memory)
          else
            (* both set of edges being non-empty means that [v] and [v'] have been treated as
               disjoint memory locations until now, contradicting the fact they are equal *)
            let reason () =
              F.asprintf "CONTRADICTION: %a = %a, which is already allocated in %a@\n"
                AbstractValue.pp v AbstractValue.pp v' Graph.pp memory
            in
            Unsat {reason; source= __POS__} )


include Graph

let compare = Graph.compare Edges.compare

let equal = Graph.equal Edges.equal

let add v edges heap = if Edges.is_empty edges then Graph.remove v heap else Graph.add v edges heap

module type S = sig
  type key

  type in_map_t

  type out_of_map_t

  module Access : Access.S with type key := key

  module Edges : sig
    include RecencyMap.S with type key = Access.t and type value = out_of_map_t

    val mapi : t -> f:(key -> out_of_map_t -> in_map_t) -> t

    val canonicalize : get_var_repr:(AbstractValue.t -> AbstractValue.t) -> t -> t

    val merge :
      f:(key -> out_of_map_t option -> out_of_map_t option -> in_map_t option) -> t -> t -> t
  end

  include PrettyPrintable.PPMonoMap with type key := key and type value = Edges.t

  val compare : t -> t -> int

  val equal : t -> t -> bool

  val register_address : key -> t -> t

  val add_edge : key -> Access.t -> in_map_t -> t -> t

  val find_edge_opt :
       ?get_var_repr:(AbstractValue.t -> AbstractValue.t)
    -> key
    -> Access.t
    -> t
    -> out_of_map_t option

  val has_edge : key -> Access.t -> t -> bool

  val is_allocated : t -> key -> bool
end
