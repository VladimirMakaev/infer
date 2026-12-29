(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging
open PulseBasicInterface
open PulseDomainInterface

(* SCRATCH PROTOTYPE (design item, never committed), variant V3: the key epoch of a container is an
   SSA variable whose definitions are the calls that may change the keys. Where definitions from
   different paths meet, at the iterated dominance frontier of the definitions, the epoch is renewed
   on every path, as an SSA phi would merge them into a new value. The renewal is
   receiver-specific: only the containers reachable from the access expression that the defining
   calls name are renewed. *)

(** an access expression, resolved through the loads of the node *)
type ae = Addr of Pvar.t | Deref of ae | Field of ae * Fieldname.t [@@deriving compare, equal]

type target = Ae of ae | Globals [@@deriving compare, equal]

let rec pp_ae fmt = function
  | Addr pvar ->
      F.fprintf fmt "&%a" Pvar.pp_value pvar
  | Deref ae ->
      F.fprintf fmt "*(%a)" pp_ae ae
  | Field (ae, f) ->
      F.fprintf fmt "%a.%a" pp_ae ae Fieldname.pp f


let pp_target fmt = function Ae ae -> pp_ae fmt ae | Globals -> F.pp_print_string fmt "<globals>"

let rec ae_of_exp ids (e : Exp.t) =
  match e with
  | Lvar pvar ->
      Some (Addr pvar)
  | Var id ->
      Ident.Map.find_opt id ids
  | Lfield ({exp}, f, _) ->
      Option.map (ae_of_exp ids exp) ~f:(fun ae -> Field (ae, f))
  | Cast (_, e) ->
      ae_of_exp ids e
  | _ ->
      None


let strip_template_args name = String.lsplit2 name ~on:'<' |> Option.value_map ~f:fst ~default:name

let is_std_qualified name =
  match List.rev (QualifiedCppName.to_rev_list name) with "std" :: _ -> true | _ -> false


let associative_names =
  [ "map"
  ; "multimap"
  ; "set"
  ; "multiset"
  ; "unordered_map"
  ; "unordered_multimap"
  ; "unordered_set"
  ; "unordered_multiset" ]


let is_associative_name (name : Typ.Name.t) =
  match name with
  | CppClass {name} -> (
      is_std_qualified name
      &&
      match QualifiedCppName.extract_last name with
      | Some (last, _) ->
          List.mem associative_names (strip_template_args last) ~equal:String.equal
      | None ->
          false )
  | _ ->
      false


let is_pointer_to_associative (typ : Typ.t) =
  match typ.desc with Tptr ({desc= Tstruct name}, _) -> is_associative_name name | _ -> false


let is_pointer_to_mutable_associative (typ : Typ.t) =
  match typ.desc with
  | Tptr ({desc= Tstruct name; quals}, _) ->
      (not (Typ.is_const quals)) && is_associative_name name
  | _ ->
      false


let is_pointer (typ : Typ.t) = match typ.desc with Tptr _ -> true | _ -> false

let read_only_methods =
  [ "find"
  ; "contains"
  ; "count"
  ; "begin"
  ; "end"
  ; "cbegin"
  ; "cend"
  ; "rbegin"
  ; "rend"
  ; "crbegin"
  ; "crend"
  ; "size"
  ; "empty"
  ; "max_size"
  ; "lower_bound"
  ; "upper_bound"
  ; "equal_range"
  ; "at"
  ; "key_comp"
  ; "value_comp"
  ; "hash_function"
  ; "key_eq"
  ; "get_allocator"
  ; "bucket_count"
  ; "max_bucket_count"
  ; "bucket_size"
  ; "bucket"
  ; "load_factor"
  ; "max_load_factor"
  ; "rehash"
  ; "reserve" ]


(** the access expressions whose containers the call may change the keys of *)
let mutation_targets analysis_data ids callee (args : (Exp.t * Typ.t) list) =
  let pointer_args ~f =
    List.filter_map args ~f:(fun (e, typ) ->
        if f typ then Option.map (ae_of_exp ids e) ~f:(fun ae -> Ae ae) else None )
  in
  match callee with
  | Some (Procname.ObjC_Cpp {Procname.ObjC_Cpp.class_name; method_name} as pname)
    when is_associative_name class_name ->
      if
        List.mem read_only_methods method_name ~equal:String.equal
        || Procname.is_constructor pname || Procname.is_destructor pname
      then []
      else
        (* the receiver, and the other containers taken by non-const reference (swap, merge) *)
        ( match args with
          | (e, _) :: _ ->
              Option.to_list (Option.map (ae_of_exp ids e) ~f:(fun ae -> Ae ae))
          | [] ->
              [] )
        @ pointer_args ~f:is_pointer_to_mutable_associative
  | Some pname when String.is_prefix (Procname.to_string pname) ~prefix:"__" ->
      (* builtins *) []
  | Some pname ->
      let is_std = is_std_qualified (Procname.get_qualifiers pname) in
      if is_std then
        (* a library function: only the containers it takes by non-const reference *)
        pointer_args ~f:is_pointer_to_mutable_associative
      else
        let flagged =
          match analysis_data.InterproceduralAnalysis.analyze_dependency pname with
          | Ok (summary : PulseSummary.t) ->
              NonDisjDomain.Summary.changes_keys summary.PulseSummary.main.PulseSummary.non_disj
          | Error _ ->
              true
        in
        if flagged then Globals :: pointer_args ~f:is_pointer else []
  | None ->
      Globals :: pointer_args ~f:is_pointer


(** reverse postorder of the nodes reachable from the start node *)
let rpo pdesc =
  let succs n = Procdesc.Node.get_succs n @ Procdesc.Node.get_exn n in
  let visited = Procdesc.NodeHash.create 64 in
  let order = ref [] in
  let rec visit n =
    if not (Procdesc.NodeHash.mem visited n) then (
      Procdesc.NodeHash.add visited n () ;
      List.iter (succs n) ~f:visit ;
      order := n :: !order )
  in
  visit (Procdesc.get_start_node pdesc) ;
  (!order, succs)


(** the iterated dominance frontier of [defs] (Cooper, Harvey, Kennedy) *)
let make_idf pdesc =
  let order, succs = rpo pdesc in
  let index = Procdesc.NodeHash.create 64 in
  List.iteri order ~f:(fun i n -> Procdesc.NodeHash.replace index n i) ;
  let nodes = Array.of_list order in
  let n_nodes = Array.length nodes in
  let preds = Array.create ~len:n_nodes [] in
  Array.iteri nodes ~f:(fun i n ->
      List.iter (succs n) ~f:(fun s ->
          match Procdesc.NodeHash.find_opt index s with
          | Some j ->
              preds.(j) <- i :: preds.(j)
          | None ->
              () ) ) ;
  let idom = Array.create ~len:n_nodes (-1) in
  if n_nodes > 0 then idom.(0) <- 0 ;
  let rec intersect a b =
    if Int.equal a b then a else if a > b then intersect idom.(a) b else intersect a idom.(b)
  in
  let changed = ref true in
  while !changed do
    changed := false ;
    for i = 1 to n_nodes - 1 do
      let processed = List.filter preds.(i) ~f:(fun p -> idom.(p) >= 0) in
      match processed with
      | [] ->
          ()
      | first :: rest ->
          let new_idom = List.fold rest ~init:first ~f:intersect in
          if not (Int.equal idom.(i) new_idom) then (
            idom.(i) <- new_idom ;
            changed := true )
    done
  done ;
  let df = Array.create ~len:n_nodes IInt.Set.empty in
  Array.iteri preds ~f:(fun b ps ->
      if List.length ps >= 2 then
        List.iter ps ~f:(fun p ->
            let runner = ref p in
            while (not (Int.equal !runner idom.(b))) && !runner >= 0 do
              df.(!runner) <- IInt.Set.add b df.(!runner) ;
              runner := if Int.equal idom.(!runner) !runner then -1 else idom.(!runner)
            done ) ) ;
  fun defs ->
    let defs = List.filter_map defs ~f:(Procdesc.NodeHash.find_opt index) in
    let rec loop worklist placed =
      match worklist with
      | [] ->
          placed
      | x :: worklist ->
          let worklist, placed =
            IInt.Set.fold
              (fun y (worklist, placed) ->
                if IInt.Set.mem y placed then (worklist, placed)
                else (y :: worklist, IInt.Set.add y placed) )
              df.(x) (worklist, placed)
          in
          loop worklist placed
    in
    loop defs IInt.Set.empty |> IInt.Set.elements |> List.map ~f:(fun i -> nodes.(i))


let compute analysis_data pdesc =
  let defs = ref [] in
  Procdesc.iter_nodes
    (fun node ->
      let ids = ref Ident.Map.empty in
      Instrs.iter (Procdesc.Node.get_instrs node) ~f:(fun (instr : Sil.instr) ->
          match instr with
          | Load {id; e} ->
              Option.iter (ae_of_exp !ids e) ~f:(fun ae -> ids := Ident.Map.add id (Deref ae) !ids)
          | Call (_, callee_exp, args, _, _) ->
              let callee = match callee_exp with Const (Cfun pname) -> Some pname | _ -> None in
              List.iter (mutation_targets analysis_data !ids callee args) ~f:(fun target ->
                  defs := (target, node) :: !defs )
          | _ ->
              () ) )
    pdesc ;
  let targets = List.map !defs ~f:fst |> List.dedup_and_sort ~compare:compare_target in
  let idf = make_idf pdesc in
  let marks = Procdesc.NodeHash.create 16 in
  List.iter targets ~f:(fun target ->
      let def_nodes =
        List.filter_map !defs ~f:(fun (t, n) -> Option.some_if (equal_target t target) n)
      in
      List.iter (idf def_nodes) ~f:(fun node ->
          let old = Procdesc.NodeHash.find_opt marks node |> Option.value ~default:[] in
          Procdesc.NodeHash.replace marks node (target :: old) ) ) ;
  if Config.write_html then
    Procdesc.NodeHash.iter
      (fun node ts ->
        L.d_printfln "[keys-epoch] phi at node %a for %a" Procdesc.Node.pp_id
          (Procdesc.Node.get_id node) (Pp.seq pp_target) ts )
      marks ;
  marks


let cache : target list Procdesc.NodeHash.t Procname.Hash.t DLS.key =
  DLS.new_key (fun () -> Procname.Hash.create 64)


let marks_of analysis_data pdesc =
  let tbl = DLS.get cache in
  let pname = Procdesc.get_proc_name pdesc in
  match Procname.Hash.find_opt tbl pname with
  | Some marks ->
      marks
  | None ->
      if Procname.Hash.length tbl > 2000 then Procname.Hash.reset tbl ;
      let marks = compute analysis_data pdesc in
      Procname.Hash.replace tbl pname marks ;
      marks


let is_first_instr node (instr : Sil.instr) =
  let instrs = Procdesc.Node.get_instrs node in
  if Instrs.is_empty instrs then match instr with Metadata Skip -> true | _ -> false
  else phys_equal instr (Instrs.nth_exn instrs 0)


let eval_ae astate ae =
  let rec eval = function
    | Addr pvar ->
        AbductiveDomain.Stack.find_opt (Var.of_pvar pvar) astate |> Option.map ~f:ValueOrigin.value
    | Deref ae ->
        Option.bind (eval ae) ~f:(fun v ->
            Memory.find_edge_opt v Dereference astate |> Option.map ~f:fst )
    | Field (ae, f) ->
        Option.bind (eval ae) ~f:(fun v ->
            Memory.find_edge_opt v (FieldAccess f) astate |> Option.map ~f:fst )
  in
  eval ae


let global_roots astate =
  AbductiveDomain.Stack.fold
    (fun var value roots -> if Var.is_global var then ValueOrigin.value value :: roots else roots)
    astate []


let renew_at_node_start analysis_data path pdesc node instr astate =
  if PulseOperations.KeysEpoch.at_least 3 && is_first_instr node instr then
    match Procdesc.NodeHash.find_opt (marks_of analysis_data pdesc) node with
    | None ->
        astate
    | Some targets ->
        let location = Procdesc.Node.get_loc node in
        let hist = ValueHistory.epoch in
        List.fold targets ~init:astate ~f:(fun astate target ->
            let roots =
              match target with
              | Ae ae ->
                  Option.to_list (eval_ae astate ae)
              | Globals ->
                  global_roots astate
            in
            List.fold roots ~init:astate ~f:(fun astate root ->
                PulseOperations.KeysEpoch.renew_from path location hist root astate ) )
  else astate
