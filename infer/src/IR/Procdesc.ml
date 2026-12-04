(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module Hashtbl = Stdlib.Hashtbl
module L = Logging
module F = Format

module NodeKey = struct
  type t = Stdlib.Digest.t

  let to_string = Stdlib.Digest.to_hex

  let compute node ~simple_key ~succs ~preds =
    let v = (simple_key node, List.rev_map ~f:simple_key succs, List.rev_map ~f:simple_key preds) in
    Utils.better_hash v
end

(* =============== START of module Node =============== *)
module Node = struct
  type id = int [@@deriving compare, equal, hash]

  let unsafe_int_to_id id = id

  type destruction_kind =
    | DestrBreakStmt [@pb 0]
    | DestrContinueStmt [@pb 1]
    | DestrFields [@pb 2]
    | DestrGotoStmt [@pb 3]
    | DestrReturnStmt [@pb 4]
    | DestrScope [@pb 5]
    | DestrTemporariesCleanup [@pb 6]
    | DestrVirtualBase [@pb 7]
  [@@deriving compare, equal, capture]

  let string_of_destruction_kind = function
    | DestrBreakStmt ->
        "break"
    | DestrContinueStmt ->
        "continue"
    | DestrFields ->
        "fields"
    | DestrGotoStmt ->
        "goto"
    | DestrReturnStmt ->
        "return"
    | DestrScope ->
        "Scope"
    | DestrTemporariesCleanup ->
        "temporaries cleanup"
    | DestrVirtualBase ->
        "virtual base"


  type stmt_nodekind =
    | AssertionFailure [@pb 1]
    | AtomicCompareExchangeBranch [@pb 2]
    | AtomicExpr [@pb 3]
    | BetweenJoinAndExit [@pb 4]
    | BinaryConditionalStmtInit [@pb 5]
    | BinaryOperatorStmt of string [@pb 6]
    | Call of string [@pb 7]
    | CallObjCNew [@pb 8]
    | CaseStmt [@pb 9]
    | ClassCastException [@pb 10]
    | CompoundStmt [@pb 11]
    | ConditionalStmtBranch [@pb 12]
    | ConstructorInit [@pb 13]
    | CXXDynamicCast [@pb 14]
    | CXXNewExpr [@pb 15]
    | CXXStdInitializerListExpr [@pb 16]
    | CXXTemporaryMarkerSet [@pb 17]
    | CXXTry [@pb 18]
    | CXXTypeidExpr [@pb 19]
    | DeclStmt [@pb 20]
    | DefineBody [@pb 21]
    | Destruction of destruction_kind [@pb 22]
    | Erlang [@pb 23]
    | ExceptionHandler [@pb 24]
    | ExceptionsSink [@pb 25]
    | ExprWithCleanups [@pb 26]
    | FinallyBranch [@pb 27]
    | GCCAsmStmt [@pb 28]
    | GenericSelectionExpr [@pb 29]
    | IfStmtBranch [@pb 30]
    | InitializeDynamicArrayLength [@pb 31]
    | InitListExp [@pb 32]
    | LoopBody [@pb 33]
    | LoopIterIncr [@pb 34]
    | LoopIterInit [@pb 35]
    | MessageCall of string [@pb 36]
    | MethodBody [@pb 37]
    | MonitorEnter [@pb 38]
    | MonitorExit [@pb 39]
    | ObjCCPPThrow [@pb 40]
    | ObjCIndirectCopyRestoreExpr [@pb 41]
    | OutOfBound [@pb 42]
    | ReturnStmt [@pb 43]
    | Scope of string [@pb 44]
    | Skip [@pb 45]
    | SwitchStmt [@pb 46]
    | ThisNotNull [@pb 47]
    | Throw [@pb 48]
    | ThrowNPE [@pb 49]
    | UnaryOperator [@pb 50]
  [@@deriving compare, equal, capture]

  type prune_node_kind =
    | PruneNodeKind_ExceptionHandler [@pb 0]
    | PruneNodeKind_FalseBranch [@pb 1]
    | PruneNodeKind_InBound [@pb 2]
    | PruneNodeKind_IsInstance [@pb 3]
    | PruneNodeKind_MethodBody [@pb 4]
    | PruneNodeKind_NotNull [@pb 5]
    | PruneNodeKind_TrueBranch [@pb 6]
  [@@deriving compare, equal, capture]

  type nodekind =
    | Start_node [@pb 1]
    | Exit_node [@pb 2]
    | Stmt_node of stmt_nodekind [@pb 3]
    | Join_node [@pb 4]
    | Prune_node of bool * Sil.if_kind * prune_node_kind [@pb 5]
        [@pb.tuple ["branch"; "if_kind"; "kind"]]  (** (true/false branch, if_kind, comment) *)
    | Skip_node of string [@pb 6]
  [@@deriving compare, equal, capture]

  (** a node *)
  type t =
    { id: id  (** unique id of the node *)
    ; mutable dist_exit: int option  (** distance to the exit node *)
    ; mutable wto_index: int
    ; mutable exn: t list  (** exception nodes in the cfg *)
    ; mutable instrs: Instrs.not_reversed_t  (** instructions for symbolic execution *)
    ; kind: nodekind  (** kind of node *)
    ; loc: Location.t  (** location in the source code *)
    ; mutable preds: t list  (** predecessor nodes in the cfg *)
    ; pname: Procname.t  (** name of the procedure the node belongs to *)
    ; mutable succs: t list  (** successor nodes in the cfg *)
    ; mutable code_block_exit: t option
          (** exit node corresponding to start node in a code block *) }

  let exn_handler_kind = Stmt_node ExceptionHandler

  let exn_sink_kind = Stmt_node ExceptionsSink

  let throw_kind = Stmt_node Throw

  let dummy pname =
    { id= 0
    ; dist_exit= None
    ; wto_index= Int.max_value
    ; instrs= Instrs.empty
    ; kind= Skip_node "dummy"
    ; loc= Location.dummy
    ; pname
    ; succs= []
    ; preds= []
    ; exn= []
    ; code_block_exit= None }


  let compare node1 node2 = Int.compare node1.id node2.id

  let hash node = hash_id node.id

  let hash_fold_t state node = hash_fold_id state node.id

  let equal = [%compare.equal: t]

  (** Get the unique id of the node *)
  let get_id node = node.id

  let get_succs node = node.succs

  type node = t [@@deriving compare]

  let pp_id f id = F.pp_print_int f id

  let pp f node = pp_id f (get_id node)

  module NodeSet = PrettyPrintable.MakePPSet (struct
    type t = node [@@deriving compare]

    let pp = pp
  end)

  module IdMap = PrettyPrintable.MakePPMap (struct
    type t = id [@@deriving compare]

    let pp = pp_id
  end)

  module IdSet = PrettyPrintable.MakePPSet (struct
    type t = id [@@deriving compare]

    let pp = pp_id
  end)

  let get_exn node = node.exn

  (** Get the name of the procedure the node belongs to *)
  let get_proc_name node = node.pname

  (** Get the predecessors of the node *)
  let get_preds node = node.preds

  let is_dangling node = List.is_empty (get_preds node) && List.is_empty (get_succs node)

  (** Get siblings *)
  let get_siblings node =
    get_preds node
    |> ISequence.gen_sequence_list ~f:(fun parent ->
        get_succs parent |> Sequence.of_list
        |> Sequence.filter ~f:(fun n -> not (equal node n))
        |> Sequence.Generator.of_sequence )
    |> Sequence.Generator.run


  (** Get the node kind *)
  let get_kind node = node.kind

  (** Get the instructions to be executed *)
  let get_instrs node = node.instrs

  (** Get the location of the node *)
  let get_loc n = n.loc

  (** Get the source location of the last instruction in the node *)
  let get_last_loc n =
    n |> get_instrs |> Instrs.last |> Option.value_map ~f:Sil.location_of_instr ~default:n.loc


  let find_in_node_or_preds =
    let rec find ~f visited nodes =
      match nodes with
      | node :: nodes when not (NodeSet.mem node visited) -> (
          let instrs = get_instrs node in
          match Instrs.find_map ~f:(f node) instrs with
          | Some res ->
              Some res
          | None ->
              let nodes = get_preds node |> List.rev_append nodes in
              let visited = NodeSet.add node visited in
              find ~f visited nodes )
      | _ :: nodes ->
          find ~f visited nodes
      | _ ->
          None
    in
    fun start_node ~f -> find ~f NodeSet.empty [start_node]


  let get_wto_index node = node.wto_index

  (** Append the instructions to the list of instructions to execute *)
  let append_instrs node instrs =
    if not (List.is_empty instrs) then node.instrs <- Instrs.append_list node.instrs instrs


  let prepend_instrs node instrs =
    if not (List.is_empty instrs) then node.instrs <- Instrs.prepend_list node.instrs instrs


  (** Map and replace the instructions to be executed *)
  let replace_instrs node ~f =
    let instrs' = Instrs.map node.instrs ~f:(f node) in
    if phys_equal instrs' node.instrs then false
    else (
      node.instrs <- instrs' ;
      true )


  (** Map and replace the instructions to be executed using a context *)
  let replace_instrs_using_context node ~f ~update_context ~context_at_node =
    let f node context instr = (update_context context instr, f node context instr) in
    let instrs' = Instrs.map_and_fold node.instrs ~f:(f node) ~init:context_at_node in
    if phys_equal instrs' node.instrs then false
    else (
      node.instrs <- instrs' ;
      true )


  (** Concat map and replace the instructions to be executed using a context *)
  let replace_instrs_by_using_context node ~f ~update_context ~context_at_node =
    let f node context instr = (update_context context instr, f node context instr) in
    let instrs' = Instrs.concat_map_and_fold node.instrs ~f:(f node) ~init:context_at_node in
    if phys_equal instrs' node.instrs then false
    else (
      node.instrs <- instrs' ;
      true )


  let pp_stmt fmt = function
    | AssertionFailure ->
        F.pp_print_string fmt "Assertion failure"
    | AtomicCompareExchangeBranch ->
        F.pp_print_string fmt "Atomic compare exchange branch"
    | AtomicExpr ->
        F.pp_print_string fmt "AtomicExpr"
    | BetweenJoinAndExit ->
        F.pp_print_string fmt "between_join_and_exit"
    | BinaryConditionalStmtInit ->
        F.pp_print_string fmt "BinaryConditionalStmt Init"
    | BinaryOperatorStmt bop ->
        F.fprintf fmt "BinaryOperatorStmt: %s" bop
    | Call call ->
        F.fprintf fmt "Call %s" call
    | CallObjCNew ->
        F.pp_print_string fmt "Call objC new"
    | CaseStmt ->
        F.pp_print_string fmt "CaseStmt"
    | ClassCastException ->
        F.pp_print_string fmt "Class cast exception"
    | CompoundStmt ->
        F.pp_print_string fmt "Compound statement"
    | ConditionalStmtBranch ->
        F.pp_print_string fmt "ConditionalStmt Branch"
    | ConstructorInit ->
        F.pp_print_string fmt "Constructor Init"
    | CXXDynamicCast ->
        F.pp_print_string fmt "CxxDynamicCast"
    | CXXNewExpr ->
        F.pp_print_string fmt "CXXNewExpr"
    | CXXStdInitializerListExpr ->
        F.pp_print_string fmt "CXXStdInitializerListExpr"
    | CXXTemporaryMarkerSet ->
        F.pp_print_string fmt "CXXTemporaryMarkerSet"
    | CXXTry ->
        F.pp_print_string fmt "CXXTry"
    | CXXTypeidExpr ->
        F.pp_print_string fmt "CXXTypeidExpr"
    | DeclStmt ->
        F.pp_print_string fmt "DeclStmt"
    | DefineBody ->
        F.pp_print_string fmt "define_body"
    | Destruction kind ->
        F.fprintf fmt "Destruction(%s)" (string_of_destruction_kind kind)
    | Erlang ->
        F.pp_print_string fmt "Erlang"
    | ExceptionHandler ->
        F.pp_print_string fmt "exception handler"
    | ExceptionsSink ->
        F.pp_print_string fmt "exceptions sink"
    | ExprWithCleanups ->
        F.pp_print_string fmt "ExprWithCleanups"
    | FinallyBranch ->
        F.pp_print_string fmt "Finally branch"
    | GCCAsmStmt ->
        F.pp_print_string fmt "GCCAsmStmt"
    | GenericSelectionExpr ->
        F.pp_print_string fmt "GenericSelectionExpr"
    | IfStmtBranch ->
        F.pp_print_string fmt "IfStmt Branch"
    | InitializeDynamicArrayLength ->
        F.pp_print_string fmt "Initialize dynamic array length"
    | InitListExp ->
        F.pp_print_string fmt "InitListExp"
    | LoopBody ->
        F.pp_print_string fmt "LoopBody"
    | LoopIterIncr ->
        F.pp_print_string fmt "LoopIterIncr"
    | LoopIterInit ->
        F.pp_print_string fmt "LoopIterInit"
    | MessageCall selector ->
        F.fprintf fmt "Message Call: %s" selector
    | MethodBody ->
        F.pp_print_string fmt "method_body"
    | MonitorEnter ->
        F.pp_print_string fmt "MonitorEnter"
    | MonitorExit ->
        F.pp_print_string fmt "MonitorExit"
    | ObjCCPPThrow ->
        F.pp_print_string fmt "ObjCCPPThrow"
    | ObjCIndirectCopyRestoreExpr ->
        F.pp_print_string fmt "ObjCIndirectCopyRestoreExpr"
    | OutOfBound ->
        F.pp_print_string fmt "Out of bound"
    | ReturnStmt ->
        F.pp_print_string fmt "Return Stmt"
    | Scope descr ->
        F.fprintf fmt "Scope(%s)" descr
    | Skip ->
        F.pp_print_string fmt "Skip"
    | SwitchStmt ->
        F.pp_print_string fmt "SwitchStmt"
    | ThisNotNull ->
        F.pp_print_string fmt "this not null"
    | Throw ->
        F.pp_print_string fmt "throw"
    | ThrowNPE ->
        F.pp_print_string fmt "Throw NPE"
    | UnaryOperator ->
        F.pp_print_string fmt "UnaryOperator"


  let pp_instrs ?print_types ~highlight pe0 f node =
    let pe =
      match highlight with None -> pe0 | Some instr -> Pp.extend_colormap pe0 (Obj.repr instr) Red
    in
    Instrs.pp ?print_types pe f (get_instrs node)


  let pp_with_instrs ?print_types f node =
    (* Desired output
       #n{id}:
         instr1
         instr2
    *)
    F.fprintf f "@[<v>#n%a:@;<0 2>%a@,@]" pp node
      (pp_instrs ?print_types ~highlight:None Pp.text)
      node


  let string_of_prune_node_kind = function
    | PruneNodeKind_ExceptionHandler ->
        "exception handler"
    | PruneNodeKind_FalseBranch ->
        "false Branch"
    | PruneNodeKind_InBound ->
        "In bound"
    | PruneNodeKind_IsInstance ->
        "Is instance"
    | PruneNodeKind_MethodBody ->
        "method_body"
    | PruneNodeKind_NotNull ->
        "Not null"
    | PruneNodeKind_TrueBranch ->
        "true Branch"


  (** Return a description of the cfg node *)
  let get_description pe node =
    let str_kind =
      match get_kind node with
      | Stmt_node _ ->
          "Instructions"
      | Prune_node (_, _, prune_node_kind) ->
          "Conditional " ^ string_of_prune_node_kind prune_node_kind
      | Exit_node ->
          "Exit"
      | Skip_node _ ->
          "Skip"
      | Start_node ->
          "Start"
      | Join_node ->
          "Join"
    in
    F.asprintf "%s@\n%a" str_kind (Instrs.pp pe) (get_instrs node)


  let set_code_block_exit node ~code_block_exit = node.code_block_exit <- Some code_block_exit

  (** simple key for a node: just look at the instructions *)
  let simple_key node =
    let add_instr instr =
      match instr with
      | Sil.Load _ ->
          Some 1
      | Sil.Store _ ->
          Some 2
      | Sil.Prune _ ->
          Some 3
      | Sil.Call _ ->
          Some 4
      | Sil.Metadata _ ->
          None
    in
    get_instrs node
    |> IContainer.rev_filter_map_to_list ~fold:Instrs.fold ~f:add_instr
    |> Utils.better_hash


  (** key for a node: look at the current node, successors and predecessors *)
  let compute_key node =
    let succs = get_succs node in
    let preds = get_preds node in
    NodeKey.compute node ~simple_key ~succs ~preds
end

(* =============== END of module Node =============== *)

(** Map over nodes *)
module NodeMap = Stdlib.Map.Make (Node)

(** Hash table with nodes as keys. *)
module NodeHash = Hashtbl.Make (Node)

(** Hash set with nodes as keys. *)
module NodeHashSet = HashSet.Make (Node)

(** Set of nodes. *)
module NodeSet = Node.NodeSet

(** Map with node id keys. *)
module IdMap = Node.IdMap

(** Set of node ids. *)
module IdSet = Node.IdSet

(** procedure description *)
type t =
  { mutable attributes: ProcAttributes.t  (** attributes of the procedure *)
  ; mutable nodes: Node.t list  (** list of nodes of this procedure *)
  ; mutable nodes_num: int  (** number of nodes *)
  ; mutable start_node: Node.t  (** start node of this procedure *)
  ; mutable exit_node: Node.t  (** exit node of this procedure *)
  ; mutable loop_heads: NodeSet.t option  (** loop head nodes of this procedure *)
  ; mutable wto: Node.t WeakTopologicalOrder.Partition.t option
        (** weak topological order of this procedure *) }

let from_proc_attributes attributes =
  let pname = attributes.ProcAttributes.proc_name in
  let start_node = Node.dummy pname in
  let exit_node = Node.dummy pname in
  {attributes; nodes= []; nodes_num= 0; start_node; exit_node; loop_heads= None; wto= None}


let get_attributes pdesc = pdesc.attributes

let set_attributes pdesc attributes = pdesc.attributes <- attributes

let get_exit_node pdesc = pdesc.exit_node

let get_proc_name pdesc = pdesc.attributes.proc_name

(** Return name and type of formal parameters *)
let get_formals pdesc = pdesc.attributes.formals

let get_pvar_formals pdesc = ProcAttributes.get_pvar_formals pdesc.attributes

let get_passed_by_value_formals pdesc = ProcAttributes.get_passed_by_value_formals pdesc.attributes

let get_passed_by_ref_formals pdesc = ProcAttributes.get_passed_by_ref_formals pdesc.attributes

let get_pointer_formals pdesc = ProcAttributes.get_pointer_formals pdesc.attributes

let get_loc pdesc = pdesc.attributes.loc

(** Return name and type of local variables *)
let get_locals pdesc = pdesc.attributes.locals

let is_local pdesc pvar =
  let mangled = Pvar.get_name pvar in
  List.exists (get_locals pdesc) ~f:(fun {ProcAttributes.name} -> Mangled.equal name mangled)


let is_non_structured_binding_local_or_formal pdesc pvar =
  let mangled = Pvar.get_name pvar in
  List.exists (get_locals pdesc) ~f:(fun {ProcAttributes.name; is_structured_binding} ->
      (not is_structured_binding) && Mangled.equal name mangled )
  || List.exists (get_formals pdesc) ~f:(fun (formal, _, _) -> Mangled.equal mangled formal)


(** Return name and type of captured variables *)
let get_captured pdesc = pdesc.attributes.captured

(** Return the visibility attribute *)
let get_access pdesc = pdesc.attributes.access

let get_nodes pdesc = pdesc.nodes

(** Return the return type of the procedure *)
let get_ret_type pdesc = pdesc.attributes.ret_type

let get_ret_var pdesc = Pvar.get_ret_pvar (get_proc_name pdesc)

let get_ret_param_type pdesc =
  List.find_map pdesc.attributes.formals ~f:(fun (mangled, typ, _) ->
      Option.some_if (Mangled.equal mangled Mangled.return_param) typ )


let get_start_node pdesc = pdesc.start_node

(** We search all the procedure's nodes to find the exception sink. *)
let get_exn_sink pdesc =
  List.find (get_nodes pdesc) ~f:(fun node ->
      Node.equal_nodekind (Node.get_kind node) Node.exn_sink_kind )


(** Return [true] iff the procedure is defined, and not just declared *)
let is_defined pdesc = pdesc.attributes.is_defined

let is_java_synchronized pdesc = pdesc.attributes.is_java_synchronized_method

let is_csharp_synchronized pdesc = pdesc.attributes.is_csharp_synchronized_method

let iter_nodes f pdesc = List.iter ~f (get_nodes pdesc)

let iter_instrs f pdesc =
  let do_node node = Instrs.iter ~f:(fun i -> f node i) (Node.get_instrs node) in
  iter_nodes do_node pdesc


let fold_nodes pdesc ~init ~f = List.fold ~f ~init (get_nodes pdesc)

let fold_instrs pdesc ~init ~f =
  let fold_node acc node =
    Instrs.fold ~f:(fun acc instr -> f acc node instr) ~init:acc (Node.get_instrs node)
  in
  fold_nodes ~f:fold_node ~init pdesc


let get_static_callees pdesc =
  let callees =
    fold_instrs pdesc ~init:Procname.Set.empty ~f:(fun acc _node instr ->
        match instr with
        | Sil.Call (_, Exp.Const (Const.Cfun name), _, _, _)
        | Sil.Call (_, Exp.Closure {name}, _, _, _)
          when not (BuiltinDecl.is_declared name) ->
            Procname.Set.add name acc
        | _ ->
            acc )
  in
  Procname.Set.remove (get_proc_name pdesc) callees |> Procname.Set.elements


let find_map_nodes pdesc ~f = List.find_map ~f (get_nodes pdesc)

let find_map_instrs pdesc ~f =
  let find_map_node node = Instrs.find_map ~f (Node.get_instrs node) in
  find_map_nodes ~f:find_map_node pdesc


let update_nodes pdesc ~(update : Node.t -> bool) : bool =
  let f acc node = update node || acc in
  (* do not shortcut call to [update] *)
  fold_nodes pdesc ~init:false ~f


let replace_instrs pdesc ~f =
  let update node = Node.replace_instrs ~f node in
  update_nodes pdesc ~update


let replace_instrs_using_context pdesc ~f ~update_context ~context_at_node =
  let update node =
    Node.replace_instrs_using_context ~f ~update_context ~context_at_node:(context_at_node node)
      node
  in
  update_nodes pdesc ~update


let replace_instrs_by_using_context pdesc ~f ~update_context ~context_at_node =
  let update node =
    Node.replace_instrs_by_using_context ~f ~update_context ~context_at_node:(context_at_node node)
      node
  in
  update_nodes pdesc ~update


(** Set the exit node of the proc desc *)
let set_exit_node pdesc node = pdesc.exit_node <- node

(** Set the start node of the proc desc *)
let set_start_node pdesc node = pdesc.start_node <- node

(** Append the locals to the list of local variables *)
let append_locals pdesc new_locals = pdesc.attributes.locals <- pdesc.attributes.locals @ new_locals

let remove_node_from_list to_remove nodes =
  List.filter nodes ~f:(fun node -> not (Node.equal node to_remove))


let remove_pred_node ~to_remove (from_node : Node.t) =
  from_node.preds <- remove_node_from_list to_remove from_node.preds


let remove_succ_node ~to_remove (from_node : Node.t) =
  from_node.succs <- remove_node_from_list to_remove from_node.succs


let set_succs (node : Node.t) ~normal:succs_opt ~exn:exn_opt =
  let add_pred pred_node (to_node : Node.t) = to_node.preds <- pred_node :: to_node.preds in
  Option.iter succs_opt ~f:(fun new_succs ->
      List.iter node.succs ~f:(remove_pred_node ~to_remove:node) ;
      List.iter new_succs ~f:(add_pred node) ;
      node.succs <- new_succs ) ;
  Option.iter exn_opt ~f:(fun exn -> node.exn <- exn)


(** Create a new cfg node *)
let create_node_from_not_reversed pdesc loc kind instrs =
  pdesc.nodes_num <- pdesc.nodes_num + 1 ;
  let node_id = pdesc.nodes_num in
  let node =
    { Node.id= node_id
    ; dist_exit= None
    ; wto_index= Int.max_value
    ; instrs
    ; kind
    ; loc
    ; preds= []
    ; pname= pdesc.attributes.proc_name
    ; succs= []
    ; exn= []
    ; code_block_exit= None }
  in
  pdesc.nodes <- node :: pdesc.nodes ;
  pdesc.wto <- None ;
  node


let create_node pdesc loc kind instrs =
  create_node_from_not_reversed pdesc loc kind (Instrs.of_list instrs)


let remove_node pdesc ({Node.preds; succs} as node) =
  List.iter preds ~f:(remove_succ_node ~to_remove:node) ;
  List.iter succs ~f:(remove_pred_node ~to_remove:node) ;
  pdesc.wto <- None ;
  pdesc.nodes <- remove_node_from_list node pdesc.nodes


(** Set the successor and exception nodes. If this is a join node right before the exit node, add an
    extra node in the middle, otherwise nullify and abstract instructions cannot be added after a
    conditional. *)
let node_set_succs pdesc (node : Node.t) ~normal:succs ~exn =
  match (node.kind, succs) with
  | Join_node, [({Node.kind= Exit_node} as exit_node)] ->
      let kind = Node.Stmt_node BetweenJoinAndExit in
      let node' = create_node_from_not_reversed pdesc node.loc kind node.instrs in
      set_succs node ~normal:(Some [node']) ~exn:(Some exn) ;
      set_succs node' ~normal:(Some [exit_node]) ~exn:(Some exn)
  | _ ->
      set_succs node ~normal:(Some succs) ~exn:(Some exn)


module PreProcCfg = struct
  type nonrec t = t

  let fold_succs _cfg n ~init ~f = n |> Node.get_succs |> List.fold ~init ~f

  let start_node = get_start_node

  module Node = struct
    type t = Node.t

    type id = Node.id

    let id = Node.get_id

    module IdMap = IdMap
    module IdSet = IdSet
  end
end

module WtoIterator = WeakTopologicalOrder.Iterator (PreProcCfg)

let is_loop_metadata = function
  | Sil.Metadata (LoopEntry _ | LoopBackEdge _ | LoopExit _) ->
      true
  | _ ->
      false


(** the loop metadata of an earlier WTO goes, so that rebuilding the WTO (after the CFG changed, or
    once it is loaded again from a database, which does not store the WTO) never duplicates it; the
    endpoints too, which need not be listed *)
let strip_loop_metadata pdesc =
  let strip (node : Node.t) =
    if Instrs.exists node.instrs ~f:is_loop_metadata then
      node.instrs <-
        Instrs.concat_map node.instrs ~f:(fun i -> if is_loop_metadata i then [||] else [|i|])
  in
  strip pdesc.start_node ;
  strip pdesc.exit_node ;
  List.iter pdesc.nodes ~f:strip


let add_loop_metadata pdesc wto =
  strip_loop_metadata pdesc ;
  let heads =
    WeakTopologicalOrder.Partition.fold_heads wto ~init:IdSet.empty ~f:(fun heads head ->
        IdSet.add head.Node.id heads )
  in
  let debug kind node succ =
    let pp_node fmt node = Node.pp_id fmt node.Node.id in
    let pname = get_proc_name pdesc in
    L.debug Analysis Quiet "[WTO][%a] {%s=%a; header=%a}\n" Procname.pp_fullname_only pname kind
      pp_node node pp_node succ
  in
  let debug_exit node succ header_id =
    let pp_node fmt node = Node.pp_id fmt node.Node.id in
    let pname = get_proc_name pdesc in
    L.debug Analysis Quiet "[WTO][%a] {node=%a; succ=%a; exited_loop_header=%d}\n"
      Procname.pp_fullname_only pname pp_node node pp_node succ header_id
  in
  WtoIterator.iter_nodes wto ~get_succs:Node.get_succs ~f:(fun ~node ~succ ~exited_loops ->
      if IdSet.mem succ.Node.id heads then
        if node.Node.wto_index < succ.Node.wto_index then (
          if Config.trace_wto then debug "entry" node succ ;
          let header_id = succ.Node.id in
          Node.append_instrs node [Sil.Metadata (LoopEntry {header_id})] )
        else (
          if Config.trace_wto then debug "loop_body_end" node succ ;
          let header_id = succ.Node.id in
          Node.append_instrs node [Sil.Metadata (LoopBackEdge {header_id})] ) ;
      List.iter exited_loops ~f:(fun header_id ->
          if Config.trace_wto then debug_exit node succ header_id ;
          Node.prepend_instrs succ [Sil.Metadata (LoopExit {header_id})] ) )


module WTO = WeakTopologicalOrder.Bourdoncle_SCC (PreProcCfg)

let init_wto pdesc =
  let wto = WTO.make pdesc in
  pdesc.wto <- None ;
  let pp_node fmt node = Node.pp_id fmt node.Node.id in
  let pname = get_proc_name pdesc in
  if Config.trace_wto then
    L.debug Analysis Quiet "[WTO][%a] order=%a@\n" Procname.pp_fullname_only pname
      (WeakTopologicalOrder.Partition.pp ~pp_node)
      wto ;
  let (_ : int) =
    WeakTopologicalOrder.Partition.fold_nodes wto ~init:0 ~f:(fun idx node ->
        node.Node.wto_index <- idx ;
        idx + 1 )
  in
  if Config.pulse_experimental_infinite_loop_checker then add_loop_metadata pdesc wto ;
  pdesc.wto <- Some wto


let get_wto pdesc =
  if Option.is_none pdesc.wto then init_wto pdesc ;
  Option.value_exn pdesc.wto


(** Get loop heads for widening. It collects all target nodes of back-edges in a depth-first
    traversal. We need to use the exceptional CFG otherwise we will miss loop heads in catch
    clauses. *)
let get_loop_heads pdesc =
  match pdesc.loop_heads with
  | Some lh ->
      lh
  | None ->
      let rec set_loop_head_rec visited heads wl =
        match wl with
        | [] ->
            heads
        | (n, ancester) :: wl' ->
            if NodeSet.mem n visited then
              if NodeSet.mem n ancester then set_loop_head_rec visited (NodeSet.add n heads) wl'
              else set_loop_head_rec visited heads wl'
            else
              let ancester = NodeSet.add n ancester in
              let succs = List.append (Node.get_succs n) (Node.get_exn n) in
              let works = List.map ~f:(fun m -> (m, ancester)) succs in
              set_loop_head_rec (NodeSet.add n visited) heads (List.append works wl')
      in
      let start_wl = [(get_start_node pdesc, NodeSet.empty)] in
      let lh = set_loop_head_rec NodeSet.empty NodeSet.empty start_wl in
      pdesc.loop_heads <- Some lh ;
      lh


let is_loop_head pdesc (node : Node.t) = NodeSet.mem node (get_loop_heads pdesc)

let pp_modify_in_block fmt modify_in_block =
  if modify_in_block then Format.pp_print_string fmt "(__block)"


let pp_local fmt (var_data : ProcAttributes.var_data) =
  Format.fprintf fmt " %a:%a%a" Mangled.pp var_data.name (Typ.pp_full Pp.text) var_data.typ
    pp_modify_in_block var_data.modify_in_block


let pp_locals_list fmt etl =
  if List.is_empty etl then Format.pp_print_string fmt "None" else List.iter ~f:(pp_local fmt) etl


let pp_variable_list fmt etl =
  if List.is_empty etl then Format.pp_print_string fmt "None"
  else
    List.iter
      ~f:(fun (id, ty, _) -> Format.fprintf fmt " %a:%a" Mangled.pp id (Typ.pp_full Pp.text) ty)
      etl


let pp_captured_list fmt etl =
  List.iter
    ~f:(fun {CapturedVar.pvar; typ; capture_mode} ->
      Format.fprintf fmt " [%s] %a:%a"
        (CapturedVar.string_of_capture_mode capture_mode)
        (Pvar.pp Pp.text) pvar (Typ.pp_full Pp.text) typ )
    etl


let pp_objc_accessor fmt accessor =
  match accessor with
  | Some (ProcAttributes.Objc_getter field) ->
      Format.fprintf fmt "Getter of %a, " (Struct.pp_field Pp.text) field
  | Some (ProcAttributes.Objc_setter field) ->
      Format.fprintf fmt "Setter of %a, " (Struct.pp_field Pp.text) field
  | None ->
      ()


let pp_signature fmt pdesc =
  let attributes = get_attributes pdesc in
  let pname = get_proc_name pdesc in
  let defined_string = match is_defined pdesc with true -> "defined" | false -> "undefined" in
  Format.fprintf fmt "@[%a [%s, Return type: %a, %aFormals: %a, Locals: %a, is_deleted:%b"
    Procname.pp pname defined_string (Typ.pp_full Pp.text) (get_ret_type pdesc) pp_objc_accessor
    attributes.ProcAttributes.objc_accessor pp_variable_list (get_formals pdesc) pp_locals_list
    (get_locals pdesc) attributes.ProcAttributes.is_cpp_deleted ;
  if not (List.is_empty (get_captured pdesc)) then
    Format.fprintf fmt ", Captured: %a" pp_captured_list (get_captured pdesc) ;
  let ret_annots = attributes.ProcAttributes.ret_annots in
  if not (Annot.Item.is_empty ret_annots) then
    Format.fprintf fmt ", Return annotations: %a" Annot.Item.pp ret_annots ;
  Format.fprintf fmt "]@]@;"


let pp_with_instrs ?print_types fmt pdesc =
  (* Desired output:
     {signature}
       {instrs}
  *)
  F.fprintf fmt "%a@;<0 4>@[<v>" ProcAttributes.pp (get_attributes pdesc) ;
  let wto = get_wto pdesc in
  WeakTopologicalOrder.Partition.iter_nodes wto ~f:(fun node ->
      F.fprintf fmt "%a" (Node.pp_with_instrs ?print_types) node ) ;
  F.fprintf fmt "@,@]"


let is_specialized pdesc =
  let attributes = get_attributes pdesc in
  attributes.ProcAttributes.is_specialized


(* true if pvar is a captured variable of a cpp lambda or objc block *)
let is_captured_pvar procdesc pvar =
  let procname = get_proc_name procdesc in
  let pvar_name = Pvar.get_name pvar in
  let pvar_local_matches (var_data : ProcAttributes.var_data) =
    Mangled.equal var_data.name pvar_name
  in
  let pvar_matches (name, _, _) = Mangled.equal name pvar_name in
  let is_captured_var_cpp_lambda =
    (* var is captured if the procedure is a lambda and the var is not in the locals or formals *)
    Procname.is_cpp_lambda procname
    && not
         ( List.exists ~f:pvar_local_matches (get_locals procdesc)
         || List.exists ~f:pvar_matches (get_formals procdesc) )
  in
  let pvar_matches_in_captured {CapturedVar.pvar= captured} =
    Mangled.equal (Pvar.get_name captured) pvar_name
  in
  let is_captured_var_objc_block_erlang =
    (* var is captured if the procedure is a objc block / erlang and the var is in the captured *)
    (Procname.is_objc_block procname || Procname.is_erlang procname)
    && List.exists ~f:pvar_matches_in_captured (get_captured procdesc)
  in
  is_captured_var_cpp_lambda || is_captured_var_objc_block_erlang


let is_captured_var procdesc var =
  Var.get_pvar var |> Option.exists ~f:(fun pvar -> is_captured_pvar procdesc pvar)


let has_modify_in_block_attr procdesc pvar =
  let pvar_name = Pvar.get_name pvar in
  let pvar_local_matches (var_data : ProcAttributes.var_data) =
    var_data.modify_in_block && Mangled.equal var_data.name pvar_name
  in
  List.exists ~f:pvar_local_matches (get_locals procdesc)


let size pdesc =
  let f size node =
    size + 1 + List.length (Node.get_succs node) + Instrs.count (Node.get_instrs node)
  in
  fold_nodes pdesc ~init:0 ~f


let is_too_big checker ~max_cfg_size pdesc =
  let proc_size = size pdesc in
  if proc_size > max_cfg_size then (
    L.internal_error "Skipped large procedure (%a, size:%d) in %s.@\n" Procname.pp
      (get_proc_name pdesc) proc_size (Checker.get_id checker) ;
    true )
  else false


(** {2 Capture codec}

    Hand-written: the CFG is a graph. Nodes are referred to by their position in the node list (the
    detached start and exit nodes, when they are not in the list, take the positions [n] and [n+1]),
    never by [Node.id], which need not be unique. The [loop_heads] and [wto] caches are not stored.
*)
type procdesc_ = t

module Capture = struct
  module W = CaptureWire
  open Node

  (* the record patterns below name every field, so that a new field is not left out silently *)
  [@@@warning "+9"]

  [@@@warnerror "+9"]

  let encode_node e (index : Node.t -> int)
      ({id; dist_exit; wto_index; exn; instrs; kind; loc; preds; pname; succs; code_block_exit} :
        Node.t ) =
    let refs l = List.map l ~f:index in
    W.CInt.capture_encode_opt e 11 (Option.map code_block_exit ~f:index) ;
    W.CInt.capture_encode_list e 10 (refs succs) ;
    Procname.capture_encode_field e 9 pname ;
    W.CInt.capture_encode_list e 8 (refs preds) ;
    Location.capture_encode_field e 7 loc ;
    Node.capture_encode_field_nodekind e 6 kind ;
    Sil.capture_encode_list_instr e 5 (Array.to_list (Instrs.get_underlying_not_reversed instrs)) ;
    W.CInt.capture_encode_list e 4 (refs exn) ;
    W.CInt.capture_encode_field e 3 wto_index ;
    W.CInt.capture_encode_opt e 2 dist_exit ;
    W.CInt.capture_encode_field e 1 id


  (** the wire position of every node: list position, then the detached endpoints, a detached exit
      that is also the detached start sharing its position. A node listed twice and an edge that
      leaves the CFG are refused. *)
  let indexer ~nodes ~start_node ~exit_node =
    let tbl = Core.Hashtbl.create (module Int) in
    let find (node : Node.t) =
      List.find_map (Core.Hashtbl.find_multi tbl node.id) ~f:(fun (m, i) ->
          if phys_equal m node then Some i else None )
    in
    List.iteri nodes ~f:(fun i (n : Node.t) ->
        if Option.is_some (find n) then
          L.die InternalError "capture: node %a of %a is listed twice in the CFG" Node.pp_id n.id
            Procname.pp start_node.pname ;
        Core.Hashtbl.add_multi tbl ~key:n.id ~data:(n, i) ) ;
    let n = List.length nodes in
    let start_detached = Option.is_none (find start_node) in
    let exit_detached = Option.is_none (find exit_node) && not (phys_equal exit_node start_node) in
    let index (node : Node.t) =
      match find node with
      | Some i ->
          i
      | None ->
          if start_detached && phys_equal node start_node then n
          else if exit_detached && phys_equal node exit_node then n + 1
          else
            L.die InternalError "capture: an edge of %a leads to node %a outside the CFG"
              Procname.pp start_node.pname Node.pp_id node.id
    in
    (index, start_detached, exit_detached)


  let encode_body e
      ({attributes; nodes; nodes_num; start_node; exit_node; loop_heads= _; wto= _} : procdesc_) =
    let index, start_detached, exit_detached = indexer ~nodes ~start_node ~exit_node in
    let node_body e nd = encode_node e index nd in
    if exit_detached then W.Msg.enc_field node_body e 7 exit_node ;
    if start_detached then W.Msg.enc_field node_body e 6 start_node ;
    W.CInt.capture_encode_field e 5 (index exit_node) ;
    W.CInt.capture_encode_field e 4 (index start_node) ;
    W.CInt.capture_encode_field e 3 nodes_num ;
    W.Msg.enc_list node_body e 2 nodes ;
    ProcAttributes.capture_encode_field e 1 attributes


  type shell = {node: Node.t; exn: int list; preds: int list; succs: int list; cbe: int option}

  let decode_node d : shell =
    let id = W.CInt.capture_decode_req d 1 in
    let dist_exit = W.CInt.capture_decode_opt d 2 in
    let wto_index = W.CInt.capture_decode_req d 3 in
    let exn = W.CInt.capture_decode_list d 4 in
    let instrs = Sil.capture_decode_list_instr d 5 in
    let kind = Node.capture_decode_req_nodekind d 6 in
    let loc = Location.capture_decode_req d 7 in
    let preds = W.CInt.capture_decode_list d 8 in
    let pname = Procname.capture_decode_req d 9 in
    let succs = W.CInt.capture_decode_list d 10 in
    let cbe = W.CInt.capture_decode_opt d 11 in
    { node=
        { id
        ; dist_exit
        ; wto_index
        ; exn= []
        ; instrs= Instrs.of_list instrs
        ; kind
        ; loc
        ; preds= []
        ; pname
        ; succs= []
        ; code_block_exit= None }
    ; exn
    ; preds
    ; succs
    ; cbe }


  let decode_body d : procdesc_ =
    let attributes = ProcAttributes.capture_decode_req d 1 in
    let nodes = W.Msg.dec_list decode_node d 2 in
    let nodes_num = W.CInt.capture_decode_req d 3 in
    let start_i = W.CInt.capture_decode_req d 4 in
    let exit_i = W.CInt.capture_decode_req d 5 in
    let start_det = W.Msg.dec_opt decode_node d 6 in
    let exit_det = W.Msg.dec_opt decode_node d 7 in
    let n = List.length nodes in
    let all = Array.of_list nodes in
    let lookup i =
      if i >= 0 && i < n then all.(i).node
      else if Int.equal i n then
        match start_det with Some sh -> sh.node | None -> W.Dec.fail d "no detached start node"
      else if Int.equal i (n + 1) then
        match exit_det with Some sh -> sh.node | None -> W.Dec.fail d "no detached exit node"
      else W.Dec.fail d "node reference %d out of %d nodes" i n
    in
    let link sh =
      sh.node.exn <- List.map sh.exn ~f:lookup ;
      sh.node.preds <- List.map sh.preds ~f:lookup ;
      sh.node.succs <- List.map sh.succs ~f:lookup ;
      sh.node.code_block_exit <- Option.map sh.cbe ~f:lookup
    in
    Array.iter all ~f:link ;
    Option.iter start_det ~f:link ;
    Option.iter exit_det ~f:link ;
    (* canonical: a detached node is referenced by its endpoint, and a detached exit that is the
       detached start is written once *)
    if
      (Option.is_some start_det && not (Int.equal start_i n))
      || (Option.is_some exit_det && not (Int.equal exit_i (n + 1)))
    then W.Dec.fail d "detached endpoint at the wrong position" ;
    if Option.is_none start_det && Int.equal exit_i n then
      W.Dec.fail d "exit node at the position of a detached start that is not there" ;
    { attributes
    ; nodes= List.map nodes ~f:(fun sh -> sh.node)
    ; nodes_num
    ; start_node= lookup start_i
    ; exit_node= lookup exit_i
    ; loop_heads= None
    ; wto= None }


  (** the float constants of an instruction, as bits: [Poly.compare] equates [-0.] with [0.] and any
      two NaNs *)
  let float_bits (instr : Sil.instr) =
    let acc = ref [] in
    let rec exp (e : Exp.t) =
      match e with
      | Const (Cfloat f) ->
          acc := Int64.bits_of_float f :: !acc
      | Const (Cint _ | Cfun _ | Cstr _ | Cclass _) | Var _ | Lvar _ ->
          ()
      | UnOp (_, e, _) | Exn e | Cast (_, e) | Lfield ({exp= e; _}, _, _) ->
          exp e
      | BinOp (_, e1, e2) | Lindex (e1, e2) ->
          exp e1 ;
          exp e2
      | Closure {captured_vars; _} ->
          List.iter captured_vars ~f:(fun (e, _) -> exp e)
      | Sizeof {dynamic_length; _} ->
          Option.iter dynamic_length ~f:exp
    in
    List.iter (Sil.exps_of_instr instr) ~f:exp ;
    !acc


  (** the identity of every node of a CFG, from its own lists, independently of the codec: its list
      position, then the detached start, then a detached exit that is not the start *)
  let identities ({nodes; start_node; exit_node; _} : procdesc_) =
    let tbl = Core.Hashtbl.create (module Int) in
    let lookup (n : Node.t) =
      List.Assoc.find (Core.Hashtbl.find_multi tbl n.id) ~equal:phys_equal n
    in
    let add (n : Node.t) i =
      match lookup n with
      | Some _ ->
          false
      | None ->
          Core.Hashtbl.add_multi tbl ~key:n.id ~data:(n, i) ;
          true
    in
    let distinct = List.for_alli nodes ~f:(fun i n -> add n i) in
    let count = List.length nodes in
    let count = if add start_node count then count + 1 else count in
    let count = if add exit_node count then count + 1 else count in
    (distinct, lookup, count)


  (** the CFG oracle: the two graphs correspond node for node and edge for edge under the bijection
      that pairs list positions (then the detached endpoints). It is built from the CFGs alone, not
      from the codec's indexer; a node listed twice, or an edge outside the CFG, fails it. *)
  let equal (p1 : procdesc_) (p2 : procdesc_) =
    let { attributes= attributes1
        ; nodes= nodes1
        ; nodes_num= nodes_num1
        ; start_node= start1
        ; exit_node= exit1
        ; loop_heads= _
        ; wto= _ } =
      p1
    in
    let { attributes= attributes2
        ; nodes= nodes2
        ; nodes_num= nodes_num2
        ; start_node= start2
        ; exit_node= exit2
        ; loop_heads= _
        ; wto= _ } =
      p2
    in
    let distinct1, id1, count1 = identities p1 in
    let distinct2, id2, count2 = identities p2 in
    let same x y = Int.equal (Poly.compare x y) 0 in
    (* [a] (of p1) and [b] (of p2) have the same identity *)
    let corresponds a b =
      match (id1 a, id2 b) with Some i, Some j -> Int.equal i j | _ -> false
    in
    let edges l1 l2 = List.equal corresponds l1 l2 in
    let same_node (a : Node.t) (b : Node.t) =
      let { Node.id= id_a
          ; dist_exit= dist_exit_a
          ; wto_index= wto_index_a
          ; exn= exn_a
          ; instrs= instrs_a
          ; kind= kind_a
          ; loc= loc_a
          ; preds= preds_a
          ; pname= pname_a
          ; succs= succs_a
          ; code_block_exit= code_block_exit_a } =
        a
      in
      let { Node.id= id_b
          ; dist_exit= dist_exit_b
          ; wto_index= wto_index_b
          ; exn= exn_b
          ; instrs= instrs_b
          ; kind= kind_b
          ; loc= loc_b
          ; preds= preds_b
          ; pname= pname_b
          ; succs= succs_b
          ; code_block_exit= code_block_exit_b } =
        b
      in
      let instrs_a = Instrs.get_underlying_not_reversed instrs_a
      and instrs_b = Instrs.get_underlying_not_reversed instrs_b in
      corresponds a b && Int.equal id_a id_b && same dist_exit_a dist_exit_b
      && Int.equal wto_index_a wto_index_b && same instrs_a instrs_b
      && Array.for_all2_exn instrs_a instrs_b ~f:(fun i j ->
          List.equal Int64.equal (float_bits i) (float_bits j) )
      && same kind_a kind_b && same loc_a loc_b && same pname_a pname_b && edges exn_a exn_b
      && edges preds_a preds_b && edges succs_a succs_b
      && Option.equal corresponds code_block_exit_a code_block_exit_b
    in
    distinct1 && distinct2 && Int.equal count1 count2 && same attributes1 attributes2
    && Int.equal nodes_num1 nodes_num2
    && List.equal same_node nodes1 nodes2
    && corresponds start1 start2 && same_node start1 start2 && corresponds exit1 exit2
    && same_node exit1 exit2
    && Bool.equal (phys_equal start1 exit1) (phys_equal start2 exit2)


  let capture_descriptor =
    let pos = "Procdesc.ml:Capture" in
    let f fname number card ty = {W.Desc.fname; number; card; ty; derived= false} in
    let int = W.CInt.capture_descriptor in
    let node =
      lazy
        { W.Desc.name= "ProcdescNode"
        ; pos
        ; id= "message Procdesc.Capture.node"
        ; renamed= []
        ; kind=
            W.Desc.Message
              { fields=
                  [ f "id" 1 Req int
                  ; f "dist_exit" 2 Opt int
                  ; f "wto_index" 3 Req int
                  ; f "exn" 4 List int
                  ; f "instrs" 5 List Sil.capture_descriptor_instr
                  ; f "kind" 6 Req Node.capture_descriptor_nodekind
                  ; f "loc" 7 Req Location.capture_descriptor
                  ; f "preds" 8 List int
                  ; f "pname" 9 Req Procname.capture_descriptor
                  ; f "succs" 10 List int
                  ; f "code_block_exit" 11 Opt int ]
              ; oneof= false } }
    in
    lazy
      { W.Desc.name= "Procdesc"
      ; pos
      ; id= "message Procdesc.Capture.t"
      ; renamed= []
      ; kind=
          W.Desc.Message
            { fields=
                [ f "attributes" 1 Req ProcAttributes.capture_descriptor
                ; f "nodes" 2 List node
                ; f "nodes_num" 3 Req int
                ; f "start_node" 4 Req int
                ; f "exit_node" 5 Req int
                ; f "start_detached" 6 Opt node
                ; f "exit_detached" 7 Opt node ]
            ; oneof= false } }
end

module SQLite = struct
  include SqliteUtils.MarshalledNullableDataNOTForComparison (struct
    type nonrec t = t
  end)

  let serialize t_opt =
    Option.iter t_opt ~f:(fun t ->
        let _changed = replace_instrs t ~f:(fun _node instr -> Sil.hash_normalize_instr instr) in
        (* cfg is now normalized and significant repetition of instructions across cfgs is
           unlikely, so clear hashtables to avoid memory leaks *)
        HashNormalizer.reset_all_normalizers () ) ;
    serialize t_opt
end

let load_uid_ =
  let load_statement db =
    Database.register_statement db "SELECT cfg FROM procedures WHERE proc_uid = :k"
  in
  let load_statement_adb = load_statement AnalysisDatabase in
  let load_statement_cdb = load_statement CaptureDatabase in
  fun ?(capture_only = false) proc_uid ->
    let run_query stmt =
      Database.with_registered_statement stmt ~f:(fun db stmt ->
          Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT proc_uid)
          |> SqliteUtils.check_result_code db ~log:"load bind proc_uid" ;
          SqliteUtils.result_single_column_option ~finalize:false ~log:"Procdesc.load" db stmt
          |> Option.map ~f:SQLite.deserialize )
    in
    (* Since the procedure table can be updated in the analysis phase, we need to query both
       databases, analysisdb first *)
    match if capture_only then None else run_query load_statement_adb with
    | Some (Some _) as procdesc_opt_opt ->
        procdesc_opt_opt
    | _ ->
        run_query load_statement_cdb


let load proc_name =
  match load_uid_ (Procname.to_unique_id proc_name) with
  | Some proc_desc_opt ->
      proc_desc_opt
  | None ->
      MissingDependencies.record_procname proc_name ;
      None


let load_uid ?capture_only proc_uid = load_uid_ ?capture_only proc_uid |> Option.join

let load_exn proc_name = load proc_name |> Option.value_exn

let mark_if_unchanged ~old_pdesc ~new_pdesc =
  (* map from exp names in [old_pdesc] to exp names in [new_pdesc] *)
  let exp_map = ref Exp.Map.empty in
  (* map from node IDs in [old_pdesc] to to node IDs in [new_pdesc] *)
  let node_map = ref NodeMap.empty in
  (* Formals are compared by type only *)
  let formals_eq = List.equal (fun (_, typ, _) (_, typ', _) -> Typ.equal typ typ') in
  (* two nodes are the same if they have the same ID, instructions, and succs/preds up to renaming with [exp_map] and [node_map] *)
  let node_eq n n' =
    let equal_id n n' =
      match NodeMap.find_opt n !node_map with
      | Some mapped_n ->
          Node.equal mapped_n n'
      | None ->
          (* assume IDs are equal and add to [node_map] *)
          node_map := NodeMap.add n n' !node_map ;
          true
    in
    let instrs_eq instrs instrs' =
      Array.equal
        (fun i i' ->
          let equal, exp_map' = Sil.equal_structural_instr i i' !exp_map in
          exp_map := exp_map' ;
          equal )
        (Instrs.get_underlying_not_reversed instrs)
        (Instrs.get_underlying_not_reversed instrs')
    in
    equal_id n n'
    &&
    let open Node in
    List.equal equal (get_succs n) (get_succs n')
    && List.equal equal (get_preds n) (get_preds n')
    && instrs_eq (get_instrs n) (get_instrs n')
  in
  let nodes_eq ns ns' =
    try List.for_all2_exn ~f:node_eq ns ns' with Invalid_argument _ -> false
  in
  let old_attrs = get_attributes old_pdesc in
  let new_attrs = get_attributes new_pdesc in
  let is_structurally_equal =
    Bool.equal old_attrs.is_defined new_attrs.is_defined
    && Typ.equal old_attrs.ret_type new_attrs.ret_type
    && formals_eq old_attrs.formals new_attrs.formals
    && nodes_eq (get_nodes old_pdesc) (get_nodes new_pdesc)
  in
  let changed =
    (* in continue_capture mode keep the old changed bit *)
    (Config.continue_capture && (get_attributes old_pdesc).changed) || not is_structurally_equal
  in
  if not (Bool.equal new_attrs.changed changed) then (
    new_attrs.changed <- changed ;
    let pname = new_attrs.proc_name in
    let proc_uid = Procname.to_unique_id pname in
    let proc_attributes = ProcAttributes.SQLite.serialize new_attrs in
    let cfg = SQLite.serialize (Some new_pdesc) in
    let callees = get_static_callees new_pdesc |> Procname.SQLiteList.serialize in
    DBWriter.replace_attributes ~proc_uid ~proc_attributes ~cfg ~callees ~analysis:true )


module Loop = struct
  type edge_type = {source: Node.t; target: Node.t}

  (** Find back-edges by using Tarjan's DFS traversal instead of marking, we keep track of the pred
      node we came from *)
  let get_back_edges pdesc =
    let rec aux visited back_edges wl =
      match wl with
      | [] ->
          back_edges
      | (n, pred, ancestors) :: wl' ->
          if NodeSet.mem n visited then
            if NodeSet.mem n ancestors then
              let back_edges' =
                match pred with
                | Some n_parent ->
                    {source= n_parent; target= n} :: back_edges
                | None ->
                    assert false
              in
              aux visited back_edges' wl'
            else aux visited back_edges wl'
          else
            let ancestors = NodeSet.add n ancestors in
            let works =
              List.fold ~init:wl' ~f:(fun acc m -> (m, Some n, ancestors) :: acc) (Node.get_succs n)
            in
            aux (NodeSet.add n visited) back_edges works
    in
    let start_wl = [(get_start_node pdesc, None, NodeSet.empty)] in
    aux NodeSet.empty [] start_wl


  (** Starting from the start_nodes, find all the nodes upwards until the target is reached, i.e
      picking up predecessors which have not been already added to the found_nodes *)
  let get_all_nodes_upwards_until target start_nodes =
    let rec aux found_nodes = function
      | [] ->
          found_nodes
      | node :: wl' ->
          if NodeSet.mem node found_nodes then aux found_nodes wl'
          else
            let preds = Node.get_preds node in
            aux (NodeSet.add node found_nodes) (List.append preds wl')
    in
    aux (NodeSet.singleton target) start_nodes


  (** Since there could be multiple back-edges per loop, collect all source nodes per loop head.
      loop_head (target of back-edges) --> source nodes *)
  let get_loop_head_to_source_nodes cfg =
    get_back_edges cfg
    |> List.fold ~init:NodeMap.empty ~f:(fun loop_head_to_source_list {source; target} ->
        NodeMap.update target
          (function Some source_list -> Some (source :: source_list) | None -> Some [source])
          loop_head_to_source_list )


  let get_loop_head_to_loop_nodes loop_head_to_source_nodes_map =
    NodeMap.fold
      (fun loop_head source_list acc ->
        let loop_nodes = get_all_nodes_upwards_until loop_head source_list in
        NodeMap.update loop_head
          (function
            | Some existing_loop_nodes ->
                Some (NodeSet.union existing_loop_nodes loop_nodes)
            | None ->
                Some loop_nodes )
          acc )
      loop_head_to_source_nodes_map NodeMap.empty


  let compute_loop_nodes cfg =
    let loop_head_to_source_nodes = get_loop_head_to_source_nodes cfg in
    let loop_head_to_loop_nodes = get_loop_head_to_loop_nodes loop_head_to_source_nodes in
    let _, sets = List.unzip (NodeMap.bindings loop_head_to_loop_nodes) in
    List.fold ~f:NodeSet.union ~init:NodeSet.empty sets
end

module ForCaptureTests = struct
  let set_dist_exit (node : Node.t) d = node.dist_exit <- Some d

  let set_nodes pdesc nodes = pdesc.nodes <- nodes
end
