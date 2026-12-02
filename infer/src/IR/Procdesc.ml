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
    | DestrBreakStmt
    | DestrContinueStmt
    | DestrFields
    | DestrGotoStmt
    | DestrReturnStmt
    | DestrScope
    | DestrTemporariesCleanup
    | DestrVirtualBase
  [@@deriving compare, equal]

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
    | AssertionFailure
    | AtomicCompareExchangeBranch
    | AtomicExpr
    | BetweenJoinAndExit
    | BinaryConditionalStmtInit
    | BinaryOperatorStmt of string
    | Call of string
    | CallObjCNew
    | CaseStmt
    | ClassCastException
    | CompoundStmt
    | ConditionalStmtBranch
    | ConstructorInit
    | CXXDynamicCast
    | CXXNewExpr
    | CXXStdInitializerListExpr
    | CXXTemporaryMarkerSet
    | CXXTry
    | CXXTypeidExpr
    | DeclStmt
    | DefineBody
    | Destruction of destruction_kind
    | Erlang
    | ExceptionHandler
    | ExceptionsSink
    | ExprWithCleanups
    | FinallyBranch
    | GCCAsmStmt
    | GenericSelectionExpr
    | IfStmtBranch
    | InitializeDynamicArrayLength
    | InitListExp
    | LoopBody
    | LoopIterIncr
    | LoopIterInit
    | MessageCall of string
    | MethodBody
    | MonitorEnter
    | MonitorExit
    | ObjCCPPThrow
    | ObjCIndirectCopyRestoreExpr
    | OutOfBound
    | ReturnStmt
    | Scope of string
    | Skip
    | SwitchStmt
    | ThisNotNull
    | Throw
    | ThrowNPE
    | UnaryOperator
  [@@deriving compare, equal]

  type prune_node_kind =
    | PruneNodeKind_ExceptionHandler
    | PruneNodeKind_FalseBranch
    | PruneNodeKind_InBound
    | PruneNodeKind_IsInstance
    | PruneNodeKind_MethodBody
    | PruneNodeKind_NotNull
    | PruneNodeKind_TrueBranch
  [@@deriving compare, equal]

  type nodekind =
    | Start_node
    | Exit_node
    | Stmt_node of stmt_nodekind
    | Join_node
    | Prune_node of bool * Sil.if_kind * prune_node_kind
        (** (true/false branch, if_kind, comment) *)
    | Skip_node of string
  [@@deriving compare, equal]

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

let add_loop_metadata pdesc wto =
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


type procdesc = t

(** protobuf encoding of a procedure ([--capture-format protobuf]) *)
module ProtobufCodec = struct
  module PR = CaptureProto.Capture_row
  open Node

  let destruction_kind_name : destruction_kind -> string = function
    | DestrBreakStmt ->
        "DestrBreakStmt"
    | DestrContinueStmt ->
        "DestrContinueStmt"
    | DestrFields ->
        "DestrFields"
    | DestrGotoStmt ->
        "DestrGotoStmt"
    | DestrReturnStmt ->
        "DestrReturnStmt"
    | DestrScope ->
        "DestrScope"
    | DestrTemporariesCleanup ->
        "DestrTemporariesCleanup"
    | DestrVirtualBase ->
        "DestrVirtualBase"


  let destruction_kind_of_name : string -> destruction_kind = function
    | "DestrBreakStmt" ->
        DestrBreakStmt
    | "DestrContinueStmt" ->
        DestrContinueStmt
    | "DestrFields" ->
        DestrFields
    | "DestrGotoStmt" ->
        DestrGotoStmt
    | "DestrReturnStmt" ->
        DestrReturnStmt
    | "DestrScope" ->
        DestrScope
    | "DestrTemporariesCleanup" ->
        DestrTemporariesCleanup
    | "DestrVirtualBase" ->
        DestrVirtualBase
    | s ->
        IRCodec.malformed "destruction kind %S" s


  (** constructor name and payload *)
  let stmt_nodekind_to_pb : stmt_nodekind -> string * string option = function
    | AssertionFailure ->
        ("AssertionFailure", None)
    | AtomicCompareExchangeBranch ->
        ("AtomicCompareExchangeBranch", None)
    | AtomicExpr ->
        ("AtomicExpr", None)
    | BetweenJoinAndExit ->
        ("BetweenJoinAndExit", None)
    | BinaryConditionalStmtInit ->
        ("BinaryConditionalStmtInit", None)
    | BinaryOperatorStmt s ->
        ("BinaryOperatorStmt", Some s)
    | Call s ->
        ("Call", Some s)
    | CallObjCNew ->
        ("CallObjCNew", None)
    | CaseStmt ->
        ("CaseStmt", None)
    | ClassCastException ->
        ("ClassCastException", None)
    | CompoundStmt ->
        ("CompoundStmt", None)
    | ConditionalStmtBranch ->
        ("ConditionalStmtBranch", None)
    | ConstructorInit ->
        ("ConstructorInit", None)
    | CXXDynamicCast ->
        ("CXXDynamicCast", None)
    | CXXNewExpr ->
        ("CXXNewExpr", None)
    | CXXStdInitializerListExpr ->
        ("CXXStdInitializerListExpr", None)
    | CXXTemporaryMarkerSet ->
        ("CXXTemporaryMarkerSet", None)
    | CXXTry ->
        ("CXXTry", None)
    | CXXTypeidExpr ->
        ("CXXTypeidExpr", None)
    | DeclStmt ->
        ("DeclStmt", None)
    | DefineBody ->
        ("DefineBody", None)
    | Destruction d ->
        ("Destruction", Some (destruction_kind_name d))
    | Erlang ->
        ("Erlang", None)
    | ExceptionHandler ->
        ("ExceptionHandler", None)
    | ExceptionsSink ->
        ("ExceptionsSink", None)
    | ExprWithCleanups ->
        ("ExprWithCleanups", None)
    | FinallyBranch ->
        ("FinallyBranch", None)
    | GCCAsmStmt ->
        ("GCCAsmStmt", None)
    | GenericSelectionExpr ->
        ("GenericSelectionExpr", None)
    | IfStmtBranch ->
        ("IfStmtBranch", None)
    | InitializeDynamicArrayLength ->
        ("InitializeDynamicArrayLength", None)
    | InitListExp ->
        ("InitListExp", None)
    | LoopBody ->
        ("LoopBody", None)
    | LoopIterIncr ->
        ("LoopIterIncr", None)
    | LoopIterInit ->
        ("LoopIterInit", None)
    | MessageCall s ->
        ("MessageCall", Some s)
    | MethodBody ->
        ("MethodBody", None)
    | MonitorEnter ->
        ("MonitorEnter", None)
    | MonitorExit ->
        ("MonitorExit", None)
    | ObjCCPPThrow ->
        ("ObjCCPPThrow", None)
    | ObjCIndirectCopyRestoreExpr ->
        ("ObjCIndirectCopyRestoreExpr", None)
    | OutOfBound ->
        ("OutOfBound", None)
    | ReturnStmt ->
        ("ReturnStmt", None)
    | Scope s ->
        ("Scope", Some s)
    | Skip ->
        ("Skip", None)
    | SwitchStmt ->
        ("SwitchStmt", None)
    | ThisNotNull ->
        ("ThisNotNull", None)
    | Throw ->
        ("Throw", None)
    | ThrowNPE ->
        ("ThrowNPE", None)
    | UnaryOperator ->
        ("UnaryOperator", None)


  let stmt_nodekind_of_pb (name : string) (arg : string option) : stmt_nodekind =
    let payload () = IRCodec.get ("payload of " ^ name) arg in
    let none (k : stmt_nodekind) =
      if Option.is_some arg then IRCodec.malformed "node kind %s carries a payload" name ;
      k
    in
    match name with
    | "AssertionFailure" ->
        none AssertionFailure
    | "AtomicCompareExchangeBranch" ->
        none AtomicCompareExchangeBranch
    | "AtomicExpr" ->
        none AtomicExpr
    | "BetweenJoinAndExit" ->
        none BetweenJoinAndExit
    | "BinaryConditionalStmtInit" ->
        none BinaryConditionalStmtInit
    | "BinaryOperatorStmt" ->
        BinaryOperatorStmt (payload ())
    | "Call" ->
        Call (payload ())
    | "CallObjCNew" ->
        none CallObjCNew
    | "CaseStmt" ->
        none CaseStmt
    | "ClassCastException" ->
        none ClassCastException
    | "CompoundStmt" ->
        none CompoundStmt
    | "ConditionalStmtBranch" ->
        none ConditionalStmtBranch
    | "ConstructorInit" ->
        none ConstructorInit
    | "CXXDynamicCast" ->
        none CXXDynamicCast
    | "CXXNewExpr" ->
        none CXXNewExpr
    | "CXXStdInitializerListExpr" ->
        none CXXStdInitializerListExpr
    | "CXXTemporaryMarkerSet" ->
        none CXXTemporaryMarkerSet
    | "CXXTry" ->
        none CXXTry
    | "CXXTypeidExpr" ->
        none CXXTypeidExpr
    | "DeclStmt" ->
        none DeclStmt
    | "DefineBody" ->
        none DefineBody
    | "Destruction" ->
        Destruction (destruction_kind_of_name (payload ()))
    | "Erlang" ->
        none Erlang
    | "ExceptionHandler" ->
        none ExceptionHandler
    | "ExceptionsSink" ->
        none ExceptionsSink
    | "ExprWithCleanups" ->
        none ExprWithCleanups
    | "FinallyBranch" ->
        none FinallyBranch
    | "GCCAsmStmt" ->
        none GCCAsmStmt
    | "GenericSelectionExpr" ->
        none GenericSelectionExpr
    | "IfStmtBranch" ->
        none IfStmtBranch
    | "InitializeDynamicArrayLength" ->
        none InitializeDynamicArrayLength
    | "InitListExp" ->
        none InitListExp
    | "LoopBody" ->
        none LoopBody
    | "LoopIterIncr" ->
        none LoopIterIncr
    | "LoopIterInit" ->
        none LoopIterInit
    | "MessageCall" ->
        MessageCall (payload ())
    | "MethodBody" ->
        none MethodBody
    | "MonitorEnter" ->
        none MonitorEnter
    | "MonitorExit" ->
        none MonitorExit
    | "ObjCCPPThrow" ->
        none ObjCCPPThrow
    | "ObjCIndirectCopyRestoreExpr" ->
        none ObjCIndirectCopyRestoreExpr
    | "OutOfBound" ->
        none OutOfBound
    | "ReturnStmt" ->
        none ReturnStmt
    | "Scope" ->
        Scope (payload ())
    | "Skip" ->
        none Skip
    | "SwitchStmt" ->
        none SwitchStmt
    | "ThisNotNull" ->
        none ThisNotNull
    | "Throw" ->
        none Throw
    | "ThrowNPE" ->
        none ThrowNPE
    | "UnaryOperator" ->
        none UnaryOperator
    | s ->
        IRCodec.malformed "node kind %S" s


  let prune_node_kind_code = function
    | PruneNodeKind_ExceptionHandler ->
        0
    | PruneNodeKind_FalseBranch ->
        1
    | PruneNodeKind_InBound ->
        2
    | PruneNodeKind_IsInstance ->
        3
    | PruneNodeKind_MethodBody ->
        4
    | PruneNodeKind_NotNull ->
        5
    | PruneNodeKind_TrueBranch ->
        6


  let prune_node_kind_of_code = function
    | 0 ->
        PruneNodeKind_ExceptionHandler
    | 1 ->
        PruneNodeKind_FalseBranch
    | 2 ->
        PruneNodeKind_InBound
    | 3 ->
        PruneNodeKind_IsInstance
    | 4 ->
        PruneNodeKind_MethodBody
    | 5 ->
        PruneNodeKind_NotNull
    | 6 ->
        PruneNodeKind_TrueBranch
    | n ->
        IRCodec.malformed "prune node kind %d" n


  let encode_nodekind : nodekind -> PR.node_kind = function
    | Start_node ->
        Start_node true
    | Exit_node ->
        Exit_node true
    | Stmt_node k ->
        let kind, arg = stmt_nodekind_to_pb k in
        Stmt_node (PR.make_stmt_node_kind ~kind ?arg ())
    | Join_node ->
        Join_node true
    | Prune_node (branch, if_kind, kind) ->
        Prune_node
          (PR.make_prune_node_kind ~branch
             ~if_kind:(IRCodec.ix (IRCodec.if_kind_code if_kind))
             ~kind:(IRCodec.ix (prune_node_kind_code kind))
             () )
    | Skip_node s ->
        Skip_node s


  let encode_node enc
      ( ( {id; dist_exit; wto_index; exn; instrs; kind; loc; preds; pname; succs; code_block_exit}
        [@warning "+missing-record-field-pattern"] ) :
        Node.t ) : PR.node =
    let open IRCodec in
    let ids nodes = List.map nodes ~f:(fun (n : Node.t) -> i64 n.id) in
    PR.make_node ~id:(i64 id) ?dist_exit:(Option.map dist_exit ~f:i64) ~wto_index:(i64 wto_index)
      ~exn:(ids exn)
      ~instrs:
        ( Instrs.get_underlying_not_reversed instrs
        |> Array.to_list
        |> List.map ~f:(encode_instr enc) )
      ~kind:(encode_nodekind kind) ~loc:(encode_location enc loc) ~preds:(ids preds)
      ~pname:(encode_procname enc pname) ~succs:(ids succs)
      ?code_block_exit:(Option.map code_block_exit ~f:(fun (n : Node.t) -> i64 n.id))
      ()


  let encode enc
      ( ( { attributes
          ; nodes
          ; nodes_num
          ; start_node
          ; exit_node
          ; loop_heads= _ (* a cache, recomputed *)
          ; wto= _ (* a cache, recomputed *) }
          [@warning "+missing-record-field-pattern"] ) :
        procdesc ) : PR.procdesc =
    let open IRCodec in
    let in_list = Stdlib.Hashtbl.create 64 in
    List.iter nodes ~f:(fun (n : Node.t) ->
        if Stdlib.Hashtbl.mem in_list n.id then
          L.die InternalError "%a has two nodes with id %d, which protobuf cannot encode"
            Procname.pp attributes.proc_name n.id ;
        Stdlib.Hashtbl.replace in_list n.id n ) ;
    let reference (n : Node.t) =
      match Stdlib.Hashtbl.find_opt in_list n.id with
      | Some n' when phys_equal n n' ->
          (i64 n.id, None)
      | _ ->
          (i64 n.id, Some (encode_node enc n))
    in
    let start_node, start_node_detached = reference start_node in
    let exit_node, exit_node_detached = reference exit_node in
    PR.make_procdesc
      ~attributes:(ProcAttributes.encode_pb enc attributes)
      ~nodes:(List.map nodes ~f:(encode_node enc))
      ~nodes_num:(i64 nodes_num) ~start_node ~exit_node ?start_node_detached ?exit_node_detached ()


  (** decoding: straight from the protobuf bytes into Infer's values ({!IRCodecDirect}) *)
  module Decode = struct
    open IRCodecDirect
    module S = IRCodecDirectSil

    (** a node without its edges, and the ids of its edges *)
    type shell = {node: Node.t; exn: int list; preds: int list; succs: int list; cbe: int option}

    let nodekind c : nodekind =
      nested c (fun c ->
          one_case c ~what:"node kind" (fun key : nodekind ->
              match key with
              | 8 ->
                  ignore (bool c) ;
                  Start_node
              | 16 ->
                  ignore (bool c) ;
                  Exit_node
              | 26 ->
                  let kind = ref "" and arg = ref None in
                  nested c (fun c ->
                      iter_fields c (fun key ->
                          if Int.equal key (k_len 1) then kind := string c
                          else if Int.equal key (k_len 2) then arg := Some (string c)
                          else other ~what:"statement node kind" key ) ) ;
                  Stmt_node (stmt_nodekind_of_pb !kind !arg)
              | 32 ->
                  ignore (bool c) ;
                  Join_node
              | 42 ->
                  let branch = ref false and ik = ref 0 and kind = ref 0 in
                  nested c (fun c ->
                      iter_fields c (fun key ->
                          if Int.equal key (k_var 1) then branch := bool c
                          else if Int.equal key (k_var 2) then ik := uint c
                          else if Int.equal key (k_var 3) then kind := uint c
                          else other ~what:"prune node kind" key ) ) ;
                  Prune_node (!branch, IRCodec.if_kind_of_code !ik, prune_node_kind_of_code !kind)
              | 50 ->
                  Skip_node (string c)
              | key ->
                  unknown_case ~what:"node kind" key ) )


    let node d c : shell =
      let id = ref 0
      and dist_exit = ref None
      and wto = ref 0
      and exn = ref []
      and instrs = ref []
      and kind = ref None
      and loc = ref None
      and preds = ref []
      and pname = ref 0
      and succs = ref []
      and cbe = ref None in
      nested c (fun c ->
          iter_fields ~repeated:((1 lsl 4) lor (1 lsl 5) lor (1 lsl 8) lor (1 lsl 10)) c (fun key ->
              match key lsr 3 with
              | 1 when Int.equal key (k_var 1) ->
                  id := sint c
              | 2 when Int.equal key (k_var 2) ->
                  dist_exit := Some (sint c)
              | 3 when Int.equal key (k_var 3) ->
                  wto := sint c
              | 4 ->
                  exn := rev_varints c key !exn ~read:sint
              | 5 when Int.equal key (k_len 5) ->
                  instrs := S.instr d c :: !instrs
              | 6 when Int.equal key (k_len 6) ->
                  kind := Some (nodekind c)
              | 7 when Int.equal key (k_len 7) ->
                  loc := Some (location d c)
              | 8 ->
                  preds := rev_varints c key !preds ~read:sint
              | 9 when Int.equal key (k_var 9) ->
                  pname := uint c
              | 10 ->
                  succs := rev_varints c key !succs ~read:sint
              | 11 when Int.equal key (k_var 11) ->
                  cbe := Some (sint c)
              | _ ->
                  other ~what:"node" key ) ) ;
      let node : Node.t =
        { id= !id
        ; dist_exit= !dist_exit
        ; wto_index= !wto
        ; exn= []
        ; instrs= Instrs.of_list (List.rev !instrs)
        ; kind= required "node kind" !kind
        ; loc= required "node location" !loc
        ; preds= []
        ; pname= procname d !pname
        ; succs= []
        ; code_block_exit= None }
      in
      {node; exn= List.rev !exn; preds= List.rev !preds; succs= List.rev !succs; cbe= !cbe}


    let procdesc d c : procdesc =
      let attributes = ref None
      and nodes = ref []
      and nodes_num = ref 0
      and start_id = ref 0
      and exit_id = ref 0
      and start_det = ref None
      and exit_det = ref None in
      nested c (fun c ->
          iter_fields ~repeated:(1 lsl 2) c (fun key ->
              if Int.equal key (k_len 1) then
                attributes := Some (ProcAttributes.decode_protobuf d c)
              else if Int.equal key (k_len 2) then nodes := node d c :: !nodes
              else if Int.equal key (k_var 3) then nodes_num := sint c
              else if Int.equal key (k_var 4) then start_id := sint c
              else if Int.equal key (k_var 5) then exit_id := sint c
              else if Int.equal key (k_len 6) then start_det := Some (node d c)
              else if Int.equal key (k_len 7) then exit_det := Some (node d c)
              else other ~what:"procdesc" key ) ) ;
      let nodes = List.rev !nodes in
      let table = Stdlib.Hashtbl.create (List.length nodes) in
      List.iter nodes ~f:(fun sh ->
          if Stdlib.Hashtbl.mem table sh.node.id then malformed "two nodes with id %d" sh.node.id ;
          Stdlib.Hashtbl.replace table sh.node.id sh.node ) ;
      let check what id = function
        | Some sh when not (Int.equal sh.node.id id) ->
            malformed "%s node id mismatch" what
        | _ ->
            ()
      in
      check "start" !start_id !start_det ;
      check "exit" !exit_id !exit_det ;
      (* a detached endpoint may not share its id with a node of the list: references to that id
         would be ambiguous *)
      let detached what =
        Option.iter ~f:(fun sh ->
            if Stdlib.Hashtbl.mem table sh.node.id then
              malformed "the detached %s node has the id %d of a node of the procedure" what
                sh.node.id )
      in
      detached "start" !start_det ;
      detached "exit" !exit_det ;
      let find id =
        match (!start_det, !exit_det) with
        | Some s, Some e when Int.equal s.node.id id && Int.equal e.node.id id ->
            malformed "node id %d names both the detached start and exit nodes" id
        | Some sh, _ when Int.equal sh.node.id id ->
            sh.node
        | _, Some sh when Int.equal sh.node.id id ->
            sh.node
        | _ -> (
          match Stdlib.Hashtbl.find_opt table id with
          | Some n ->
              n
          | None ->
              malformed "no node with id %d" id )
      in
      let link sh =
        let ids l = List.map l ~f:find in
        sh.node.exn <- ids sh.exn ;
        sh.node.preds <- ids sh.preds ;
        sh.node.succs <- ids sh.succs ;
        Option.iter sh.cbe ~f:(fun id -> sh.node.code_block_exit <- Some (find id))
      in
      List.iter nodes ~f:link ;
      Option.iter !start_det ~f:link ;
      Option.iter !exit_det ~f:link ;
      let endpoint what id det =
        match det with
        | Some sh ->
            sh.node
        | None -> (
          match Stdlib.Hashtbl.find_opt table id with
          | Some n ->
              n
          | None ->
              malformed "%s node %d" what id )
      in
      { attributes= required "procedure attributes" !attributes
      ; nodes= List.map nodes ~f:(fun sh -> sh.node)
      ; nodes_num= !nodes_num
      ; start_node= endpoint "start" !start_id !start_det
      ; exit_node= endpoint "exit" !exit_id !exit_det
      ; loop_heads= None
      ; wto= None }


    let of_bytes s =
      guard Cfg (fun () ->
          let span = ref None in
          let d =
            row Cfg s ~f:(fun c key ->
                if Int.equal key (k_len 3) then (
                  let start = c.pos in
                  c.pos <- len_end c ;
                  span := Some start )
                else other ~what:"cfg row" key )
          in
          procdesc d {s= d.src; pos= required "procdesc" !span; lim= String.length d.src} )
  end

  let to_bytes pdesc =
    let enc = IRCodec.Enc.create () in
    let procdesc = encode enc pdesc in
    IRCodec.to_bytes Cfg PR.encode_pb_cfg_row
      (PR.make_cfg_row
         ~tables:(IRCodec.Enc.tables enc) ~procdesc () )
end

let to_protobuf = ProtobufCodec.to_bytes

let of_protobuf = ProtobufCodec.Decode.of_bytes

let equal_for_codec (p1 : t) (p2 : t) =
  (* an acyclic view of every field the codec stores: nodes refer to each other by id *)
  let view
      ( { attributes
        ; nodes
        ; nodes_num
        ; start_node
        ; exit_node
        ; loop_heads= _ (* a cache, not stored *)
        ; wto= _ (* a cache, not stored *) }
        [@warning "+missing-record-field-pattern"] ) =
    let ids nodes = List.map nodes ~f:(fun (n : Node.t) -> n.id) in
    let node
        ( { Node.id
          ; dist_exit
          ; wto_index
          ; exn
          ; instrs
          ; kind
          ; loc
          ; preds
          ; pname
          ; succs
          ; code_block_exit }
          [@warning "+missing-record-field-pattern"] ) =
      ( (id, dist_exit, wto_index, ids exn)
      , Instrs.get_underlying_not_reversed instrs
      , (kind, loc, ids preds, pname, ids succs)
      , Option.map code_block_exit ~f:(fun (n : Node.t) -> n.id) )
    in
    (attributes, List.map nodes ~f:node, nodes_num, node start_node, node exit_node)
  in
  (* polymorphic comparison: it sees the fields that the derived comparisons ignore, and takes a nan
     constant to be equal to itself *)
  Int.equal (Stdlib.compare (view p1) (view p2)) 0


let has_codec_caches (p : t) = Option.is_some p.wto || Option.is_some p.loop_heads

module SQLite = struct
  module Marshalled = SqliteUtils.MarshalledNullableDataNOTForComparison (struct
    type nonrec t = t
  end)

  let serialize db t_opt =
    Option.iter t_opt ~f:(fun t ->
        let _changed = replace_instrs t ~f:(fun _node instr -> Sil.hash_normalize_instr instr) in
        (* cfg is now normalized and significant repetition of instructions across cfgs is
           unlikely, so clear hashtables to avoid memory leaks *)
        HashNormalizer.reset_all_normalizers () ) ;
    match t_opt with
    | Some pdesc when IRCodecTypes.write_protobuf_to db ->
        let s = ProtobufCodec.to_bytes pdesc in
        if String.length s >= Config.sqlite_max_blob_size then raise SqliteUtils.DataTooBig ;
        Sqlite3.Data.BLOB s
    | _ ->
        Marshalled.serialize t_opt


  let deserialize (data : Sqlite3.Data.t) =
    match data with
    | BLOB s when CaptureFormat.is_protobuf s ->
        Some (of_protobuf s)
    | data ->
        Marshalled.deserialize data


  let check_codec pdesc =
    let read_back stored =
      match deserialize stored with
      | Some pdesc ->
          pdesc
      | None ->
          L.die InternalError "a stored CFG reads back as none"
    in
    IRCodecTypes.check_codec ~column:"cfg"
      ~key:(Procname.to_unique_id (get_proc_name pdesc))
      ~equal:equal_for_codec
      ~marshal:(fun p -> read_back (Marshalled.serialize (Some p)))
      ~protobuf:(fun p -> read_back (BLOB (ProtobufCodec.to_bytes p)))
      pdesc
end

let () =
  CaptureFormat.canonical_body :=
    fun ~cfg ~callees ->
      let cfg =
        Option.value_map (SQLite.deserialize cfg) ~default:"" ~f:(fun pdesc ->
            CaptureFormat.payload Cfg (ProtobufCodec.to_bytes pdesc) )
      and callees =
        CaptureFormat.payload ProcnameList
          (IRCodec.encode_procname_list (IRCodec.ProcnameList.deserialize callees))
      in
      (* the length first, so that no CFG and callees read as another pair *)
      Printf.sprintf "%010d" (String.length cfg) ^ cfg ^ callees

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
    let proc_attributes = ProcAttributes.SQLite.serialize AnalysisDatabase new_attrs in
    let cfg = SQLite.serialize AnalysisDatabase (Some new_pdesc) in
    let callees = get_static_callees new_pdesc |> IRCodec.ProcnameList.serialize AnalysisDatabase in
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
