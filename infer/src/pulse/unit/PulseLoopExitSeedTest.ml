(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
module Seed = PulseLoopExitSeed
module Seeds = Absint.AbstractInterpreter.InterruptedLoopSeeds
module Domain = PulseAbductiveDomain
module Path = PulsePathContext

let id = Procdesc.Node.unsafe_int_to_id

module StubTransfer = struct
  module CFG = Absint.ProcCfg.Normal

  module DisjDomain = struct
    type t = int

    let pp = Format.pp_print_int

    let equal_fast = Int.equal

    let leq ~lhs ~rhs = Int.equal lhs rhs

    let is_normal _ = true

    let is_exceptional _ = false

    let is_executable _ = true

    let is_fatal_exit _ = false

    let exceptional_to_normal x = x

    let is_active_loop _ = None
  end

  module NonDisjDomain = Absint.AbstractDomain.BottomTopLifted (Absint.AbstractDomain.Empty)

  type analysis_data = unit

  let exec_instr ~limit:_ (disjunct, non_disj) _ _ _ = ([disjunct], non_disj)

  let exec_instr_non_disj non_disj _ _ _ = non_disj

  let remember_dropped_disjuncts _ non_disj = non_disj

  let non_disj_of_non_executable _ _ = NonDisjDomain.top

  let pp_session_name _ fmt = Format.pp_print_string fmt "loop seed control"

  let pp_disjunct _ = DisjDomain.pp

  let pp_non_disj _ = NonDisjDomain.pp
end

module Disabled =
  Absint.AbstractInterpreter.MakeDisjunctive
    (StubTransfer)
    (struct
      type disjunct = int

      let join_policy = Absint.TransferFunctions.UnderApproximateAfter 3

      let widen_policy = Absint.TransferFunctions.UnderApproximateAfterNumIterations 0

      let seed_interrupted_loop = None
    end)

let%test_unit "disabled hook keeps the pre-existing bounded widening behavior" =
  let previous = ([1], StubTransfer.NonDisjDomain.bottom) in
  let next = ([2], StubTransfer.NonDisjDomain.bottom) in
  assert (
    phys_equal previous (Disabled.TransferFunctions.Domain.widen ~prev:previous ~next ~num_iters:2) )


let%test_unit "repeated interruption events retain one seed per distinct site" =
  let calls = ref 0 in
  let add site disjuncts seen =
    Seeds.add ~limit:8 ~node_id:(id site)
      ~make_seed:(fun _ ->
        incr calls ;
        Some 7 )
      ~next:[] disjuncts seen
  in
  let values, seen = add 1 [0] Procdesc.IdSet.empty in
  let values, seen = add 1 values seen in
  let values, seen = add 2 values seen in
  let values, seen = add 2 values seen in
  let values, _ = add 1 values seen in
  assert (List.equal Int.equal values [0; 7; 7]) ;
  assert (Int.equal !calls 2)


let%test_unit "full capacity does not invoke a callback or evict old states" =
  let original = [1; 2] in
  let values, seen =
    Seeds.add ~limit:2 ~node_id:(id 1)
      ~make_seed:(fun _ -> assert false)
      ~next:[3] original Procdesc.IdSet.empty
  in
  assert (phys_equal values original) ;
  assert (Procdesc.IdSet.is_empty seen)


let%test_unit "a refused seed leaves the site's allowance available" =
  let values, seen =
    Seeds.add ~limit:2 ~node_id:(id 1) ~make_seed:(fun _ -> None) ~next:[] [0] Procdesc.IdSet.empty
  in
  assert (Procdesc.IdSet.is_empty seen) ;
  let values, seen =
    Seeds.add ~limit:2 ~node_id:(id 1) ~make_seed:(fun _ -> Some 1) ~next:[] values seen
  in
  assert (List.equal Int.equal values [0; 1]) ;
  assert (Procdesc.IdSet.mem (id 1) seen)


let%test_unit "procedure reset and on-demand restore do not mix caller and callee sites" =
  let callbacks = ref None in
  let key =
    Seeds.make_state
      ~register:(fun ~init ~save ~restore -> callbacks := Some (init, save, restore))
      ()
  in
  let initialize, save, restore = Option.value_exn !callbacks in
  DLS.set key (Procdesc.IdSet.singleton (id 1)) ;
  let caller = save () in
  initialize () ;
  assert (Procdesc.IdSet.is_empty (DLS.get key)) ;
  DLS.set key (Procdesc.IdSet.singleton (id 2)) ;
  restore caller ;
  assert (Procdesc.IdSet.mem (id 1) (DLS.get key)) ;
  assert (not (Procdesc.IdSet.mem (id 2) (DLS.get key))) ;
  initialize () ;
  assert (Procdesc.IdSet.is_empty (DLS.get key))


let with_environment f =
  let language = Language.get_language () in
  let name = Procname.from_string_c_fun "loop_exit_seed_unit" in
  let attrs = ProcAttributes.default (SourceFile.invalid __FILE__) name in
  let proc = Cfg.create_proc_desc (Cfg.create ()) attrs in
  let head = Procdesc.create_node proc Location.dummy Procdesc.Node.Join_node [] in
  let tenv = Tenv.create () in
  Exn.protect
    ~finally:(fun () -> Language.set_language language)
    ~f:(fun () ->
      Language.set_language Language.Clang ;
      PulseContext.with_context_for_testing ~proc_desc:proc ~tenv ~f:(fun () ->
          f name proc head (Domain.mk_initial tenv attrs) ) )


let load pvar ident = Sil.Load {id= ident; e= Exp.Lvar pvar; typ= StdTyp.int; loc= Location.dummy}

let store pvar exp = Sil.Store {e1= Exp.Lvar pvar; typ= StdTyp.int; e2= exp; loc= Location.dummy}

let step ident = Exp.BinOp (Binop.PlusA None, Exp.Var ident, Exp.one)

let body proc head instrs =
  let node = Procdesc.create_node proc Location.dummy (Procdesc.Node.Stmt_node LoopBody) instrs in
  Procdesc.node_set_succs proc head ~normal:[node] ~exn:[] ;
  Procdesc.node_set_succs proc node ~normal:[head] ~exn:[] ;
  Procdesc.NodeSet.of_list [head; node]


let%test_unit "a scalar self-update is carried while an iteration-derived local is retained" =
  with_environment (fun name proc head _ ->
      let counter = Pvar.mk (Mangled.from_string "counter") name in
      let derived = Pvar.mk (Mangled.from_string "derived") name in
      let loaded = Ident.create_fresh Ident.knormal in
      let nodes =
        body proc head
          [ load counter loaded
          ; store derived (Exp.BinOp (Binop.BAnd, Exp.Var loaded, Exp.one))
          ; store counter (step loaded) ]
      in
      let carried = Seed.carried_variables proc head nodes in
      assert (Pvar.Set.equal carried (Pvar.Set.singleton counter)) )


let%test_unit "a constant reset does not become a new exit from an invariant loop" =
  with_environment (fun name proc head _ ->
      let counter = Pvar.mk (Mangled.from_string "counter") name in
      let loaded = Ident.create_fresh Ident.knormal in
      let nodes =
        body proc head [load counter loaded; store counter (step loaded); store counter Exp.zero]
      in
      assert (Pvar.Set.is_empty (Seed.carried_variables proc head nodes)) )


let%test_unit "conflicting load definitions do not certify a self-dependent update" =
  with_environment (fun name proc head _ ->
      let counter = Pvar.mk (Mangled.from_string "counter") name in
      let other = Pvar.mk (Mangled.from_string "other") name in
      let loaded = Ident.create_fresh Ident.knormal in
      let nodes =
        body proc head [load counter loaded; load other loaded; store counter (step loaded)]
      in
      assert (Pvar.Set.is_empty (Seed.carried_variables proc head nodes)) )


let%test_unit "a bounded cyclic update is not broadened to an unconstrained counter" =
  with_environment (fun name proc head _ ->
      let counter = Pvar.mk (Mangled.from_string "counter") name in
      let loaded = Ident.create_fresh Ident.knormal in
      let nodes =
        body proc head
          [load counter loaded; store counter (Exp.BinOp (Binop.BAnd, step loaded, Exp.one))]
      in
      assert (Pvar.Set.is_empty (Seed.carried_variables proc head nodes)) )


let%test_unit "address-taking outside the loop declines aliased scalar recovery" =
  with_environment (fun name proc head _ ->
      let counter = Pvar.mk (Mangled.from_string "counter") name in
      let alias = Pvar.mk (Mangled.from_string "alias") name in
      let loaded = Ident.create_fresh Ident.knormal in
      let nodes = body proc head [load counter loaded; store counter (step loaded)] in
      let carried = Seed.carried_variables proc head nodes in
      assert (Pvar.Set.mem counter carried) ;
      ignore
        (Procdesc.create_node proc Location.dummy (Procdesc.Node.Stmt_node DeclStmt)
           [store alias (Exp.Lvar counter)] ) ;
      assert (Pvar.Set.is_empty (Seed.carried_variables proc head nodes)) )


let%test_unit "backward liveness kills a variable initialized before each read" =
  with_environment (fun name proc head _ ->
      let local = Pvar.mk (Mangled.from_string "local") name in
      let loaded = Ident.create_fresh Ident.knormal in
      let nodes = body proc head [store local Exp.zero; load local loaded] in
      let definitions = Ident.Map.singleton loaded (Exp.Lvar local) in
      assert (Pvar.Set.is_empty (Seed.live_at_head definitions head nodes)) )


let initialized pvar value astate =
  let astate, origin = Domain.Stack.eval ValueHistory.epoch (Var.of_pvar pvar) astate in
  let address = ValueOrigin.addr_hist origin in
  ( Domain.Memory.add_edge Path.initial address Dereference (value, ValueHistory.epoch)
      Location.dummy astate
  , address )


let read address astate =
  Domain.Memory.find_edge_opt (fst address) Dereference astate |> Option.value_exn |> fst


let%test_unit "havoc keeps the scalar address, derived ID and unrelated memory unchanged" =
  with_environment (fun name _ head astate ->
      let counter = Pvar.mk (Mangled.from_string "counter") name in
      let table = Pvar.mk (Mangled.from_string "table") name in
      let old = AbstractValue.mk_fresh () and table_value = AbstractValue.mk_fresh () in
      let astate, counter_address = initialized counter old astate in
      let astate, table_address = initialized table table_value astate in
      let derived = Ident.create_fresh Ident.knormal in
      let astate = PulseOperations.write_id derived (old, ValueHistory.epoch) astate in
      let after = Seed.havoc_carried (Pvar.Set.singleton counter) head Path.initial astate in
      assert (not (AbstractValue.equal old (read counter_address after))) ;
      assert (AbstractValue.equal table_value (read table_address after)) ;
      let address = Domain.Stack.find_opt (Var.of_pvar counter) after |> Option.value_exn in
      assert (AbstractValue.equal (ValueOrigin.value address) (fst counter_address)) ;
      let derived_value = Domain.Stack.find_opt (Var.of_id derived) after |> Option.value_exn in
      assert (AbstractValue.equal old (ValueOrigin.value derived_value)) ;
      assert (phys_equal astate (Seed.havoc_carried Pvar.Set.empty head Path.initial astate)) )


let%test_unit "latest continuing input wins and exception-only inputs decline" =
  with_environment (fun _ _ _ astate ->
      let newer = Path.post_exec_instr Path.initial in
      let continuing path = (PulseExecutionDomain.ContinueProgram astate, path) in
      let exception_ = (PulseExecutionDomain.ExceptionRaised astate, newer) in
      let _, path =
        Seed.latest_continuing [continuing Path.initial; exception_; continuing newer]
        |> Option.value_exn
      in
      assert (Path.equal path newer) ;
      assert (Option.is_none (Seed.latest_continuing [exception_])) ;
      assert (Option.is_none (Seed.latest_continuing [])) )


let%test_unit "global storage and absent locals are never refreshed" =
  with_environment (fun name _ head astate ->
      let global = Pvar.mk_global (Mangled.from_string "seed_global") in
      let absent = Pvar.mk (Mangled.from_string "absent") name in
      let value = AbstractValue.mk_fresh () in
      let astate, address = initialized global value astate in
      let after = Seed.havoc_carried (Pvar.Set.of_list [global; absent]) head Path.initial astate in
      assert (phys_equal astate after) ;
      assert (AbstractValue.equal value (read address after)) )
