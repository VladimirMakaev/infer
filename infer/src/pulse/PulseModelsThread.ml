(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module IRAttributes = Attributes
open PulseBasicInterface
open PulseDomainInterface
open PulseOperationResult.Import
open PulseModelsImport

(* Whether a [std::thread] is joinable, 0 or 1, kept in a field of its own. Unless the standard
   headers are translated, the library's members are unknown calls, so a default-constructed,
   moved-from, joined or detached thread could still look joinable.

   This does not replace the call: each member is called as any other callee is, through its
   summary or as an unknown call, and the flag is then set on its normal return. The library's own
   state, which [get_id()] and the rest read, and every other effect of the call are left as they
   are. [joinable()] answers from the flag only when it is an unknown call itself.

   Code Pulse does not see may change a thread reachable from a global variable or from an object
   given to an unknown call or returned by one (any argument, const or not: a mutable member or a
   const_cast can change it), at any later point. Such objects are marked for good when they reach
   a thread or a marked object at the time, or when the types of their fields may reach a thread,
   so that a thread linked to one later, or reached after Pulse's havoc has replaced its members, is
   still seen; callees mark what they give away, and their summaries carry the marks to the
   callers.

   Unknown calls return the same value for the same arguments, so without this field two reads of
   [joinable()] agree whatever happens between them. They still agree here unless a member of
   [std::thread] changed the thread in between: the value read is kept and given again. Otherwise,
   for an untrusted thread [joinable()] is the unknown call's own result, and a thread moved from
   one gets an unknown flag. *)
let model_field name = Access.FieldAccess (Fieldname.make PulseOperations.pulse_model_type name)

let joinable_access = model_field "__infer_joinable"

(** the value of the flag when [joinable()] last read it *)
let seen_access = model_field "__infer_joinable_seen"

(** on an object that code Pulse does not see was given or returned *)
let escaped_access = model_field "__infer_joinable_escaped"

let find_edge address access astate = Memory.find_edge_opt address access astate

let has_edge address access astate = Option.is_some (find_edge address access astate)

let is_marked address astate = has_edge address escaped_access astate

let is_thread address astate = has_edge address joinable_access astate

let mark path location address astate =
  if is_marked address astate then astate
  else
    Memory.add_edge path (address, ValueHistory.epoch) escaped_access
      (AbstractValue.mk_fresh (), ValueHistory.epoch)
      location astate


(** replace the flag of [thread], when it holds a value, by an unknown one *)
let forget path location thread astate =
  match find_edge thread joinable_access astate with
  | Some (cell, _) when has_edge cell Dereference astate ->
      Memory.add_edge path (thread, ValueHistory.epoch) joinable_access
        (AbstractValue.mk_fresh (), ValueHistory.epoch)
        location astate
  | _ ->
      astate


let canon astate value = Formula.get_var_repr astate.AbductiveDomain.path_condition value

let flag_value thread astate =
  Option.bind (find_edge thread joinable_access astate) ~f:(fun (cell, _) ->
      find_edge cell Dereference astate |> Option.map ~f:fst )


(** whether [joinable()] read the flag of [thread] since it was last set *)
let is_seen astate thread =
  match (flag_value thread astate, find_edge thread seen_access astate) with
  | Some value, Some (seen, _) ->
      AbstractValue.equal (canon astate value) (canon astate seen)
  | _ ->
      false


let set_seen path location thread value astate =
  Memory.add_edge path (thread, ValueHistory.epoch) seen_access (value, ValueHistory.epoch) location
    astate


let to_seq values = List.fold values ~init:Seq.empty ~f:(fun seq value -> Seq.cons value seq)

let global_roots astate =
  AbductiveDomain.Stack.fold
    (fun var origin roots -> if Var.is_global var then ValueOrigin.value origin :: roots else roots)
    astate []


(** [f] on each address reachable from [roots], once *)
let fold_reachable astate roots ~init ~f =
  let rec loop seen acc = function
    | [] ->
        acc
    | address :: todo ->
        let address = canon astate address in
        if AbstractValue.Set.mem address seen then loop seen acc todo
        else
          let todo =
            Memory.fold_edges address astate ~init:todo ~f:(fun todo (_, (dest, _)) -> dest :: todo)
          in
          loop (AbstractValue.Set.add address seen) (f acc address) todo
  in
  loop AbstractValue.Set.empty init roots


let threads_reachable astate roots =
  fold_reachable astate roots ~init:[] ~f:(fun threads address ->
      if is_thread address astate then address :: threads else threads )


(** the addresses that code Pulse does not see may change: those reachable from a global or from a
    marked object, which may be a local that is dead by now: unknown code may still hold it *)
let untrusted_addresses astate =
  let marked =
    UnsafeMemory.fold
      (fun address edges marked ->
        if UnsafeMemory.Edges.mem edges escaped_access then address :: marked else marked )
      (astate.AbductiveDomain.post :> BaseDomain.t).heap []
  in
  match global_roots astate @ marked with
  | [] ->
      AbstractValue.Set.empty
  | roots ->
      AbductiveDomain.reachable_addresses_from (to_seq roots) astate `Post


let is_untrusted astate thread =
  is_marked thread astate
  || AbstractValue.Set.mem (canon astate thread) (untrusted_addresses astate)


let std_thread =
  Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:false
    (QualifiedCppName.of_list ["std"; "thread"])


type reach_cache = {tenv: Tenv.t; knows_thread: bool; reaches: bool Typ.Name.Hash.t}

(** answers for one type environment; they depend on nothing else, so they are kept across
    procedures *)
let reach_cache : reach_cache option DLS.key = DLS.new_key (fun () -> None)

let get_reach_cache tenv =
  match DLS.get reach_cache with
  | Some cache when phys_equal cache.tenv tenv ->
      cache
  | _ ->
      let cache =
        { tenv
        ; knows_thread= Option.is_some (Tenv.lookup tenv std_thread)
        ; reaches= Typ.Name.Hash.create 64 }
      in
      DLS.set reach_cache (Some cache) ;
      cache


(** whether the fields of [name], their fields and so on, through pointers too, include a thread *)
let struct_reaches_thread cache name =
  match Typ.Name.Hash.find_opt cache.reaches name with
  | Some reaches ->
      reaches
  | None ->
      let visited = Typ.Name.Hash.create 16 in
      let rec of_name name =
        Typ.Name.equal name std_thread
        ||
        match Typ.Name.Hash.find_opt cache.reaches name with
        | Some reaches ->
            reaches
        | None when Typ.Name.Hash.mem visited name ->
            false
        | None -> (
            Typ.Name.Hash.replace visited name () ;
            match Tenv.lookup cache.tenv name with
            | None ->
                false
            | Some {Struct.fields; supers; _} ->
                List.exists supers ~f:of_name
                || List.exists fields ~f:(fun (field : Struct.field) -> of_typ field.typ) )
      and of_typ (typ : Typ.t) =
        match typ.desc with
        | Tstruct name ->
            of_name name
        | Tptr (typ, _) | Tarray {elt= typ; _} ->
            of_typ typ
        | Tint _ | Tfloat _ | Tvoid | Tfun _ | TVar _ ->
            false
      in
      let reaches = of_name name in
      (* when no thread was found, every type visited reaches none either *)
      if reaches then Typ.Name.Hash.replace cache.reaches name true
      else
        Typ.Name.Hash.iter (fun name () -> Typ.Name.Hash.replace cache.reaches name false) visited ;
      reaches


(** Whether an object of type [typ], or what it points to, may reach a thread, judged from the types
    of its fields: only in a procedure that knows [std::thread], where a pointer to [void] may too
*)
let may_reach_thread tenv (typ : Typ.t) =
  let cache = get_reach_cache tenv in
  let rec of_typ (typ : Typ.t) =
    match typ.desc with
    | Tstruct name ->
        struct_reaches_thread cache name
    | Tptr ({desc= Tvoid; _}, _) ->
        true
    | Tptr (typ, _) ->
        of_typ typ
    | _ ->
        false
  in
  cache.knows_thread && of_typ typ


let read_joinable path location this astate =
  let* astate, field = PulseOperations.eval_access path Read location this joinable_access astate in
  PulseOperations.eval_access path Read location field Dereference astate


let write_flag path location this ~value astate =
  let* astate, field = PulseOperations.eval_access path Read location this joinable_access astate in
  PulseOperations.write_deref path location ~ref:field ~obj:value astate


(** a member of [std::thread] sets the flag: it is not the value read last any more, even when it is
    the same constant *)
let write_joinable path location this ~value:(flag, hist) ~desc astate =
  let+ astate =
    write_flag path location this ~value:(flag, Hist.add_call path location desc hist) astate
  in
  set_seen path location (fst this) (AbstractValue.mk_fresh ()) astate


let write_joinable_const ~joinable path location this ~desc astate =
  let astate, flag =
    PulseArithmetic.absval_of_int astate (if joinable then IntLit.one else IntLit.zero)
  in
  write_joinable path location this ~value:(flag, ValueHistory.epoch) ~desc astate


let has_body callee_pname =
  Option.exists (IRAttributes.load callee_pname) ~f:(fun attrs -> attrs.ProcAttributes.is_defined)


let is_thread_member callee_pname =
  Procname.get_class_type_name callee_pname |> Option.exists ~f:(Typ.Name.equal std_thread)


(** the least name of a member of [std::thread]: procedure names are ordered by class first *)
let first_thread_member =
  Procname.ObjC_Cpp
    (Procname.ObjC_Cpp.make std_thread "" (Procname.ObjC_Cpp.CPPMethod None) Typ.NoTemplate [])


(** Whether the flag may be set on some thread of [astate]: the flag is only read from an unknown
    [joinable()], and when the members of [std::thread] are unknown every flag comes from one of
    them, which the state lists among its skipped calls, together with those of the callees whose
    summaries were applied. *)
let may_have_flags astate =
  SkippedCalls.find_first_opt
    (fun pname -> Procname.compare pname first_thread_member >= 0)
    astate.AbductiveDomain.skipped_calls
  |> Option.exists ~f:(fun (pname, _) -> is_thread_member pname)


type call_result =
  ExecutionDomain.t AccessResult.t list * NonDisjDomain.t * [`KnownCall | `UnknownCall]

type operation =
  | Construct of {this: ValueOrigin.t; joinable: bool; desc: string}
      (** a constructor other than the move constructor *)
  | Move of {this: ValueOrigin.t; other: ValueOrigin.t; assign: bool; desc: string}
      (** the move constructor, or the move assignment if [assign] *)
  | Swap of {this: ValueOrigin.t; other: ValueOrigin.t; desc: string}
  | Joinable of {this: ValueOrigin.t; desc: string}
  | Finish of {this: ValueOrigin.t; waits: bool; desc: string}
      (** [join()], which [waits] for the thread, and [detach()] *)
  | Keep of {this: ValueOrigin.t; desc: string}  (** [native_handle()] *)

let dispatch : (unit, operation, ValueOrigin.t) ProcnameDispatcher.Call.dispatcher =
  let open ProcnameDispatcher.Call in
  make_dispatcher
    [ ( -"std" &:: "thread" &:: "thread" $ capt_arg_payload
      $--> fun this -> Construct {this; joinable= false; desc= "std::thread::thread()"} )
    ; ( -"std" &:: "thread" &:: "thread" $ capt_arg_payload
      $+ capt_arg_of_typ (-"std" &:: "thread")
      $--> fun this {FuncArg.arg_payload= other} ->
      Move {this; other; assign= false; desc= "std::thread::thread(std::thread&&)"} )
    ; ( -"std" &:: "thread" &:: "thread" $ capt_arg_payload
      $+...$--> fun this ->
      Construct {this; joinable= true; desc= "std::thread::thread(F&&, Args&&...)"} )
    ; ( -"std" &:: "thread" &:: "operator=" $ capt_arg_payload
      $+ capt_arg_of_typ (-"std" &:: "thread")
      $--> fun this {FuncArg.arg_payload= other} ->
      Move {this; other; assign= true; desc= "std::thread::operator=(std::thread&&)"} )
    ; ( -"std" &:: "thread" &:: "swap" $ capt_arg_payload $+ capt_arg_payload
      $--> fun this other -> Swap {this; other; desc= "std::thread::swap(std::thread&)"} )
    ; ( -"std" &:: "thread" &:: "joinable" $ capt_arg_payload
      $--> fun this -> Joinable {this; desc= "std::thread::joinable()"} )
    ; ( -"std" &:: "thread" &:: "join" $ capt_arg_payload
      $--> fun this -> Finish {this; waits= true; desc= "std::thread::join()"} )
    ; ( -"std" &:: "thread" &:: "detach" $ capt_arg_payload
      $--> fun this -> Finish {this; waits= false; desc= "std::thread::detach()"} )
    ; ( -"std" &:: "thread" &:: "native_handle" $ capt_arg_payload
      $--> fun this -> Keep {this; desc= "std::thread::native_handle()"} ) ]


(** [f] applied to the outcomes of the call that return normally; the others are kept *)
let on_return ~f results =
  List.filter_map results ~f:(fun result ->
      (let=* exec_state = result in
       match (exec_state : ExecutionDomain.t) with
       | ContinueProgram astate ->
           let++ astate = f astate in
           ExecutionDomain.ContinueProgram astate
       | _ ->
           Sat (Ok exec_state) )
      |> SatUnsat.sat )


let after_model path location func_args results =
  let threads =
    List.filter_map func_args ~f:(fun {FuncArg.arg_payload; typ; _} ->
        match typ.Typ.desc with
        | Tptr ({desc= Tstruct name; _}, _)
          when Typ.Name.equal name std_thread && not (Typ.is_ptr_to_const typ) ->
            Some (ValueOrigin.value arg_payload)
        | _ ->
            None )
  in
  let forget_all astate =
    List.fold threads ~init:astate ~f:(fun astate thread -> forget path location thread astate)
  in
  if List.is_empty threads then results
  else on_return results ~f:(fun astate -> Sat (Ok (forget_all astate)))


(** Whether the call may run code Pulse does not see, and the arguments that code is given: for a
    member of [std::thread], only a new thread runs code, its callable with its arguments, and
    [join()] waits for that code. *)
let unseen_code callee_pname func_args operation =
  match operation with
  | Some (Construct {joinable= true; _}) ->
      Some (List.drop func_args 1)
  | Some (Finish {waits= true; _}) ->
      Some []
  | Some _ ->
      None
  | None when Option.exists callee_pname ~f:is_thread_member ->
      None
  | None ->
      Some func_args


let arg_value {FuncArg.arg_payload; _} = ValueOrigin.value arg_payload

(** Before a call that may run code Pulse does not see, given [args]: the flags that this code may
    change and that [joinable()] did not read since they were last set are forgotten, so that a
    callee reading them gets an unknown value. Returns what unknown code may keep: the threads
    reachable from a global or from [args], and the [args] that reach a thread or a marked object;
    and the read flags of the threads under [args], to give back after an unknown call has havocked
    them. *)
let protect path location ~args astate =
  let global_threads = threads_reachable astate (global_roots astate) in
  let arg_threads, reached_args =
    List.fold args ~init:([], []) ~f:(fun (threads, reached_args) arg ->
        let threads, reached =
          fold_reachable astate [arg] ~init:(threads, false) ~f:(fun (threads, reached) address ->
              let is_thread = is_thread address astate in
              ( (if is_thread then address :: threads else threads)
              , reached || is_thread || is_marked address astate ) )
        in
        (threads, if reached then arg :: reached_args else reached_args) )
  in
  let arg_threads = List.dedup_and_sort arg_threads ~compare:AbstractValue.compare in
  let kept =
    List.filter_map arg_threads ~f:(fun thread ->
        if is_seen astate thread then
          Option.map (flag_value thread astate) ~f:(fun value -> (thread, value))
        else None )
  in
  let unread = List.filter (global_threads @ arg_threads) ~f:(fun t -> not (is_seen astate t)) in
  let astate =
    if List.is_empty unread then astate
    else
      let untrusted = lazy (untrusted_addresses astate) in
      List.fold unread ~init:astate ~f:(fun astate thread ->
          if
            List.mem global_threads thread ~equal:AbstractValue.equal
            || is_marked thread astate
            || AbstractValue.Set.mem thread (Lazy.force untrusted)
          then forget path location thread astate
          else astate )
  in
  (astate, global_threads @ arg_threads @ reached_args, kept)


let call tenv path location callee_pname func_args ~ret:(ret_id, ret_typ)
    ~(call : AbductiveDomain.t -> NonDisjDomain.t -> call_result) astate non_disj : call_result =
  let operation =
    Option.bind callee_pname ~f:(fun callee_pname -> dispatch () callee_pname func_args)
  in
  let unseen = unseen_code callee_pname func_args operation in
  let watched = Option.is_some operation || may_have_flags astate in
  let astate, exposed, kept =
    match unseen with
    | Some args when watched ->
        protect path location ~args:(List.map args ~f:arg_value) astate
    | _ ->
        (astate, [], [])
  in
  (* after an unknown call: mark what it was given or returned, give back the flags read before *)
  let given_away astate =
    match unseen with
    | None ->
        Ok astate
    | Some args ->
        let given =
          List.filter_map args ~f:(fun ({FuncArg.typ; _} as arg) ->
              if may_reach_thread tenv typ then Some (arg_value arg) else None )
        in
        let returned =
          if may_reach_thread tenv ret_typ then
            PulseOperations.read_id ret_id astate |> Option.map ~f:fst |> Option.to_list
          else []
        in
        let astate =
          List.fold
            (given @ returned @ exposed)
            ~init:astate
            ~f:(fun astate address -> mark path location address astate)
        in
        PulseResult.list_fold kept ~init:astate ~f:(fun astate (thread, value) ->
            let+ astate =
              write_flag path location (thread, ValueHistory.epoch)
                ~value:(value, ValueHistory.epoch) astate
            in
            set_seen path location thread value astate )
  in
  let call_then ?f astate =
    let results, non_disj, call_kind = call astate non_disj in
    let results =
      match call_kind with
      | `UnknownCall ->
          on_return results ~f:(fun astate -> Sat (given_away astate))
      | `KnownCall ->
          results
    in
    let results =
      Option.value_map f ~default:results ~f:(fun f -> on_return results ~f:(f call_kind))
    in
    (results, non_disj, call_kind)
  in
  let call_only astate = call_then astate in
  (* the flag of a thread that unseen code may have changed is not used: a move from it gives an
     unknown value *)
  let read_source astate (address, hist) =
    if is_untrusted astate address then Some (astate, (AbstractValue.mk_fresh (), hist))
    else PulseResult.ok (read_joinable path location (address, hist) astate)
  in
  let set_const ~joinable this ~desc =
    let this = ValueOrigin.addr_hist this in
    call_then astate ~f:(fun _ astate ->
        Sat (write_joinable_const ~joinable path location this ~desc astate) )
  in
  match operation with
  | None ->
      call_only astate
  | Some (Construct {this; joinable; desc}) ->
      set_const ~joinable this ~desc
  | Some (Finish {this; desc; _}) ->
      set_const ~joinable:false this ~desc
  | Some (Keep {this; desc}) -> (
      (* the flag as it is, read or not: the call does not change it *)
      let this = ValueOrigin.addr_hist this in
      let seen = is_seen astate (fst this) in
      match PulseResult.ok (read_joinable path location this astate) with
      | None ->
          call_only astate
      | Some (astate, value) ->
          call_then astate ~f:(fun _ astate ->
              Sat
                (let+ astate = write_joinable path location this ~value ~desc astate in
                 if seen then set_seen path location (fst this) (fst value) astate else astate ) ) )
  | Some (Move {this; other; assign; desc}) -> (
      let this = ValueOrigin.addr_hist this in
      let other = ValueOrigin.addr_hist other in
      match read_source astate other with
      | None ->
          call_only astate
      | Some (astate, value) ->
          call_then astate ~f:(fun call_kind astate ->
              Sat
                (let* astate = write_joinable path location this ~value ~desc astate in
                 let+ astate =
                   write_joinable_const ~joinable:false path location other ~desc astate
                 in
                 match call_kind with
                 | `UnknownCall when assign ->
                     PulseOperations.write_id ret_id
                       (fst this, Hist.add_call path location desc (snd this))
                       astate
                 | _ ->
                     astate ) ) )
  | Some (Swap {this; other; desc}) -> (
      let this = ValueOrigin.addr_hist this in
      let other = ValueOrigin.addr_hist other in
      match read_source astate this with
      | None ->
          call_only astate
      | Some (astate, this_value) -> (
        match read_source astate other with
        | None ->
            call_only astate
        | Some (astate, other_value) ->
            call_then astate ~f:(fun _ astate ->
                Sat
                  (let* astate =
                     write_joinable path location this ~value:other_value ~desc astate
                   in
                   write_joinable path location other ~value:this_value ~desc astate ) ) ) )
  | Some (Joinable _) when Option.exists callee_pname ~f:has_body ->
      call_only astate
  | Some (Joinable {this; desc}) ->
      let this = ValueOrigin.addr_hist this in
      if is_seen astate (fst this) || not (is_untrusted astate (fst this)) then
        (* the value read last time, or the flag of a thread no unseen code may have changed *)
        match PulseResult.ok (read_joinable path location this astate) with
        | None ->
            call_only astate
        | Some (astate, (flag, hist)) ->
            let astate = set_seen path location (fst this) flag astate in
            call_then astate ~f:(fun call_kind astate ->
                match call_kind with
                | `KnownCall ->
                    Sat (Ok astate)
                | `UnknownCall ->
                    Sat
                      (Ok
                         (PulseOperations.write_id ret_id
                            (flag, Hist.add_call path location desc hist)
                            astate ) ) )
      else
        (* the unknown call's own result, kept as the flag so that the next reads give it again *)
        call_then astate ~f:(fun call_kind astate ->
            match (call_kind, PulseOperations.read_id ret_id astate) with
            | `UnknownCall, Some result ->
                Sat
                  (let+ astate = write_flag path location this ~value:result astate in
                   set_seen path location (fst this) (fst result) astate )
            | _ ->
                Sat (Ok astate) )
