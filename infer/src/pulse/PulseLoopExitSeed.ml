(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseDomainInterface

let max_extra_iterations = 32

let recovery_work_floor = 2048

let is_seed (_, (path : PathContext.t)) = path.loop_exit_seed

let instrs_of node =
  Instrs.fold (Procdesc.Node.get_instrs node) ~init:[] ~f:(Fn.flip List.cons) |> List.rev


(** {2 Loops that are not recovered}

    Pulse's integers do not wrap around, and some models give a value that is less precise than the
    program's (the contents of [calloc]'s memory, the result of [memcmp] on equal bytes). The extra
    iterations would compute such values, or exit on them, where the program cannot, so a loop doing
    either is left as the iteration bound leaves it. *)

(** unsigned integer kinds and those narrower than [int], whose arithmetic wraps around or is
    truncated when stored *)
let is_wrapping_ikind (ikind : Typ.ikind) =
  Typ.ikind_is_unsigned ikind
  || match ikind with IBool | IChar | ISChar | IUChar | IShort | IUShort -> true | _ -> false


let is_wrapping_typ (typ : Typ.t) =
  match typ.desc with Tint ikind -> is_wrapping_ikind ikind | _ -> false


let rec has_arithmetic (exp : Exp.t) =
  match exp with
  | BinOp ((PlusA _ | MinusA _ | Mult _ | Shiftlt), _, _) | UnOp (Neg, _, _) ->
      true
  | BinOp (_, exp1, exp2) | Lindex (exp1, exp2) ->
      has_arithmetic exp1 || has_arithmetic exp2
  | UnOp (_, exp, _) | Cast (_, exp) | Exn exp | Lfield ({exp}, _, _) ->
      has_arithmetic exp
  | Var _ | Const _ | Lvar _ | Sizeof _ | Closure _ ->
      false


(** arithmetic on a wrapping kind, or converted to one *)
let rec has_wrapping_arithmetic (exp : Exp.t) =
  match exp with
  | BinOp ((PlusA (Some ikind) | MinusA (Some ikind) | Mult (Some ikind)), _, _)
    when is_wrapping_ikind ikind ->
      true
  | UnOp (Neg, _, Some typ) when is_wrapping_typ typ ->
      true
  | Cast (typ, exp) when is_wrapping_typ typ && has_arithmetic exp ->
      true
  | BinOp (_, exp1, exp2) | Lindex (exp1, exp2) ->
      has_wrapping_arithmetic exp1 || has_wrapping_arithmetic exp2
  | UnOp (_, exp, _) | Cast (_, exp) | Exn exp | Lfield ({exp}, _, _) ->
      has_wrapping_arithmetic exp
  | Var _ | Const _ | Lvar _ | Sizeof _ | Closure _ ->
      false


(** the expressions an instruction reads *)
let read_exps (instr : Sil.instr) =
  match instr with
  | Load {e} ->
      [e]
  | Store {e1; e2} ->
      [e1; e2]
  | Prune (condition, _, _, _) ->
      [condition]
  | Call (_, callee, actuals, _, _) ->
      callee :: List.map actuals ~f:fst
  | Metadata _ ->
      []


let computes_wrapping_value (instr : Sil.instr) =
  List.exists (read_exps instr) ~f:has_wrapping_arithmetic
  || match instr with Store {typ; e2} -> is_wrapping_typ typ && has_arithmetic e2 | _ -> false


let is_modelled tenv callee actuals =
  AbstractValue.throwaway_context (fun () ->
      let args =
        List.map actuals ~f:(fun (exp, typ) ->
            { FuncArg.exp
            ; typ
            ; arg_payload= ValueOrigin.unknown (AbstractValue.mk_fresh (), ValueHistory.epoch) } )
      in
      Option.is_some (PulseModels.dispatch tenv callee args) )


(** some instruction of the loop computes a value of a wrapping kind, or reads the result of a call
    that a model handles *)
let loop_computes_imprecise_values tenv loop_nodes =
  let instrs = List.concat_map loop_nodes ~f:instrs_of in
  let read_idents =
    lazy
      (List.fold instrs ~init:Ident.Set.empty ~f:(fun idents instr ->
           List.fold (read_exps instr) ~init:idents ~f:(fun idents exp ->
               Sequence.fold (Exp.free_vars exp) ~init:idents ~f:(Fn.flip Ident.Set.add) ) ) )
  in
  List.exists instrs ~f:(fun (instr : Sil.instr) ->
      computes_wrapping_value instr
      ||
      match instr with
      | Call ((ret, _), Const (Cfun callee), actuals, _, _) ->
          Ident.Set.mem ret (Lazy.force read_idents) && is_modelled tenv callee actuals
      | _ ->
          false )


let is_memory_allocator (allocator : Attribute.allocator) =
  match allocator with
  | CMalloc
  | CustomMalloc _
  | CRealloc
  | CustomRealloc _
  | CppNew
  | CppNewArray
  | ObjCAlloc
  | SwiftAlloc ->
      true
  | JavaResource _ | CSharpResource _ | HackBuilderResource _ | Awaitable | FileDescriptor _ ->
      false


(** memory from an allocation model, whose contents the model may approximate *)
let holds_allocated_memory (astate : AbductiveDomain.t) =
  let post = (astate.post :> BaseDomain.t) in
  BaseAddressAttributes.fold
    (fun _ attrs found ->
      found
      ||
      match Attribute.Attributes.get_allocated_not_freed attrs with
      | Some (allocator, _) ->
          is_memory_allocator allocator
      | None ->
          false )
    post.BaseDomain.attrs false


(** whether a state can carry on, as opposed to having stopped, raised an exception, or being an
    abstract state of the non-termination checker *)
let continues ((exec_state : ExecutionDomain.t), _) =
  match exec_state with
  | ContinueProgram _ ->
      Option.is_none (ExecutionDomain.is_active_loop exec_state)
  | _ ->
      false


(** whether [astate] can enter [target]: its instructions up to its first store or call, that is its
    loads and its conditions, are satisfiable *)
let enters proc_desc path target astate =
  let rec eval astate (instrs : Sil.instr list) =
    match instrs with
    | [] | (Store _ | Call _) :: _ ->
        true
    | Metadata _ :: instrs ->
        eval astate instrs
    | Load {id; e; loc} :: instrs -> (
      match PulseOperations.eval_deref_to_value_origin path loc e astate with
      | SatUnsat.Sat (PulseResult.Ok (astate, value_origin))
      | SatUnsat.Sat (PulseResult.Recoverable ((astate, value_origin), _)) ->
          eval (PulseOperations.write_load_id id value_origin astate) instrs
      | SatUnsat.Sat (PulseResult.FatalError _) | SatUnsat.Unsat _ ->
          false )
    | Prune (condition, loc, _, _) :: instrs ->
        PulseOperations.prune proc_desc path loc ~condition astate
        |> List.exists ~f:(function
          | SatUnsat.Sat (PulseResult.Ok (astate, _))
          | SatUnsat.Sat (PulseResult.Recoverable ((astate, _), _)) ->
              eval astate instrs
          | SatUnsat.Sat (PulseResult.FatalError _) | SatUnsat.Unsat _ ->
              false )
  in
  eval astate (instrs_of target)


let leaves_into proc_desc target ((exec_state : ExecutionDomain.t), path) =
  match exec_state with
  | ContinueProgram astate when continues (exec_state, path) ->
      AbstractValue.throwaway_context (fun () -> enters proc_desc path target astate)
  | _ ->
      false


let leaves {InterproceduralAnalysis.proc_desc} target disjunct =
  leaves_into proc_desc target disjunct


let start {InterproceduralAnalysis.proc_desc; tenv} ~loop_nodes ~exits ~post_of ~rejected =
  let exit_reached () =
    List.exists exits ~f:(fun (source, target) ->
        List.exists (post_of source) ~f:(leaves_into proc_desc target) )
  in
  if
    (not (Language.curr_language_is Clang))
    || List.is_empty exits || exit_reached ()
    || loop_computes_imprecise_values tenv loop_nodes
  then None
  else
    (* the first one of the states that the bound kept out at this iteration, preferably not itself
       computed from a seed: later ones tend to come from the error cases of the calls that split
       states, such as a failed [open] *)
    let rejected = List.rev (Lazy.force rejected) in
    let candidate =
      match List.find rejected ~f:(fun disj -> continues disj && not (is_seed disj)) with
      | Some _ as candidate ->
          candidate
      | None ->
          List.find rejected ~f:continues
    in
    match candidate with
    | Some ((exec_state : ExecutionDomain.t), path) -> (
      match exec_state with
      | ContinueProgram astate when holds_allocated_memory astate ->
          None
      | _ ->
          Some (exec_state, PathContext.set_loop_exit_seed path) )
    | None ->
        None


let continue_with back = List.find (List.rev back) ~f:continues
