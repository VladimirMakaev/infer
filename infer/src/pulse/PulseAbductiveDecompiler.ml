(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module AbductiveDomain = PulseAbductiveDomain
module AbstractValue = PulseAbstractValue
module CallEvent = PulseCallEvent
module Decompiler = PulseDecompiler
module DecompilerExpr = PulseDecompilerExpr
module ValueHistory = PulseValueHistory
module ValueOrigin = PulseValueOrigin

let add_call_source v call actuals astate =
  AbductiveDomain.map_decompiler astate ~f:(fun decompiler ->
      Decompiler.add_call_source v call actuals decompiler )


(* The decompiler keeps one expression per value, and every zero of a path is one value: the null
   of a model's null case, equal to 0, is looked up under whichever zero represents them all, and
   naming that one after the call would rename every other zero of the path too. So the null is
   named by the history the model leaves on the identifier the call returns into, which no other
   value has: a dereference or an argument that reads the identifier sees exactly that history. *)
let binding_history id astate =
  AbductiveDomain.Stack.find_opt (Var.of_id id) astate |> Option.map ~f:ValueOrigin.hist


let call_line_key callee (location : Location.t) =
  F.asprintf "%a:%d:%s" SourceFile.pp location.file location.line (Procname.get_method callee)


(* how many calls the procedure makes to each callee name on each source line *)
let count_calls_by_line proc_desc =
  Procdesc.fold_instrs proc_desc ~init:IString.Map.empty ~f:(fun counts _node (instr : Sil.instr) ->
      match instr with
      | Call (_, Const (Cfun callee), _, location, _) ->
          IString.Map.update (call_line_key callee location)
            (fun n -> Some (1 + Option.value n ~default:0))
            counts
      | _ ->
          counts )


let calls_by_line_cache : (Procdesc.t * int IString.Map.t) option Domain.DLS.key =
  Domain.DLS.new_key (fun () -> None)


(* A null message names the line its null comes from, not the column, so two calls with the same
   name on one line would give their nulls the same message, and reports that read the same at one
   place are one report: a null of another call, or of another path, would lose its report or take
   over its identity. Such a null keeps the message it had. *)
let is_nameable_call proc_desc callee location =
  (* a builtin standing for an operator, e.g. [__placement_new] for [new (std::nothrow) T], has no
     name the source would recognise *)
  (not
     (BuiltinDecl.is_declared callee && String.is_prefix (Procname.get_method callee) ~prefix:"__") )
  &&
  let counts =
    match Domain.DLS.get calls_by_line_cache with
    | Some (cached, counts) when phys_equal cached proc_desc ->
        counts
    | _ ->
        let counts = count_calls_by_line proc_desc in
        Domain.DLS.set calls_by_line_cache (Some (proc_desc, counts)) ;
        counts
  in
  match IString.Map.find_opt (call_line_key callee location) counts with
  | Some n ->
      Int.equal n 1
  | None ->
      (* not a direct call of this procedure: nothing to count the others against *)
      false


let add_null_case_with proc_desc ~callee ~location id astate ~f =
  if is_nameable_call proc_desc callee location then
    Option.value_map (binding_history id astate) ~default:astate ~f:(fun hist ->
        AbductiveDomain.map_decompiler astate ~f:(f hist) )
  else astate


let add_null_case_source proc_desc ~callee ~location id ~src astate =
  add_null_case_with proc_desc ~callee ~location id astate ~f:(fun hist decompiler ->
      Decompiler.add_null_case_of hist ~src decompiler )


let add_null_case_expr proc_desc ~callee ~location id source_expr astate =
  add_null_case_with proc_desc ~callee ~location id astate ~f:(fun hist decompiler ->
      Decompiler.add_null_case hist source_expr decompiler )


let find_null_case addr_hist {AbductiveDomain.decompiler} =
  Decompiler.find_null_case addr_hist decompiler


let find v {AbductiveDomain.decompiler} = Decompiler.find v decompiler

(* The decompiler holds one expression per abstract value, so expressions that evaluate to the same
   value share an entry and the last one recorded wins. Every zero of a path is one value, so an
   unrelated zero, a container's size among them, can end up holding the name of a null pointer. A
   value loaded from memory still knows which cell it came from, and that origin is kept per
   variable rather than per value, so it survives: name the cell the value was loaded from. *)
let find_from_origin value_origin astate =
  let of_origin (origin : ValueOrigin.t) =
    match origin with
    | InMemory {src= src, _; access; dest= dest, _} ->
        Decompiler.find_access dest access ~src astate.AbductiveDomain.decompiler
    | OnStack _ | Unknown _ ->
        None
  in
  let expr =
    match (value_origin : ValueOrigin.t) with
    | OnStack {var; addr_hist= v, _} ->
        (* reading a temporary rewraps its origin as the temporary's own; the load that bound it
           left the richer origin on the stack *)
        AbductiveDomain.Stack.find_opt var astate
        |> Option.filter ~f:(fun origin -> AbstractValue.equal (ValueOrigin.value origin) v)
        |> Option.bind ~f:of_origin
    | InMemory _ | Unknown _ ->
        of_origin value_origin
  in
  Option.value_or_thunk expr ~default:(fun () -> find (ValueOrigin.value value_origin) astate)


let rec find_call_argument exp ((address, _) as addr_hist) astate =
  match (exp : Exp.t) with
  | Var id ->
      find_from_origin (ValueOrigin.OnStack {var= Var.of_id id; addr_hist}) astate
  | Lvar pvar ->
      DecompilerExpr.SourceExpr ((PVar pvar, []), Some address)
  | Cast (_, exp) ->
      find_call_argument exp addr_hist astate
  | Const _ ->
      DecompilerExpr.Unknown (Some address)
  | _ ->
      find address astate


let add_iterator_source v call ~src ~is_reference_receiver astate =
  AbductiveDomain.map_decompiler astate ~f:(fun decompiler ->
      Decompiler.add_iterator_source v call ~src ~is_reference_receiver decompiler )
