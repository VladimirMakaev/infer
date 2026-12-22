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
   are. [joinable()] answers from the flag only when it is an unknown call itself. *)
let joinable_access =
  Access.FieldAccess (Fieldname.make PulseOperations.pulse_model_type "__infer_joinable")


let read_joinable path location this astate =
  let* astate, field = PulseOperations.eval_access path Read location this joinable_access astate in
  PulseOperations.eval_access path Read location field Dereference astate


let write_joinable path location this ~value:(flag, hist) ~desc astate =
  let* astate, field = PulseOperations.eval_access path Read location this joinable_access astate in
  PulseOperations.write_deref path location ~ref:field
    ~obj:(flag, Hist.add_call path location desc hist)
    astate


let write_joinable_const ~joinable path location this ~desc astate =
  let astate, flag =
    PulseArithmetic.absval_of_int astate (if joinable then IntLit.one else IntLit.zero)
  in
  write_joinable path location this ~value:(flag, ValueHistory.epoch) ~desc astate


let has_body callee_pname =
  Option.exists (IRAttributes.load callee_pname) ~f:(fun attrs -> attrs.ProcAttributes.is_defined)


type call_result =
  ExecutionDomain.t AccessResult.t list * NonDisjDomain.t * [`KnownCall | `UnknownCall]

type operation =
  | Construct of {this: ValueOrigin.t; joinable: bool; desc: string}
      (** a constructor other than the move constructor *)
  | Move of {this: ValueOrigin.t; other: ValueOrigin.t; assign: bool; desc: string}
      (** the move constructor, or the move assignment if [assign] *)
  | Swap of {this: ValueOrigin.t; other: ValueOrigin.t; desc: string}
  | Joinable of {this: ValueOrigin.t; desc: string}
  | Finish of {this: ValueOrigin.t; desc: string}  (** [join()] and [detach()] *)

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
      $--> fun this -> Finish {this; desc= "std::thread::join()"} )
    ; ( -"std" &:: "thread" &:: "detach" $ capt_arg_payload
      $--> fun this -> Finish {this; desc= "std::thread::detach()"} ) ]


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


let call path location callee_pname func_args ~ret:(ret_id, _)
    ~(call : AbductiveDomain.t -> NonDisjDomain.t -> call_result) astate non_disj : call_result =
  match
    Option.bind callee_pname ~f:(fun callee_pname ->
        dispatch () callee_pname func_args |> Option.map ~f:(fun op -> (callee_pname, op)) )
  with
  | None ->
      call astate non_disj
  | Some (callee_pname, operation) -> (
      let call_then astate ~f =
        let results, non_disj, call_kind = call astate non_disj in
        (on_return results ~f:(f call_kind), non_disj, call_kind)
      in
      (* flags are read before the call: a body may exchange them itself, and an unknown call
         havocs them *)
      let read astate this = PulseResult.ok (read_joinable path location this astate) in
      let set_const ~joinable this ~desc =
        call_then astate ~f:(fun _ astate ->
            Sat
              (write_joinable_const ~joinable path location (ValueOrigin.addr_hist this) ~desc
                 astate ) )
      in
      match operation with
      | Construct {this; joinable; desc} ->
          set_const ~joinable this ~desc
      | Finish {this; desc} ->
          set_const ~joinable:false this ~desc
      | Move {this; other; assign; desc} -> (
          let this = ValueOrigin.addr_hist this in
          let other = ValueOrigin.addr_hist other in
          match read astate other with
          | None ->
              call astate non_disj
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
      | Swap {this; other; desc} -> (
          let this = ValueOrigin.addr_hist this in
          let other = ValueOrigin.addr_hist other in
          match read astate this with
          | None ->
              call astate non_disj
          | Some (astate, this_value) -> (
            match read astate other with
            | None ->
                call astate non_disj
            | Some (astate, other_value) ->
                call_then astate ~f:(fun _ astate ->
                    Sat
                      (let* astate =
                         write_joinable path location this ~value:other_value ~desc astate
                       in
                       write_joinable path location other ~value:this_value ~desc astate ) ) ) )
      | Joinable {this; desc} -> (
          let this = ValueOrigin.addr_hist this in
          match if has_body callee_pname then None else read astate this with
          | None ->
              call astate non_disj
          | Some (astate, (flag, hist)) ->
              (* one Boolean, [flag != 0], rather than a split on the flag: the caller tests it
                 only if it needs to *)
              call_then astate ~f:(fun call_kind astate ->
                  match call_kind with
                  | `KnownCall ->
                      Sat (Ok astate)
                  | `UnknownCall ->
                      let++ astate, result =
                        PulseArithmetic.eval_binop (AbstractValue.mk_fresh ()) Binop.Ne
                          (PulseArithmetic.AbstractValueOperand flag)
                          (PulseArithmetic.ConstOperand (Const.Cint IntLit.zero)) astate
                      in
                      PulseOperations.write_id ret_id
                        (result, Hist.add_call path location desc hist)
                        astate ) ) )
