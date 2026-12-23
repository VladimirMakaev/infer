(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module AbductiveDomain = PulseAbductiveDomain
module AbstractValue = PulseAbstractValue
module ValueHistory = PulseValueHistory
module ValueOrigin = PulseValueOrigin

(* [forget_unshared_origins ~kept astate], for a state [astate] that implies [kept]: the kept state
   forgets the name of an unwritten value that [astate] does not give to the same cell, and stays the
   same state when there is nothing to forget *)

let proc_name = Procname.from_string_c_fun "forget_origins_test"

(* a state where the program variable [x] holds a cell whose field [f] is an unwritten value; the
   abstract values are fixed so that the states built from it are the same graph *)
let unwritten_field =
  lazy
    (let astate =
       AbductiveDomain.mk_initial (Tenv.create ())
         (ProcAttributes.default (SourceFile.invalid __FILE__) proc_name)
     in
     let x = Var.of_pvar (Pvar.mk (Mangled.from_string "x") proc_name) in
     let cell = AbstractValue.mk_fresh () in
     let field = AbstractValue.mk_fresh () in
     let f = Fieldname.make (Typ.Name.C.from_string "S") "f" in
     let astate =
       AbductiveDomain.Stack.add x (ValueOrigin.unknown (cell, ValueHistory.epoch)) astate
       |> AbductiveDomain.Memory.add_edge PulsePathContext.initial (cell, ValueHistory.epoch)
            (PulseAccess.FieldAccess f) (field, ValueHistory.epoch) Location.dummy
       |> AbductiveDomain.AddressAttributes.uninitialize field PulseAttribute.UninitializedTyp.Value
     in
     (field, astate) )


(* [value] created again as an unwritten [int], with the name [name] if any, as a declaration or an
   allocation names the values it creates. That happens for C-family code only, and another test of
   this library sets the language of the run, hence the language around it. *)
let created ~name value astate =
  let language = Language.get_language () in
  Language.set_language Language.Clang ;
  let astate =
    AbductiveDomain.AddressAttributes.set_uninitialized
      ~name:(fun ~fields:_ -> name)
      (Tenv.create ()) PulsePathContext.initial
      (`Malloc (value, ValueHistory.epoch))
      StdTyp.int Location.dummy astate
  in
  Language.set_language language ;
  astate


let named name =
  let field, astate = Lazy.force unwritten_field in
  match name with None -> astate | Some _ -> created ~name field astate


(* whether the kept state is the same one, and the name it keeps *)
let after_forgetting ~kept astate =
  let field, _ = Lazy.force unwritten_field in
  let kept' = AbductiveDomain.forget_unshared_origins ~kept astate in
  (phys_equal kept kept', AbductiveDomain.AddressAttributes.get_uninitialized_origin field kept')


let is ~same ~name (same', name') =
  Bool.equal same same' && Option.equal (List.equal String.equal) name name'


let%test "the dropped state implies the kept one, names ignored" =
  AbductiveDomain.leq ~lhs:(named (Some ["k2"])) ~rhs:(named (Some ["k1"]))
  && AbductiveDomain.leq ~lhs:(named None) ~rhs:(named (Some ["k1"]))


let%test "the same name on both: nothing to forget" =
  after_forgetting ~kept:(named (Some ["k1"])) (named (Some ["k1"]))
  |> is ~same:true ~name:(Some ["k1"])


let%test "another name on the dropped state: the kept state forgets its name" =
  after_forgetting ~kept:(named (Some ["k1"])) (named (Some ["k2"])) |> is ~same:false ~name:None


let%test "no name on the dropped state: the kept state forgets its name" =
  after_forgetting ~kept:(named (Some ["k1"])) (named None) |> is ~same:false ~name:None


let%test "no name on the kept state: nothing to forget" =
  after_forgetting ~kept:(named None) (named (Some ["k2"])) |> is ~same:true ~name:None


(* only creation names a value: a copy carries the name of its source, a read names nothing *)

let origin value astate = AbductiveDomain.AddressAttributes.get_uninitialized_origin value astate

let same_name name name' = Option.equal (List.equal String.equal) name name'

(* the unwritten field of [x], named [src_name] or not, copied into [dst], which held an unwritten
   value named [dst_name] or none *)
let copied ~src_name ~dst_name =
  let field, _ = Lazy.force unwritten_field in
  let dst = AbstractValue.mk_fresh () in
  let astate =
    named src_name |> created ~name:dst_name dst
    |> AbductiveDomain.AddressAttributes.copy_uninitialized ~src:field ~dst
         PulseAttribute.UninitializedTyp.Value
  in
  (origin field astate, origin dst astate)


let%test "a copy carries the name of its source" =
  let src, dst = copied ~src_name:(Some ["k1"]) ~dst_name:None in
  same_name src (Some ["k1"]) && same_name dst (Some ["k1"])


let%test "a copy of an unnamed value is unnamed, and does not name its source" =
  let src, dst = copied ~src_name:None ~dst_name:(Some ["k2"]) in
  same_name src None && same_name dst None


let%test "a read names nothing" =
  let field, _ = Lazy.force unwritten_field in
  let read astate =
    PulseOperations.reported_uninitialized_value_name PulseAttribute.UninitializedTyp.Value field
      astate
  in
  same_name (read (named None)) None && same_name (read (named (Some ["k1"]))) (Some ["k1"])


let%test "outside the analysis of an instruction, a creation names nothing" =
  same_name (PulseOperations.name_unwritten_value `Malloc ~fields:[]) None
