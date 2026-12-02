(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open IRCodecDirect

(** Hand-written decoder of the SIL part of the capture schema (capture_sil.proto), straight into
    Infer's values; see {!IRCodecDirect} for the reader and its validation rules. A separate module
    because {!Tenv} uses {!IRCodecDirect} and the SIL modules depend on {!Tenv}. *)

let ident_name c : Ident.name =
  nested c (fun c ->
      one_case c ~what:"ident name" (fun key : Ident.Codec.name_repr ->
          match key with
          | 8 ->
              ignore (bool c) ;
              Primed
          | 16 ->
              ignore (bool c) ;
              Normal
          | 24 ->
              ignore (bool c) ;
              Footprint
          | 32 ->
              ignore (bool c) ;
              Spec
          | 42 ->
              FromString (string c)
          | key ->
              unknown_case ~what:"ident name" key ) )
  |> Ident.Codec.name_of_repr


let ident c : Ident.t =
  let kind = ref 0 and name_ = ref None and stamp = ref 0 in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_var 1) then kind := uint c
          else if Int.equal key (k_len 2) then name_ := Some (ident_name c)
          else if Int.equal key (k_var 3) then stamp := sint c
          else other c ~what:"ident" ~max_field:3 key ) ) ;
  Ident.Codec.of_repr
    { kind= IRCodec.ident_kind_of_code !kind
    ; name= Ident.Codec.name_to_repr (required "ident name" !name_)
    ; stamp= !stamp }


let global_var d c : Pvar.Codec.kind_repr =
  let tu = ref None
  and targs = ref None
  and b =
    Array.create ~len:10 false
    (* fields 3..9 *)
  in
  nested c (fun c ->
      iter_fields c (fun key ->
          let f = key lsr 3 in
          if Int.equal key (k_var 1) then tu := Some (uint c)
          else if Int.equal key (k_len 2) then targs := Some (template_spec d c)
          else if f >= 3 && f <= 9 && Int.equal (key land 7) wt_varint then b.(f) <- bool c
          else other c ~what:"global variable" ~max_field:9 key ) ) ;
  Global_var
    { translation_unit= Option.map !tu ~f:(file d)
    ; template_args= required "global template args" !targs
    ; is_constexpr= b.(3)
    ; is_ice= b.(4)
    ; is_pod= b.(5)
    ; is_static_local= b.(6)
    ; is_static_global= b.(7)
    ; is_constant_array= b.(8)
    ; is_const= b.(9) }


let pvar_kind d c : Pvar.Codec.kind_repr =
  nested c (fun c ->
      one_case c ~what:"pvar kind" (fun key : Pvar.Codec.kind_repr ->
          match key with
          | 8 ->
              Local_var (procname d (uint c))
          | 16 ->
              Callee_var (procname d (uint c))
          | 26 ->
              let p = ref 0 and loc = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_var 1) then p := uint c
                      else if Int.equal key (k_len 2) then loc := Some (location d c)
                      else other c ~what:"abduced retvar" ~max_field:2 key ) ) ;
              Abduced_retvar (procname d !p, required "pvar location" !loc)
          | 34 ->
              let p = ref 0 and index = ref 0 and loc = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_var 1) then p := uint c
                      else if Int.equal key (k_var 2) then index := sint c
                      else if Int.equal key (k_len 3) then loc := Some (location d c)
                      else other c ~what:"abduced ref param" ~max_field:3 key ) ) ;
              Abduced_ref_param (procname d !p, !index, required "pvar location" !loc)
          | 42 ->
              global_var d c
          | 48 ->
              ignore (bool c) ;
              Seed_var
          | key ->
              unknown_case ~what:"pvar kind" key ) )


let pvar d c : Pvar.t =
  let hash = ref 0
  and pv_name = ref None
  and kind = ref None
  and tmp = ref None
  and syn = ref false in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_var 1) then hash := sint c
          else if Int.equal key (k_len 2) then pv_name := Some (mangled c)
          else if Int.equal key (k_len 3) then kind := Some (pvar_kind d c)
          else if Int.equal key (k_len 4) then tmp := Some (ident c)
          else if Int.equal key (k_var 5) then syn := bool c
          else other c ~what:"pvar" ~max_field:5 key ) ) ;
  Pvar.Codec.of_repr
    { pv_hash= !hash
    ; pv_name= required "pvar name" !pv_name
    ; pv_kind= required "pvar kind" !kind
    ; pv_tmp_id= !tmp
    ; pv_is_syntactic= !syn }


let captured_var d c : CapturedVar.t =
  let pv = ref None and t = ref 0 and mode = ref 0 and from = ref None and ctx = ref None in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then pv := Some (pvar d c)
          else if Int.equal key (k_var 2) then t := uint c
          else if Int.equal key (k_var 3) then mode := uint c
          else if Int.equal key (k_len 4) then (
            let loc = ref None and is_formal = ref None in
            nested c (fun c ->
                iter_fields c (fun key ->
                    if Int.equal key (k_len 1) then loc := Some (location d c)
                    else if Int.equal key (k_var 2) then is_formal := Some (uint c)
                    else other c ~what:"captured info" ~max_field:2 key ) ) ;
            from :=
              Some
                ( { loc= required "captured location" !loc
                  ; is_formal= Option.map !is_formal ~f:(procname d) }
                  : CapturedVar.captured_info ) )
          else if Int.equal key (k_len 5) then (
            let checked = ref false and ip = ref None in
            nested c (fun c ->
                iter_fields c (fun key ->
                    if Int.equal key (k_var 1) then checked := bool c
                    else if Int.equal key (k_var 2) then ip := Some (uint c)
                    else other c ~what:"context info" ~max_field:2 key ) ) ;
            ctx :=
              Some
                ( {is_checked_for_null= !checked; is_internal_pointer_of= Option.map !ip ~f:(typ d)}
                  : CapturedVar.context_info ) )
          else other c ~what:"captured var" ~max_field:5 key ) ) ;
  { pvar= required "captured pvar" !pv
  ; typ= typ d !t
  ; capture_mode= IRCodecTypes.capture_mode_of_code !mode
  ; captured_from= !from
  ; context_info= !ctx }


let fixed64 c =
  if 8 > c.lim - c.pos then malformed "truncated fixed64" ;
  let v = ref 0L in
  for i = 7 downto 0 do
    let b = Int64.of_int (Char.to_int (String.unsafe_get c.s (c.pos + i))) in
    v := Int64.bit_or (Int64.shift_left !v 8) b
  done ;
  c.pos <- c.pos + 8 ;
  !v


let const d c : Const.t =
  nested c (fun c ->
      one_case c ~what:"constant" (fun key : Const.t ->
          match key with
          | 10 ->
              Cint (int_lit c)
          | 16 ->
              Cfun (procname d (uint c))
          | 26 ->
              Cstr (string c)
          | 33 (* 4, fixed64 *) ->
              Cfloat (Int64.float_of_bits (fixed64 c))
          | 42 ->
              Cclass (ident_name c)
          | key ->
              unknown_case ~what:"constant" key ) )


let rec exp d c : Exp.t =
  nested c (fun c ->
      one_case c ~what:"expression" (fun key : Exp.t ->
          match key with
          | 10 ->
              Var (ident c)
          | 18 ->
              let op = ref 0 and arg = ref None and t = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_var 1) then op := uint c
                      else if Int.equal key (k_len 2) then arg := Some (exp d c)
                      else if Int.equal key (k_var 3) then t := Some (uint c)
                      else other c ~what:"unary operation" ~max_field:3 key ) ) ;
              UnOp (IRCodec.unop_of_code !op, required "expression" !arg, Option.map !t ~f:(typ d))
          | 26 ->
              let code = ref 0 and ik = ref None and lhs = ref None and rhs = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_len 1) then
                        nested c (fun c ->
                            iter_fields c (fun key ->
                                if Int.equal key (k_var 1) then code := uint c
                                else if Int.equal key (k_var 2) then ik := Some (uint c)
                                else other c ~what:"binop" ~max_field:2 key ) )
                      else if Int.equal key (k_len 2) then lhs := Some (exp d c)
                      else if Int.equal key (k_len 3) then rhs := Some (exp d c)
                      else other c ~what:"binary operation" ~max_field:3 key ) ) ;
              BinOp
                ( IRCodec.binop_of_code !code (Option.map !ik ~f:IRCodecTypes.ikind_of_code)
                , required "expression" !lhs
                , required "expression" !rhs )
          | 34 ->
              Exn (exp d c)
          | 42 ->
              let p = ref 0 and caps = ref [] in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_var 1) then p := uint c
                      else if Int.equal key (k_len 2) then (
                        let e = ref None and v = ref None in
                        nested c (fun c ->
                            iter_fields c (fun key ->
                                if Int.equal key (k_len 1) then e := Some (exp d c)
                                else if Int.equal key (k_len 2) then v := Some (captured_var d c)
                                else other c ~what:"closure capture" ~max_field:2 key ) ) ;
                        caps :=
                          (required "expression" !e, required "closure captured var" !v) :: !caps )
                      else other c ~what:"closure" ~max_field:2 key ) ) ;
              Closure {name= procname d !p; captured_vars= List.rev !caps}
          | 50 ->
              Const (const d c)
          | 58 ->
              let t = ref 0 and arg = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_var 1) then t := uint c
                      else if Int.equal key (k_len 2) then arg := Some (exp d c)
                      else other c ~what:"cast" ~max_field:2 key ) ) ;
              Cast (typ d !t, required "expression" !arg)
          | 66 ->
              Lvar (pvar d c)
          | 74 ->
              let obj = ref None and implicit = ref false and field = ref None and t = ref 0 in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_len 1) then obj := Some (exp d c)
                      else if Int.equal key (k_var 2) then implicit := bool c
                      else if Int.equal key (k_len 3) then field := Some (fieldname d c)
                      else if Int.equal key (k_var 4) then t := uint c
                      else other c ~what:"field access" ~max_field:4 key ) ) ;
              Lfield
                ( {exp= required "expression" !obj; is_implicit= !implicit}
                , required "field name" !field
                , typ d !t )
          | 82 ->
              let arr = ref None and index = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_len 1) then arr := Some (exp d c)
                      else if Int.equal key (k_len 2) then index := Some (exp d c)
                      else other c ~what:"index access" ~max_field:2 key ) ) ;
              Lindex (required "expression" !arr, required "expression" !index)
          | 90 ->
              sizeof d c
          | key ->
              unknown_case ~what:"expression" key ) )


and sizeof d c : Exp.t =
  let t = ref 0
  and nbytes = ref None
  and dyn = ref None
  and sub = ref None
  and nullable = ref false in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_var 1) then t := uint c
          else if Int.equal key (k_var 2) then nbytes := Some (sint c)
          else if Int.equal key (k_len 3) then dyn := Some (exp d c)
          else if Int.equal key (k_len 4) then (
            let st = ref None and kind = ref 0 in
            nested c (fun c ->
                iter_fields c (fun key ->
                    if Int.equal key (k_len 1) then
                      st :=
                        Some
                          (nested c (fun c ->
                               one_case c ~what:"sizeof subtypes"
                                 (fun key : Subtype.Codec.subtypes_repr ->
                                   match key with
                                   | 8 ->
                                       ignore (bool c) ;
                                       Exact
                                   | 18 ->
                                       let names = ref [] in
                                       nested c (fun c ->
                                           iter_fields c (fun key ->
                                               if Int.equal (key lsr 3) 1 then
                                                 names := rev_varints c key !names ~read:uint
                                               else other c ~what:"name list" ~max_field:1 key ) ) ;
                                       Subtypes (List.rev_map !names ~f:(name d))
                                   | key ->
                                       unknown_case ~what:"sizeof subtypes" key ) ) )
                    else if Int.equal key (k_var 2) then kind := uint c
                    else other c ~what:"subtype" ~max_field:2 key ) ) ;
            sub :=
              Some
                (Subtype.Codec.of_repr
                   (required "sizeof subtypes" !st, IRCodec.subtype_kind_of_code !kind) ) )
          else if Int.equal key (k_var 5) then nullable := bool c
          else other c ~what:"sizeof" ~max_field:5 key ) ) ;
  Sizeof
    { typ= typ d !t
    ; nbytes= !nbytes
    ; dynamic_length= !dyn
    ; subtype= required "sizeof subtype" !sub
    ; nullable= !nullable }


let call_flags d c : CallFlags.t =
  let b = Array.create ~len:8 false and annots = ref None in
  nested c (fun c ->
      iter_fields c (fun key ->
          let f = key lsr 3 in
          if f >= 1 && f <= 7 && Int.equal (key land 7) wt_varint then b.(f) <- bool c
          else if Int.equal key (k_len 8) then annots := Some (annot_item d c)
          else other c ~what:"call flags" ~max_field:8 key ) ) ;
  { cf_assign_last_arg= b.(1)
  ; cf_injected_destructor= b.(2)
  ; cf_interface= b.(3)
  ; cf_is_objc_block= b.(4)
  ; cf_is_objc_getter_setter= b.(5)
  ; cf_virtual= b.(6)
  ; cf_return_null_checked= b.(7)
  ; cf_caller_ret_annots= required "annotation item" !annots }


let var d c : Var.t =
  nested c (fun c ->
      one_case c ~what:"variable" (fun key : Var.t ->
          match key with
          | 10 ->
              Var.of_id (ident c)
          | 18 ->
              Var.of_pvar (pvar d c)
          | key ->
              unknown_case ~what:"variable" key ) )


let try_loc d c ~what =
  let id = ref 0 and loc = ref None in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_var 1) then id := sint c
          else if Int.equal key (k_len 2) then loc := Some (location d c)
          else other c ~what ~max_field:2 key ) ) ;
  (!id, required what !loc)


let metadata d c : Sil.instr_metadata =
  nested c (fun c ->
      one_case c ~what:"metadata" (fun key : Sil.instr_metadata ->
          match key with
          | 10 ->
              Abstract (location d c)
          | 18 ->
              let try_id, loc = try_loc d c ~what:"catch location" in
              CatchEntry {try_id; loc}
          | 26 ->
              let vars = ref [] and loc = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_len 1) then vars := var d c :: !vars
                      else if Int.equal key (k_len 2) then loc := Some (location d c)
                      else other c ~what:"exit scope" ~max_field:2 key ) ) ;
              ExitScope (List.rev !vars, required "exit scope location" !loc)
          | 34 ->
              let pv = ref None and loc = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_len 1) then pv := Some (pvar d c)
                      else if Int.equal key (k_len 2) then loc := Some (location d c)
                      else other c ~what:"nullify" ~max_field:2 key ) ) ;
              Nullify (required "nullify pvar" !pv, required "nullify location" !loc)
          | 40 ->
              LoopBackEdge {header_id= sint c}
          | 48 ->
              LoopEntry {header_id= sint c}
          | 56 ->
              LoopExit {header_id= sint c}
          | 64 ->
              ignore (bool c) ;
              Skip
          | 74 ->
              let try_id, loc = try_loc d c ~what:"try location" in
              TryEntry {try_id; loc}
          | 82 ->
              let try_id, loc = try_loc d c ~what:"try location" in
              TryExit {try_id; loc}
          | 90 ->
              let pv = ref None and t = ref 0 and loc = ref None and sb = ref false in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_len 1) then pv := Some (pvar d c)
                      else if Int.equal key (k_var 2) then t := uint c
                      else if Int.equal key (k_len 3) then loc := Some (location d c)
                      else if Int.equal key (k_var 4) then sb := bool c
                      else other c ~what:"variable lifetime" ~max_field:4 key ) ) ;
              VariableLifetimeBegins
                { pvar= required "lifetime pvar" !pv
                ; typ= typ d !t
                ; loc= required "lifetime location" !loc
                ; is_cpp_structured_binding= !sb }
          | key ->
              unknown_case ~what:"metadata" key ) )


let instr d c : Sil.instr =
  nested c (fun c ->
      one_case c ~what:"instruction" (fun key : Sil.instr ->
          match key with
          | 10 ->
              let id = ref None and addr = ref None and t = ref 0 and loc = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_len 1) then id := Some (ident c)
                      else if Int.equal key (k_len 2) then addr := Some (exp d c)
                      else if Int.equal key (k_var 3) then t := uint c
                      else if Int.equal key (k_len 4) then loc := Some (location d c)
                      else other c ~what:"load" ~max_field:4 key ) ) ;
              Load
                { id= required "load ident" !id
                ; e= required "expression" !addr
                ; typ= typ d !t
                ; loc= required "load location" !loc }
          | 18 ->
              let lhs = ref None and t = ref 0 and rhs = ref None and loc = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_len 1) then lhs := Some (exp d c)
                      else if Int.equal key (k_var 2) then t := uint c
                      else if Int.equal key (k_len 3) then rhs := Some (exp d c)
                      else if Int.equal key (k_len 4) then loc := Some (location d c)
                      else other c ~what:"store" ~max_field:4 key ) ) ;
              Store
                { e1= required "expression" !lhs
                ; typ= typ d !t
                ; e2= required "expression" !rhs
                ; loc= required "store location" !loc }
          | 26 ->
              let cond = ref None and loc = ref None and then_ = ref false and ik = ref 0 in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_len 1) then cond := Some (exp d c)
                      else if Int.equal key (k_len 2) then loc := Some (location d c)
                      else if Int.equal key (k_var 3) then then_ := bool c
                      else if Int.equal key (k_var 4) then ik := uint c
                      else other c ~what:"prune" ~max_field:4 key ) ) ;
              Prune
                ( required "expression" !cond
                , required "prune location" !loc
                , !then_
                , IRCodec.if_kind_of_code !ik )
          | 34 ->
              let ret_id = ref None
              and ret_t = ref 0
              and callee = ref None
              and args = ref []
              and loc = ref None
              and flags = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_len 1) then ret_id := Some (ident c)
                      else if Int.equal key (k_var 2) then ret_t := uint c
                      else if Int.equal key (k_len 3) then callee := Some (exp d c)
                      else if Int.equal key (k_len 4) then (
                        let e = ref None and t = ref 0 in
                        nested c (fun c ->
                            iter_fields c (fun key ->
                                if Int.equal key (k_len 1) then e := Some (exp d c)
                                else if Int.equal key (k_var 2) then t := uint c
                                else other c ~what:"call argument" ~max_field:2 key ) ) ;
                        args := (required "expression" !e, typ d !t) :: !args )
                      else if Int.equal key (k_len 5) then loc := Some (location d c)
                      else if Int.equal key (k_len 6) then flags := Some (call_flags d c)
                      else other c ~what:"call" ~max_field:6 key ) ) ;
              Call
                ( (required "call return ident" !ret_id, typ d !ret_t)
                , required "expression" !callee
                , List.rev !args
                , required "call location" !loc
                , required "call flags" !flags )
          | 42 ->
              Metadata (metadata d c)
          | key ->
              unknown_case ~what:"instruction" key ) )
