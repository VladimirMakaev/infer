(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

type if_kind =
  | Ik_bexp
  | Ik_compexch
  | Ik_dowhile
  | Ik_for
  | Ik_if
  | Ik_land_lor
  | Ik_while
  | Ik_switch
  | Ik_switch_exhaustive_fallback
[@@deriving compare, equal, hash, normalize, yojson_of]

let pp_if_kind fmt = function
  | Ik_bexp ->
      F.pp_print_string fmt "boolean exp"
  | Ik_compexch ->
      F.pp_print_string fmt "atomic compare exchange"
  | Ik_dowhile ->
      F.pp_print_string fmt "do while"
  | Ik_for ->
      F.pp_print_string fmt "for loop"
  | Ik_if ->
      F.pp_print_string fmt "if"
  | Ik_land_lor ->
      F.pp_print_string fmt "obtained from && or ||"
  | Ik_while ->
      F.pp_print_string fmt "while"
  | Ik_switch ->
      F.pp_print_string fmt "switch"
  | Ik_switch_exhaustive_fallback ->
      F.pp_print_string fmt "exhaustive switch fallback"


type instr_metadata =
  | Abstract of Location.t
  | CatchEntry of {try_id: int; loc: Location.t}
  | DisabledNonnullAssertion of {pvar: Pvar.t; loc: Location.t}
  | ExitScope of Var.t list * Location.t
  | Nullify of Pvar.t * Location.t
  | LoopBackEdge of {header_id: int}
  | LoopEntry of {header_id: int}
  | LoopExit of {header_id: int}
  | Skip
  | TryEntry of {try_id: int; loc: Location.t}
  | TryExit of {try_id: int; loc: Location.t}
  | UnevaluatedMention of {pvars: Pvar.t list; loc: Location.t}
  | VariableLifetimeBegins of
      {pvar: Pvar.t; typ: Typ.t; loc: Location.t; is_cpp_structured_binding: bool}
[@@deriving compare, equal, hash, normalize]

type ret_var = Ident.t * Typ.t [@@deriving compare, equal, hash, normalize]

type param = Exp.t * Typ.t
[@@deriving compare, equal, hash, normalize]
[@@normalize.hash
  fun ~default ((exp, _) as param) ->
    if Exp.has_int_constant exp then hash_param param else default param]

type instr =
  | Load of {id: Ident.t; e: Exp.t; typ: Typ.t; loc: Location.t}
  | Store of {e1: Exp.t; typ: Typ.t; e2: Exp.t; loc: Location.t}
  | Prune of Exp.t * Location.t * bool * if_kind
  | Call of ret_var * Exp.t * param list * Location.t * CallFlags.t
  | Metadata of instr_metadata
[@@deriving compare, equal, hash, normalize]
[@@normalize.hash
  (* An instruction holding an integer constant keeps its previous hash: integer constants are
     equal by value while their hash also covers signedness and pointerness, so two such equal
     instructions share a representative only when their hashes meet in a bucket, as before. *)
  let legacy =
    let template_name = function
      | Typ.CppClass {template_spec_info= Typ.Template _} ->
          true
      | _ ->
          false
    in
    let rec template_type typ =
      match typ.Typ.desc with
      | Typ.Tstruct name ->
          template_name name
      | Typ.Tptr (elt, _) | Typ.Tarray {elt} ->
          template_type elt
      | _ ->
          false
    in
    let template_proc = function
      | Procname.C {c_template_args= Typ.Template _} ->
          true
      | Procname.ObjC_Cpp {template_args= Typ.Template _} ->
          true
      | Procname.ObjC_Cpp {class_name} ->
          template_name class_name
      | _ ->
          false
    in
    let rec template_exp = function
      | Exp.Const (Const.Cfun pname) ->
          template_proc pname
      | Exp.Lvar pv ->
          Option.exists (Pvar.get_declaring_function pv) ~f:template_proc
      | Exp.Lfield ({exp}, field, typ) ->
          template_name (Fieldname.get_class_name field) || template_type typ || template_exp exp
      | Exp.Cast (typ, exp) | Exp.UnOp (_, exp, Some typ) ->
          template_type typ || template_exp exp
      | Exp.UnOp (_, exp, None) | Exp.Exn exp ->
          template_exp exp
      | Exp.BinOp (_, left, right) | Exp.Lindex (left, right) ->
          template_exp left || template_exp right
      | Exp.Sizeof {typ} ->
          template_type typ
      | Exp.Var _ | Exp.Const _ | Exp.Closure _ ->
          false
    in
    let rec exp_hash = function
      | Exp.Var id ->
          Stdlib.Hashtbl.hash (0, Ident.hash id)
      | Exp.Lvar pv ->
          Stdlib.Hashtbl.hash (1, Pvar.legacy_normalizer_hash pv)
      | Exp.Const (Const.Cfun pname) ->
          Stdlib.Hashtbl.hash (2, Procname.legacy_normalizer_hash pname)
      | Exp.Lfield ({exp; is_implicit}, field, typ) ->
          Stdlib.Hashtbl.hash
            ( 3
            , exp_hash exp
            , Typ.legacy_normalizer_hash_name (Fieldname.get_class_name field)
            , String.hash (Fieldname.get_field_name field)
            , Typ.legacy_normalizer_hash typ
            , is_implicit )
      | Exp.Cast (typ, exp) ->
          Stdlib.Hashtbl.hash (4, Typ.legacy_normalizer_hash typ, exp_hash exp)
      | Exp.Lindex (left, right) ->
          Stdlib.Hashtbl.hash (5, exp_hash left, exp_hash right)
      | exp ->
          Exp.hash exp
    in
    function
    | Load {id; e; typ; loc} when template_type typ || template_exp e ->
        Stdlib.Hashtbl.hash
          (0, Ident.hash id, exp_hash e, Typ.legacy_normalizer_hash typ, Location.hash loc)
    | Store {e1; typ; e2; loc} when template_type typ || template_exp e1 || template_exp e2 ->
        Stdlib.Hashtbl.hash
          (1, exp_hash e1, Typ.legacy_normalizer_hash typ, exp_hash e2, Location.hash loc)
    | Call ((id, ret_typ), callee, args, loc, flags)
      when template_type ret_typ || template_exp callee
           || List.exists args ~f:(fun (exp, typ) -> template_type typ || template_exp exp) ->
        let count, args_digest =
          List.fold args ~init:(0, 0) ~f:(fun (count, digest) (exp, typ) ->
              (count + 1, Stdlib.Hashtbl.hash (digest, exp_hash exp, Typ.legacy_normalizer_hash typ)) )
        in
        Stdlib.Hashtbl.hash
          ( 2
          , Ident.hash id
          , Typ.legacy_normalizer_hash ret_typ
          , exp_hash callee
          , count
          , args_digest
          , Location.hash loc
          , CallFlags.hash flags )
    | instr ->
        hash_instr instr
  in
  let has_int_constant = function
    | Load {e} | Prune (e, _, _, _) ->
        Exp.has_int_constant e
    | Store {e1; e2} ->
        Exp.has_int_constant e1 || Exp.has_int_constant e2
    | Call (_, callee, args, _, _) ->
        Exp.has_int_constant callee
        || List.exists args ~f:(fun (arg, _) -> Exp.has_int_constant arg)
    | Metadata _ ->
        false
  in
  fun ~default instr -> if has_int_constant instr then legacy instr else default instr]

let skip_instr = Metadata Skip

let instr_is_auxiliary = function
  | Load _ | Store _ | Prune _ | Call _ ->
      false
  | Metadata _ ->
      true


let color_wrapper ~f = if Config.print_using_diff then Pp.color_wrapper ~f else f

let pp_exp_typ ~print_types pe pp_typ f (e, t) =
  F.fprintf f "%a:%a" (Exp.pp_diff ~print_types pe) e (pp_typ pe) t


let location_of_instr_metadata = function
  | Abstract loc
  | CatchEntry {loc}
  | DisabledNonnullAssertion {loc}
  | ExitScope (_, loc)
  | Nullify (_, loc)
  | TryEntry {loc}
  | TryExit {loc}
  | UnevaluatedMention {loc}
  | VariableLifetimeBegins {loc} ->
      loc
  | Skip | LoopEntry _ | LoopExit _ | LoopBackEdge _ ->
      Location.dummy


let location_of_instr = function
  | Load {loc} | Store {loc} | Prune (_, loc, _, _) | Call (_, _, _, loc, _) ->
      loc
  | Metadata metadata ->
      location_of_instr_metadata metadata


let exps_of_instr_metadata = function
  | Abstract _ | CatchEntry _ ->
      []
  | ExitScope (vars, _) ->
      List.map ~f:Var.to_exp vars
  | Nullify (pvar, _) ->
      [Exp.Lvar pvar]
  | Skip | LoopEntry _ | LoopExit _ | LoopBackEdge _ | TryEntry _ | TryExit _ ->
      []
  | DisabledNonnullAssertion _ | UnevaluatedMention _ ->
      (* deliberately empty: the variables are named, not used, so a consumer that collects the
         expressions an instruction touches must not see them *)
      []
  | VariableLifetimeBegins {pvar} ->
      [Exp.Lvar pvar]


let exps_of_instr = function
  | Load {id; e} ->
      [Exp.Var id; e]
  | Store {e1; e2} ->
      [e1; e2]
  | Prune (cond, _, _, _) ->
      [cond]
  | Call ((id, _), e, exps, _, _) ->
      let exps = List.map ~f:fst exps in
      e :: Exp.Var id :: exps
  | Metadata metadata ->
      exps_of_instr_metadata metadata


let pp_instr_metadata pe f = function
  | Abstract loc ->
      F.fprintf f "APPLY_ABSTRACTION; [%a]" Location.pp loc
  | CatchEntry {loc} ->
      F.fprintf f "CATCH_ENTRY; [%a]" Location.pp loc
  | DisabledNonnullAssertion {pvar; loc} ->
      F.fprintf f "DISABLED_NONNULL_ASSERTION(%a); [%a]" (Pvar.pp pe) pvar Location.pp loc
  | ExitScope (vars, loc) ->
      F.fprintf f "EXIT_SCOPE(%a); [%a]" (Pp.seq ~sep:"," Var.pp) vars Location.pp loc
  | Nullify (pvar, loc) ->
      F.fprintf f "NULLIFY(%a); [%a]" (Pvar.pp pe) pvar Location.pp loc
  | LoopEntry {header_id} ->
      F.fprintf f "LOOP_ENTRY(header=%d)" header_id
  | LoopExit {header_id} ->
      F.fprintf f "LOOP_EXIT(header=%d)" header_id
  | LoopBackEdge {header_id} ->
      F.fprintf f "LOOP_BACK_EDGE(header=%d)" header_id
  | Skip ->
      F.pp_print_string f "SKIP"
  | TryEntry {loc} ->
      F.fprintf f "TRY_ENTRY; [%a]" Location.pp loc
  | TryExit {loc} ->
      F.fprintf f "TRY_EXIT; [%a]" Location.pp loc
  | UnevaluatedMention {pvars; loc} ->
      F.fprintf f "UNEVALUATED_MENTION(%a); [%a]"
        (Pp.seq ~sep:"," (Pvar.pp pe))
        pvars Location.pp loc
  | VariableLifetimeBegins {pvar; typ; loc; is_cpp_structured_binding} ->
      F.fprintf f "VARIABLE_DECLARED(%a:%a%t); [%a]" Pvar.pp_value pvar (Typ.pp_full pe) typ
        (fun f -> if is_cpp_structured_binding then F.pp_print_string f ", cpp_structured_binding")
        Location.pp loc


let pp_instr ~print_types pe0 f instr =
  let pp_typ = if print_types then Typ.pp_full else Typ.pp in
  color_wrapper pe0 f instr ~f:(fun pe f instr ->
      match instr with
      | Load {id; e; typ; loc} ->
          F.fprintf f "%a=*%a:%a [%a]" Ident.pp id (Exp.pp_diff ~print_types pe) e (pp_typ pe0) typ
            Location.pp loc
      | Store {e1; typ; e2; loc} ->
          F.fprintf f "*%a:%a=%a [%a]" (Exp.pp_diff ~print_types pe) e1 (pp_typ pe0) typ
            (Exp.pp_diff ~print_types pe) e2 Location.pp loc
      | Prune (cond, loc, true_branch, _) ->
          F.fprintf f "PRUNE(%a, %b); [%a]" (Exp.pp_diff ~print_types pe) cond true_branch
            Location.pp loc
      | Call ((id, _), e, arg_ts, loc, cf) ->
          F.fprintf f "%a=" Ident.pp id ;
          F.fprintf f "%a(%a)%a [%a]" (Exp.pp_diff ~print_types pe) e
            (Pp.comma_seq (pp_exp_typ ~print_types pe pp_typ))
            arg_ts CallFlags.pp cf Location.pp loc
      | Metadata metadata ->
          pp_instr_metadata pe0 f metadata )


(** Shorthands to carry expression maps through chained structural equalities below*)
let ( &&* ) (equality, exp_map) f = if equality then f exp_map else (false, exp_map)

let ( &&+ ) acc x = acc &&* Tuple2.create x

(** compare expressions from different procedures without considering loc's, ident's, and pvar's.
    the [exp_map] param gives a mapping of names used in the procedure of [e] to names used in the
    procedure of [e'] *)
let rec exp_equal_structural e e' exp_map =
  let equal_exps_with_map e e' exp_map =
    match Exp.Map.find_opt e exp_map with
    | Some mapped_e ->
        (Exp.equal mapped_e e', exp_map)
    | None ->
        (* assume e and e' equal, enforce by adding to [exp_map] *)
        (true, Exp.Map.add e e' exp_map)
  in
  match ((e : Exp.t), (e' : Exp.t)) with
  | Var _, Var _ ->
      equal_exps_with_map e e' exp_map
  | UnOp (o, e, typ), UnOp (o', e', typ') ->
      (Unop.equal o o', exp_map) &&* exp_equal_structural e e' &&+ [%equal: Typ.t option] typ typ'
  | BinOp (o, l, r), BinOp (o', l', r') ->
      (Binop.equal o o', exp_map) &&* exp_equal_structural l l' &&* exp_equal_structural r r'
  | Cast (t, e), Cast (t', e') ->
      exp_equal_structural e e' exp_map &&+ Typ.equal t t'
  | Lvar _, Lvar _ ->
      equal_exps_with_map e e' exp_map
  | Lfield ({exp= e}, f, t), Lfield ({exp= e'}, f', t') ->
      exp_equal_structural e e' exp_map &&+ (Fieldname.equal f f' && Typ.equal t t')
  | Lindex (e, f), Lindex (e', f') ->
      exp_equal_structural e e' exp_map &&* exp_equal_structural f f'
  | _ ->
      (Exp.equal e e', exp_map)


let exp_typ_equal_structural (e, t) (e', t') exp_map =
  exp_equal_structural e e' exp_map &&+ Typ.equal t t'


(** Compare instructions from different procedures without considering [loc]s, [ident]s, [pvar]s, or
    [try_id]s. The [exp_map] parameter gives a mapping of names used in the first [instr] to those
    used in the second, and the returned [exp_map] includes any additional mappings inferred from
    this comparison. *)
let equal_structural_instr instr instr' exp_map =
  let id_typ_equal_structural (id, typ) (id', typ') exp_map =
    exp_equal_structural (Var id) (Var id') exp_map &&+ Typ.equal typ typ'
  in
  let var_list_equal_structural ids ids' exp_map =
    if Int.equal (List.length ids) (List.length ids') then
      List.fold2_exn
        ~f:(fun acc v v' -> acc &&* exp_equal_structural (Var.to_exp v) (Var.to_exp v'))
        ~init:(true, exp_map) ids ids'
    else (false, exp_map)
  in
  match (instr, instr') with
  | Load {id; e; typ; loc= _}, Load {id= id'; e= e'; typ= typ'; loc= _} ->
      exp_equal_structural (Var id) (Var id') exp_map
      &&* exp_equal_structural e e' &&+ Typ.equal typ typ'
  | Store {e1; typ; e2; loc= _}, Store {e1= e1'; typ= typ'; e2= e2'; loc= _} ->
      (Typ.equal typ typ', exp_map) &&* exp_equal_structural e1 e1' &&* exp_equal_structural e2 e2'
  | Prune (cond, _, true_branch, ik), Prune (cond', _, true_branch', ik') ->
      exp_equal_structural cond cond' exp_map
      &&+ (Bool.equal true_branch true_branch' && equal_if_kind ik ik')
  | Call (ret_id, e, arg_ts, _, cf), Call (ret_id', e', arg_ts', _, cf') ->
      let args_equal_structural args args' exp_map =
        if Int.equal (List.length args) (List.length args') then
          List.fold2_exn
            ~f:(fun acc arg arg' -> acc &&* exp_typ_equal_structural arg arg')
            ~init:(true, exp_map) args args'
        else (false, exp_map)
      in
      id_typ_equal_structural ret_id ret_id' exp_map
      &&* exp_equal_structural e e'
      &&* args_equal_structural arg_ts arg_ts'
      &&+ CallFlags.equal cf cf'
  | Metadata (Nullify (pvar, _)), Metadata (Nullify (pvar', _))
  | Metadata (DisabledNonnullAssertion {pvar}), Metadata (DisabledNonnullAssertion {pvar= pvar'}) ->
      exp_equal_structural (Lvar pvar) (Lvar pvar') exp_map
  | Metadata (Abstract _), Metadata (Abstract _) ->
      (true, exp_map)
  | Metadata (ExitScope (temps, _)), Metadata (ExitScope (temps', _)) ->
      var_list_equal_structural temps temps' exp_map
  | Metadata (UnevaluatedMention {pvars}), Metadata (UnevaluatedMention {pvars= pvars'}) ->
      var_list_equal_structural (List.map pvars ~f:Var.of_pvar) (List.map pvars' ~f:Var.of_pvar)
        exp_map
  | ( Metadata (VariableLifetimeBegins {pvar= pv; typ= t})
    , Metadata (VariableLifetimeBegins {pvar= pv'; typ= t'}) ) ->
      exp_equal_structural (Lvar pv) (Lvar pv') exp_map &&+ Typ.equal t t'
  | Metadata (CatchEntry _), Metadata (CatchEntry _)
  | Metadata (TryEntry _), Metadata (TryEntry _)
  | Metadata (TryExit _), Metadata (TryExit _) ->
      (* ignore [try_id] of exception-handling metadata nodes, just checking for structural equality *)
      (true, exp_map)
  | _ ->
      (equal_instr instr instr', exp_map)
