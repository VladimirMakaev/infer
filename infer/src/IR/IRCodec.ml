(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(** The protobuf capture codec: [IRCodecTypes] plus SIL. *)
open! IStd

include IRCodecTypes

(** {2 SIL} *)

let if_kind_code : Sil.if_kind -> int = function
  | Ik_bexp ->
      0
  | Ik_compexch ->
      1
  | Ik_dowhile ->
      2
  | Ik_for ->
      3
  | Ik_if ->
      4
  | Ik_land_lor ->
      5
  | Ik_while ->
      6
  | Ik_switch ->
      7


let if_kind_of_code : int -> Sil.if_kind = function
  | 0 ->
      Ik_bexp
  | 1 ->
      Ik_compexch
  | 2 ->
      Ik_dowhile
  | 3 ->
      Ik_for
  | 4 ->
      Ik_if
  | 5 ->
      Ik_land_lor
  | 6 ->
      Ik_while
  | 7 ->
      Ik_switch
  | n ->
      malformed "if_kind %d" n


let unop_code : Unop.t -> int = function Neg -> 0 | BNot -> 1 | LNot -> 2

let unop_of_code : int -> Unop.t = function
  | 0 ->
      Neg
  | 1 ->
      BNot
  | 2 ->
      LNot
  | n ->
      malformed "unop %d" n


let ident_kind_code : Ident.Codec.kind_repr -> int = function
  | KNone ->
      0
  | KFootprint ->
      1
  | KNormal ->
      2
  | KPrimed ->
      3


let ident_kind_of_code : int -> Ident.Codec.kind_repr = function
  | 0 ->
      KNone
  | 1 ->
      KFootprint
  | 2 ->
      KNormal
  | 3 ->
      KPrimed
  | n ->
      malformed "ident kind %d" n


let encode_ident_name (n : Ident.name) : PS.ident_name =
  match Ident.Codec.name_to_repr n with
  | Primed ->
      Primed true
  | Normal ->
      Normal true
  | Footprint ->
      Footprint true
  | Spec ->
      Spec true
  | FromString s ->
      From_string s


let encode_ident (id : Ident.t) : PS.ident =
  let {Ident.Codec.kind; name; stamp} = Ident.Codec.to_repr id in
  PS.make_ident
    ~kind:(ix (ident_kind_code kind))
    ~name:(encode_ident_name (Ident.Codec.name_of_repr name))
    ~stamp:(i64 stamp) ()


let encode_pvar enc (pv : Pvar.t) : PS.pvar =
  let {Pvar.Codec.pv_name; pv_kind; pv_tmp_id; pv_is_syntactic} = Pvar.Codec.to_repr pv in
  let pv_kind : PS.pvar_kind =
    match pv_kind with
    | Local_var p ->
        Local_var (encode_procname enc p)
    | Callee_var p ->
        Callee_var (encode_procname enc p)
    | Abduced_retvar (p, loc) ->
        Abduced_retvar
          (PS.make_abduced_retvar ~proc:(encode_procname enc p) ~loc:(encode_location enc loc) ())
    | Abduced_ref_param (p, index, loc) ->
        Abduced_ref_param
          (PS.make_abduced_ref_param ~proc:(encode_procname enc p) ~index:(i64 index)
             ~loc:(encode_location enc loc) () )
    | Global_var
        { translation_unit
        ; template_args
        ; is_constexpr
        ; is_ice
        ; is_pod
        ; is_static_local
        ; is_static_global
        ; is_constant_array
        ; is_const } ->
        Global_var
          (PS.make_global_var
             ?translation_unit:(Option.map translation_unit ~f:(encode_file enc))
             ~template_args:(encode_template_spec enc template_args)
             ~is_constexpr ~is_ice ~is_pod ~is_static_local ~is_static_global ~is_constant_array
             ~is_const () )
    | Seed_var ->
        Seed_var true
  in
  PS.make_pvar ~pv_name:(encode_mangled pv_name) ~pv_kind
    ?pv_tmp_id:(Option.map pv_tmp_id ~f:encode_ident)
    ~pv_is_syntactic ()


let encode_captured_var enc
    (({pvar; typ; capture_mode; captured_from; context_info} [@warning "+missing-record-field-pattern"]) : CapturedVar.t) =
  PS.make_captured_var ~pvar:(encode_pvar enc pvar) ~typ:(encode_typ enc typ)
    ~capture_mode:(ix (capture_mode_code capture_mode))
    ?captured_from:
      (Option.map captured_from ~f:(fun (({loc; is_formal} [@warning "+missing-record-field-pattern"]) : CapturedVar.captured_info) ->
           PS.make_captured_info ~loc:(encode_location enc loc)
             ?is_formal:(Option.map is_formal ~f:(encode_procname enc))
             () ) )
    ?context_info:
      (Option.map context_info
         ~f:(fun
             ( ({is_checked_for_null; is_internal_pointer_of} [@warning "+missing-record-field-pattern"]) :
               CapturedVar.context_info )
           ->
           PS.make_context_info ~is_checked_for_null
             ?is_internal_pointer_of:(Option.map is_internal_pointer_of ~f:(encode_typ enc))
             () ) )
    ()


let binop_code : Binop.t -> int * Typ.ikind option = function
  | PlusA ik ->
      (0, ik)
  | PlusPI ->
      (1, None)
  | MinusA ik ->
      (2, ik)
  | MinusPI ->
      (3, None)
  | MinusPP ->
      (4, None)
  | Mult ik ->
      (5, ik)
  | DivI ->
      (6, None)
  | DivF ->
      (7, None)
  | Mod ->
      (8, None)
  | Shiftlt ->
      (9, None)
  | Shiftrt ->
      (10, None)
  | Lt ->
      (11, None)
  | Gt ->
      (12, None)
  | Le ->
      (13, None)
  | Ge ->
      (14, None)
  | Eq ->
      (15, None)
  | Ne ->
      (16, None)
  | BAnd ->
      (17, None)
  | BXor ->
      (18, None)
  | BOr ->
      (19, None)
  | LAnd ->
      (20, None)
  | LOr ->
      (21, None)


let binop_of_code code (ik : Typ.ikind option) : Binop.t =
  let no_ikind (op : Binop.t) =
    if Option.is_some ik then malformed "binop %d carries an ikind" code ;
    op
  in
  match code with
  | 0 ->
      PlusA ik
  | 1 ->
      no_ikind PlusPI
  | 2 ->
      MinusA ik
  | 3 ->
      no_ikind MinusPI
  | 4 ->
      no_ikind MinusPP
  | 5 ->
      Mult ik
  | 6 ->
      no_ikind DivI
  | 7 ->
      no_ikind DivF
  | 8 ->
      no_ikind Mod
  | 9 ->
      no_ikind Shiftlt
  | 10 ->
      no_ikind Shiftrt
  | 11 ->
      no_ikind Lt
  | 12 ->
      no_ikind Gt
  | 13 ->
      no_ikind Le
  | 14 ->
      no_ikind Ge
  | 15 ->
      no_ikind Eq
  | 16 ->
      no_ikind Ne
  | 17 ->
      no_ikind BAnd
  | 18 ->
      no_ikind BXor
  | 19 ->
      no_ikind BOr
  | 20 ->
      no_ikind LAnd
  | 21 ->
      no_ikind LOr
  | n ->
      malformed "binop %d" n


let subtype_kind_code : Subtype.Codec.kind_repr -> int = function
  | CAST ->
      0
  | INSTOF ->
      1
  | NORMAL ->
      2


let subtype_kind_of_code : int -> Subtype.Codec.kind_repr = function
  | 0 ->
      CAST
  | 1 ->
      INSTOF
  | 2 ->
      NORMAL
  | n ->
      malformed "subtype kind %d" n


let encode_const enc : Const.t -> PS.const = function
  | Cint i ->
      Cint (encode_int_lit i)
  | Cfun p ->
      Cfun (encode_procname enc p)
  | Cstr s ->
      Cstr s
  | Cfloat f ->
      Cfloat (Int64.bits_of_float f)
  | Cclass n ->
      Cclass (encode_ident_name n)


let rec encode_exp enc : Exp.t -> PS.exp = function
  | Var id ->
      Var (encode_ident id)
  | UnOp (op, e, typ) ->
      Unop
        (PS.make_un_op
           ~op:(ix (unop_code op))
           ~arg:(encode_exp enc e)
           ?typ:(Option.map typ ~f:(encode_typ enc))
           () )
  | BinOp (op, e1, e2) ->
      let code, ikind = binop_code op in
      Binop
        (PS.make_bin_op
           ~op:
             (PS.make_binop ~code:(ix code)
                ?ikind:(Option.map ikind ~f:(fun ik -> ix (ikind_code ik)))
                () )
           ~lhs:(encode_exp enc e1) ~rhs:(encode_exp enc e2) () )
  | Exn e ->
      Exn (encode_exp enc e)
  | Closure {name; captured_vars} ->
      Closure
        (PS.make_closure ~name:(encode_procname enc name)
           ~captured_vars:
             (List.map captured_vars ~f:(fun (e, cv) ->
                  PS.make_closure_capture ~exp:(encode_exp enc e) ~var:(encode_captured_var enc cv)
                    () ) )
           () )
  | Const c ->
      Const (encode_const enc c)
  | Cast (typ, e) ->
      Cast (PS.make_cast ~typ:(encode_typ enc typ) ~arg:(encode_exp enc e) ())
  | Lvar pv ->
      Lvar (encode_pvar enc pv)
  | Lfield ({exp; is_implicit}, field, typ) ->
      Lfield
        (PS.make_lfield ~obj:(encode_exp enc exp) ~is_implicit ~field:(encode_fieldname enc field)
           ~typ:(encode_typ enc typ) () )
  | Lindex (e1, e2) ->
      Lindex (PS.make_lindex ~arr:(encode_exp enc e1) ~index:(encode_exp enc e2) ())
  | Sizeof {typ; nbytes; dynamic_length; subtype; nullable} ->
      let subtypes, kind = Subtype.Codec.to_repr subtype in
      let t : PS.subtype_t =
        match subtypes with
        | Exact ->
            Exact true
        | Subtypes names ->
            Subtypes (PS.make_name_list ~names:(List.map names ~f:(encode_name enc)) ())
      in
      Sizeof
        (PS.make_sizeof ~typ:(encode_typ enc typ) ?nbytes:(Option.map nbytes ~f:i64)
           ?dynamic_length:(Option.map dynamic_length ~f:(encode_exp enc))
           ~subtype:(PS.make_subtype ~t ~kind:(ix (subtype_kind_code kind)) ())
           ~nullable () )


let encode_call_flags enc
    ( ( { cf_assign_last_arg
        ; cf_injected_destructor
        ; cf_interface
        ; cf_is_objc_block
        ; cf_is_objc_getter_setter
        ; cf_virtual
        ; cf_return_null_checked
        ; cf_caller_ret_annots }
        [@warning "+missing-record-field-pattern"] ) :
      CallFlags.t ) : PS.call_flags =
  PS.make_call_flags ~cf_assign_last_arg ~cf_injected_destructor ~cf_interface ~cf_is_objc_block
    ~cf_is_objc_getter_setter ~cf_virtual ~cf_return_null_checked
    ~cf_caller_ret_annots:(encode_annot_item enc cf_caller_ret_annots)
    ()


let encode_var enc (v : Var.t) : PS.var =
  match v with
  | LogicalVar id ->
      Logical_var (encode_ident id)
  | ProgramVar pv ->
      Program_var (encode_pvar enc pv)


let try_loc enc try_id loc = PS.make_try_loc ~try_id:(i64 try_id) ~loc:(encode_location enc loc) ()

let encode_instr enc : Sil.instr -> PS.instr = function
  | Load {id; e; typ; loc} ->
      Load
        (PS.make_load ~id:(encode_ident id) ~addr:(encode_exp enc e) ~typ:(encode_typ enc typ)
           ~loc:(encode_location enc loc) () )
  | Store {e1; typ; e2; loc} ->
      Store
        (PS.make_store ~lhs:(encode_exp enc e1) ~typ:(encode_typ enc typ) ~rhs:(encode_exp enc e2)
           ~loc:(encode_location enc loc) () )
  | Prune (e, loc, is_then_branch, if_kind) ->
      Prune
        (PS.make_prune ~cond:(encode_exp enc e) ~loc:(encode_location enc loc) ~is_then_branch
           ~if_kind:(ix (if_kind_code if_kind))
           () )
  | Call ((ret_id, ret_typ), callee, args, loc, flags) ->
      Call
        (PS.make_call ~ret_id:(encode_ident ret_id) ~ret_typ:(encode_typ enc ret_typ)
           ~callee:(encode_exp enc callee)
           ~args:
             (List.map args ~f:(fun (e, t) ->
                  PS.make_call_arg ~exp:(encode_exp enc e) ~typ:(encode_typ enc t) () ) )
           ~loc:(encode_location enc loc) ~flags:(encode_call_flags enc flags) () )
  | Metadata m ->
      let m : PS.metadata =
        match m with
        | Abstract loc ->
            Abstract (encode_location enc loc)
        | CatchEntry {try_id; loc} ->
            Catch_entry (try_loc enc try_id loc)
        | ExitScope (vars, loc) ->
            Exit_scope
              (PS.make_exit_scope
                 ~vars:(List.map vars ~f:(encode_var enc))
                 ~loc:(encode_location enc loc) () )
        | Nullify (pv, loc) ->
            Nullify (PS.make_nullify ~pvar:(encode_pvar enc pv) ~loc:(encode_location enc loc) ())
        | LoopBackEdge {header_id} ->
            Loop_back_edge (i64 header_id)
        | LoopEntry {header_id} ->
            Loop_entry (i64 header_id)
        | LoopExit {header_id} ->
            Loop_exit (i64 header_id)
        | Skip ->
            Skip true
        | TryEntry {try_id; loc} ->
            Try_entry (try_loc enc try_id loc)
        | TryExit {try_id; loc} ->
            Try_exit (try_loc enc try_id loc)
        | VariableLifetimeBegins {pvar; typ; loc; is_cpp_structured_binding} ->
            Variable_lifetime_begins
              (PS.make_variable_lifetime_begins ~pvar:(encode_pvar enc pvar)
                 ~typ:(encode_typ enc typ) ~loc:(encode_location enc loc) ~is_cpp_structured_binding
                 () )
      in
      Metadata m


let decode_procname_list = IRCodecDirect.procname_list

(** SQLite column of procedure names, in either format: protobuf in the capture database when
    capture asks for it *)
module ProcnameList = struct
  type t = Procname.t list

  let serialize db procnames =
    if write_protobuf_to db then (
      let s = encode_procname_list procnames in
      if String.length s >= Config.sqlite_max_blob_size then raise SqliteUtils.DataTooBig ;
      Sqlite3.Data.BLOB s )
    else Procname.SQLiteList.serialize procnames


  let deserialize (data : Sqlite3.Data.t) =
    match data with
    | BLOB s when CaptureFormat.is_protobuf s ->
        decode_procname_list s
    | data ->
        Procname.SQLiteList.deserialize data


  (** [--capture-check-codec] on the procedure names about to be stored in [column] for [key] *)
  let check_codec ~column ~key procnames =
    check_codec ~column ~key
      ~equal:(fun a b -> Int.equal (Stdlib.compare a b) 0)
      ~marshal:(fun l -> deserialize (Procname.SQLiteList.serialize l))
      ~protobuf:(fun l -> deserialize (BLOB (encode_procname_list l)))
      procnames
end
