(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging
module F = Format

(** data type for the control flow graph *)
type t = Procdesc.t Procname.Hash.t

let create () = Procname.Hash.create 16

let get_sorted_procs cfg =
  let compare_proc_desc_by_proc_name pdesc1 pdesc2 =
    Procname.compare (Procdesc.get_proc_name pdesc1) (Procdesc.get_proc_name pdesc2)
  in
  Procname.Hash.fold (fun _ pdesc acc -> pdesc :: acc) cfg []
  |> List.sort ~compare:compare_proc_desc_by_proc_name


let get_all_defined_proc_names cfg =
  let procs = ref [] in
  let f pname pdesc = if Procdesc.is_defined pdesc then procs := pname :: !procs in
  Procname.Hash.iter f cfg ;
  !procs


let create_proc_desc cfg (proc_attributes : ProcAttributes.t) =
  let pdesc = Procdesc.from_proc_attributes proc_attributes in
  let pname = proc_attributes.proc_name in
  if Procname.Hash.mem cfg pname then
    L.die InternalError "Creating two procdescs for the same procname." ;
  Procname.Hash.add cfg pname pdesc ;
  pdesc


let iter_sorted cfg ~f = get_sorted_procs cfg |> List.iter ~f

let fold_sorted cfg ~init ~f = get_sorted_procs cfg |> List.fold ~init ~f

(* [Typ.Name.CFunction] and [Typ.Name.ObjcBlock] are the dynamic types Pulse gives the closure of a
   C function and of an Objective-C block ([PulseOperations.record_closure], at analysis time): no
   frontend builds them, so no captured procedure has them, and the Textual round trip does not
   carry them. [store] counts the captured procedures that have one, in Textual mode only. *)
let has_closure_type pdesc =
  let rec in_typ (typ : Typ.t) =
    match typ.desc with
    | Tstruct name ->
        in_name name
    | Tptr (typ, _) | Tarray {elt= typ} ->
        in_typ typ
    | Tfun (Some {params_type; return_type}) ->
        List.exists params_type ~f:in_typ || in_typ return_type
    | Tint _ | Tfloat _ | Tvoid | Tfun None | TVar _ ->
        false
  and in_name (name : Typ.Name.t) =
    match name with
    | CFunction _ | ObjcBlock _ ->
        true
    | CppClass {template_spec_info= Template {args}} ->
        List.exists args ~f:(fun (arg : Typ.template_arg) ->
            match arg with
            | TType typ | TStructuralValue {typ} ->
                in_typ typ
            | TInt _ | TNull | TNullPtr | TOpaque ->
                false )
    | _ ->
        false
  in
  let rec in_exp (exp : Exp.t) =
    match exp with
    | Cast (typ, e) ->
        in_typ typ || in_exp e
    | Sizeof {typ; dynamic_length} ->
        in_typ typ || Option.exists dynamic_length ~f:in_exp
    | Lfield ({exp}, _, typ) ->
        in_typ typ || in_exp exp
    | UnOp (_, e, typ) ->
        Option.exists typ ~f:in_typ || in_exp e
    | BinOp (_, e1, e2) | Lindex (e1, e2) ->
        in_exp e1 || in_exp e2
    | Exn e ->
        in_exp e
    | Closure {captured_vars} ->
        List.exists captured_vars ~f:(fun (exp, ({typ} : CapturedVar.t)) ->
            in_typ typ || in_exp exp )
    | Var _ | Const _ | Lvar _ ->
        false
  in
  let in_instr (instr : Sil.instr) =
    match instr with
    | Load {e; typ} ->
        in_typ typ || in_exp e
    | Store {e1; typ; e2} ->
        in_typ typ || in_exp e1 || in_exp e2
    | Prune (e, _, _, _) ->
        in_exp e
    | Call ((_, typ), e, args, _, _) ->
        in_typ typ || in_exp e || List.exists args ~f:(fun (e, typ) -> in_typ typ || in_exp e)
    | Metadata (VariableLifetimeBegins {typ}) ->
        in_typ typ
    | Metadata _ ->
        false
  in
  let attrs = Procdesc.get_attributes pdesc in
  in_typ attrs.ret_type
  || List.exists attrs.formals ~f:(fun (_, typ, _) -> in_typ typ)
  || List.exists attrs.locals ~f:(fun ({typ} : ProcAttributes.var_data) -> in_typ typ)
  || List.exists attrs.captured ~f:(fun ({typ} : CapturedVar.t) -> in_typ typ)
  || Procdesc.fold_instrs pdesc ~init:false ~f:(fun found _ instr -> found || in_instr instr)


let closure_type_procedures_label = "capture_closure_type_procedures"

let store ?(check_closure_types = Config.store_textual) source_file cfg =
  let duplicate_definitions = ref 0 in
  let closure_type_procedures = ref 0 in
  (* Only one definition per procedure name is kept, so a non-static C/C++ function defined in
     several files of the capture loses all but one of them; across files, a strong definition is
     kept over a weak one and both over one whose linkage is unknown, as a linker would (see
     [DBWriterCommand]). Definitions with the same location, eg inline functions of a header, are
     the same code. *)
  let check_stored_definition (attributes : ProcAttributes.t) (stored : ProcAttributes.t) =
    if
      (not (SourceFile.equal stored.translation_unit source_file))
      && not (SourceFile.equal stored.loc.file attributes.loc.file)
    then (
      incr duplicate_definitions ;
      L.user_warning "%a is defined in both %a and %a; only one of the definitions is analyzed@\n"
        Procname.pp attributes.proc_name SourceFile.pp stored.loc.file SourceFile.pp
        attributes.loc.file )
  in
  let save_proc pname proc_desc =
    (* Textual mode only: a closure type in a captured procedure is counted and the procedure is
       stored as any other; native capture does not walk the procedure *)
    if check_closure_types && has_closure_type proc_desc then (
      incr closure_type_procedures ;
      L.debug Capture Quiet
        "the captured procedure %a has the type of a C function's or an Objective-C block's \
         closure (Typ.Name.CFunction, Typ.Name.ObjcBlock), which only Pulse builds@\n"
        Procname.pp pname ) ;
    let attributes = Procdesc.get_attributes proc_desc in
    let loc = attributes.loc in
    let attributes' =
      let loc' = if Location.is_dummy loc then {loc with file= source_file} else loc in
      {attributes with loc= loc'; translation_unit= source_file}
    in
    Procdesc.set_attributes proc_desc attributes' ;
    let check_stored_definition =
      Option.some_if
        (attributes.is_defined && Language.equal (Procname.get_language pname) Clang)
        (check_stored_definition attributes')
    in
    Attributes.store ?check_stored_definition
      ~proc_desc:(Option.some_if attributes.is_defined proc_desc)
      attributes' ~analysis:false
  in
  Procname.Hash.iter save_proc cfg ;
  if !duplicate_definitions > 0 then
    StatsLogging.log_count ~label:"capture_duplicate_definitions" ~value:!duplicate_definitions ;
  if !closure_type_procedures > 0 then
    StatsLogging.log_count ~label:closure_type_procedures_label ~value:!closure_type_procedures


let pp_proc_signatures fmt cfg =
  F.fprintf fmt "@[<v>METHOD SIGNATURES@;" ;
  iter_sorted ~f:(Procdesc.pp_signature fmt) cfg ;
  F.fprintf fmt "@]"
