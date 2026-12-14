(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging
module C = SummaryExportCommon
module J = Jsonsummary_t
module S = Jsonsummary_j

(** {2 What the export reads (section 12.1)} *)

type source =
  { attributes: Procname.t -> ProcAttributes.t option
  ; sections: Procname.t -> (C.ctx -> J.summaries) option
        (** the procedure's sections, built from its Pulse and buffer-overrun summaries; [None] when
            it has neither *)
  ; tenv: SourceFile.t -> Tenv.t option
  ; procdesc: Procname.t -> Procdesc.t option
  ; unit_procedures: SourceFile.t -> Procname.t list
  ; int_widths: SourceFile.t -> IntegerWidths.t option
  ; target: SourceFile.t -> TargetInfo.t option
  ; end_of_unit: unit -> unit  (** nothing the unit read is read again *)
  ; created: string -> unit
        (** called with the file being written, in its staging directory, once it is created and
            before anything is written to it *) }

let results_dir =
  { attributes= Attributes.load
  ; sections=
      (fun pname ->
        let summary = Summary.OnDisk.get AnalysisRequest.all pname in
        let pulse =
          Option.bind summary ~f:(fun (s : Summary.t) -> SafeLazy.force_option s.payloads.pulse)
        in
        let bo_checker =
          Option.bind summary ~f:(fun (s : Summary.t) ->
              SafeLazy.force_option s.payloads.buffer_overrun_checker )
        in
        if Option.is_none pulse && Option.is_none bo_checker then None
        else
          Some
            (fun ctx ->
              let pulse = Option.map pulse ~f:(PulseSummaryExport.export ctx) in
              let bufferoverrun =
                Option.bind bo_checker ~f:(BufferOverrunSummaryExport.export ctx)
              in
              {J.bufferoverrun; pulse} ) )
  ; tenv= Tenv.load [@alert "-tenv"]
  ; procdesc= Procdesc.load
  ; unit_procedures= SourceFiles.proc_names_of_source
  ; int_widths= IntegerWidths.load
  ; target= TargetInfo.load
  ; end_of_unit=
      (fun () ->
        Summary.OnDisk.clear_cache () ;
        Attributes.clear_cache () )
  ; created= (fun _ -> ()) }


(** {2 Translation units: types, globals, indirect calls} *)

(** a name the clang plugin makes up for a declaration that has none (facebook-clang-plugins,
    [NamePrinter.h]). An anonymous namespace is [anonymous_namespace_<file>], with the file of its
    presumed location (a [#line] directive can make it any string, [detail]) or [invalid_loc]: every
    component with that prefix is taken for one, a namespace declared with such a name too. An
    anonymous tag is [anonymous_<kind>] followed, when its location is valid, by
    [_<file>:<line>:<col>], and the class of a lambda is [lambda_<file>:<line>_<hash>] as the
    frontend shortens it: with a location, the [':'] no identifier holds tells them from a declared
    name that starts the same way ([anonymous_struct_x]). *)
let is_made_up c =
  let located prefix = String.is_prefix c ~prefix && String.mem c ':' in
  String.is_prefix c ~prefix:"anonymous_namespace_"
  || List.exists ["struct"; "union"; "class"; "enum"; "__interface"] ~f:(fun kind ->
      let tag = "anonymous_" ^ kind in
      String.equal c tag || located (tag ^ "_") )
  || located "lambda_"


(** a component of the record's qualified name, or a type among its template arguments, has a
    made-up name *)
let rec has_made_up_name (name : Typ.Name.t) =
  let components, args =
    match name with
    | CStruct n | CUnion n | CppClass {name= n; template_spec_info= NoTemplate} ->
        (QualifiedCppName.to_list n, [])
    | CppClass {name= n; template_spec_info= Template {args}} ->
        (QualifiedCppName.to_list n, args)
    | _ ->
        ([], [])
  in
  List.exists components ~f:is_made_up
  || List.exists args ~f:(function Typ.TType t -> mentions_made_up_name t | _ -> false)


and mentions_made_up_name (t : Typ.t) =
  match t.desc with
  | Tstruct name ->
      has_made_up_name name
  | Tptr (t, _) | Tarray {elt= t} ->
      mentions_made_up_name t
  | Tfun (Some {params_type; return_type}) ->
      List.exists (return_type :: params_type) ~f:mentions_made_up_name
  | Tint _ | Tfloat _ | Tvoid | TVar _ | Tfun None ->
      false


let c_name (name : Typ.Name.t) =
  if has_made_up_name name then None
  else
    let syntax = F.asprintf "%a" (Typ.pp_desc Pp.text) (Typ.Tstruct name) in
    match name with
    | CStruct _ ->
        Some ("struct " ^ syntax)
    | CUnion _ ->
        Some ("union " ^ syntax)
    | CppClass _ ->
        Some syntax
    | _ ->
        None


(** the record's definition in the type environment: clang capture enters a record it sees only
    declared ([struct opaque;]) as an empty placeholder ([dummy]), which defines nothing *)
let definition (ctx : C.ctx) name =
  match Option.bind ctx.tenv ~f:(fun tenv -> Tenv.lookup tenv name) with
  | Some (s : Struct.t) when not s.dummy ->
      Some s
  | Some _ | None ->
      None


let opaque_record ~c_name ~id : J.record_def =
  { J.c_name
  ; captures= []
  ; constructors= []
  ; fields= []
  ; id
  ; opaque= true
  ; supers= []
  ; trivially_copyable= None }


let is_closure (name : Typ.Name.t) =
  match QualifiedCppName.extract_last (Typ.Name.unqualified_name name) with
  | Some (last, _) ->
      Procname.is_lambda_name last
  | None ->
      false


(** what the unit whose type environment defines a closure record holds about it (section 5.3) *)
type closure_evidence =
  { unit_file: SourceFile.t
  ; listed: Procname.Set.t Lazy.t  (** the procedures the unit's latest capture lists *)
  ; recaptured: bool Lazy.t
        (** a procedure the unit defines and the export holds is not listed: the unit's file was
            captured again, and the type environment may not describe that procedure (a procedure
            only declared, such as a closure's implicit destructor, is never listed) *) }

(** the captures of a C++ lambda's closure record [name], in the order of its members: the name and
    mode its call operator records ([ProcAttributes.captured]) and the member's type. A lambda's
    class is named after its location only, and the capture store keeps one entry per procedure
    name, so the record and the call operator's attributes describe one closure type only when the
    unit defining the record ([evidence]) has it alone: the lambda is in the unit's own file (not in
    a header other units include), the unit's latest capture lists exactly one call operator of the
    class, a plain [operator()] (each instantiation of an enclosing template lists its own, a
    generic lambda none), it is the record's own, and the unit was not captured again under
    procedures the export holds. Clang leaves the members unnamed and capture names them
    [__anon_field_<i>], [i] the position, so the captures pair with them only when there is one per
    member and each member has the type its capture implies (qualifiers aside, array extents
    included): a reference for a reference, the copy of a record or an array, which the capture
    holds by reference, the copy of [*this], or the capture's own type. [None] otherwise, and for
    every record that is not a lambda's closure. *)
let lambda_captures ~attributes ~evidence (s : Struct.t) name =
  let members =
    lazy
      (List.filter s.fields ~f:(fun (f : Struct.field) ->
           Typ.Name.equal (Fieldname.get_class_name f.name) name ) )
  in
  let shaped () =
    let members = Lazy.force members in
    (not (List.is_empty members))
    && List.for_alli members ~f:(fun i (f : Struct.field) ->
        String.equal (Fieldname.get_field_name f.name) (Printf.sprintf "__anon_field_%d" i) )
  in
  let call_operator {listed; recaptured; _} =
    let of_class p =
      Procname.is_cpp_call_operator p
      && Option.exists (Procname.get_class_type_name p) ~f:(Typ.Name.equal name)
    in
    match Procname.Set.elements (Procname.Set.filter of_class (Lazy.force listed)) with
    | [op]
      when String.equal (Procname.get_method op) "operator()"
           && List.exists s.methods ~f:(fun m -> Procname.equal (Struct.name_of_tenv_method m) op)
           && not (Lazy.force recaptured) ->
        Some op
    | _ ->
        None
  in
  (* the same layout: qualifiers aside, every part equal, pointer kinds and array lengths and
     strides included ([Typ.equal_ignore_quals] ignores array extents) *)
  let rec unqualified (t : Typ.t) =
    match t.desc with
    | Typ.Tptr (pointee, kind) ->
        Typ.mk (Typ.Tptr (unqualified pointee, kind))
    | Typ.Tarray {elt; length; stride} ->
        Typ.mk (Typ.Tarray {elt= unqualified elt; length; stride})
    | desc ->
        Typ.mk desc
  in
  let same t1 t2 = Typ.equal (unqualified t1) (unqualified t2) in
  let fits ({pvar; typ; capture_mode} : CapturedVar.t) (f : Struct.field) =
    match (f.typ.desc, typ.desc) with
    | Typ.Tstruct member, Typ.Tptr ({desc= Typ.Tstruct copied}, Typ.Pk_pointer)
      when Pvar.is_this pvar && not (CapturedVar.is_captured_by_ref capture_mode) ->
        (* [*this]: the frontend records the copy under the pointer it copies through *)
        Typ.Name.equal member copied
    | (Typ.Tstruct _ | Typ.Tarray _), _ ->
        same typ (Typ.mk_ptr ~ptr_kind:Typ.Pk_lvalue_reference f.typ)
    | _ ->
        same typ f.typ
  in
  match evidence with
  | Some evidence when is_closure name && shaped () -> (
    match Option.bind (call_operator evidence) ~f:attributes with
    | Some {ProcAttributes.captured; loc}
      when SourceFile.equal loc.Location.file evidence.unit_file
           && Int.equal (List.length captured) (List.length (Lazy.force members))
           && List.for_all2_exn captured (Lazy.force members) ~f:fits ->
        Some
          (List.map2_exn captured (Lazy.force members)
             ~f:(fun ({pvar; capture_mode} : CapturedVar.t) (f : Struct.field) ->
               ( Mangled.to_string (Pvar.get_name pvar)
               , CapturedVar.is_captured_by_ref capture_mode
               , f.typ ) ) )
    | Some _ | None ->
        None )
  | Some _ | None ->
      None


let export_record ~attributes ?evidence (ctx : C.ctx) ~id (name : Typ.Name.t) : J.record_def =
  let c_name = c_name name in
  match definition ctx name with
  | None ->
      opaque_record ~c_name ~id
  | Some s ->
      (* the record's own fields, sorted by name: the inherited ones are its bases' (section 5.3).
         All of them or none: a field the file cannot write (a type with no form in the format, an
         anonymous member, a name two fields share) makes the record opaque, never an incomplete
         list presented as complete. The members of a lambda's closure are named after its
         captures, each type written once for both lists. *)
      let captures =
        lambda_captures ~attributes ~evidence s name
        |> Option.map ~f:(List.map ~f:(fun (n, by_ref, typ) -> (n, by_ref, C.type_expr ctx typ)))
      in
      let own =
        match captures with
        | Some captures ->
            List.map captures ~f:(fun (n, _, t) -> (n, t))
            |> List.sort ~compare:(fun (n1, _) (n2, _) -> String.compare n1 n2)
        | None ->
            List.map (C.own_fields ctx name) ~f:(fun (f : Struct.field) ->
                let n = Fieldname.get_field_name f.name in
                (n, if C.is_anonymous_member n then None else C.type_expr ctx f.typ) )
      in
      let names = List.map own ~f:fst in
      let written = List.filter_map own ~f:(fun (n, t) -> Option.map t ~f:(fun t -> (n, t))) in
      let complete =
        Int.equal (List.length written) (List.length own)
        && not (List.contains_dup names ~compare:String.compare)
      in
      let fields = if complete then written else [] in
      let captures =
        match captures with
        | Some captures when complete ->
            List.filter_map captures ~f:(fun (n, by_ref, t) ->
                Option.map t ~f:(fun type_ -> {J.by_ref; name= n; type_}) )
        | Some _ | None ->
            []
      in
      let supers = List.map s.supers ~f:ctx.register_record in
      let constructors =
        List.filter_map s.methods ~f:(fun m ->
            let m = Struct.name_of_tenv_method m in
            if Procname.is_constructor m then attributes m |> Option.bind ~f:(C.signature ctx)
            else None )
        |> C.sort_by S.string_of_signature
      in
      let trivially_copyable =
        match (name, s.class_info) with
        | CppClass _, CppClassInfo {is_trivially_copyable} ->
            Some is_trivially_copyable
        | _ ->
            None
      in
      { J.c_name
      ; captures
      ; constructors
      ; fields
      ; id
      ; opaque= not complete
      ; supers
      ; trivially_copyable }


(** the path naming the value an expression of the CFG evaluates to, its steps in reverse order, and
    the static type of the node it reaches: [Lvar x] is the address of [x], a load appends [deref],
    a field offset appends [field] *)
let rec value_path ctx loads (e : Exp.t) : (J.root * J.access list * Typ.t option) option =
  let open IOption.Let_syntax in
  let append (root, rev_steps, typ) (step : J.access) =
    (root, step :: rev_steps, C.step_type ctx typ step)
  in
  match e with
  | Lvar pvar ->
      let+ root = C.root_of_pvar ctx pvar in
      (root, [], C.root_type ctx root)
  | Var id ->
      let* src = Ident.Map.find_opt id loads in
      let+ path = value_path ctx loads src in
      append path {C.empty_access with deref= true}
  | Lfield ({exp}, fn, _) ->
      let+ ((_, _, static) as path) = value_path ctx loads exp in
      append path (C.field_step ctx ~static fn)
  | Cast (_, e) ->
      value_path ctx loads e
  | _ ->
      None


(** the calls through function pointers: the clang frontend writes [f(args)] for a function pointer
    [f] as a call of the builtin [__call_c_function_ptr] with [f] first *)
let indirect_calls ctx pdesc : J.indirect_call list =
  let loads =
    Procdesc.fold_instrs pdesc ~init:Ident.Map.empty ~f:(fun loads _ (instr : Sil.instr) ->
        match instr with Load {id; e} -> Ident.Map.add id e loads | _ -> loads )
  in
  Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _ (instr : Sil.instr) ->
      match instr with
      | Call ((_, ret_typ), Const (Cfun builtin), (fptr, _) :: args, loc, flags)
        when Procname.equal builtin BuiltinDecl.__call_c_function_ptr -> (
          (* a returned record is written through a last, extra argument *)
          let args, ret_typ =
            match List.rev args with
            | (_, {Typ.desc= Tptr (t, _)}) :: rest when flags.CallFlags.cf_assign_last_arg ->
                (List.rev rest, t)
            | _ ->
                (args, ret_typ)
          in
          let type_ =
            let params = List.map args ~f:(fun (_, t) -> C.type_expr ctx t) |> Option.all in
            {J.params; ret= C.type_expr ctx ret_typ}
          in
          match value_path ctx loads fptr with
          | Some (root, rev_steps, _) ->
              {J.callee= {J.root; steps= List.rev rev_steps}; location= C.location loc; type_}
              :: acc
          | None ->
              acc )
      | _ ->
          acc )
  |> C.sort_by S.string_of_indirect_call


let global_types procdescs =
  List.fold procdescs ~init:String.Map.empty ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _node (instr : Sil.instr) ->
          match instr with
          | (Load {e= Lvar pvar; typ} | Store {e1= Lvar pvar; typ}) when Pvar.is_global pvar ->
              let g = Mangled.to_string (Pvar.get_name pvar) in
              if Map.mem acc g then acc else Map.set acc ~key:g ~data:typ
          | _ ->
              acc ) )


(** {2 Procedures} *)

type record =
  { def: J.record_def
  ; defined: bool  (** from a definition, not from a placeholder or the absence of one *)
  ; names: Typ.Name.t list  (** the records [def] names *) }

type unit_state =
  { source: source
  ; tenv: Tenv.t option
  ; globals: Typ.t String.Map.t Lazy.t
        (** global types from every procedure of the unit, computed only when a procedure's own CFG
            lacks one *)
  ; records: (string, record) Hashtbl.t  (** the file's [types], shared by all the units *)
  ; pending: (string, Typ.Name.t) Hashtbl.t
        (** records the unit's written procedures name, directly or through other records, not
            visited yet *)
  ; visited: String.Hash_set.t  (** the records the unit reached *)
  ; record_scope: string option
        (** C units: the unit's file. A C record is identified within its translation unit, since
            two C files may define the same tag differently (section 5.3); C++ records are global
            (one definition rule) *)
  ; evidence: closure_evidence  (** for the closure records the unit defines *) }

let record_scope_of language tu =
  match language with Ok `C -> Some (SourceFile.to_string tu) | _ -> None


let record_id record_scope name =
  let id = Typ.Name.to_string name in
  match record_scope with Some file -> id ^ "@" ^ file | None -> id


(** translating a procedure or a record registers the records it meets in [registered], which
    records nothing in the file: what it names is read from its text, below *)
let register_into unit registered name =
  let id = record_id unit.record_scope name in
  Hashtbl.set registered ~key:id ~data:name ;
  id


(** the record ids a written text refers to, decoded from where the schema writes one: a [record]
    member (the class of a method, the [record] of a [type_desc], which every type expression
    holds), the elements of [supers], and the second element of each [dynamic_types] pair. No other
    member of the schema is named [record], [supers] or [dynamic_types]. *)
let referenced_ids text =
  let ids = String.Hash_set.create () in
  let rec walk (json : Yojson.Safe.t) =
    match json with
    | `Assoc members ->
        List.iter members ~f:(fun (key, value) ->
            match (key, value) with
            | "record", `String id ->
                Hash_set.add ids id
            | "supers", `List supers ->
                List.iter supers ~f:(function
                  | `String id ->
                      Hash_set.add ids id
                  | other ->
                      walk other )
            | "dynamic_types", `List pairs ->
                List.iter pairs ~f:(function
                  | `List [path; `String id] ->
                      walk path ;
                      Hash_set.add ids id
                  | other ->
                      walk other )
            | _, value ->
                walk value )
    | `List elements ->
        List.iter elements ~f:walk
    | _ ->
        ()
  in
  walk (Yojson.Safe.from_string text) ;
  ids


(** the registered records the written [text] refers to: a part dropped after its translation met a
    record (the fields of an opaque record, a constructor or a specialization left out, the
    parameters of a function type without a prototype) names nothing *)
let named_in text registered =
  let ids = referenced_ids text in
  Hashtbl.fold registered ~init:[] ~f:(fun ~key:id ~data:name names ->
      if Hash_set.mem ids id then name :: names else names )


let reach unit name =
  let id = record_id unit.record_scope name in
  if not (Hash_set.mem unit.visited id) then Hashtbl.set unit.pending ~key:id ~data:name


(** section 6.5: a global's type from the procedure's own CFG, else from any procedure of the unit
*)
let ctx_of unit ~registered (attrs : ProcAttributes.t) own : C.ctx =
  let own_globals =
    lazy (Option.value_map own ~default:String.Map.empty ~f:(fun pd -> global_types [pd]))
  in
  { tenv= unit.tenv
  ; formals= List.map attrs.formals ~f:(fun (n, t, _) -> (n, t))
  ; ret_type= attrs.ret_type
  ; global_type=
      (fun g ->
        match Map.find (Lazy.force own_globals) g with
        | Some t ->
            Some t
        | None ->
            Map.find (Lazy.force unit.globals) g )
  ; register_record= register_into unit registered }


(** the records the unit's written procedures name, transitively. A record the file does not define
    yet is defined from the unit's type environment; a placeholder never replaces what the file
    holds. A record an earlier unit defined is not translated again, but what it names is visited
    too: a C++ record it names may be only declared where that unit saw it. *)
let close_records unit =
  let rec loop () =
    match Hashtbl.to_alist unit.pending with
    | [] ->
        ()
    | todo ->
        List.iter todo ~f:(fun (id, name) ->
            Hashtbl.remove unit.pending id ;
            Hash_set.add unit.visited id ;
            let names =
              match Hashtbl.find unit.records id with
              | Some {defined= true; names} ->
                  names
              | stored ->
                  let registered = Hashtbl.create (module String) in
                  let ctx : C.ctx =
                    { tenv= unit.tenv
                    ; formals= []
                    ; ret_type= StdTyp.void
                    ; global_type= (fun _ -> None)
                    ; register_record= register_into unit registered }
                  in
                  let def =
                    (* a record the file cannot write is opaque (section 5.3), never an aborted
                       export: nothing in [export_record] raises, and this keeps it so *)
                    try
                      export_record ~attributes:unit.source.attributes ~evidence:unit.evidence ctx
                        ~id name
                    with C.Unexportable _ | C.Unexportable_procedure _ ->
                      opaque_record ~c_name:(c_name name) ~id
                  in
                  let names = named_in (C.jcs (S.string_of_record_def def)) registered in
                  let defined = Option.is_some (definition ctx name) in
                  if defined || Option.is_none stored then
                    Hashtbl.set unit.records ~key:id ~data:{def; defined; names} ;
                  names
            in
            List.iter names ~f:(reach unit) ) ;
        loop ()
  in
  loop ()


let language_of_unit tu =
  match Filename.split_extension (SourceFile.to_string tu) with
  | _, Some "c" ->
      Ok `C
  | _, Some ("m" | "mm") ->
      Error "objc"
  | _, Some ("cc" | "cpp" | "cxx" | "c++" | "C" | "cp" | "CPP") ->
      Ok `Cpp
  | _ ->
      Error "unknown_language"


let proc_kind pname (attrs : ProcAttributes.t) : (J.proc_kind, string) result =
  if Procname.is_constructor pname then Ok `Constructor
  else if Procname.is_destructor pname then
    match pname with
    | Procname.ObjC_Cpp p when Procname.ObjC_Cpp.is_inner_destructor p ->
        Error "inner_destructor"
    | _ ->
        Ok `Destructor
  else
    match attrs.clang_method_kind with
    | CPP_INSTANCE ->
        Ok `InstanceMethod
    | CPP_CLASS ->
        Ok `StaticMethod
    | C_FUNCTION ->
        Ok `Function
    | OBJC_INSTANCE | OBJC_CLASS ->
        Error "objc"
    | BLOCK ->
        Error "block"


let export_procedure unit ~registered pname (attrs : ProcAttributes.t) sections :
    (J.procedure, string) result =
  let open IResult.Let_syntax in
  let* () = match Procname.get_language pname with Clang -> Ok () | _ -> Error "language" in
  let* language = language_of_unit attrs.translation_unit in
  let* kind = proc_kind pname attrs in
  let own = unit.source.procdesc pname in
  let ctx = ctx_of unit ~registered attrs own in
  let* signature = Result.of_option (C.signature ctx attrs) ~error:"signature" in
  let summaries = sections ctx in
  let member_name =
    match pname with Procname.ObjC_Cpp _ -> Some (Procname.get_method pname) | _ -> None
  in
  let record = Procname.get_class_type_name pname |> Option.map ~f:ctx.register_record in
  let indirect_calls = Option.value_map own ~default:[] ~f:(indirect_calls ctx) in
  Ok
    { J.id= Procname.to_unique_id pname
    ; indirect_calls
    ; kind
    ; language
    ; loc= C.location attrs.loc
    ; member_name
    ; name= Procname.to_string pname
    ; record
    ; signature
    ; summaries
    ; translation_unit= SourceFile.to_string attrs.translation_unit }


(** {2 The document, written procedure by procedure} *)

let procedures_marker = "\"procedures\":[]"

(** the serialization of the envelope around its (empty) list of procedures *)
let split_envelope export =
  let s = C.jcs (S.string_of_export export) in
  let i = String.substr_index_exn s ~pattern:procedures_marker in
  let open_len = String.length procedures_marker - 1 in
  (String.prefix s (i + open_len), String.drop_prefix s (i + open_len))


(* a macro the format can write: an ASCII name (object member names are ASCII, section 3) and a
   value that is valid UTF-8 without control characters; any other is left out *)
let writable_macro (name, value) =
  let printable s =
    String.for_all s ~f:(fun c -> Char.to_int c >= 0x20 && not (Char.equal c '\x7f'))
    && Stdlib.String.is_valid_utf_8 s
  in
  String.for_all name ~f:(fun c -> Char.to_int c < 0x80)
  && printable name && Option.for_all value ~f:printable


let target_of ({triple; compiler= {id; version}; macros} : TargetInfo.t) : J.target =
  let macros = List.filter macros ~f:writable_macro in
  { J.triple
  ; compiler= {J.id; version}
  ; macros=
      C.object_members
        (List.filter_map macros ~f:(fun (name, value) ->
             Option.map value ~f:(fun value -> (name, value)) ) )
  ; undefined=
      List.filter_map macros ~f:(fun (name, value) ->
          if Option.is_none value then Some name else None )
      |> List.sort ~compare:String.compare }


let envelope ~translation_units ~types ~unexported =
  { J.format= "infer-summary-export"
  ; infer_version= Version.versionString
  ; procedures= []
  ; sections=
      C.object_members [("bufferoverrun", {J.major= 1; minor= 0}); ("pulse", {J.major= 1; minor= 0})]
  ; translation_units
  ; types
  ; unexported
  ; version= {major= 1; minor= 2} }


(** the procedure's text in the file, or [Error what] when it would leave the JSON subset of section
    3 (a name that is not valid UTF-8 or holds a noncharacter, nesting too deep), checked at the
    depth the text has in the file: inside the root object and the [procedures] array *)
let procedure_text proc =
  let text = C.jcs (S.string_of_procedure proc) in
  match C.subset_violation ("{\"procedures\":[" ^ text ^ "]}") with
  | None ->
      Ok text
  | Some what ->
      Error what


(** the selected procedures that have attributes, by translation unit, units in the order of their
    file and the procedures of a unit by unique id (section 12.2) *)
let procedures_by_unit (source : source) ~unexported proc_names =
  List.dedup_and_sort proc_names ~compare:Procname.compare
  |> List.filter_map ~f:(fun pname ->
      match source.attributes pname with
      | Some (attrs : ProcAttributes.t) ->
          Some (attrs.translation_unit, (Procname.to_unique_id pname, pname, attrs))
      | None ->
          (* [unexported] counts the procedures with a summary (section 5.1) *)
          if Option.is_some (source.sections pname) then C.Counts.add unexported "attributes" ;
          None )
  |> List.fold ~init:SourceFile.Map.empty ~f:(fun acc (tu, proc) ->
      SourceFile.Map.update tu (fun l -> Some (proc :: Option.value l ~default:[])) acc )
  |> SourceFile.Map.bindings
  |> List.map ~f:(fun (tu, procs) ->
      (tu, List.sort procs ~compare:(fun (i1, _, _) (i2, _, _) -> String.compare i1 i2)) )
  |> List.sort ~compare:(fun (t1, _) (t2, _) ->
      String.compare (SourceFile.to_string t1) (SourceFile.to_string t2) )


(** streams the document to [oc]; [Error what] when its envelope would leave the JSON subset, after
    the procedures are written *)
let write_document (source : source) ~unexported by_unit oc =
  let records = Hashtbl.create (module String) in
  let units = ref [] in
  let prefix, _ = split_envelope (envelope ~translation_units:[] ~types:[] ~unexported:[]) in
  Out_channel.output_string oc prefix ;
  let first = ref true in
  List.iter by_unit ~f:(fun (tu, procs) ->
      let unit =
        { source
        ; tenv= source.tenv tu
        ; globals=
            lazy
              ( source.unit_procedures tu
              |> List.dedup_and_sort ~compare:Procname.compare
              |> List.filter_map ~f:source.procdesc
              |> global_types )
        ; records
        ; pending= Hashtbl.create (module String)
        ; visited= String.Hash_set.create ()
        ; record_scope= record_scope_of (language_of_unit tu) tu
        ; evidence=
            (let listed = lazy (Procname.Set.of_list (source.unit_procedures tu)) in
             { unit_file= tu
             ; listed
             ; recaptured=
                 lazy
                   (List.exists procs ~f:(fun (_, pname, (attrs : ProcAttributes.t)) ->
                        attrs.is_defined && not (Procname.Set.mem pname (Lazy.force listed)) ) ) }
            ) }
      in
      let exported = ref false in
      List.iter procs ~f:(fun (_, pname, attrs) ->
          Option.iter (source.sections pname) ~f:(fun sections ->
              let registered = Hashtbl.create (module String) in
              match
                try
                  Result.bind (export_procedure unit ~registered pname attrs sections)
                    ~f:(fun proc ->
                      procedure_text proc
                      |> Result.map_error ~f:(fun what ->
                          L.debug Analysis Quiet
                            "summary export: %S not exported: %s (outside the JSON subset)@\n"
                            proc.J.name what ;
                          "json_subset" ) )
                with C.Unexportable what | C.Unexportable_procedure what -> Error what
              with
              | Ok text ->
                  if not !first then Out_channel.output_char oc ',' ;
                  first := false ;
                  exported := true ;
                  Out_channel.output_string oc text ;
                  (* a procedure left out adds nothing to [types] *)
                  List.iter (named_in text registered) ~f:(reach unit)
              | Error reason ->
                  L.debug Analysis Quiet "summary export: %a not exported (%s)@\n" Procname.pp pname
                    reason ;
                  C.Counts.add unexported reason ) ) ;
      close_records unit ;
      if !exported then units := tu :: !units ;
      (* the summaries, CFGs and type environment of a unit are not needed by the next one *)
      source.end_of_unit () ) ;
  let translation_units =
    List.sort !units ~compare:(fun t1 t2 ->
        String.compare (SourceFile.to_string t1) (SourceFile.to_string t2) )
    |> List.map ~f:(fun tu ->
        let int_widths =
          source.int_widths tu
          |> Option.map ~f:(fun (w : IntegerWidths.t) ->
              C.object_members
                [ ("char", w.char_width)
                ; ("int", w.int_width)
                ; ("long", w.long_width)
                ; ("long long", w.longlong_width)
                ; ("short", w.short_width) ] )
        in
        let target = Option.map (source.target tu) ~f:target_of in
        {J.file= SourceFile.to_string tu; int_widths; target} )
  in
  let types =
    Hashtbl.data records
    |> List.map ~f:(fun {def} -> def)
    |> List.sort ~compare:(fun (r1 : J.record_def) (r2 : J.record_def) ->
        String.compare r1.id r2.id )
  in
  let _, suffix =
    split_envelope (envelope ~translation_units ~types ~unexported:(C.Counts.to_list unexported))
  in
  match C.subset_violation (prefix ^ suffix) with
  | Some what ->
      Error what
  | None ->
      Out_channel.output_string oc suffix ;
      Out_channel.newline oc ;
      Ok ()


let write_from source ~path proc_names =
  let unexported = C.Counts.create () in
  let by_unit = procedures_by_unit source ~unexported proc_names in
  (* The file is written in a staging directory created beside [path] (so the rename stays on one
     filesystem), with mode 0o700: nobody else can open what it holds while it is written. The file
     in it is created as an ordinary file of the results directory is (O_EXCL, 0o666 under the
     umask; a subdirectory inherits the directory's default ACL as its own, so the file gets the
     ACL direct creation would give), and renamed to [path] once whole. The staging directory is
     removed on success and on every failure, and an existing file at [path] is left as it was
     unless the export succeeds.

     A new file keeps the mode it was created with. A replaced file's mode bits bound the new
     file's: they are intersected with them, and through the group bits that also narrows the ACL
     mask, which bounds every named entry. Not covered: a named user or group that the new file's
     inherited ACL grants and the replaced file's ACL did not, up to what that mask allows. *)
  let replaced_perm =
    match Unix.stat path with {st_perm} -> Some st_perm | exception Unix.Unix_error _ -> None
  in
  let staging =
    IFilename.temp_dir ~perm:0o700 ~in_dir:(Filename.dirname path) (Filename.basename path)
      ".staging"
  in
  let tmp = Filename.concat staging (Filename.basename path) in
  let remove_staging () =
    (try Unix.unlink tmp with Unix.Unix_error _ -> ()) ;
    try Unix.rmdir staging with Unix.Unix_error _ -> ()
  in
  let written =
    try
      let oc = Out_channel.create ~perm:0o666 ~fail_if_exists:true tmp in
      let written =
        Exception.try_finally
          ~f:(fun () ->
            source.created tmp ;
            write_document source ~unexported by_unit oc )
          ~finally:(fun () -> Out_channel.close oc)
      in
      ( match written with
      | Ok () ->
          Option.iter replaced_perm ~f:(fun replaced ->
              let created = (Unix.stat tmp).st_perm land 0o777 in
              let perm = created land replaced in
              if not (Int.equal perm created) then Unix.chmod tmp ~perm ) ;
          Unix.rename ~src:tmp ~dst:path
      | Error _ ->
          () ) ;
      remove_staging () ;
      written
    with exn -> IExn.reraise_after exn ~f:remove_staging
  in
  Result.iter_error written ~f:(fun what ->
      (* a string only the envelope holds (a record's field, a record reached through another) *)
      L.die ExternalError
        "summary export: the envelope would leave the JSON subset (%s); %s was not written@." what
        path )


let write ~path proc_names = write_from results_dir ~path proc_names

module Testing = struct
  type nonrec source = source

  let source ?(created = fun _ -> ()) ?(target = fun _ -> None) ~attributes ~sections ~tenv
      ~procdesc ~unit_procedures ~int_widths () =
    { attributes
    ; sections
    ; tenv
    ; procdesc
    ; unit_procedures
    ; int_widths
    ; target
    ; end_of_unit= (fun () -> ())
    ; created }


  let write = write_from

  let language_of_unit = language_of_unit

  let record ctx name =
    export_record ~attributes:(fun _ -> None) ctx ~id:(Typ.Name.to_string name) name


  let record_id file name =
    let tu = SourceFile.create file in
    record_id (record_scope_of (language_of_unit tu) tu) name


  let serialize_procedure = procedure_text

  let split_envelope = split_envelope

  let envelope = envelope
end
