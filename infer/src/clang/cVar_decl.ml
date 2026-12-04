(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

let is_custom_var_pointer pointer = pointer <= 0

let mk_sil_global_var tenv {CFrontend_config.source_file} ?(mk_name = fun _ x -> x) decl_info
    named_decl_info var_decl_info template_args_opt qt =
  let name_string, simple_name =
    CGeneral_utils.get_var_name_mangled decl_info named_decl_info var_decl_info
  in
  let translation_unit =
    match Clang_ast_t.(var_decl_info.vdi_is_extern, var_decl_info.vdi_init_expr) with
    | true, None ->
        None
    | _, None when var_decl_info.Clang_ast_t.vdi_is_static_data_member ->
        (* non-const static data member get extern scope unless they are defined out of line here
           (in which case vdi_init_expr will not be None) *)
        None
    | true, Some _
    (* "extern" variables with initialisation code are not extern at all, but compilers accept this
    *)
    | false, _ ->
        Some source_file
  in
  let is_constexpr = var_decl_info.Clang_ast_t.vdi_is_constexpr in
  let is_ice = var_decl_info.Clang_ast_t.vdi_is_init_ice in
  let is_pod = CGeneral_utils.is_type_pod qt in
  let is_static_global =
    var_decl_info.Clang_ast_t.vdi_is_global
    (* only top-level declarations really have file scope, static field members have a global scope
       *)
    && (not var_decl_info.Clang_ast_t.vdi_is_static_data_member)
    && var_decl_info.Clang_ast_t.vdi_is_static
  in
  let is_const = qt.Clang_ast_t.qt_is_const in
  let is_volatile = qt.Clang_ast_t.qt_is_volatile in
  let is_weak =
    List.exists decl_info.Clang_ast_t.di_attributes ~f:(function `WeakAttr _ -> true | _ -> false)
  in
  let desugared_type = CAst_utils.get_desugared_type qt.Clang_ast_t.qt_type_ptr in
  let is_constant_array =
    Option.exists desugared_type ~f:(function
      | Clang_ast_t.ConstantArrayType _ ->
          true
      | _ ->
          false )
  in
  let template_args =
    match template_args_opt with
    | Some template_args ->
        Typ.Template {mangled= None; args= CType_decl.get_template_args tenv template_args}
    | None ->
        Typ.NoTemplate
  in
  Pvar.mk_global ~is_constexpr ~is_ice ~is_pod
    ~is_static_local:var_decl_info.Clang_ast_t.vdi_is_static_local ~is_static_global
    ~is_constant_array ~is_const ~is_volatile ~is_weak
    ~is_thread_local:var_decl_info.Clang_ast_t.vdi_is_thread_local ?translation_unit ~template_args
    (mk_name name_string simple_name)


let mk_temp_sil_var procdesc ~name =
  let procname = Procdesc.get_proc_name procdesc in
  Pvar.mk_tmp name procname


let mk_temp_sil_var_for_qual_type context ~name ~clang_pointer qual_type =
  match Stdlib.Hashtbl.find_opt context.CContext.temporary_names clang_pointer with
  | Some pvar_typ ->
      pvar_typ
  | None ->
      let typ = CType_decl.qual_type_to_sil_type context.CContext.tenv qual_type in
      let pvar_typ = (mk_temp_sil_var context.CContext.procdesc ~name, typ) in
      Stdlib.Hashtbl.add context.CContext.temporary_names clang_pointer pvar_typ ;
      pvar_typ


let position_str_of_decl_info (decl_info : Clang_ast_t.decl_info) =
  let start_location = fst decl_info.Clang_ast_t.di_source_range in
  match (start_location.Clang_ast_t.sl_line, start_location.Clang_ast_t.sl_column) with
  | None, _ ->
      ""
  | Some line, None ->
      string_of_int line
  | Some line, Some column ->
      Printf.sprintf "%d:%d" line column


(* A local is named after the line and column of its declaration, so same-named locals of one
   procedure that share these coordinates would share a name: every local of a macro expansion has
   the coordinates of the expansion, whatever file its tokens are spelled in. [same_name_ranks]
   gives each further declaration of such a name a rank: the number of declarations of the name in
   the procedures that enclose its own (whose locals it can capture), plus the ones before it in its
   own procedure. A rank only depends on the definitions of these procedures, so every copy of a
   definition, in any translation unit, gets the same names, and the first declaration of a name
   keeps its usual one. *)
let same_name_ranks : int IInt.Hash.t = IInt.Hash.create 16

(* A default argument or default member initializer is one definition, evaluated by every caller or
   constructor that uses it, among their own locals and the locals of the other defaults they
   evaluate, all of which can share its coordinates. So the locals of a default (the captures of its
   lambdas and the locals of their initializers) are named in a space of their own: after where the
   declaration that writes the default is written, and their rank among its locals, the same wherever
   the default is evaluated, in any translation unit. *)
let default_local_names : string IInt.Hash.t = IInt.Hash.create 16

(* the coordinates that [position_str_of_decl_info] prints, as numbers: no column without a line *)
let position_of_decl_info (decl_info : Clang_ast_t.decl_info) =
  let start_location = fst decl_info.Clang_ast_t.di_source_range in
  match start_location.Clang_ast_t.sl_line with
  | None ->
      (-1, -1)
  | Some line ->
      (line, Option.value start_location.Clang_ast_t.sl_column ~default:(-1))


(* A procedure (function-like declaration) owns the locals that the statements it evaluates
   declare: a constructor's member initializers, then its body. It does not own the locals of the
   procedures nested in it: lambdas, blocks and local classes are procedures of their own, and the
   exporter repeats a lambda's body among the children of the lambda expression. The captures of a
   lambda are initialized in the enclosing procedure, so init-captures and the locals of capture
   initializers belong there. Default arguments and default member initializers are not statement
   children, so their repetitions at each call site and in each constructor are not reached: their
   locals are named by [index_default_locals]. The locals come in evaluation order. *)
let is_procedure_decl decl =
  let open Clang_ast_t in
  match decl with
  | FunctionDecl _
  | CXXMethodDecl _
  | CXXConstructorDecl _
  | CXXConversionDecl _
  | CXXDestructorDecl _
  | ObjCMethodDecl _
  | BlockDecl _ ->
      true
  | _ ->
      false


let is_lambda_class decl =
  match (decl : Clang_ast_t.decl) with
  | CXXRecordDecl (_, _, _, _, _, _, _, {xrdi_lambda_call_operator= Some _}) ->
      true
  | _ ->
      false


let lambda_captures decl =
  match (decl : Clang_ast_t.decl) with
  | CXXRecordDecl (_, _, _, _, _, _, _, {xrdi_lambda_captures}) ->
      xrdi_lambda_captures
  | _ ->
      []


let rec locals_of_stmt acc (stmt : Clang_ast_t.stmt) =
  match stmt with
  | `BlockExpr _ ->
      acc
  | `LambdaExpr (_, children, _, {Clang_ast_t.lei_lambda_decl}) ->
      let acc =
        List.fold children ~init:acc ~f:(fun acc child ->
            match child with
            | `CompoundStmt _ | `CoroutineBodyStmt _ ->
                (* the body, also under the call operator that owns it *)
                acc
            | _ ->
                locals_of_stmt acc child )
      in
      List.fold (lambda_captures lei_lambda_decl) ~init:acc
        ~f:(fun acc {Clang_ast_t.lci_init_captured_vardecl} ->
          Option.fold lci_init_captured_vardecl ~init:acc ~f:(fun acc init_capture ->
              let acc = locals_of_decl acc init_capture in
              match init_capture with
              | Clang_ast_t.VarDecl (_, _, _, {vdi_init_expr= Some init}) ->
                  locals_of_stmt acc init
              | _ ->
                  acc ) )
  | `DeclStmt (_, children, decls) ->
      List.fold children ~init:(List.fold decls ~init:acc ~f:locals_of_decl) ~f:locals_of_stmt
  | `CapturedStmt (_, children, {Clang_ast_t.csi_body}) ->
      (* an OpenMP region: translated in place, its body is not among the children *)
      let acc = List.fold children ~init:acc ~f:locals_of_stmt in
      Option.fold csi_body ~init:acc ~f:locals_of_stmt
  | `CXXCatchStmt (_, children, {Clang_ast_t.xcsi_variable}) ->
      let acc = Option.fold xcsi_variable ~init:acc ~f:locals_of_decl in
      List.fold children ~init:acc ~f:locals_of_stmt
  | _ ->
      let _, children = Clang_ast_proj.get_stmt_tuple stmt in
      List.fold children ~init:acc ~f:locals_of_stmt


and locals_of_decl acc decl =
  let open Clang_ast_t in
  match decl with
  | VarDecl (_, _, _, {vdi_is_global= false}) | BindingDecl _ ->
      decl :: acc
  | DecompositionDecl (_, _, _, _, bindings) ->
      List.fold bindings ~init:acc ~f:locals_of_decl
  | _ ->
      acc


(* the statements a procedure evaluates: a constructor's member initializers, then its body *)
let procedure_roots decl =
  let initializers =
    match (decl : Clang_ast_t.decl) with
    | CXXConstructorDecl (_, _, _, _, {xmdi_cxx_ctor_initializers}) ->
        List.filter_map xmdi_cxx_ctor_initializers ~f:(fun {Clang_ast_t.xci_init_expr} ->
            xci_init_expr )
    | _ ->
        []
  in
  initializers @ Option.to_list (CMethodProperties.get_method_body decl)


(* The procedures whose locals a procedure can capture, innermost first, from Clang's declaration
   contexts (exported for methods, blocks and records): every copy of a definition, in any
   translation unit, gets the same chain. Only blocks and lambdas capture: the chain goes up through
   lambda classes and stops at any other class, so a method of a local class has no enclosing
   procedure, nor does the call operator of a lambda in a default member initializer, even where a
   constructor repeats the initializer; a lambda nested in another one has the outer call operator. *)
let procedure_chains ~parent ~is_procedure ~is_lambda_class =
  let chains = IInt.Hash.create 64 in
  let rec enclosing decl steps =
    if steps > 1000 then None
    else
      match parent decl with
      | Some context when is_procedure context ->
          Some context
      | Some context when is_lambda_class context ->
          enclosing context (steps + 1)
      | _ ->
          None
  in
  let rec chain procedure =
    match IInt.Hash.find_opt chains procedure with
    | Some procedures ->
        procedures
    | None ->
        let procedures =
          procedure :: (enclosing procedure 0 |> Option.value_map ~default:[] ~f:chain)
        in
        IInt.Hash.replace chains procedure procedures ;
        procedures
  in
  chain


let index_owners ~parents ~procedures ~lambda_classes locals =
  let table l =
    let t = IInt.Hash.create 16 in
    List.iter l ~f:(fun k -> IInt.Hash.replace t k ()) ;
    t
  in
  let parent_table = IInt.Hash.create 16 in
  List.iter parents ~f:(fun (decl, context) -> IInt.Hash.replace parent_table decl context) ;
  let chain =
    procedure_chains ~parent:(IInt.Hash.find_opt parent_table)
      ~is_procedure:(IInt.Hash.mem (table procedures))
      ~is_lambda_class:(IInt.Hash.mem (table lambda_classes))
  in
  List.map locals ~f:(fun (owner, decl) -> (chain owner, decl))


let index_locals local_decls =
  IInt.Hash.clear same_name_ranks ;
  let seen = IInt.Hash.create 64 in
  let locals =
    List.filter_map local_decls ~f:(fun (owners, decl) ->
        let open Clang_ast_t in
        match (owners, decl) with
        | ( own :: enclosing
          , (VarDecl (decl_info, name_info, _, _) | BindingDecl (decl_info, name_info, _, _)) )
          when (not (is_custom_var_pointer decl_info.di_pointer))
               && not (IInt.Hash.mem seen decl_info.di_pointer) ->
            IInt.Hash.replace seen decl_info.di_pointer () ;
            let line, column = position_of_decl_info decl_info in
            Some (decl_info.di_pointer, name_info, own, enclosing, line, column)
        | _ ->
            None )
  in
  (* how many locals each procedure declares at each line and column *)
  let declared = Stdlib.Hashtbl.create 64 in
  let declared_at procedure line column =
    Stdlib.Hashtbl.find_opt declared (procedure, line, column) |> Option.value ~default:0
  in
  List.iter locals ~f:(fun (_, _, own, _, line, column) ->
      Stdlib.Hashtbl.replace declared (own, line, column) (declared_at own line column + 1) ) ;
  (* only a local that shares its coordinates with another one of its procedure, or with one of an
     enclosing procedure, can share its name: the locals at these coordinates get named *)
  let shared = Stdlib.Hashtbl.create 16 in
  List.iter locals ~f:(fun (_, _, own, enclosing, line, column) ->
      let outer =
        List.filter enclosing ~f:(fun procedure -> declared_at procedure line column > 0)
      in
      if declared_at own line column > 1 || not (List.is_empty outer) then
        List.iter (own :: outer) ~f:(fun procedure ->
            Stdlib.Hashtbl.replace shared (procedure, line, column) () ) ) ;
  (* in declaration order, for each named local: the same-named locals at the same coordinates of
     its procedure that come before it; the counts end as the totals of each procedure *)
  let named = Stdlib.Hashtbl.create 16 in
  let before = IInt.Hash.create 16 in
  List.iter locals ~f:(fun (pointer, name_info, own, _, line, column) ->
      if Stdlib.Hashtbl.mem shared (own, line, column) then (
        (* a local's legacy name is its plain name: equal plain names are what can collide *)
        let name = name_info.Clang_ast_t.ni_name in
        let key = (own, line, column, name) in
        let count = Stdlib.Hashtbl.find_opt named key |> Option.value ~default:0 in
        Stdlib.Hashtbl.replace named key (count + 1) ;
        IInt.Hash.replace before pointer (name, count) ) ) ;
  List.iter locals ~f:(fun (pointer, _, _, enclosing, line, column) ->
      match IInt.Hash.find_opt before pointer with
      | None ->
          ()
      | Some (name, count) ->
          let rank =
            List.fold enclosing ~init:count ~f:(fun rank procedure ->
                rank
                + ( Stdlib.Hashtbl.find_opt named (procedure, line, column, name)
                  |> Option.value ~default:0 ) )
          in
          if rank > 0 then IInt.Hash.replace same_name_ranks pointer rank )


(* Where a declaration is written: the expansion coordinates of its first and last tokens and, for
   tokens of a macro, the line of the macro definition that spells them. Files are named by their base
   name, the same whatever the include path; the macro's file is left out. Two definitions can only
   share this when a macro spells both on one line and is expanded once for both, or when a macro
   defined at the same line of another file is. *)
let written_key =
  (* decoded locations share the string of their file *)
  let last_file = ref "" and last_basename = ref "" in
  let basename file =
    if not (phys_equal file !last_file) then (
      last_file := file ;
      last_basename := Filename.basename file ) ;
    !last_basename
  in
  fun ((first, last) : Clang_ast_t.source_range) ->
    (* short: the key ends up in every name, which is hashed *)
    let buffer = Buffer.create 32 in
    let rec add_digits number =
      if number >= 10 then add_digits (number / 10) ;
      Buffer.add_char buffer (Char.unsafe_of_int (Char.to_int '0' + (number mod 10)))
    in
    let add_number =
      Option.iter ~f:(fun number ->
          if number < 0 then Buffer.add_string buffer (Int.to_string number) else add_digits number )
    in
    let add_location {Clang_ast_t.sl_line; sl_column; sl_macro_line} =
      add_number sl_line ;
      Buffer.add_char buffer ':' ;
      add_number sl_column ;
      Option.iter sl_macro_line ~f:(fun line ->
          Buffer.add_char buffer '@' ;
          add_digits line )
    in
    Option.iter first.sl_file ~f:(fun file -> Buffer.add_string buffer (basename file)) ;
    Buffer.add_char buffer ':' ;
    add_location first ;
    Buffer.add_char buffer '-' ;
    if not ([%equal: string option] first.sl_file last.sl_file) then (
      Option.iter last.sl_file ~f:(fun file -> Buffer.add_string buffer (basename file)) ;
      Buffer.add_char buffer ':' ) ;
    add_location last ;
    Buffer.contents buffer


let same_location (a : Clang_ast_t.source_location) (b : Clang_ast_t.source_location) =
  Option.equal Int.equal a.sl_line b.sl_line
  && Option.equal Int.equal a.sl_column b.sl_column
  && Option.equal Int.equal a.sl_macro_line b.sl_macro_line
  && Option.equal String.equal a.sl_file b.sl_file
  && Option.equal String.equal a.sl_macro_file b.sl_macro_file


(* a default of a template instantiation shares the written definition of its template *)
let is_instantiated decl_pointer =
  let rec instantiated pointer steps =
    steps < 100
    &&
    match IInt.Hash.find_opt ClangPointers.pointer_decl_table pointer with
    | Some (ClassTemplateSpecializationDecl _) ->
        true
    | Some decl -> (
        ( match Clang_ast_proj.get_function_decl_tuple decl with
          | Some (_, _, _, {Clang_ast_t.fdi_template_specialization= Some _}) ->
              true
          | _ ->
              false )
        ||
        match (Clang_ast_proj.get_decl_tuple decl).Clang_ast_t.di_parent_pointer with
        | Some parent ->
            instantiated parent (steps + 1)
        | None ->
            false )
    | None ->
        false
  in
  instantiated decl_pointer 0


(* the defaults that a declaration writes: the default arguments of a function's parameters (a
   redeclaration that inherits one shares its expression), or a field's default member initializer,
   with the declaration *)
let fold_defaults decl ~init ~f =
  match Clang_ast_proj.get_function_decl_tuple decl with
  | Some (_, _, _, {Clang_ast_t.fdi_parameters}) ->
      List.fold fdi_parameters ~init ~f:(fun acc (parameter : Clang_ast_t.decl) ->
          match parameter with
          | ParmVarDecl (decl_info, _, _, {vdi_init_expr= Some default}) ->
              f acc ('p', decl_info, default)
          | _ ->
              acc )
  | None -> (
    match (decl : Clang_ast_t.decl) with
    | FieldDecl (decl_info, _, _, {fldi_init_expr= Some default}) ->
        f init ('f', decl_info, default)
    | _ ->
        init )


(* Each default with locals is named after the declaration that writes it: of the declarations that
   share its expression, the one whose range ends with it, the first of them by [written_key] when
   macros hide which one that is. Distinct defaults that are not instantiations of one template and
   still share a key are left with the usual names. *)
let index_default_locals definitions =
  IInt.Hash.clear default_local_names ;
  (* most defaults declare no local: they get no key and no entry *)
  let defaults = IInt.Hash.create 16 in
  List.iter definitions ~f:(fun (kind, (decl_info : Clang_ast_t.decl_info), default) ->
      match locals_of_stmt [] default with
      | [] ->
          ()
      | locals -> (
          let stmt_info, _ = Clang_ast_proj.get_stmt_tuple default in
          let writes =
            same_location (snd decl_info.di_source_range)
              (snd stmt_info.Clang_ast_t.si_source_range)
          in
          let key = (not writes, String.of_char kind ^ written_key decl_info.di_source_range) in
          match IInt.Hash.find_opt defaults stmt_info.si_pointer with
          | Some (best, _, _) when [%compare: bool * string] best key <= 0 ->
              ()
          | Some _ | None ->
              IInt.Hash.replace defaults stmt_info.si_pointer
                (key, List.rev locals, decl_info.di_pointer) ) ) ;
  let by_key = Stdlib.Hashtbl.create 16 in
  IInt.Hash.iter
    (fun _ ((_, key), locals, decl_pointer) ->
      let written = Stdlib.Hashtbl.find_opt by_key key |> Option.value ~default:[] in
      Stdlib.Hashtbl.replace by_key key ((locals, decl_pointer) :: written) )
    defaults ;
  let name_locals key locals =
    ignore
      (List.fold locals ~init:[] ~f:(fun counts (local : Clang_ast_t.decl) ->
           match local with
           | (VarDecl (decl_info, name_info, _, _) | BindingDecl (decl_info, name_info, _, _))
             when not (is_custom_var_pointer decl_info.di_pointer) ->
               let line, column = position_of_decl_info decl_info in
               let name = (line, column, name_info.Clang_ast_t.ni_name) in
               let same (other, _) = [%equal: int * int * string] name other in
               let rank = List.find counts ~f:same |> Option.value_map ~default:0 ~f:snd in
               IInt.Hash.replace default_local_names decl_info.di_pointer
                 (key ^ "#" ^ Int.to_string rank) ;
               (name, rank + 1) :: List.filter counts ~f:(Fn.non same)
           | _ ->
               counts ) )
  in
  Stdlib.Hashtbl.iter
    (fun key written ->
      match written with
      | [(locals, _)] ->
          name_locals key locals
      | _ ->
          if List.count written ~f:(fun (_, decl) -> not (is_instantiated decl)) <= 1 then
            List.iter written ~f:(fun (locals, _) -> name_locals key locals) )
    by_key


let index_translation_unit () =
  let decls = ClangPointers.pointer_decl_table in
  let decl pointer = IInt.Hash.find_opt decls pointer in
  let chain =
    procedure_chains
      ~parent:(fun pointer ->
        Option.bind (decl pointer) ~f:(fun decl ->
            (Clang_ast_proj.get_decl_tuple decl).Clang_ast_t.di_parent_pointer ) )
      ~is_procedure:(fun pointer -> Option.exists (decl pointer) ~f:is_procedure_decl)
      ~is_lambda_class:(fun pointer -> Option.exists (decl pointer) ~f:is_lambda_class)
  in
  let owned, definitions =
    IInt.Hash.fold
      (fun pointer decl (owned, definitions) ->
        let owned =
          if is_procedure_decl decl then
            match procedure_roots decl with
            | [] ->
                owned
            | roots ->
                let owners = chain pointer in
                let locals = List.fold roots ~init:[] ~f:locals_of_stmt in
                List.fold locals ~init:owned ~f:(fun owned local -> (owners, local) :: owned)
          else owned
        in
        (owned, fold_defaults decl ~init:definitions ~f:(fun definitions d -> d :: definitions)) )
      decls ([], [])
  in
  index_locals owned ;
  index_default_locals definitions


let mk_local_var_mangled_with_location (decl_info : Clang_ast_t.decl_info) name_string procname =
  let position_str = position_str_of_decl_info decl_info in
  let position_str =
    let pointer = decl_info.Clang_ast_t.di_pointer in
    match IInt.Hash.find_opt default_local_names pointer with
    | Some definition ->
        Printf.sprintf "%s#%s" position_str definition
    | None -> (
      match IInt.Hash.find_opt same_name_ranks pointer with
      | Some rank ->
          Printf.sprintf "%s#%d" position_str rank
      | None ->
          position_str )
  in
  let mangled = Utils.string_crc_hex32 position_str in
  let mangled_name = Mangled.mangled name_string mangled in
  Pvar.mk mangled_name procname


let mk_sil_var ~is_decomposition context named_decl_info decl_info_qual_type_opt procname
    outer_procname =
  let trans_unit_ctx = context.CContext.translation_unit_context in
  let tenv = context.CContext.tenv in
  match decl_info_qual_type_opt with
  | Some (decl_info, qt, var_decl_info, should_be_mangled, template_args_opt) ->
      if is_decomposition then
        (* If we are trying to create a var for a DecompositionDecl,
           we need to generate a temp sil variable for the tuple-like
           structure because the name is "" otherwise. *)
        mk_temp_sil_var_for_qual_type context ~name:"_decomp_"
          ~clang_pointer:decl_info.Clang_ast_t.di_pointer qt
        |> fst
      else
        let name_string, simple_name =
          CGeneral_utils.get_var_name_mangled decl_info named_decl_info var_decl_info
        in
        if var_decl_info.Clang_ast_t.vdi_is_global then
          let mk_name =
            if var_decl_info.Clang_ast_t.vdi_is_static_local then
              Some
                (fun name_string _ ->
                  Mangled.from_string (F.asprintf "%a.%s" Procname.pp outer_procname name_string) )
            else None
          in
          mk_sil_global_var tenv trans_unit_ctx ?mk_name decl_info named_decl_info var_decl_info
            template_args_opt qt
        else if not should_be_mangled then Pvar.mk simple_name procname
        else mk_local_var_mangled_with_location decl_info name_string procname
  | None ->
      let name_string =
        CAst_utils.get_qualified_name named_decl_info |> QualifiedCppName.to_qual_string
      in
      Pvar.mk (Mangled.from_string name_string) procname


let sil_var_of_decl context var_decl procname =
  let outer_procname = CContext.get_outer_procname context in
  let open Clang_ast_t in
  match var_decl with
  | BindingDecl (decl_info, name_info, _, {binding_var= None}) ->
      (* the mangling tells apart a binding that a lambda captures from a binding of the same name
         declared in the lambda *)
      let name_string =
        CAst_utils.get_qualified_name name_info |> QualifiedCppName.to_qual_string
      in
      mk_local_var_mangled_with_location decl_info name_string procname
  | _ ->
      let should_be_mangled =
        match var_decl with
        | BindingDecl (decl_info, _, _, _)
        | DecompositionDecl (decl_info, _, _, _, _)
        | VarDecl (decl_info, _, _, _)
        | VarTemplateSpecializationDecl (_, decl_info, _, _, _) ->
            not (is_custom_var_pointer decl_info.Clang_ast_t.di_pointer)
        | ParmVarDecl _ ->
            false
        | _ ->
            assert false
      in
      let name_info, decl_info, qual_type, var_decl_info =
        match var_decl with
        | VarDecl (decl_info, name_info, qual_type, var_decl_info)
        | BindingDecl (decl_info, name_info, qual_type, {binding_var= Some var_decl_info})
        | DecompositionDecl (decl_info, name_info, qual_type, var_decl_info, _)
        | ParmVarDecl (decl_info, name_info, qual_type, var_decl_info)
        | VarTemplateSpecializationDecl (_, decl_info, name_info, qual_type, var_decl_info) ->
            (name_info, decl_info, qual_type, var_decl_info)
        | _ ->
            assert false
      in
      let template_args =
        match var_decl with
        | BindingDecl _ | DecompositionDecl _ | VarDecl _ | ParmVarDecl _ ->
            None
        | VarTemplateSpecializationDecl (template_args, _, _, _, _) ->
            Some template_args
        | _ ->
            assert false
      in
      let is_decomposition = match var_decl with DecompositionDecl _ -> true | _ -> false in
      mk_sil_var ~is_decomposition context name_info
        (Some (decl_info, qual_type, var_decl_info, should_be_mangled, template_args))
        procname outer_procname


let binding_expr_of_decl_ref context decl_ref =
  match CAst_utils.get_decl decl_ref.Clang_ast_t.dr_decl_pointer with
  | Some (Clang_ast_t.BindingDecl (_, _, qual_type, binding_info) as decl) -> (
    match CAst_utils.get_structured_binding qual_type binding_info with
    | Some (BindingExpr binding_expr) ->
        let procdesc = context.CContext.procdesc in
        let pvar = sil_var_of_decl context decl (Procdesc.get_proc_name procdesc) in
        let is_captured =
          List.exists (Procdesc.get_captured procdesc) ~f:(fun {CapturedVar.pvar= captured} ->
              Mangled.equal (Pvar.get_name captured) (Pvar.get_name pvar) )
        in
        Option.some_if (not is_captured) binding_expr
    | _ ->
        None )
  | _ ->
      None


let sil_var_of_decl_ref_ignoring_omp context source_range decl_ref procname =
  let name =
    match decl_ref.Clang_ast_t.dr_name with Some name_info -> name_info | None -> assert false
  in
  let get_orig_pvar local_pvar =
    match
      List.find (Procdesc.get_captured context.CContext.procdesc) ~f:(fun {CapturedVar.pvar} ->
          Mangled.equal (Pvar.get_name pvar) (Pvar.get_name local_pvar) )
    with
    | Some {CapturedVar.pvar} when Procname.is_objc_block procname ->
        pvar
    | _ ->
        local_pvar
  in
  match decl_ref.Clang_ast_t.dr_kind with
  | `ImplicitParam ->
      let outer_procname = CContext.get_outer_procname context in
      mk_sil_var ~is_decomposition:false context name None procname outer_procname |> get_orig_pvar
  | _ -> (
      let pointer = decl_ref.Clang_ast_t.dr_decl_pointer in
      if is_custom_var_pointer pointer then
        Pvar.mk (Mangled.from_string name.Clang_ast_t.ni_name) procname
      else
        match CAst_utils.get_decl pointer with
        | Some var_decl ->
            sil_var_of_decl context var_decl procname |> get_orig_pvar
        | None ->
            (* FIXME(t21762295) *)
            CFrontend_errors.incorrect_assumption __POS__ source_range
              "pointer '%d' for var decl not found. The var decl was: %a" pointer
              (Pp.of_string ~f:Clang_ast_j.string_of_decl_ref)
              decl_ref )


let sil_var_of_decl_ref context source_range decl_ref procname =
  match
    IInt.Map.find_opt decl_ref.Clang_ast_t.dr_decl_pointer context.CContext.omp_private_copies
  with
  | Some copy ->
      (* inside an OpenMP region, a variable named by a [private] or [firstprivate] clause stands
         for the region's own copy, so a write to it must not reach the original *)
      copy
  | None ->
      sil_var_of_decl_ref_ignoring_omp context source_range decl_ref procname


let has_block_attribute decl_info =
  let open Clang_ast_t in
  List.exists decl_info.di_attributes ~f:(fun attr ->
      match attr with `BlocksAttr _ -> true | _ -> false )


let is_empty_pod_reference_only decl_info qual_type =
  let open Clang_ast_t in
  decl_info.di_is_this_declaration_referenced && (not decl_info.di_is_used)
  && Option.exists (CAst_utils.get_decl_from_typ_ptr qual_type.qt_type_ptr) ~f:(fun decl ->
      let decl = CType_decl.get_record_definition decl in
      match decl with
      | CXXRecordDecl (_, _, _, _, _, _, record_info, cxx_info)
      | ClassTemplateSpecializationDecl (_, _, _, _, _, _, record_info, cxx_info, _, _, _) ->
          record_info.rdi_is_complete_definition
          && (not record_info.rdi_is_dependent_type)
          && cxx_info.xrdi_is_pod && List.is_empty cxx_info.xrdi_bases
          && List.is_empty cxx_info.xrdi_vbases
          && List.is_empty cxx_info.xrdi_transitive_vbases
          && List.is_empty (CAst_utils.get_record_fields decl)
      | _ ->
          false )


let add_var_to_locals procdesc var_decl typ pvar =
  let open Clang_ast_t in
  match var_decl with
  | VarDecl (decl_info, _, qual_type, vdi)
  | BindingDecl (decl_info, _, qual_type, {binding_var= Some vdi})
  | DecompositionDecl (decl_info, _, qual_type, vdi, _)
  | VarTemplateSpecializationDecl (_, decl_info, _, qual_type, vdi) ->
      if not vdi.Clang_ast_t.vdi_is_global then
        let modify_in_block = has_block_attribute decl_info in
        let is_constexpr =
          vdi.Clang_ast_t.vdi_is_constexpr
          || (Typ.is_const typ.Typ.quals && vdi.Clang_ast_t.vdi_is_init_expr_cxx11_constant)
        in
        let is_declared_unused =
          (* clang's error recovery drops most uses of an invalid declaration from the AST *)
          decl_info.di_is_invalid_decl
          || List.exists decl_info.di_attributes ~f:(function `UnusedAttr _ -> true | _ -> false)
        in
        let is_structured_binding = match var_decl with BindingDecl _ -> true | _ -> false in
        let has_cleanup_attribute =
          List.exists decl_info.di_attributes ~f:(function `CleanupAttr _ -> true | _ -> false)
        in
        let var_data =
          { (ProcAttributes.default_var_data pvar typ) with
            modify_in_block
          ; is_declared_unused
          ; is_empty_pod_reference_only= is_empty_pod_reference_only decl_info qual_type
          ; is_constexpr
          ; is_structured_binding
          ; has_cleanup_attribute }
        in
        Procdesc.append_locals procdesc [var_data]
  | BindingDecl (_, _, _, {binding_var= None}) ->
      ()
  | _ ->
      assert false


(* The context here is of the method that contains the block *)
let sil_var_of_captured_var (context : CContext.t) source_range procname decl_ref =
  let is_block_inside_objc_class_method = CContext.is_objc_class_method context in
  let var_opt =
    match decl_ref with
    | {Clang_ast_t.dr_name= Some {Clang_ast_t.ni_name}} ->
        (* In Objective-C class methods, self is not the standard self instance, since in this
           context we don't have an instance. Instead it is used to get the class of the method.
           We translate this variables in a different way than normal, we don't treat them as
           variables in Sil, instead we remove them and get the class directly in the frontend.
           For that reason, we shouldn't add them as captured variables of blocks, since they
           don't appear anywhere else in the translation. *)
        if is_block_inside_objc_class_method && String.equal ni_name CFrontend_config.self then None
        else Some (sil_var_of_decl_ref context source_range decl_ref procname)
    | _ ->
        assert false
  in
  let typ_opt =
    CType_decl.type_of_captured_var context.CContext.tenv ~is_block_inside_objc_class_method
      decl_ref
  in
  match (var_opt, typ_opt) with
  | Some var, Some typ ->
      let modify_in_block, captured_from =
        match CAst_utils.get_decl decl_ref.Clang_ast_t.dr_decl_pointer with
        | Some (VarDecl (decl_info, _, _, _)) ->
            let loc =
              CLocation.location_of_decl_info context.translation_unit_context.source_file decl_info
            in
            (has_block_attribute decl_info, Some {CapturedVar.loc; is_formal= None})
        | Some (ParmVarDecl (decl_info, _, _, _)) -> (
            let loc =
              CLocation.location_of_decl_info context.translation_unit_context.source_file decl_info
            in
            match CAst_utils.get_decl_opt decl_info.Clang_ast_t.di_parent_pointer with
            | Some (FunctionDecl _ as decl)
            | Some (CXXConstructorDecl _ as decl)
            | Some (CXXMethodDecl _ as decl)
            | Some (CXXConversionDecl _ as decl)
            | Some (CXXDestructorDecl _ as decl)
            | Some (ObjCMethodDecl _ as decl)
            | Some (BlockDecl _ as decl) ->
                let procname = CType_decl.CProcname.from_decl ~tenv:context.CContext.tenv decl in
                (has_block_attribute decl_info, Some {CapturedVar.loc; is_formal= Some procname})
            | _ ->
                (has_block_attribute decl_info, Some {CapturedVar.loc; is_formal= None}) )
        | _ ->
            (false, None)
      in
      Some (var, typ, modify_in_block, captured_from)
  | None, None ->
      None
  | _ ->
      Logging.die InternalError
        "Not possible case, captured variable and its type should both be available or not at %s"
        (Clang_ast_j.string_of_source_range source_range)


(* Returns a list of captured variables as sil variables. *)
let captured_vars_from_block_info context source_range captured_vars =
  let procname = Procdesc.get_proc_name context.CContext.procdesc in
  let cv_decl_ref_list =
    List.map ~f:(fun cv -> Option.value_exn cv.Clang_ast_t.bcv_variable) captured_vars
  in
  List.filter_map ~f:(sil_var_of_captured_var context source_range procname) cv_decl_ref_list


let mk_temp_sil_var_for_expr context ~name ~clang_pointer expr_info =
  match Stdlib.Hashtbl.find_opt context.CContext.temporary_names clang_pointer with
  | Some pvar_typ ->
      pvar_typ
  | None ->
      let qual_type = expr_info.Clang_ast_t.ei_qual_type in
      let typ = CType_decl.qual_type_to_sil_type context.CContext.tenv qual_type in
      let pvar_typ = (mk_temp_sil_var context.CContext.procdesc ~name, typ) in
      Stdlib.Hashtbl.add context.CContext.temporary_names clang_pointer pvar_typ ;
      pvar_typ


let materialize_cpp_temporary context stmt_info expr_info =
  (* the type we get here is a 'best effort' type - the translation may decide to use different type
     later *)
  mk_temp_sil_var_for_expr context ~name:Pvar.materialized_cpp_temporary
    ~clang_pointer:stmt_info.Clang_ast_t.si_pointer expr_info
