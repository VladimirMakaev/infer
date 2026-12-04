(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2

let source_range ?(is_macro = true) ?(line = Some 42) ?(column = Some 7) () =
  let location : Clang_ast_t.source_location =
    { sl_file= Some "/macro_locals.cpp"
    ; sl_line= line
    ; sl_column= column
    ; sl_is_macro= is_macro
    ; sl_macro_file= (if is_macro then Some "/macro_locals.cpp" else None)
    ; sl_macro_line= (if is_macro then Some 1 else None) }
  in
  (location, location)


let int_type : Clang_ast_t.qual_type =
  { qt_type_ptr= Clang_ast_extend.Builtin `Int
  ; qt_is_const= false
  ; qt_is_volatile= false
  ; qt_is_restrict= false }


let variable ?(is_macro = true) ?(line = Some 42) ?(column = Some 7)
    ?(var_info = Ast_expressions.default_var_decl_info) pointer =
  let stmt_info : Clang_ast_t.stmt_info =
    {si_pointer= pointer; si_source_range= source_range ~is_macro ~line ~column ()}
  in
  Clang_ast_t.VarDecl
    ( Ast_expressions.create_decl_info stmt_info pointer
    , Ast_expressions.create_named_decl_info "item"
    , int_type
    , var_info )


let parts = function
  | Clang_ast_t.VarDecl (info, name, qual_type, var_info) ->
      (info, name, qual_type, var_info)
  | _ ->
      assert false


let context ?(procname = Procname.from_string_c_fun "macro_locals_test") ?outer ?(captured = []) ()
    =
  let source_file = SourceFile.invalid "macro_locals.cpp" in
  let attributes = {(ProcAttributes.default source_file procname) with captured} in
  let translation_unit : CFrontend_config.translation_unit_context =
    {lang= CPP; source_file; integer_type_widths= IntegerWidths.java; is_objc_arc_on= false}
  in
  CContext.create_context translation_unit (Tenv.create ()) (Cfg.create ())
    (Procdesc.from_proc_attributes attributes)
    CContext.ContextNoCls None outer


let pvar context decl =
  CVar_decl.sil_var_of_decl context decl (Procdesc.get_proc_name context.CContext.procdesc)


let with_decls decls f =
  let table = ClangPointers.pointer_decl_table in
  let previous =
    List.map decls ~f:(fun decl ->
        let pointer = (Clang_ast_proj.get_decl_tuple decl).Clang_ast_t.di_pointer in
        let saved = IInt.Hash.find_opt table pointer in
        IInt.Hash.replace table pointer decl ;
        (pointer, saved) )
  in
  Exn.protect ~f ~finally:(fun () ->
      List.iter previous ~f:(fun (pointer, saved) ->
          match saved with
          | Some decl ->
              IInt.Hash.replace table pointer decl
          | None ->
              IInt.Hash.remove table pointer ) )


let decl_ref decl =
  let info, name, qual_type, _ = parts decl in
  { Clang_ast_t.dr_kind= `Var
  ; dr_decl_pointer= info.di_pointer
  ; dr_name= Some name
  ; dr_is_hidden= false
  ; dr_qual_type= Some qual_type }


let referenced context decl =
  CVar_decl.sil_var_of_decl_ref context
    (source_range ~is_macro:false ~line:(Some 99) ~column:(Some 30) ())
    (decl_ref decl)
    (Procdesc.get_proc_name context.CContext.procdesc)


let assert_same left right = assert_equal ~cmp:Pvar.equal ~printer:Pvar.to_string left right

let assert_distinct left right =
  assert_bool "distinct declarations share a Pvar" (not (Pvar.equal left right))


(* [index entries f] runs [f] with the same-name index of a translation unit whose local
   declarations are [entries]: (ids of the enclosing procedures, innermost first; declaration) *)
let with_index entries f =
  CVar_decl.index_locals entries ;
  Exn.protect ~f ~finally:(fun () -> CVar_decl.index_locals [])


let legacy context ?(position = "42:7") () =
  Pvar.mk
    (Mangled.mangled "item" (Utils.string_crc_hex32 position))
    (Procdesc.get_proc_name context.CContext.procdesc)


let full_name pvar = Mangled.to_string_full (Pvar.get_name pvar)

let same_expansion_distinct _ =
  let context = context () in
  let outer, inner = (variable 11, variable 12) in
  with_decls [outer; inner] (fun () ->
      with_index
        [([0], outer); ([0], inner)]
        (fun () ->
          assert_distinct (pvar context outer) (pvar context inner) ;
          assert_same (pvar context outer) (referenced context outer) ;
          assert_same (pvar context inner) (referenced context inner) ;
          (* the first declaration keeps the usual name, the next one is ranked *)
          assert_same (legacy context ()) (pvar context outer) ;
          assert_same (legacy context ~position:"42:7#1" ()) (pvar context inner) ) )


let spelling_independent _ =
  (* the first token of a declaration can be spelled in a predefined macro, on the command line or
     in a token paste: the location is then not marked as a macro one, but the locals of the
     expansion still share its coordinates *)
  let context = context () in
  let outer, inner = (variable ~is_macro:false 11, variable ~is_macro:false 12) in
  with_decls [outer; inner] (fun () ->
      with_index
        [([0], outer); ([0], inner)]
        (fun () ->
          assert_distinct (pvar context outer) (pvar context inner) ;
          assert_same (pvar context inner) (referenced context inner) ) )


let repeated_reference _ =
  let context = context () in
  let decl = variable 11 in
  with_decls [decl] (fun () ->
      with_index
        [([0], decl)]
        (fun () ->
          let expected = pvar context decl in
          assert_same expected (referenced context decl) ;
          assert_same expected (referenced context decl) ;
          let info, name, qual_type, var_info = parts decl in
          let copy =
            Clang_ast_t.VarDecl ({info with di_is_used= false}, name, qual_type, var_info)
          in
          assert_same expected (pvar context copy) ) )


let reference_order _ =
  let context = context () in
  let first, second = (variable 11, variable 12) in
  with_decls [first; second] (fun () ->
      with_index
        [([0], first); ([0], second)]
        (fun () ->
          let before = referenced context second in
          ignore (pvar context first) ;
          assert_same before (pvar context second) ;
          assert_distinct before (pvar context first) ) )


let unambiguous_names_unchanged _ =
  let context = context () in
  let first, other_column = (variable 11, variable ~column:(Some 8) 12) in
  let unindexed = variable ~is_macro:false 13 in
  with_index
    [([0], first); ([0], other_column)]
    (fun () ->
      assert_same (legacy context ()) (pvar context first) ;
      assert_same (legacy context ~position:"42:8" ()) (pvar context other_column) ;
      assert_same (legacy context ()) (pvar context unindexed) )


let stable_across_translation_units _ =
  (* The same function in two translation units: in the second one, an unrelated procedure with a
     same-named local comes first and every declaration has another exporter ID. The function has
     two same-named locals in one expansion and a lambda that declares a third one. *)
  let context = context () in
  let names entries decls =
    with_index entries (fun () -> List.map decls ~f:(fun decl -> full_name (pvar context decl)))
  in
  let first_tu =
    let outer, inner, in_lambda = (variable 11, variable 12, variable 13) in
    names [([0], outer); ([0], inner); ([1; 0], in_lambda)] [outer; inner; in_lambda]
  in
  let second_tu =
    let unrelated = variable 50 in
    let outer, inner, in_lambda = (variable 71, variable 72, variable 73) in
    names
      [([0], unrelated); ([1], outer); ([1], inner); ([2; 1], in_lambda)]
      [outer; inner; in_lambda]
  in
  assert_equal ~printer:(String.concat ~sep:", ") first_tu second_tu ;
  assert_bool "the three locals must have three names"
    (Int.equal (List.length (List.dedup_and_sort ~compare:String.compare first_tu)) 3)


let nested_local_distinct_from_capture _ =
  (* a lambda or block that declares a local of the same name as the enclosing local it captures *)
  let context = context () in
  let captured, own = (variable 11, variable 12) in
  with_decls [captured; own] (fun () ->
      with_index
        [([0], captured); ([1; 0], own)]
        (fun () ->
          assert_same (legacy context ()) (pvar context captured) ;
          assert_distinct (pvar context captured) (pvar context own) ) )


let sibling_procedures_independent _ =
  (* template instantiations of a generic lambda are siblings: the instantiations that a
     translation unit happens to need must not rename the locals of the others *)
  let context = context () in
  let first, second, third = (variable 11, variable 12, variable 13) in
  let name_of_third entries = with_index entries (fun () -> full_name (pvar context third)) in
  let alone = name_of_third [([3; 0], third)] in
  let after_siblings = name_of_third [([1; 0], first); ([2; 0], second); ([3; 0], third)] in
  assert_equal ~printer:Fn.id alone after_siblings ;
  assert_equal ~printer:Fn.id (full_name (legacy context ())) alone


let duplicate_entries_counted_once _ =
  let context = context () in
  let decl = variable 11 in
  with_index
    [([0], decl); ([0], decl)]
    (fun () -> assert_same (legacy context ()) (pvar context decl))


let index_replaced_per_translation_unit _ =
  let context = context () in
  let outer, inner = (variable 11, variable 12) in
  with_index [([0], outer); ([0], inner)] (fun () -> ignore (pvar context inner)) ;
  assert_same (legacy context ()) (pvar context inner)


let owners_from_declaration_contexts _ =
  (* 1: the translation unit. A namespace-scope lambda (call operator 10, class 11) whose body has
     a nested lambda (call operator 20, class 21); a record (40) with a lambda in a default member
     initializer (call operator 30, class 31) and a constructor (50); a function (72) with a local
     class (71) whose method (70) has a lambda (call operator 80, class 81); a malformed cycle of
     lambda classes (60, 61). *)
  let parents =
    [ (10, 11)
    ; (11, 1)
    ; (20, 21)
    ; (21, 10)
    ; (30, 31)
    ; (31, 40)
    ; (40, 1)
    ; (50, 40)
    ; (70, 71)
    ; (71, 72)
    ; (80, 81)
    ; (81, 70)
    ; (60, 61)
    ; (61, 60)
    ; (62, 60) ]
  in
  let owners =
    CVar_decl.index_owners ~parents ~procedures:[10; 20; 30; 50; 62; 70; 72; 80]
      ~lambda_classes:[11; 21; 31; 60; 61; 81]
      [ (10, "outer_local")
      ; (20, "nested_local")
      ; (30, "initializer_local")
      ; (50, "constructor_local")
      ; (70, "local_class_method_local")
      ; (80, "lambda_in_local_class_local")
      ; (62, "cycle_free") ]
  in
  assert_equal
    ~printer:(fun l ->
      List.map l ~f:(fun (ids, name) ->
          Printf.sprintf "%s:[%s]" name (String.concat ~sep:";" (List.map ids ~f:Int.to_string)) )
      |> String.concat ~sep:" " )
    [ ([10], "outer_local")
    ; ([20; 10], "nested_local")
    ; ([30], "initializer_local")
    ; ([50], "constructor_local")
    ; ([70], "local_class_method_local")
    ; ([80; 70], "lambda_in_local_class_local")
    ; ([62], "cycle_free") ]
    owners


let missing_coordinates _ =
  let context = context () in
  List.iter
    [(None, None); (Some 42, None)]
    ~f:(fun (line, column) ->
      let first, second = (variable ~line ~column 11, variable ~line ~column 12) in
      with_index
        [([0], first); ([0], second)]
        (fun () -> assert_distinct (pvar context first) (pvar context second)) )


let synthetic_and_formal_names_unchanged _ =
  let context = context () in
  List.iter [0; -1] ~f:(fun pointer ->
      let decl = variable pointer in
      let other = variable pointer in
      with_index
        [([0], decl); ([0], other)]
        (fun () -> assert_same (pvar context (variable ~is_macro:false pointer)) (pvar context decl)) ;
      (* BindingDecl without backing VarDecl reaches the mangling helper directly. *)
      let binding is_macro =
        let info, name, qual_type, _ = parts (variable ~is_macro pointer) in
        Clang_ast_t.BindingDecl
          (info, name, qual_type, {binding_var= None; decomposed_decl= None; binding_expr= None})
      in
      assert_same (pvar context (binding false)) (pvar context (binding true)) ) ;
  let formal is_macro =
    let info, name, qual_type, var_info = parts (variable ~is_macro 11) in
    Clang_ast_t.ParmVarDecl
      (info, name, qual_type, {var_info with vdi_parm_index_in_function= Some 0})
  in
  with_index
    [([0], variable 12)]
    (fun () -> assert_same (pvar context (formal false)) (pvar context (formal true)))


let global_and_static_names_unchanged _ =
  let context = context () in
  List.iter [false; true] ~f:(fun is_static ->
      let var_info =
        { Ast_expressions.default_var_decl_info with
          vdi_is_global= true
        ; vdi_is_static= is_static
        ; vdi_is_static_local= is_static }
      in
      let first, second = (variable ~var_info 11, variable ~var_info 12) in
      with_index
        [([0], first); ([0], second)]
        (fun () ->
          assert_same (pvar context (variable ~is_macro:false ~var_info 11)) (pvar context first) ;
          assert_same (pvar context first) (pvar context second) ) )


let captures_retain_declaration_identity _ =
  let context = context () in
  let outer, inner = (variable 11, variable 12) in
  with_decls [outer; inner] (fun () ->
      with_index
        [([0], outer); ([0], inner)]
        (fun () ->
          let capture decl =
            CVar_decl.sil_var_of_captured_var context (source_range ())
              (Procdesc.get_proc_name context.procdesc)
              (decl_ref decl)
            |> Option.value_exn
          in
          let first, first_type, _, _ = capture outer in
          let second, second_type, _, _ = capture inner in
          assert_same first (pvar context outer) ;
          assert_same second (pvar context inner) ;
          assert_distinct first second ;
          assert_bool "captured type changed"
            (Typ.equal first_type StdTyp.int && Typ.equal second_type StdTyp.int) ) )


let block_shadow_does_not_rebind_capture _ =
  let outer_context = context () in
  let outer, inner = (variable 11, variable 12) in
  with_decls [outer; inner] (fun () ->
      with_index
        [([0], outer); ([1; 0], inner)]
        (fun () ->
          let captured_pvar = pvar outer_context outer in
          let captured : CapturedVar.t =
            { pvar= captured_pvar
            ; typ= StdTyp.int
            ; capture_mode= ByValue
            ; captured_from= None
            ; context_info= None }
          in
          let block =
            context ~procname:Procname.empty_block ~outer:outer_context ~captured:[captured] ()
          in
          assert_same captured_pvar (referenced block outer) ;
          assert_same (pvar block inner) (referenced block inner) ;
          assert_distinct captured_pvar (referenced block inner) ) )


let bindings_distinct _ =
  let context = context () in
  let binding pointer binding_var =
    let info, name, qual_type, _ = parts (variable pointer) in
    Clang_ast_t.BindingDecl
      (info, name, qual_type, {binding_var; decomposed_decl= None; binding_expr= None})
  in
  List.iter [None; Some Ast_expressions.default_var_decl_info] ~f:(fun binding_var ->
      let first, second = (binding 11 binding_var, binding 12 binding_var) in
      with_index
        [([0], first); ([0], second)]
        (fun () -> assert_distinct (pvar context first) (pvar context second)) )


let decomposition_temporary_unchanged _ =
  let context = context () in
  let decomposed pointer =
    let info, name, qual_type, var_info = parts (variable pointer) in
    Clang_ast_t.DecompositionDecl (info, name, qual_type, var_info, [])
  in
  let first = pvar context (decomposed 11) in
  assert_same first (pvar context (decomposed 11)) ;
  assert_distinct first (pvar context (decomposed 12))


let omp_private_copy_preserved _ =
  let context = context () in
  let first, second = (variable 11, variable 12) in
  let copy = Pvar.mk_tmp "omp_private" (Procdesc.get_proc_name context.procdesc) in
  context.omp_private_copies <- IInt.Map.add 11 copy context.omp_private_copies ;
  with_decls [first; second] (fun () ->
      with_index
        [([0], first); ([0], second)]
        (fun () ->
          assert_same copy (referenced context first) ;
          assert_same (pvar context second) (referenced context second) ;
          assert_distinct copy (referenced context second) ) )


let tests =
  "same_name_local_declarations"
  >::: [ "distinct_declarations_at_same_expansion" >:: same_expansion_distinct
       ; "independent_of_spelling_location" >:: spelling_independent
       ; "repeated_refs_and_declaration_copy" >:: repeated_reference
       ; "refs_before_declaration_visit" >:: reference_order
       ; "unambiguous_names_unchanged" >:: unambiguous_names_unchanged
       ; "stable_across_translation_units" >:: stable_across_translation_units
       ; "nested_local_distinct_from_capture" >:: nested_local_distinct_from_capture
       ; "sibling_procedures_independent" >:: sibling_procedures_independent
       ; "duplicate_entries_counted_once" >:: duplicate_entries_counted_once
       ; "index_replaced_per_translation_unit" >:: index_replaced_per_translation_unit
       ; "owners_from_declaration_contexts" >:: owners_from_declaration_contexts
       ; "missing_coordinates" >:: missing_coordinates
       ; "synthetic_and_formal_names_unchanged" >:: synthetic_and_formal_names_unchanged
       ; "global_and_static_names_unchanged" >:: global_and_static_names_unchanged
       ; "captured_declaration_identity" >:: captures_retain_declaration_identity
       ; "block_shadow_does_not_rebind_capture" >:: block_shadow_does_not_rebind_capture
       ; "bindings_distinct" >:: bindings_distinct
       ; "decomposition_temporary_unchanged" >:: decomposition_temporary_unchanged
       ; "omp_private_copy_preserved" >:: omp_private_copy_preserved ]
