(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend builds a C++ lambda object with a SIL closure: the lambda's [operator()] and
   the variables it captures, by reference or by value, each with its type. The [operator()] lists
   the same variables, which its body reads. Reading the Textual back must give the same closure and
   the same captured variables of the [operator()], so that the analyses model the lambda's captured
   fields as they do natively. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "lambda.cpp"

let loc = Location.none sourcefile

let lambda_class =
  Typ.Name.Cpp.from_qual_name NoTemplate ~is_union:false
    (QualifiedCppName.of_list ["lambda_lambda.cpp:3_1a2b3c4d"])


let local name typ : ProcAttributes.var_data =
  { name
  ; typ
  ; modify_in_block= false
  ; is_constexpr= false
  ; is_declared_unused= false
  ; is_empty_pod_reference_only= false
  ; is_structured_binding= false
  ; has_cleanup_attribute= false
  ; tmp_id= None }


let define ?(captured = []) cfg pname ~formals ~locals instrs =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; ret_type= StdTyp.void
    ; loc
    ; formals= List.map formals ~f:(fun (name, typ) -> (name, typ, Annot.Item.empty))
    ; locals
    ; captured }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let exit = node Exit_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


(* the closures stored by the procedures of [cfg] *)
let closures cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _ (instr : Sil.instr) ->
          match instr with Store {e2= Closure _ as closure} -> closure :: acc | _ -> acc ) )


(* the same closure, up to the stamps of the identifiers, which the round trip renames *)
let same_closure (e1 : Exp.t) (e2 : Exp.t) =
  match (e1, e2) with
  | Closure {name= n1; captured_vars= c1}, Closure {name= n2; captured_vars= c2} -> (
      Procname.equal n1 n2
      &&
      match
        List.for_all2 c1 c2 ~f:(fun (x1, v1) (x2, v2) ->
            CapturedVar.equal v1 v2
            && match (x1, x2) with Exp.Var _, Exp.Var _ -> true | _ -> Exp.equal x1 x2 )
      with
      | Ok same ->
          same
      | Unequal_lengths ->
          false )
  | _ ->
      false


let%expect_test "a C++ lambda reads back as the same SIL closure" =
  let cfg = Cfg.create () in
  let operator =
    Procname.ObjC_Cpp
      (Procname.ObjC_Cpp.make lambda_class "operator()" (CPPMethod (Some "5747824619435856085"))
         NoTemplate [] )
  in
  let caller = Procname.from_string_c_fun "use_lambda" in
  let a = Mangled.mangled "a" "0" in
  let b = Mangled.mangled "b" "6a2b13ee7a2a3bfe0b4ac0ec3f8aef33" in
  (* the body of the lambda reads the variables it captures, variables of its [operator()] *)
  let body_captured =
    [ { CapturedVar.pvar= Pvar.mk a operator
      ; typ= Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference StdTyp.int
      ; capture_mode= ByReference
      ; captured_from= None
      ; context_info= None }
    ; { CapturedVar.pvar= Pvar.mk b operator
      ; typ= StdTyp.int
      ; capture_mode= ByValue
      ; captured_from= None
      ; context_info= None } ]
  in
  define cfg operator ~captured:body_captured
    ~formals:[(Mangled.this, Typ.mk_ptr (Typ.mk_struct lambda_class))]
    ~locals:[]
    (List.map body_captured ~f:(fun {CapturedVar.pvar; typ} ->
         Sil.Load {id= Ident.create_fresh Ident.knormal; e= Exp.Lvar pvar; typ; loc} ) ) ;
  let f = Mangled.mangled "f" "0c8d61b0f2d30b2d4ddf95ddd96e4f31" in
  let id = Ident.create_fresh Ident.knormal in
  let closure =
    Exp.Closure
      { name= operator
      ; captured_vars=
          [ ( Exp.Lvar (Pvar.mk a caller)
            , { CapturedVar.pvar= Pvar.mk a caller
              ; typ= Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference StdTyp.int
              ; capture_mode= ByReference
              ; captured_from= None
              ; context_info= None } )
          ; ( Exp.Var id
            , { CapturedVar.pvar= Pvar.mk b caller
              ; typ= StdTyp.int
              ; capture_mode= ByValue
              ; captured_from= None
              ; context_info= None } ) ] }
  in
  define cfg caller
    ~formals:[(a, StdTyp.int)]
    ~locals:[local f (Typ.mk_struct lambda_class)]
    [ (* [b] is an init-capture, [[b = 1]]: a variable of the caller that is none of its locals *)
      Sil.Store {e1= Exp.Lvar (Pvar.mk b caller); typ= StdTyp.int; e2= Exp.one; loc}
    ; Sil.Load {id; e= Exp.Lvar (Pvar.mk b caller); typ= StdTyp.int; loc}
    ; Sil.Store {e1= Exp.Lvar (Pvar.mk f caller); typ= Typ.mk_struct lambda_class; e2= closure; loc}
    ] ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"lambda.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  let textual_file = Textual.SourceFile.create "lambda.sil" in
  ( match
      let open IResult.Let_syntax in
      let* module_ = TextualParser.parse_string textual_file text in
      let* module_ =
        TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd
      in
      TextualParser.TextualFile.textual_to_sil textual_file module_ |> Result.map_error ~f:snd
    with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string textual_file err)) )
  | Ok ({cfg= back}, _) ->
      Cfg.iter_sorted back ~f:(fun pdesc ->
          if Procname.equal (Procdesc.get_proc_name pdesc) caller then
            Procdesc.iter_instrs
              (fun _ (instr : Sil.instr) ->
                match instr with
                | Store {e1= Lvar pvar; e2= Const _} ->
                    F.printf "use_lambda initializes %s: %s@\n"
                      (Mangled.to_string_full (Pvar.get_name pvar))
                      (if Pvar.equal pvar (Pvar.mk b caller) then "the init-capture" else "ANOTHER")
                | _ ->
                    () )
              pdesc ;
          if Procname.equal (Procdesc.get_proc_name pdesc) operator then (
            F.printf "operator() captures: %s@\n"
              ( if List.equal CapturedVar.equal (Procdesc.get_captured pdesc) body_captured then
                  "the same"
                else "OTHERS" ) ;
            Procdesc.iter_instrs
              (fun _ (instr : Sil.instr) ->
                match instr with
                | Load {e= Lvar pvar} ->
                    F.printf "operator() reads %s: %s@\n"
                      (Mangled.to_string_full (Pvar.get_name pvar))
                      ( if
                          List.exists body_captured ~f:(fun {CapturedVar.pvar= captured} ->
                              Pvar.equal pvar captured )
                        then "a captured variable"
                        else "ANOTHER variable" )
                | _ ->
                    () )
              pdesc ) ) ;
      List.iter (closures back) ~f:(fun back_closure ->
          F.printf "%s@\n"
            (if same_closure back_closure closure then "same closure" else "ANOTHER closure") ;
          match back_closure with
          | Exp.Closure {name; captured_vars} ->
              F.printf "%a captures" Procname.pp name ;
              List.iter captured_vars ~f:(fun (_, {CapturedVar.pvar; typ; capture_mode}) ->
                  F.printf " %s:%a:%s"
                    (Mangled.to_string_full (Pvar.get_name pvar))
                    (Typ.pp_full Pp.text) typ
                    (CapturedVar.string_of_capture_mode capture_mode) ) ;
              F.printf "@\n"
          | _ ->
              () ) ) ;
  [%expect
    {|
    use_lambda initializes b{b{6a2b13ee7a2a3bfe0b4ac0ec3f8aef33}}: the init-capture
    operator() captures: the same
    operator() reads a{a{0}}: a captured variable
    operator() reads b{b{6a2b13ee7a2a3bfe0b4ac0ec3f8aef33}}: a captured variable
    same closure
    lambda_lambda.cpp:3_1a2b3c4d::operator() captures a{a{0}}:int&:by ref b{b{6a2b13ee7a2a3bfe0b4ac0ec3f8aef33}}:int:by value
    |}]


(* A C++ lambda can read a constexpr local of its enclosing function without capturing it: clang
   names it after its declaration, as a variable of the lambda's [operator()] that is neither one of
   its locals nor captured. It reads back as the same variable, and is not made a local. *)
let%expect_test "a lambda reads an uncaptured constexpr local of its enclosing function" =
  let cfg = Cfg.create () in
  let operator =
    Procname.ObjC_Cpp
      (Procname.ObjC_Cpp.make lambda_class "operator()" (CPPMethod (Some "8003459854744252099"))
         NoTemplate [] )
  in
  let x = Pvar.mk (Mangled.mangled "x" "aee0e4431f155feac9fe6577b6399bc5") operator in
  define cfg operator
    ~formals:[(Mangled.this, Typ.mk_ptr (Typ.mk_struct lambda_class))]
    ~locals:[]
    [Sil.Load {id= Ident.create_fresh Ident.knormal; e= Exp.Lvar x; typ= StdTyp.int; loc}] ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"lambda.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  let textual_file = Textual.SourceFile.create "lambda.sil" in
  ( match
      let open IResult.Let_syntax in
      let* module_ = TextualParser.parse_string textual_file text in
      let* module_ =
        TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd
      in
      TextualParser.TextualFile.textual_to_sil textual_file module_ |> Result.map_error ~f:snd
    with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string textual_file err)) )
  | Ok ({cfg= back}, _) ->
      Cfg.iter_sorted back ~f:(fun pdesc ->
          F.printf "locals: %d, captured: %d@\n"
            (List.length (Procdesc.get_locals pdesc))
            (List.length (Procdesc.get_captured pdesc)) ;
          Procdesc.iter_instrs
            (fun _ (instr : Sil.instr) ->
              match instr with
              | Load {e= Lvar pvar} ->
                  F.printf "reads %s: %s@\n"
                    (Mangled.to_string_full (Pvar.get_name pvar))
                    (if Pvar.equal pvar x then "the same variable" else "ANOTHER variable")
              | _ ->
                  () )
            pdesc ) ) ;
  [%expect
    {|
    locals: 0, captured: 0
    reads x{x{aee0e4431f155feac9fe6577b6399bc5}}: the same variable
    |}]
