(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Clang records which types are references in the source ([Typ.quals.is_reference]): [T&] and
   [T&&] are, while a pointer is not, nor is a reference the frontend makes up, such as the
   pointer it passes a by-value record through. Pulse reads it: a user-declared [operator=] taking
   a non-const [T&] transfers rather than copies, and a copy from a [const T&] is told apart. The
   pointer kind does not say it, so it is written as the qualifier [.reference] and read back:
   on a formal, a local and a field, and also on the declaration made from a call, whose formal
   types the reader gives the call's arguments. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.create ~check_abs_path:false "A.cpp"

let loc = Location.none sourcefile

let class_a =
  Typ.CppClass
    {name= QualifiedCppName.of_list ["A"]; template_spec_info= NoTemplate; is_union= false}


let struct_a = Typ.mk_struct class_a

let reference kind = Typ.mk ~quals:(Typ.mk_type_quals ~is_reference:true ()) (Tptr (struct_a, kind))

(* the formals of [void take(A& lref, A&& rref, A* ptr, A byval)], the last one passed as the
   frontend passes a record by value: through a reference that is not one in the source *)
let formals =
  [ ("lref", reference Pk_lvalue_reference)
  ; ("rref", reference Pk_rvalue_reference)
  ; ("ptr", Typ.mk_ptr struct_a)
  ; ("byval", Typ.mk (Tptr (struct_a, Pk_lvalue_reference))) ]


let take = Procname.from_string_c_fun "take"

(* [void use(A&)], which the module only calls: it is declared from the call *)
let use = Procname.from_string_c_fun "use"

let sil_program () =
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv ~annots:Annot.Class.cpp
    ~fields:
      [ Struct.mk_field (Fieldname.make class_a "f") StdTyp.int
      ; (* the field [A& r] *)
        Struct.mk_field (Fieldname.make class_a "r") (reference Pk_lvalue_reference) ]
    class_a
  |> ignore ;
  let cfg = Cfg.create () in
  let attrs =
    { (ProcAttributes.default sourcefile take) with
      is_defined= true
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; locals=
        (* the local [A& alias] *)
        [ { ProcAttributes.name= Mangled.from_string "alias"
          ; typ= reference Pk_lvalue_reference
          ; modify_in_block= false
          ; is_constexpr= false
          ; is_declared_unused= false
          ; is_empty_pod_reference_only= false
          ; is_structured_binding= false
          ; has_cleanup_attribute= false
          ; tmp_id= None } ]
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  (* a load of the reference [lref], whose type is written where it occurs *)
  let id = Ident.create Ident.knormal 0 in
  let body =
    node (Stmt_node MethodBody)
      [ Sil.Load
          { id
          ; e= Exp.Lvar (Pvar.mk (Mangled.from_string "lref") take)
          ; typ= reference Pk_lvalue_reference
          ; loc }
      ; Sil.Call
          ( (Ident.create Ident.knormal 1, StdTyp.void)
          , Exp.Const (Cfun use)
          , [(Exp.Var id, reference Pk_lvalue_reference)]
          , loc
          , CallFlags.default ) ]
  in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  (tenv, cfg)


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg; tenv} : TextualParser.TextualFile.sil), _) -> (cfg, tenv))
  |> Result.map_error ~f:snd


let is_reference (typ : Typ.t) = Typ.is_reference_on_source typ.quals

let pp_typ fmt (typ : Typ.t) =
  F.fprintf fmt "%a%s" (Typ.pp_full Pp.text) typ (if is_reference typ then " (a reference)" else "")


let%expect_test "which types are references is written and read back" =
  let tenv, cfg = sil_program () in
  let text = TextualOfSil.to_string ~lang:C ~filename:"A.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"define"
      || String.is_prefix line ~prefix:"declare"
      || String.is_prefix line ~prefix:"type"
      || String.is_substring line ~substring:"= load" )
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  let textual_file = Textual.SourceFile.create "A.sil" in
  match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok (back, back_tenv) ->
      let pdesc = Procname.Hash.find back take in
      List.iter2_exn formals (Procdesc.get_formals pdesc) ~f:(fun (name, before) (_, after, _) ->
          printf "%s: %a%s@\n" name pp_typ after
            ( if Bool.equal (is_reference before) (is_reference after) then ""
              else F.asprintf " (captured %a)" pp_typ before ) ) ;
      List.iter (Procdesc.get_locals pdesc) ~f:(fun {ProcAttributes.name; typ} ->
          printf "local %a: %a@\n" Mangled.pp name pp_typ typ ) ;
      Tenv.lookup back_tenv class_a
      |> Option.value_map ~default:[] ~f:(fun (str : Struct.t) -> str.fields)
      |> List.iter ~f:(fun {Struct.name; typ} ->
          printf "field %a: %a@\n" Fieldname.pp name pp_typ typ ) ;
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Load {typ} ->
              printf "load: %a@\n" pp_typ typ
          | Call (_, Const (Cfun callee), args, _, _) ->
              List.iter args ~f:(fun (_, typ) ->
                  printf "argument of %a: %a@\n" Procname.pp callee pp_typ typ )
          | _ ->
              () )
        pdesc ;
      [%expect
        {|
        declare use(.reference .lvalue_reference *A) : void
        type A = .annot = "Cpp-Class" {f: int; r: .reference .lvalue_reference *A}
        define .source_file = "DUMMY from src/base/Location.ml" take(lref: .reference .by_value .lvalue_reference *A, rref: .reference .by_value .rvalue_reference *A, ptr: *A, byval: .by_value .lvalue_reference *A) : void {
        n0:.reference .lvalue_reference *A = load &lref @?
        lref: A& (a reference)
        rref: A&& (a reference)
        ptr: A*
        byval: A&
        local alias: A& (a reference)
        field f: int
        field r: A& (a reference)
        load: A& (a reference)
        argument of use: A& (a reference)
        |}]


(* [void use_const(const A&)], which the module only calls, and [void look(const A& a)], declared
   with its formals; [caller(const A& a)] passes [a] to both. A declaration made from a call keeps
   the argument's [.reference] but not its [const], which says nothing about the formal; the
   callee's own formal gives its [const] back, the pointer kinds being the same. The argument of
   [use_const], whose declared formal lost the [const], is written with its type in the call, and
   reads back as passed. *)
let%expect_test "a call site declares its callee with the argument's reference, without its const" =
  let tenv, _ = sil_program () in
  let cfg = Cfg.create () in
  let const_a = Typ.mk ~quals:(Typ.mk_type_quals ~is_const:true ()) (Tstruct class_a) in
  let const_ref =
    Typ.mk ~quals:(Typ.mk_type_quals ~is_reference:true ()) (Tptr (const_a, Pk_lvalue_reference))
  in
  let use_const = Procname.from_string_c_fun "use_const" in
  let look = Procname.from_string_c_fun "look" in
  (* clang records a [const A&] formal as a reference to const *)
  Cfg.create_proc_desc cfg
    { (ProcAttributes.default sourcefile look) with
      formals= [(Mangled.from_string "a", const_ref, Annot.Item.empty)]
    ; const_formals= [0]
    ; reference_formals= [0]
    ; ret_type= StdTyp.void }
  |> ignore ;
  let caller = Procname.from_string_c_fun "caller" in
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile caller) with
        is_defined= true
      ; formals= [(Mangled.from_string "a", const_ref, Annot.Item.empty)]
      ; const_formals= [0]
      ; reference_formals= [0]
      ; ret_type= StdTyp.void }
  in
  let id n = Ident.create Ident.knormal n in
  let call ret callee =
    Sil.Call
      ( (id ret, StdTyp.void)
      , Exp.Const (Cfun callee)
      , [(Exp.Var (id 0), const_ref)]
      , loc
      , CallFlags.default )
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body =
    node (Stmt_node MethodBody)
      [ Sil.Load
          {id= id 0; e= Exp.Lvar (Pvar.mk (Mangled.from_string "a") caller); typ= const_ref; loc}
      ; call 1 use_const
      ; call 2 look ]
  in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let text = TextualOfSil.to_string ~lang:C ~filename:"A.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"declare")
  |> List.iter ~f:print_endline ;
  let textual_file = Textual.SourceFile.create "A.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok (back, _) ->
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Call (_, Const (Cfun callee), args, _, _) ->
              List.iter args ~f:(fun (_, typ) ->
                  printf "argument of %a: %a@\n" Procname.pp callee pp_typ typ )
          | _ ->
              () )
        (Procname.Hash.find back caller) ) ;
  [%expect
    {|
    declare look(a: .reference .const_pointee .lvalue_reference *.constant A) : void
    declare use_const(.reference .lvalue_reference *A) : void
    argument of use_const: A const & (a reference)
    argument of look: A const & (a reference)
    |}]
