(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The reader gives an argument of a call the type of its callee's formal. A native call keeps the
   type of each actual, which can differ from the formal in its qualifiers or its pointer kind
   only: a non-const object passed to a [const A&] formal, a reference in the source passed where
   the callee was declared from a call that passed none, or a pointer where a reference is
   declared. Pulse reads all three (a copy from a pointer to const is a copy from const, and from
   a [T&&] a copy from a movable value). Such an argument is written with its type in the call,
   [f(e : T)], and reads back with it; an argument that has its formal's type, or that differs
   from it in more, such as its class, is written without one. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.create ~check_abs_path:false "A.cpp"

let loc = Location.none sourcefile

let cpp_class name =
  Typ.CppClass
    {name= QualifiedCppName.of_list [name]; template_spec_info= NoTemplate; is_union= false}


(* two unrelated classes *)
let class_a = cpp_class "A"

let class_b = cpp_class "B"

let quals ~const ~reference = Typ.mk_type_quals ~is_const:const ~is_reference:reference ()

(* [A&], [A const&], with or without the source's reference *)
let ref_to ?(const = false) ~reference () =
  Typ.mk ~quals:(quals ~const:false ~reference)
    (Tptr (Typ.mk ~quals:(quals ~const ~reference:false) (Tstruct class_a), Pk_lvalue_reference))


let c_fun = Procname.from_string_c_fun

(* [void look(const A&)], [void peek(const A&)] and [void keep(A&)], declared only *)
let look = c_fun "look"

let peek = c_fun "peek"

let keep = c_fun "keep"

let f = c_fun "f"

let var name = Exp.Lvar (Pvar.mk (Mangled.from_string name) f)

(* the calls of [f]: callee, actual and the type of the actual in the call *)
let calls =
  [ (* a non-const object to a const formal *)
    (look, "x", ref_to ~reference:true ())
  ; (* a const object to the same formal: its type *)
    (look, "y", ref_to ~const:true ~reference:true ())
  ; (* a pointer to another class: more than the qualifiers and the kind differ, left to the
       formal *)
    (peek, "b", Typ.mk_ptr (Typ.mk_struct class_b))
  ; (* [peek] is declared from this call, with its own kind: a pointer where it takes a reference *)
    (peek, "x", Typ.mk_ptr (Typ.mk_struct class_a))
  ; (* [keep] is declared from this call, whose actual is no reference in the source *)
    (keep, "x", ref_to ~reference:false ())
  ; (* a reference in the source to the same formal *)
    (keep, "x", ref_to ~reference:true ()) ]


let local name typ : ProcAttributes.var_data =
  { name= Mangled.from_string name
  ; typ
  ; modify_in_block= false
  ; is_constexpr= false
  ; is_declared_unused= false
  ; is_empty_pod_reference_only= false
  ; is_structured_binding= false
  ; has_cleanup_attribute= false
  ; tmp_id= None }


let sil_program () =
  let tenv = Tenv.create () in
  List.iter [class_a; class_b] ~f:(fun class_ ->
      Tenv.mk_struct tenv ~annots:Annot.Class.cpp
        ~fields:[Struct.mk_field (Fieldname.make class_ "f") StdTyp.int]
        class_
      |> ignore ) ;
  let cfg = Cfg.create () in
  (* a reference formal, as clang records one: in [reference_formals], and in [const_formals]
     when it refers to const *)
  let declare ?(const = false) pname formal =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile pname) with
        formals= [(Mangled.from_string "a", formal, Annot.Item.empty)]
      ; const_formals= (if const then [0] else [])
      ; reference_formals= [0]
      ; ret_type= StdTyp.void }
    |> ignore
  in
  declare ~const:true look (ref_to ~const:true ~reference:true ()) ;
  declare ~const:true peek (ref_to ~const:true ~reference:true ()) ;
  declare keep (ref_to ~reference:true ()) ;
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile f) with
        is_defined= true
      ; locals=
          [ local "x" (Typ.mk_struct class_a)
          ; local "b" (Typ.mk_struct class_b)
          ; local "y" (Typ.mk ~quals:(quals ~const:true ~reference:false) (Tstruct class_a)) ]
      ; ret_type= StdTyp.void }
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body =
    node (Stmt_node MethodBody)
      (List.mapi calls ~f:(fun i (callee, actual, typ) ->
           Sil.Call
             ( (Ident.create Ident.knormal i, StdTyp.void)
             , Exp.Const (Cfun callee)
             , [(var actual, typ)]
             , loc
             , CallFlags.default ) ) )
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
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let pp_typ fmt (typ : Typ.t) =
  F.fprintf fmt "%a%s%s" (Typ.pp_full Pp.text) typ
    (if Typ.is_pointer_to_const typ then " (to const)" else "")
    (if Typ.is_reference_on_source typ.quals then " (a reference)" else "")


let%expect_test "an argument whose type differs from its formal's in its qualifiers is written" =
  let tenv, cfg = sil_program () in
  let text = TextualOfSil.to_string ~lang:C ~filename:"A.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"declare"
      || String.is_substring line ~substring:"look("
      || String.is_substring line ~substring:"peek("
      || String.is_substring line ~substring:"keep(" )
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  let textual_file = Textual.SourceFile.create "A.sil" in
  match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      let read_back = ref [] in
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Call (_, Const (Cfun _), [(_, typ)], _, _) ->
              read_back := typ :: !read_back
          | _ ->
              () )
        (Procname.Hash.find back f) ;
      List.iter2_exn calls (List.rev !read_back) ~f:(fun (callee, actual, native) typ ->
          (* what Pulse reads of it: its pointer kind, whether it points to const and whether it
             is a reference in the source *)
          let read = F.asprintf "%a" pp_typ typ and native = F.asprintf "%a" pp_typ native in
          printf "%a(%s): %s%s@\n" Procname.pp callee actual read
            (if String.equal read native then "" else " (native " ^ native ^ ")") ) ;
      [%expect
        {|
        declare keep(a: .reference .lvalue_reference *A) : void
        declare look(a: .reference .const_pointee .lvalue_reference *.constant A) : void
        declare peek(a: .reference .const_pointee .lvalue_reference *A) : void
        n0 = look(&x : .reference .lvalue_reference *A) @?
        n1 = look(&y) @?
        n2 = peek(&b) @?
        n3 = peek(&x : *A) @?
        n4 = keep(&x : .lvalue_reference *A) @?
        n5 = keep(&x) @?
        look(x): A& (a reference)
        look(y): A const & (to const) (a reference)
        peek(b): A& (a reference) (native B*)
        peek(x): A*
        keep(x): A&
        keep(x): A& (a reference)
        |}]
