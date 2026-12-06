(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C union, such as glibc's pthread_mutex_t, is declared in Textual like a struct. Its Textual
   name is its plain name, so the declaration must say it is a union: read back as a struct, every
   type and field access on it named another type than the native capture, and the analysis of the
   union differed. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "union.sil"

let loc = Location.dummy

let qual = QualifiedCppName.of_qual_string

let union_name = Typ.Name.C.union_from_qual_name (qual "pthread_mutex_t")

let struct_name = Typ.Name.C.from_qual_name (qual "S")

(* f(pthread_mutex_t* m, S* s) { return m->__align + s->x; } with
   [typedef union { char __size[40]; long __align; } pthread_mutex_t;] and
   [struct S { int x; };] *)
let sil_program tenv =
  let long = Typ.mk (Tint ILong) in
  Tenv.mk_struct tenv
    ~fields:
      [ Struct.mk_field (Fieldname.make union_name "__size") (Typ.mk_array (Typ.mk (Tint IChar)))
      ; Struct.mk_field (Fieldname.make union_name "__align") long ]
    union_name
  |> ignore ;
  Tenv.mk_struct tenv
    ~fields:[Struct.mk_field (Fieldname.make struct_name "x") StdTyp.int]
    struct_name
  |> ignore ;
  let cfg = Cfg.create () in
  let f = Procname.from_string_c_fun "f" in
  let m_typ = Typ.mk_ptr (Typ.mk_struct union_name)
  and s_typ = Typ.mk_ptr (Typ.mk_struct struct_name) in
  let attrs =
    { (ProcAttributes.default sourcefile f) with
      is_defined= true
    ; formals=
        [ (Mangled.from_string "m", m_typ, Annot.Item.empty)
        ; (Mangled.from_string "s", s_typ, Annot.Item.empty) ]
    ; ret_type= long }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let id n = Ident.create Ident.knormal n in
  let var name = Exp.Lvar (Pvar.mk (Mangled.from_string name) f) in
  let field e cls name typ =
    Exp.Lfield ({exp= e; is_implicit= false}, Fieldname.make cls name, typ)
  in
  let instrs =
    [ Sil.Load {id= id 0; e= var "m"; typ= m_typ; loc}
    ; Sil.Load
        { id= id 1
        ; e= field (Exp.Var (id 0)) union_name "__align" (Typ.mk_struct union_name)
        ; typ= long
        ; loc }
    ; Sil.Load {id= id 2; e= var "s"; typ= s_typ; loc}
    ; Sil.Load
        { id= id 3
        ; e= field (Exp.Var (id 2)) struct_name "x" (Typ.mk_struct struct_name)
        ; typ= StdTyp.int
        ; loc }
    ; Sil.Store
        { e1= Exp.Lvar (Pvar.get_ret_pvar f)
        ; typ= long
        ; e2= Exp.BinOp (PlusA (Some ILong), Exp.Var (id 1), Exp.Var (id 3))
        ; loc } ]
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  cfg


let pp_errors errors =
  List.iter errors ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)


let capture text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_ |> Result.map_error ~f:snd


let%expect_test "a C union reads back as a union, a struct as a struct" =
  let tenv = Tenv.create () in
  let cfg = sil_program tenv in
  let text = TextualOfSil.to_string ~lang:C ~filename:"union.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"type ")
  |> List.iter ~f:print_endline ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok (({cfg; tenv} : TextualParser.TextualFile.sil), _) ->
      List.iter [union_name; struct_name] ~f:(fun name ->
          printf "%a in the tenv: %b@\n" Typ.Name.pp name (Option.is_some (Tenv.lookup tenv name)) ) ;
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          List.iter (Procdesc.get_formals pdesc) ~f:(fun (name, typ, _) ->
              printf "formal %a: %a@\n" Mangled.pp name (Typ.pp_full Pp.text) typ ) ;
          Procdesc.iter_instrs
            (fun _ instr ->
              match instr with
              | Sil.Load {e= Lfield (_, fieldname, _)} ->
                  printf "field %a of %a@\n" Fieldname.pp fieldname Typ.Name.pp
                    (Fieldname.get_class_name fieldname)
              | _ ->
                  () )
            pdesc ) ) ;
  [%expect
    {|
    type S = {x: int}
    type pthread_mutex_t = .kind = "union" {__size: int<char>[];
    union pthread_mutex_t in the tenv: true
    struct S in the tenv: true
    formal m: pthread_mutex_t*
    formal s: S*
    field __align of union pthread_mutex_t
    field x of struct S
    |}]


(* g(pthread_mutex_t* m) {}: the union is named only by the type of a formal *)
let%expect_test "a C union named only by type reads back as a union" =
  let tenv = Tenv.create () in
  (* the program's tenv, without its procedure *)
  ignore (sil_program tenv : Cfg.t) ;
  let cfg = Cfg.create () in
  let g = Procname.from_string_c_fun "g" in
  let m_typ = Typ.mk_ptr (Typ.mk_struct union_name) in
  let attrs =
    { (ProcAttributes.default sourcefile g) with
      is_defined= true
    ; formals= [(Mangled.from_string "m", m_typ, Annot.Item.empty)]
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let start = Procdesc.create_node pdesc loc Start_node [] in
  let exit = Procdesc.create_node pdesc loc Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[exit] ~exn:[] ;
  let text = TextualOfSil.to_string ~lang:C ~filename:"union.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"type ")
  |> List.iter ~f:print_endline ;
  ( match capture text with
  | Error errs ->
      pp_errors errs
  | Ok (({tenv} : TextualParser.TextualFile.sil), _) ->
      printf "%a in the tenv: %b@\n" Typ.Name.pp union_name
        (Option.is_some (Tenv.lookup tenv union_name)) ) ;
  [%expect
    {|
    type pthread_mutex_t = .kind = "union" {__size: int<char>[];
    union pthread_mutex_t in the tenv: true
    |}]
