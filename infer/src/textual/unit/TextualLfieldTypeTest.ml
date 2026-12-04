(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A field offset keeps its SIL type through the conversion to Textual and back: as the C frontend
   writes it, the type of [x.f] is the type of the struct [x], whatever the type of [f]. *)

open! IStd
module F = Format

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "fields.sil"

let pname = Procname.from_string_c_fun "fields"

let int = StdTyp.int

(* struct S { int n; int* p; int a[]; struct T t; }; struct T { int m; } *)
let s_name = Typ.CStruct (QualifiedCppName.of_list ["S"])

let t_name = Typ.CStruct (QualifiedCppName.of_list ["T"])

let s_typ = Typ.mk_struct s_name

let t_typ = Typ.mk_struct t_name

let s_fields = [("n", int); ("p", Typ.mk_ptr int); ("a", Typ.mk_array int); ("t", t_typ)]

let field struct_name name = Fieldname.make struct_name name

let var_data name typ : ProcAttributes.var_data =
  { name= Mangled.from_string name
  ; typ
  ; modify_in_block= false
  ; is_constexpr= false
  ; is_declared_unused= false
  ; is_empty_pod_reference_only= false
  ; is_structured_binding= false
  ; has_cleanup_attribute= false
  ; tmp_id= None }


let lvar name = Exp.Lvar (Pvar.mk (Mangled.from_string name) pname)

(* [x.f], typed as the C frontend types it: with the struct of [x] *)
let lfield exp struct_name struct_typ name =
  Exp.Lfield ({exp; is_implicit= false}, field struct_name name, struct_typ)


(* [void fields(void)] storing into, and loading from, each field of a local [struct S x], and the
   field [m] of [x.t] *)
let make () =
  Ident.NameGenerator.reset () ;
  let tenv = Tenv.create () in
  let mk_struct name fields =
    Tenv.mk_struct tenv ~source_file:sourcefile
      ~fields:(List.map fields ~f:(fun (f, typ) -> Struct.mk_field (field name f) typ))
      name
    |> ignore
  in
  mk_struct s_name s_fields ;
  mk_struct t_name [("m", int)] ;
  let cfg = Cfg.create () in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; locals= [var_data "x" s_typ]
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let x = lvar "x" in
  let n = lfield x s_name s_typ "n" in
  let p = lfield x s_name s_typ "p" in
  let m = lfield (lfield x s_name s_typ "t") t_name t_typ "m" in
  let a0 = Exp.Lindex (lfield x s_name s_typ "a", Exp.zero) in
  let id0 = Ident.create Ident.knormal 0 and id1 = Ident.create Ident.knormal 1 in
  let loc = Location.dummy in
  let instrs =
    [ Sil.Store {e1= n; typ= int; e2= Exp.one; loc}
    ; Sil.Store {e1= p; typ= Typ.mk_ptr int; e2= Exp.null; loc}
    ; Sil.Store {e1= m; typ= int; e2= Exp.one; loc}
    ; Sil.Store {e1= a0; typ= int; e2= Exp.one; loc}
    ; Sil.Load {id= id0; e= n; typ= int; loc}
    ; Sil.Load {id= id1; e= m; typ= int; loc} ]
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  (tenv, cfg)


let errors_to_strings errs = List.map errs ~f:(TextualParser.error_to_string textual_sourcefile)

let round_trip (tenv, cfg) =
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:sourcefile ~filename:"fields.sil" tenv cfg
    |> Option.value_exn ~message:"no textual"
  in
  let open IResult.Let_syntax in
  let* module_ =
    TextualParser.parse_string textual_sourcefile text |> Result.map_error ~f:errors_to_strings
  in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_
    |> Result.map_error ~f:(fun (_, errs) -> errors_to_strings errs)
  in
  let+ ({cfg} : TextualParser.TextualFile.sil), _ =
    TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
    |> Result.map_error ~f:(fun (_, errs) -> errors_to_strings errs)
  in
  cfg


(* every field offset of the procedure, outermost first, with its type *)
let field_offsets cfg =
  let pdesc = Procname.Hash.find cfg pname in
  let rec offsets acc (e : Exp.t) =
    match e with
    | Lfield ({exp}, fn, typ) ->
        offsets
          (F.asprintf "%s: %a" (Fieldname.get_field_name fn) (Typ.pp_full Pp.text) typ :: acc)
          exp
    | Lindex (e1, e2) ->
        offsets (offsets acc e1) e2
    | _ ->
        acc
  in
  Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _node (instr : Sil.instr) ->
      match instr with Store {e1= e} | Load {e} -> List.rev (offsets [] e) :: acc | _ -> acc )
  |> List.rev


let%expect_test "a field offset read back from Textual has the type of its struct" =
  let ((_, cfg) as sil) = make () in
  match round_trip sil with
  | Error errs ->
      List.iter errs ~f:print_endline
  | Ok cfg' ->
      List.iter2_exn (field_offsets cfg) (field_offsets cfg') ~f:(fun before after ->
          if List.equal String.equal before after then
            F.printf "same: %s@\n" (String.concat ~sep:", " before)
          else
            F.printf "%s came back as %s@\n" (String.concat ~sep:", " before)
              (String.concat ~sep:", " after) ) ;
      [%expect
        {|
        same: n: S
        same: p: S
        same: m: T, t: S
        same: a: S
        same: n: S
        same: m: T, t: S
        |}]
