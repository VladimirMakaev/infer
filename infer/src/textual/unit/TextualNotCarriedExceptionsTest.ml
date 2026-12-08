(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Two members of the SIL types that the Textual round trip does not carry, because no capture
   builds them; these tests break if one ever does:

   - an unsigned integer literal ([IntLit.signedness] [Unsigned]): no IntLit constructor or
     operation yields one, so reading every literal back as signed is exact (TextualNotCarried lists
     both as derived);
   - the type of a C function's or an Objective-C block's closure ([Typ.Name.CFunction],
     [Typ.Name.ObjcBlock]): only Pulse builds them, TextualOfSil refuses the body of a procedure
     that has one and writes the procedure as a declaration, and [Cfg.has_closure_type] finds it,
     which [Cfg.store] counts in Textual mode (TextualNotCarried lists them as not applicable). *)

open! IStd
module F = Format
module C = Ocaml_common

let printf fmt = F.kasprintf print_string fmt

(* the signedness of a literal, which IntLit keeps abstract, from its s-expression *)
let signedness lit =
  match IntLit.sexp_of_t lit with
  | Sexp.List fields ->
      List.find_map fields ~f:(function
        | Sexp.List [Sexp.Atom "signedness"; Sexp.Atom s] ->
            Some s
        | _ ->
            None )
      |> Option.value ~default:"?"
  | Sexp.Atom _ ->
      "?"


(* literals of every kind: the constants, small and large, negative, and the null pointer *)
let corpus =
  IntLit.
    [ zero
    ; one
    ; two
    ; minus_one
    ; null
    ; of_int 5
    ; of_int (-7)
    ; of_int32 Int32.min_value
    ; of_int64 Int64.max_value
    ; of_string "18446744073709551615"
    ; of_big_int (Z.of_string "-340282366920938463463374607431768211456") ]


let shifts = IntLit.[zero; one; of_int 3]

let unary f = List.map corpus ~f

let binary ?(rhs = corpus) f =
  List.concat_map corpus ~f:(fun a ->
      List.filter_map rhs ~f:(fun b -> try Some (f a b) with Division_by_zero -> None) )


(* every value IntLit exports, with the literals it yields from the corpus: none for a value that
   yields no literal *)
let exported : (string * IntLit.t list) list =
  IntLit.
    [ ("add", binary add)
    ; ("compare", [])
    ; ("div", binary div)
    ; ("eq", [])
    ; ("equal", [])
    ; ("of_int", [of_int 0; of_int Int.max_value; of_int Int.min_value])
    ; ("of_big_int", [of_big_int (Z.of_string "123456789012345678901234567890")])
    ; ("of_int32", [of_int32 Int32.max_value])
    ; ("of_int64", [of_int64 Int64.min_value])
    ; ("of_string", [of_string "0"; of_string "-1"])
    ; ("geq", [])
    ; ("gt", [])
    ; ("isminusone", [])
    ; ("isnegative", [])
    ; ("isnull", [])
    ; ("isone", [])
    ; ("iszero", [])
    ; ("leq", [])
    ; ("logand", binary logand)
    ; ("lognot", unary lognot)
    ; ("logor", binary logor)
    ; ("logxor", binary logxor)
    ; ("lt", [])
    ; ("minus_one", [minus_one])
    ; ("mul", binary mul)
    ; ("neg", unary neg)
    ; ("neq", [])
    ; ("null", [null])
    ; ("one", [one])
    ; ("pp", [])
    ; ("rem", binary rem)
    ; ("shift_left", binary ~rhs:shifts shift_left)
    ; ("shift_right", binary ~rhs:shifts shift_right)
    ; ("sub", binary sub)
    ; ("max", binary max)
    ; ("min", binary min)
    ; ("to_int", [])
    ; ("to_int_exn", [])
    ; ("to_big_int", [])
    ; ("to_float", [])
    ; ("to_string", [])
    ; ("two", [two])
    ; ("zero", [zero])
    ; (* the s-expression reader gives back what [sexp_of_t] wrote *)
      ("t_of_sexp", unary (fun lit -> t_of_sexp (sexp_of_t lit)))
    ; ("sexp_of_t", [])
    ; ("yojson_of_t", [])
    ; ("hash", [])
    ; ("hash_fold_t", [])
    ; ("hash_normalize", unary hash_normalize)
    ; ("hash_normalize_opt", List.filter_map corpus ~f:(fun lit -> hash_normalize_opt (Some lit)))
    ; ("hash_normalize_list", hash_normalize_list corpus) ]


(* the values IntLit's interface exports, from its compiled interface *)
let interface_values () =
  let cmi = "../../IR/.IR.objs/byte/iR__IntLit.cmi" in
  (C.Cmi_format.read_cmi cmi).cmi_sign
  |> List.filter_map ~f:(fun (item : C.Types.signature_item) ->
      match item with Sig_value (id, _, _) -> Some (C.Ident.name id) | _ -> None )


let%expect_test "no IntLit constructor or operation yields an unsigned literal" =
  let values = interface_values () in
  let listed = List.map exported ~f:fst in
  let missing = List.filter values ~f:(fun v -> not (List.mem listed v ~equal:String.equal)) in
  let extra = List.filter listed ~f:(fun v -> not (List.mem values v ~equal:String.equal)) in
  printf "IntLit exports %d values; not covered here: %s; covered but not exported: %s@\n"
    (List.length values)
    (if List.is_empty missing then "none" else String.concat ~sep:", " missing)
    (if List.is_empty extra then "none" else String.concat ~sep:", " extra) ;
  let yielded = List.concat_map exported ~f:snd in
  printf "literals yielded: %d; signedness: %s@\n" (List.length yielded)
    ( List.map yielded ~f:signedness
    |> List.dedup_and_sort ~compare:String.compare
    |> String.concat ~sep:", " ) ;
  List.iter exported ~f:(fun (name, lits) ->
      List.iter lits ~f:(fun lit ->
          if not (String.equal (signedness lit) "Signed") then
            printf "%s yields %a, which is %s@\n" name IntLit.pp lit (signedness lit) ) ) ;
  [%expect
    {|
    IntLit exports 51 values; not covered here: none; covered but not exported: none
    literals yielded: 1311; signedness: Signed
    |}]


let sourcefile = SourceFile.create ~check_abs_path:false "f.c"

let loc = Location.none sourcefile

(* the type Pulse gives the closure of the C function [g] *)
let closure_of_g =
  Typ.mk_struct
    (CFunction
       {c_name= QualifiedCppName.of_qual_string "g"; c_mangled= None; c_template_args= NoTemplate}
    )


let closure_of_block =
  Typ.mk_struct (ObjcBlock {class_name= None; name= "objc_block_f.m:3"; mangled= "1a2b3c4d"})


(* [f] loads a value of type [typ] from the local [x] of that type *)
let define cfg name typ =
  let pname = Procname.from_string_c_fun name in
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile pname) with
        is_defined= true
      ; loc
      ; locals= [ProcAttributes.default_var_data (Pvar.mk (Mangled.from_string "x") pname) typ]
      ; ret_type= StdTyp.void }
  in
  let load =
    Sil.Load
      { id= Ident.create_fresh Ident.knormal
      ; e= Exp.Lvar (Pvar.mk (Mangled.from_string "x") pname)
      ; typ
      ; loc }
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) [load] in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  pdesc


let%expect_test
    "the type of a C function's or a block's closure: refused by the export, found by has_closure_type" =
  let lines =
    List.map
      [ ("an int", StdTyp.int)
      ; ("the closure of g", closure_of_g)
      ; ("a pointer to it", Typ.mk_ptr closure_of_g)
      ; ("the closure of a block", closure_of_block)
      ; ("a pointer to it", Typ.mk_ptr closure_of_block) ]
      ~f:(fun (what, typ) ->
        let cfg = Cfg.create () in
        let pdesc = define cfg "f" typ in
        let exported =
          match TextualOfSil.to_string ~lang:C ~filename:"f.sil" (Tenv.create ()) cfg with
          | Some text ->
              (* a procedure whose body TextualOfSil refuses is written as a declaration *)
              if List.exists (String.split_lines text) ~f:(String.is_prefix ~prefix:"define f(")
              then "f is defined"
              else if
                List.exists (String.split_lines text) ~f:(String.is_prefix ~prefix:"declare f(")
              then "the body of f is refused, f is only declared"
              else "f is missing"
          | None ->
              "refused by TextualOfSil"
        in
        ignore ([%expect.output] : string) ;
        F.asprintf "%s: %s; has_closure_type %b" what exported (Cfg.has_closure_type pdesc) )
  in
  List.iter lines ~f:print_endline ;
  [%expect
    {|
    an int: f is defined; has_closure_type false
    the closure of g: the body of f is refused, f is only declared; has_closure_type true
    a pointer to it: the body of f is refused, f is only declared; has_closure_type true
    the closure of a block: the body of f is refused, f is only declared; has_closure_type true
    a pointer to it: the body of f is refused, f is only declared; has_closure_type true
    |}]
