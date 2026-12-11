(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* Known bugs of the Textual conversion and of the Textual reader, pinned as they are today. Each
   test is named after its bug and records today's wrong output in its expectation: the fix of that
   bug changes the output, so the test fails and its expectation is updated by the fix, which then
   shows the corrected behaviour. A test that starts from SIL goes through the SIL to Textual
   conversion (TextualOfSil), so that a fix on either side of the format flips it. *)

open! IStd
module F = Format

(* straight to stdout, so that it interleaves with print_endline *)
let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let textual_sourcefile = Textual.SourceFile.create "known_bugs.sil"

let loc = Location.dummy

(* ---- building captured SIL *)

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


(* a procedure whose body is [bodies], each a node between the start and the exit node: [`Seq]
   chains them, [`Branch] makes each one a successor of the start node *)
let add_proc ?(is_defined = true) ?(locals = []) ?(captured = []) ?(shape = `Seq) cfg pname ~formals
    ~ret_type bodies =
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; locals= List.map locals ~f:(fun (name, typ) -> var_data name typ)
    ; captured
    ; ret_type }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  if is_defined then (
    let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
    let start = node Start_node [] in
    let exit = node Exit_node [] in
    let bodies = List.map bodies ~f:(fun (kind, instrs) -> node kind instrs) in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    match shape with
    | `Seq ->
        let rec chain prev = function
          | [] ->
              Procdesc.node_set_succs pdesc prev ~normal:[exit] ~exn:[]
          | n :: rest ->
              Procdesc.node_set_succs pdesc prev ~normal:[n] ~exn:[] ;
              chain n rest
        in
        chain start bodies
    | `Branch ->
        Procdesc.node_set_succs pdesc start ~normal:bodies ~exn:[] ;
        List.iter bodies ~f:(fun n -> Procdesc.node_set_succs pdesc n ~normal:[exit] ~exn:[]) ) ;
  pdesc


let stmt instrs = (Procdesc.Node.Stmt_node MethodBody, instrs)

let prune_node b instrs = (Procdesc.Node.Prune_node (b, Ik_if, PruneNodeKind_MethodBody), instrs)

(* idents numbered from 0 in every test (Ident.create_fresh numbers across tests, so the printed
   text would depend on which tests ran before) *)
let next_ident = ref 0

let fresh () =
  let id = Ident.create Ident.knormal !next_ident in
  incr next_ident ;
  id


let new_cfg () =
  next_ident := 0 ;
  Cfg.create ()


let load id e typ = Sil.Load {id; e; typ; loc}

let store e1 e2 typ = Sil.Store {e1; typ; e2; loc}

let call ret ret_typ callee args =
  Sil.Call ((ret, ret_typ), Exp.Const (Cfun callee), args, loc, CallFlags.default)


let ret_store pname e typ = store (Exp.Lvar (Pvar.get_ret_pvar pname)) e typ

let c_fun = Procname.from_string_c_fun

let local_var pname name = Exp.Lvar (Pvar.mk (Mangled.from_string name) pname)

let int_ptr = Typ.mk_ptr StdTyp.int

(* ---- the pipeline: SIL -> Textual text -> parsed -> verified -> SIL *)

let to_textual ~lang cfg =
  Ident.NameGenerator.reset () ;
  TextualOfSil.to_string ~lang ~filename:"known_bugs.sil" (Tenv.create ()) cfg


let print_lines ?(keep = fun _ -> true) text =
  String.split_lines text
  |> List.filter ~f:(fun line ->
      let s = String.strip line in
      (not (String.is_empty s)) && (not (String.is_prefix s ~prefix:"//")) && keep s )
  |> List.iter ~f:(fun line -> print_endline (String.rstrip line))


let pp_errors errors =
  List.iter errors ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_sourcefile) err)


(* parse and verify [text]; print ACCEPTED or each error *)
let verify_text text =
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string textual_sourcefile text in
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  with
  | Ok _ ->
      print_endline "ACCEPTED"
  | Error errors ->
      pp_errors errors


(* parse, verify and translate [text] to SIL *)
let text_to_sil text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_sourcefile text in
  let* module_ =
    TextualParser.TextualFile.verify textual_sourcefile module_ |> Result.map_error ~f:snd
  in
  TextualParser.TextualFile.textual_to_sil textual_sourcefile module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let with_sil text ~f = match text_to_sil text with Ok cfg -> f cfg | Error errs -> pp_errors errs

(* SIL -> Textual, print the lines [keep] selects, then verify the text *)
let export_and_verify ?keep ~lang cfg =
  match to_textual ~lang cfg with
  | None ->
      print_endline "NO TEXTUAL"
  | Some text ->
      print_lines ?keep text ;
      print_endline "--" ;
      verify_text text


let round_trip ~lang cfg ~f =
  match to_textual ~lang cfg with
  | None ->
      print_endline "NO TEXTUAL"
  | Some text ->
      with_sil text ~f


let procs cfg = Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc -> pdesc :: acc) |> List.rev

let print_procnames cfg =
  List.iter (procs cfg) ~f:(fun pdesc ->
      let pname = Procdesc.get_proc_name pdesc in
      printf "%a (%s)@\n" Procname.pp_unique_id pname
        (if (Procdesc.get_attributes pdesc).is_defined then "defined" else "declared") )


let pp_nodekind fmt (kind : Procdesc.Node.nodekind) =
  match kind with
  | Start_node ->
      F.pp_print_string fmt "start"
  | Exit_node ->
      F.pp_print_string fmt "exit"
  | Stmt_node _ ->
      F.pp_print_string fmt "stmt"
  | Join_node ->
      F.pp_print_string fmt "join"
  | Prune_node (b, ik, _) ->
      F.fprintf fmt "prune(%b, %a)" b Sil.pp_if_kind ik
  | Skip_node s ->
      F.fprintf fmt "skip(%s)" s


(* every node of [pdesc]: id, kind, Prune instructions *)
let print_nodes pdesc =
  Procdesc.get_nodes pdesc
  |> List.sort ~compare:(fun n1 n2 ->
      Int.compare (Procdesc.Node.get_id n1 :> int) (Procdesc.Node.get_id n2 :> int) )
  |> List.iter ~f:(fun node ->
      let prunes =
        Instrs.fold (Procdesc.Node.get_instrs node) ~init:[] ~f:(fun acc instr ->
            match (instr : Sil.instr) with
            | Prune (_, _, b, ik) ->
                F.asprintf "Prune(%b, %a)" b Sil.pp_if_kind ik :: acc
            | _ ->
                acc )
        |> List.rev
      in
      printf "node %d %a%s@\n"
        (Procdesc.Node.get_id node :> int)
        pp_nodekind (Procdesc.Node.get_kind node)
        (if List.is_empty prunes then "" else " " ^ String.concat ~sep:" " prunes) )


let find_proc cfg name =
  List.find_exn (procs cfg) ~f:(fun pdesc ->
      String.equal (Procname.to_string (Procdesc.get_proc_name pdesc)) name )


(* clang gives a C++ method a C++ class, and the parameters of its procname: its formals but
   [this], each one the class of a pointer to a class, or [None] *)
let class_a =
  Typ.CppClass
    {name= QualifiedCppName.of_list ["A"]; template_spec_info= NoTemplate; is_union= false}


let cpp_method ?mangled ~parameters name =
  Procname.ObjC_Cpp (Procname.ObjC_Cpp.make class_a name (CPPMethod mangled) NoTemplate parameters)


let this_a = ("this", Typ.mk_ptr (Typ.mk_struct class_a))

(* ---- F5: C++ procname identity *)

let%expect_test "known bug F5: a C++ method comes back as a C function without its class" =
  let cfg = new_cfg () in
  let get = cpp_method ~mangled:"_ZN1A3getEv" ~parameters:[] "get" in
  add_proc cfg get ~formals:[this_a] ~ret_type:StdTyp.int [stmt [ret_store get Exp.one StdTyp.int]]
  |> ignore ;
  print_procnames cfg ;
  print_endline "-- after the round trip" ;
  round_trip ~lang:C cfg ~f:print_procnames ;
  [%expect
    {|
    class A::get(_ZN1A3getEv) (defined)
    -- after the round trip
    class A::get(_ZN1A3getEv) (defined)
    |}]


let%expect_test "known bug F5: two C++ overloads print the same name and are implemented twice" =
  let cfg = new_cfg () in
  let over mangled typ =
    let pname = cpp_method ~mangled ~parameters:[None] "over" in
    add_proc cfg pname
      ~formals:[this_a; ("x", typ)]
      ~ret_type:StdTyp.int
      [stmt [ret_store pname Exp.one StdTyp.int]]
    |> ignore
  in
  over "_ZN1A4overEi" StdTyp.int ;
  over "_ZN1A4overEd" StdTyp.double ;
  export_and_verify ~lang:C cfg ~keep:(String.is_prefix ~prefix:"define") ;
  [%expect
    {|
    define .source_file = "DUMMY from src/base/Location.ml" .plain_name = "over" A.`over(_ZN1A4overEi)`(this: *A, x: int) : int {
    define .source_file = "DUMMY from src/base/Location.ml" .plain_name = "over" A.`over(_ZN1A4overEd)`(this: *A, x: float<double>) : int {
    --
    ACCEPTED
    |}]


(* ---- F7: float literals *)

let%expect_test "known bug F7: a float literal is printed with 12 significant digits" =
  let cfg = new_cfg () in
  let pi = c_fun "pi" in
  add_proc cfg pi ~formals:[] ~ret_type:StdTyp.double
    [stmt [ret_store pi (Exp.Const (Cfloat 3.141592653589793)) StdTyp.double]]
  |> ignore ;
  export_and_verify ~lang:C cfg ~keep:(String.is_substring ~substring:"3.14") ;
  [%expect {|
          ret 3.14159265359 @?
    --
    ACCEPTED
    |}]


(* ---- F8: Java procname identity *)

let%expect_test "known bug F8: a Java method does not come back with its own procname" =
  let cfg = new_cfg () in
  let class_c = Typ.Name.Java.from_string "C" in
  let m =
    Procname.make_java ~class_name:class_c ~return_type:(Some StdTyp.int) ~method_name:"m"
      ~parameters:[StdTyp.int] ~kind:Non_Static
  in
  add_proc cfg m
    ~formals:[("this", Typ.mk_ptr (Typ.mk_struct class_c)); ("x", StdTyp.int)]
    ~ret_type:StdTyp.int
    [stmt [ret_store m Exp.one StdTyp.int]]
  |> ignore ;
  print_procnames cfg ;
  print_endline "-- after the round trip" ;
  round_trip ~lang:Java cfg ~f:print_procnames ;
  [%expect
    {|
    C.m(int):int (defined)
    -- after the round trip
    C.m(int):int (defined)
    |}]


(* ---- F9: printer/grammar mismatches: the printed module does not parse again *)

let reprint text =
  match TextualParser.parse_string textual_sourcefile text with
  | Error errs ->
      print_endline "the input does not parse:" ;
      pp_errors errs
  | Ok module_ ->
      let printed = F.asprintf "%a" (Textual.Module.pp ~show_location:false) module_ in
      print_lines printed ~keep:(fun l ->
          String.is_prefix l ~prefix:"type" || String.is_substring l ~substring:"store" ) ;
      print_endline "-- parsing the printed module" ;
      verify_text printed


let%expect_test "known bug F9 (G1): struct attributes are printed before the type name" =
  reprint
    {|
.source_language = "java"

type A = .final {f: int}

define A.get(this: *A) : int {
  #b0:
      n0:*A = load &this
      n1:int = load n0.A.f
      ret n1
}
|} ;
  [%expect {|
    type A = .final {f: int}
    -- parsing the printed module
    ACCEPTED
    |}]


let proc_attribute_values text =
  match TextualParser.parse_string textual_sourcefile text with
  | Error errs ->
      pp_errors errs ;
      None
  | Ok module_ ->
      List.iter module_.decls ~f:(function
        | Textual.Module.Proc {procdecl= {attributes}} ->
            List.iter attributes ~f:(fun ({name; values} : Textual.Attr.t) ->
                printf ".%s has %d values: %s@\n" name (List.length values)
                  (String.concat ~sep:" | " values) )
        | _ ->
            () ) ;
      Some (F.asprintf "%a" (Textual.Module.pp ~show_location:false) module_)


let%expect_test "known bug F9 (G5): a multi-valued attribute is printed as one string" =
  ( match
      proc_attribute_values
        {|
.source_language = "hack"

define .args = "a", "b" f() : void {
  #b0:
      ret null
}
|}
    with
  | None ->
      ()
  | Some printed ->
      print_endline "-- parsing the printed module" ;
      ignore (proc_attribute_values printed) ) ;
  [%expect
    {|
    .args has 2 values: a | b
    -- parsing the printed module
    .args has 2 values: a | b
    |}]


(* ---- F10: function-pointer constants *)

let%expect_test "known bug F10: __sil_cfun is not a builtin for type verification" =
  let cfg = new_cfg () in
  let g = c_fun "g" and h = c_fun "h" in
  add_proc cfg g ~formals:[] ~ret_type:StdTyp.int [stmt [ret_store g Exp.one StdTyp.int]] |> ignore ;
  let fptr = Typ.mk_ptr (Typ.mk (Tfun None)) in
  add_proc cfg h ~formals:[] ~ret_type:fptr [stmt [ret_store h (Exp.Const (Cfun g)) fptr]] |> ignore ;
  export_and_verify ~lang:C cfg ~keep:(String.is_substring ~substring:"__sil_cfun") ;
  [%expect {|
          ret __sil_cfun("g") @?
    --
    ACCEPTED
    |}]


(* ---- F11: prune polarity and node kinds *)

let branch_proc cfg ~same_ident =
  let f = c_fun "f" in
  let b = local_var f "b" in
  let n0 = fresh () in
  let n1 = if same_ident then n0 else fresh () in
  add_proc cfg f ~shape:`Branch
    ~formals:[("b", StdTyp.int)]
    ~ret_type:StdTyp.int
    [ prune_node true
        [ load n0 b StdTyp.int
        ; Sil.Prune (Exp.Var n0, loc, true, Ik_if)
        ; ret_store f Exp.one StdTyp.int ]
    ; prune_node false
        [ load n1 b StdTyp.int
        ; Sil.Prune (Exp.UnOp (LNot, Exp.Var n1, None), loc, false, Ik_if)
        ; ret_store f Exp.zero StdTyp.int ] ]


let%expect_test "F11: prune polarity and node kinds survive the round trip" =
  let cfg = new_cfg () in
  let pdesc = branch_proc cfg ~same_ident:false in
  print_nodes pdesc ;
  print_endline "-- after the round trip" ;
  round_trip ~lang:C cfg ~f:(fun cfg -> print_nodes (find_proc cfg "f")) ;
  [%expect
    {|
    node 1 start
    node 2 exit
    node 3 prune(true, if) Prune(true, if)
    node 4 prune(false, if) Prune(false, if)
    -- after the round trip
    node 1 start
    node 2 exit
    node 3 prune(true, if) Prune(true, if)
    node 4 prune(false, if) Prune(false, if)
    |}]


(* ---- NK and CFG-shape: node keys and node numbering *)

let node_keys pdesc =
  Procdesc.get_nodes pdesc
  |> List.map ~f:(fun n -> Procdesc.NodeKey.to_string (Procdesc.Node.compute_key n))
  |> List.sort ~compare:String.compare


let node_ids pdesc =
  Procdesc.get_nodes pdesc
  |> List.map ~f:(fun n -> (Procdesc.Node.get_id n :> int))
  |> List.sort ~compare:Int.compare


let seq_proc cfg =
  let f = c_fun "f" in
  let n0 = fresh () in
  add_proc cfg f
    ~formals:[("x", StdTyp.int)]
    ~ret_type:StdTyp.int
    [stmt [load n0 (local_var f "x") StdTyp.int]; stmt [ret_store f (Exp.Var n0) StdTyp.int]]


let%expect_test "known bug NK: the node keys reported issues carry change through the round trip" =
  let cfg = new_cfg () in
  let native = node_keys (seq_proc cfg) in
  round_trip ~lang:C cfg ~f:(fun cfg ->
      let after = node_keys (find_proc cfg "f") in
      printf "nodes %d -> %d; node keys equal: %b@\n" (List.length native) (List.length after)
        (List.equal String.equal native after) ) ;
  [%expect {| nodes 4 -> 4; node keys equal: true |}]


let%expect_test "known bug CFG-shape: node numbering changes through the round trip" =
  let cfg = new_cfg () in
  let native = node_ids (seq_proc cfg) in
  round_trip ~lang:C cfg ~f:(fun cfg ->
      let after = node_ids (find_proc cfg "f") in
      printf "native node ids: %s@\nround-trip node ids: %s@\n"
        (String.concat ~sep:" " (List.map native ~f:Int.to_string))
        (String.concat ~sep:" " (List.map after ~f:Int.to_string)) ) ;
  [%expect {|
    native node ids: 1 2 3 4
    round-trip node ids: 1 2 3 4
    |}]


(* ---- F12: lossy declarations *)

let%expect_test "known bug F12: a variadic callee is declared with the arity of its first call" =
  let cfg = new_cfg () in
  let f = c_fun "f" and printf = c_fun "printf" in
  let fmt = Exp.Const (Cstr "%d") in
  let char_ptr = Typ.mk_ptr StdTyp.char in
  add_proc cfg f ~formals:[] ~ret_type:StdTyp.int
    [ stmt
        [ call (fresh ()) StdTyp.int printf [(fmt, char_ptr)]
        ; call (fresh ()) StdTyp.int printf [(fmt, char_ptr); (Exp.one, StdTyp.int)]
        ; ret_store f Exp.zero StdTyp.int ] ]
  |> ignore ;
  export_and_verify ~lang:C cfg ~keep:(String.is_substring ~substring:"printf") ;
  [%expect
    {|
    declare printf(...) : int
          n1 = printf("%d" : *int<char>) @?
          n0 = printf("%d" : *int<char>, 1) @?
    --
    ACCEPTED
    |}]


(* ---- F14: the SSA transform's output does not verify again *)

let%expect_test "known bug F14: out_of_ssa introduces __SSA variables that are never declared" =
  ( match
      TextualParser.parse_string textual_sourcefile
        {|
.source_language = "java"

define f(x: int, y: int) : void {
  #entry:
    n0:int = load &y
    n1:int = load &x
    jmp lab1, lab2
  #lab1:
    n2 = __sil_plusa(n0, n1)
    jmp lab3(n2)
  #lab2:
    n3 = __sil_mult(n0, n1)
    jmp lab3(n3)
  #lab3(n4: int):
    ret n4
}
|}
    with
  | Error errs ->
      pp_errors errs
  | Ok module_ ->
      let module_, _ = TextualTransform.run_exn Java module_ in
      let printed = F.asprintf "%a" (Textual.Module.pp ~show_location:false) module_ in
      print_lines printed ~keep:(String.is_substring ~substring:"__SSA") ;
      print_endline "--" ;
      verify_text printed ) ;
  [%expect
    {|
          store &__SSA4 <- __sil_plusa(n0, n1):int
          store &__SSA4 <- __sil_mult(n0, n1):int
          n4:int = load &__SSA4
    --
    Textual: Type Error: variable __SSA4 has not been declared in known_bugs.sil at line 14, column 13
    Textual: Type Error: variable __SSA4 has not been declared in known_bugs.sil at line 18, column 21
    Textual: Type Error: variable __SSA4 has not been declared in known_bugs.sil at line 10, column 13
    |}]


(* ---- F16: parameter packs *)

(* clang names every element of a parameter pack the same and tells them apart by the mangled
   part of the name, the parameter index *)
let%expect_test "F16: the formals of a parameter pack keep apart through the round trip" =
  let cfg = new_cfg () in
  let f = c_fun "f" in
  let attrs =
    { (ProcAttributes.default sourcefile f) with
      is_defined= true
    ; formals=
        List.init 2 ~f:(fun i ->
            (Mangled.mangled "ts" (Int.to_string i), StdTyp.int, Annot.Item.empty) )
    ; ret_type= StdTyp.int }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let start = Procdesc.create_node pdesc loc Start_node [] in
  let exit = Procdesc.create_node pdesc loc Exit_node [] in
  let body =
    Procdesc.create_node pdesc loc (Stmt_node MethodBody) [ret_store f Exp.zero StdTyp.int]
  in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  export_and_verify ~lang:C cfg ~keep:(String.is_prefix ~prefix:"define") ;
  [%expect
    {|
    define .source_file = "DUMMY from src/base/Location.ml" f(ts: int, `ts{1}`: int) : int {
    --
    ACCEPTED
    |}]


(* ---- T17: errors found re-capturing every exported test file (rig triage T17a-n; T17l, the
   verifier hang, is pinned by its own fix) *)

let%expect_test "known bug T17a: one SIL ident loaded in both prune nodes is assigned twice" =
  let cfg = new_cfg () in
  branch_proc cfg ~same_ident:true |> ignore ;
  export_and_verify ~lang:C cfg ~keep:(fun line ->
      String.is_substring line ~substring:"= load" || String.is_prefix line ~prefix:"prune" ) ;
  [%expect
    {|
          n0:int = load &b @?
          prune n0 @?
          n1:int = load &b @?
          prune .false __sil_lnot(n1) @?
    --
    ACCEPTED
    |}]


(* the control of T17a: an ident assigned once keeps its stamp, also where another node reads it *)
let%expect_test "T17a control: an ident assigned once keeps its stamp across nodes" =
  let cfg = new_cfg () in
  let f = c_fun "f" in
  let b = local_var f "b" in
  let n0 = fresh () in
  add_proc cfg f
    ~formals:[("b", StdTyp.int)]
    ~ret_type:StdTyp.int
    [stmt [load n0 b StdTyp.int]; stmt [ret_store f (Exp.Var n0) StdTyp.int]]
  |> ignore ;
  export_and_verify ~lang:C cfg ~keep:(String.is_substring ~substring:"n0") ;
  [%expect {|
          n0:int = load &b @?
          ret n0 @?
    --
    ACCEPTED
    |}]


(* clang's [assert(e)]: the branch of the conditional whose value is [void(0)] stores an ident that
   no instruction assigns in the conditional's temporary, which is then loaded; [~assigned] makes a
   call assign that ident first *)
let void_conditional_proc cfg ~assigned =
  let f = c_fun "f" in
  let tmp = local_var f "tmp" in
  let n0 = fresh () in
  let n1 = fresh () in
  let assign = if assigned then [call n0 StdTyp.void (c_fun "g") []] else [] in
  add_proc cfg f
    ~locals:[("tmp", StdTyp.void)]
    ~formals:[] ~ret_type:StdTyp.void
    [stmt (assign @ [store tmp (Exp.Var n0) StdTyp.void; load n1 tmp StdTyp.void])]


let%expect_test "a void value no instruction assigns is stored as 0 and the procedure verifies" =
  let cfg = new_cfg () in
  void_conditional_proc cfg ~assigned:false |> ignore ;
  export_and_verify ~lang:C cfg ~keep:(String.is_substring ~substring:"&tmp") ;
  [%expect
    {|
          store &tmp <- 0:void @?
          n1:void = load &tmp @?
    --
    ACCEPTED
    |}] ;
  round_trip ~lang:C cfg ~f:(fun cfg ->
      Procdesc.iter_instrs
        (fun _ instr ->
          match instr with
          | Sil.Store {e2} ->
              printf "read back: store of %a@\n" Exp.pp e2
          | _ ->
              () )
        (find_proc cfg "f") ) ;
  [%expect {| read back: store of 0 |}]


(* the control: a void value a call assigns keeps its ident *)
let%expect_test "a void value a call assigns is stored as its ident" =
  let cfg = new_cfg () in
  void_conditional_proc cfg ~assigned:true |> ignore ;
  export_and_verify ~lang:C cfg ~keep:(fun line ->
      String.is_substring line ~substring:"&tmp" || String.is_prefix line ~prefix:"n0 =" ) ;
  [%expect
    {|
          n0 = g() @?
          store &tmp <- n0:void @?
          n1:void = load &tmp @?
    --
    ACCEPTED
    |}]


(* clang's [&C::f], whose value the frontend does not model: an ident that no instruction assigns is
   stored in a temporary, passed to a call and returned; [~assigned] makes a call assign it first *)
let fun_ptr = Typ.mk_ptr (Typ.mk (Tfun None))

let pointer_to_member_proc cfg ~assigned =
  let f = c_fun "f" in
  let tmp = local_var f "tmp" in
  let n0 = fresh () in
  let n1 = fresh () in
  let assign = if assigned then [call n0 fun_ptr (c_fun "g") []] else [] in
  add_proc cfg f
    ~locals:[("tmp", fun_ptr)]
    ~formals:[] ~ret_type:fun_ptr
    [ stmt
        ( assign
        @ [store tmp (Exp.Var n0) fun_ptr; call n1 StdTyp.void (c_fun "h") [(Exp.Var n0, fun_ptr)]]
        )
    ; stmt [ret_store f (Exp.Var n0) fun_ptr] ]


(* the idents the procedure [name] of [cfg] reads where a value is stored, passed or returned, and
   the ones its instructions assign *)
let print_value_idents cfg name =
  let assigned = ref [] in
  Procdesc.iter_instrs
    (fun _ instr ->
      match instr with
      | Sil.Store {e1= Lvar pvar; e2} when Pvar.is_return pvar ->
          printf "read back: return of %a@\n" Exp.pp e2
      | Sil.Store {e2} ->
          printf "read back: store of %a@\n" Exp.pp e2
      | Sil.Call ((id, _), _, args, _, _) ->
          assigned := id :: !assigned ;
          List.iter args ~f:(fun (e, _) -> printf "read back: argument %a@\n" Exp.pp e)
      | Sil.Load {id} ->
          assigned := id :: !assigned
      | _ ->
          () )
    (find_proc cfg name) ;
  printf "assigned: %a@\n" (Pp.seq ~sep:", " Ident.pp) (List.rev !assigned)


let%expect_test
    "a value no instruction assigns is written __sil_unassigned and reads back unassigned" =
  let cfg = new_cfg () in
  pointer_to_member_proc cfg ~assigned:false |> ignore ;
  export_and_verify ~lang:C cfg ~keep:(String.is_substring ~substring:"n0") ;
  [%expect
    {|
          store &tmp <- __sil_unassigned(<*(fun _ -> _)>, n0):*(fun _ -> _) @?
          n1 = h(__sil_unassigned(<*(fun _ -> _)>, n0)) @?
          ret __sil_unassigned(<*(fun _ -> _)>, n0) @?
    --
    ACCEPTED
    |}] ;
  round_trip ~lang:C cfg ~f:(fun cfg -> print_value_idents cfg "f") ;
  [%expect
    {|
    read back: return of n$0
    read back: store of n$0
    read back: argument n$0
    assigned: n$1
    |}]


(* the control: a value a call assigns keeps its ident *)
let%expect_test "a value a call assigns is written as its ident" =
  let cfg = new_cfg () in
  pointer_to_member_proc cfg ~assigned:true |> ignore ;
  export_and_verify ~lang:C cfg ~keep:(String.is_substring ~substring:"n0") ;
  [%expect
    {|
          n0 = g() @?
          store &tmp <- n0:*(fun _ -> _) @?
          n1 = h(n0) @?
          ret n0 @?
    --
    ACCEPTED
    |}]


(* the reader gives back the ident itself, also one that an instruction assigns *)
let%expect_test "__sil_unassigned reads back as its ident" =
  let text =
    {|
    .source_language = "C"
    declare g() : *(fun _ -> _)
    define f() : *(fun _ -> _) {
      local tmp: *(fun _ -> _)
      #b0:
        n0 = g()
        store &tmp <- __sil_unassigned(<*(fun _ -> _)>, n0):*(fun _ -> _)
        ret n0
    }
    |}
  in
  verify_text text ;
  [%expect {| ACCEPTED |}] ;
  with_sil text ~f:(fun cfg -> print_value_idents cfg "f") ;
  [%expect {|
    read back: store of n$0
    read back: return of n$0
    assigned: n$0
    |}]


let%expect_test "known bug T17b: sizeof is printed as a type expression" =
  let cfg = new_cfg () in
  let f = c_fun "f" and malloc = c_fun "malloc" in
  let n0 = fresh () in
  let sizeof =
    Exp.Sizeof
      { typ= StdTyp.int
      ; nbytes= Some 4
      ; dynamic_length= None
      ; subtype= Subtype.exact
      ; nullable= false }
  in
  add_proc cfg f ~formals:[] ~ret_type:StdTyp.void_star
    [ stmt
        [ call n0 StdTyp.void_star malloc [(sizeof, StdTyp.uint)]
        ; ret_store f (Exp.Var n0) StdTyp.void_star ] ]
  |> ignore ;
  export_and_verify ~lang:C cfg ~keep:(String.is_substring ~substring:"malloc") ;
  [%expect
    {|
    declare malloc(int<unsigned int>) : *void
          n0 = malloc(__sil_sizeof(<int>, 4)) @?
    --
    ACCEPTED
    |}]


let%expect_test "known bug T17e: an undefined procdesc is printed as an empty define" =
  let cfg = new_cfg () in
  let f = c_fun "f" and ext = c_fun "ext" in
  add_proc cfg ext ~is_defined:false ~formals:[("x", StdTyp.int)] ~ret_type:StdTyp.int [] |> ignore ;
  let n0 = fresh () in
  add_proc cfg f ~formals:[] ~ret_type:StdTyp.int
    [stmt [call n0 StdTyp.int ext [(Exp.one, StdTyp.int)]; ret_store f (Exp.Var n0) StdTyp.int]]
  |> ignore ;
  print_procnames cfg ;
  print_endline "--" ;
  export_and_verify ~lang:C cfg ~keep:(String.is_substring ~substring:" ext(") ;
  print_endline "-- after the round trip" ;
  round_trip ~lang:C cfg ~f:print_procnames ;
  [%expect
    {|
    ext (declared)
    f (defined)
    --
    declare ext(x: int) : int
          n0 = ext(1) @?
    --
    ACCEPTED
    -- after the round trip
    ext (declared)
    f (defined)
    |}]


(* the shape of T17e that made the round trip keep another definition than the native capture: a.c
   only declares [g] (its procdesc has no body), b.c defines it. The capture keeps one definition
   per procedure, so a.c must not bring an empty one. *)
let%expect_test "T17e: a procedure declared in one file and defined in another keeps one definition"
    =
  let a = new_cfg () in
  let f = c_fun "f" and g = c_fun "g" in
  add_proc a g ~is_defined:false
    ~formals:[("fd", StdTyp.int); ("how", StdTyp.int)]
    ~ret_type:StdTyp.int []
  |> ignore ;
  let n0 = fresh () in
  add_proc a f ~formals:[] ~ret_type:StdTyp.int
    [ stmt
        [ call n0 StdTyp.int g [(Exp.zero, StdTyp.int); (Exp.int (IntLit.of_int 2), StdTyp.int)]
        ; ret_store f (Exp.Var n0) StdTyp.int ] ]
  |> ignore ;
  let b = Cfg.create () in
  add_proc b g ~formals:[] ~ret_type:StdTyp.void [stmt []] |> ignore ;
  print_endline "a.c:" ;
  round_trip ~lang:C a ~f:print_procnames ;
  print_endline "b.c:" ;
  round_trip ~lang:C b ~f:print_procnames ;
  [%expect {|
    a.c:
    f (defined)
    g (declared)
    b.c:
    g (defined)
    |}]


let java_class = Typ.Name.Java.from_string "T"

let java_method ?(parameters = []) name ~ret_type =
  Procname.make_java ~class_name:java_class ~return_type:(Some ret_type) ~method_name:name
    ~parameters ~kind:Static


let java_object = StdTyp.Java.pointer_to_java_lang_object

let java_string = Typ.mk_ptr (Typ.mk_struct StdTyp.Name.Java.java_lang_string)

let%expect_test "T17j: a Java checkcast is printed as __sil_checkcast and verifies" =
  let cfg = new_cfg () in
  let f = java_method "f" ~parameters:[java_object] ~ret_type:java_string in
  let n0 = fresh () and n1 = fresh () in
  let string_sizeof =
    Exp.Sizeof
      { typ= Typ.mk_struct StdTyp.Name.Java.java_lang_string
      ; nbytes= None
      ; dynamic_length= None
      ; subtype= Subtype.subtypes_cast
      ; nullable= false }
  in
  add_proc cfg f
    ~formals:[("o", java_object)]
    ~ret_type:java_string
    [ stmt
        [ load n0 (local_var f "o") java_object
        ; call n1 StdTyp.boolean BuiltinDecl.__cast
            [(Exp.Var n0, java_object); (string_sizeof, StdTyp.void)]
        ; ret_store f (Exp.Var n1) java_string ] ]
  |> ignore ;
  export_and_verify ~lang:Java cfg ~keep:(String.is_substring ~substring:"cast") ;
  [%expect
    {|
          n1 = __sil_checkcast(n0, <java::lang::String>) @?
    --
    ACCEPTED
    |}]


let%expect_test "T17k: Java null is printed as null and verifies" =
  let cfg = new_cfg () in
  let f = java_method "f" ~ret_type:java_object in
  add_proc cfg f ~formals:[] ~ret_type:java_object [stmt [ret_store f Exp.null java_object]]
  |> ignore ;
  export_and_verify ~lang:Java cfg ~keep:(fun l ->
      String.is_prefix l ~prefix:"ret" || String.is_prefix l ~prefix:"store" ) ;
  [%expect {|
          ret null @?
    --
    ACCEPTED
    |}]


let%expect_test "known bug T17m: the SIL return variable is not declared" =
  let cfg = new_cfg () in
  let f = c_fun "f" and cleanup = c_fun "cleanup" in
  let n0 = fresh () in
  add_proc cfg f
    ~formals:[("p", int_ptr)]
    ~ret_type:int_ptr
    [ stmt
        [ load n0 (local_var f "p") int_ptr
        ; ret_store f (Exp.Var n0) int_ptr
        ; call (fresh ()) StdTyp.void cleanup [] ] ]
  |> ignore ;
  export_and_verify ~lang:C cfg ~keep:(String.is_substring ~substring:"return") ;
  [%expect {|
          store &return <- n0:*int @?
    --
    ACCEPTED
    |}]


let%expect_test "known bug T17n: a lambda's captured variables are not declared" =
  let cfg = new_cfg () in
  let f = c_fun "lambda_body" in
  let text = Pvar.mk (Mangled.from_string "text") f in
  let captured : CapturedVar.t list =
    [{pvar= text; typ= StdTyp.int; capture_mode= ByValue; captured_from= None; context_info= None}]
  in
  let n0 = fresh () in
  add_proc cfg f ~captured ~formals:[] ~ret_type:StdTyp.int
    [stmt [load n0 (Exp.Lvar text) StdTyp.int; ret_store f (Exp.Var n0) StdTyp.int]]
  |> ignore ;
  export_and_verify ~lang:C cfg ~keep:(fun l ->
      String.is_prefix l ~prefix:"define" || String.is_substring l ~substring:"&text" ) ;
  [%expect
    {|
    define .source_file = "DUMMY from src/base/Location.ml" .captured = "text,,by_value,<int>" lambda_body() : int {
          n0:int = load &text @?
    --
    ACCEPTED
    |}]
