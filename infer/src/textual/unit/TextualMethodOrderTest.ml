(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C++ class read back from Textual lists its methods in the order the module first names them,
   declarations before definitions. Natively it lists them in the order clang does. The analyses
   that take the first matching method of a class (RacerD's guard pairing, Pulse's copy and
   dispatch lookups) need that order, so the module names a class's members in it. *)

open! IStd
module F = Format

let sourcefile = SourceFile.create ~check_abs_path:false "order.cpp"

let loc = Location.none sourcefile

let node =
  Typ.Name.Cpp.from_qual_name NoTemplate ~is_union:false (QualifiedCppName.of_list ["Node"])


let node_ptr = Typ.mk_ptr (Typ.mk_struct node)

let meth name kind = Procname.ObjC_Cpp (Procname.ObjC_Cpp.make node name kind NoTemplate [])

let ctor = meth "Node" (CPPConstructor (Some "1"))

let dtor = meth "~Node" (CPPDestructor (Some "2"))

let get = meth "get" (CPPMethod (Some "3"))

let user = Procname.from_string_c_fun "user"

let add_proc cfg ?(defined = false) ?(kind = ClangMethodKind.CPP_INSTANCE) ?(ret_annots = []) pname
    ~formals instrs =
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile pname) with
        is_defined= defined
      ; loc
      ; ret_type= StdTyp.void
      ; ret_annots
      ; clang_method_kind= kind
      ; formals=
          List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
      }
  in
  if defined then (
    let start = Procdesc.create_node pdesc loc Start_node [] in
    let exit = Procdesc.create_node pdesc loc Exit_node [] in
    let body = Procdesc.create_node pdesc loc (Stmt_node MethodBody) instrs in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
    Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] )


let print_methods tenv =
  match Tenv.lookup tenv node with
  | Some {methods} ->
      F.printf "Node methods: %a@\n" (Pp.seq ~sep:", " Procname.pp)
        (List.map methods ~f:Struct.name_of_tenv_method)
  | None ->
      F.printf "Node not read back@\n"


(* [struct Node { Node(); ~Node(); int get(); }]: clang lists the constructor, the destructor, then
   [get]. The module defines the constructor and only declares the destructor and [get], which [user]
   calls; by name the declarations would come as [get], [~Node], and the definition last. The
   constructor's declaration names it without its annotation, which its definition carries. *)
let%expect_test "a C++ class reads back with its methods in clang's order" =
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv ~source_file:sourcefile
    ~methods:(List.map [ctor; dtor; get] ~f:Struct.mk_tenv_method)
    node
  |> ignore ;
  print_methods tenv ;
  let cfg = Cfg.create () in
  (* an annotation on the defined constructor, as clang records a capability requirement *)
  add_proc cfg ctor ~defined:true
    ~ret_annots:[{Annot.class_name= "RequiresCapability"; parameters= []}]
    ~formals:[("this", node_ptr)]
    [] ;
  add_proc cfg dtor ~formals:[("this", node_ptr)] [] ;
  add_proc cfg get ~formals:[("this", node_ptr)] [] ;
  let n = Ident.create Ident.knormal 0 in
  let call i callee =
    Sil.Call
      ( (Ident.create Ident.knormal i, StdTyp.void)
      , Exp.Const (Cfun callee)
      , [(Exp.Var n, node_ptr)]
      , loc
      , CallFlags.default )
  in
  add_proc cfg user ~defined:true ~kind:ClangMethodKind.C_FUNCTION
    ~formals:[("x", node_ptr)]
    [ Sil.Load {id= n; e= Exp.Lvar (Pvar.mk (Mangled.from_string "x") user); typ= node_ptr; loc}
    ; call 1 get
    ; call 2 dtor ] ;
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:sourcefile ~filename:"order.sil" tenv cfg
    |> Option.value_exn
  in
  F.printf "-- written@\n" ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"declare" || String.is_prefix line ~prefix:"define" )
  |> List.iter ~f:(fun line ->
      (* the procedure's own name only *)
      match String.substr_index line ~pattern:"`" with
      | Some i ->
          let rest = String.drop_prefix line (i + 1) in
          F.printf "%s %s@\n"
            (String.prefix line (String.index_exn line ' '))
            (String.prefix rest
               (String.index rest '`' |> Option.value ~default:(String.length rest)) )
      | None ->
          F.printf "%s@\n" (String.prefix line 40) ) ;
  F.printf "-- read back@\n" ;
  let textual_file = Textual.SourceFile.create "order.sil" in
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
  | Ok ({tenv}, _) ->
      print_methods tenv ) ;
  [%expect
    {|
    Node methods: Node::Node, Node::~Node, Node::get
    -- written
    declare Node{1}
    declare ~Node(2)
    declare get(3)
    define Node{1}
    define user(x: *Node) : void {
    -- read back
    Node methods: Node::Node, Node::~Node, Node::get
    |}]


(* [struct Map { Map& operator=(const Map&); iterator begin(); template <class K> void emplace(K); }]:
   clang lists [operator=] then [begin], and not [emplace<int>], the instantiated template member a
   call names. Ordered by clang's list when both members are in it and by name otherwise, the three
   are cyclic: [operator=] before [begin] by the list, [begin] before [emplace<int>] and
   [emplace<int>] before [operator=] by name, so a sort follows the order it was given them in.
   Within a class the listed members come first, in clang's order, then the others by name, whatever
   the order the declarations were collected in. *)
let%expect_test "a class's declarations come out in one order whatever order they are collected in"
    =
  let open Textual in
  let decl enclosing_class name =
    { ProcDecl.qualified_name=
        QualifiedProcName.make_qualified_proc_name enclosing_class (ProcName.of_string name)
    ; formals_types= Some []
    ; result_type= Typ.mk_without_attributes Void
    ; attributes= [] }
  in
  let map = QualifiedProcName.Enclosing (TypeName.of_string "Map") in
  let assign = decl map "operator=" in
  let begin_ = decl map "begin" in
  let emplace = decl map "emplace<int>" in
  let clear = decl map "clear" in
  let user = decl TopLevel "user" in
  let other = decl (QualifiedProcName.Enclosing (TypeName.of_string "Aux")) "zap" in
  let index_of (p : ProcDecl.t) =
    List.findi [assign; begin_] ~f:(fun _ (q : ProcDecl.t) ->
        QualifiedProcName.equal p.qualified_name q.qualified_name )
    |> Option.map ~f:fst
  in
  let name (p : ProcDecl.t) = F.asprintf "%a" QualifiedProcName.pp p.qualified_name in
  let rec permutations = function
    | [] ->
        [[]]
    | l ->
        List.concat_mapi l ~f:(fun i x ->
            List.filteri l ~f:(fun j _ -> j <> i) |> permutations |> List.map ~f:(List.cons x) )
  in
  let orders =
    permutations [assign; begin_; emplace; clear; user; other]
    |> List.map ~f:(fun l ->
        List.sort l ~compare:(TextualOfSil.compare_declarations ~index_of) |> List.map ~f:name )
    |> List.dedup_and_sort ~compare:(List.compare String.compare)
  in
  F.printf "%d order(s) over 720 input orders@\n" (List.length orders) ;
  List.iter orders ~f:(fun order -> F.printf "%s@\n" (String.concat ~sep:", " order)) ;
  [%expect
    {|
    1 order(s) over 720 input orders
    user, Aux.zap, Map.operator=, Map.begin, Map.clear, Map.emplace<int>
    |}]


(* the same class through a module: [user] calls the three members, none defined; the class reads
   back with clang's two members first, in clang's order, and the template member after them *)
let%expect_test "a class with an unlisted template member reads back with clang's members first" =
  let map =
    Typ.Name.Cpp.from_qual_name NoTemplate ~is_union:false (QualifiedCppName.of_list ["Map"])
  in
  let map_ptr = Typ.mk_ptr (Typ.mk_struct map) in
  let meth name id =
    Procname.ObjC_Cpp (Procname.ObjC_Cpp.make map name (CPPMethod (Some id)) NoTemplate [])
  in
  let assign = meth "operator=" "7" in
  let begin_ = meth "begin" "8" in
  let emplace = meth "emplace<int>" "9" in
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv ~source_file:sourcefile
    ~methods:(List.map [assign; begin_] ~f:Struct.mk_tenv_method)
    map
  |> ignore ;
  let cfg = Cfg.create () in
  List.iter [assign; begin_; emplace] ~f:(fun pname ->
      add_proc cfg pname ~formals:[("this", map_ptr)] [] ) ;
  let n = Ident.create Ident.knormal 0 in
  let call i callee =
    Sil.Call
      ( (Ident.create Ident.knormal i, StdTyp.void)
      , Exp.Const (Cfun callee)
      , [(Exp.Var n, map_ptr)]
      , loc
      , CallFlags.default )
  in
  add_proc cfg user ~defined:true ~kind:ClangMethodKind.C_FUNCTION
    ~formals:[("x", map_ptr)]
    [ Sil.Load {id= n; e= Exp.Lvar (Pvar.mk (Mangled.from_string "x") user); typ= map_ptr; loc}
    ; call 1 emplace
    ; call 2 begin_
    ; call 3 assign ] ;
  let text =
    TextualOfSil.to_string ~lang:C ~sil_source_file:sourcefile ~filename:"order.sil" tenv cfg
    |> Option.value_exn
  in
  let textual_file = Textual.SourceFile.create "order.sil" in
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
  | Ok ({tenv}, _) -> (
    match Tenv.lookup tenv map with
    | Some {methods} ->
        F.printf "Map methods: %a@\n" (Pp.seq ~sep:", " Procname.pp)
          (List.map methods ~f:Struct.name_of_tenv_method)
    | None ->
        F.printf "Map not read back@\n" ) ) ;
  [%expect {| Map methods: Map::operator=, Map::begin, Map::emplace<int> |}]
