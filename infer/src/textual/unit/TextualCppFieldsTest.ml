(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend records facts of a C/C++ procedure that its type does not say: which formals
   are declared [unused] (liveness), the record a method returning a reference to one of its
   elements indexes (Pulse), that a function has the [constructor] attribute (the static
   constructor stall checker), its [sentinel] attribute, that its return type is not POD (Pulse
   summaries), and that a constructor does not throw or may throw (Pulse's models of [new]). It
   also records the node that closes the code block an Objective-C [@autoreleasepool] opens. Each
   is written when it is not the default, on definitions and declarations, and read back. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.create ~check_abs_path:false "A.cpp"

let loc = Location.none sourcefile

(* class A *)
let class_a =
  Typ.CppClass
    {name= QualifiedCppName.of_list ["A"]; template_spec_info= NoTemplate; is_union= false}


let this_typ = Typ.mk_ptr (Typ.mk_struct class_a)

let int_ref = Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference StdTyp.int

let cpp_method ?(params = []) name =
  Procname.ObjC_Cpp
    (Procname.ObjC_Cpp.make class_a name
       (CPPMethod (Some (F.sprintf "_ZN1A%d%sEv" (String.length name) name)))
       NoTemplate
       (List.map params ~f:Procname.Parameter.of_typ) )


let c_function name = Procname.from_string_c_fun name

(* the fields this test sets *)
type fields =
  { unused_formals: int list
  ; scalar_indexed_return: (Typ.Name.t * Typ.t) option
  ; static_ctor: bool
  ; sentinel: (int * int) option
  ; ret_pod: bool
  ; nothrow: bool option }

let none =
  { unused_formals= []
  ; scalar_indexed_return= None
  ; static_ctor= false
  ; sentinel= None
  ; ret_pod= true
  ; nothrow= None }


let fields_of (attrs : ProcAttributes.t) =
  { unused_formals= attrs.unused_formals
  ; scalar_indexed_return= attrs.cpp_scalar_indexed_return
  ; static_ctor= attrs.is_static_ctor
  ; sentinel= attrs.sentinel_attr
  ; ret_pod= attrs.is_ret_type_pod
  ; nothrow= attrs.cpp_constructor_is_nothrow }


let pp_fields fmt f =
  let items =
    ( if List.is_empty f.unused_formals then []
      else
        [ F.asprintf "unused_formals=[%a]"
            (Pp.seq ~sep:"," (fun fmt -> F.pp_print_int fmt))
            f.unused_formals ] )
    @ Option.value_map f.scalar_indexed_return ~default:[] ~f:(fun (record, elt) ->
        [F.asprintf "scalar_indexed_return=(%a, %a)" Typ.Name.pp record (Typ.pp_full Pp.text) elt] )
    @ (if f.static_ctor then ["static_ctor"] else [])
    @ Option.value_map f.sentinel ~default:[] ~f:(fun (s, n) -> [F.sprintf "sentinel=(%d,%d)" s n])
    @ (if f.ret_pod then [] else ["ret_not_pod"])
    @ Option.value_map f.nothrow ~default:[] ~f:(fun b -> [F.sprintf "nothrow=%b" b])
  in
  F.pp_print_string fmt (if List.is_empty items then "(none)" else String.concat ~sep:" " items)


let with_fields (attrs : ProcAttributes.t) f =
  { attrs with
    unused_formals= f.unused_formals
  ; cpp_scalar_indexed_return= f.scalar_indexed_return
  ; is_static_ctor= f.static_ctor
  ; sentinel_attr= f.sentinel
  ; is_ret_type_pod= f.ret_pod
  ; cpp_constructor_is_nothrow= f.nothrow }


type proc =
  { pname: Procname.t
  ; formals: (string * Typ.t) list
  ; ret_type: Typ.t
  ; is_defined: bool
  ; fields: fields }

let this = ("this", this_typ)

let procs =
  [ (* [int& A::at(int i, int unused)], returning [reinterpret_cast<int*>(this)[i]] *)
    { pname= cpp_method "at" ~params:[StdTyp.int; StdTyp.int]
    ; formals= [this; ("i", StdTyp.int); ("u", StdTyp.int)]
    ; ret_type= int_ref
    ; is_defined= true
    ; fields= {none with unused_formals= [2]; scalar_indexed_return= Some (class_a, StdTyp.int)} }
  ; { pname= cpp_method "make"
    ; formals= [this]
    ; ret_type= StdTyp.void
    ; is_defined= true
    ; fields= {none with nothrow= Some true} }
  ; { pname= cpp_method "get"
    ; formals= [this]
    ; ret_type= StdTyp.void
    ; is_defined= true
    ; fields= {none with ret_pod= false; nothrow= Some false} }
  ; { pname= c_function "init"
    ; formals= []
    ; ret_type= StdTyp.void
    ; is_defined= true
    ; fields= {none with static_ctor= true} }
  ; { pname= c_function "logv"
    ; formals= [("fmt", StdTyp.int)]
    ; ret_type= StdTyp.void
    ; is_defined= true
    ; fields= {none with sentinel= Some (0, 1)} }
  ; (* the control: nothing is written for a procedure whose fields are the defaults *)
    {pname= c_function "plain"; formals= []; ret_type= StdTyp.void; is_defined= true; fields= none}
  ; (* declared and called by [plain] *)
    { pname= c_function "ext"
    ; formals= [("x", StdTyp.int); ("y", StdTyp.int)]
    ; ret_type= StdTyp.void
    ; is_defined= false
    ; fields= {none with unused_formals= [1]; sentinel= Some (1, 0); ret_pod= false} }
  ; { pname= c_function "ext_init"
    ; formals= []
    ; ret_type= StdTyp.void
    ; is_defined= false
    ; fields= {none with static_ctor= true; nothrow= Some false} } ]


let declared = List.filter procs ~f:(fun p -> not p.is_defined)

let add_proc cfg {pname; formals; ret_type; is_defined; fields} =
  let attrs =
    with_fields
      { (ProcAttributes.default sourcefile pname) with
        is_defined
      ; loc
      ; clang_method_kind= (if List.is_empty formals then C_FUNCTION else CPP_INSTANCE)
      ; formals=
          List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
      ; ret_type }
      fields
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  if is_defined then (
    let calls =
      if Procname.equal pname (c_function "plain") then
        List.map declared ~f:(fun callee ->
            Sil.Call
              ( (Ident.create_fresh Ident.knormal, callee.ret_type)
              , Exp.Const (Cfun callee.pname)
              , List.map callee.formals ~f:(fun (_, typ) -> (Exp.zero, typ))
              , loc
              , CallFlags.default ) )
      else []
    in
    let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
    let start = node Start_node [] in
    let body = node (Stmt_node MethodBody) calls in
    let exit = node Exit_node [] in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
    Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] )


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let%expect_test "the C/C++ facts of procedures are written when set and read back" =
  let cfg = Cfg.create () in
  List.iter procs ~f:(add_proc cfg) ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"A.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      String.is_prefix line ~prefix:"define" || String.is_prefix line ~prefix:"declare" )
  |> List.sort ~compare:String.compare |> List.iter ~f:print_endline ;
  let textual_file = Textual.SourceFile.create "A.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      List.iter procs ~f:(fun {pname; fields} ->
          match Procname.Hash.find_opt back pname with
          | None ->
              printf "%a: no procedure read back@\n" Procname.pp pname
          | Some pdesc ->
              let read = fields_of (Procdesc.get_attributes pdesc) in
              printf "%a: %a%s@\n" Procname.pp pname pp_fields read
                (if Poly.equal read fields then "" else " (differs from the capture)") ) ) ;
  [%expect
    {|
    declare .ret_not_pod .sentinel = "1", "0" ext(x: int, y: .unused int) : void
    declare .static_ctor .nothrow = "false" ext_init() : void
    define .plain_name = "at" .scalar_indexed_return = "<A>" A.`at(_ZN1A2atEv)`(this: *A, i: int, u: .unused int) : .lvalue_reference *int {
    define .plain_name = "get" .ret_not_pod .nothrow = "false" A.`get(_ZN1A3getEv)`(this: *A) : void {
    define .plain_name = "make" .nothrow A.`make(_ZN1A4makeEv)`(this: *A) : void {
    define .sentinel = "0", "1" logv(fmt: int) : void {
    define .static_ctor init() : void {
    define plain() : void {
    A::at: unused_formals=[2] scalar_indexed_return=(class A, int)
    A::make: nothrow=true
    A::get: ret_not_pod nothrow=false
    init: static_ctor
    logv: sentinel=(0,1)
    plain: (none)
    ext: unused_formals=[1] sentinel=(1,0) ret_not_pod
    ext_init: static_ctor nothrow=false
    |}]


(* [@autoreleasepool { body }]: the node that pushes the pool opens a code block that the node
   popping it closes *)
let%expect_test "the node that closes a code block is read back" =
  let cfg = Cfg.create () in
  let pname = c_function "pool" in
  let pdesc =
    Cfg.create_proc_desc cfg
      {(ProcAttributes.default sourcefile pname) with is_defined= true; loc; ret_type= StdTyp.void}
  in
  let call callee =
    Sil.Call
      ( (Ident.create_fresh Ident.knormal, StdTyp.void)
      , Exp.Const (Cfun callee)
      , []
      , loc
      , CallFlags.default )
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let push = node (Stmt_node (Call "push")) [call BuiltinDecl.objc_autorelease_pool_push] in
  let body = node (Stmt_node MethodBody) [call (c_function "work")] in
  let pop = node (Stmt_node (Call "pop")) [call BuiltinDecl.objc_autorelease_pool_pop] in
  let exit = node Exit_node [] in
  Procdesc.Node.set_code_block_exit push ~code_block_exit:pop ;
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[push] ~exn:[] ;
  Procdesc.node_set_succs pdesc push ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[pop] ~exn:[] ;
  Procdesc.node_set_succs pdesc pop ~normal:[exit] ~exn:[] ;
  let code_block_exits pdesc =
    Procdesc.fold_nodes pdesc ~init:[] ~f:(fun acc node ->
        match (Procdesc.Node.view node).code_block_exit with
        | Some exit ->
            (Procdesc.Node.get_id node, Procdesc.Node.get_id exit) :: acc
        | None ->
            acc )
  in
  let pp_exits fmt exits =
    Pp.seq ~sep:", "
      (fun fmt (n, e) -> F.fprintf fmt "%a -> %a" Procdesc.Node.pp_id n Procdesc.Node.pp_id e)
      fmt exits
  in
  let native = code_block_exits pdesc in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"pool.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  printf "native: %a@\n" pp_exits native ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_substring line ~substring:"code_block_exit")
  |> List.iter ~f:(fun line -> print_endline (String.strip line)) ;
  let textual_file = Textual.SourceFile.create "pool.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back -> (
    match Procname.Hash.find_opt back pname with
    | None ->
        printf "pool: no procedure read back@\n"
    | Some pdesc ->
        let read = code_block_exits pdesc in
        printf "read back: %a%s@\n" pp_exits read
          ( if
              List.equal
                (fun (n1, e1) (n2, e2) ->
                  Procdesc.Node.equal_id n1 n2 && Procdesc.Node.equal_id e1 e2 )
                read native
            then ""
            else " (differs from the capture)" ) ) ) ;
  [%expect
    {|
    native: 2 -> 4
    #node_2 .stmt = "Call", "push" .code_block_exit = "node_4": @?
    read back: 2 -> 4
    |}]
