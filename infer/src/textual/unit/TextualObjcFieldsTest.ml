(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend records facts of Objective-C classes, methods and blocks that their types do
   not say: which names are classes and which protocols (a class and a protocol may share a name),
   the protocols a class adopts and the methods its interface declares, the property attributes of
   a field, that a procedure is compiled with ARC, the field a property accessor reads or writes,
   the callee a block is passed to, and where each variable a block captures comes from. Each is
   written when it is not the default and read back; a method's and a block's ClangMethodKind is
   what its name says. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let file = SourceFile.create ~check_abs_path:false "f.m"

let at line col = {(Location.none file) with line; col}

let objc_class = Typ.Name.Objc.from_string

let objc_protocol name =
  Typ.Name.Objc.protocol_from_qual_name (QualifiedCppName.of_qual_string name)


let ptr name = Typ.mk_ptr (Typ.mk_struct name)

let class_a = objc_class "A"

let nsobject = objc_class "NSObject"

(* the protocol [NSObject], which has the name of the class *)
let nsobject_protocol = objc_protocol "NSObject"

let objc_method ?(kind = Procname.ObjC_Cpp.ObjCInstanceMethod) ?(parameters = []) name =
  Procname.ObjC_Cpp (Procname.ObjC_Cpp.make class_a name kind NoTemplate parameters)


let getter_c = objc_method "c"

let setter_c = objc_method "setC:" ~parameters:[Some nsobject]

let make = objc_method "make" ~kind:ObjCClassMethod

let go = objc_method "go:" ~parameters:[Some nsobject]

let run = objc_method "run:" ~parameters:[None]

let block = Procname.Block {class_name= Some class_a; name= "objc_block_f.m:27"; mangled= "2760d160"}

(* as clang makes the field of an Objective-C property: weak or not as the property is *)
let field name props =
  let is_weak = List.mem props Struct.Weak ~equal:Struct.equal_objc_property_attribute in
  Struct.mk_field ~objc_property_attributes:props
    (Fieldname.make ~is_weak class_a name)
    (ptr nsobject)


let field_c = field "_c" [Copy]

let fields = [field_c; field "_s" [Strong]; field "_w" [Weak]; field "_x" []]

(* [@protocol NSObject], [@protocol Unused], [@interface NSObject <NSObject>] and
   [@interface A : NSObject <NSObject> { _c (copy), _s (strong), _w (weak), _x }], whose interface
   declares [c] and [+make] *)
let unused_protocol = objc_protocol "Unused"

let fill_tenv tenv =
  Tenv.mk_struct tenv nsobject_protocol |> ignore ;
  (* a protocol no procedure names, which clang records too *)
  Tenv.mk_struct tenv unused_protocol |> ignore ;
  (* clang records the file of an interface (objcInterface_decl.ml), not of a protocol *)
  Tenv.mk_struct tenv ~objc_protocols:[nsobject_protocol] ~source_file:file nsobject |> ignore ;
  Tenv.mk_struct tenv ~fields ~supers:[nsobject] ~objc_protocols:[nsobject_protocol]
    ~source_file:file ~exported_objc_methods:[getter_c; make]
    ~methods:(List.map [getter_c; setter_c; make; go; run; block] ~f:Struct.mk_tenv_method)
    class_a
  |> ignore


(* the variables [block] captures, of [owner] ([go], which builds the block, as clang names them):
   [self], the local [k], the formal [o] of [go], which [go] checks for null, and the [__weak] local
   [ws] *)
let captures_of owner =
  let var name typ captured_from context_info =
    { CapturedVar.pvar= Pvar.mk (Mangled.from_string name) owner
    ; typ
    ; capture_mode= ByValue
    ; captured_from
    ; context_info }
  in
  [ var "self" (ptr class_a) None None
  ; var "k" StdTyp.int
      (Some {loc= at 26 3; is_formal= None})
      (Some {is_checked_for_null= false; is_internal_pointer_of= None})
  ; var "o" (ptr nsobject)
      (Some {loc= at 25 13; is_formal= Some go})
      (Some {is_checked_for_null= true; is_internal_pointer_of= Some (Typ.mk_ptr StdTyp.char)})
  ; var "ws"
      (Typ.mk_ptr ~ptr_kind:Pk_objc_weak (Typ.mk_struct class_a))
      (Some {loc= at 24 3; is_formal= None})
      None ]


type proc =
  { pname: Procname.t
  ; formals: (string * Typ.t) list
  ; is_defined: bool
  ; arc: bool
  ; accessor: ProcAttributes.objc_accessor_type option
  ; block_as_arg: ProcAttributes.block_as_arg_attributes option
  ; captured: CapturedVar.t list }

let proc ?(formals = []) ?(is_defined = true) ?(arc = false) ?accessor ?block_as_arg
    ?(captured = []) pname =
  {pname; formals; is_defined; arc; accessor; block_as_arg; captured}


let self = ("self", ptr class_a)

let procs =
  [ proc getter_c ~formals:[self] ~arc:true ~accessor:(Objc_getter field_c)
  ; proc setter_c ~formals:[self; ("c", ptr nsobject)] ~arc:true ~accessor:(Objc_setter field_c)
  ; (* the control: a class method with no facts *)
    proc make
  ; proc go ~formals:[self; ("o", ptr nsobject)] ~arc:true
  ; proc run ~formals:[self; ("blk", StdTyp.void_star)] ~is_defined:false
  ; proc block
      ~formals:[("i", StdTyp.int)]
      ~arc:true ~captured:(captures_of go)
      ~block_as_arg:{passed_to= run; passed_as_noescape_block= true; in_outer_block= false} ]


let add_proc cfg {pname; formals; is_defined; arc; accessor; block_as_arg; captured} =
  let loc = at 10 3 in
  let formals =
    List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
  in
  let attrs =
    { (ProcAttributes.default file pname) with
      is_defined
    ; loc
    ; formals
    ; ret_type= StdTyp.void
    ; is_objc_arc_on= arc
    ; objc_accessor= accessor
    ; block_as_arg_attributes= block_as_arg
    ; captured
    ; clang_method_kind=
        ( match pname with
        | ObjC_Cpp {kind= ObjCClassMethod} ->
            OBJC_CLASS
        | Block _ ->
            BLOCK
        | _ ->
            OBJC_INSTANCE ) }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  if is_defined then (
    let pvar name = Pvar.mk (Mangled.from_string name) pname in
    let load name typ =
      let id = Ident.create_fresh Ident.knormal in
      (id, Sil.Load {id; e= Exp.Lvar (pvar name); typ; loc})
    in
    let instrs =
      if Procname.equal pname go then
        (* [b = ^{...}; [self run:b]] *)
        let loaded =
          List.map (captures_of go) ~f:(fun ({CapturedVar.pvar; typ} as var) ->
              let id, instr = load (Mangled.to_string (Pvar.get_name pvar)) typ in
              (instr, (Exp.Var id, var)) )
        in
        let self_id, load_self = load "self" (ptr class_a) in
        let b_id, load_b = load "b" StdTyp.void_star in
        List.map loaded ~f:fst
        @ [ Sil.Store
              { e1= Exp.Lvar (pvar "b")
              ; typ= StdTyp.void_star
              ; e2= Exp.Closure {name= block; captured_vars= List.map loaded ~f:snd}
              ; loc }
          ; load_self
          ; load_b
          ; Sil.Call
              ( (Ident.create_fresh Ident.knormal, StdTyp.void)
              , Exp.Const (Cfun run)
              , [(Exp.Var self_id, ptr class_a); (Exp.Var b_id, StdTyp.void_star)]
              , loc
              , {CallFlags.default with cf_virtual= true} ) ]
      else []
    in
    if Procname.equal pname go then
      Procdesc.set_attributes pdesc
        {attrs with locals= [ProcAttributes.default_var_data (pvar "b") StdTyp.void_star]; loc} ;
    let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
    let start = node Start_node [] in
    let body = node (Stmt_node MethodBody) instrs in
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
  |> Result.map ~f:(fun (({cfg; tenv} : TextualParser.TextualFile.sil), _) -> (cfg, tenv))
  |> Result.map_error ~f:snd


let same b = if b then "" else " (differs from the capture)"

let equal_block_as_arg
    ({passed_to; passed_as_noescape_block; in_outer_block} : ProcAttributes.block_as_arg_attributes)
    (b : ProcAttributes.block_as_arg_attributes) =
  Procname.equal passed_to b.passed_to
  && Bool.equal passed_as_noescape_block b.passed_as_noescape_block
  && Bool.equal in_outer_block b.in_outer_block


let equal_accessor (a : ProcAttributes.objc_accessor_type) (b : ProcAttributes.objc_accessor_type) =
  match (a, b) with
  | Objc_getter a, Objc_getter b | Objc_setter a, Objc_setter b ->
      Struct.equal_field a b
  | Objc_getter _, Objc_setter _ | Objc_setter _, Objc_getter _ ->
      false


let pp_kind fmt (kind : ClangMethodKind.t) = F.pp_print_string fmt (ClangMethodKind.to_string kind)

(* the closures a procedure builds *)
let closures pdesc =
  Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _ (instr : Sil.instr) ->
      match instr with Store {e2= Closure closure} -> closure :: acc | _ -> acc )


let equal_closures =
  List.equal (fun (a : Exp.closure) (b : Exp.closure) ->
      Procname.equal a.name b.name
      && List.equal (fun (_, x) (_, y) -> CapturedVar.equal x y) a.captured_vars b.captured_vars )


let%expect_test "the Objective-C facts of classes, methods and blocks are written and read back" =
  let tenv = Tenv.create () in
  fill_tenv tenv ;
  let cfg = Cfg.create () in
  List.iter procs ~f:(add_proc cfg) ;
  let text = TextualOfSil.to_string ~lang:C ~filename:"f.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      List.exists ["define"; "declare"; "type"; "  *&b"] ~f:(fun prefix ->
          String.is_prefix line ~prefix ) )
  |> List.sort ~compare:String.compare |> List.iter ~f:print_endline ;
  let textual_file = Textual.SourceFile.create "f.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok (back, back_tenv) ->
      List.iter procs ~f:(fun {pname} ->
          let native = Procname.Hash.find cfg pname in
          match Procname.Hash.find_opt back pname with
          | None ->
              printf "%a: no procedure read back@\n" Procname.pp_unique_id pname
          | Some pdesc ->
              let a = Procdesc.get_attributes native and b = Procdesc.get_attributes pdesc in
              let accessor =
                Option.value_map b.objc_accessor ~default:""
                  ~f:(fun (accessor : ProcAttributes.objc_accessor_type) ->
                    match accessor with
                    | Objc_getter {name} ->
                        "; getter of " ^ Fieldname.to_string name
                    | Objc_setter {name} ->
                        "; setter of " ^ Fieldname.to_string name )
              in
              let block_as_arg =
                Option.value_map b.block_as_arg_attributes ~default:"" ~f:(fun attrs ->
                    F.asprintf "; %a" ProcAttributes.pp_block_as_arg_attributes attrs )
              in
              printf "%a: %a%s%s%s; captured %d; closures %d%s@\n" Procname.pp_unique_id pname
                pp_kind b.clang_method_kind
                (if b.is_objc_arc_on then "; arc" else "")
                accessor block_as_arg (List.length b.captured)
                (List.length (closures pdesc))
                (same
                   ( ClangMethodKind.equal a.clang_method_kind b.clang_method_kind
                   && Bool.equal a.is_objc_arc_on b.is_objc_arc_on
                   && Option.equal equal_accessor a.objc_accessor b.objc_accessor
                   && Option.equal equal_block_as_arg a.block_as_arg_attributes
                        b.block_as_arg_attributes
                   && List.equal CapturedVar.equal a.captured b.captured
                   && equal_closures (closures native) (closures pdesc) ) ) ) ;
      List.iter [nsobject_protocol; unused_protocol; nsobject; class_a] ~f:(fun name ->
          let native = Tenv.lookup tenv name |> Option.value_exn in
          match Tenv.lookup back_tenv name with
          | None ->
              printf "%a: not read back@\n" Typ.Name.pp name
          | Some ({fields; objc_protocols; exported_objc_methods; source_file} : Struct.t) ->
              let pp_field fmt ({name; objc_property_attributes} : Struct.field) =
                F.fprintf fmt "%s%s%s" (Fieldname.get_field_name name)
                  ( match Fieldname.is_weak name with
                  | Some true ->
                      " (weak name)"
                  | Some false ->
                      ""
                  | None ->
                      " (no weak info)" )
                  ( if List.is_empty objc_property_attributes then ""
                    else
                      F.asprintf " %a"
                        (Pp.seq ~sep:"," (fun fmt (attr : Struct.objc_property_attribute) ->
                             F.pp_print_string fmt
                               ( match attr with
                               | Copy ->
                                   "copy"
                               | Strong ->
                                   "strong"
                               | Weak ->
                                   "weak" ) ) )
                        objc_property_attributes )
              in
              printf "%a: fields [%a]; protocols [%a]; exported [%a]%s%s@\n" Typ.Name.pp name
                (Pp.seq ~sep:"; " pp_field) fields (Pp.seq ~sep:", " Typ.Name.pp) objc_protocols
                (Pp.seq ~sep:", " Procname.pp_unique_id)
                exported_objc_methods
                (if Option.is_some source_file then "; source file" else "")
                (same
                   ( List.equal Struct.equal_field fields native.fields
                   && List.equal (Option.equal Bool.equal)
                        (List.map fields ~f:(fun ({name} : Struct.field) -> Fieldname.is_weak name))
                        (List.map native.fields ~f:(fun ({name} : Struct.field) ->
                             Fieldname.is_weak name ) )
                   && List.equal Typ.Name.equal objc_protocols native.objc_protocols
                   && List.equal Procname.equal exported_objc_methods native.exported_objc_methods
                   && Option.equal SourceFile.equal source_file native.source_file ) ) ) ) ;
  [%expect
    {|
    declare .block = "objc_block_f.m:27", "2760d160" .block_class = "<A>" `objc_block_f::m:27_2760d160`() : void
    declare .plain_name = "c" .objc_arc .objc_getter = "<A>", "_c" A.`c[instance]`(*A) : void @[10:3]
    declare .plain_name = "go:" .objc_arc A.`go:(class NSObject)[instance]`(*A, *NSObject) : void @[10:3]
    declare .plain_name = "make" A.`make[class]`() : void @[10:3]
    declare .plain_name = "run:" A.`run:[instance]`(self: *A, blk: *void) : void @[10:3]
    declare .plain_name = "setC:" .objc_arc .objc_setter = "<A>", "_c" A.`setC:(class NSObject)[instance]`(*A, *NSObject) : void @[10:3]
    define .block = "objc_block_f.m:27", "2760d160" .block_class = "<A>" .objc_arc .block_passed_to = "A.run:[instance]" .noescape .captured = "self,,by_value,<*A>", "of=A.go:(class NSObject)[instance]" .captured = "k,,by_value,<int>", "from=26:3", "context", "of=A.go:(class NSObject)[instance]" .captured = "o,,by_value,<*NSObject>", "from=25:13", "formal=A.go:(class NSObject)[instance]", "context", "checked_for_null", "internal_pointer_of=<*int<char>>", "of=A.go:(class NSObject)[instance]" .captured = "ws,,by_value,<.weak *A>", "from=24:3", "of=A.go:(class NSObject)[instance]" `objc_block_f::m:27_2760d160`(i: int) : void { @[10:3]
    define .plain_name = "c" .objc_arc .objc_getter = "<A>", "_c" A.`c[instance]`(self: *A) : void { @[10:3]
    define .plain_name = "go:" .objc_arc A.`go:(class NSObject)[instance]`(self: *A, o: *NSObject) : void { @[10:3]
    define .plain_name = "make" A.`make[class]`() : void { @[10:3]
    define .plain_name = "setC:" .objc_arc .objc_setter = "<A>", "_c" A.`setC:(class NSObject)[instance]`(self: *A, c: *NSObject) : void { @[10:3]
    type A extends NSObject = .kind = "objc_class" .objc_protocols = "protocol NSObject" .objc_exported = "instance", "c", "<A>" .objc_exported = "class", "make", "<A>" {
    type NSObject = .kind = "objc_class" .objc_protocols = "protocol NSObject" {
    type `protocol NSObject` = .kind = "objc_protocol" {}
    type `protocol Unused` = .kind = "objc_protocol" {}
    class A.c[instance]: OBJC_INSTANCE; arc; getter of _c; captured 0; closures 0
    class A.setC:(class NSObject)[instance]: OBJC_INSTANCE; arc; setter of _c; captured 0; closures 0
    class A.make[class]: OBJC_CLASS; captured 0; closures 0
    class A.go:(class NSObject)[instance]: OBJC_INSTANCE; arc; captured 0; closures 1
    class A.run:[instance]: OBJC_INSTANCE; captured 0; closures 0
    objc_block_f.m:27_2760d160: BLOCK; arc; { passed_to=A.run:;passed_as_noescape_block=true; in_outer_block:false } ; captured 4; closures 0
    protocol NSObject: fields []; protocols []; exported []
    protocol Unused: fields []; protocols []; exported []
    class NSObject: fields []; protocols [protocol NSObject]; exported []; source file
    class A: fields [_c copy; _s strong; _w (weak name) weak; _x]; protocols [protocol NSObject]; exported [class A.c[instance], class A.make[class]]; source file
    |}]
