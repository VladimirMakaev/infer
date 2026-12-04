(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module W = CaptureWire
module S = CaptureSchema
module D = CaptureWire.Desc

[@@@ocaml.warning "-18-40-41-42"]

let ( = ), ( <> ), ( < ), ( > ), ( <= ), ( >= ) = Int.(( = ), ( <> ), ( < ), ( > ), ( <= ), ( >= ))

(** Tests of the capture codec that the ppx does not generate, run by [@runtest]:
    - round trips of hand-written values with the tricky cases (float bits, [Some ""], [Some 0],
      [None] inside lists, enum 0 inside a oneof, big integers, detached CFG endpoints);
    - the oracle: rows whose fields, cases and enum values cover every line of the manifest, checked
      by a schema-driven walk of the bytes, with an exemption list that is empty;
    - one rejection test per canonical rule and per decoder guard, naming the rule;
    - the CFG codec and its oracle, and the idempotence of the WTO rebuild;
    - the evolution checks, on fake descriptor graphs;
    - the frozen fixtures of earlier minors;
    - the protoc golden test, both ways, when protoc is installed (required when
      [INFER_REQUIRE_PROTOC=1]).

    Inputs, from the environment: [CAPTURE_MANIFEST], [CAPTURE_VERSION], [CAPTURE_PROTO],
    [CAPTURE_FIXTURES] (a directory). [CAPTURE_TESTS_WRITE_FIXTURE=<file>] writes the fixture of the
    current minor instead. *)

let failures = ref 0

let checks = ref 0

let check name b =
  incr checks ;
  if not b then (
    incr failures ;
    Printf.printf "FAIL %s\n%!" name )


let same a b = Int.equal (Poly.compare a b) 0

let getenv_exn var =
  match Sys.getenv var with
  | Some v ->
      v
  | None ->
      Printf.printf "CaptureTests: %s is not set (run through dune build @runtest)\n" var ;
      Stdlib.exit 2


(** {1 Round trips} *)

let rt name ~encode ~decode ~equal v =
  match decode (encode v) with
  | v' ->
      check (name ^ ": round trip") (equal v v') ;
      check (name ^ ": re-encode byte-identical") (String.equal (encode v) (encode v'))
  | exception W.Malformed m ->
      check (Printf.sprintf "%s: decodes (%s)" name m) false


let sf = SourceFile.invalid "pilot.c"

let loc = {Location.file= sf; line= -1; col= 7; macro_file_opt= Some sf; macro_line= 3}

let qual = QualifiedCppName.of_list ["ns"; "A<int>"]

let template =
  Typ.Template
    { mangled= Some "_Z1AIiE"
    ; args=
        [Typ.TInt Int64.min_value; TInt 0L; TNull; TNullPtr; TOpaque; TType (Typ.mk (Tint IChar))]
    }


let cpp_name = Typ.Name.Cpp.from_qual_name template ~is_union:true qual

let names =
  [ cpp_name
  ; Typ.Name.Java.from_string "a.b.C"
  ; Typ.Name.Objc.from_string "NSFoo"
  ; Typ.CStruct (QualifiedCppName.of_list [])
  ; Typ.CStruct qual
  ; Typ.CUnion qual
  ; Typ.ObjcBlock {class_name= None; name= ""; mangled= "m"}
  ; Typ.CFunction {c_name= qual; c_mangled= Some ""; c_template_args= NoTemplate}
  ; Typ.SwiftClosure (Mangled.mangled "p" "") ]


let typs =
  let i = Typ.mk (Tint IChar) in
  [ i
  ; Typ.mk ~quals:(Typ.mk_type_quals ~is_const:true ~is_volatile:true ()) (Tint IU128)
  ; Typ.mk (Tfloat FLongDouble)
  ; Typ.mk Tvoid
  ; Typ.mk (Tfun None)
  ; Typ.mk (Tfun (Some {params_type= [i; i]; return_type= i}))
  ; Typ.mk_ptr ~ptr_kind:Pk_objc_nonnull_block i
  ; Typ.mk (TVar "")
  ; Typ.mk (TVar "T")
  ; Typ.mk_array ~stride:(IntLit.of_int 8) i
  ; Typ.mk_array ~length:(IntLit.of_string "123456789012345678901234567890") ~stride:IntLit.zero i
  ; Typ.mk_array ~length:(IntLit.of_string "-98765432109876543210") i ]
  @ List.map names ~f:Typ.mk_struct


let pname_c = Procname.from_string_c_fun "foo"

let pname_cpp =
  Procname.ObjC_Cpp
    { class_name= cpp_name
    ; kind= CPPMethod (Some "_ZN1A1fEv")
    ; method_name= ""
    ; parameters= [None; Some cpp_name; None]
    ; template_args= template }


let pnames = [pname_c; pname_cpp; Procname.make_objc_dealloc (Typ.Name.Objc.from_string "NSFoo")]

let pvar = Pvar.mk (Mangled.from_string "x") pname_cpp

let gvar =
  Pvar.mk_global ~is_constexpr:true ~is_pod:false ~translation_unit:sf ~template_args:template
    (Mangled.mangled "g" "_Zg")


let id = Ident.create_normal (Ident.string_to_name "") 0

let id2 = Ident.create Ident.knone (-5)

let ikind = Typ.mk (Tint ILongLong)

let call_flags ?(virtual_ = false) () =
  { CallFlags.cf_assign_last_arg= false
  ; cf_injected_destructor= false
  ; cf_interface= false
  ; cf_is_objc_block= false
  ; cf_is_objc_getter_setter= false
  ; cf_virtual= virtual_
  ; cf_return_null_checked= false
  ; cf_caller_ret_annots= [] }


let exps =
  let e = Exp.Var id in
  [ e
  ; Exp.Lvar pvar
  ; Exp.Lvar gvar
  ; Exp.Const (Cfloat (-0.))
  ; Exp.Const (Cfloat Float.nan)
  ; Exp.Const (Cfloat Float.min_positive_subnormal_value)
  ; Exp.Const (Cint (IntLit.of_int64 Int64.min_value))
  ; Exp.Const (Cint (IntLit.of_int Int.min_value))
  ; Exp.Const (Cint (IntLit.of_int Int.max_value))
  ; Exp.Const (Cint IntLit.minus_one)
  ; Exp.Const (Cstr "")
  ; Exp.Const (Cstr "s")
  ; Exp.Const (Cfun pname_cpp)
  ; Exp.Const (Cclass (Ident.string_to_name "Cls"))
  ; Exp.BinOp (PlusA (Some IChar), e, e)
  ; Exp.BinOp (PlusA (Some IInt), e, e)
  ; Exp.BinOp (PlusA None, e, Exp.zero)
  ; Exp.BinOp (LOr, e, e)
  ; Exp.UnOp (Neg, e, None)
  ; Exp.UnOp (LNot, e, Some ikind)
  ; Exp.Exn e
  ; Exp.Cast (ikind, e)
  ; Exp.Lindex (e, Exp.one)
  ; Exp.Lfield ({exp= e; is_implicit= true}, Fieldname.make ~is_weak:false cpp_name "f", ikind)
  ; Exp.Sizeof
      {typ= ikind; nbytes= Some 0; dynamic_length= Some e; subtype= Subtype.exact; nullable= true}
  ; Exp.Closure
      { name= pname_c
      ; captured_vars=
          [ ( e
            , { CapturedVar.pvar
              ; typ= ikind
              ; capture_mode= ByValue
              ; captured_from= Some {loc; is_formal= None}
              ; context_info= Some {is_checked_for_null= false; is_internal_pointer_of= Some ikind}
              } ) ] } ]


let instrs =
  let e = Exp.Var id in
  [ Sil.Load {id; e; typ= ikind; loc}
  ; Sil.Store {e1= e; typ= ikind; e2= Exp.zero; loc}
  ; Sil.Prune (e, loc, false, Ik_bexp)
  ; Sil.Prune (e, loc, true, Ik_switch)
  ; Sil.Call
      ( (id2, ikind)
      , Exp.Const (Cfun pname_c)
      , [(e, ikind); (Exp.zero, ikind)]
      , loc
      , call_flags ~virtual_:true () )
  ; Sil.Call ((id2, ikind), e, [], loc, call_flags ())
  ; Sil.Metadata Skip
  ; Sil.Metadata (Abstract loc)
  ; Sil.Metadata (ExitScope ([Var.of_id id; Var.of_pvar pvar], loc))
  ; Sil.Metadata (ExitScope ([], loc))
  ; Sil.Metadata (Nullify (pvar, loc))
  ; Sil.Metadata (LoopEntry {header_id= 0})
  ; Sil.Metadata (LoopBackEdge {header_id= -1})
  ; Sil.Metadata (CatchEntry {try_id= 0; loc})
  ; Sil.Metadata (VariableLifetimeBegins {pvar; typ= ikind; loc; is_cpp_structured_binding= true})
  ]


(** a full record literal: a new field of [ProcAttributes.t] stops this file from compiling *)
let mk_attributes ?(access = ProcAttributes.Default)
    ?(clang_method_kind = ClangMethodKind.CPP_INSTANCE) ?(all = false) ?(captured = [])
    ?(formals = []) ?(objc_accessor = None) ?(locals = []) ?(block_as_arg_attributes = None)
    ?(sentinel_attr = None) ?(reference_formals = []) ?(python_args = []) proc_name :
    ProcAttributes.t =
  { access
  ; captured
  ; changed= all
  ; exceptions= [""; "E"]
  ; formals
  ; const_formals= [0; -3]
  ; reference_formals
  ; is_abstract= all
  ; is_bridge_method= all
  ; is_cpp_const_member_fun= all
  ; is_cpp_copy_assignment= all
  ; is_cpp_copy_ctor= all
  ; is_cpp_move_ctor= all
  ; is_static_ctor= all
  ; is_cpp_deleted= all
  ; is_cpp_implicit= all
  ; is_defined= all
  ; is_java_synchronized_method= all
  ; is_csharp_synchronized_method= all
  ; is_async= all
  ; is_closure_wrapper= all
  ; swift_captures_self_weakly= all
  ; is_hack_wrapper= all
  ; block_as_arg_attributes
  ; is_no_return= all
  ; is_objc_arc_on= all
  ; is_specialized= all
  ; is_synthetic_method= all
  ; is_clang_variadic= all
  ; hack_variadic_position= Some 2
  ; python_args
  ; sentinel_attr
  ; clang_method_kind
  ; loc
  ; loc_instantiated= Some loc
  ; translation_unit= sf
  ; locals
  ; objc_accessor
  ; proc_name
  ; ret_type= ikind
  ; ret_annots=
      [ { Annot.class_name= "A"
        ; parameters=
            [ {name= None; value= Str ""}
            ; {name= Some ""; value= Array []}
            ; {name= Some "e"; value= Enum {class_typ= ikind; value= ""}}
            ; {name= Some "f"; value= Enum {class_typ= ikind; value= "V"}}
            ; {name= None; value= Array [Str "s"; Bool true]}
            ; {name= None; value= Annot Annot.volatile}
            ; {name= None; value= Class ikind}
            ; {name= None; value= Bool false} ] } ]
  ; has_added_return_param= all
  ; is_ret_type_pod= all
  ; is_ret_constexpr= all }


let attributes =
  mk_attributes pname_cpp
    ~formals:
      [(Mangled.from_string "x", ikind, []); (Mangled.from_string "", Typ.mk Tvoid, [Annot.final])]
    ~sentinel_attr:(Some (0, -1))
    ~locals:
      [ { name= Mangled.from_string "l"
        ; typ= ikind
        ; modify_in_block= true
        ; is_constexpr= false
        ; is_declared_unused= false
        ; is_structured_binding= false
        ; has_cleanup_attribute= true
        ; tmp_id= Some id } ]
    ~objc_accessor:
      (Some
         (Objc_getter
            { name= Fieldname.make cpp_name "p"
            ; typ= ikind
            ; annot= []
            ; objc_property_attributes= [Copy; Weak] } ) )
    ~block_as_arg_attributes:
      (Some {passed_to= pname_c; passed_as_noescape_block= false; in_outer_block= true})


let connect p ~start ~exit nodes =
  Procdesc.set_start_node p start ;
  Procdesc.set_exit_node p exit ;
  List.iter nodes ~f:(fun (n, normal, exn) -> Procdesc.node_set_succs p n ~normal ~exn)


let procdesc ~detached =
  let p = Procdesc.from_proc_attributes attributes in
  ( if not detached then
      let start = Procdesc.create_node p loc Start_node [] in
      let n1 = Procdesc.create_node p loc (Stmt_node (Call "")) instrs in
      let n2 =
        Procdesc.create_node p loc (Prune_node (true, Ik_switch, PruneNodeKind_TrueBranch)) []
      in
      let n3 = Procdesc.create_node p loc (Stmt_node (Destruction DestrBreakStmt)) [] in
      let exit = Procdesc.create_node p loc Exit_node [] in
      connect p ~start ~exit
        [(start, [n1], []); (n1, [n2; n3], [exit]); (n2, [exit; exit], []); (n3, [n1], [])] ) ;
  p


(** a CFG whose detached start node is also its exit node *)
let procdesc_shared_endpoint () =
  let p = Procdesc.from_proc_attributes attributes in
  Procdesc.set_exit_node p (Procdesc.get_start_node p) ;
  ignore (Procdesc.create_node p loc (Stmt_node (Call "f")) instrs) ;
  p


let round_trips () =
  List.iteri typs ~f:(fun i t ->
      rt (Printf.sprintf "typ %d" i)
        ~encode:(fun t -> W.Row.encode Typ.capture_encode_field t)
        ~decode:(W.Row.decode Typ.capture_decode_req)
        ~equal:same t ) ;
  List.iteri exps ~f:(fun i e ->
      rt (Printf.sprintf "exp %d" i)
        ~encode:(fun e -> W.Row.encode Exp.capture_encode_field e)
        ~decode:(W.Row.decode Exp.capture_decode_req)
        ~equal:same e ) ;
  List.iteri instrs ~f:(fun i e ->
      rt (Printf.sprintf "instr %d" i)
        ~encode:(fun e -> W.Row.encode Sil.capture_encode_field_instr e)
        ~decode:(W.Row.decode Sil.capture_decode_req_instr)
        ~equal:same e ) ;
  rt "callees" ~encode:CaptureRow.encode_callees ~decode:CaptureRow.decode_callees ~equal:same
    pnames ;
  rt "callees empty" ~encode:CaptureRow.encode_callees ~decode:CaptureRow.decode_callees ~equal:same
    [] ;
  rt "attributes" ~encode:CaptureRow.encode_attributes ~decode:CaptureRow.decode_attributes
    ~equal:same attributes ;
  rt "attributes default" ~encode:CaptureRow.encode_attributes ~decode:CaptureRow.decode_attributes
    ~equal:same
    (ProcAttributes.default sf pname_c) ;
  rt "cfg" ~encode:CaptureRow.encode_cfg ~decode:CaptureRow.decode_cfg ~equal:Procdesc.Capture.equal
    (procdesc ~detached:false) ;
  rt "cfg detached endpoints" ~encode:CaptureRow.encode_cfg ~decode:CaptureRow.decode_cfg
    ~equal:Procdesc.Capture.equal (procdesc ~detached:true) ;
  rt "cfg detached start that is also the exit" ~encode:CaptureRow.encode_cfg
    ~decode:CaptureRow.decode_cfg ~equal:Procdesc.Capture.equal (procdesc_shared_endpoint ()) ;
  (* float bits survive exactly, which Poly.compare cannot see *)
  List.iter [-0.; Float.nan; Float.min_positive_subnormal_value; Float.infinity] ~f:(fun f ->
      let e = Exp.Const (Cfloat f) in
      match W.Row.decode Exp.capture_decode_req (W.Row.encode Exp.capture_encode_field e) with
      | Exp.Const (Cfloat f') ->
          check
            (Printf.sprintf "float bits %h" f)
            (Int64.equal (Int64.bits_of_float f) (Int64.bits_of_float f'))
      | _ ->
          check "float" false ) ;
  (* the oracle the derived equality would miss: [@ignore] fields are stored *)
  let union_false = Typ.mk_struct (Typ.Name.Cpp.from_qual_name template ~is_union:false qual) in
  let union_true = Typ.mk_struct cpp_name in
  check "is_union stored"
    (not
       (String.equal
          (W.Row.encode Typ.capture_encode_field union_false)
          (W.Row.encode Typ.capture_encode_field union_true) ) )


(** {1 The oracle: one value per constructor, in rows of every kind} *)

let destruction_kinds : Procdesc.Node.destruction_kind list =
  [ DestrBreakStmt
  ; DestrContinueStmt
  ; DestrFields
  ; DestrGotoStmt
  ; DestrReturnStmt
  ; DestrScope
  ; DestrTemporariesCleanup
  ; DestrVirtualBase ]


let prune_node_kinds : Procdesc.Node.prune_node_kind list =
  [ PruneNodeKind_ExceptionHandler
  ; PruneNodeKind_FalseBranch
  ; PruneNodeKind_InBound
  ; PruneNodeKind_IsInstance
  ; PruneNodeKind_MethodBody
  ; PruneNodeKind_NotNull
  ; PruneNodeKind_TrueBranch ]


let ikinds : Typ.ikind list =
  [ IChar
  ; ISChar
  ; IUChar
  ; IBool
  ; IInt
  ; IUInt
  ; IShort
  ; IUShort
  ; ILong
  ; IULong
  ; ILongLong
  ; IULongLong
  ; I128
  ; IU128 ]


let fkinds : Typ.fkind list = [FFloat; FDouble; FLongDouble]

let ptr_kinds : Typ.ptr_kind list =
  [ Pk_pointer
  ; Pk_lvalue_reference
  ; Pk_rvalue_reference
  ; Pk_objc_weak
  ; Pk_objc_unsafe_unretained
  ; Pk_objc_autoreleasing
  ; Pk_objc_nullable_block
  ; Pk_objc_nonnull_block ]


let if_kinds : Sil.if_kind list =
  [Ik_bexp; Ik_compexch; Ik_dowhile; Ik_for; Ik_if; Ik_land_lor; Ik_while; Ik_switch]


let accesses : ProcAttributes.access list = [Default; Public; Private; Protected]

let clang_method_kinds : ClangMethodKind.t list =
  [CPP_INSTANCE; OBJC_INSTANCE; CPP_CLASS; OBJC_CLASS; BLOCK; C_FUNCTION]


let stmt_nodekinds : Procdesc.Node.stmt_nodekind list =
  Procdesc.Node.
    [ AssertionFailure
    ; AtomicCompareExchangeBranch
    ; AtomicExpr
    ; BetweenJoinAndExit
    ; BinaryConditionalStmtInit
    ; BinaryOperatorStmt "+"
    ; Call "f"
    ; CallObjCNew
    ; CaseStmt
    ; ClassCastException
    ; CompoundStmt
    ; ConditionalStmtBranch
    ; ConstructorInit
    ; CXXDynamicCast
    ; CXXNewExpr
    ; CXXStdInitializerListExpr
    ; CXXTemporaryMarkerSet
    ; CXXTry
    ; CXXTypeidExpr
    ; DeclStmt
    ; DefineBody
    ; Erlang
    ; ExceptionHandler
    ; ExceptionsSink
    ; ExprWithCleanups
    ; FinallyBranch
    ; GCCAsmStmt
    ; GenericSelectionExpr
    ; IfStmtBranch
    ; InitializeDynamicArrayLength
    ; InitListExp
    ; LoopBody
    ; LoopIterIncr
    ; LoopIterInit
    ; MessageCall "m"
    ; MethodBody
    ; MonitorEnter
    ; MonitorExit
    ; ObjCCPPThrow
    ; ObjCIndirectCopyRestoreExpr
    ; OutOfBound
    ; ReturnStmt
    ; Scope "s"
    ; Skip
    ; SwitchStmt
    ; ThisNotNull
    ; Throw
    ; ThrowNPE
    ; UnaryOperator ]
  @ List.map destruction_kinds ~f:(fun d -> Procdesc.Node.Destruction d)


let oracle_names =
  let py : PythonClassName.t list =
    List.map
      PythonClassName.[PyBool; PyDict; PyInt; PyNone; PyObject; PyString; PyTuple]
      ~f:(fun b -> PythonClassName.Builtin b)
    @ List.map
        PythonClassName.[AwaitAsyncDecorator; DictFun; IntFun; StrFun; TypeFun]
        ~f:(fun b -> PythonClassName.BuiltinClosure b)
    @ [ Globals "g"
      ; Closure "c"
      ; ClassCompanion {module_name= "m"; class_name= "c"}
      ; ClassInstance {module_name= "m"; class_name= "c"}
      ; ModuleAttribute {module_name= "m"; attr_name= "a"}
      ; Filename "f"
      ; Package "p"
      ; Wildcard ]
  in
  let erl : ErlangTypeName.t list =
    [ Any
    ; Atom
    ; Integer
    ; Cons
    ; Nil
    ; Tuple 3
    ; Map
    ; GenServerPid {module_name= Some ""}
    ; GenServerPid {module_name= Some "gen"}
    ; GenServerPid {module_name= None}
    ; ModuleInfo ]
  in
  names
  @ List.map py ~f:(fun p -> Typ.PythonClass p)
  @ List.map erl ~f:(fun e -> Typ.ErlangType e)
  @ [ Typ.CSharpClass (CSharpClassName.make ~namespace:(Some "N") ~classname:"C")
    ; Typ.HackClass (HackClassName.make ~namespace:"n" "C")
    ; Typ.ObjcProtocol qual
    ; Typ.ObjcBlock {class_name= Some cpp_name; name= "b"; mangled= ""}
    ; Typ.SwiftClass
        (SwiftClassName.of_string ~plain_name:"S" ~args:[SwiftClassName.of_string "a"] "s") ]


let oracle_typs =
  typs
  @ List.map oracle_names ~f:Typ.mk_struct
  @ List.map ikinds ~f:(fun k -> Typ.mk (Tint k))
  @ List.map fkinds ~f:(fun k -> Typ.mk (Tfloat k))
  @ List.map ptr_kinds ~f:(fun k -> Typ.mk_ptr ~ptr_kind:k ikind)
  @ [Typ.mk ~quals:(Typ.mk_type_quals ~is_restrict:true ~is_reference:true ()) Tvoid]


let oracle_pnames =
  let i = Typ.mk (Tint IInt) in
  pnames
  @ List.map PythonProcname.all_of_builtin ~f:Procname.make_python_builtin
  @ List.map SwiftProcname.all_of_builtin ~f:(fun b -> Procname.Swift (SwiftProcname.Builtin b))
  @ [ Procname.make_python ~module_name:(PythonClassName.Globals "m") ~function_name:"f"
    ; Procname.Swift (ClassMethod {class_name= cpp_name; method_name= Mangled.from_string "m"})
    ; Procname.Swift (Function {function_name= Mangled.mangled "f" "_f"})
    ; Procname.make_erlang ~module_name:"m" ~function_name:"f" ~arity:2
    ; Procname.make_hack
        ~class_name:(Some (HackClassName.make "C"))
        ~function_name:"f" ~arity:(Some 0)
    ; Procname.make_hack ~class_name:None ~function_name:"g" ~arity:None
    ; Procname.make_hack ~class_name:None ~function_name:"h" ~arity:(Some 3)
    ; Procname.make_csharp
        ~class_name:(Typ.Name.CSharp.from_string "N.C")
        ~return_type:(Some i) ~method_name:"m" ~parameters:[i] ~kind:Procname.CSharp.Static
    ; Procname.make_csharp
        ~class_name:(Typ.Name.CSharp.from_string "N.C")
        ~return_type:None ~method_name:"m" ~parameters:[] ~kind:Procname.CSharp.Non_Static
    ; Procname.make_java ~class_name:(Typ.Name.Java.from_string "a.B") ~return_type:None
        ~method_name:"<init>" ~parameters:[i] ~kind:Procname.Java.Non_Static
    ; Procname.make_objc_copy (Typ.Name.Objc.from_string "NSFoo")
    ; Procname.make_java ~class_name:(Typ.Name.Java.from_string "a.B") ~return_type:(Some i)
        ~method_name:"s" ~parameters:[] ~kind:Procname.Java.Static
    ; Procname.ObjC_Cpp
        { class_name= cpp_name
        ; kind= CPPConstructor (Some "_ZC")
        ; method_name= "A"
        ; parameters= []
        ; template_args= NoTemplate }
    ; Procname.ObjC_Cpp
        { class_name= cpp_name
        ; kind= CPPDestructor (Some "_ZN1AD1Ev")
        ; method_name= "~A"
        ; parameters= []
        ; template_args= NoTemplate }
    ; Procname.ObjC_Cpp
        { class_name= cpp_name
        ; kind= ObjCClassMethod
        ; method_name= "c"
        ; parameters= []
        ; template_args= NoTemplate }
    ; Procname.ObjC_Cpp
        { class_name= cpp_name
        ; kind= ObjCInstanceMethod
        ; method_name= "i"
        ; parameters= []
        ; template_args= NoTemplate }
    ; Procname.Block {class_name= None; name= "blk"; mangled= "_blk"}
    ; Procname.Rust {c_name= qual; c_mangled= None; c_template_args= NoTemplate}
    ; Procname.Rust {c_name= qual; c_mangled= Some "_R1f"; c_template_args= NoTemplate} ]


let oracle_files =
  SourceFile.ForCaptureTests.
    [ hashed_buck_out "b"
    ; absolute "/a"
    ; relative_project_root "r"
    ; relative_project_root_and_workspace ~workspace_rel_root:"w" "r" ]


let oracle_exps =
  exps
  @ List.map [Unop.Neg; BNot; LNot] ~f:(fun op -> Exp.UnOp (op, Exp.zero, None))
  @ [ Exp.BinOp (LAnd, Exp.zero, Exp.one)
    ; Exp.BinOp (MinusA (Some ILongLong), Exp.zero, Exp.one)
    ; Exp.BinOp (Mult None, Exp.zero, Exp.one)
    ; Exp.Var (Ident.create Ident.kfootprint 1)
    ; Exp.Var (Ident.create Ident.kprimed 2)
    ; Exp.Var (Ident.create_with_stamp Ident.knormal Ident.ForCaptureTests.spec_name 3)
    ; Exp.Const (Cint (IntLit.of_string "18446744073709551615"))
    ; Exp.Const (Cint (IntLit.ForCaptureTests.unsigned 7))
    ; Exp.Lvar (Pvar.mk_callee (Mangled.from_string "c") pname_c)
    ; Exp.Lvar (Pvar.ForCaptureTests.abduced_retvar (Mangled.from_string "r") pname_c loc)
    ; Exp.Lvar (Pvar.ForCaptureTests.abduced_ref_param (Mangled.from_string "a") pname_c 2 loc)
    ; Exp.Lvar (Pvar.ForCaptureTests.seed (Mangled.from_string "s"))
    ; Exp.Sizeof
        { typ= ikind
        ; nbytes= None
        ; dynamic_length= None
        ; subtype= Subtype.subtypes_cast
        ; nullable= false }
    ; Exp.Sizeof
        { typ= ikind
        ; nbytes= Some 8
        ; dynamic_length= None
        ; subtype= Subtype.subtypes_instof
        ; nullable= false }
    ; Exp.Sizeof
        { typ= ikind
        ; nbytes= Some 1
        ; dynamic_length= None
        ; subtype= Subtype.ForCaptureTests.subtypes [cpp_name; Typ.Name.Java.from_string "a.B"]
        ; nullable= false }
    ; Exp.Const (Cint IntLit.null)
    ; Exp.Lvar (Pvar.mk_tmp "tmp" pname_c)
    ; Exp.Lvar
        (Pvar.mk_global ~is_ice:true ~is_pod:true ~is_static_local:true ~is_static_global:true
           ~is_constant_array:true ~is_const:true (Mangled.from_string "gg") )
    ; Exp.Const (Cfloat 1.5) ]
  @ List.map
      Binop.
        [ PlusPI
        ; MinusPI
        ; MinusPP
        ; DivI
        ; DivF
        ; Mod
        ; Shiftlt
        ; Shiftrt
        ; Lt
        ; Gt
        ; Le
        ; Ge
        ; Eq
        ; Ne
        ; BAnd
        ; BXor
        ; BOr
        ; LAnd
        ; LOr ]
      ~f:(fun op -> Exp.BinOp (op, Exp.zero, Exp.one))
  @ [Exp.BinOp (Mult (Some IBool), Exp.zero, Exp.one)]
  @ List.map oracle_pnames ~f:(fun p -> Exp.Const (Cfun p))
  @ List.map oracle_typs ~f:(fun t -> Exp.Cast (t, Exp.zero))
  @ List.map oracle_files ~f:(fun f ->
      Exp.Lvar (Pvar.mk_global ~translation_unit:f (Mangled.from_string "tu")) )
  @ [ Exp.Lfield
        ( {exp= Exp.zero; is_implicit= false}
        , Fieldname.make
            ~captured_data:{capture_mode= ByValue; is_function_pointer= true}
            ~is_weak:true cpp_name "g"
        , ikind ) ]


let oracle_instrs =
  instrs
  @ List.map if_kinds ~f:(fun k -> Sil.Prune (Exp.one, loc, true, k))
  @ [ Sil.Metadata (LoopExit {header_id= 7})
    ; Sil.Metadata (LoopEntry {header_id= 3})
    ; Sil.Metadata (CatchEntry {try_id= 4; loc})
    ; Sil.Metadata (TryEntry {try_id= 1; loc})
    ; Sil.Metadata (TryExit {try_id= 2; loc})
    ; Sil.Call
        ( (id, ikind)
        , Exp.zero
        , List.map oracle_exps ~f:(fun e -> (e, ikind))
        , loc
        , { CallFlags.cf_assign_last_arg= true
          ; cf_injected_destructor= true
          ; cf_interface= true
          ; cf_is_objc_block= true
          ; cf_is_objc_getter_setter= true
          ; cf_virtual= true
          ; cf_return_null_checked= true
          ; cf_caller_ret_annots= [Annot.final] } ) ]


let oracle_attributes =
  mk_attributes pname_cpp ~all:true ~python_args:["a"; ""] ~reference_formals:[1; 2]
    ~sentinel_attr:(Some (3, 0))
    ~block_as_arg_attributes:
      (Some {passed_to= pname_cpp; passed_as_noescape_block= true; in_outer_block= false})
    ~access:Protected ~clang_method_kind:BLOCK
    ~formals:(List.map oracle_typs ~f:(fun t -> (Mangled.from_string "p", t, [])))
    ~captured:
      [ { CapturedVar.pvar
        ; typ= ikind
        ; capture_mode= ByReference
        ; captured_from= Some {loc; is_formal= Some pname_c}
        ; context_info= Some {is_checked_for_null= true; is_internal_pointer_of= None} } ]
    ~objc_accessor:
      (Some
         (Objc_setter
            { name= Fieldname.make cpp_name "q"
            ; typ= ikind
            ; annot= [Annot.final]
            ; objc_property_attributes= [Strong] } ) )
    ~locals:
      [ { name= Mangled.from_string "m"
        ; typ= ikind
        ; modify_in_block= false
        ; is_constexpr= true
        ; is_declared_unused= true
        ; is_structured_binding= true
        ; has_cleanup_attribute= false
        ; tmp_id= None } ]
  :: List.map accesses ~f:(fun access -> mk_attributes pname_c ~access)
  @ List.map clang_method_kinds ~f:(fun clang_method_kind ->
      mk_attributes pname_c ~clang_method_kind )
  @ [attributes]


let oracle_procdesc ~big =
  let p = Procdesc.from_proc_attributes (List.hd_exn oracle_attributes) in
  let start = Procdesc.create_node p loc Start_node [] in
  let nodes =
    List.map stmt_nodekinds ~f:(fun k -> Procdesc.create_node p loc (Stmt_node k) [])
    @ List.map prune_node_kinds ~f:(fun k ->
        Procdesc.create_node p loc (Prune_node (false, Ik_while, k)) [] )
    @ [ Procdesc.create_node p loc Join_node oracle_instrs
      ; Procdesc.create_node p loc (Skip_node "skip") [] ]
    @
    if big then
      [Procdesc.create_node p loc (Skip_node "") (List.init 3000 ~f:(fun _ -> List.hd_exn instrs))]
    else []
  in
  let exit = Procdesc.create_node p loc Exit_node [] in
  Procdesc.Node.set_code_block_exit (List.hd_exn nodes) ~code_block_exit:(List.last_exn nodes) ;
  Procdesc.ForCaptureTests.set_dist_exit (List.hd_exn nodes) 3 ;
  connect p ~start ~exit ((start, nodes, []) :: List.map nodes ~f:(fun n -> (n, [exit], [exit]))) ;
  p


type kind = Attributes | Cfg | Callees

let kind_code = function Attributes -> 0 | Cfg -> 1 | Callees -> 2

let row_name = function Attributes -> "AttributesRow" | Cfg -> "CfgRow" | Callees -> "CalleesRow"

(** the oracle rows: (kind, value as a closure for the comparison, bytes) *)
type row = {kind: kind; bytes: string; same_as: string -> bool}

let attributes_row a =
  { kind= Attributes
  ; bytes= CaptureRow.encode_attributes a
  ; same_as= (fun s -> same a (CaptureRow.decode_attributes s)) }


let cfg_row p =
  { kind= Cfg
  ; bytes= CaptureRow.encode_cfg p
  ; same_as= (fun s -> Procdesc.Capture.equal p (CaptureRow.decode_cfg s)) }


let callees_row l =
  { kind= Callees
  ; bytes= CaptureRow.encode_callees l
  ; same_as= (fun s -> same l (CaptureRow.decode_callees s)) }


let oracle_rows ~big =
  List.map oracle_attributes ~f:attributes_row
  @ List.map
      [ oracle_procdesc ~big
      ; procdesc ~detached:false
      ; procdesc ~detached:true
      ; procdesc_shared_endpoint () ]
      ~f:cfg_row
  @ [callees_row oracle_pnames; callees_row []]


let oracle rows =
  List.iteri oracle_attributes ~f:(fun i a ->
      rt
        (Printf.sprintf "oracle attributes %d" i)
        ~encode:CaptureRow.encode_attributes ~decode:CaptureRow.decode_attributes ~equal:same a ) ;
  List.iter rows ~f:(fun r ->
      match r.same_as r.bytes with
      | ok ->
          check (Printf.sprintf "oracle %s round trip" (row_name r.kind)) ok
      | exception W.Malformed m ->
          check (Printf.sprintf "oracle %s decodes (%s)" (row_name r.kind) m) false ) ;
  rt "oracle callees" ~encode:CaptureRow.encode_callees ~decode:CaptureRow.decode_callees
    ~equal:same oracle_pnames


(** {1 Coverage: a schema-driven walk of the oracle rows marks every manifest line they hit} *)

(** manifest lines the oracle may leave unhit; this list must stay empty *)
let coverage_exemptions : string list = []

exception Walk_error of string

(** walk the row [bytes] against the schema, adding to [hits] the line keys whose field holds a
    non-default value (an enum value line, the value itself, its 0 included), and calling
    [on_double] with the offset of each double *)
let walk ?(on_double = fun _ -> ()) (schema : S.schema) hits name bytes =
  let failwith m = raise (Walk_error m) in
  let messages =
    Hashtbl.of_alist_exn (module String) (List.map schema.messages ~f:(fun m -> (m.S.mname, m)))
  in
  let is_enum t = List.exists schema.enums ~f:(fun e -> String.equal e.S.ename t) in
  let hit k = Hash_set.add hits k in
  let pos = ref 0 in
  let varint limit =
    let rec go acc shift =
      if !pos >= limit then failwith "walk: truncated varint" ;
      let b = Char.to_int bytes.[!pos] in
      incr pos ;
      let acc = acc lor ((b land 0x7f) lsl shift) in
      if b < 0x80 then acc else go acc (shift + 7)
    in
    go 0 0
  in
  (* a varint is not 0 when one of its bytes is not (its value may not fit in an int) *)
  let nonzero_varint limit =
    let start = !pos in
    ignore (varint limit) ;
    let nz = ref false in
    for k = start to !pos - 1 do
      if Char.to_int bytes.[k] land 0x7f <> 0 then nz := true
    done ;
    !nz
  in
  let rec message mname limit =
    hit (mname ^ " message") ;
    let m =
      match Hashtbl.find messages mname with
      | Some m ->
          m
      | None ->
          failwith ("walk: no message " ^ mname)
    in
    let present = ref [] in
    while !pos < limit do
      let k = varint limit in
      let n = k lsr 3 in
      let f =
        match List.find m.fields ~f:(fun f -> Int.equal f.S.number n) with
        | Some f ->
            f
        | None ->
            failwith (Printf.sprintf "walk: %s has no field %d" mname n)
      in
      present := n :: !present ;
      let field = Printf.sprintf "%s.%d" mname n in
      match k land 7 with
      | 0 ->
          if is_enum f.ptype then (
            let v = varint limit in
            if v <> 0 then hit field ;
            hit (Printf.sprintf "%s.%d" f.ptype v) )
          else if nonzero_varint limit then hit field
      | 1 ->
          if String.equal f.ptype "double" then on_double !pos ;
          if
            List.exists (List.init 8 ~f:(fun k -> !pos + k)) ~f:(fun j -> Char.to_int bytes.[j] <> 0)
          then hit field ;
          pos := !pos + 8
      | 2 ->
          let len = varint limit in
          let stop = !pos + len in
          (* a message without fields has presence only *)
          let empty_message =
            match Hashtbl.find messages f.ptype with
            | Some m ->
                List.is_empty m.S.fields
            | None ->
                false
          in
          if len > 0 || empty_message then hit field ;
          if Hashtbl.mem messages f.ptype then message f.ptype stop
          else if is_enum f.ptype then
            while !pos < stop do
              hit (Printf.sprintf "%s.%d" f.ptype (varint stop))
            done ;
          pos := stop
      | wt ->
          failwith (Printf.sprintf "walk: wire type %d" wt)
    done ;
    (* an implicit enum field left out holds the enum's 0 *)
    List.iter m.fields ~f:(fun f ->
        if
          Poly.equal f.S.label S.Implicit && is_enum f.ptype
          && not (List.mem !present f.number ~equal:Int.equal)
        then hit (f.ptype ^ ".0") )
  in
  message name (String.length bytes)


let coverage rows =
  let schema = S.build CaptureRow.roots in
  let hits = Hash_set.create (module String) in
  List.iter rows ~f:(fun r ->
      try walk schema hits (row_name r.kind) r.bytes
      with Walk_error m ->
        check (Printf.sprintf "coverage walk of %s: %s" (row_name r.kind) m) false ) ;
  let lines = S.manifest_lines schema in
  let missing =
    List.filter lines ~f:(fun l ->
        (not (Hash_set.mem hits (S.line_key l)))
        && not (List.mem coverage_exemptions l ~equal:String.equal) )
  in
  List.iter missing ~f:(fun l -> Printf.printf "not covered by the oracle: %s\n" l) ;
  check
    (Printf.sprintf "the oracle covers every manifest line (%d of %d)"
       (List.length lines - List.length missing)
       (List.length lines) )
    (List.is_empty missing) ;
  check "the coverage exemption list is empty" (List.is_empty coverage_exemptions)


(** {1 One rejection test per canonical rule and per decoder guard} *)

type small =
  { a: int [@pb 1]
  ; b: string [@pb 2]
  ; c: int list [@pb 3]
  ; d: bool [@pb 4]
  ; e: Location.t option [@pb 5] }
[@@deriving capture]

type sum = One [@pb 1] | Two of int [@pb 2] [@@deriving capture]

type color = Red [@pb 0] | Green [@pb 1] [@@deriving capture]

type holder = {color: color [@pb 1]; typ: Typ.t [@pb 2]; s: sum [@pb 3]; l: Location.t [@pb 4]}
[@@deriving capture]

type pair = {t1: Typ.t [@pb 1]; t2: Typ.t [@pb 2]} [@@deriving capture]

type typs = {ts: Typ.t list [@pb 1]} [@@deriving capture]

(** the row payload is at depth 1, so [deep n] nests [n] deep *)
type deep = {next: deep option [@pb 1]} [@@deriving capture]

let rec deep n acc = if n <= 1 then acc else deep (n - 1) {next= Some acc}

(** an array field is a repeated field *)
type arrays = {xs: int array [@pb 1]; ts: Typ.t array [@pb 2]; ss: string array [@pb 3]}
[@@deriving capture]

let arrays () =
  let v =
    { xs= [|0; -1; Int.max_value|]
    ; ts= [|Typ.mk (Tint IChar); Typ.mk_ptr (Typ.mk Tvoid)|]
    ; ss= [|""; "a"|] }
  in
  rt "array fields"
    ~encode:(W.Row.encode capture_encode_field_arrays)
    ~decode:(W.Row.decode capture_decode_req_arrays)
    ~equal:same v ;
  rt "empty array fields"
    ~encode:(W.Row.encode capture_encode_field_arrays)
    ~decode:(W.Row.decode capture_decode_req_arrays)
    ~equal:same {xs= [||]; ts= [||]; ss= [||]} ;
  let lines = S.manifest_lines (S.build [("TestRow", D.Req, capture_descriptor_arrays)]) in
  check "an array field is repeated in the manifest"
    (List.for_all
       [ "CaptureTestsArrays.xs 1 repeated sint64(int) absent=[]"
       ; "CaptureTestsArrays.ts 2 repeated uint32 table=types absent=[]"
       ; "CaptureTestsArrays.ss 3 repeated bytes absent=[]" ]
       ~f:(List.mem lines ~equal:String.equal) )


(** [type nonrec t = t] forwards to the outer [t], not to itself *)
module NonRec = struct
  include struct
    type t = Location.t [@@deriving capture]
  end

  type nonrec t = t [@@deriving capture]
end

let varint n =
  let b = Buffer.create 4 in
  let rec go n =
    if n >= 0 && n < 0x80 then Buffer.add_char b (Char.of_int_exn n)
    else (
      Buffer.add_char b (Char.of_int_exn (n land 0x7f lor 0x80)) ;
      go (n lsr 7) )
  in
  go n ;
  Buffer.contents b


let key n wt = varint ((n lsl 3) lor wt)

let len_field n payload = key n 2 ^ varint (String.length payload) ^ payload

(** a row whose payload (field 2) is [payload], and optional tables *)
let row ?(tables = "") payload =
  (if String.is_empty tables then "" else len_field 1 tables) ^ len_field 2 payload


(** the top-level fields of a message's bytes, as (number, the field's bytes, key included) *)
let top_fields s =
  let pos = ref 0 in
  let varint () =
    let rec go acc shift =
      let b = Char.to_int s.[!pos] in
      incr pos ;
      let acc = acc lor ((b land 0x7f) lsl shift) in
      if b < 0x80 then acc else go acc (shift + 7)
    in
    go 0 0
  in
  let rec go acc =
    if !pos >= String.length s then List.rev acc
    else
      let start = !pos in
      let k = varint () in
      ( match k land 7 with
      | 0 ->
          ignore (varint ())
      | 1 ->
          pos := !pos + 8
      | _ ->
          let l = varint () in
          pos := !pos + l ) ;
      go ((k lsr 3, String.sub s ~pos:start ~len:(!pos - start)) :: acc)
  in
  go []


(** the payload of a LEN field's bytes *)
let field_value raw =
  match top_fields raw with
  | [_] ->
      let pos = ref 0 in
      let skip_varint () =
        while Char.to_int raw.[!pos] >= 0x80 do
          incr pos
        done ;
        incr pos
      in
      skip_varint () ;
      skip_varint () ;
      String.drop_prefix raw !pos
  | _ ->
      raw


let rejects name ~decode bytes ~rule =
  match decode bytes with
  | _ ->
      check (name ^ ": rejected") false
  | exception W.Malformed m ->
      check
        (Printf.sprintf "%s: rejected naming the rule (%s; got %s)" name rule m)
        (String.is_substring m ~substring:rule)
  | exception e ->
      check (Printf.sprintf "%s: rejected as malformed, not %s" name (Exn.to_string e)) false


let accepts name ~decode bytes =
  match decode bytes with
  | _ ->
      check (name ^ ": accepted") true
  | exception W.Malformed m ->
      check (Printf.sprintf "%s: accepted (%s)" name m) false


let rejections () =
  let small = W.Row.decode capture_decode_req_small in
  let holder = W.Row.decode capture_decode_req_holder in
  let sum = W.Row.decode capture_decode_req_sum in
  let a1 = key 1 0 ^ varint 2 and b1 = len_field 2 "x" in
  accepts "canonical small" ~decode:small (row (a1 ^ b1)) ;
  rejects "fields out of order" ~decode:small (row (b1 ^ a1)) ~rule:"out of order" ;
  rejects "duplicate field" ~decode:small (row (a1 ^ a1)) ~rule:"out of order, duplicated" ;
  rejects "unknown field" ~decode:small (row (a1 ^ key 9 0 ^ varint 1)) ~rule:"unknown" ;
  rejects "implicit default written" ~decode:small
    (row (key 1 0 ^ varint 0))
    ~rule:"default written" ;
  rejects "empty string written" ~decode:small (row (len_field 2 "")) ~rule:"default written" ;
  rejects "false written" ~decode:small (row (key 4 0 ^ varint 0)) ~rule:"default written" ;
  rejects "unpacked repeated scalar" ~decode:small (row (key 3 0 ^ varint 4)) ~rule:"wire type" ;
  rejects "empty packed run" ~decode:small (row (len_field 3 "")) ~rule:"empty packed run" ;
  rejects "two packed runs" ~decode:small
    (row (len_field 3 (varint 2) ^ len_field 3 (varint 4)))
    ~rule:"two packed runs" ;
  rejects "non-minimal varint" ~decode:small (row (key 1 0 ^ "\x82\x00")) ~rule:"non-minimal varint" ;
  rejects "wrong wire type" ~decode:small (row (key 1 2 ^ varint 0)) ~rule:"wire type" ;
  rejects "length past the end" ~decode:small (row (key 2 2 ^ varint 9 ^ "x")) ~rule:"past the end" ;
  rejects "bool out of range" ~decode:small (row (key 4 0 ^ varint 2)) ~rule:"bool" ;
  rejects "no oneof case" ~decode:sum (row "") ~rule:"no oneof case" ;
  rejects "two oneof cases" ~decode:sum
    (row (key 1 0 ^ varint 1 ^ key 2 0 ^ varint 4))
    ~rule:"out of order" ;
  rejects "nullary case written false" ~decode:sum
    (row (key 1 0 ^ varint 0))
    ~rule:"nullary case written false" ;
  accepts "oneof member default written" ~decode:sum (row (key 2 0 ^ varint 0)) ;
  rejects "unknown oneof case" ~decode:sum (row (key 7 0 ^ varint 1)) ~rule:"no case 7" ;
  let loc_bytes =
    W.Row.encode capture_encode_field_holder {color= Green; typ= Typ.mk Tvoid; s= One; l= loc}
  in
  accepts "canonical holder" ~decode:holder loc_bytes ;
  rejects "enum value out of range" ~decode:holder
    (row (key 1 0 ^ varint 7))
    ~rule:"no enum value 7" ;
  rejects "required message missing" ~decode:holder
    (row (key 1 0 ^ varint 1))
    ~rule:"required field 2 is missing" ;
  rejects "interned reference 0" ~decode:holder
    (row (key 1 0 ^ varint 1 ^ key 2 0 ^ varint 0))
    ~rule:"interned reference 0" ;
  rejects "interned reference out of the table" ~decode:holder
    (row
       (key 1 0 ^ varint 1 ^ key 2 0 ^ varint 5 ^ len_field 3 (key 1 0 ^ varint 1) ^ len_field 4 "") )
    ~rule:"out of table" ;
  rejects "trailing bytes after the row" ~decode:small (row a1 ^ "\x00") ~rule:"invalid key 0" ;
  ( match Lazy.force NonRec.capture_descriptor with
  | {D.kind= D.Alias outer; _} ->
      check "type nonrec t = t forwards to the outer t"
        (not (phys_equal (Lazy.force outer) (Lazy.force NonRec.capture_descriptor)))
  | _ ->
      check "type nonrec t = t forwards to the outer t" false
  | exception e ->
      check ("type nonrec t = t forwards to the outer t: " ^ Exn.to_string e) false ) ;
  rejects "tables out of order" ~decode:small
    (row ~tables:(len_field 2 "x" ^ len_field 1 "y") a1)
    ~rule:"tables out of order" ;
  (* the guards of the decoder *)
  let huge = varint ((1 lsl 62) - 1) in
  rejects "length that overflows pos + len" ~decode:small
    (row (key 2 2 ^ huge ^ "x"))
    ~rule:"past the end" ;
  rejects "length of a sub-message past the end" ~decode:small
    (row (key 5 2 ^ varint 1_000_000 ^ "x"))
    ~rule:"past the end" ;
  rejects "length of a packed run past the end" ~decode:small
    (row (key 3 2 ^ huge ^ "x"))
    ~rule:"past the end" ;
  rejects "length of a table entry past the end" ~decode:small
    (row ~tables:(key 1 2 ^ huge ^ "x") a1)
    ~rule:"past the end" ;
  rejects "length of the tables past the end" ~decode:small
    (key 1 2 ^ huge ^ "x")
    ~rule:"past the end" ;
  rejects "length that does not fit in 62 bits" ~decode:small
    (row (key 2 2 ^ varint (1 lsl 62) ^ "x"))
    ~rule:"does not fit in 62 bits" ;
  rejects "enum value that does not fit in 62 bits" ~decode:holder
    (row (key 1 0 ^ varint (1 lsl 62)))
    ~rule:"does not fit in 62 bits" ;
  rejects "key that does not fit in 62 bits (a negative key)" ~decode:small
    (row ("\xff\xff\xff\xff\xff\xff\xff\xff\x7f" ^ a1))
    ~rule:"does not fit in 62 bits" ;
  rejects "key with field number 0" ~decode:small (row (key 0 0 ^ varint 1)) ~rule:"invalid key" ;
  rejects "key with a reserved field number" ~decode:small
    (row (key 19_000 0 ^ varint 1))
    ~rule:"invalid key" ;
  rejects "key with a field number above 2^29-1" ~decode:small
    (row (key (1 lsl 29) 0 ^ varint 1))
    ~rule:"invalid key" ;
  rejects "key with wire type 5" ~decode:small (row (key 1 5 ^ "abcd")) ~rule:"invalid key" ;
  List.iter
    [Int.min_value; Int.max_value; -1; 1 lsl 61; -(1 lsl 61) - 1]
    ~f:(fun i ->
      match
        small (W.Row.encode capture_encode_field_small {a= i; b= ""; c= [i]; d= false; e= None})
      with
      | {a; c= [c]} ->
          check (Printf.sprintf "int %d survives" i) (Int.equal a i && Int.equal c i)
      | _ ->
          check (Printf.sprintf "int %d survives" i) false ) ;
  rejects "int outside 63 bits" ~decode:small
    (row (key 1 0 ^ "\x80\x80\x80\x80\x80\x80\x80\x80\x80\x01"))
    ~rule:"does not fit in 63 bits" ;
  (* nesting: Exp.UnOp chains of two messages per level *)
  let rec unops n e = if n = 0 then e else unops (n - 1) (Exp.UnOp (Neg, e, None)) in
  let exp = W.Row.decode Exp.capture_decode_req in
  let enc e = W.Row.encode Exp.capture_encode_field e in
  accepts "nesting within the cap" ~decode:exp (enc (unops 100 Exp.zero)) ;
  rejects "nesting deeper than the cap" ~decode:exp
    (enc (unops 200 Exp.zero))
    ~rule:"nesting deeper" ;
  (* the cap holds on every row, not only on the first one to go that deep *)
  let deep_row n = W.Row.encode capture_encode_field_deep (deep n {next= None}) in
  let deep_dec = W.Row.decode capture_decode_req_deep in
  rejects "nesting of 257: refused" ~decode:deep_dec (deep_row 257) ~rule:"nesting deeper" ;
  rejects "nesting of 257 again: refused" ~decode:deep_dec (deep_row 257) ~rule:"nesting deeper" ;
  accepts "nesting of 256: accepted" ~decode:deep_dec (deep_row 256) ;
  (* the keys and lengths of the table entries are read within the tables *)
  rejects "a varint truncated at the end of the tables" ~decode:small
    (row ~tables:(key 1 2 ^ "\x80") a1)
    ~rule:"truncated varint" ;
  (* long lists decode without growing the stack *)
  let many = List.init 1_000_000 ~f:(fun i -> i) in
  ( match
      small (W.Row.encode capture_encode_field_small {a= 0; b= ""; c= many; d= false; e= None})
    with
  | {c} ->
      check "a packed list of 10^6 ints" (List.equal Int.equal c many)
  | exception e ->
      check ("a packed list of 10^6 ints: " ^ Exn.to_string e) false ) ;
  let p = Procdesc.from_proc_attributes attributes in
  ignore
    (Procdesc.create_node p loc (Skip_node "") (List.init 300_000 ~f:(fun _ -> Sil.Metadata Skip))) ;
  rt "a node of 3 x 10^5 instructions" ~encode:CaptureRow.encode_cfg ~decode:CaptureRow.decode_cfg
    ~equal:Procdesc.Capture.equal p


(** {1 Canonical intern tables} *)

(** the entries of the one-table row [s] (table field 1, types) *)
let entries_of s =
  let pos = ref 0 in
  let varint limit =
    let rec go acc shift =
      let b = Char.to_int s.[!pos] in
      incr pos ;
      let acc = acc lor ((b land 0x7f) lsl shift) in
      if b < 0x80 || !pos >= limit then acc else go acc (shift + 7)
    in
    go 0 0
  in
  let n = String.length s in
  assert (Int.equal (varint n) ((1 lsl 3) lor 2)) ;
  let len = varint n in
  let stop = !pos + len in
  let rec go acc =
    if !pos >= stop then List.rev acc
    else
      let _key = varint stop in
      let l = varint stop in
      let e = String.sub s ~pos:!pos ~len:l in
      pos := !pos + l ;
      go (e :: acc)
  in
  go []


let types_table entries = String.concat (List.map entries ~f:(len_field 1))

(** a chain of interned types, each pointing to the previous one: the decoder meets every entry
    cached at a shallow depth, but the value nests through all of them *)
let interned_chains () =
  let typs = W.Row.decode capture_decode_req_typs in
  let a = Typ.mk (Tint IChar) in
  let honest =
    W.Row.encode capture_encode_field_typs {ts= [a; Typ.mk_ptr a; Typ.mk_ptr (Typ.mk_ptr a)]}
  in
  match entries_of honest with
  | [ea; p1; _] -> (
      (* a pointer entry: desc (field 1) = tptr (case 5) of elt (field 1), then the qualifiers *)
      let desc r = len_field 1 (len_field 5 (key 1 0 ^ varint r)) in
      match String.chop_prefix p1 ~prefix:(desc 1) with
      | None ->
          check "a pointer entry is its desc, then its qualifiers" false
      | Some quals ->
          (* entry [k] points to entry [k - 1]; the payload lists them all *)
          let chain n =
            row
              ~tables:(types_table (ea :: List.init (n - 1) ~f:(fun k -> desc (k + 1) ^ quals)))
              (len_field 1 (String.concat (List.init n ~f:(fun k -> varint (k + 1)))))
          in
          check "a hand-built chain is the encoder's row" (String.equal (chain 3) honest) ;
          rejects "an entry that points to itself" ~decode:typs
            (row ~tables:(types_table [desc 1 ^ quals]) (len_field 1 (varint 1)))
            ~rule:"cycle through entry 0" ;
          accepts "an interned chain of 50" ~decode:typs (chain 50) ;
          rejects "an interned chain of 257" ~decode:typs (chain 257) ~rule:"nesting deeper" ;
          rejects "an interned chain of 10^5" ~decode:typs (chain 100_000) ~rule:"nesting deeper" )
  | _ ->
      check "the chain row has three entries" false


let canonical_tables () =
  let pair = W.Row.decode capture_decode_req_pair in
  let a = Typ.mk (Tint IChar) and b = Typ.mk (Tint IInt) and c = Typ.mk (Tint ILong) in
  let entry t = List.hd_exn (entries_of (W.Row.encode Typ.capture_encode_field t)) in
  let ea = entry a and eb = entry b and ec = entry c in
  let refs r1 r2 = key 1 0 ^ varint r1 ^ key 2 0 ^ varint r2 in
  let honest = W.Row.encode capture_encode_field_pair {t1= a; t2= b} in
  (* the encoder writes t2 first, so b is entry 0 *)
  check "the encoder's table order"
    (String.equal honest (row ~tables:(types_table [eb; ea]) (refs 2 1))) ;
  accepts "canonical table order" ~decode:pair honest ;
  (* the entry of t2 first references a, the entry t1 has just referenced: the decoder must keep
     that reference in t2's entry, not merge it with t1's *)
  rt "an entry starting with the reference just made"
    ~encode:(W.Row.encode capture_encode_field_pair)
    ~decode:pair ~equal:same
    {t1= a; t2= Typ.mk_ptr a} ;
  rejects "entries in another order" ~decode:pair
    (row ~tables:(types_table [ea; eb]) (refs 1 2))
    ~rule:"canonical order" ;
  rejects "an entry never referenced" ~decode:pair
    (row ~tables:(types_table [eb; ea; ec]) (refs 2 1))
    ~rule:"never referenced" ;
  accepts "one entry for two equal references" ~decode:pair
    (W.Row.encode capture_encode_field_pair {t1= b; t2= b}) ;
  check "two equal references share one entry"
    (String.equal
       (W.Row.encode capture_encode_field_pair {t1= b; t2= b})
       (row ~tables:(types_table [eb]) (refs 1 1)) ) ;
  rejects "a repeated entry" ~decode:pair
    (row ~tables:(types_table [eb; eb]) (refs 2 1))
    ~rule:"repeats entry" ;
  (* nested: an entry's references come before it. A pointer entry that refers to index 1 comes
     from a row where the pointed type is the second entry. *)
  let typ = W.Row.decode Typ.capture_decode_req in
  let typ_row tables r = len_field 1 (types_table tables) ^ key 2 0 ^ varint r in
  let honest = W.Row.encode Typ.capture_encode_field (Typ.mk_ptr a) in
  check "a pointer row: the pointed type, then the pointer"
    (Int.equal (List.length (entries_of honest)) 2) ;
  accepts "canonical nested order" ~decode:typ honest ;
  ( match entries_of (W.Row.encode capture_encode_field_pair {t1= Typ.mk_ptr a; t2= c}) with
  | [_; _; e_ptr_to_1] ->
      rejects "a referencing entry before its reference" ~decode:typ
        (typ_row [e_ptr_to_1; ea] 1)
        ~rule:"canonical order"
  | _ ->
      check "the pair row has three entries" false ) ;
  interned_chains ()


(** {1 Re-entrancy and memory} *)

let reentrancy_and_memory () =
  let t = Typ.mk_ptr (Typ.mk (Tint IChar)) in
  let plain = W.Row.encode Typ.capture_encode_field t in
  ( match
      W.Row.encode
        (fun e n v ->
          check "an encode inside an encode"
            (String.equal plain (W.Row.encode Typ.capture_encode_field t)) ;
          Typ.capture_encode_field e n v )
        t
    with
  | nested ->
      check "the outer encode is not disturbed" (String.equal plain nested)
  | exception e ->
      check ("the outer encode is not disturbed: " ^ Exn.to_string e) false ) ;
  ( match
      W.Row.decode
        (fun d n ->
          (* before the outer value is read, so that a shared decoder would lose its place *)
          check "a decode inside a decode" (same t (W.Row.decode Typ.capture_decode_req plain)) ;
          Typ.capture_decode_req d n )
        plain
    with
  | v ->
      check "the outer decode is not disturbed" (same t v)
  | exception e ->
      check ("the outer decode is not disturbed: " ^ Exn.to_string e) false ) ;
  (* a row of 4 MB leaves no large buffer or table behind *)
  let big = String.make (4 * 1024 * 1024) 'x' in
  let p = Procdesc.from_proc_attributes attributes in
  ignore
    (Procdesc.create_node p loc (Skip_node big)
       (List.init 20_000 ~f:(fun i -> Sil.Metadata (Abstract {loc with line= i}))) ) ;
  let s = CaptureRow.encode_cfg p in
  ignore (CaptureRow.decode_cfg s) ;
  (* and a row whose interned entry is 4 MB leaves no decoded entry behind *)
  let big_type = Typ.mk_struct (Typ.Name.C.from_string big) in
  ignore (W.Row.decode Typ.capture_decode_req (W.Row.encode Typ.capture_encode_field big_type)) ;
  (* a row of 10^5 entries leaves no large table behind *)
  let structs =
    List.init 100_000 ~f:(fun i -> Typ.mk_struct (Typ.Name.C.from_string (Int.to_string i)))
  in
  ignore
    (W.Row.decode capture_decode_req_typs (W.Row.encode capture_encode_field_typs {ts= structs})) ;
  (* an entry nested 1000 deep needs 1000 scratch buffers at once, and keeps few *)
  let rec ptrs n t = if n = 0 then t else ptrs (n - 1) (Typ.mk_ptr t) in
  ignore (W.Row.encode Typ.capture_encode_field (ptrs 1000 (Typ.mk (Tint IChar)))) ;
  let retained = W.Row.retained_words () in
  check
    (Printf.sprintf "memory released at the end of a row (%d words retained)" retained)
    (retained < 256 * 1024)


(** {1 The CFG codec and its oracle} *)

let cfg_codec () =
  let rebuild f =
    let p = procdesc ~detached:false in
    f p ;
    p
  in
  let base = procdesc ~detached:false in
  check "oracle: a CFG equals its copy" (Procdesc.Capture.equal base (procdesc ~detached:false)) ;
  check "oracle: an edge to another node differs"
    (not
       (Procdesc.Capture.equal base
          (rebuild (fun p ->
               (* the same degrees everywhere: only the order of n1's two successors changes *)
               let swapped = ref 0 in
               List.iter (Procdesc.get_nodes p) ~f:(fun n ->
                   match (Procdesc.Node.get_kind n, Procdesc.Node.get_succs n) with
                   | Stmt_node (Call _), [n2; n3] ->
                       incr swapped ;
                       Procdesc.node_set_succs p n ~normal:[n3; n2] ~exn:(Procdesc.Node.get_exn n)
                   | _ ->
                       () ) ;
               check "the edge test swaps one node's successors" (Int.equal !swapped 1) ) ) ) ) ;
  check "oracle: a shared detached endpoint differs from two"
    (not (Procdesc.Capture.equal (procdesc ~detached:true) (procdesc_shared_endpoint ()))) ;
  let with_float f =
    let p = Procdesc.from_proc_attributes attributes in
    ignore
      (Procdesc.create_node p loc (Stmt_node (Call ""))
         [Sil.Store {e1= Exp.zero; typ= ikind; e2= Exp.Const (Cfloat f); loc}] ) ;
    p
  in
  check "oracle: float bits in instructions (0. against -0.)"
    (not (Procdesc.Capture.equal (with_float 0.) (with_float (-0.)))) ;
  check "oracle: a NaN constant equals itself"
    (Procdesc.Capture.equal (with_float Float.nan) (with_float Float.nan)) ;
  (* an edge that leaves the CFG is refused loudly at encode *)
  let other = Procdesc.from_proc_attributes attributes in
  let stranger = Procdesc.create_node other loc (Stmt_node (Call "")) [] in
  let p = procdesc ~detached:false in
  ( match Procdesc.get_nodes p with
  | n :: _ ->
      Procdesc.node_set_succs p n ~normal:[stranger] ~exn:[]
  | [] ->
      () ) ;
  ( match CaptureRow.encode_cfg p with
  | _ ->
      check "an edge outside the CFG is refused at encode" false
  | exception _ ->
      check "an edge outside the CFG is refused at encode" true ) ;
  check "oracle: an edge outside the CFG fails it" (not (Procdesc.Capture.equal p p)) ;
  (* the detached-start-is-exit shape is written once *)
  let shared = procdesc_shared_endpoint () in
  let d = CaptureRow.decode_cfg (CaptureRow.encode_cfg shared) in
  check "a shared detached endpoint decodes as one node"
    (phys_equal (Procdesc.get_start_node d) (Procdesc.get_exit_node d)) ;
  check "oracle: distinct NaN payloads differ"
    (not
       (Procdesc.Capture.equal (with_float Float.nan)
          (with_float (Int64.float_of_bits 0x7ff8000000000002L)) ) ) ;
  (* a node listed twice *)
  let twice = procdesc ~detached:false in
  Procdesc.ForCaptureTests.set_nodes twice
    (List.hd_exn (Procdesc.get_nodes twice) :: Procdesc.get_nodes twice) ;
  check "oracle: a node listed twice fails it" (not (Procdesc.Capture.equal twice twice)) ;
  ( match CaptureRow.encode_cfg twice with
  | _ ->
      check "a node listed twice is refused at encode" false
  | exception _ ->
      check "a node listed twice is refused at encode" true ) ;
  (* the decoder's checks of the detached endpoints, on rows edited field by field: the CFG has one
     listed node (0), a detached start (1) and a detached exit (2) *)
  let p = procdesc ~detached:true in
  ignore (Procdesc.create_node p loc (Stmt_node (Call "f")) []) ;
  let honest = CaptureRow.encode_cfg p in
  let edited f =
    match top_fields honest with
    | [(1, tables); (2, payload)] ->
        tables
        ^ len_field 2 (String.concat (List.map (f (top_fields (field_value payload))) ~f:snd))
    | _ ->
        check "a CFG row is its tables and its payload" false ;
        honest
  in
  let set n v fields =
    List.filter_map fields ~f:(fun (k, raw) ->
        if k <> n then Some (k, raw)
        else Option.map v ~f:(fun v -> (k, key n 0 ^ varint (v lsl 1)) (* sint64: zigzag *)) )
  in
  let drop n fields = List.filter fields ~f:(fun (k, _) -> k <> n) in
  accepts "a CFG row edited with no edit" ~decode:CaptureRow.decode_cfg (edited Fn.id) ;
  rejects "a detached start referenced at a listed position" ~decode:CaptureRow.decode_cfg
    (edited (set 4 None))
    ~rule:"detached endpoint at the wrong position" ;
  rejects "a detached start that is not there" ~decode:CaptureRow.decode_cfg
    (edited (drop 6))
    ~rule:"no detached start node" ;
  rejects "an exit at the position of a detached start that is not there"
    ~decode:CaptureRow.decode_cfg
    (edited (fun fs -> drop 7 (drop 6 (set 5 (Some 1) (set 4 None fs)))))
    ~rule:"exit node at the position of a detached start" ;
  rejects "a detached exit that is not there" ~decode:CaptureRow.decode_cfg
    (edited (drop 7))
    ~rule:"no detached exit node"


(** the WTO rebuild adds its loop metadata once, however many times it runs, and in particular after
    a decode, which drops the WTO *)
let wto_idempotent () =
  check "the WTO test runs with --pulse-experimental-infinite-loop-checker (INFER_ARGS)"
    Config.pulse_experimental_infinite_loop_checker ;
  let loop () =
    let p = Procdesc.from_proc_attributes attributes in
    let start = Procdesc.create_node p loc Start_node [] in
    let head = Procdesc.create_node p loc (Stmt_node LoopBody) [Sil.Metadata Skip] in
    let body = Procdesc.create_node p loc (Stmt_node LoopIterIncr) [Sil.Metadata Skip] in
    let exit = Procdesc.create_node p loc Exit_node [] in
    connect p ~start ~exit [(start, [head], []); (head, [body; exit], []); (body, [head], [])] ;
    p
  in
  let count p =
    Procdesc.fold_instrs p ~init:0 ~f:(fun n _ i ->
        match i with Sil.Metadata (LoopEntry _ | LoopBackEdge _ | LoopExit _) -> n + 1 | _ -> n )
  in
  (* a loop through the detached start: its metadata is on an endpoint that is not listed *)
  let detached_loop () =
    let p = Procdesc.from_proc_attributes attributes in
    let start = Procdesc.get_start_node p and exit = Procdesc.get_exit_node p in
    let body = Procdesc.create_node p loc (Stmt_node LoopIterIncr) [Sil.Metadata Skip] in
    connect p ~start ~exit [(start, [body; exit], []); (body, [start], [])] ;
    p
  in
  let count_all p =
    let endpoints = [Procdesc.get_start_node p; Procdesc.get_exit_node p] in
    List.fold
      (endpoints @ Procdesc.get_nodes p)
      ~init:0
      ~f:(fun n node ->
        Instrs.fold (Procdesc.Node.get_instrs node) ~init:n ~f:(fun n i ->
            match i with
            | Sil.Metadata (LoopEntry _ | LoopBackEdge _ | LoopExit _) ->
                n + 1
            | _ ->
                n ) )
  in
  let d = detached_loop () in
  ignore (Procdesc.get_wto d) ;
  let d_once = count_all d in
  check (Printf.sprintf "the WTO of a detached loop adds loop metadata (%d)" d_once) (d_once > 0) ;
  ignore (Procdesc.create_node d loc (Skip_node "") []) ;
  ignore (Procdesc.get_wto d) ;
  check "a second WTO of a detached loop does not duplicate its metadata"
    (Int.equal d_once (count_all d)) ;
  let dq = CaptureRow.decode_cfg (CaptureRow.encode_cfg d) in
  ignore (Procdesc.get_wto dq) ;
  check "a rebuilt detached loop equals the original" (Procdesc.Capture.equal d dq) ;
  let p = loop () in
  ignore (Procdesc.get_wto p) ;
  let once = count p in
  check (Printf.sprintf "the WTO adds loop metadata (%d)" once) (once > 0) ;
  ignore (Procdesc.create_node p loc (Skip_node "") []) ;
  ignore (Procdesc.get_wto p) ;
  check "a second WTO does not duplicate the loop metadata" (Int.equal once (count p)) ;
  let q = CaptureRow.decode_cfg (CaptureRow.encode_cfg p) in
  ignore (Procdesc.get_wto q) ;
  check "the WTO of a decoded CFG does not duplicate the loop metadata" (Int.equal once (count q)) ;
  check "a decoded CFG with its WTO rebuilt equals the original" (Procdesc.Capture.equal p q)


(** {1 Evolution: fake descriptor graphs through CaptureSchema} *)

let fld ?(card = D.Req) fname number ty = {D.fname; number; card; ty; derived= false}

(** a fake declaration: its identity is its kind, name and position unless given *)
let msg ?(pos = "test.ml:1") ?id ?(renamed = []) ?(oneof = false) name fields =
  let id = Option.value id ~default:(Printf.sprintf "message %s %s" name pos) in
  lazy {D.name; pos; id; renamed; kind= D.Message {fields; oneof}}


let enum ?(pos = "test.ml:2") ?(renamed = []) name values =
  lazy {D.name; pos; id= Printf.sprintf "enum %s %s" name pos; renamed; kind= D.Enum values}


let interned ?(table = "types") entry =
  lazy
    { D.name= "Ref"
    ; pos= "test.ml:3"
    ; id= "interned Ref"
    ; renamed= []
    ; kind= D.Interned {table; entry} }


let bool = W.CBool.capture_descriptor

let int = W.CInt.capture_descriptor

let int64 = W.CInt64.capture_descriptor

let string = W.CString.capture_descriptor

let zint = lazy (D.scalar "IntLit.Z" "bytes")

let schema_of root = S.build [("TestRow", D.Req, root)]

let lines_of root = S.manifest_lines (schema_of root)

let renames_of root = S.renames (schema_of root)

let schema_error name f ~rule =
  match f () with
  | _ ->
      check (name ^ ": refused") false
  | exception S.Schema_error m ->
      check
        (Printf.sprintf "%s: refused naming %s (%s)" name rule m)
        (String.is_substring m ~substring:rule)


let evolution () =
  let entry = msg "Entry" [fld "x" 1 int] in
  let color = enum "Color" [("Red", 0); ("Green", 1)] in
  let sub = msg "Sub" [] in
  let base ?renamed ?(a = fld "a" 1 bool) ?(extra = []) ?(e = fld "e" 3 color)
      ?(t = fld "t" 4 (interned entry)) ?(s = fld ~card:D.Opt "s" 5 sub) () =
    msg ?renamed "M" ([a; fld ~card:D.Opt "b" 2 int; e; t; s; fld "z" 6 zint] @ extra)
  in
  let committed = lines_of (base ()) in
  check "an empty message has an existence line"
    (List.mem committed "Sub message" ~equal:String.equal) ;
  let refused ?(renames = []) name current ~rule =
    match S.check ~renames ~committed ~current with
    | Ok _ ->
        check (name ^ ": refused") false
    | Error errs ->
        check
          (Printf.sprintf "%s: refused (%s)" name rule)
          (List.exists errs ~f:(String.is_substring ~substring:rule))
  in
  let accepted ?(renames = []) name current ~f =
    match S.check ~renames ~committed ~current with
    | Ok l ->
        check name (f l)
    | Error errs ->
        check (name ^ ": " ^ String.concat ~sep:"; " errs) false
  in
  accepted "unchanged schema accepted" committed ~f:(List.equal String.equal committed) ;
  refused "type change bool to int" (lines_of (base ~a:(fld "a" 1 int) ())) ~rule:"changed" ;
  refused "int to int64 (the accepted range changes)"
    (lines_of
       (msg "M"
          [ fld "a" 1 bool
          ; fld ~card:D.Opt "b" 2 int64
          ; fld "e" 3 color
          ; fld "t" 4 (interned entry)
          ; fld ~card:D.Opt "s" 5 sub
          ; fld "z" 6 zint ] ) )
    ~rule:"changed" ;
  refused "a codec change, string to IntLit.Z"
    (lines_of
       (msg "M"
          [ fld "a" 1 bool
          ; fld ~card:D.Opt "b" 2 int
          ; fld "e" 3 color
          ; fld "t" 4 (interned entry)
          ; fld ~card:D.Opt "s" 5 sub
          ; fld "z" 6 string ] ) )
    ~rule:"changed" ;
  refused "label change optional to implicit"
    (lines_of
       (msg "M"
          [ fld "a" 1 bool
          ; fld "b" 2 int
          ; fld "e" 3 color
          ; fld "t" 4 (interned entry)
          ; fld ~card:D.Opt "s" 5 sub
          ; fld "z" 6 zint ] ) )
    ~rule:"changed" ;
  refused "enum changed to an int" (lines_of (base ~e:(fld "e" 3 int) ())) ~rule:"changed" ;
  refused "intern table change"
    (lines_of (base ~t:(fld "t" 4 (interned ~table:"names" entry)) ()))
    ~rule:"changed" ;
  refused "field removed"
    (lines_of
       (msg "M"
          [ fld "a" 1 bool
          ; fld ~card:D.Opt "b" 2 int
          ; fld "e" 3 color
          ; fld "t" 4 (interned entry)
          ; fld "z" 6 zint ] ) )
    ~rule:"removed" ;
  refused "enum value renumbered"
    (lines_of (base ~e:(fld "e" 3 (enum "Color" [("Red", 0); ("Green", 2)])) ()))
    ~rule:"removed" ;
  refused "new required message field"
    (lines_of (base ~extra:[fld "loc" 7 (msg "Sub2" [fld "q" 1 int])] ()))
    ~rule:"new required field" ;
  refused "new non-option interned field"
    (lines_of (base ~extra:[fld "t2" 7 (interned entry)] ()))
    ~rule:"new required field" ;
  let tuple a b = msg "Tup" [fld "f1" a int; fld "f2" b bool] in
  let committed_t = lines_of (msg "M" [fld "p" 1 (tuple 1 2)]) in
  ( match
      S.check ~renames:[] ~committed:committed_t
        ~current:(lines_of (msg "M" [fld "p" 1 (tuple 2 1)]))
    with
  | Ok _ ->
      check "tuple position change refused" false
  | Error _ ->
      check "tuple position change refused" true ) ;
  refused "an existing empty message removed"
    (lines_of
       (msg "M"
          [ fld "a" 1 bool
          ; fld ~card:D.Opt "b" 2 int
          ; fld "e" 3 color
          ; fld "t" 4 (interned entry)
          ; fld ~card:D.Opt "s" 5 int
          ; fld "z" 6 zint ] ) )
    ~rule:"removed (needs a major bump): Sub message" ;
  refused "an existing empty message turned into a same-named enum"
    (lines_of (base ~s:(fld ~card:D.Opt "s" 5 (enum "Sub" [("A", 0)])) ()))
    ~rule:"Sub was a message and is now an enum" ;
  refused "an existing empty message turned into a same-named enum loses its existence line"
    (lines_of (base ~s:(fld ~card:D.Opt "s" 5 (enum "Sub" [("A", 0)])) ()))
    ~rule:"removed (needs a major bump): Sub message" ;
  refused "a required field added to an existing empty message"
    (lines_of
       (base ~s:(fld ~card:D.Opt "s" 5 (msg "Sub" [fld "loc" 1 (msg "Sub4" [fld "q" 1 int])])) ()) )
    ~rule:"new required field" ;
  accepted "a field added to an empty message keeps its existence line"
    (lines_of (base ~s:(fld ~card:D.Opt "s" 5 (msg "Sub" [fld ~card:D.Opt "w" 1 int])) ()))
    ~f:(fun l ->
      List.mem l "Sub message" ~equal:String.equal
      && List.mem l "Sub.w 1 optional sint64(int) absent=None" ~equal:String.equal ) ;
  accepted "additive optional field accepted, minor + 1"
    (lines_of (base ~extra:[fld ~card:D.Opt "x" 7 int] ()))
    ~f:(fun l -> Int.equal (S.minor_of_lines l) (S.minor_of_lines committed + 1)) ;
  accepted "a new message may have required fields"
    (lines_of
       (base
          ~extra:[fld ~card:D.Opt "n" 7 (msg "New" [fld "loc" 1 (msg "Sub3" [fld "q" 1 int])])]
          () ) )
    ~f:(fun _ -> true) ;
  (* renames: only declared ones, so that a number is never reused under another name *)
  refused "a field renamed without [@pb.was]"
    (lines_of (base ~a:(fld "renamed" 1 bool) ()))
    ~rule:"rename needs [@pb.was \"a\"]" ;
  let renamed_a = base ~renamed:[("renamed", "a")] ~a:(fld "renamed" 1 bool) () in
  accepted "a field renamed in place with [@pb.was]" (lines_of renamed_a)
    ~renames:(renames_of renamed_a) ~f:(fun l ->
      Int.equal (List.length l) (List.length committed)
      && List.mem l "M.renamed 1 implicit bool absent=default" ~equal:String.equal ) ;
  let wrong_was = base ~renamed:[("renamed", "b")] ~a:(fld "renamed" 1 bool) () in
  refused "a field renamed with a [@pb.was] naming another field" (lines_of wrong_was)
    ~renames:(renames_of wrong_was) ~rule:"rename needs [@pb.was" ;
  refused "an enum value renamed without [@pb.was]"
    (lines_of (base ~e:(fld "e" 3 (enum "Color" [("Rouge", 0); ("Green", 1)])) ()))
    ~rule:"rename needs [@pb.was \"Red\"]" ;
  let rouge =
    base ~e:(fld "e" 3 (enum ~renamed:[("Rouge", "Red")] "Color" [("Rouge", 0); ("Green", 1)])) ()
  in
  accepted "an enum value renamed in place with [@pb.was]" (lines_of rouge)
    ~renames:(renames_of rouge) ~f:(fun l ->
      Int.equal (List.length l) (List.length committed)
      && List.mem l "Color.Rouge 0 enum" ~equal:String.equal ) ;
  refused "a declared rename together with a type change"
    (lines_of (base ~renamed:[("renamed", "a")] ~a:(fld "renamed" 1 int) ()))
    ~renames:(renames_of (base ~renamed:[("renamed", "a")] ~a:(fld "renamed" 1 int) ()))
    ~rule:"changed" ;
  (* a field whose type is a synthetic wrapper renames the wrapper too *)
  let w_committed = lines_of (msg "W" [fld ~card:D.OptList "xs" 1 int]) in
  let w_renamed = msg ~renamed:[("ys", "xs")] "W" [fld ~card:D.OptList "ys" 1 int] in
  ( match
      S.check ~renames:(renames_of w_renamed) ~committed:w_committed ~current:(lines_of w_renamed)
    with
  | Ok l ->
      check "a wrapper-typed field renamed with [@pb.was] renames its wrapper"
        ( List.mem l "W.ys 1 repeated WYs absent=[]" ~equal:String.equal
        && List.exists l ~f:(String.is_prefix ~prefix:"WYs.v 1 ")
        && Int.equal (List.length l) (List.length w_committed) )
  | Error errs ->
      check
        ( "a wrapper-typed field renamed with [@pb.was] renames its wrapper: "
        ^ String.concat ~sep:"; " errs )
        false ) ;
  ( match
      S.check ~renames:[] ~committed:w_committed
        ~current:(lines_of (msg "W" [fld ~card:D.OptList "ys" 1 int]))
    with
  | Ok _ ->
      check "a wrapper-typed field renamed without [@pb.was]: refused" false
  | Error _ ->
      check "a wrapper-typed field renamed without [@pb.was]: refused" true ) ;
  (* cross-declaration errors *)
  schema_error "two declarations with one proto name"
    (fun () ->
      lines_of
        (msg "M" [fld "a" 1 (msg ~pos:"a.ml:1" "X" []); fld "b" 2 (msg ~pos:"b.ml:2" "X" [])]) )
    ~rule:"a.ml:1 and b.ml:2" ;
  schema_error "two declarations with one proto name and one position"
    (fun () ->
      lines_of
        (msg "M"
           [ fld "a" 1 (msg ~pos:"a.ml:1" ~id:"message A.x" "X" [])
           ; fld "b" 2 (msg ~pos:"a.ml:1" ~id:"message B.x" "X" []) ] ) )
    ~rule:"two declarations give the proto name X" ;
  schema_error "an enum and a message with one name"
    (fun () ->
      lines_of
        (msg "M"
           [fld "a" 1 (msg ~pos:"a.ml:1" "X" []); fld "b" 2 (enum ~pos:"b.ml:2" "X" [("A", 0)])] ) )
    ~rule:"both the message of a.ml:1 and the enum of b.ml:2" ;
  schema_error "two enums with one name"
    (fun () ->
      lines_of
        (msg "M"
           [ fld "a" 1 (enum ~pos:"a.ml:1" "E" [("A", 0)])
           ; fld "b" 2 (enum ~pos:"b.ml:2" "E" [("A", 0)]) ] ) )
    ~rule:"a.ml:1 and b.ml:2" ;
  schema_error "an enum value name given twice"
    (fun () ->
      lines_of
        (msg "M"
           [ fld "a" 1 (enum ~pos:"a.ml:1" "FooBar" [("X", 0)])
           ; fld "b" 2 (enum ~pos:"b.ml:2" "Foo" [("BarX", 0)]) ] ) )
    ~rule:"enum value name" ;
  schema_error "a wrapper named like a declared message"
    (fun () ->
      lines_of (msg "M" [fld ~card:D.OptList "x" 1 int; fld "y" 2 (msg ~pos:"m.ml:9" "MX" [])]) )
    ~rule:"the wrapper of M.x" ;
  schema_error "an unknown intern table"
    (fun () -> lines_of (msg "M" [fld "t" 1 (interned ~table:"tipes" entry)]))
    ~rule:"unknown intern table tipes" ;
  schema_error "a table claimed by two types"
    (fun () ->
      lines_of
        (msg "M" [fld "t" 1 (interned entry); fld "u" 2 (interned (msg ~pos:"o.ml:1" "Other" []))]) )
    ~rule:"claimed by Entry" ;
  (* the manifest file: the major header *)
  let file major l = S.header ~major :: l in
  let manifest_file ~major ~committed ~current =
    S.manifest_file ~major ~renames:[] ~committed ~current
  in
  ( match
      manifest_file ~major:2
        ~committed:(Some (file 1 committed))
        ~current:(lines_of (base ~a:(fld "a" 1 int) ()))
    with
  | Ok (h :: l) ->
      check "a major bump starts a fresh manifest"
        ( String.equal h (S.header ~major:2)
        && List.mem l "M.a 1 implicit sint64(int) absent=default" ~equal:String.equal )
  | _ ->
      check "a major bump starts a fresh manifest" false ) ;
  let fails name r = check name (Result.is_error r) in
  fails "the same major refuses a change"
    (manifest_file ~major:1
       ~committed:(Some (file 1 committed))
       ~current:(lines_of (base ~a:(fld "a" 1 int) ())) ) ;
  fails "a malformed header fails"
    (manifest_file ~major:1
       ~committed:(Some ("# capture schema manifest, major one: x" :: committed))
       ~current:committed ) ;
  fails "a header whose major has a leading zero fails"
    (manifest_file ~major:1
       ~committed:
         (Some
            (String.substr_replace_first (S.header ~major:1) ~pattern:"1" ~with_:"01" :: committed)
         )
       ~current:committed ) ;
  fails "a header with another text fails"
    (manifest_file ~major:1
       ~committed:(Some ((S.header ~major:1 ^ "!") :: committed))
       ~current:committed ) ;
  fails "a manifest without its header fails"
    (manifest_file ~major:1 ~committed:(Some committed) ~current:committed) ;
  fails "a manifest newer than VERSION fails"
    (manifest_file ~major:1 ~committed:(Some (file 2 committed)) ~current:committed) ;
  check "VERSION holds a positive decimal without leading zero"
    ( Option.equal Int.equal (S.parse_major "12") (Some 12)
    && List.for_all ["0"; "01"; "+1"; "1 "; ""; "-1"; "1e3"] ~f:(fun v ->
        Option.is_none (S.parse_major v) ) ) ;
  (* the history against the protected base: the committed manifest is the one the rules derive *)
  let history name ?(major = 1) ?(renames = []) ~base ~committed ~current ~ok () =
    match S.check_history ~major ~renames ~base ~committed ~current with
    | Ok () ->
        check name ok
    | Error errs ->
        check (Printf.sprintf "%s (%s)" name (String.concat ~sep:"; " errs)) (not ok)
  in
  let c = file 1 committed in
  history "history: unchanged" ~base:c ~committed:c ~current:committed ~ok:true () ;
  let added = lines_of (base ~extra:[fld ~card:D.Opt "x" 7 int] ()) in
  history "history: an addition appended" ~base:c
    ~committed:(c @ ["M.x 7 optional sint64(int) absent=None"])
    ~current:added ~ok:true () ;
  history "history: an addition the descriptors do not have" ~base:c
    ~committed:(c @ ["M.x 7 optional sint64(int) absent=None"])
    ~current:committed ~ok:false () ;
  history "history: a hand-appended required field in an existing message" ~base:c
    ~committed:(c @ ["M.loc 7 implicit Sub2 absent=malformed"])
    ~current:committed ~ok:false () ;
  let required = lines_of (base ~extra:[fld "loc" 7 (msg "Sub2" [fld "q" 1 int])] ()) in
  history "history: a required field in an existing message, appended" ~base:c
    ~committed:
      (c @ List.filter required ~f:(fun l -> not (List.mem committed l ~equal:String.equal)))
    ~current:required ~ok:false () ;
  history "history: an addition inserted, not appended" ~base:c
    ~committed:(List.hd_exn c :: "M.x 7 optional sint64(int) absent=None" :: List.tl_exn c)
    ~current:added ~ok:false () ;
  history "history: a line rewritten" ~base:c
    ~committed:
      (List.map c ~f:(fun l ->
           if String.is_prefix l ~prefix:"M.a " then "M.a 1 implicit sint64(int) absent=default"
           else l ) )
    ~current:(lines_of (base ~a:(fld "a" 1 int) ()))
    ~ok:false () ;
  let renamed_c =
    List.map c ~f:(fun l ->
        if String.is_prefix l ~prefix:"M.a " then "M.renamed 1 implicit bool absent=default" else l )
  in
  history "history: a declared rename" ~base:c ~committed:renamed_c ~current:(lines_of renamed_a)
    ~renames:(renames_of renamed_a) ~ok:true () ;
  history "history: an undeclared rename" ~base:c ~committed:renamed_c
    ~current:(lines_of (base ~a:(fld "renamed" 1 bool) ()))
    ~ok:false () ;
  history "history: a line removed" ~base:c
    ~committed:(List.filter c ~f:(fun l -> not (String.is_prefix l ~prefix:"M.a ")))
    ~current:committed ~ok:false () ;
  history "history: lines reordered" ~base:c
    ~committed:(List.hd_exn c :: List.rev (List.tl_exn c))
    ~current:committed ~ok:false () ;
  let bumped = lines_of (base ~a:(fld "a" 1 int) ()) in
  history "history: a major bump" ~major:2 ~base:c ~committed:(file 2 bumped) ~current:bumped
    ~ok:true () ;
  history "history: a major going down" ~base:(file 2 committed) ~committed:c ~current:committed
    ~ok:false () ;
  history "history: a manifest major that is not VERSION's" ~major:2 ~base:c ~committed:c
    ~current:committed ~ok:false ()


(** {1 The committed schema and the frozen fixtures} *)

let read_rows file =
  let s = In_channel.read_all file in
  let rec go pos acc =
    if pos >= String.length s then List.rev acc
    else
      let kind = Char.to_int s.[pos] in
      let len =
        List.fold [1; 2; 3; 4] ~init:0 ~f:(fun n i -> (n lsl 8) lor Char.to_int s.[pos + i])
      in
      go (pos + 5 + len) ((kind, String.sub s ~pos:(pos + 5) ~len) :: acc)
  in
  go 0 []


let write_rows file rows =
  Out_channel.with_file file ~f:(fun oc ->
      List.iter rows ~f:(fun r ->
          Out_channel.output_char oc (Char.of_int_exn (kind_code r.kind)) ;
          let n = String.length r.bytes in
          List.iter [24; 16; 8; 0] ~f:(fun sh ->
              Out_channel.output_char oc (Char.of_int_exn ((n lsr sh) land 0xff)) ) ;
          Out_channel.output_string oc r.bytes ) )


let reencode kind s =
  match kind with
  | 0 ->
      CaptureRow.encode_attributes (CaptureRow.decode_attributes s)
  | 1 ->
      CaptureRow.encode_cfg (CaptureRow.decode_cfg s)
  | _ ->
      CaptureRow.encode_callees (CaptureRow.decode_callees s)


let committed_schema ~major ~minor fixture_rows =
  let manifest = In_channel.read_lines (getenv_exn "CAPTURE_MANIFEST") in
  ( match S.parse_manifest_file manifest with
  | Ok (m, lines) ->
      check "the committed manifest has VERSION's major" (Int.equal m major) ;
      check
        (Printf.sprintf "the derived minor %d is the committed manifest's" minor)
        (Int.equal minor (S.minor_of_lines lines))
  | Error e ->
      check ("the committed manifest parses: " ^ e) false ) ;
  let dir = getenv_exn "CAPTURE_FIXTURES" in
  let files = Stdlib.Sys.readdir dir |> Array.to_list |> List.sort ~compare:String.compare in
  let fixtures =
    List.filter_map files ~f:(fun f ->
        match String.split f ~on:'.' with
        | [m; n; "rows"] -> (
          match (Int.of_string_opt m, Int.of_string_opt n) with
          | Some m, Some n ->
              Some (m, n, Filename.concat dir f)
          | _ ->
              None )
        | _ ->
            None )
  in
  (* the fixtures of released minors (fixtures/README.md); the refusal of a fixture of another major
     belongs to the production reader, which checks the row header *)
  List.iter fixtures ~f:(fun (m, n, file) ->
      let name = Printf.sprintf "fixture %d.%d" m n in
      if S.readable ~major ~minor ~row_major:m ~row_minor:n then (
        let rows = read_rows file in
        List.iteri rows ~f:(fun i (kind, s) ->
            match reencode kind s with
            | s' ->
                check
                  (Printf.sprintf "%s row %d: decodes and re-encodes byte-identically" name i)
                  (String.equal s s')
            | exception W.Malformed e ->
                check (Printf.sprintf "%s row %d decodes (%s)" name i e) false ) ;
        if Int.equal n minor then (
          (* the rows decode to the values of the oracle, not only to bytes that re-encode *)
          check
            (name ^ ": its rows decode to the oracle's values")
            ( match
                List.for_all2 rows fixture_rows ~f:(fun (k, s) r ->
                    Int.equal k (kind_code r.kind) && r.same_as s )
              with
            | Ok b ->
                b
            | Unequal_lengths ->
                false
            | exception W.Malformed _ ->
                false ) ;
          check
            (name ^ ": the current oracle writes it")
            ( match
                List.for_all2 rows fixture_rows ~f:(fun (k, s) r ->
                    Int.equal k (kind_code r.kind) && String.equal s r.bytes )
              with
            | Ok b ->
                b
            | Unequal_lengths ->
                false ) ) ) )


(** {1 protoc: our rows both ways, the fixtures' wire values, hand-written text rows} *)

let kind_of_code = function 0 -> Attributes | 1 -> Cfg | _ -> Callees

(** the offsets of the 8 bytes of every [double] field in the row [bytes] *)
let double_offsets schema name bytes =
  let offsets = ref [] in
  ( try
      walk
        ~on_double:(fun p -> offsets := p :: !offsets)
        schema
        (Hash_set.create (module String))
        name bytes
    with Walk_error _ -> () ) ;
  !offsets


(** [a] and [b] differ only inside the 8 bytes of [double] fields (at [doubles], from the schema)
    that hold a NaN on both sides: protoc's text format writes any NaN as [nan] *)
let nan_only_difference ~doubles a b =
  let bits s j =
    let r = ref 0L in
    for k = 7 downto 0 do
      r := Int64.bit_or (Int64.shift_left !r 8) (Int64.of_int (Char.to_int s.[j + k]))
    done ;
    !r
  in
  let is_nan s j = j + 8 <= String.length s && Float.is_nan (Int64.float_of_bits (bits s j)) in
  let windows = List.filter doubles ~f:(fun j -> is_nan a j && is_nan b j) in
  Int.equal (String.length a) (String.length b)
  && List.for_all
       (List.init (String.length a) ~f:Fn.id)
       ~f:(fun i -> Char.equal a.[i] b.[i] || List.exists windows ~f:(fun j -> i >= j && i < j + 8))


(** [with_protoc ~major ~require f]: [f run] where [run ~proto ~mode input] runs protoc on the
    schema text [proto] in [mode] ([decode=M], [encode=M] or [decode_raw]) and returns its output.
    Without protoc, skipped, or a failure when [require]. *)
let with_protoc ~major ~require f =
  let dir = Stdlib.Filename.temp_dir "capture-protoc" "" in
  Exn.protect
    ~finally:(fun () -> ignore (Stdlib.Sys.command ("rm -rf " ^ Filename.quote dir)))
    ~f:(fun () ->
      let version_file = Filename.concat dir "version" in
      let protoc =
        Stdlib.Sys.command ("protoc --version > " ^ Filename.quote version_file ^ " 2> /dev/null")
      in
      if protoc <> 0 then
        if require then check "protoc is installed (INFER_REQUIRE_PROTOC=1)" false
        else print_endline "CaptureTests: protoc not found, the protoc tests are SKIPPED"
      else
        let version = String.strip (In_channel.read_all version_file) in
        (* proto3 [optional] needs this flag before 3.15 *)
        let flag =
          match String.chop_prefix version ~prefix:"libprotoc 3." with
          | Some rest -> (
            match String.lsplit2 rest ~on:'.' with
            | Some (m, _)
              when Option.value_map (Int.of_string_opt m) ~default:false ~f:(fun m -> m < 15) ->
                " --experimental_allow_proto3_optional"
            | _ ->
                "" )
          | None ->
              ""
        in
        let written = ref "" in
        let proto_file = Filename.concat dir "capture.proto" in
        let run ~proto ~mode input =
          if not (String.equal proto !written) then (
            Out_channel.write_all proto_file ~data:proto ;
            written := proto ) ;
          let inf = Filename.concat dir "in" and outf = Filename.concat dir "out" in
          Out_channel.write_all inf ~data:input ;
          let mode =
            match String.lsplit2 mode ~on:'=' with
            | Some (m, msg) ->
                Printf.sprintf "--%s=infer.capture.v%d.%s capture.proto" m major msg
            | None ->
                "--" ^ mode
          in
          let cmd =
            Printf.sprintf "protoc%s -I %s %s < %s > %s" flag (Filename.quote dir) mode
              (Filename.quote inf) (Filename.quote outf)
          in
          if Int.equal (Stdlib.Sys.command cmd) 0 then Some (In_channel.read_all outf) else None
        in
        f run )


(** the expected wire values of a fixture: protoc's raw decode of each row, schema-free, so that
    neither our decoder nor a later [[@pb.was]] rename takes part *)
let fixture_text run rows =
  List.mapi rows ~f:(fun i (kind, s) ->
      Option.map (run ~proto:"" ~mode:"decode_raw" s) ~f:(fun t ->
          Printf.sprintf "# row %d %s\n%s" i (row_name (kind_of_code kind)) t ) )
  |> Option.all |> Option.map ~f:String.concat


let fixture_text_file rows_file = Filename.chop_suffix rows_file ".rows" ^ ".txt"

let write_fixture_text ~major rows_file =
  with_protoc ~major ~require:true (fun run ->
      match fixture_text run (read_rows rows_file) with
      | Some t ->
          Out_channel.write_all (fixture_text_file rows_file) ~data:t
      | None ->
          Printf.eprintf "protoc could not decode %s\n" rows_file ;
          Stdlib.exit 1 )


(** hand-written protoc text, encoded by protoc, decoded by us and compared with OCaml literals *)
type values =
  { vi: int [@pb 1]
  ; vj: int [@pb 2]
  ; vf: float [@pb 3]
  ; vc: color [@pb 4]
  ; vl: color list [@pb 5]
  ; vo: float option [@pb 6] }
[@@deriving capture]

let text_rows ~major run =
  let roots = [("TestValues", D.Req, capture_descriptor_values)] in
  let proto = S.proto_text ~major (S.build roots) in
  let decode = W.Row.decode capture_decode_req_values in
  let bits = Int64.bits_of_float in
  let case name text expected =
    match run ~proto ~mode:"encode=TestValues" ("payload { " ^ text ^ " }") with
    | None ->
        check (name ^ ": protoc encodes the text") false
    | Some bytes -> (
      match decode bytes with
      | v ->
          check (name ^ ": decodes to the literal") (expected v)
      | exception W.Malformed m ->
          check (Printf.sprintf "%s: protoc's bytes decode (%s)" name m) false )
  in
  case "text Int.min_value and -1" "vi: -4611686018427387904 vj: -1" (fun v ->
      Int.equal v.vi Int.min_value && Int.equal v.vj (-1) ) ;
  case "text Int.max_value" "vi: 4611686018427387903" (fun v -> Int.equal v.vi Int.max_value) ;
  (* protoc 3.14 drops an implicit double -0.0 (it compares with 0.0), which we write: -0.0 goes
     through an optional field here, and the production schema has no implicit double *)
  case "text -0." "vo: -0.0" (fun v ->
      Option.equal (fun a b -> Int64.equal (bits a) (bits b)) v.vo (Some (-0.)) ) ;
  check "the production schema has no implicit double field"
    (List.for_all (S.build CaptureRow.roots).messages ~f:(fun m ->
         List.for_all m.S.fields ~f:(fun f ->
             not (String.equal f.S.ptype "double" && Poly.equal f.S.label S.Implicit) ) ) ) ;
  case "text enum by name"
    "vc: CAPTURE_TESTS_COLOR_GREEN vl: [CAPTURE_TESTS_COLOR_RED, CAPTURE_TESTS_COLOR_GREEN]"
    (fun v -> Poly.equal v.vc Green && Poly.equal v.vl [Red; Green] ) ;
  case "text NaN at a double field" "vf: nan vo: 0" (fun v ->
      Float.is_nan v.vf && Option.equal (fun a b -> Int64.equal (bits a) (bits b)) v.vo (Some 0.) ) ;
  (* a value protoc must refuse: sint64(int) is checked by our decoder, not by protoc *)
  match run ~proto ~mode:"encode=TestValues" "payload { vi: 4611686018427387904 }" with
  | Some bytes ->
      rejects "text int outside 63 bits" ~decode bytes ~rule:"does not fit in 63 bits"
  | None ->
      check "text int outside 63 bits: protoc encodes the text" false


(** the coverage walk counts a line only for a non-default value; an enum value line for the value
    itself, its 0 included *)
let coverage_rule () =
  let schema = S.build [("TestValues", D.Req, capture_descriptor_values)] in
  let hits v =
    let h = Hash_set.create (module String) in
    walk schema h "TestValues" (W.Row.encode capture_encode_field_values v) ;
    h
  in
  let zero = {vi= 0; vj= 0; vf= 0.; vc= Red; vl= []; vo= None} in
  let h = hits {zero with vo= Some 0.; vl= [Red]} in
  check "coverage: a present default (Some 0.) is not a hit"
    (not (Hash_set.mem h "CaptureTestsValues.6")) ;
  check "coverage: an explicit enum 0 hits the enum's 0" (Hash_set.mem h "CaptureTestsColor.0") ;
  let h = hits {zero with vo= Some 1.; vf= -0.; vj= -1} in
  check "coverage: non-default values are hits"
    (List.for_all
       ["CaptureTestsValues.6"; "CaptureTestsValues.3"; "CaptureTestsValues.2"]
       ~f:(Hash_set.mem h) )


(** [[@pb.was]] reaches the descriptors and the schema's renames *)
type renamed = {fresh: int [@pb 1] [@pb.was "stale"]} [@@deriving capture]

type renamed_enum = Neu [@pb 0] [@pb.was "Old"] | Other [@pb 1] [@@deriving capture]

type renamed_case = Fresh_case of int [@pb 1] [@pb.was "Stale_case"] [@@deriving capture]

let deriver_renames () =
  let renamed d = (Lazy.force d).D.renamed in
  let pairs = List.equal (Tuple2.equal ~eq1:String.equal ~eq2:String.equal) in
  check "the deriver records [@pb.was] on a field"
    (pairs (renamed capture_descriptor_renamed) [("fresh", "stale")]) ;
  check "the deriver records [@pb.was] on an enum value"
    (pairs (renamed capture_descriptor_renamed_enum) [("Neu", "Old")]) ;
  check "the deriver records [@pb.was] on a case"
    (pairs (renamed capture_descriptor_renamed_case) [("fresh_case", "stale_case")]) ;
  check "the schema lists a declared rename"
    (List.mem
       (S.renames (S.build [("TestRow", D.Req, capture_descriptor_renamed)]))
       ("CaptureTestsRenamed.fresh", "CaptureTestsRenamed.stale")
       ~equal:(Tuple2.equal ~eq1:String.equal ~eq2:String.equal) )


let protoc_golden ~major rows =
  let require = Option.equal String.equal (Sys.getenv "INFER_REQUIRE_PROTOC") (Some "1") in
  with_protoc ~major ~require (fun run ->
      let proto = In_channel.read_all (getenv_exn "CAPTURE_PROTO") in
      let schema = S.build CaptureRow.roots in
      List.iteri rows ~f:(fun i r ->
          let name = Printf.sprintf "protoc golden %s %d" (row_name r.kind) i in
          match run ~proto ~mode:("decode=" ^ row_name r.kind) r.bytes with
          | None ->
              check (name ^ ": protoc decodes our row") false
          | Some txt -> (
            match run ~proto ~mode:("encode=" ^ row_name r.kind) txt with
            | None ->
                check (name ^ ": protoc encodes its text") false
            | Some b -> (
                let identical = String.equal b r.bytes in
                let doubles = double_offsets schema (row_name r.kind) r.bytes in
                check
                  (name ^ ": protoc's bytes are ours, up to NaN payloads at double fields")
                  (identical || nan_only_difference ~doubles b r.bytes) ;
                (* equal bytes decode to the value; bytes that differ in NaN payloads only must
                   still be canonical *)
                match
                  (identical && r.same_as b, String.equal (reencode (kind_code r.kind) b) b)
                with
                | value, canonical ->
                    check (name ^ ": protoc's bytes decode to the value") (value || not identical) ;
                    check (name ^ ": protoc's bytes are canonical") canonical
                | exception W.Malformed m ->
                    check (Printf.sprintf "%s: protoc's bytes decode (%s)" name m) false ) ) ) ;
      (* the fixtures carry their expected wire values *)
      let dir = getenv_exn "CAPTURE_FIXTURES" in
      Stdlib.Sys.readdir dir |> Array.to_list
      |> List.filter ~f:(String.is_suffix ~suffix:".rows")
      |> List.sort ~compare:String.compare
      |> List.iter ~f:(fun f ->
          let file = Filename.concat dir f in
          let txt = fixture_text_file file in
          if not (Stdlib.Sys.file_exists txt) then
            check (Printf.sprintf "fixture %s carries its protoc text" f) false
          else
            check
              (Printf.sprintf "fixture %s: protoc's raw decode is its committed text" f)
              (Option.equal String.equal
                 (fixture_text run (read_rows file))
                 (Some (In_channel.read_all txt)) ) ) ;
      text_rows ~major run )


let () =
  let major = Int.of_string (String.strip (In_channel.read_all (getenv_exn "CAPTURE_VERSION"))) in
  let minor = S.minor CaptureRow.roots in
  let fixture_rows = oracle_rows ~big:false in
  match Sys.getenv "CAPTURE_TESTS_WRITE_FIXTURE" with
  | Some "1" ->
      (* make capture_fixture, at the release of a minor: a fixture is never rewritten *)
      let file =
        Filename.concat (getenv_exn "CAPTURE_FIXTURES") (Printf.sprintf "%d.%d.rows" major minor)
      in
      if Stdlib.Sys.file_exists file then (
        Printf.eprintf "%s exists: the fixture of a released minor is frozen\n" file ;
        Stdlib.exit 1 ) ;
      write_rows file fixture_rows ;
      write_fixture_text ~major file ;
      Printf.printf "wrote the fixture of %d.%d to %s and its protoc text\n" major minor file
  | Some v ->
      Printf.eprintf
        "CAPTURE_TESTS_WRITE_FIXTURE=1 writes the fixture of the current minor, not %S\n" v ;
      Stdlib.exit 2
  | None ->
      let rows = oracle_rows ~big:true in
      round_trips () ;
      oracle rows ;
      coverage rows ;
      coverage_rule () ;
      deriver_renames () ;
      rejections () ;
      canonical_tables () ;
      arrays () ;
      reentrancy_and_memory () ;
      cfg_codec () ;
      wto_idempotent () ;
      evolution () ;
      committed_schema ~major ~minor fixture_rows ;
      protoc_golden ~major rows ;
      Printf.printf "CaptureTests: %d checks, %d failures\n" !checks !failures ;
      if !failures > 0 then Stdlib.exit 1
