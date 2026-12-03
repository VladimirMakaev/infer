(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module W = CaptureWire

[@@@ocaml.warning "-18-40-41-42"]

(** Tests of the capture codec that the ppx does not generate: hand-written values with the tricky
    cases (float bits, [Some ""], [Some 0], [None] inside lists, enum 0 inside a oneof, big
    integers, detached CFG endpoints), one rejection test per canonical rule, and the evolution
    checks. *)

let failures = ref 0

let checks = ref 0

let check name b =
  incr checks ;
  if not b then (
    incr failures ;
    Printf.printf "FAIL %s\n%!" name )


let same a b = Int.equal (Poly.compare a b) 0

(** {1 Round trips} *)

let rt name ~encode ~decode ~equal v =
  match decode (encode v) with
  | v' ->
      check (name ^ ": round trip") (equal v v') ;
      check (name ^ ": re-encode byte-identical") (String.equal (encode v) (encode v'))
  | exception W.Malformed m ->
      check (Printf.sprintf "%s: decodes (%s)" name m) false


let sf = SourceFile.invalid "pilot.c"

let loc = {(Location.none sf) with line= -1; col= 7; macro_file_opt= Some sf; macro_line= 3}

let qual = QualifiedCppName.of_list ["ns"; "A<int>"]

let template =
  Typ.Template
    { mangled= Some ""
    ; args=
        [Typ.TInt Int64.min_value; TInt 0L; TNull; TNullPtr; TOpaque; TType (Typ.mk (Tint IChar))]
    }


let cpp_name = Typ.Name.Cpp.from_qual_name template ~is_union:true qual

let names =
  [ cpp_name
  ; Typ.Name.Java.from_string "a.b.C"
  ; Typ.Name.Objc.from_string "NSFoo"
  ; Typ.CStruct (QualifiedCppName.of_list [])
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
  ; Typ.mk_array ~length:(IntLit.of_string "123456789012345678901234567890") ~stride:IntLit.zero i
  ; Typ.mk_array ~length:(IntLit.of_string "-98765432109876543210") i ]
  @ List.map names ~f:Typ.mk_struct


let pname_c = Procname.from_string_c_fun "foo"

let pname_cpp =
  Procname.ObjC_Cpp
    { class_name= cpp_name
    ; kind= CPPMethod (Some "")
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

let exps =
  let e = Exp.Var id in
  [ e
  ; Exp.Lvar pvar
  ; Exp.Lvar gvar
  ; Exp.Const (Cfloat (-0.))
  ; Exp.Const (Cfloat Float.nan)
  ; Exp.Const (Cfloat Float.min_positive_subnormal_value)
  ; Exp.Const (Cint (IntLit.of_int64 Int64.min_value))
  ; Exp.Const (Cint IntLit.minus_one)
  ; Exp.Const (Cstr "")
  ; Exp.Const (Cfun pname_cpp)
  ; Exp.Const (Cclass (Ident.string_to_name "Cls"))
  ; Exp.BinOp (PlusA (Some IChar), e, e)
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
      , {CallFlags.default with cf_virtual= true} )
  ; Sil.Call ((id2, ikind), e, [], loc, CallFlags.default)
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


let attributes =
  let a = ProcAttributes.default sf pname_cpp in
  { a with
    formals=
      [(Mangled.from_string "x", ikind, []); (Mangled.from_string "", Typ.mk Tvoid, [Annot.final])]
  ; hack_variadic_position= Some 0
  ; sentinel_attr= Some (0, -1)
  ; exceptions= [""; "E"]
  ; const_formals= [0; -3]
  ; clang_method_kind= CPP_INSTANCE
  ; loc_instantiated= Some loc
  ; access= Default
  ; ret_annots=
      [ { Annot.class_name= "A"
        ; parameters=
            [ {name= None; value= Str ""}
            ; {name= Some ""; value= Array []}
            ; {name= Some "e"; value= Enum {class_typ= ikind; value= ""}}
            ; {name= None; value= Annot Annot.volatile}
            ; {name= None; value= Class ikind}
            ; {name= None; value= Bool false} ] } ]
  ; locals=
      [ { name= Mangled.from_string "l"
        ; typ= ikind
        ; modify_in_block= true
        ; is_constexpr= false
        ; is_declared_unused= false
        ; is_structured_binding= false
        ; has_cleanup_attribute= true
        ; tmp_id= Some id } ]
  ; objc_accessor=
      Some
        (Objc_getter
           { name= Fieldname.make cpp_name "p"
           ; typ= ikind
           ; annot= []
           ; objc_property_attributes= [Copy; Weak] } )
  ; block_as_arg_attributes=
      Some {passed_to= pname_c; passed_as_noescape_block= false; in_outer_block= true}
  ; captured= [] }


let procdesc ~detached =
  let p = Procdesc.from_proc_attributes attributes in
  if not detached then (
    let start = Procdesc.create_node p loc Start_node [] in
    let n1 = Procdesc.create_node p loc (Stmt_node (Call "")) instrs in
    let n2 =
      Procdesc.create_node p loc (Prune_node (true, Ik_switch, PruneNodeKind_TrueBranch)) []
    in
    let n3 = Procdesc.create_node p loc (Stmt_node (Destruction DestrBreakStmt)) [] in
    let exit = Procdesc.create_node p loc Exit_node [] in
    Procdesc.set_start_node p start ;
    Procdesc.set_exit_node p exit ;
    Procdesc.node_set_succs p start ~normal:[n1] ~exn:[] ;
    Procdesc.node_set_succs p n1 ~normal:[n2; n3] ~exn:[exit] ;
    Procdesc.node_set_succs p n2 ~normal:[exit; exit] ~exn:[] ;
    Procdesc.node_set_succs p n3 ~normal:[n1] ~exn:[] ) ;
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


(** {1 One rejection test per canonical rule} *)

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

let varint n =
  let b = Buffer.create 4 in
  let rec go n =
    if n < 0x80 then Buffer.add_char b (Char.of_int_exn n)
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


let rejects name ~decode bytes ~rule =
  match decode bytes with
  | _ ->
      check (name ^ ": rejected") false
  | exception W.Malformed m ->
      check
        (Printf.sprintf "%s: rejected naming the rule (%s; got %s)" name rule m)
        (String.is_substring m ~substring:rule)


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
  rejects "trailing bytes after the row" ~decode:small (row a1 ^ "\x00") ~rule:"out of order" ;
  rejects "tables out of order" ~decode:small
    (row ~tables:(len_field 2 "x" ^ len_field 1 "y") a1)
    ~rule:"tables out of order"


(** {1 Evolution: CaptureSchema.check against a committed manifest} *)

let evolution () =
  let current = CaptureSchema.manifest_lines (CaptureSchema.build CaptureRow.roots) in
  let find prefix = List.find_exn current ~f:(String.is_prefix ~prefix) in
  let replace l l' = List.map current ~f:(fun x -> if String.equal x l then l' else x) in
  let refused name ~committed ~current ~rule =
    match CaptureSchema.check ~committed ~current with
    | Ok _ ->
        check (name ^ ": refused") false
    | Error errs ->
        check
          (Printf.sprintf "%s: refused (%s)" name rule)
          (List.exists errs ~f:(String.is_substring ~substring:rule))
  in
  ( match CaptureSchema.check ~committed:current ~current with
  | Ok l ->
      check "unchanged schema accepted" (Int.equal (List.length l) (List.length current))
  | Error _ ->
      check "unchanged schema accepted" false ) ;
  let bool_line = find "ProcAttributes.is_abstract " in
  refused "type change bool to sint64" ~committed:current
    ~current:
      (replace bool_line
         (String.substr_replace_first bool_line ~pattern:" bool " ~with_:" sint64 ") )
    ~rule:"changed" ;
  let opt_line = find "ProcAttributes.hack_variadic_position " in
  refused "label change optional to implicit" ~committed:current
    ~current:
      (replace opt_line
         (String.substr_replace_first opt_line ~pattern:"optional" ~with_:"implicit") )
    ~rule:"changed" ;
  let tbl_line = find "ProcAttributes.ret_type " in
  refused "intern table change" ~committed:current
    ~current:
      (replace tbl_line
         (String.substr_replace_first tbl_line ~pattern:"table=types" ~with_:"table=names") )
    ~rule:"changed" ;
  let enum_line = find "SilIfKind.Ik_for " in
  refused "enum value renumbered" ~committed:current
    ~current:(replace enum_line (String.substr_replace_first enum_line ~pattern:" 3 " ~with_:" 9 "))
    ~rule:"removed" ;
  let member_line = find "SilInstr.load " in
  refused "oneof membership change" ~committed:current
    ~current:
      (replace member_line (String.substr_replace_first member_line ~pattern:" oneof" ~with_:""))
    ~rule:"changed" ;
  let msg_line = find "ProcAttributes.loc " in
  refused "referenced message renamed" ~committed:current
    ~current:
      (replace msg_line (String.substr_replace_first msg_line ~pattern:" Location " ~with_:" Loc "))
    ~rule:"changed" ;
  let tuple_line = find "SilInstrPrune.if_kind " in
  refused "tuple position change" ~committed:current
    ~current:
      (replace tuple_line (String.substr_replace_first tuple_line ~pattern:" 4 " ~with_:" 5 "))
    ~rule:"removed" ;
  refused "field removed" ~committed:current
    ~current:(List.filter current ~f:(fun l -> not (String.equal l bool_line)))
    ~rule:"removed" ;
  refused "new required message field" ~committed:current
    ~current:(current @ ["ProcAttributes.y 145 implicit Location absent=malformed"])
    ~rule:"new required field" ;
  refused "new non-option interned field" ~committed:current
    ~current:(current @ ["ProcAttributes.z 146 implicit uint32 table=types absent=malformed"])
    ~rule:"new required field" ;
  ( match
      CaptureSchema.check ~committed:current
        ~current:
          ( current
          @ [ "ProcAttributes.w 147 optional ProcAttributesNew absent=None"
            ; "ProcAttributesNew.loc 1 implicit Location absent=malformed" ] )
    with
  | Ok _ ->
      check "a new message may have required fields" true
  | Error _ ->
      check "a new message may have required fields" false ) ;
  match
    CaptureSchema.check ~committed:current
      ~current:(current @ ["ProcAttributes.x 145 optional sint64 absent=None"])
  with
  | Ok l ->
      check "additive optional field accepted, minor + 1"
        (Int.equal (List.length l) (List.length current + 1))
  | Error _ ->
      check "additive optional field accepted, minor + 1" false


(** {1 The oracle values: one value per constructor, embedded in rows, dumped for the coverage test}
*)

(* every constant constructor of an enum, in declaration order (immediate values 0..n-1) *)
let enum_all n : 'a list = List.init n ~f:(fun i -> (Obj.magic i : 'a))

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
  @ List.map (enum_all 8) ~f:(fun d -> Procdesc.Node.Destruction d)


let oracle_names =
  let py : PythonClassName.t list =
    List.map (enum_all 7) ~f:(fun b -> PythonClassName.Builtin b)
    @ List.map (enum_all 5) ~f:(fun b -> PythonClassName.BuiltinClosure b)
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
  @ List.map (enum_all 14) ~f:(fun k -> Typ.mk (Tint k))
  @ List.map (enum_all 8) ~f:(fun k -> Typ.mk_ptr ~ptr_kind:k ikind)
  @ [Typ.mk ~quals:(Typ.mk_type_quals ~is_restrict:true ~is_reference:true ()) Tvoid]


let oracle_pnames =
  let i = Typ.mk (Tint IInt) in
  pnames
  @ List.map (enum_all 140) ~f:Procname.make_python_builtin
  @ List.map (enum_all 17) ~f:(fun b -> Procname.Swift (SwiftProcname.Builtin b))
  @ [ Procname.make_python ~module_name:(PythonClassName.Globals "m") ~function_name:"f"
    ; Procname.Swift (ClassMethod {class_name= cpp_name; method_name= Mangled.from_string "m"})
    ; Procname.Swift (Function {function_name= Mangled.mangled "f" "_f"})
    ; Procname.make_erlang ~module_name:"m" ~function_name:"f" ~arity:2
    ; Procname.make_hack
        ~class_name:(Some (HackClassName.make "C"))
        ~function_name:"f" ~arity:(Some 0)
    ; Procname.make_hack ~class_name:None ~function_name:"g" ~arity:None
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
        ; kind= CPPDestructor None
        ; method_name= "~A"
        ; parameters= []
        ; template_args= NoTemplate }
    ; Procname.ObjC_Cpp
        { class_name= cpp_name
        ; kind= ObjCClassMethod
        ; method_name= "c"
        ; parameters= []
        ; template_args= NoTemplate }
    ; Procname.Block {class_name= None; name= "blk"; mangled= "_blk"}
    ; Procname.Rust {c_name= qual; c_mangled= None; c_template_args= NoTemplate} ]


let oracle_exps =
  exps
  @ List.map (enum_all 3) ~f:(fun op -> Exp.UnOp (op, Exp.zero, None))
  @ [ Exp.BinOp (LAnd, Exp.zero, Exp.one)
    ; Exp.BinOp (MinusA (Some ILongLong), Exp.zero, Exp.one)
    ; Exp.BinOp (Mult None, Exp.zero, Exp.one)
    ; Exp.Var (Ident.create Ident.kfootprint 1)
    ; Exp.Var (Ident.create Ident.kprimed 2)
    ; Exp.Const (Cint (IntLit.of_string "18446744073709551615"))
    ; Exp.Lvar (Pvar.mk_callee (Mangled.from_string "c") pname_c)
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
  @ [ Exp.Lfield
        ( {exp= Exp.zero; is_implicit= false}
        , Fieldname.make
            ~captured_data:{capture_mode= ByValue; is_function_pointer= true}
            ~is_weak:true cpp_name "g"
        , ikind ) ]


let oracle_instrs =
  instrs
  @ List.map (enum_all 8) ~f:(fun k -> Sil.Prune (Exp.one, loc, true, k))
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
  let a = attributes in
  [ { a with
      is_bridge_method= true
    ; is_async= true
    ; is_closure_wrapper= true
    ; is_csharp_synchronized_method= true
    ; is_hack_wrapper= true
    ; is_java_synchronized_method= true
    ; is_objc_arc_on= true
    ; is_specialized= true
    ; is_static_ctor= true
    ; swift_captures_self_weakly= true
    ; python_args= ["a"; ""]
    ; is_abstract= true
    ; is_cpp_const_member_fun= true
    ; is_cpp_copy_assignment= true
    ; is_cpp_copy_ctor= true
    ; is_cpp_move_ctor= true
    ; is_cpp_deleted= true
    ; is_cpp_implicit= true
    ; is_defined= true
    ; is_no_return= true
    ; is_synthetic_method= true
    ; is_clang_variadic= true
    ; has_added_return_param= true
    ; is_ret_type_pod= true
    ; is_ret_constexpr= true
    ; reference_formals= [1; 2]
    ; sentinel_attr= Some (3, 0)
    ; block_as_arg_attributes=
        Some {passed_to= pname_cpp; passed_as_noescape_block= true; in_outer_block= false}
    ; access= Protected
    ; clang_method_kind= BLOCK
    ; formals= List.map oracle_typs ~f:(fun t -> (Mangled.from_string "p", t, []))
    ; captured=
        [ { CapturedVar.pvar
          ; typ= ikind
          ; capture_mode= ByReference
          ; captured_from= Some {loc; is_formal= Some pname_c}
          ; context_info= Some {is_checked_for_null= true; is_internal_pointer_of= None} } ]
    ; objc_accessor=
        Some
          (Objc_setter
             { name= Fieldname.make cpp_name "q"
             ; typ= ikind
             ; annot= [Annot.final]
             ; objc_property_attributes= [Strong] } )
    ; locals=
        [ { name= Mangled.from_string "m"
          ; typ= ikind
          ; modify_in_block= false
          ; is_constexpr= true
          ; is_declared_unused= true
          ; is_structured_binding= true
          ; has_cleanup_attribute= false
          ; tmp_id= None } ] } ]
  @ List.map (enum_all 4) ~f:(fun acc -> {a with access= acc})
  @ List.map (enum_all 6) ~f:(fun k -> {a with clang_method_kind= k})


let oracle_procdesc () =
  let p = Procdesc.from_proc_attributes (List.hd_exn oracle_attributes) in
  let start = Procdesc.create_node p loc Start_node [] in
  let nodes =
    List.map stmt_nodekinds ~f:(fun k -> Procdesc.create_node p loc (Stmt_node k) [])
    @ List.map (enum_all 7) ~f:(fun k ->
        Procdesc.create_node p loc (Prune_node (false, Ik_while, k)) [] )
    @ [ Procdesc.create_node p loc Join_node oracle_instrs
      ; Procdesc.create_node p loc (Skip_node "skip") []
      ; Procdesc.create_node p loc (Skip_node "") (List.init 3000 ~f:(fun _ -> List.hd_exn instrs))
      ]
  in
  let exit = Procdesc.create_node p loc Exit_node [] in
  Procdesc.Node.set_code_block_exit (List.hd_exn nodes) ~code_block_exit:(List.last_exn nodes) ;
  Procdesc.set_start_node p start ;
  Procdesc.set_exit_node p exit ;
  Procdesc.node_set_succs p start ~normal:nodes ~exn:[] ;
  List.iter nodes ~f:(fun n -> Procdesc.node_set_succs p n ~normal:[exit] ~exn:[exit]) ;
  p


let oracle () =
  let dump = Option.map (Sys.getenv "CAPTURE_TESTS_DUMP") ~f:(fun f -> Out_channel.create f) in
  let write col s =
    Option.iter dump ~f:(fun oc ->
        Out_channel.output_char oc (Char.of_int_exn col) ;
        let n = String.length s in
        List.iter [24; 16; 8; 0] ~f:(fun sh ->
            Out_channel.output_char oc (Char.of_int_exn ((n lsr sh) land 0xff)) ) ;
        Out_channel.output_string oc s )
  in
  List.iteri oracle_attributes ~f:(fun i a ->
      rt
        (Printf.sprintf "oracle attributes %d" i)
        ~encode:CaptureRow.encode_attributes ~decode:CaptureRow.decode_attributes ~equal:same a ;
      write 0 (CaptureRow.encode_attributes a) ) ;
  List.iter
    [oracle_procdesc (); procdesc ~detached:false; procdesc ~detached:true]
    ~f:(fun p ->
      rt "oracle cfg" ~encode:CaptureRow.encode_cfg ~decode:CaptureRow.decode_cfg
        ~equal:Procdesc.Capture.equal p ;
      write 1 (CaptureRow.encode_cfg p) ) ;
  rt "oracle callees" ~encode:CaptureRow.encode_callees ~decode:CaptureRow.decode_callees
    ~equal:same oracle_pnames ;
  write 2 (CaptureRow.encode_callees oracle_pnames) ;
  Option.iter dump ~f:Out_channel.close


(** {1 The per-procedure row} *)

let proc_rows () =
  let proc_equal (p : CaptureRow.proc) (q : CaptureRow.proc) =
    same p.attributes q.attributes && same p.callees q.callees
    && Option.equal Procdesc.Capture.equal p.cfg q.cfg
  in
  let procs : CaptureRow.proc list =
    [ { attributes= List.hd_exn oracle_attributes
      ; cfg= Some (oracle_procdesc ())
      ; callees= oracle_pnames }
    ; {attributes; cfg= Some (procdesc ~detached:true); callees= []}
    ; {attributes= ProcAttributes.default sf pname_c; cfg= None; callees= pnames} ]
  in
  List.iteri procs ~f:(fun i p ->
      rt
        (Printf.sprintf "procedure row %d" i)
        ~encode:CaptureRow.encode_proc ~decode:CaptureRow.decode_proc ~equal:proc_equal p ;
      check
        (Printf.sprintf "procedure row %d: attributes-only read" i)
        (same p.attributes (CaptureRow.decode_proc_attributes (CaptureRow.encode_proc p))) ) ;
  (* the per-procedure row shares one set of intern tables: smaller than the three rows *)
  let p = List.hd_exn procs in
  let three =
    String.length (CaptureRow.encode_attributes p.attributes)
    + String.length (CaptureRow.encode_cfg (Option.value_exn p.cfg))
    + String.length (CaptureRow.encode_callees p.callees)
  in
  check "procedure row smaller than its three rows"
    (String.length (CaptureRow.encode_proc p) < three) ;
  rejects "procedure row without attributes" ~decode:CaptureRow.decode_proc
    (len_field 4 (varint 1))
    ~rule:"required field 2 is missing" ;
  (* procs[2] has no CFG: a CFG field after the callees is out of order *)
  rejects "procedure row: cfg after callees" ~decode:CaptureRow.decode_proc
    (CaptureRow.encode_proc (List.nth_exn procs 2) ^ len_field 3 "")
    ~rule:"out of order"


let () =
  round_trips () ;
  proc_rows () ;
  oracle () ;
  rejections () ;
  evolution () ;
  Printf.printf "CaptureTests: %d checks, %d failures\n" !checks !failures ;
  if !failures > 0 then Stdlib.exit 1
