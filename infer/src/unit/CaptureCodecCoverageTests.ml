(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2
module F = Format

(** One value per constructor of the capture types, each round-tripped through both capture codecs
    (protobuf and Marshal) and compared structurally. Record fields are set to non-default values
    where the type allows it, so that a field the codec drops shows up as a difference.

    Drift guard: for each type, [select_*] matches its argument exhaustively, with no wildcard, and
    returns the field of a record of samples that has one field per constructor. A new constructor
    stops [select_*] from compiling; its new field then stops the record of samples and the
    [*_cases] list (whose pattern makes a missing field an error) from compiling. The test checks
    that each sample is selected by its own field, i.e. that it really is built with that
    constructor. *)

let same a b = Int.equal (Stdlib.compare a b) 0

let marshal_round_trip (v : 'a) : 'a = Marshal.from_string (Marshal.to_string v []) 0

(* ---------------------------------------------------------------- building blocks *)

let qual = QualifiedCppName.of_list

let source_file = SourceFile.invalid __FILE__

let loc =
  { Location.file= source_file
  ; line= 11
  ; col= 7
  ; macro_file_opt= Some (SourceFile.invalid "codec_coverage_macro.h")
  ; macro_line= 5 }


let quals =
  Typ.mk_type_quals ~is_const:true ~is_reference:true ~is_restrict:true ~is_volatile:true ()


let int_typ = Typ.mk ~quals (Tint IULongLong)

let ptr_typ = Typ.mk ~quals (Tptr (int_typ, Pk_rvalue_reference))

let template : Typ.template_spec_info =
  Template {mangled= Some "_Z3TplIiE"; args= [TType int_typ; TInt 3L; TNull; TNullPtr; TOpaque]}


let class_name : Typ.Name.t =
  CppClass {name= qual ["ns"; "Klass"]; template_spec_info= template; is_union= true}


let struct_typ = Typ.mk ~quals (Tstruct class_name)

let array_typ = Typ.mk_array ~quals ~length:(IntLit.of_int 10) ~stride:(IntLit.of_int 8) int_typ

let owner = Procname.from_string_c_fun "codec_coverage_owner"

let callee = Procname.from_string_c_fun "codec_coverage_callee"

let ident = Ident.create_with_stamp Ident.kprimed (Ident.string_to_name "codec") 42

let pvar = Pvar.mk ~is_syntactic:false (Mangled.mangled "local" "_Zlocal") owner

let global =
  Pvar.mk_global ~is_constexpr:true ~is_ice:true ~is_pod:false ~is_static_local:true
    ~is_static_global:true ~is_constant_array:true ~is_const:true ~translation_unit:source_file
    ~template_args:template
    (Mangled.mangled "global" "_Zglobal")


let fieldname =
  Fieldname.make
    ~captured_data:{capture_mode= ByReference; is_function_pointer= true}
    ~is_weak:true class_name "fld"


let annot : Annot.Item.t =
  [ { class_name= "Ann"
    ; parameters=
        [ { name= Some "p"
          ; value=
              Array
                [ Str "s"
                ; Bool true
                ; Enum {class_typ= int_typ; value= "E"}
                ; Class struct_typ
                ; Annot {class_name= "Inner"; parameters= [{name= None; value= Bool false}]} ] } ]
    } ]


let captured_var : CapturedVar.t =
  { pvar
  ; typ= ptr_typ
  ; capture_mode= ByReference
  ; captured_from= Some {loc; is_formal= Some owner}
  ; context_info= Some {is_checked_for_null= true; is_internal_pointer_of= Some int_typ} }


let call_flags : CallFlags.t =
  { cf_assign_last_arg= true
  ; cf_injected_destructor= true
  ; cf_interface= true
  ; cf_is_objc_block= true
  ; cf_is_objc_getter_setter= true
  ; cf_virtual= true
  ; cf_return_null_checked= true
  ; cf_caller_ret_annots= annot }


let int_const n = Exp.Const (Cint (IntLit.of_int n))

(** attributes with every field away from its default; [types] are spread over the formals, the
    locals and the return type *)
let attributes ?(proc_name = owner) ?(types = [int_typ]) () : ProcAttributes.t =
  let ret_type = List.last types |> Option.value ~default:int_typ in
  { (ProcAttributes.default source_file proc_name) with
    access= Protected
  ; captured= [captured_var]
  ; changed= true
  ; exceptions= ["java.lang.Exception"]
  ; formals=
      List.mapi types ~f:(fun i typ ->
          (Mangled.mangled (Printf.sprintf "arg%d" i) "_m", typ, annot) )
  ; const_formals= [0]
  ; reference_formals= [0]
  ; is_abstract= true
  ; is_bridge_method= true
  ; is_cpp_const_member_fun= true
  ; is_cpp_copy_assignment= true
  ; is_cpp_copy_ctor= true
  ; is_cpp_move_ctor= true
  ; is_static_ctor= true
  ; is_cpp_deleted= true
  ; is_cpp_implicit= true
  ; is_defined= true
  ; is_java_synchronized_method= true
  ; is_csharp_synchronized_method= true
  ; is_async= true
  ; is_closure_wrapper= true
  ; swift_captures_self_weakly= true
  ; is_hack_wrapper= true
  ; block_as_arg_attributes=
      Some {passed_to= callee; passed_as_noescape_block= true; in_outer_block= true}
  ; is_no_return= true
  ; is_objc_arc_on= true
  ; is_specialized= true
  ; is_synthetic_method= true
  ; is_clang_variadic= true
  ; hack_variadic_position= Some 1
  ; python_args= ["a"; "b"]
  ; sentinel_attr= Some (1, 2)
  ; clang_method_kind= OBJC_INSTANCE
  ; loc
  ; loc_instantiated= Some {loc with line= 99}
  ; locals=
      List.map types ~f:(fun typ ->
          { ProcAttributes.name= Mangled.mangled "v" "_v"
          ; typ
          ; modify_in_block= true
          ; is_constexpr= true
          ; is_declared_unused= true
          ; is_structured_binding= true
          ; has_cleanup_attribute= true
          ; tmp_id= Some ident } )
  ; objc_accessor=
      Some (Objc_getter (Struct.mk_field ~annot ~objc_property_attributes:[Copy] fieldname int_typ))
  ; ret_type
  ; ret_annots= annot
  ; has_added_return_param= true
  ; is_ret_type_pod= false
  ; is_ret_constexpr= true }


(** a procedure [start -> node -> exit] whose middle node has [kind] and [instrs], with exceptional
    edges, a code block exit and a weak topological order *)
let procdesc ?(kind = Procdesc.Node.Stmt_node (Call "codec")) ?(instrs = []) () =
  let pdesc = Procdesc.from_proc_attributes (attributes ()) in
  let start = Procdesc.create_node pdesc loc Start_node [] in
  let node = Procdesc.create_node pdesc loc kind instrs in
  let exit = Procdesc.create_node pdesc loc Exit_node [] in
  Procdesc.set_succs start ~normal:(Some [node]) ~exn:(Some [exit]) ;
  Procdesc.set_succs node ~normal:(Some [exit]) ~exn:(Some [exit]) ;
  Procdesc.Node.set_code_block_exit node ~code_block_exit:exit ;
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.init_wto pdesc ;
  pdesc


(* ---------------------------------------------------------------- codecs *)

type 'a codec = {codec: string; round_trips: 'a -> bool}

let marshal = {codec= "Marshal"; round_trips= (fun v -> same v (marshal_round_trip v))}

let attributes_codecs =
  [ { codec= "protobuf"
    ; round_trips= (fun a -> same a (ProcAttributes.of_protobuf (ProcAttributes.to_protobuf a))) }
  ; marshal ]


let procdesc_codecs =
  [ { codec= "protobuf"
    ; round_trips=
        (fun p -> Procdesc.equal_for_codec p (Procdesc.of_protobuf (Procdesc.to_protobuf p))) }
  ; {codec= "Marshal"; round_trips= (fun p -> Procdesc.equal_for_codec p (marshal_round_trip p))} ]


let procname_list_codecs =
  [ { codec= "protobuf"
    ; round_trips= (fun l -> same l (IRCodec.decode_procname_list (IRCodec.encode_procname_list l)))
    }
  ; marshal ]


(** the codecs, applied to a value after [embed] *)
let through ~what ~embed codecs =
  List.map codecs ~f:(fun {codec; round_trips} ->
      {codec= F.asprintf "%s inside %s" codec what; round_trips= (fun v -> round_trips (embed v))} )


(** every sample is selected by its own field, and round-trips through every codec *)
let check ~what ~select ~codecs cases =
  List.iter cases ~f:(fun (name, v) ->
      if not (phys_equal (select v) v) then
        assert_failure (F.asprintf "%s.%s: the sample is not built with %s" what name name) ;
      List.iter codecs ~f:(fun {codec; round_trips} ->
          match round_trips v with
          | true ->
              ()
          | false ->
              assert_failure (F.asprintf "%s.%s does not round-trip through %s" what name codec)
          | exception exn ->
              assert_failure (F.asprintf "%s.%s: %s raised %a" what name codec Exn.pp exn) ) )


let in_store_procdesc e = procdesc ~instrs:[Sil.Store {e1= Lvar pvar; typ= int_typ; e2= e; loc}] ()

let in_instr_procdesc instr = procdesc ~instrs:[instr] ()

let in_attributes_types typ = attributes ~types:[int_typ; typ] ()

let in_kind_procdesc kind = procdesc ~kind ~instrs:[Sil.Metadata (Abstract loc)] ()

(* ---------------------------------------------------------------- Exp.t *)

type exp_cases =
  { e_var: Exp.t
  ; e_un_op: Exp.t
  ; e_bin_op: Exp.t
  ; e_exn: Exp.t
  ; e_closure: Exp.t
  ; e_const: Exp.t
  ; e_cast: Exp.t
  ; e_lvar: Exp.t
  ; e_lfield: Exp.t
  ; e_lindex: Exp.t
  ; e_sizeof: Exp.t }

let select_exp c : Exp.t -> Exp.t = function
  | Var _ ->
      c.e_var
  | UnOp _ ->
      c.e_un_op
  | BinOp _ ->
      c.e_bin_op
  | Exn _ ->
      c.e_exn
  | Closure _ ->
      c.e_closure
  | Const _ ->
      c.e_const
  | Cast _ ->
      c.e_cast
  | Lvar _ ->
      c.e_lvar
  | Lfield _ ->
      c.e_lfield
  | Lindex _ ->
      c.e_lindex
  | Sizeof _ ->
      c.e_sizeof


let exp_samples =
  { e_var= Var ident
  ; e_un_op= UnOp (BNot, Var ident, Some int_typ)
  ; e_bin_op= BinOp (PlusA (Some IInt), Var ident, int_const 3)
  ; e_exn= Exn (Var ident)
  ; e_closure= Closure {name= callee; captured_vars= [(Var ident, captured_var)]}
  ; e_const= Const (Cstr "codec")
  ; e_cast= Cast (ptr_typ, Var ident)
  ; e_lvar= Lvar global
  ; e_lfield= Lfield ({exp= Var ident; is_implicit= true}, fieldname, struct_typ)
  ; e_lindex= Lindex (Lvar pvar, int_const 2)
  ; e_sizeof=
      Sizeof
        { typ= array_typ
        ; nbytes= Some 80
        ; dynamic_length= Some (Var ident)
        ; subtype= Subtype.subtypes_instof
        ; nullable= true } }


let exp_cases
    ({ e_var
     ; e_un_op
     ; e_bin_op
     ; e_exn
     ; e_closure
     ; e_const
     ; e_cast
     ; e_lvar
     ; e_lfield
     ; e_lindex
     ; e_sizeof }
     [@warning "@missing-record-field-pattern"] ) =
  [ ("Var", e_var)
  ; ("UnOp", e_un_op)
  ; ("BinOp", e_bin_op)
  ; ("Exn", e_exn)
  ; ("Closure", e_closure)
  ; ("Const", e_const)
  ; ("Cast", e_cast)
  ; ("Lvar", e_lvar)
  ; ("Lfield", e_lfield)
  ; ("Lindex", e_lindex)
  ; ("Sizeof", e_sizeof) ]


(* ---------------------------------------------------------------- Const.t *)

type const_cases =
  {c_int: Const.t; c_fun: Const.t; c_str: Const.t; c_float: Const.t; c_class: Const.t}

let select_const c : Const.t -> Const.t = function
  | Cint _ ->
      c.c_int
  | Cfun _ ->
      c.c_fun
  | Cstr _ ->
      c.c_str
  | Cfloat _ ->
      c.c_float
  | Cclass _ ->
      c.c_class


let const_samples =
  { c_int= Cint (IntLit.of_int64 (-7L))
  ; c_fun= Cfun callee
  ; c_str= Cstr "codec"
  ; c_float= Cfloat Float.nan
  ; c_class= Cclass (Ident.string_to_name "Klass") }


let const_cases ({c_int; c_fun; c_str; c_float; c_class} [@warning "@missing-record-field-pattern"])
    =
  [("Cint", c_int); ("Cfun", c_fun); ("Cstr", c_str); ("Cfloat", c_float); ("Cclass", c_class)]


(* ---------------------------------------------------------------- Sil.instr *)

type instr_cases =
  { i_load: Sil.instr
  ; i_store: Sil.instr
  ; i_prune: Sil.instr
  ; i_call: Sil.instr
  ; i_metadata: Sil.instr }

let select_instr c : Sil.instr -> Sil.instr = function
  | Load _ ->
      c.i_load
  | Store _ ->
      c.i_store
  | Prune _ ->
      c.i_prune
  | Call _ ->
      c.i_call
  | Metadata _ ->
      c.i_metadata


let instr_samples =
  { i_load= Load {id= ident; e= Lvar pvar; typ= int_typ; loc}
  ; i_store= Store {e1= Lvar global; typ= ptr_typ; e2= Var ident; loc}
  ; i_prune= Prune (BinOp (Ne, Var ident, int_const 0), loc, true, Ik_switch)
  ; i_call=
      Call
        ( (ident, int_typ)
        , Const (Cfun callee)
        , [(Var ident, int_typ); (Lvar pvar, ptr_typ)]
        , loc
        , call_flags )
  ; i_metadata= Metadata (TryEntry {try_id= 3; loc}) }


let instr_cases
    ({i_load; i_store; i_prune; i_call; i_metadata} [@warning "@missing-record-field-pattern"]) =
  [ ("Load", i_load)
  ; ("Store", i_store)
  ; ("Prune", i_prune)
  ; ("Call", i_call)
  ; ("Metadata", i_metadata) ]


(* ---------------------------------------------------------------- Sil.instr_metadata *)

type metadata_cases =
  { m_abstract: Sil.instr_metadata
  ; m_catch_entry: Sil.instr_metadata
  ; m_exit_scope: Sil.instr_metadata
  ; m_nullify: Sil.instr_metadata
  ; m_loop_back_edge: Sil.instr_metadata
  ; m_loop_entry: Sil.instr_metadata
  ; m_loop_exit: Sil.instr_metadata
  ; m_skip: Sil.instr_metadata
  ; m_try_entry: Sil.instr_metadata
  ; m_try_exit: Sil.instr_metadata
  ; m_variable_lifetime_begins: Sil.instr_metadata }

let select_metadata c : Sil.instr_metadata -> Sil.instr_metadata = function
  | Abstract _ ->
      c.m_abstract
  | CatchEntry _ ->
      c.m_catch_entry
  | ExitScope _ ->
      c.m_exit_scope
  | Nullify _ ->
      c.m_nullify
  | LoopBackEdge _ ->
      c.m_loop_back_edge
  | LoopEntry _ ->
      c.m_loop_entry
  | LoopExit _ ->
      c.m_loop_exit
  | Skip ->
      c.m_skip
  | TryEntry _ ->
      c.m_try_entry
  | TryExit _ ->
      c.m_try_exit
  | VariableLifetimeBegins _ ->
      c.m_variable_lifetime_begins


let metadata_samples : metadata_cases =
  { m_abstract= Abstract loc
  ; m_catch_entry= CatchEntry {try_id= 3; loc}
  ; m_exit_scope= ExitScope ([Var.of_id ident; Var.of_pvar pvar], loc)
  ; m_nullify= Nullify (pvar, loc)
  ; m_loop_back_edge= LoopBackEdge {header_id= 4}
  ; m_loop_entry= LoopEntry {header_id= 5}
  ; m_loop_exit= LoopExit {header_id= 6}
  ; m_skip= Skip
  ; m_try_entry= TryEntry {try_id= 7; loc}
  ; m_try_exit= TryExit {try_id= 8; loc}
  ; m_variable_lifetime_begins=
      VariableLifetimeBegins {pvar; typ= struct_typ; loc; is_cpp_structured_binding= true} }


let metadata_cases
    ({ m_abstract
     ; m_catch_entry
     ; m_exit_scope
     ; m_nullify
     ; m_loop_back_edge
     ; m_loop_entry
     ; m_loop_exit
     ; m_skip
     ; m_try_entry
     ; m_try_exit
     ; m_variable_lifetime_begins }
     [@warning "@missing-record-field-pattern"] ) =
  [ ("Abstract", m_abstract)
  ; ("CatchEntry", m_catch_entry)
  ; ("ExitScope", m_exit_scope)
  ; ("Nullify", m_nullify)
  ; ("LoopBackEdge", m_loop_back_edge)
  ; ("LoopEntry", m_loop_entry)
  ; ("LoopExit", m_loop_exit)
  ; ("Skip", m_skip)
  ; ("TryEntry", m_try_entry)
  ; ("TryExit", m_try_exit)
  ; ("VariableLifetimeBegins", m_variable_lifetime_begins) ]


(* ---------------------------------------------------------------- Typ.desc *)

type desc_cases =
  { d_tint: Typ.desc
  ; d_tfloat: Typ.desc
  ; d_tvoid: Typ.desc
  ; d_tfun: Typ.desc
  ; d_tptr: Typ.desc
  ; d_tstruct: Typ.desc
  ; d_tvar: Typ.desc
  ; d_tarray: Typ.desc }

let select_desc c : Typ.desc -> Typ.desc = function
  | Tint _ ->
      c.d_tint
  | Tfloat _ ->
      c.d_tfloat
  | Tvoid ->
      c.d_tvoid
  | Tfun _ ->
      c.d_tfun
  | Tptr _ ->
      c.d_tptr
  | Tstruct _ ->
      c.d_tstruct
  | TVar _ ->
      c.d_tvar
  | Tarray _ ->
      c.d_tarray


let desc_samples =
  { d_tint= Tint IU128
  ; d_tfloat= Tfloat FLongDouble
  ; d_tvoid= Tvoid
  ; d_tfun= Tfun (Some {params_type= [int_typ; ptr_typ]; return_type= struct_typ})
  ; d_tptr= Tptr (int_typ, Pk_objc_nonnull_block)
  ; d_tstruct= Tstruct class_name
  ; d_tvar= TVar "T"
  ; d_tarray= Tarray {elt= int_typ; length= Some (IntLit.of_int 10); stride= Some (IntLit.of_int 8)}
  }


let desc_cases
    ({d_tint; d_tfloat; d_tvoid; d_tfun; d_tptr; d_tstruct; d_tvar; d_tarray}
     [@warning "@missing-record-field-pattern"] ) =
  [ ("Tint", d_tint)
  ; ("Tfloat", d_tfloat)
  ; ("Tvoid", d_tvoid)
  ; ("Tfun", d_tfun)
  ; ("Tptr", d_tptr)
  ; ("Tstruct", d_tstruct)
  ; ("TVar", d_tvar)
  ; ("Tarray", d_tarray) ]


(* ---------------------------------------------------------------- Typ.Name.t *)

type name_cases =
  { n_c_struct: Typ.Name.t
  ; n_c_union: Typ.Name.t
  ; n_cpp_class: Typ.Name.t
  ; n_csharp_class: Typ.Name.t
  ; n_erlang_type: Typ.Name.t
  ; n_hack_class: Typ.Name.t
  ; n_java_class: Typ.Name.t
  ; n_objc_class: Typ.Name.t
  ; n_objc_protocol: Typ.Name.t
  ; n_python_class: Typ.Name.t
  ; n_swift_class: Typ.Name.t
  ; n_objc_block: Typ.Name.t
  ; n_c_function: Typ.Name.t
  ; n_swift_closure: Typ.Name.t }

let select_name c : Typ.Name.t -> Typ.Name.t = function
  | CStruct _ ->
      c.n_c_struct
  | CUnion _ ->
      c.n_c_union
  | CppClass _ ->
      c.n_cpp_class
  | CSharpClass _ ->
      c.n_csharp_class
  | ErlangType _ ->
      c.n_erlang_type
  | HackClass _ ->
      c.n_hack_class
  | JavaClass _ ->
      c.n_java_class
  | ObjcClass _ ->
      c.n_objc_class
  | ObjcProtocol _ ->
      c.n_objc_protocol
  | PythonClass _ ->
      c.n_python_class
  | SwiftClass _ ->
      c.n_swift_class
  | ObjcBlock _ ->
      c.n_objc_block
  | CFunction _ ->
      c.n_c_function
  | SwiftClosure _ ->
      c.n_swift_closure


let block_sig : Typ.objc_block_sig = {class_name= Some class_name; name= "blk"; mangled= "_blk"}

let c_function_sig : Typ.c_function_sig =
  {c_name= qual ["ns"; "fun"]; c_mangled= Some "_ZN2ns3funE"; c_template_args= template}


let name_samples : name_cases =
  { n_c_struct= CStruct (qual ["ns"; "S"])
  ; n_c_union= CUnion (qual ["ns"; "U"])
  ; n_cpp_class= class_name
  ; n_csharp_class= CSharpClass (CSharpClassName.make ~namespace:(Some "N.M") ~classname:"C")
  ; n_erlang_type= ErlangType (GenServerPid {module_name= Some "mod"})
  ; n_hack_class= HackClass (HackClassName.make ~namespace:"ns" "H")
  ; n_java_class= JavaClass (JavaClassName.make ~package:(Some "a.b") ~classname:"J$1")
  ; n_objc_class= ObjcClass (qual ["ObjcClass"])
  ; n_objc_protocol= ObjcProtocol (qual ["ObjcProtocol"])
  ; n_python_class= PythonClass (ClassInstance {module_name= "mod"; class_name= "Cls"})
  ; n_swift_class=
      SwiftClass (SwiftClassName.of_string ~plain_name:"P" ~args:[SwiftClassName.of_string "A"] "S")
  ; n_objc_block= ObjcBlock block_sig
  ; n_c_function= CFunction c_function_sig
  ; n_swift_closure= SwiftClosure (Mangled.mangled "closure" "_closure") }


let name_cases
    ({ n_c_struct
     ; n_c_union
     ; n_cpp_class
     ; n_csharp_class
     ; n_erlang_type
     ; n_hack_class
     ; n_java_class
     ; n_objc_class
     ; n_objc_protocol
     ; n_python_class
     ; n_swift_class
     ; n_objc_block
     ; n_c_function
     ; n_swift_closure }
     [@warning "@missing-record-field-pattern"] ) =
  [ ("CStruct", n_c_struct)
  ; ("CUnion", n_c_union)
  ; ("CppClass", n_cpp_class)
  ; ("CSharpClass", n_csharp_class)
  ; ("ErlangType", n_erlang_type)
  ; ("HackClass", n_hack_class)
  ; ("JavaClass", n_java_class)
  ; ("ObjcClass", n_objc_class)
  ; ("ObjcProtocol", n_objc_protocol)
  ; ("PythonClass", n_python_class)
  ; ("SwiftClass", n_swift_class)
  ; ("ObjcBlock", n_objc_block)
  ; ("CFunction", n_c_function)
  ; ("SwiftClosure", n_swift_closure) ]


(* ---------------------------------------------------------------- Procname.t *)

type procname_cases =
  { p_block: Procname.t
  ; p_c: Procname.t
  ; p_csharp: Procname.t
  ; p_erlang: Procname.t
  ; p_hack: Procname.t
  ; p_java: Procname.t
  ; p_objc_cpp: Procname.t
  ; p_python: Procname.t
  ; p_rust: Procname.t
  ; p_swift: Procname.t }

let select_procname c : Procname.t -> Procname.t = function
  | Block _ ->
      c.p_block
  | C _ ->
      c.p_c
  | CSharp _ ->
      c.p_csharp
  | Erlang _ ->
      c.p_erlang
  | Hack _ ->
      c.p_hack
  | Java _ ->
      c.p_java
  | ObjC_Cpp _ ->
      c.p_objc_cpp
  | Python _ ->
      c.p_python
  | Rust _ ->
      c.p_rust
  | Swift _ ->
      c.p_swift


let procname_samples =
  { p_block= Block block_sig
  ; p_c= C c_function_sig
  ; p_csharp=
      (* C# procedure names take C# types only *)
      Procname.make_csharp ~class_name:name_samples.n_csharp_class
        ~return_type:(Some (Typ.mk (Tint IInt)))
        ~method_name:"M"
        ~parameters:[Typ.mk (Tint IInt); Typ.mk_ptr (Typ.mk_struct name_samples.n_csharp_class)]
        ~kind:Static
  ; p_erlang= Procname.make_erlang ~module_name:"mod" ~function_name:"fn" ~arity:2
  ; p_hack=
      Procname.make_hack
        ~class_name:(Some (HackClassName.make ~namespace:"ns" "H"))
        ~function_name:"fn" ~arity:(Some 3)
  ; p_java=
      (* Java procedure names take Java types only *)
      Procname.make_java ~class_name:name_samples.n_java_class
        ~return_type:(Some (Typ.mk_ptr (Typ.mk_struct name_samples.n_java_class)))
        ~method_name:"m"
        ~parameters:[Typ.mk (Tint IInt); Typ.mk_ptr (Typ.mk_struct name_samples.n_java_class)]
        ~kind:Static
  ; p_objc_cpp=
      ObjC_Cpp
        (Procname.ObjC_Cpp.make class_name "Klass" (CPPConstructor (Some "_ZN2ns5KlassC1Ev"))
           template [Some class_name; None] )
  ; p_python=
      Procname.make_python
        ~module_name:(ModuleAttribute {module_name= "mod"; attr_name= "attr"})
        ~function_name:"fn"
  ; p_rust= Rust {c_function_sig with c_name= qual ["krate"; "fun"]}
  ; p_swift= Swift (SwiftProcname.mk_class_method class_name (Mangled.mangled "method" "_method"))
  }


let procname_cases
    ({p_block; p_c; p_csharp; p_erlang; p_hack; p_java; p_objc_cpp; p_python; p_rust; p_swift}
     [@warning "@missing-record-field-pattern"] ) =
  [ ("Block", p_block)
  ; ("C", p_c)
  ; ("CSharp", p_csharp)
  ; ("Erlang", p_erlang)
  ; ("Hack", p_hack)
  ; ("Java", p_java)
  ; ("ObjC_Cpp", p_objc_cpp)
  ; ("Python", p_python)
  ; ("Rust", p_rust)
  ; ("Swift", p_swift) ]


(* ------------------------------------------------------- Procdesc.Node.nodekind *)

type nodekind_cases =
  { k_start_node: Procdesc.Node.nodekind
  ; k_exit_node: Procdesc.Node.nodekind
  ; k_stmt_node: Procdesc.Node.nodekind
  ; k_join_node: Procdesc.Node.nodekind
  ; k_prune_node: Procdesc.Node.nodekind
  ; k_skip_node: Procdesc.Node.nodekind }

let select_nodekind c : Procdesc.Node.nodekind -> Procdesc.Node.nodekind = function
  | Start_node ->
      c.k_start_node
  | Exit_node ->
      c.k_exit_node
  | Stmt_node _ ->
      c.k_stmt_node
  | Join_node ->
      c.k_join_node
  | Prune_node _ ->
      c.k_prune_node
  | Skip_node _ ->
      c.k_skip_node


let nodekind_samples : nodekind_cases =
  { k_start_node= Start_node
  ; k_exit_node= Exit_node
  ; k_stmt_node= Stmt_node (Call "codec")
  ; k_join_node= Join_node
  ; k_prune_node= Prune_node (true, Ik_land_lor, PruneNodeKind_InBound)
  ; k_skip_node= Skip_node "skip" }


let nodekind_cases
    ({k_start_node; k_exit_node; k_stmt_node; k_join_node; k_prune_node; k_skip_node}
     [@warning "@missing-record-field-pattern"] ) =
  [ ("Start_node", k_start_node)
  ; ("Exit_node", k_exit_node)
  ; ("Stmt_node", k_stmt_node)
  ; ("Join_node", k_join_node)
  ; ("Prune_node", k_prune_node)
  ; ("Skip_node", k_skip_node) ]


(* ------------------------------------------------------- Procdesc.Node.stmt_nodekind *)

type stmt_cases =
  { s_assertion_failure: Procdesc.Node.stmt_nodekind
  ; s_atomic_compare_exchange_branch: Procdesc.Node.stmt_nodekind
  ; s_atomic_expr: Procdesc.Node.stmt_nodekind
  ; s_between_join_and_exit: Procdesc.Node.stmt_nodekind
  ; s_binary_conditional_stmt_init: Procdesc.Node.stmt_nodekind
  ; s_binary_operator_stmt: Procdesc.Node.stmt_nodekind
  ; s_call: Procdesc.Node.stmt_nodekind
  ; s_call_objc_new: Procdesc.Node.stmt_nodekind
  ; s_case_stmt: Procdesc.Node.stmt_nodekind
  ; s_class_cast_exception: Procdesc.Node.stmt_nodekind
  ; s_compound_stmt: Procdesc.Node.stmt_nodekind
  ; s_conditional_stmt_branch: Procdesc.Node.stmt_nodekind
  ; s_constructor_init: Procdesc.Node.stmt_nodekind
  ; s_cxx_dynamic_cast: Procdesc.Node.stmt_nodekind
  ; s_cxx_new_expr: Procdesc.Node.stmt_nodekind
  ; s_cxx_std_initializer_list_expr: Procdesc.Node.stmt_nodekind
  ; s_cxx_temporary_marker_set: Procdesc.Node.stmt_nodekind
  ; s_cxx_try: Procdesc.Node.stmt_nodekind
  ; s_cxx_typeid_expr: Procdesc.Node.stmt_nodekind
  ; s_decl_stmt: Procdesc.Node.stmt_nodekind
  ; s_define_body: Procdesc.Node.stmt_nodekind
  ; s_destruction: Procdesc.Node.stmt_nodekind
  ; s_erlang: Procdesc.Node.stmt_nodekind
  ; s_exception_handler: Procdesc.Node.stmt_nodekind
  ; s_exceptions_sink: Procdesc.Node.stmt_nodekind
  ; s_expr_with_cleanups: Procdesc.Node.stmt_nodekind
  ; s_finally_branch: Procdesc.Node.stmt_nodekind
  ; s_gcc_asm_stmt: Procdesc.Node.stmt_nodekind
  ; s_generic_selection_expr: Procdesc.Node.stmt_nodekind
  ; s_if_stmt_branch: Procdesc.Node.stmt_nodekind
  ; s_initialize_dynamic_array_length: Procdesc.Node.stmt_nodekind
  ; s_init_list_exp: Procdesc.Node.stmt_nodekind
  ; s_loop_body: Procdesc.Node.stmt_nodekind
  ; s_loop_iter_incr: Procdesc.Node.stmt_nodekind
  ; s_loop_iter_init: Procdesc.Node.stmt_nodekind
  ; s_message_call: Procdesc.Node.stmt_nodekind
  ; s_method_body: Procdesc.Node.stmt_nodekind
  ; s_monitor_enter: Procdesc.Node.stmt_nodekind
  ; s_monitor_exit: Procdesc.Node.stmt_nodekind
  ; s_objc_cpp_throw: Procdesc.Node.stmt_nodekind
  ; s_objc_indirect_copy_restore_expr: Procdesc.Node.stmt_nodekind
  ; s_out_of_bound: Procdesc.Node.stmt_nodekind
  ; s_return_stmt: Procdesc.Node.stmt_nodekind
  ; s_scope: Procdesc.Node.stmt_nodekind
  ; s_skip: Procdesc.Node.stmt_nodekind
  ; s_switch_stmt: Procdesc.Node.stmt_nodekind
  ; s_this_not_null: Procdesc.Node.stmt_nodekind
  ; s_throw: Procdesc.Node.stmt_nodekind
  ; s_throw_npe: Procdesc.Node.stmt_nodekind
  ; s_unary_operator: Procdesc.Node.stmt_nodekind }

let select_stmt c : Procdesc.Node.stmt_nodekind -> Procdesc.Node.stmt_nodekind = function
  | AssertionFailure ->
      c.s_assertion_failure
  | AtomicCompareExchangeBranch ->
      c.s_atomic_compare_exchange_branch
  | AtomicExpr ->
      c.s_atomic_expr
  | BetweenJoinAndExit ->
      c.s_between_join_and_exit
  | BinaryConditionalStmtInit ->
      c.s_binary_conditional_stmt_init
  | BinaryOperatorStmt _ ->
      c.s_binary_operator_stmt
  | Call _ ->
      c.s_call
  | CallObjCNew ->
      c.s_call_objc_new
  | CaseStmt ->
      c.s_case_stmt
  | ClassCastException ->
      c.s_class_cast_exception
  | CompoundStmt ->
      c.s_compound_stmt
  | ConditionalStmtBranch ->
      c.s_conditional_stmt_branch
  | ConstructorInit ->
      c.s_constructor_init
  | CXXDynamicCast ->
      c.s_cxx_dynamic_cast
  | CXXNewExpr ->
      c.s_cxx_new_expr
  | CXXStdInitializerListExpr ->
      c.s_cxx_std_initializer_list_expr
  | CXXTemporaryMarkerSet ->
      c.s_cxx_temporary_marker_set
  | CXXTry ->
      c.s_cxx_try
  | CXXTypeidExpr ->
      c.s_cxx_typeid_expr
  | DeclStmt ->
      c.s_decl_stmt
  | DefineBody ->
      c.s_define_body
  | Destruction _ ->
      c.s_destruction
  | Erlang ->
      c.s_erlang
  | ExceptionHandler ->
      c.s_exception_handler
  | ExceptionsSink ->
      c.s_exceptions_sink
  | ExprWithCleanups ->
      c.s_expr_with_cleanups
  | FinallyBranch ->
      c.s_finally_branch
  | GCCAsmStmt ->
      c.s_gcc_asm_stmt
  | GenericSelectionExpr ->
      c.s_generic_selection_expr
  | IfStmtBranch ->
      c.s_if_stmt_branch
  | InitializeDynamicArrayLength ->
      c.s_initialize_dynamic_array_length
  | InitListExp ->
      c.s_init_list_exp
  | LoopBody ->
      c.s_loop_body
  | LoopIterIncr ->
      c.s_loop_iter_incr
  | LoopIterInit ->
      c.s_loop_iter_init
  | MessageCall _ ->
      c.s_message_call
  | MethodBody ->
      c.s_method_body
  | MonitorEnter ->
      c.s_monitor_enter
  | MonitorExit ->
      c.s_monitor_exit
  | ObjCCPPThrow ->
      c.s_objc_cpp_throw
  | ObjCIndirectCopyRestoreExpr ->
      c.s_objc_indirect_copy_restore_expr
  | OutOfBound ->
      c.s_out_of_bound
  | ReturnStmt ->
      c.s_return_stmt
  | Scope _ ->
      c.s_scope
  | Skip ->
      c.s_skip
  | SwitchStmt ->
      c.s_switch_stmt
  | ThisNotNull ->
      c.s_this_not_null
  | Throw ->
      c.s_throw
  | ThrowNPE ->
      c.s_throw_npe
  | UnaryOperator ->
      c.s_unary_operator


let stmt_samples : stmt_cases =
  { s_assertion_failure= AssertionFailure
  ; s_atomic_compare_exchange_branch= AtomicCompareExchangeBranch
  ; s_atomic_expr= AtomicExpr
  ; s_between_join_and_exit= BetweenJoinAndExit
  ; s_binary_conditional_stmt_init= BinaryConditionalStmtInit
  ; s_binary_operator_stmt= BinaryOperatorStmt "Assign"
  ; s_call= Call "codec"
  ; s_call_objc_new= CallObjCNew
  ; s_case_stmt= CaseStmt
  ; s_class_cast_exception= ClassCastException
  ; s_compound_stmt= CompoundStmt
  ; s_conditional_stmt_branch= ConditionalStmtBranch
  ; s_constructor_init= ConstructorInit
  ; s_cxx_dynamic_cast= CXXDynamicCast
  ; s_cxx_new_expr= CXXNewExpr
  ; s_cxx_std_initializer_list_expr= CXXStdInitializerListExpr
  ; s_cxx_temporary_marker_set= CXXTemporaryMarkerSet
  ; s_cxx_try= CXXTry
  ; s_cxx_typeid_expr= CXXTypeidExpr
  ; s_decl_stmt= DeclStmt
  ; s_define_body= DefineBody
  ; s_destruction= Destruction DestrTemporariesCleanup
  ; s_erlang= Erlang
  ; s_exception_handler= ExceptionHandler
  ; s_exceptions_sink= ExceptionsSink
  ; s_expr_with_cleanups= ExprWithCleanups
  ; s_finally_branch= FinallyBranch
  ; s_gcc_asm_stmt= GCCAsmStmt
  ; s_generic_selection_expr= GenericSelectionExpr
  ; s_if_stmt_branch= IfStmtBranch
  ; s_initialize_dynamic_array_length= InitializeDynamicArrayLength
  ; s_init_list_exp= InitListExp
  ; s_loop_body= LoopBody
  ; s_loop_iter_incr= LoopIterIncr
  ; s_loop_iter_init= LoopIterInit
  ; s_message_call= MessageCall "selector:"
  ; s_method_body= MethodBody
  ; s_monitor_enter= MonitorEnter
  ; s_monitor_exit= MonitorExit
  ; s_objc_cpp_throw= ObjCCPPThrow
  ; s_objc_indirect_copy_restore_expr= ObjCIndirectCopyRestoreExpr
  ; s_out_of_bound= OutOfBound
  ; s_return_stmt= ReturnStmt
  ; s_scope= Scope "scope"
  ; s_skip= Skip
  ; s_switch_stmt= SwitchStmt
  ; s_this_not_null= ThisNotNull
  ; s_throw= Throw
  ; s_throw_npe= ThrowNPE
  ; s_unary_operator= UnaryOperator }


let stmt_cases
    ({ s_assertion_failure
     ; s_atomic_compare_exchange_branch
     ; s_atomic_expr
     ; s_between_join_and_exit
     ; s_binary_conditional_stmt_init
     ; s_binary_operator_stmt
     ; s_call
     ; s_call_objc_new
     ; s_case_stmt
     ; s_class_cast_exception
     ; s_compound_stmt
     ; s_conditional_stmt_branch
     ; s_constructor_init
     ; s_cxx_dynamic_cast
     ; s_cxx_new_expr
     ; s_cxx_std_initializer_list_expr
     ; s_cxx_temporary_marker_set
     ; s_cxx_try
     ; s_cxx_typeid_expr
     ; s_decl_stmt
     ; s_define_body
     ; s_destruction
     ; s_erlang
     ; s_exception_handler
     ; s_exceptions_sink
     ; s_expr_with_cleanups
     ; s_finally_branch
     ; s_gcc_asm_stmt
     ; s_generic_selection_expr
     ; s_if_stmt_branch
     ; s_initialize_dynamic_array_length
     ; s_init_list_exp
     ; s_loop_body
     ; s_loop_iter_incr
     ; s_loop_iter_init
     ; s_message_call
     ; s_method_body
     ; s_monitor_enter
     ; s_monitor_exit
     ; s_objc_cpp_throw
     ; s_objc_indirect_copy_restore_expr
     ; s_out_of_bound
     ; s_return_stmt
     ; s_scope
     ; s_skip
     ; s_switch_stmt
     ; s_this_not_null
     ; s_throw
     ; s_throw_npe
     ; s_unary_operator }
     [@warning "@missing-record-field-pattern"] ) =
  [ ("AssertionFailure", s_assertion_failure)
  ; ("AtomicCompareExchangeBranch", s_atomic_compare_exchange_branch)
  ; ("AtomicExpr", s_atomic_expr)
  ; ("BetweenJoinAndExit", s_between_join_and_exit)
  ; ("BinaryConditionalStmtInit", s_binary_conditional_stmt_init)
  ; ("BinaryOperatorStmt", s_binary_operator_stmt)
  ; ("Call", s_call)
  ; ("CallObjCNew", s_call_objc_new)
  ; ("CaseStmt", s_case_stmt)
  ; ("ClassCastException", s_class_cast_exception)
  ; ("CompoundStmt", s_compound_stmt)
  ; ("ConditionalStmtBranch", s_conditional_stmt_branch)
  ; ("ConstructorInit", s_constructor_init)
  ; ("CXXDynamicCast", s_cxx_dynamic_cast)
  ; ("CXXNewExpr", s_cxx_new_expr)
  ; ("CXXStdInitializerListExpr", s_cxx_std_initializer_list_expr)
  ; ("CXXTemporaryMarkerSet", s_cxx_temporary_marker_set)
  ; ("CXXTry", s_cxx_try)
  ; ("CXXTypeidExpr", s_cxx_typeid_expr)
  ; ("DeclStmt", s_decl_stmt)
  ; ("DefineBody", s_define_body)
  ; ("Destruction", s_destruction)
  ; ("Erlang", s_erlang)
  ; ("ExceptionHandler", s_exception_handler)
  ; ("ExceptionsSink", s_exceptions_sink)
  ; ("ExprWithCleanups", s_expr_with_cleanups)
  ; ("FinallyBranch", s_finally_branch)
  ; ("GCCAsmStmt", s_gcc_asm_stmt)
  ; ("GenericSelectionExpr", s_generic_selection_expr)
  ; ("IfStmtBranch", s_if_stmt_branch)
  ; ("InitializeDynamicArrayLength", s_initialize_dynamic_array_length)
  ; ("InitListExp", s_init_list_exp)
  ; ("LoopBody", s_loop_body)
  ; ("LoopIterIncr", s_loop_iter_incr)
  ; ("LoopIterInit", s_loop_iter_init)
  ; ("MessageCall", s_message_call)
  ; ("MethodBody", s_method_body)
  ; ("MonitorEnter", s_monitor_enter)
  ; ("MonitorExit", s_monitor_exit)
  ; ("ObjCCPPThrow", s_objc_cpp_throw)
  ; ("ObjCIndirectCopyRestoreExpr", s_objc_indirect_copy_restore_expr)
  ; ("OutOfBound", s_out_of_bound)
  ; ("ReturnStmt", s_return_stmt)
  ; ("Scope", s_scope)
  ; ("Skip", s_skip)
  ; ("SwitchStmt", s_switch_stmt)
  ; ("ThisNotNull", s_this_not_null)
  ; ("Throw", s_throw)
  ; ("ThrowNPE", s_throw_npe)
  ; ("UnaryOperator", s_unary_operator) ]


(* ------------------------------------------------------- Procdesc.Node.destruction_kind *)

type destruction_cases =
  { dk_break_stmt: Procdesc.Node.destruction_kind
  ; dk_continue_stmt: Procdesc.Node.destruction_kind
  ; dk_fields: Procdesc.Node.destruction_kind
  ; dk_goto_stmt: Procdesc.Node.destruction_kind
  ; dk_return_stmt: Procdesc.Node.destruction_kind
  ; dk_scope: Procdesc.Node.destruction_kind
  ; dk_temporaries_cleanup: Procdesc.Node.destruction_kind
  ; dk_virtual_base: Procdesc.Node.destruction_kind }

let select_destruction c : Procdesc.Node.destruction_kind -> Procdesc.Node.destruction_kind =
  function
  | DestrBreakStmt ->
      c.dk_break_stmt
  | DestrContinueStmt ->
      c.dk_continue_stmt
  | DestrFields ->
      c.dk_fields
  | DestrGotoStmt ->
      c.dk_goto_stmt
  | DestrReturnStmt ->
      c.dk_return_stmt
  | DestrScope ->
      c.dk_scope
  | DestrTemporariesCleanup ->
      c.dk_temporaries_cleanup
  | DestrVirtualBase ->
      c.dk_virtual_base


let destruction_samples : destruction_cases =
  { dk_break_stmt= DestrBreakStmt
  ; dk_continue_stmt= DestrContinueStmt
  ; dk_fields= DestrFields
  ; dk_goto_stmt= DestrGotoStmt
  ; dk_return_stmt= DestrReturnStmt
  ; dk_scope= DestrScope
  ; dk_temporaries_cleanup= DestrTemporariesCleanup
  ; dk_virtual_base= DestrVirtualBase }


let destruction_cases
    ({ dk_break_stmt
     ; dk_continue_stmt
     ; dk_fields
     ; dk_goto_stmt
     ; dk_return_stmt
     ; dk_scope
     ; dk_temporaries_cleanup
     ; dk_virtual_base }
     [@warning "@missing-record-field-pattern"] ) =
  [ ("DestrBreakStmt", dk_break_stmt)
  ; ("DestrContinueStmt", dk_continue_stmt)
  ; ("DestrFields", dk_fields)
  ; ("DestrGotoStmt", dk_goto_stmt)
  ; ("DestrReturnStmt", dk_return_stmt)
  ; ("DestrScope", dk_scope)
  ; ("DestrTemporariesCleanup", dk_temporaries_cleanup)
  ; ("DestrVirtualBase", dk_virtual_base) ]


(* ------------------------------------------------------- Procdesc.Node.prune_node_kind *)

type prune_cases =
  { pk_exception_handler: Procdesc.Node.prune_node_kind
  ; pk_false_branch: Procdesc.Node.prune_node_kind
  ; pk_in_bound: Procdesc.Node.prune_node_kind
  ; pk_is_instance: Procdesc.Node.prune_node_kind
  ; pk_method_body: Procdesc.Node.prune_node_kind
  ; pk_not_null: Procdesc.Node.prune_node_kind
  ; pk_true_branch: Procdesc.Node.prune_node_kind }

let select_prune c : Procdesc.Node.prune_node_kind -> Procdesc.Node.prune_node_kind = function
  | PruneNodeKind_ExceptionHandler ->
      c.pk_exception_handler
  | PruneNodeKind_FalseBranch ->
      c.pk_false_branch
  | PruneNodeKind_InBound ->
      c.pk_in_bound
  | PruneNodeKind_IsInstance ->
      c.pk_is_instance
  | PruneNodeKind_MethodBody ->
      c.pk_method_body
  | PruneNodeKind_NotNull ->
      c.pk_not_null
  | PruneNodeKind_TrueBranch ->
      c.pk_true_branch


let prune_samples : prune_cases =
  { pk_exception_handler= PruneNodeKind_ExceptionHandler
  ; pk_false_branch= PruneNodeKind_FalseBranch
  ; pk_in_bound= PruneNodeKind_InBound
  ; pk_is_instance= PruneNodeKind_IsInstance
  ; pk_method_body= PruneNodeKind_MethodBody
  ; pk_not_null= PruneNodeKind_NotNull
  ; pk_true_branch= PruneNodeKind_TrueBranch }


let prune_cases
    ({ pk_exception_handler
     ; pk_false_branch
     ; pk_in_bound
     ; pk_is_instance
     ; pk_method_body
     ; pk_not_null
     ; pk_true_branch }
     [@warning "@missing-record-field-pattern"] ) =
  [ ("PruneNodeKind_ExceptionHandler", pk_exception_handler)
  ; ("PruneNodeKind_FalseBranch", pk_false_branch)
  ; ("PruneNodeKind_InBound", pk_in_bound)
  ; ("PruneNodeKind_IsInstance", pk_is_instance)
  ; ("PruneNodeKind_MethodBody", pk_method_body)
  ; ("PruneNodeKind_NotNull", pk_not_null)
  ; ("PruneNodeKind_TrueBranch", pk_true_branch) ]


(* ---------------------------------------------------------------- tests *)

let exp_round_trip _ =
  check ~what:"Exp" ~select:(select_exp exp_samples)
    ~codecs:(through ~what:"a procdesc" ~embed:in_store_procdesc procdesc_codecs @ [marshal])
    (exp_cases exp_samples)


let const_round_trip _ =
  check ~what:"Const" ~select:(select_const const_samples)
    ~codecs:
      ( through ~what:"a procdesc" ~embed:(fun c -> in_store_procdesc (Exp.Const c)) procdesc_codecs
      @ [marshal] )
    (const_cases const_samples)


let instr_round_trip _ =
  check ~what:"Sil.instr" ~select:(select_instr instr_samples)
    ~codecs:(through ~what:"a procdesc" ~embed:in_instr_procdesc procdesc_codecs @ [marshal])
    (instr_cases instr_samples)


let metadata_round_trip _ =
  check ~what:"Sil.instr_metadata"
    ~select:(select_metadata metadata_samples)
    ~codecs:
      ( through ~what:"a procdesc"
          ~embed:(fun m -> in_instr_procdesc (Sil.Metadata m))
          procdesc_codecs
      @ [marshal] )
    (metadata_cases metadata_samples)


let desc_round_trip _ =
  let typ desc = Typ.mk ~quals desc in
  check ~what:"Typ.desc" ~select:(select_desc desc_samples)
    ~codecs:
      ( through ~what:"attributes"
          ~embed:(fun desc -> in_attributes_types (typ desc))
          attributes_codecs
      @ through ~what:"a type" ~embed:typ [marshal] )
    (desc_cases desc_samples)


let name_round_trip _ =
  check ~what:"Typ.Name" ~select:(select_name name_samples)
    ~codecs:
      ( through ~what:"attributes"
          ~embed:(fun name -> in_attributes_types (Typ.mk ~quals (Tstruct name)))
          attributes_codecs
      @ [marshal] )
    (name_cases name_samples)


let procname_round_trip _ =
  check ~what:"Procname"
    ~select:(select_procname procname_samples)
    ~codecs:
      ( through ~what:"attributes"
          ~embed:(fun proc_name -> attributes ~proc_name ())
          attributes_codecs
      @ through ~what:"a procedure name list"
          ~embed:(fun proc_name -> [proc_name; callee; proc_name])
          procname_list_codecs
      @ [marshal] )
    (procname_cases procname_samples)


let nodekind_round_trip _ =
  check ~what:"Procdesc.Node.nodekind"
    ~select:(select_nodekind nodekind_samples)
    ~codecs:(through ~what:"a procdesc" ~embed:in_kind_procdesc procdesc_codecs @ [marshal])
    (nodekind_cases nodekind_samples)


let stmt_round_trip _ =
  check ~what:"Procdesc.Node.stmt_nodekind" ~select:(select_stmt stmt_samples)
    ~codecs:
      ( through ~what:"a procdesc" ~embed:(fun s -> in_kind_procdesc (Stmt_node s)) procdesc_codecs
      @ [marshal] )
    (stmt_cases stmt_samples)


let destruction_round_trip _ =
  check ~what:"Procdesc.Node.destruction_kind"
    ~select:(select_destruction destruction_samples)
    ~codecs:
      ( through ~what:"a procdesc"
          ~embed:(fun d -> in_kind_procdesc (Stmt_node (Destruction d)))
          procdesc_codecs
      @ [marshal] )
    (destruction_cases destruction_samples)


let prune_round_trip _ =
  check ~what:"Procdesc.Node.prune_node_kind" ~select:(select_prune prune_samples)
    ~codecs:
      ( through ~what:"a procdesc"
          ~embed:(fun pk -> in_kind_procdesc (Prune_node (false, Ik_while, pk)))
          procdesc_codecs
      @ [marshal] )
    (prune_cases prune_samples)


let tests =
  "capture_codec_coverage_tests"
  >::: [ "exp_round_trip" >:: exp_round_trip
       ; "const_round_trip" >:: const_round_trip
       ; "instr_round_trip" >:: instr_round_trip
       ; "metadata_round_trip" >:: metadata_round_trip
       ; "desc_round_trip" >:: desc_round_trip
       ; "name_round_trip" >:: name_round_trip
       ; "procname_round_trip" >:: procname_round_trip
       ; "nodekind_round_trip" >:: nodekind_round_trip
       ; "stmt_round_trip" >:: stmt_round_trip
       ; "destruction_round_trip" >:: destruction_round_trip
       ; "prune_round_trip" >:: prune_round_trip ]
