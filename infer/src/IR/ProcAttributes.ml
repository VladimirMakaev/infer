(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(** Attributes of a procedure. *)

open! IStd
module F = Format

(** Visibility modifiers. *)
type access = Default | Public | Private | Protected [@@deriving compare, equal]

let string_of_access = function
  | Default ->
      "Default"
  | Public ->
      "Public"
  | Private ->
      "Private"
  | Protected ->
      "Protected"


(** Type for ObjC accessors *)
type objc_accessor_type = Objc_getter of Struct.field | Objc_setter of Struct.field
[@@deriving compare, equal]

let kind_of_objc_accessor_type accessor =
  match accessor with Objc_getter _ -> "getter" | Objc_setter _ -> "setter"


let pp_objc_accessor_type fmt objc_accessor_type =
  let field = match objc_accessor_type with Objc_getter field | Objc_setter field -> field in
  F.fprintf fmt "%s<%a:%a@,[%a]>"
    (kind_of_objc_accessor_type objc_accessor_type)
    Fieldname.pp field.name (Typ.pp Pp.text) field.typ
    (Pp.semicolon_seq ~print_env:Pp.text_break Annot.pp)
    field.annot


type var_data =
  { name: Mangled.t
  ; typ: Typ.t
  ; modify_in_block: bool
  ; is_constexpr: bool
  ; is_declared_unused: bool
  ; is_structured_binding: bool
  ; has_cleanup_attribute: bool
  ; tmp_id: Ident.t option }
[@@deriving compare]

let default_var_data pvar typ =
  { name= Pvar.get_name pvar
  ; typ
  ; modify_in_block= false
  ; is_constexpr= false
  ; is_declared_unused= false
  ; is_structured_binding= false
  ; has_cleanup_attribute= false
  ; tmp_id= Pvar.get_tmp_id pvar }


let pp_var_data fmt
    {name; typ; modify_in_block; is_declared_unused; is_structured_binding; has_cleanup_attribute} =
  F.fprintf fmt
    "@[<h>{ name=@ %a;@ typ=@ %a;@ modify_in_block=@ %b;@ is_declared_unused=@ %b;@ \
     is_structured_binding=@ %b;@ has_cleanup_attribute=@ %b@ }@]"
    Mangled.pp name (Typ.pp_full Pp.text) typ modify_in_block is_declared_unused
    is_structured_binding has_cleanup_attribute


type block_as_arg_attributes =
  {passed_to: Procname.t; passed_as_noescape_block: bool; in_outer_block: bool}
[@@deriving compare, equal]

let pp_block_as_arg_attributes fmt {passed_to; passed_as_noescape_block; in_outer_block} =
  F.fprintf fmt "@[{ passed_to=%a;passed_as_noescape_block=%b; in_outer_block:%b } @]" Procname.pp
    passed_to passed_as_noescape_block in_outer_block


type t =
  { access: access  (** visibility access *)
  ; captured: CapturedVar.t list  (** name and type of variables captured in blocks *)
  ; mutable changed: bool  (** true if proc has changed since last analysis *)
  ; exceptions: string list  (** exceptions thrown by the procedure *)
  ; formals: (Mangled.t * Typ.t * Annot.Item.t) list  (** name and type of formal parameters *)
  ; const_formals: int list  (** list of indices of formals that are const-qualified *)
  ; reference_formals: int list  (** list of indices of formals that are passed by reference *)
  ; is_abstract: bool  (** the procedure is abstract *)
  ; is_bridge_method: bool  (** the procedure is a bridge method *)
  ; is_cpp_const_member_fun: bool  (** true if the procedure is a const function *)
  ; is_cpp_copy_assignment: bool  (** true if the procedure is a copy assignment *)
  ; is_cpp_copy_ctor: bool  (** true if the procedure is a copy constructor *)
  ; is_cpp_move_ctor: bool  (** true if the procedure is a move constructor *)
  ; is_static_ctor: bool  (** true if the procedure has the constructor attribute *)
  ; is_cpp_deleted: bool  (** true if the procedure is deleted *)
  ; is_cpp_implicit: bool
        (** returns false if the declaration exists in code and true if it was created implicitly by
            the compiler *)
  ; is_defined: bool  (** true if the procedure is defined, and not just declared *)
  ; is_java_synchronized_method: bool  (** the procedure is a Java synchronized method *)
  ; is_csharp_synchronized_method: bool  (** the procedure is a C# synchronized method *)
  ; is_async: bool
  ; is_closure_wrapper: bool
  ; swift_captures_self_weakly: bool
  ; is_hack_wrapper: bool
  ; block_as_arg_attributes: block_as_arg_attributes option
        (** Present if the procedure is an Objective-C block that has been passed to a given method
            as argument, including whether it is in a position annotated with the NS_NOESCAPE
            attribute. *)
  ; is_no_return: bool  (** the procedure is known not to return *)
  ; is_objc_arc_on: bool  (** the ObjC procedure is compiled with ARC *)
  ; is_specialized: bool  (** the procedure is a clone specialized for dynamic dispatch handling *)
  ; is_synthetic_method: bool  (** the procedure is a synthetic method *)
  ; is_clang_variadic: bool  (** the procedure is variadic, only supported for Clang procedures *)
  ; hack_variadic_position: int option
        (** the procedure is variadic and [Some n] means the variadic vector is composed of the
            arguments n, n+1, ..., length formals -1 *)
  ; python_args: string list
        (** each python function has a list of parameters that we store as a special ProcAttribute
            while list formals will only contain dict parameters like Python locals *)
  ; sentinel_attr: (int * int) option  (** __attribute__((sentinel(int, int))) *)
  ; clang_method_kind: ClangMethodKind.t  (** the kind of method the procedure is *)
  ; loc: Location.t  (** location of this procedure in the source code *)
  ; loc_instantiated: Location.t option  (** location of this procedure is possibly instantiated *)
  ; translation_unit: SourceFile.t  (** translation unit to which the procedure belongs *)
  ; mutable locals: var_data list  (** name, type and attributes of local variables *)
  ; objc_accessor: objc_accessor_type option  (** type of ObjC accessor, if any *)
  ; proc_name: Procname.t  (** name of the procedure *)
  ; ret_type: Typ.t  (** return type *)
  ; ret_annots: Annot.Item.t  (** annotations of return type *)
  ; has_added_return_param: bool  (** whether or not a return param was added *)
  ; is_ret_type_pod: bool  (** whether or not the return type is POD *)
  ; is_ret_constexpr: bool  (** whether the (C++) function or method is declared as [constexpr] *)
  }

let get_access attributes = attributes.access

let get_pvar_formals attributes =
  let pname = attributes.proc_name in
  List.map attributes.formals ~f:(fun (name, typ, _) -> (Pvar.mk name pname, typ))


let get_passed_by_value_formals attributes =
  List.filteri (get_pvar_formals attributes) ~f:(fun i _ ->
      not (List.mem ~equal:Int.equal attributes.reference_formals i) )


let get_passed_by_ref_formals attributes =
  List.filteri (get_pvar_formals attributes) ~f:(fun i _ ->
      List.mem ~equal:Int.equal attributes.reference_formals i )


let get_pointer_formals attributes =
  List.filter (get_pvar_formals attributes) ~f:(fun (_, typ) -> Typ.is_strong_pointer typ)


let get_proc_name attributes = attributes.proc_name

let get_loc attributes = attributes.loc

let get_loc_instantiated attributes = attributes.loc_instantiated

let to_return_type attributes =
  if attributes.has_added_return_param then
    match List.last attributes.formals with
    | Some (_, {Typ.desc= Tptr (t, _)}, _) ->
        t
    | _ ->
        attributes.ret_type
  else attributes.ret_type


let default translation_unit proc_name =
  { access= Default
  ; captured= []
  ; changed= true
  ; exceptions= []
  ; formals= []
  ; const_formals= []
  ; reference_formals= []
  ; is_abstract= false
  ; is_bridge_method= false
  ; is_cpp_const_member_fun= false
  ; is_cpp_copy_assignment= false
  ; is_cpp_copy_ctor= false
  ; is_cpp_move_ctor= false
  ; is_static_ctor= false
  ; is_cpp_deleted= false
  ; is_cpp_implicit= false
  ; is_defined= false
  ; is_java_synchronized_method= false
  ; is_csharp_synchronized_method= false
  ; is_async= false
  ; is_closure_wrapper= false
  ; swift_captures_self_weakly= false
  ; is_hack_wrapper= false
  ; block_as_arg_attributes= None
  ; is_no_return= false
  ; is_objc_arc_on= false
  ; is_specialized= false
  ; is_synthetic_method= false
  ; is_clang_variadic= false
  ; hack_variadic_position= None
  ; python_args= []
  ; sentinel_attr= None
  ; clang_method_kind= ClangMethodKind.C_FUNCTION
  ; loc= Location.dummy
  ; loc_instantiated= None
  ; translation_unit
  ; locals= []
  ; has_added_return_param= false
  ; objc_accessor= None
  ; proc_name
  ; ret_type= StdTyp.void
  ; ret_annots= Annot.Item.empty
  ; is_ret_type_pod= true
  ; is_ret_constexpr= false }


let pp_parameters =
  Pp.semicolon_seq ~print_env:Pp.text_break (fun f (mangled, typ, _) ->
      Pp.pair ~fst:Mangled.pp ~snd:(Typ.pp_full Pp.text) f (mangled, typ) )


let pp_captured = Pp.semicolon_seq ~print_env:Pp.text_break CapturedVar.pp

let pp f
    ({ access
     ; captured
     ; changed
     ; exceptions
     ; formals
     ; const_formals
     ; reference_formals
     ; is_abstract
     ; is_bridge_method
     ; is_cpp_const_member_fun
     ; is_cpp_copy_assignment
     ; is_cpp_copy_ctor
     ; is_cpp_move_ctor
     ; is_static_ctor
     ; is_cpp_deleted
     ; is_cpp_implicit
     ; is_defined
     ; is_java_synchronized_method
     ; is_csharp_synchronized_method
     ; is_async
     ; is_closure_wrapper
     ; swift_captures_self_weakly
     ; is_hack_wrapper
     ; block_as_arg_attributes
     ; is_no_return
     ; is_objc_arc_on
     ; is_specialized
     ; is_synthetic_method
     ; is_clang_variadic
     ; hack_variadic_position
     ; python_args
     ; sentinel_attr
     ; clang_method_kind
     ; loc
     ; loc_instantiated
     ; translation_unit
     ; locals
     ; has_added_return_param
     ; objc_accessor
     ; proc_name
     ; ret_type
     ; ret_annots
     ; is_ret_type_pod
     ; is_ret_constexpr }
     [@warning "+missing-record-field-pattern"] ) =
  let default = default translation_unit proc_name in
  let pp_bool_default ~default title b f () =
    if not (Bool.equal default b) then F.fprintf f "; %s= %b@," title b
  in
  F.fprintf f "@[<v>{ proc_name= %a@,; translation_unit= %a@," Procname.pp proc_name SourceFile.pp
    translation_unit ;
  if not (equal_access default.access access) then
    F.fprintf f "; access= %a@," (Pp.of_string ~f:string_of_access) access ;
  if not ([%equal: CapturedVar.t list] default.captured captured) then
    F.fprintf f "; captured= [@[%a@]]@," pp_captured captured ;
  if not (Bool.equal default.changed changed) then
    F.fprintf f "; changed_since_last_capture= %b@," changed ;
  if not ([%equal: string list] default.exceptions exceptions) then
    F.fprintf f "; exceptions= [@[%a@]]@,"
      (Pp.semicolon_seq ~print_env:Pp.text_break F.pp_print_string)
      exceptions ;
  (* always print formals *)
  F.fprintf f "; formals= [@[%a@]]@," pp_parameters formals ;
  if not ([%equal: int list] default.const_formals const_formals) then
    F.fprintf f "; const_formals= [@[%a@]]@,"
      (Pp.semicolon_seq ~print_env:Pp.text_break F.pp_print_int)
      const_formals ;
  if not ([%equal: int list] default.reference_formals reference_formals) then
    F.fprintf f "; reference_formals= [@[%a@]]@,"
      (Pp.semicolon_seq ~print_env:Pp.text_break F.pp_print_int)
      reference_formals ;
  pp_bool_default ~default:default.is_abstract "is_abstract" is_abstract f () ;
  pp_bool_default ~default:default.is_bridge_method "is_bridge_method" is_bridge_method f () ;
  pp_bool_default ~default:default.is_cpp_const_member_fun "is_cpp_const_member_fun "
    is_cpp_const_member_fun f () ;
  pp_bool_default ~default:default.is_cpp_copy_assignment "is_cpp_copy_assignment"
    is_cpp_copy_assignment f () ;
  pp_bool_default ~default:default.is_cpp_copy_ctor "is_cpp_copy_ctor" is_cpp_copy_ctor f () ;
  pp_bool_default ~default:default.is_cpp_move_ctor "is_cpp_move_ctor" is_cpp_move_ctor f () ;
  pp_bool_default ~default:default.is_static_ctor "is_static_ctor" is_static_ctor f () ;
  pp_bool_default ~default:default.is_cpp_deleted "is_deleted" is_cpp_deleted f () ;
  pp_bool_default ~default:default.is_cpp_implicit "is_cpp_implicit" is_cpp_implicit f () ;
  pp_bool_default ~default:default.is_defined "is_defined" is_defined f () ;
  pp_bool_default ~default:default.is_java_synchronized_method "is_java_synchronized_method"
    is_java_synchronized_method f () ;
  pp_bool_default ~default:default.is_csharp_synchronized_method "is_csharp_synchronized_method"
    is_csharp_synchronized_method f () ;
  pp_bool_default ~default:default.is_async "is_async" is_async f () ;
  pp_bool_default ~default:default.is_closure_wrapper "is_closure_wrapper" is_closure_wrapper f () ;
  pp_bool_default ~default:default.swift_captures_self_weakly "swift_captures_self_weakly"
    swift_captures_self_weakly f () ;
  pp_bool_default ~default:default.is_hack_wrapper "is_hack_wrapper" is_hack_wrapper f () ;
  if
    not
      ([%equal: block_as_arg_attributes option] default.block_as_arg_attributes
         block_as_arg_attributes )
  then
    F.fprintf f "; block_as_arg_attributes %a"
      (Pp.option pp_block_as_arg_attributes)
      block_as_arg_attributes ;
  pp_bool_default ~default:default.is_no_return "is_no_return" is_no_return f () ;
  pp_bool_default ~default:default.is_objc_arc_on "is_objc_arc_on" is_objc_arc_on f () ;
  pp_bool_default ~default:default.is_specialized "is_specialized" is_specialized f () ;
  pp_bool_default ~default:default.is_synthetic_method "is_synthetic_method" is_synthetic_method f
    () ;
  pp_bool_default ~default:default.is_clang_variadic "is_clang_variadic" is_clang_variadic f () ;
  Option.iter hack_variadic_position ~f:(fun n -> F.fprintf f "; hack_variadic_position= %d@," n) ;
  if Language.curr_language_is Python then
    F.fprintf f "; python_args= [%a]," (Pp.semicolon_seq F.pp_print_string) python_args ;
  if not ([%equal: (int * int) option] default.sentinel_attr sentinel_attr) then
    F.fprintf f "; sentinel_attr= %a@,"
      (Pp.option (Pp.pair ~fst:F.pp_print_int ~snd:F.pp_print_int))
      sentinel_attr ;
  if not (ClangMethodKind.equal default.clang_method_kind clang_method_kind) then
    F.fprintf f "; clang_method_kind= %a@,"
      (Pp.of_string ~f:ClangMethodKind.to_string)
      clang_method_kind ;
  if not (Location.equal default.loc loc) then F.fprintf f "; loc= %a@," Location.pp_file_pos loc ;
  Option.iter loc_instantiated ~f:(fun loc_instantiated ->
      F.fprintf f "; loc_instantiated= %a@," Location.pp_file_pos loc_instantiated ) ;
  F.fprintf f "; locals= [@[%a@]]@," (Pp.semicolon_seq ~print_env:Pp.text_break pp_var_data) locals ;
  pp_bool_default ~default:default.has_added_return_param "has_added_return_param"
    has_added_return_param f () ;
  if not ([%equal: objc_accessor_type option] default.objc_accessor objc_accessor) then
    F.fprintf f "; objc_accessor= %a@," (Pp.option pp_objc_accessor_type) objc_accessor ;
  (* always print ret type *)
  F.fprintf f "; ret_type= %a @," (Typ.pp_full Pp.text) ret_type ;
  if not (Annot.Item.is_empty ret_annots) then
    F.fprintf f "; ret_annots= %a@," Annot.Item.pp ret_annots ;
  pp_bool_default ~default:default.is_ret_type_pod "is_ret_type_pod" is_ret_type_pod f () ;
  pp_bool_default ~default:default.is_ret_constexpr "is_ret_constexpr" is_ret_constexpr f () ;
  F.fprintf f "; proc_id= %a }@]" Procname.pp_unique_id proc_name


let get_this attributes =
  let open IOption.Let_syntax in
  let+ name =
    match Procname.get_language attributes.proc_name with
    | Java ->
        if Procname.is_java_instance_method attributes.proc_name then Some Mangled.this else None
    | Clang -> (
        if Procname.is_objc_instance_method attributes.proc_name then Some Mangled.self
        else match attributes.clang_method_kind with CPP_INSTANCE -> Some Mangled.this | _ -> None )
    | CIL | Erlang | Hack | Python | Rust | Swift ->
        None
  in
  Pvar.mk name attributes.proc_name


module PR = CaptureProto.Capture_row

let access_code = function Default -> 0 | Public -> 1 | Private -> 2 | Protected -> 3

let access_of_code = function
  | 0 ->
      Default
  | 1 ->
      Public
  | 2 ->
      Private
  | 3 ->
      Protected
  | n ->
      IRCodec.malformed "access %d" n


let clang_method_kind_code : ClangMethodKind.t -> int = function
  | CPP_INSTANCE ->
      0
  | OBJC_INSTANCE ->
      1
  | CPP_CLASS ->
      2
  | OBJC_CLASS ->
      3
  | BLOCK ->
      4
  | C_FUNCTION ->
      5


let clang_method_kind_of_code : int -> ClangMethodKind.t = function
  | 0 ->
      CPP_INSTANCE
  | 1 ->
      OBJC_INSTANCE
  | 2 ->
      CPP_CLASS
  | 3 ->
      OBJC_CLASS
  | 4 ->
      BLOCK
  | 5 ->
      C_FUNCTION
  | n ->
      IRCodec.malformed "clang method kind %d" n


let encode_pb enc
    ( { access
     ; captured
     ; changed
     ; exceptions
     ; formals
     ; const_formals
     ; reference_formals
     ; is_abstract
     ; is_bridge_method
     ; is_cpp_const_member_fun
     ; is_cpp_copy_assignment
     ; is_cpp_copy_ctor
     ; is_cpp_move_ctor
     ; is_static_ctor
     ; is_cpp_deleted
     ; is_cpp_implicit
     ; is_defined
     ; is_java_synchronized_method
     ; is_csharp_synchronized_method
     ; is_async
     ; is_closure_wrapper
     ; swift_captures_self_weakly
     ; is_hack_wrapper
     ; block_as_arg_attributes
     ; is_no_return
     ; is_objc_arc_on
     ; is_specialized
     ; is_synthetic_method
     ; is_clang_variadic
     ; hack_variadic_position
     ; python_args
     ; sentinel_attr
     ; clang_method_kind
     ; loc
     ; loc_instantiated
     ; translation_unit
     ; locals
     ; objc_accessor
     ; proc_name
     ; ret_type
     ; ret_annots
     ; has_added_return_param
     ; is_ret_type_pod
     ; is_ret_constexpr }
      [@warning "+missing-record-field-pattern"] :
      t ) : PR.proc_attributes =
  let open IRCodec in
  let ints l = List.map l ~f:i64 in
  PR.make_proc_attributes
    ~access:(ix (access_code access))
    ~captured:(List.map captured ~f:(encode_captured_var enc))
    ~changed:changed ~exceptions:exceptions
    ~formals:
      (List.map formals ~f:(fun (name, typ, annot) ->
           PR.make_formal ~name:(encode_mangled name) ~typ:(encode_typ enc typ)
             ~annot:(encode_annot_item enc annot) () ) )
    ~const_formals:(ints const_formals) ~reference_formals:(ints reference_formals)
    ~is_abstract:is_abstract ~is_bridge_method:is_bridge_method
    ~is_cpp_const_member_fun:is_cpp_const_member_fun
    ~is_cpp_copy_assignment:is_cpp_copy_assignment ~is_cpp_copy_ctor:is_cpp_copy_ctor
    ~is_cpp_move_ctor:is_cpp_move_ctor ~is_static_ctor:is_static_ctor
    ~is_cpp_deleted:is_cpp_deleted ~is_cpp_implicit:is_cpp_implicit ~is_defined:is_defined
    ~is_java_synchronized_method:is_java_synchronized_method
    ~is_csharp_synchronized_method:is_csharp_synchronized_method ~is_async:is_async
    ~is_closure_wrapper:is_closure_wrapper
    ~swift_captures_self_weakly:swift_captures_self_weakly ~is_hack_wrapper:is_hack_wrapper
    ?block_as_arg_attributes:
      (Option.map block_as_arg_attributes
         ~f:(fun ({passed_to; passed_as_noescape_block; in_outer_block}
                 [@warning "+missing-record-field-pattern"] ) ->
           PR.make_block_as_arg ~passed_to:(encode_procname enc passed_to) ~passed_as_noescape_block
             ~in_outer_block () ) )
    ~is_no_return:is_no_return ~is_objc_arc_on:is_objc_arc_on ~is_specialized:is_specialized
    ~is_synthetic_method:is_synthetic_method ~is_clang_variadic:is_clang_variadic
    ?hack_variadic_position:(Option.map hack_variadic_position ~f:i64)
    ~python_args:python_args
    ?sentinel_attr:
      (Option.map sentinel_attr ~f:(fun (first, second) ->
           PR.make_sentinel_attr ~first:(i64 first) ~second:(i64 second) () ) )
    ~clang_method_kind:(ix (clang_method_kind_code clang_method_kind))
    ~loc:(encode_location enc loc)
    ?loc_instantiated:(Option.map loc_instantiated ~f:(encode_location enc))
    ~translation_unit:(encode_file enc translation_unit)
    ~locals:
      (List.map locals
         ~f:(fun
             ( { name
               ; typ
               ; modify_in_block
               ; is_constexpr
               ; is_declared_unused
               ; is_structured_binding
               ; has_cleanup_attribute
               ; tmp_id }
               [@warning "+missing-record-field-pattern"] )
           ->
           PR.make_var_data ~name:(encode_mangled name) ~typ:(encode_typ enc typ) ~modify_in_block
             ?tmp_id:(Option.map tmp_id ~f:encode_ident)
             ~is_constexpr ~is_declared_unused ~is_structured_binding ~has_cleanup_attribute () ) )
    ?objc_accessor:
      (Option.map objc_accessor ~f:(function
        | Objc_getter f ->
            PR.Objc_getter (encode_struct_field enc f)
        | Objc_setter f ->
            PR.Objc_setter (encode_struct_field enc f) ))
    ~proc_name:(encode_procname enc proc_name) ~ret_type:(encode_typ enc ret_type)
    ~ret_annots:(encode_annot_item enc ret_annots)
    ~has_added_return_param:has_added_return_param ~is_ret_type_pod:is_ret_type_pod
    ~is_ret_constexpr:is_ret_constexpr ()


let to_protobuf attributes =
  let enc = IRCodec.Enc.create () in
  let attributes = encode_pb enc attributes in
  IRCodec.to_bytes ProcAttributes PR.encode_pb_proc_attributes_row
    (PR.make_proc_attributes_row
       ~tables:(IRCodec.Enc.tables enc) ~attributes () )



(** the bool fields of [ProcAttributes] (capture_row.proto) *)
let is_bool_field f =
  Int.equal f 3 || (f >= 8 && f <= 23) || (f >= 25 && f <= 29) || (f >= 42 && f <= 44)


(** the [ProcAttributes] message at the cursor *)
let decode_protobuf (d : IRCodecDirect.dec) c : t =
  let open IRCodecDirect in
  let module S = IRCodecDirectSil in
  let b = Array.create ~len:45 false in
  let access = ref 0
  and captured = ref []
  and exceptions = ref []
  and formals = ref []
  and const_formals = ref []
  and reference_formals = ref []
  and block_as_arg = ref None
  and hack_variadic = ref None
  and python_args = ref []
  and sentinel = ref None
  and clang_kind = ref 0
  and loc = ref None
  and loc_inst = ref None
  and tu = ref 0
  and locals = ref []
  and accessor = ref None
  and pname = ref 0
  and ret_type = ref 0
  and ret_annots = ref None in
  nested c (fun c ->
      iter_fields ~repeated:((1 lsl 2) lor (1 lsl 4) lor (1 lsl 5) lor (1 lsl 6) lor (1 lsl 7) lor (1 lsl 31) lor (1 lsl 37)) c (fun key ->
          let f = key lsr 3 and wt = key land 7 in
          match f with
          | 1 when Int.equal wt wt_varint ->
              access := uint c
          | 2 when Int.equal wt wt_len ->
              captured := S.captured_var d c :: !captured
          | 4 when Int.equal wt wt_len ->
              exceptions := string c :: !exceptions
          | 5 when Int.equal wt wt_len ->
              let fname = ref None and t = ref 0 and annot = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_len 1) then fname := Some (mangled c)
                      else if Int.equal key (k_var 2) then t := uint c
                      else if Int.equal key (k_len 3) then annot := Some (annot_item d c)
                      else other ~what:"formal" key ) ) ;
              formals :=
                (required "formal name" !fname, typ d !t, required "annotation item" !annot)
                :: !formals
          | 6 ->
              const_formals := rev_varints c key !const_formals ~read:sint
          | 7 ->
              reference_formals := rev_varints c key !reference_formals ~read:sint
          | 24 when Int.equal wt wt_len ->
              let p = ref 0 and noescape = ref false and outer = ref false in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_var 1) then p := uint c
                      else if Int.equal key (k_var 2) then noescape := bool c
                      else if Int.equal key (k_var 3) then outer := bool c
                      else other ~what:"block as argument" key ) ) ;
              block_as_arg :=
                Some
                  { passed_to= procname d !p
                  ; passed_as_noescape_block= !noescape
                  ; in_outer_block= !outer }
          | 30 when Int.equal wt wt_varint ->
              hack_variadic := Some (sint c)
          | 31 when Int.equal wt wt_len ->
              python_args := string c :: !python_args
          | 32 when Int.equal wt wt_len ->
              let first = ref 0 and second = ref 0 in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_var 1) then first := sint c
                      else if Int.equal key (k_var 2) then second := sint c
                      else other ~what:"sentinel" key ) ) ;
              sentinel := Some (!first, !second)
          | 33 when Int.equal wt wt_varint ->
              clang_kind := uint c
          | 34 when Int.equal wt wt_len ->
              loc := Some (location d c)
          | 35 when Int.equal wt wt_len ->
              loc_inst := Some (location d c)
          | 36 when Int.equal wt wt_varint ->
              tu := uint c
          | 37 when Int.equal wt wt_len ->
              let vname = ref None
              and t = ref 0
              and vb = Array.create ~len:9 false
              and tmp = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      let f = key lsr 3 in
                      if Int.equal key (k_len 1) then vname := Some (mangled c)
                      else if Int.equal key (k_var 2) then t := uint c
                      else if Int.equal key (k_len 4) then tmp := Some (S.ident c)
                      else if
                        (Int.equal f 3 || (f >= 5 && f <= 8)) && Int.equal (key land 7) wt_varint
                      then vb.(f) <- bool c
                      else other ~what:"local variable" key ) ) ;
              locals :=
                { name= required "local name" !vname
                ; typ= typ d !t
                ; modify_in_block= vb.(3)
                ; is_constexpr= vb.(5)
                ; is_declared_unused= vb.(6)
                ; is_structured_binding= vb.(7)
                ; has_cleanup_attribute= vb.(8)
                ; tmp_id= !tmp }
                :: !locals
          | 38 when Int.equal wt wt_len ->
              accessor :=
                Some
                  (nested c (fun c ->
                       one_case c ~what:"objc accessor" (fun key ->
                           match key with
                           | 10 ->
                               Objc_getter (struct_field d c)
                           | 18 ->
                               Objc_setter (struct_field d c)
                           | key ->
                               unknown_case ~what:"objc accessor" key ) ) )
          | 39 when Int.equal wt wt_varint ->
              pname := uint c
          | 40 when Int.equal wt wt_varint ->
              ret_type := uint c
          | 41 when Int.equal wt wt_len ->
              ret_annots := Some (annot_item d c)
          | f when is_bool_field f && Int.equal wt wt_varint ->
              b.(f) <- bool c
          | _ ->
              other ~what:"procedure attributes" key ) ) ;
  { access= access_of_code !access
  ; captured= List.rev !captured
  ; changed= b.(3)
  ; exceptions= List.rev !exceptions
  ; formals= List.rev !formals
  ; const_formals= List.rev !const_formals
  ; reference_formals= List.rev !reference_formals
  ; is_abstract= b.(8)
  ; is_bridge_method= b.(9)
  ; is_cpp_const_member_fun= b.(10)
  ; is_cpp_copy_assignment= b.(11)
  ; is_cpp_copy_ctor= b.(12)
  ; is_cpp_move_ctor= b.(13)
  ; is_static_ctor= b.(14)
  ; is_cpp_deleted= b.(15)
  ; is_cpp_implicit= b.(16)
  ; is_defined= b.(17)
  ; is_java_synchronized_method= b.(18)
  ; is_csharp_synchronized_method= b.(19)
  ; is_async= b.(20)
  ; is_closure_wrapper= b.(21)
  ; swift_captures_self_weakly= b.(22)
  ; is_hack_wrapper= b.(23)
  ; block_as_arg_attributes= !block_as_arg
  ; is_no_return= b.(25)
  ; is_objc_arc_on= b.(26)
  ; is_specialized= b.(27)
  ; is_synthetic_method= b.(28)
  ; is_clang_variadic= b.(29)
  ; hack_variadic_position= !hack_variadic
  ; python_args= List.rev !python_args
  ; sentinel_attr= !sentinel
  ; clang_method_kind= clang_method_kind_of_code !clang_kind
  ; loc= required "procedure location" !loc
  ; loc_instantiated= !loc_inst
  ; translation_unit= file d !tu
  ; locals= List.rev !locals
  ; objc_accessor= !accessor
  ; proc_name= procname d !pname
  ; ret_type= typ d !ret_type
  ; ret_annots= required "annotation item" !ret_annots
  ; has_added_return_param= b.(42)
  ; is_ret_type_pod= b.(43)
  ; is_ret_constexpr= b.(44) }


let of_protobuf s =
  let open IRCodecDirect in
  guard ProcAttributes (fun () ->
      let span = ref None in
      let d =
        row ProcAttributes s ~f:(fun c key ->
            if Int.equal key (k_len 3) then (
              let start = c.pos in
              let stop = len_end c in
              span := Some start ;
              c.pos <- stop )
            else other ~what:"attributes row" key )
      in
      let start = required "attributes" !span in
      decode_protobuf d {s= d.src; pos= start; lim= String.length d.src} )


module SQLite = struct
  module Marshalled = SqliteUtils.MarshalledDataNOTForComparison (struct
    type nonrec t = t
  end)

  let serialize db attributes =
    if IRCodecTypes.write_protobuf_to db then (
      let s = to_protobuf attributes in
      if String.length s >= Config.sqlite_max_blob_size then raise SqliteUtils.DataTooBig ;
      Sqlite3.Data.BLOB s )
    else Marshalled.serialize attributes


  let deserialize (data : Sqlite3.Data.t) =
    match data with
    | BLOB s when CaptureFormat.is_protobuf s ->
        of_protobuf s
    | data ->
        Marshalled.deserialize data


  let check_codec attributes =
    IRCodecTypes.check_codec ~column:"attributes"
      ~key:(Procname.to_unique_id attributes.proc_name)
      ~equal:(fun a b -> Int.equal (Stdlib.compare a b) 0)
      ~marshal:(fun a -> deserialize (Marshalled.serialize a))
      ~protobuf:(fun a -> deserialize (BLOB (to_protobuf a)))
      attributes
end


let () =
  CaptureFormat.canonical_attributes :=
    fun stored -> CaptureFormat.payload ProcAttributes (to_protobuf (SQLite.deserialize stored))
