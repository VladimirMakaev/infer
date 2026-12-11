(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging
module Hashtbl = Stdlib.Hashtbl

module Lang = struct
  type t = C | Hack | Java | Python | Rust | Swift | ObjectiveC [@@deriving compare, equal, hash]

  let of_string s =
    match String.lowercase s with
    | "java" ->
        Some Java
    | "hack" ->
        Some Hack
    | "python" ->
        Some Python
    | "c" ->
        Some C
    | "rust" ->
        Some Rust
    | "swift" ->
        Some Swift
    | _ ->
        None


  let to_string = function
    | Java ->
        "java"
    | Hack ->
        "hack"
    | Python ->
        "python"
    | C ->
        "C"
    | Rust ->
        "Rust"
    | Swift ->
        "Swift"
    | ObjectiveC ->
        "Objective-C"


  let is_swift lang = match lang with Swift -> true | _ -> false

  let is_c lang = match lang with C -> true | _ -> false
end

module Location = struct
  module T = struct
    type t =
      | Known of {line: int; col: int}
      | Unknown
      | Macro of {line: int; col: int; macro_file: int option; macro_line: int}
    [@@deriving compare]
  end

  include T

  let known ~line ~col = Known {line; col}

  let decr_line = function
    | Unknown ->
        Unknown
    | Known {line; col} ->
        Known {line= line - 1; col}
    | Macro macro ->
        Macro {macro with line= macro.line - 1}


  let pp fmt = function
    | Known {line; col} | Macro {line; col} ->
        F.fprintf fmt "line %d, column %d" line col
    | Unknown ->
        F.fprintf fmt "<unknown location>"


  let is_known = function Known _ | Macro _ -> true | Unknown -> false

  let pp_optional show_location fmt loc =
    if show_location then
      match loc with
      | Known {line; col= -1} ->
          F.fprintf fmt " @%d" line
      | Known {line; col} ->
          F.fprintf fmt " @@[%d:%d]" line col
      | Macro {line; col= -1; macro_file= None; macro_line} ->
          F.fprintf fmt " @@%d@@%d" line macro_line
      | Macro {line; col= -1; macro_file= Some index; macro_line} ->
          F.fprintf fmt " @@%d@@%d:%d" line index macro_line
      | Macro {line; col; macro_file= None; macro_line} ->
          F.fprintf fmt " @@[%d:%d@@%d]" line col macro_line
      | Macro {line; col; macro_file= Some index; macro_line} ->
          F.fprintf fmt " @@[%d:%d@@%d:%d]" line col index macro_line
      | Unknown ->
          F.fprintf fmt " @@?"
    else ()


  let pp_line fmt = function
    | Known {line} | Macro {line} ->
        F.fprintf fmt "line %d" line
    | Unknown ->
        F.fprintf fmt "<unknown line>"


  module Set = Stdlib.Set.Make (T)
end

module SourceFile = struct
  type t =
    { file: SourceFile.t
    ; line_map: LineMap.t option [@ignore]
    ; annotations: Location.t IInt.Hash.t [@ignore]
    ; line_files: SourceFile.t IInt.Hash.t [@ignore]
    ; mutable origin: SourceFile.t option [@ignore]
    ; mutable macro_files: SourceFile.t array [@ignore] }
  [@@deriving compare]

  let create ?check_abs_path ?line_map filename =
    { file= SourceFile.create ?check_abs_path filename
    ; line_map
    ; annotations= IInt.Hash.create 64
    ; line_files= IInt.Hash.create 16
    ; origin= None
    ; macro_files= [||] }


  let line_map {line_map} = line_map

  (* the source file the Textual file was printed from (its [.source_file] attribute), when it is
     known: locations, translation units and the capture use it; messages keep naming the Textual
     file *)
  let file {file; origin} = Option.value origin ~default:file

  let set_origin t origin = t.origin <- Some origin

  let add_annotation t ~line location = IInt.Hash.replace t.annotations line location

  let annotation t line = IInt.Hash.find_opt t.annotations line

  let has_annotations t = IInt.Hash.length t.annotations > 0

  let set_line_file t ~line file = IInt.Hash.replace t.line_files line file

  (* the file of a location annotated on [line]: a procedure's own [.source_file] (code from a
     header), else the file of the whole Textual file *)
  let file_of_line t line =
    match IInt.Hash.find_opt t.line_files line with Some file -> file | None -> file t


  let set_macro_files t files = t.macro_files <- Array.of_list files

  let macro_file t index =
    if 0 <= index && index < Array.length t.macro_files then Some t.macro_files.(index) else None


  let pp fmt {file} = SourceFile.pp fmt file

  module Map = PrettyPrintable.MakePPMap (struct
    type nonrec t = t [@@deriving compare]

    let pp = pp
  end)
end

type transform_error = {loc: Location.t; msg: string Lazy.t}

let pp_transform_error sourcefile fmt {loc; msg} =
  F.fprintf fmt "Textual: Transformation Error: %s in %a at %a" (Lazy.force msg) SourceFile.pp
    sourcefile Location.pp loc


exception TextualTransformError of transform_error list

let is_error_on_input = function
  | Die.InferInternalError _
  | Die.InferExternalError _
  | Die.InferUserError _
  | TextualTransformError _
  | Failure _
  | Invalid_argument _
  | Stdlib.Not_found
  | Not_found_s _
  | Assert_failure _
  | Match_failure _ ->
      true
  | _ ->
      false


let seq_fallible_fold ?(errors = []) ~init ~f seq =
  Seq.fold_left
    (fun (acc, errors) x ->
      try (f acc x, errors) with TextualTransformError errors' -> (acc, errors @ errors') )
    (init, errors) seq


module type NAME = sig
  type t = {value: string; loc: Location.t [@ignore]} [@@deriving compare, equal, hash]

  val of_string : ?loc:Location.t -> string -> t

  val to_string : t -> string

  val pp : F.formatter -> t -> unit

  val is_hack_init : t -> bool

  module Hashtbl : Hashtbl.S with type key = t

  module HashSet : HashSet.S with type elt = t

  module Map : Stdlib.Map.S with type key = t

  module Set : Stdlib.Set.S with type elt = t
end

(* A name the lexer cannot read as a plain identifier (a C++ destructor, operator or template
   instance, a local named like an SSA identifier, ...) is printed between backquotes. This is done
   only in the modules of languages whose names come from native captures (C, C++, Objective-C,
   Java); the other frontends print their names as they always have. *)
let quote_names = ref false

let keywords =
  [ "declare"
  ; "define"
  ; "else"
  ; "extends"
  ; "equals"
  ; "false"
  ; "float"
  ; "fun"
  ; "global"
  ; "if"
  ; "int"
  ; "jmp"
  ; "load"
  ; "local"
  ; "null"
  ; "prune"
  ; "ret"
  ; "store"
  ; "then"
  ; "throw"
  ; "true"
  ; "type"
  ; "unreachable"
  ; "void" ]


let is_plain_ident s =
  let n = String.length s in
  let is_start c = Char.is_alpha c || Char.equal c '_' || Char.equal c '$' in
  let rec rest i =
    if i >= n then true
    else
      match s.[i] with
      | c when Char.is_alphanum c || Char.equal c '_' || Char.equal c '$' ->
          rest (i + 1)
      | ':' when i + 1 < n && Char.equal s.[i + 1] ':' ->
          if i + 2 < n && Char.equal s.[i + 2] ':' then rest (i + 3) else rest (i + 2)
      | _ ->
          false
  in
  let ssa_like =
    n >= 2 && Char.equal s.[0] 'n' && String.for_all (String.subo s ~pos:1) ~f:Char.is_digit
  in
  n > 0
  && is_start s.[0]
  && rest 1 && (not ssa_like)
  && not (List.mem keywords s ~equal:String.equal)


let quote_if_needed s =
  if !quote_names && (not (is_plain_ident s)) && not (String.contains s '`') then "`" ^ s ^ "`"
  else s


let pp_name fmt s = F.pp_print_string fmt (quote_if_needed s)

let replace_dot_with_2colons =
  let pattern = String.Search_pattern.create ~case_sensitive:true "." in
  fun str -> String.Search_pattern.replace_all pattern ~in_:str ~with_:"::"


module Name : NAME = struct
  module T = struct
    type t = {value: string; loc: Location.t [@ignore]} [@@deriving compare, equal, hash]
  end

  include T

  let of_string ?loc str =
    let loc = Option.value loc ~default:Location.Unknown in
    {value= replace_dot_with_2colons str; loc}


  let to_string {value} = value

  let pp fmt name = pp_name fmt name.value

  let is_hack_init {value} = String.equal value "_86pinit" || String.equal value "_86constinit"

  module Hashtbl = Hashtbl.Make (T)
  module HashSet = HashSet.Make (T)
  module Map = Stdlib.Map.Make (T)
  module Set = Stdlib.Set.Make (T)
end

module ProcName : NAME = Name

module FieldName : NAME = Name

let builtin_allocate = "__sil_allocate"

let builtin_malloc = "__sil_malloc"

let builtin_free = "__sil_free"

let builtin_swift_alloc = "__sil_swift_alloc"

let builtin_objc_alloc = "__sil_objc_alloc"

let builtin_assert_fail = "__sil_assert_fail"

let builtin_allocate_array = "__sil_allocate_array"

let builtin_lazy_class_initialize = "__sil_lazy_class_initialize"

let builtin_generics_constructor = "__sil_generics"

let builtin_cast = "__sil_cast"

let builtin_cfun = "__sil_cfun"

let builtin_unassigned = "__sil_unassigned"

let builtin_exn = "__sil_exn"

let builtin_class = "__sil_class"

let builtin_sizeof = "__sil_sizeof"

let builtin_get_lazy_class = "__sil_get_lazy_class"

let builtin_instanceof = "__sil_instanceof"

let builtin_checkcast = "__sil_checkcast"

let builtin_boxnew = "__sil_boxnew"

let builtin_boxdrop = "__sil_boxdrop"

let builtin_rust_retag = "__rust_retag"

module BaseTypeName : sig
  include NAME

  val hack_builtin : t

  val python_builtin : t

  val llvm_builtin : t

  val hack_generics : t

  val wildcard : t

  val swift_tuple_class_name : t

  val swift_type_name : t

  val swift_any_type_name : t

  val rust_tuple_class_name : t

  val is_hack_closure_generated_type : t -> bool
end = struct
  include Name

  let wildcard = {value= "?"; loc= Location.Unknown}

  let hack_builtin = {value= "$builtins"; loc= Location.Unknown}

  let python_builtin = {value= "$builtins"; loc= Location.Unknown}

  let llvm_builtin = {value= "$builtins"; loc= Location.Unknown}

  let hack_generics = {value= "HackGenerics"; loc= Location.Unknown}

  let swift_tuple_class_name = {value= "__infer_tuple_class"; loc= Location.Unknown}

  let swift_type_name = {value= "__infer_swift_type"; loc= Location.Unknown}

  let is_hack_closure_generated_type {value} = String.is_prefix ~prefix:"Closure$" value

  let swift_any_type_name = {value= "ptr_elt"; loc= Location.Unknown}

  let rust_tuple_class_name = {value= "__infer_rust_tuple_class"; loc= Location.Unknown}
end

module TypeName : sig
  type t = {name: BaseTypeName.t; args: t list} [@@deriving compare, equal, hash]

  val of_string : ?loc:Location.t -> string -> t

  val of_string_no_dot_escape : string -> t

  val of_template_arg_text : string -> t

  val template_arg_text : t -> string option

  val sil_string : t

  val pp : F.formatter -> t -> unit

  module Hashtbl : Hashtbl.S with type key = t

  module HashSet : HashSet.S with type elt = t

  module Map : Stdlib.Map.S with type key = t

  module Set : Stdlib.Set.S with type elt = t

  val hack_builtin : t

  val python_builtin : t

  val llvm_builtin : t

  val hack_generics : t

  val wildcard : t

  val mk_swift_tuple_type_name : t list -> t

  val mk_swift_type_name : ?plain_name:string -> string -> t

  val swift_mangled_name_of_type_name : t -> string option

  val swift_plain_name_of_type_name : t -> string option

  val mk_rust_tuple_type_name : t list -> t

  val is_hack_closure_generated_type : t -> bool
end = struct
  module T = struct
    type t = {name: BaseTypeName.t; args: t list} [@@deriving compare, equal, hash]
  end

  include T

  let from_basename name = {name; args= []}

  let of_string ?loc str = BaseTypeName.of_string ?loc str |> from_basename

  let of_string_no_dot_escape str =
    {BaseTypeName.value= str; loc= Location.Unknown} |> from_basename


  (* a prefix that no type name has: the rest is the text of a C++ template argument *)
  let template_arg_prefix = "\001"

  let of_template_arg_text text =
    {BaseTypeName.value= template_arg_prefix ^ text; loc= Location.Unknown} |> from_basename


  let template_arg_text {name= {value}; args} =
    if List.is_empty args then String.chop_prefix value ~prefix:template_arg_prefix else None


  let mk_swift_tuple_type_name args = {name= BaseTypeName.swift_tuple_class_name; args}

  let mk_swift_type_name ?plain_name mangled_name =
    let fst_arg = {name= BaseTypeName.of_string mangled_name; args= []} in
    let snd_arg =
      Option.value_map ~default:[]
        ~f:(fun plain_name -> [{name= BaseTypeName.of_string plain_name; args= []}])
        plain_name
    in
    {name= BaseTypeName.swift_type_name; args= fst_arg :: snd_arg}


  let mk_rust_tuple_type_name args = {name= BaseTypeName.rust_tuple_class_name; args}

  let sil_string = of_string "String"

  let rec pp fmt ({name; args} as t) =
    match template_arg_text t with
    | Some text ->
        F.pp_print_string fmt text
    | None -> (
      match args with
      | [] ->
          BaseTypeName.pp fmt name
      | first :: _ ->
          (* a blank after [<] when the first argument is a negative integer, as in [X< -1>]: the
             lexer reads [<-] as the token of a store *)
          let blank =
            if Option.exists (template_arg_text first) ~f:(String.is_prefix ~prefix:"-") then " "
            else ""
          in
          F.fprintf fmt "%a<%s%a>" BaseTypeName.pp name blank (Pp.comma_seq pp) args )


  module Hashtbl = Hashtbl.Make (T)
  module HashSet = HashSet.Make (T)
  module Map = Stdlib.Map.Make (T)
  module Set = Stdlib.Set.Make (T)

  let wildcard = from_basename BaseTypeName.wildcard

  let hack_builtin = from_basename BaseTypeName.hack_builtin

  let python_builtin = from_basename BaseTypeName.python_builtin

  let llvm_builtin = from_basename BaseTypeName.llvm_builtin

  let hack_generics = from_basename BaseTypeName.hack_generics

  let is_hack_closure_generated_type {name} = BaseTypeName.is_hack_closure_generated_type name

  let swift_mangled_name_of_type_name (type_name : t) =
    if BaseTypeName.equal type_name.name BaseTypeName.swift_type_name then
      match type_name.args with
      | {name; args= []} :: _ ->
          Some (BaseTypeName.to_string name)
      | _ ->
          None
    else None


  let swift_plain_name_of_type_name (type_name : t) =
    if BaseTypeName.equal type_name.name BaseTypeName.swift_type_name then
      match type_name.args with
      | _ :: [{name; args= []}] ->
          Some (BaseTypeName.to_string name)
      | _ ->
          None
    else None
end

module QualifiedProcName = struct
  type enclosing_class = TopLevel | Enclosing of TypeName.t [@@deriving equal, hash, compare]

  type method_kind = ClassMethod | InstanceMethod [@@deriving compare, equal, hash]

  type proc_metadata = {lang: Lang.t option; method_kind: method_kind option}
  [@@deriving compare, equal, hash]

  module T = struct
    type t = {enclosing_class: enclosing_class; name: ProcName.t; metadata: proc_metadata option}
    [@@deriving compare, equal, hash]
    (* procedure name [name] is attached to the name space [enclosing_class] *)

    let make_qualified_proc_name ?metadata enclosing_class name = {enclosing_class; name; metadata}

    let is_cross_lang {metadata} = match metadata with Some {lang= Some _} -> true | _ -> false
  end

  include T
  module Map = Stdlib.Map.Make (T)

  let pp_enclosing_class fmt = function
    | TopLevel ->
        ()
    | Enclosing tname ->
        F.fprintf fmt "%a." TypeName.pp tname


  let pp fmt {enclosing_class; name} =
    F.fprintf fmt "%a%a" pp_enclosing_class enclosing_class ProcName.pp name


  let contains_wildcard {enclosing_class} =
    match enclosing_class with
    | Enclosing class_name ->
        TypeName.equal class_name TypeName.wildcard
    | TopLevel ->
        false


  let is_python_builtin {enclosing_class} =
    match enclosing_class with
    | Enclosing class_name ->
        TypeName.equal class_name TypeName.python_builtin
    | TopLevel ->
        false


  let is_llvm_builtin {enclosing_class} =
    match enclosing_class with
    | Enclosing class_name ->
        TypeName.equal class_name TypeName.llvm_builtin
    | TopLevel ->
        false


  let is_llvm_init_tuple proc =
    is_llvm_builtin proc && ProcName.equal proc.name (ProcName.of_string "llvm_init_tuple")


  let name {name} = name

  let get_class_name name =
    match name with {enclosing_class= Enclosing class_name} -> Some class_name | _ -> None


  let is_hack_init {name} = ProcName.is_hack_init name

  let is_hack_closure_generated_invoke {enclosing_class; name} =
    match enclosing_class with
    | Enclosing class_name when TypeName.is_hack_closure_generated_type class_name ->
        String.equal name.value "__invoke"
    | _ ->
        false


  module Hashtbl = Hashtbl.Make (struct
    type nonrec t = t [@@deriving equal, hash]
  end)
end

type qualified_fieldname = {enclosing_class: TypeName.t; name: FieldName.t}
[@@deriving equal, compare]
(* field name [name] must be declared in type [enclosing_class] *)

let pp_qualified_fieldname fmt ({enclosing_class; name} : qualified_fieldname) =
  F.fprintf fmt "%a%a" TypeName.pp enclosing_class FieldName.pp name


module QualifiedFieldNameSet = Stdlib.Set.Make (struct
  type t = qualified_fieldname

  let compare = compare_qualified_fieldname
end)

module VarName : sig
  type t [@@deriving compare, equal, hash]

  val location : t -> Location.t

  val of_string : ?loc:Location.t -> string -> t

  val of_mangled : ?loc:Location.t -> Mangled.t -> t

  val to_string : t -> string

  val to_mangled : t -> Mangled.t

  val pp : F.formatter -> t -> unit

  module Hashtbl : Hashtbl.S with type key = t

  module HashSet : HashSet.S with type elt = t

  module Map : Stdlib.Map.S with type key = t

  module Set : Stdlib.Set.S with type elt = t

  val is_hack_reified_generics_param : t -> bool
end = struct
  module T = struct
    type t = {value: Mangled.t; loc: Location.t [@ignore]} [@@deriving compare, equal, hash]
  end

  include T

  let location {loc} = loc

  let of_string ?loc str =
    let loc = Option.value loc ~default:Location.Unknown in
    let value = replace_dot_with_2colons str |> Mangled.from_string in
    {value; loc}


  let of_mangled ?loc mangled =
    let loc = Option.value loc ~default:Location.Unknown in
    {value= mangled; loc}


  let to_string {value} = Mangled.to_string value

  let to_mangled {value} = value

  let pp fmt name = pp_name fmt (Mangled.to_string name.value)

  module Hashtbl = Hashtbl.Make (T)
  module HashSet = HashSet.Make (T)
  module Map = Stdlib.Map.Make (T)
  module Set = Stdlib.Set.Make (T)

  let is_hack_reified_generics_param {value} =
    Mangled.to_string value |> String.equal "$0ReifiedGenerics"
end

module NodeName : NAME = Name

(* Types, attributes and annotation values refer to one another: a pointer type has attributes, and
   an annotation can have a class, written as a type, as the value of a parameter. They are defined
   together here and named in [Typ] and [Attr]. *)
type int_kind =
  | Char
  | SChar
  | UChar
  | Bool
  | Short
  | UShort
  | UInt
  | Long
  | ULong
  | LongLong
  | ULongLong
  | I128
  | U128
[@@deriving equal, hash]

type float_kind = Double | LongDouble [@@deriving equal, hash]

type typ =
  | Int
  | Float
  | IntKind of int_kind
  | FloatKind of float_kind
  | Null
  | Void
  | Fun of function_prototype option
  | Ptr of typ * attr list
  | Struct of TypeName.t
  | Array of typ * int option
  | Qualified of typ * attr list

and function_prototype = {params_type: typ list; return_type: typ}

and attr = {name: string; values: string list; params: annot_param list; loc: (Location.t[@ignore])}

and annot_param = {param_name: string option; param_value: annot_value}

and annot_value =
  | AnnotStr of string
  | AnnotBool of bool
  | AnnotEnum of TypeName.t * string
  | AnnotClass of typ
  | AnnotArray of annot_value list
  | AnnotNested of string * annot_param list
[@@deriving equal, hash]

module Attr = struct
  type t = attr =
    {name: string; values: string list; params: annot_param list; loc: (Location.t[@ignore])}
  [@@deriving equal, hash]

  let name {name} = name

  let values {values} = values

  let source_language = "source_language"

  let mk_source_language value =
    {name= source_language; values= [Lang.to_string value]; params= []; loc= Location.Unknown}


  let mk name = {name; values= []; params= []; loc= Location.Unknown}

  let mk_static = mk "static"

  let mk_variadic = mk "variadic"

  let mk_final = mk "final"

  let mk_trait = {name= "kind"; values= ["trait"]; params= []; loc= Location.Unknown}

  let mk_member = mk "member"

  let mk_stored_none = {name= "stored"; values= ["none"]; params= []; loc= Location.Unknown}

  let mk_union = {name= "kind"; values= ["union"]; params= []; loc= Location.Unknown}

  let mk_trivially_copyable = mk "trivially_copyable"

  let mk_no_move_operations = mk "no_move_operations"

  let mk_weak = mk "weak"

  (* [.annot = "Nonnull"], or [.annot = "GuardedBy"("mu")] with parameters: a SIL annotation, on a
     struct, a field, a result or a formal *)
  let mk_annot ?(params = []) class_name =
    {name= "annot"; values= [class_name]; params; loc= Location.Unknown}


  let find_annot {name; values} =
    match values with [class_name] when String.equal name "annot" -> Some class_name | _ -> None


  (* the annotation and its parameters *)
  let find_annot_with_params ({params} as attr) =
    Option.map (find_annot attr) ~f:(fun class_name -> (class_name, params))


  let is_async {name; values} = String.equal name "async" && List.is_empty values

  let is_hack_wrapper {name; values} = String.equal name "wrapper" && List.is_empty values

  let is_abstract {name; values} = String.equal name "abstract" && List.is_empty values

  let is_alias {name; values} =
    String.equal name "kind" && List.equal String.equal values ["typedef"]


  let is_closure_wrapper {name; values} =
    String.equal name "closure_wrapper" && List.is_empty values


  let is_weak_self_capture {name; values} =
    String.equal name "weak_self_capture" && List.is_empty values


  let is_const {name; values} = String.equal name "constant" && List.is_empty values

  (* the qualifiers of a C type written where a type takes attributes (a field, a local, a formal,
     a result): [.constant] (the name [is_const] reads), [.volatile] and [.restrict] *)
  let mk_const = mk "constant"

  let mk_volatile = mk "volatile"

  let mk_reference = mk "reference"

  let is_reference {name; values} = String.equal name "reference" && List.is_empty values

  let is_volatile {name; values} = String.equal name "volatile" && List.is_empty values

  let mk_restrict = mk "restrict"

  let is_restrict {name; values} = String.equal name "restrict" && List.is_empty values

  let is_curry {name; values} = String.equal name "curry" && List.is_empty values

  let is_final {name; values} = String.equal name "final" && List.is_empty values

  let is_notnull {name; values} = String.equal name "notnull" && List.is_empty values

  let mk_by_value = mk "by_value"

  let is_by_value {name; values} = String.equal name "by_value" && List.is_empty values

  let mk_const_pointee = mk "const_pointee"

  let is_const_pointee {name; values} = String.equal name "const_pointee" && List.is_empty values

  (* [.unused] on a C/C++ formal declared with the [unused] attribute, one of the procedure's
     [unused_formals] *)
  let mk_unused = mk "unused"

  let is_unused {name; values} = String.equal name "unused" && List.is_empty values

  let is_interface {name; values} =
    String.equal name "kind" && List.equal String.equal values ["interface"]


  let is_trait {name; values} = String.equal name "kind" && List.equal String.equal values ["trait"]

  let is_member {name; values} = String.equal name "member" && List.is_empty values

  let is_stored_none {name; values} =
    String.equal name "stored" && List.equal String.equal values ["none"]


  let is_union {name; values} = String.equal name "kind" && List.equal String.equal values ["union"]

  let is_trivially_copyable {name; values} =
    String.equal name "trivially_copyable" && List.is_empty values


  let is_no_move_operations {name; values} =
    String.equal name "no_move_operations" && List.is_empty values


  let is_static {name; values} = String.equal name "static" && List.is_empty values

  let is_variadic {name; values} = String.equal name "variadic" && List.is_empty values

  let is_weak {name; values} = String.equal name "weak" && List.is_empty values

  (* [.noreturn] on a procedure: it is known not to return, as the C [noreturn] attribute says *)
  let mk_noreturn = mk "noreturn"

  let is_noreturn {name; values} = String.equal name "noreturn" && List.is_empty values

  (* [.added_return_param] on a procedure: as the clang frontend does for a procedure returning a
     struct, a last formal was added for the returned value *)
  let mk_added_return_param = mk "added_return_param"

  let is_added_return_param {name; values} =
    String.equal name "added_return_param" && List.is_empty values


  (* [.synchronized] on a Java synchronized method *)
  let mk_synchronized = mk "synchronized"

  let is_synchronized {name; values} = String.equal name "synchronized" && List.is_empty values

  (* [.access = "private"] (or "protected", "public") on a procedure: its access, when it is not
     the default *)
  let access = "access"

  let mk_access value = {name= access; values= [value]; params= []; loc= Location.Unknown}

  let find_access {name; values} =
    match values with [value] when String.equal name access -> Some value | _ -> None


  (* [.instantiated_at = "<file>:<line>:<column>"] on a template instantiation: where it is first
     instantiated, which Pulse reports first in the trace of a copy it finds there. When that place
     is in a macro expansion, a second value ["<macro file>:<macro line>"] names where the macro
     is, which the report adds to the trace. *)
  let instantiated_at = "instantiated_at"

  let mk_instantiated_at ?macro value =
    {name= instantiated_at; values= value :: Option.to_list macro; params= []; loc= Location.Unknown}


  let find_instantiated_at {name; values} =
    if String.equal name instantiated_at then
      match values with
      | [value] ->
          Some (value, None)
      | [value; macro] ->
          Some (value, Some macro)
      | _ ->
          None
    else None


  (* [.nothrow] on a C++ constructor clang knows does not throw, [.nothrow = "false"] on one it
     knows may throw *)
  let nothrow = "nothrow"

  let mk_nothrow is_nothrow =
    { name= nothrow
    ; values= (if is_nothrow then [] else ["false"])
    ; params= []
    ; loc= Location.Unknown }


  let find_nothrow {name; values} =
    if String.equal name nothrow then
      match values with [] -> Some true | ["false"] -> Some false | _ -> None
    else None


  (* [.throws = "java.io.IOException", ...] on a Java method with a [throws] clause, the classes as
     the Java frontend names them *)
  let throws = "throws"

  let mk_throws exceptions = {name= throws; values= exceptions; params= []; loc= Location.Unknown}

  let find_throws {name; values} = Option.some_if (String.equal name throws) values

  (* a Java interface is [.kind = "interface"] and an abstract class [.abstract], as for Hack *)
  let mk_interface = {name= "kind"; values= ["interface"]; params= []; loc= Location.Unknown}

  let mk_abstract = mk "abstract"

  (* Objective-C. A class is declared [.kind = "objc_class"] and a protocol [.kind =
     "objc_protocol"]: a Textual type name does not tell them from a C struct *)
  let mk_objc_class = {name= "kind"; values= ["objc_class"]; params= []; loc= Location.Unknown}

  let is_objc_class {name; values} =
    String.equal name "kind" && List.equal String.equal values ["objc_class"]


  let mk_objc_protocol = {name= "kind"; values= ["objc_protocol"]; params= []; loc= Location.Unknown}

  let is_objc_protocol {name; values} =
    String.equal name "kind" && List.equal String.equal values ["objc_protocol"]


  let find_values attr_name {name; values} = Option.some_if (String.equal name attr_name) values

  let mk_values name values = {name; values; params= []; loc= Location.Unknown}

  (* [.objc_protocols = "P", "protocol Q", ...]: the protocols an Objective-C class adopts, each
     the name of a class or [protocol <name>] *)
  let mk_objc_protocols = mk_values "objc_protocols"

  let find_objc_protocols = find_values "objc_protocols"

  (* [.objc_exported = "<kind>", "<name>", "<class>", "<parameter>", ...]: a method an Objective-C
     interface declares, one attribute each: its kind ("instance" or "class"), its name, its class
     and the class of each parameter, each class as the text of a type argument, empty for none *)
  let mk_objc_exported = mk_values "objc_exported"

  let find_objc_exported = find_values "objc_exported"

  (* [.objc_copy], [.objc_strong], [.objc_weak]: a field of an Objective-C property declared so *)
  let mk_objc_copy = mk "objc_copy"

  let mk_objc_strong = mk "objc_strong"

  let mk_objc_weak = mk "objc_weak"

  let is_objc_copy {name; values} = String.equal name "objc_copy" && List.is_empty values

  let is_objc_strong {name; values} = String.equal name "objc_strong" && List.is_empty values

  let is_objc_weak {name; values} = String.equal name "objc_weak" && List.is_empty values

  (* [.objc_getter = "<class>", "<field>"] and [.objc_setter = ...] on the accessor of an
     Objective-C property *)
  let mk_objc_accessor ~getter ~class_name ~field =
    mk_values (if getter then "objc_getter" else "objc_setter") [class_name; field]


  let find_objc_accessor attr =
    match (find_values "objc_getter" attr, find_values "objc_setter" attr) with
    | Some [class_name; field], _ ->
        Some (`Getter, class_name, field)
    | _, Some [class_name; field] ->
        Some (`Setter, class_name, field)
    | _ ->
        None


  (* [.block = "<name>", "<mangled>"] on an Objective-C block, with [.block_class = "<class>"]
     (the text of a type argument) for the class of the method it is in *)
  let mk_block ~name ~mangled = mk_values "block" [name; mangled]

  let find_block attr =
    match find_values "block" attr with Some [name; mangled] -> Some (name, mangled) | _ -> None


  let mk_block_class class_name = mk_values "block_class" [class_name]

  let find_block_class attr =
    match find_values "block_class" attr with Some [class_name] -> Some class_name | _ -> None


  (* [.block_passed_to = "<callee>"] on a block passed to [callee], with [.noescape] when the
     parameter is [noescape] and [.in_outer_block] when the call is in another block *)
  let mk_block_passed_to callee = mk_values "block_passed_to" [callee]

  let find_block_passed_to attr =
    match find_values "block_passed_to" attr with Some [callee] -> Some callee | _ -> None


  (* Whether a procedure is one of its class's methods is written only where it differs from what
     the reader assumes (a Java definition is one and a Java declaration is not; a C, C++ or
     Objective-C procedure in a class is one): [.member] for one, [.member = "no"] for none, as the
     [dealloc] the clang frontend synthesizes for an Objective-C class *)
  let mk_not_member = {name= "member"; values= ["no"]; params= []; loc= Location.Unknown}

  let is_not_member {name; values} =
    String.equal name "member" && List.equal String.equal values ["no"]


  (* [.stored = "attributes"] on a declaration the module calls for which the frontend stored the
     attributes only, as for the [copy] a synthesized Objective-C property setter calls (see
     [mk_stored_none] for the marker) *)
  let mk_stored_attributes =
    {name= "stored"; values= ["attributes"]; params= []; loc= Location.Unknown}


  let is_stored_attributes {name; values} =
    String.equal name "stored" && List.equal String.equal values ["attributes"]


  let mk_noescape = mk "noescape"

  let is_noescape {name; values} = String.equal name "noescape" && List.is_empty values

  let mk_in_outer_block = mk "in_outer_block"

  let is_in_outer_block {name; values} = String.equal name "in_outer_block" && List.is_empty values

  (* [.sentinel = "<sentinel>", "<null position>"] on a C function with the [sentinel] attribute *)
  let sentinel = "sentinel"

  let mk_sentinel (sentinel_index, null_pos) =
    { name= sentinel
    ; values= [Int.to_string sentinel_index; Int.to_string null_pos]
    ; params= []
    ; loc= Location.Unknown }


  let find_sentinel {name; values} =
    match values with
    | [sentinel_index; null_pos] when String.equal name sentinel ->
        Option.both (Int.of_string_opt sentinel_index) (Int.of_string_opt null_pos)
    | _ ->
        None


  (* [.scalar_indexed_return = "<C>"] on a C++ method returning a reference to the element of the
     record [C] it indexes: the record as the text of a template argument *)
  let scalar_indexed_return = "scalar_indexed_return"

  let mk_scalar_indexed_return record =
    {name= scalar_indexed_return; values= [record]; params= []; loc= Location.Unknown}


  let find_scalar_indexed_return {name; values} =
    match values with
    | [record] when String.equal name scalar_indexed_return ->
        Some record
    | _ ->
        None


  (* [.code_block_exit = "<label>"] on the label of a node that opens a code block, the one that
     closes it *)
  let code_block_exit = "code_block_exit"

  let mk_code_block_exit label =
    {name= code_block_exit; values= [label]; params= []; loc= Location.Unknown}


  let find_code_block_exit {name; values} =
    match values with [label] when String.equal name code_block_exit -> Some label | _ -> None


  (* the SIL [Global_var] record of a global variable, on its declaration: [.translation_unit =
     "<file>"] when the variable is defined in that translation unit, and one attribute per flag
     whose value is not the default of [Pvar.mk_global] *)
  let translation_unit = "translation_unit"

  let mk_translation_unit file =
    {name= translation_unit; values= [file]; params= []; loc= Location.Unknown}


  let find_translation_unit {name; values} =
    match values with [file] when String.equal name translation_unit -> Some file | _ -> None


  type global_flag =
    | Constexpr
    | Ice
    | Not_pod
    | Static_local
    | Static_global
    | Constant_array
    | Const
    | Volatile
    | Weak
    | Thread_local

  let global_flag_name = function
    | Constexpr ->
        "constexpr"
    | Ice ->
        "ice"
    | Not_pod ->
        "not_pod"
    | Static_local ->
        "static_local"
    | Static_global ->
        "static_global"
    | Constant_array ->
        "constant_array"
    | Const ->
        "const"
    | Volatile ->
        "volatile"
    | Weak ->
        "weak"
    | Thread_local ->
        "thread_local"


  let mk_global_flag flag = mk (global_flag_name flag)

  let is_global_flag flag {name; values} =
    String.equal name (global_flag_name flag) && List.is_empty values


  (* the facts of a SIL local variable ([ProcAttributes.var_data]) that differ from the defaults,
     on its declaration: [local token: .empty_pod_reference_only Empty] *)
  type local_flag =
    | Modify_in_block
    | Local_constexpr
    | Declared_unused
    | Empty_pod_reference_only
    | Structured_binding
    | Cleanup

  let local_flag_name = function
    | Modify_in_block ->
        "modify_in_block"
    | Local_constexpr ->
        "constexpr"
    | Declared_unused ->
        "declared_unused"
    | Empty_pod_reference_only ->
        "empty_pod_reference_only"
    | Structured_binding ->
        "structured_binding"
    | Cleanup ->
        "cleanup"


  let mk_local_flag flag = mk (local_flag_name flag)

  let is_local_flag flag {name; values} =
    String.equal name (local_flag_name flag) && List.is_empty values


  (* the facts the frontends record on a procedure, one attribute each when it is not the default
     (its access is [.access]); on definitions and declarations alike: clang's on a C++ procedure,
     and javalib's on a Java method, that the compiler generated it ([.synthetic]) or that it is a
     bridge to a method with a more specific signature ([.bridge]) *)
  type proc_flag =
    | Implicit
    | Copy_ctor
    | Move_ctor
    | Copy_assignment
    | Virtual
    | Deleted
    | Const_member
    | Ret_constexpr
    | Empty_user_ctor
    | Coroutine
    | Synthetic
    | Bridge
    | Override
    | Ret_not_pod
    | Static_ctor
    | Native
    | Objc_arc

  let all_of_proc_flag =
    [ Implicit
    ; Copy_ctor
    ; Move_ctor
    ; Copy_assignment
    ; Virtual
    ; Deleted
    ; Const_member
    ; Ret_constexpr
    ; Empty_user_ctor
    ; Coroutine
    ; Synthetic
    ; Bridge
    ; Override
    ; Ret_not_pod
    ; Static_ctor
    ; Native
    ; Objc_arc ]


  let proc_flag_name = function
    | Implicit ->
        "implicit"
    | Copy_ctor ->
        "copy_ctor"
    | Move_ctor ->
        "move_ctor"
    | Copy_assignment ->
        "copy_assignment"
    | Virtual ->
        "virtual"
    | Deleted ->
        "deleted"
    | Const_member ->
        "const_member"
    | Ret_constexpr ->
        "ret_constexpr"
    | Empty_user_ctor ->
        "empty_user_ctor"
    | Coroutine ->
        "coroutine"
    | Synthetic ->
        "synthetic"
    | Bridge ->
        "bridge"
    | Override ->
        "override"
    | Ret_not_pod ->
        "ret_not_pod"
    | Static_ctor ->
        "static_ctor"
    | Native ->
        "native"
    | Objc_arc ->
        "objc_arc"


  let mk_proc_flag flag = mk (proc_flag_name flag)

  let is_proc_flag flag {name; values} =
    String.equal name (proc_flag_name flag) && List.is_empty values


  (* [.tmp = "<stamp>"]: the local is the temporary of the SIL ident with this stamp *)
  let mk_tmp stamp = {name= "tmp"; values= [Int.to_string stamp]; params= []; loc= Location.Unknown}

  let find_tmp {name; values} =
    match values with [stamp] when String.equal name "tmp" -> Int.of_string_opt stamp | _ -> None


  (* [.stride = "<bytes>"]: the stride of the array type written after it *)
  let mk_stride bytes =
    {name= "stride"; values= [Int.to_string bytes]; params= []; loc= Location.Unknown}


  let find_stride {name; values} =
    match values with
    | [bytes] when String.equal name "stride" ->
        Int.of_string_opt bytes |> Option.filter ~f:(fun n -> n >= 0)
    | _ ->
        None


  (* the name of a formal of a declaration, printed [name: typ] and never as an attribute *)
  let formal_name_attr = "formal_name"

  let mk_formal_name name =
    {name= formal_name_attr; values= [name]; params= []; loc= Location.Unknown}


  let find_formal_name {name; values} =
    match values with [v] when String.equal name formal_name_attr -> Some v | _ -> None


  let mk_python_args values = {name= "args"; values; params= []; loc= Location.Unknown}

  let find_python_args {name; values} = if String.equal name "args" then Some values else None

  let is_rust_reference {name; values} =
    String.equal name "rust_pointer" && List.equal String.equal values ["reference"]


  let is_rust_raw {name; values} =
    String.equal name "rust_pointer" && List.equal String.equal values ["pointer"]


  let is_rust_mut {name; values} =
    String.equal name "rust_mut" && List.equal String.equal values ["mut"]


  let is_rust_const {name; values} =
    String.equal name "rust_mut" && List.equal String.equal values ["const"]


  let mk_async = mk "async"

  let mk_closure_wrapper = mk "closure_wrapper"

  let mk_weak_self_capture = mk "weak_self_capture"

  let ptr_lvalue_reference = mk "lvalue_reference"

  let ptr_rvalue_reference = mk "rvalue_reference"

  let ptr_objc_weak = mk "weak"

  let ptr_unsafe_unretained = mk "unsafe_unretained"

  let ptr_autoreleasing = mk "autoreleasing"

  let ptr_nonull = mk "nonnull"

  let ptr_nullable = mk "nullable"

  let ptr_rust_reference =
    {name= "rust_pointer"; values= ["reference"]; params= []; loc= Location.Unknown}


  let ptr_rust_raw = {name= "rust_pointer"; values= ["pointer"]; params= []; loc= Location.Unknown}

  let ptr_rust_mut = {name= "rust_mut"; values= ["mut"]; params= []; loc= Location.Unknown}

  let ptr_rust_const = {name= "rust_mut"; values= ["const"]; params= []; loc= Location.Unknown}

  let mk_plain_name name = {name= "plain_name"; values= [name]; params= []; loc= Location.Unknown}

  let mk_mangled mangled = {name= "mangled"; values= [mangled]; params= []; loc= Location.Unknown}

  let get_mangled attr =
    if String.equal attr.name "mangled" then match attr.values with [m] -> Some m | _ -> None
    else None


  let mk_template_args text =
    {name= "template_args"; values= [text]; params= []; loc= Location.Unknown}


  let mk_template_mangled mangled =
    {name= "template_mangled"; values= [mangled]; params= []; loc= Location.Unknown}


  let get_template_mangled attr =
    if String.equal attr.name "template_mangled" then
      match attr.values with [m] -> Some m | _ -> None
    else None


  let get_template_args attr =
    if String.equal attr.name "template_args" then
      match attr.values with [text] -> Some text | _ -> None
    else None


  (* a variable a C++ lambda captures, in one value: its name ([plain] and the mangled part, empty
     for none), [by_ref] or [by_value], and its type as the text of a template argument, which keeps
     the kinds of its pointers: [a,a{0},by_ref,<.lvalue_reference *int>] *)
  let mk_captured ?(extras = []) ~plain ~mangled ~by_ref ~typ () =
    { name= "captured"
    ; values=
        String.concat ~sep:"," [plain; mangled; (if by_ref then "by_ref" else "by_value"); typ]
        :: extras
    ; params= []
    ; loc= Location.Unknown }


  (* what an Objective-C block's capture also records, after the first value: where the variable
     comes from ([from=<line>:<col>], with [from_file=<file>] when that is not the module's file and
     [from_macro=<file>:<line>] in a macro), the procedure whose formal it is ([formal=<procedure>]),
     what the procedure that builds the block finds about it ([context], with
     [checked_for_null] and [internal_pointer_of=<type>]), and the procedure the variable is of
     when it is not the procedure described ([of=<procedure>]: a block's captured variables are
     those of the procedure that builds it) *)
  let get_captured_extras attr =
    if String.equal attr.name "captured" then
      match attr.values with
      | _ :: extras ->
          List.map extras ~f:(fun extra ->
              match String.lsplit2 extra ~on:'=' with
              | Some (key, value) ->
                  (key, Some value)
              | None ->
                  (extra, None) )
      | [] ->
          []
    else []


  let get_captured attr =
    if String.equal attr.name "captured" then
      match attr.values with
      | value :: _ -> (
          let open IOption.Let_syntax in
          let* plain, rest = String.lsplit2 value ~on:',' in
          let* mangled, rest = String.lsplit2 rest ~on:',' in
          let* mode, typ = String.lsplit2 rest ~on:',' in
          match mode with
          | "by_ref" ->
              Some (plain, mangled, true, typ)
          | "by_value" ->
              Some (plain, mangled, false, typ)
          | _ ->
              None )
      | _ ->
          None
    else None


  let mk_method_offset offset =
    {name= "method_offset"; values= [Int.to_string offset]; params= []; loc= Location.Unknown}


  let get_plain_name attr =
    if String.equal attr.name "plain_name" then
      match attr.values with [name] -> Some name | _ -> None
    else None


  let get_method_offset attr =
    if String.equal attr.name "method_offset" then
      match attr.values with [offset] -> Int.of_string_opt offset | _ -> None
    else None


  (* each value is its own string, as [annot_value] reads them: [.args = "a", "b"] *)
  (* the printer of a type, for the class value of an annotation parameter; [Typ] sets it *)
  let pp_typ : (F.formatter -> typ -> unit) ref = ref (fun _ _ -> ())

  let pp_comma_list pp fmt l =
    F.pp_print_list ~pp_sep:(fun fmt () -> F.pp_print_string fmt ", ") pp fmt l


  (* a string, [true], [false], an enum constant [T.V], a class [<typ>], an array [{v, ...}] or an
     annotation ["Name"(params)] *)
  let rec pp_annot_value fmt = function
    | AnnotStr str ->
        F.fprintf fmt "\"%s\"" (String.escaped str)
    | AnnotBool b ->
        F.pp_print_bool fmt b
    | AnnotEnum (tname, value) ->
        F.fprintf fmt "%a.%a" TypeName.pp tname pp_name value
    | AnnotClass typ ->
        F.fprintf fmt "<%a>" !pp_typ typ
    | AnnotArray values ->
        F.fprintf fmt "{%a}" (pp_comma_list pp_annot_value) values
    | AnnotNested (class_name, params) ->
        F.fprintf fmt "\"%s\"(%a)" class_name (pp_comma_list pp_annot_param) params


  and pp_annot_param fmt {param_name; param_value} =
    match param_name with
    | None ->
        pp_annot_value fmt param_value
    | Some name ->
        F.fprintf fmt "%a = %a" pp_name name pp_annot_value param_value


  let pp fmt {name; values; params} =
    if List.is_empty values then F.fprintf fmt ".%s" name
    else (
      F.fprintf fmt ".%s = %a" name
        (pp_comma_list (fun fmt value -> F.fprintf fmt "\"%s\"" (String.escaped value)))
        values ;
      if not (List.is_empty params) then F.fprintf fmt "(%a)" (pp_comma_list pp_annot_param) params
      )


  let pp_with_loc fmt t = F.fprintf fmt "%a%a" pp t (Location.pp_optional true) t.loc
end

module Typ = struct
  (* SIL's integer and float kinds other than IInt and FFloat, which are [Int] and [Float] *)
  type nonrec int_kind = int_kind =
    | Char
    | SChar
    | UChar
    | Bool
    | Short
    | UShort
    | UInt
    | Long
    | ULong
    | LongLong
    | ULongLong
    | I128
    | U128
  [@@deriving equal, hash]

  type nonrec float_kind = float_kind = Double | LongDouble [@@deriving equal, hash]

  let all_of_int_kind =
    [Char; SChar; UChar; Bool; Short; UShort; UInt; Long; ULong; LongLong; ULongLong; I128; U128]


  let all_of_float_kind = [Double; LongDouble]

  type t = typ =
    | Int
    | Float
    | IntKind of int_kind
    | FloatKind of float_kind
    | Null
    | Void
    | Fun of function_prototype option
    | Ptr of t * Attr.t list
    | Struct of TypeName.t
    | Array of t * int option
    | Qualified of t * Attr.t list
  [@@deriving equal, hash]

  type nonrec function_prototype = function_prototype = {params_type: t list; return_type: t}
  [@@deriving equal, hash]

  (* the kinds as C writes them, as in [Typ.ikind_to_string] *)
  let int_kind_name = function
    | Char ->
        "char"
    | SChar ->
        "signed char"
    | UChar ->
        "unsigned char"
    | Bool ->
        "bool"
    | Short ->
        "short"
    | UShort ->
        "unsigned short"
    | UInt ->
        "unsigned int"
    | Long ->
        "long"
    | ULong ->
        "unsigned long"
    | LongLong ->
        "long long"
    | ULongLong ->
        "unsigned long long"
    | I128 ->
        "__int128"
    | U128 ->
        "unsigned __int128"


  let float_kind_name = function Double -> "double" | LongDouble -> "long double"

  (* the type [int<kind>] stands for; [int<int>] is [int] *)
  let int_of_kind_name = function
    | "int" ->
        Some Int
    | name ->
        List.find all_of_int_kind ~f:(fun k -> String.equal (int_kind_name k) name)
        |> Option.map ~f:(fun k -> IntKind k)


  (* the type [float<kind>] stands for; [float<float>] is [float] *)
  let float_of_kind_name = function
    | "float" ->
        Some Float
    | name ->
        List.find all_of_float_kind ~f:(fun k -> String.equal (float_kind_name k) name)
        |> Option.map ~f:(fun k -> FloatKind k)


  let rec pp fmt = function
    | Int ->
        F.pp_print_string fmt "int"
    | Float ->
        F.pp_print_string fmt "float"
    | IntKind k ->
        F.fprintf fmt "int<%s>" (int_kind_name k)
    | FloatKind k ->
        F.fprintf fmt "float<%s>" (float_kind_name k)
    | Null ->
        F.pp_print_string fmt "null"
    | Void ->
        F.pp_print_string fmt "void"
    | Fun None ->
        F.pp_print_string fmt "(fun _ -> _)"
    | Fun (Some {params_type; return_type}) ->
        F.fprintf fmt "(fun (%a) -> %a)" (Pp.comma_seq pp) params_type pp return_type
    | Ptr (typ, attributes) ->
        List.iter attributes ~f:(fun attr -> F.fprintf fmt "%a " Attr.pp attr) ;
        F.pp_print_char fmt '*' ;
        pp fmt typ
    | Qualified (typ, attributes) ->
        List.iter attributes ~f:(fun attr -> F.fprintf fmt "%a " Attr.pp attr) ;
        pp fmt typ
    | Struct name ->
        TypeName.pp fmt name
    | Array (((Ptr _ | Qualified _) as t), length) ->
        F.fprintf fmt "(%a)[%a]" pp t pp_array_length length
    | Array (typ, length) ->
        F.fprintf fmt "%a[%a]" pp typ pp_array_length length


  and pp_array_length fmt = function None -> () | Some n -> F.pp_print_int fmt n

  type annotated = {typ: t; attributes: Attr.t list}

  let is_annotated ~f {attributes} = List.exists ~f attributes

  let is_pointer typ = match typ with Ptr _ -> true | _ -> false

  let pp_annotated fmt {typ; attributes} =
    List.iter attributes ~f:(fun attr -> F.fprintf fmt "%a " Attr.pp attr) ;
    pp fmt typ


  let mk_ptr t = Ptr (t, [])

  let mk_without_attributes typ = {typ; attributes= []}

  let is_qualifier attr =
    Attr.is_const attr || Attr.is_volatile attr || Attr.is_restrict attr || Attr.is_reference attr


  let with_attrs attributes typ =
    match (typ, attributes) with
    | _, [] ->
        typ
    | Ptr (inner, existing_attrs), _ ->
        Ptr (inner, attributes @ existing_attrs)
    | Qualified (inner, existing_attrs), _ ->
        Qualified (inner, attributes @ existing_attrs)
    | _ ->
        Qualified (typ, attributes)


  (* [typ] itself when it has no qualifiers, as most types have none *)
  let rec strip_qualifiers typ =
    match typ with
    | Int | Float | IntKind _ | FloatKind _ | Null | Void | Fun None | Struct _ ->
        typ
    | Fun (Some {params_type; return_type}) ->
        let params_type' = List.map params_type ~f:strip_qualifiers in
        let return_type' = strip_qualifiers return_type in
        if
          phys_equal return_type' return_type
          && List.for_all2_exn params_type' params_type ~f:phys_equal
        then typ
        else Fun (Some {params_type= params_type'; return_type= return_type'})
    | Ptr (inner, attributes) ->
        let inner' = strip_qualifiers inner in
        if phys_equal inner' inner && not (List.exists attributes ~f:is_qualifier) then typ
        else Ptr (inner', List.filter attributes ~f:(fun attr -> not (is_qualifier attr)))
    | Array (elt, length) ->
        let elt' = strip_qualifiers elt in
        if phys_equal elt' elt then typ else Array (elt', length)
    | Qualified (inner, _) ->
        strip_qualifiers inner


  (* the stride written before an array type, as in [.stride = "8" pair[10]] *)
  let explicit_stride attributes = List.find_map attributes ~f:Attr.find_stride

  let rec c_lp64_size (typ : t) =
    match typ with
    | Int | Float | IntKind UInt ->
        Some 4
    | IntKind (Char | SChar | UChar | Bool) ->
        Some 1
    | IntKind (Short | UShort) ->
        Some 2
    | IntKind (Long | ULong | LongLong | ULongLong) | FloatKind Double | Ptr _ ->
        Some 8
    | IntKind (I128 | U128) | FloatKind LongDouble ->
        Some 16
    | Array (elt, Some length) ->
        Option.map (c_lp64_size elt) ~f:(fun size -> size * length)
    | Qualified ((Array (_, Some length) as array), attributes) -> (
      match explicit_stride attributes with
      | Some stride ->
          Some (stride * length)
      | None ->
          c_lp64_size array )
    | Qualified (typ, _) ->
        c_lp64_size typ
    | Array (_, None) | Struct _ | Void | Null | Fun _ ->
        None


  let any_type_llvm = Struct TypeName.{name= BaseTypeName.swift_any_type_name; args= []}

  let any_type_swift = Struct (TypeName.mk_swift_type_name BaseTypeName.swift_any_type_name.value)
end

let () = Attr.pp_typ := Typ.pp

module TemplateArg = struct
  type t =
    | Type of Typ.annotated
    | Int of Z.t
    | Null
    | NullPtr
    | Opaque
    | Structural of Typ.annotated * string

  let pp_unquoted fmt = function
    | Type typ ->
        Typ.pp_annotated fmt typ
    | Int i ->
        Z.pp_print fmt i
    | Null ->
        F.pp_print_string fmt "null"
    | NullPtr ->
        F.pp_print_string fmt "nullptr"
    | Opaque ->
        F.pp_print_string fmt "?"
    | Structural (typ, value) ->
        F.fprintf fmt "%a: %S" Typ.pp_annotated typ value


  (* a template argument is read back as Textual wherever it is printed, in a type name or in a
     [.template_args] string, so the names in it are written as in a module, quoted when needed *)
  let pp fmt arg =
    let previous = !quote_names in
    quote_names := true ;
    Exn.protect ~f:(fun () -> pp_unquoted fmt arg) ~finally:(fun () -> quote_names := previous)


  (* a blank after [<] when the first argument is a negative integer, as in TypeName.pp *)
  let pp_list fmt args =
    let blank = match args with Int i :: _ when Z.sign i < 0 -> " " | _ -> "" in
    F.fprintf fmt "<%s%a>" blank (Pp.comma_seq pp) args


  let to_type_name = function
    | Type {typ= Struct name; attributes= []} ->
        name
    | NullPtr ->
        TypeName.of_string_no_dot_escape "nullptr"
    | arg ->
        TypeName.of_template_arg_text (F.asprintf "%a" pp arg)
end

module Ident : sig
  type t [@@deriving equal]

  val to_ssa_var : t -> VarName.t

  val to_temp_var : t -> VarName.t

  val of_int : int -> t

  val to_int : t -> int

  val discarded : t

  val is_discarded : t -> bool

  val pp : F.formatter -> t -> unit

  module Map : Stdlib.Map.S with type key = t

  module Set : Stdlib.Set.S with type elt = t

  (* We assume idents are totally ordered.
     [next id] returns an ident that is strictly greater than [id] wrt this order. *)
  val next : t -> t

  (* [fresh set] returns an ident that is strictly greater than all idents in [set] *)
  val fresh : Set.t -> t
end = struct
  type t = int [@@deriving equal]

  let to_ssa_var id = Printf.sprintf "__SSA%d" id |> VarName.of_string

  let to_temp_var id = Printf.sprintf "__TEMP%d" id |> VarName.of_string

  let of_int id = id

  let to_int id = id

  (* the identifier of a load whose value is discarded, written [_] *)
  let discarded = -1

  let is_discarded id = Int.equal id discarded

  let pp fmt id = if is_discarded id then F.pp_print_char fmt '_' else F.fprintf fmt "n%d" id

  module Map = IInt.Map
  module Set = IInt.Set

  let fresh set = 1 + (Set.max_elt_opt set |> Option.value ~default:(-1))

  let next i = i + 1
end

module Const = struct
  type t = Int of Z.t | Null | Str of string | Float of float

  let pp fmt = function
    | Int i ->
        F.pp_print_string fmt (Z.to_string i)
    | Null ->
        F.pp_print_string fmt "null"
    | Str str ->
        F.fprintf fmt "\"%s\"" (String.escaped str)
    | Float f ->
        F.pp_print_float fmt f
end

let pp_list_with_comma pp fmt l = Pp.seq ~sep:", " pp fmt l

module ProcSig = struct
  module T = struct
    type t =
      | Hack of {qualified_name: QualifiedProcName.t; arity: int option}
      | Other of {qualified_name: QualifiedProcName.t}
    [@@deriving equal, hash, show {with_path= false}]
  end

  include T

  let to_qualified_procname = function
    | Hack {qualified_name} | Other {qualified_name} ->
        qualified_name


  let arity = function Hack {arity} -> arity | Other _ -> None

  let map_arity procsig ~f =
    match procsig with
    | Hack {qualified_name; arity= Some arity} ->
        Hack {qualified_name; arity= Some (f arity)}
    | Hack {arity= None} | Other _ ->
        procsig


  let incr_arity procsig = map_arity procsig ~f:(( + ) 1)

  let decr_arity procsig n = map_arity procsig ~f:(fun arity -> arity - n)

  let is_hack_init = function
    | Hack {qualified_name} ->
        QualifiedProcName.is_hack_init qualified_name
    | Other _ ->
        false


  module Hashtbl = Hashtbl.Make (T)
end

module ProcDecl = struct
  type t =
    { qualified_name: QualifiedProcName.t
    ; formals_types: Typ.annotated list option
    ; result_type: Typ.annotated
    ; attributes: Attr.t list }

  let formals_or_die ?(context = "<no context>") {qualified_name; formals_types} =
    Option.value_or_thunk formals_types ~default:(fun () ->
        L.die InternalError "List of formals is unknown in %a: %s" QualifiedProcName.pp
          qualified_name context )


  let to_sig {qualified_name; formals_types} = function
    | Lang.Hack ->
        ProcSig.Hack {qualified_name; arity= Option.map formals_types ~f:List.length}
    | Lang.Python | Lang.Java | Lang.C | Lang.Rust | Lang.Swift | Lang.ObjectiveC ->
        ProcSig.Other {qualified_name}


  (* a formal of a declaration that has a name is printed [name: typ], as a formal of a definition *)
  let pp_formal fmt ({attributes} as annotated : Typ.annotated) =
    match List.find_map attributes ~f:Attr.find_formal_name with
    | Some name ->
        let attributes =
          List.filter attributes ~f:(fun attr -> Option.is_none (Attr.find_formal_name attr))
        in
        F.fprintf fmt "%a: %a" pp_name name Typ.pp_annotated {annotated with attributes}
    | None ->
        Typ.pp_annotated fmt annotated


  let pp_formals fmt formals =
    match formals with
    | None ->
        F.fprintf fmt "..."
    | Some formals ->
        pp_list_with_comma pp_formal fmt formals


  let pp fmt {qualified_name; formals_types; result_type; attributes} =
    List.iter attributes ~f:(fun attr -> F.fprintf fmt "%a " Attr.pp attr) ;
    F.fprintf fmt "%a(%a) : %a" QualifiedProcName.pp qualified_name pp_formals formals_types
      Typ.pp_annotated result_type


  let make_toplevel_name string loc : QualifiedProcName.t =
    let name : ProcName.t = {value= string; loc} in
    {enclosing_class= TopLevel; name; metadata= None}


  let make_builtin_name string loc : QualifiedProcName.t =
    let name : ProcName.t = {value= string; loc} in
    {enclosing_class= Enclosing TypeName.hack_builtin; name; metadata= None}


  let allocate_object_name = make_toplevel_name builtin_allocate Location.Unknown

  let malloc_name = make_toplevel_name builtin_malloc Location.Unknown

  let swift_alloc_name = make_toplevel_name builtin_swift_alloc Location.Unknown

  let objc_alloc_name = make_toplevel_name builtin_objc_alloc Location.Unknown

  let free_name = make_toplevel_name builtin_free Location.Unknown

  let cfun_name = make_toplevel_name builtin_cfun Location.Unknown

  let unassigned_name = make_toplevel_name builtin_unassigned Location.Unknown

  let exn_name = make_toplevel_name builtin_exn Location.Unknown

  let class_const_name = make_toplevel_name builtin_class Location.Unknown

  let sizeof_name = make_toplevel_name builtin_sizeof Location.Unknown

  let assert_fail_name = make_toplevel_name builtin_assert_fail Location.Unknown

  let allocate_array_name = make_toplevel_name builtin_allocate_array Location.Unknown

  let lazy_class_initialize_builtin =
    make_toplevel_name builtin_lazy_class_initialize Location.Unknown


  let get_lazy_class_name = make_toplevel_name builtin_get_lazy_class Location.Unknown

  let cast_name = make_toplevel_name builtin_cast Location.Unknown

  let generics_constructor = make_builtin_name builtin_generics_constructor Location.Unknown

  let instanceof_name = make_toplevel_name builtin_instanceof Location.Unknown

  let checkcast_name = make_toplevel_name builtin_checkcast Location.Unknown

  let boxnew_name = make_toplevel_name builtin_boxnew Location.Unknown

  let boxdrop_name = make_toplevel_name builtin_boxdrop Location.Unknown

  let rust_retag_name = make_toplevel_name builtin_rust_retag Location.Unknown

  let unop_table : (Unop.t * string) list =
    [(Neg, "__sil_neg"); (BNot, "__sil_bnot"); (LNot, "__sil_lnot")]


  let inverse_assoc_list l = List.map l ~f:(fun (a, b) -> (b, a))

  let unop_inverse_table = inverse_assoc_list unop_table

  let of_unop unop =
    let value = List.Assoc.find_exn ~equal:Unop.equal unop_table unop in
    make_toplevel_name value Location.Unknown


  let to_unop ({enclosing_class; name} : QualifiedProcName.t) : Unop.t option =
    match enclosing_class with
    | TopLevel ->
        List.Assoc.find ~equal:String.equal unop_inverse_table name.value
    | _ ->
        None


  let inverse_assoc_list l = List.map l ~f:(fun (a, b) -> (b, a))

  let unop_inverse_table = inverse_assoc_list unop_table

  let binop_table : (Binop.t * string) list =
    [ (PlusA None, "__sil_plusa")
    ; (PlusA (Some IChar), "__sil_plusa_char")
    ; (PlusA (Some ISChar), "__sil_plusschar")
    ; (PlusA (Some IUChar), "__sil_plusa_uchar")
    ; (PlusA (Some IBool), "__sil_plusa_bool")
    ; (PlusA (Some IInt), "__sil_plusa_int")
    ; (PlusA (Some IUInt), "__sil_plusa_uint")
    ; (PlusA (Some IShort), "__sil_plusa_short")
    ; (PlusA (Some IUShort), "__sil_plusa_ushort")
    ; (PlusA (Some ILong), "__sil_plusa_long")
    ; (PlusA (Some IULong), "__sil_plusa_ulong")
    ; (PlusA (Some ILongLong), "__sil_plusa_longlong")
    ; (PlusA (Some IULongLong), "__sil_plusa_ulonglong")
    ; (PlusA (Some I128), "__sil_plusa_128")
    ; (PlusA (Some IU128), "__sil_plusa_u128")
    ; (PlusPI, "__sil_pluspi")
    ; (MinusA None, "__sil_minusa")
    ; (MinusA (Some IChar), "__sil_minusa_char")
    ; (MinusA (Some ISChar), "__sil_minusa_schar")
    ; (MinusA (Some IUChar), "__sil_minusa_uchar")
    ; (MinusA (Some IBool), "__sil_minusa_bool")
    ; (MinusA (Some IInt), "__sil_minusa_int")
    ; (MinusA (Some IUInt), "__sil_minusa_uint")
    ; (MinusA (Some IShort), "__sil_minusa_short")
    ; (MinusA (Some IUShort), "__sil_minusa_ushort")
    ; (MinusA (Some ILong), "__sil_minusa_long")
    ; (MinusA (Some IULong), "__sil_minusa_ulong")
    ; (MinusA (Some ILongLong), "__sil_minusa_longlong")
    ; (MinusA (Some IULongLong), "__sil_minusa_ulonglong")
    ; (MinusA (Some I128), "__sil_minusa_128")
    ; (MinusA (Some IU128), "__sil_minusa_u128")
    ; (MinusPI, "__sil_minuspi")
    ; (MinusPP, "__sil_minuspp")
    ; (Mult None, "__sil_mult")
    ; (Mult (Some IChar), "__sil_mult_char")
    ; (Mult (Some ISChar), "__sil_mult_schar")
    ; (Mult (Some IUChar), "__sil_mult_uchar")
    ; (Mult (Some IBool), "__sil_mult_bool")
    ; (Mult (Some IInt), "__sil_mult_int")
    ; (Mult (Some IUInt), "__sil_mult_uint")
    ; (Mult (Some IShort), "__sil_mult_short")
    ; (Mult (Some IUShort), "__sil_mult_ushort")
    ; (Mult (Some ILong), "__sil_mult_long")
    ; (Mult (Some IULong), "__sil_mult_ulong")
    ; (Mult (Some ILongLong), "__sil_mult_longlong")
    ; (Mult (Some IULongLong), "__sil_mult_ulonglong")
    ; (Mult (Some I128), "__sil_mult_128")
    ; (Mult (Some IU128), "__sil_mult_u128")
    ; (DivI, "__sil_divi")
    ; (DivF, "__sil_divf")
    ; (Mod, "__sil_mod")
    ; (Shiftlt, "__sil_shiftlt")
    ; (Shiftrt, "__sil_shiftrt")
    ; (Lt, "__sil_lt")
    ; (Gt, "__sil_gt")
    ; (Le, "__sil_le")
    ; (Ge, "__sil_ge")
    ; (Eq, "__sil_eq")
    ; (Ne, "__sil_ne")
    ; (BAnd, "__sil_band")
    ; (BXor, "__sil_bxor")
    ; (BOr, "__sil_bor")
    ; (LAnd, "__sil_land")
    ; (LOr, "__sil_lor") ]


  let binop_map = Map.Poly.of_alist_exn binop_table

  let of_binop binop =
    let value = Map.Poly.find_exn binop_map binop in
    make_toplevel_name value Location.Unknown


  let binop_inverse_map = inverse_assoc_list binop_table |> Map.Poly.of_alist_exn

  let is_allocate_object_builtin qualified_name =
    QualifiedProcName.equal allocate_object_name qualified_name


  let is_malloc_builtin qualified_name = QualifiedProcName.equal malloc_name qualified_name

  let is_free_builtin qualified_name = QualifiedProcName.equal free_name qualified_name

  let is_swift_alloc_builtin qualified_name =
    QualifiedProcName.equal swift_alloc_name qualified_name


  let is_objc_alloc_builtin qualified_name = QualifiedProcName.equal objc_alloc_name qualified_name

  let is_assert_fail_builtin qualified_name =
    QualifiedProcName.equal assert_fail_name qualified_name


  let is_cfun_builtin qualified_name = QualifiedProcName.equal cfun_name qualified_name

  let is_unassigned_builtin qualified_name = QualifiedProcName.equal unassigned_name qualified_name

  let is_exn_builtin = QualifiedProcName.equal exn_name

  let is_class_const_builtin = QualifiedProcName.equal class_const_name

  let is_sizeof_builtin qualified_name = QualifiedProcName.equal sizeof_name qualified_name

  let is_allocate_array_builtin qualified_name =
    QualifiedProcName.equal allocate_array_name qualified_name


  let is_lazy_class_initialize_builtin qualified_name =
    QualifiedProcName.equal lazy_class_initialize_builtin qualified_name


  let is_get_lazy_class_builtin qualified_name =
    QualifiedProcName.equal get_lazy_class_name qualified_name


  let is_generics_constructor_builtin = QualifiedProcName.equal generics_constructor

  let is_cast_builtin = QualifiedProcName.equal cast_name

  let is_instanceof_builtin = QualifiedProcName.equal instanceof_name

  let is_checkcast_builtin = QualifiedProcName.equal checkcast_name

  let is_type_builtin qualified_name =
    is_allocate_object_builtin qualified_name
    || is_allocate_array_builtin qualified_name
    || is_get_lazy_class_builtin qualified_name
    || is_lazy_class_initialize_builtin qualified_name
    || is_instanceof_builtin qualified_name
    || is_checkcast_builtin qualified_name


  let is_side_effect_free_sil_expr ({enclosing_class; name} as qualified_name : QualifiedProcName.t)
      =
    is_cast_builtin qualified_name || is_cfun_builtin qualified_name
    || is_unassigned_builtin qualified_name
    || is_sizeof_builtin qualified_name || is_exn_builtin qualified_name
    || is_class_const_builtin qualified_name
    ||
    match enclosing_class with
    | TopLevel ->
        let name = name.value in
        List.Assoc.mem ~equal:String.equal unop_inverse_table name
        || Map.Poly.mem binop_inverse_map name
    | _ ->
        false


  let is_not_regular_proc proc = is_type_builtin proc || is_side_effect_free_sil_expr proc

  let to_binop ({enclosing_class; name} : QualifiedProcName.t) : Binop.t option =
    match enclosing_class with TopLevel -> Map.Poly.find binop_inverse_map name.value | _ -> None


  let is_curry_invoke {qualified_name= {name}; attributes} =
    String.equal name.value "__invoke" && List.exists attributes ~f:Attr.is_curry


  let is_variadic {formals_types} =
    Option.value_map formals_types ~default:false
      ~f:(List.exists ~f:(Typ.is_annotated ~f:Attr.is_variadic))


  (* a C variadic procedure, [declare .variadic f(...)]: at least its formals, and the extra
     arguments as they are given *)
  let is_c_variadic {attributes} = List.exists attributes ~f:Attr.is_variadic

  let unop_builtins = List.unzip unop_table |> snd

  let binop_builtins = Map.Poly.keys binop_inverse_map

  let builtins =
    let builtins =
      [ builtin_allocate
      ; builtin_assert_fail
      ; builtin_malloc
      ; builtin_free
      ; builtin_allocate_array
      ; builtin_lazy_class_initialize
      ; builtin_generics_constructor
      ; builtin_cast
      ; builtin_get_lazy_class
      ; builtin_instanceof
      ; builtin_checkcast ]
    in
    builtins @ unop_builtins @ binop_builtins


  let builtins_swift =
    [builtin_assert_fail; builtin_swift_alloc; builtin_objc_alloc] @ unop_builtins @ binop_builtins


  let builtins_rust =
    [builtin_free; builtin_malloc; builtin_boxnew; builtin_boxdrop; builtin_rust_retag]


  (* SIL metadata instructions (Sil.instr_metadata) have no Textual syntax. The Textual conversion of
     C and Java captures prints each one as a call to [__sil_metadata_<kind>], and these calls are
     read back as the metadata instruction, not as calls. *)
  let sil_metadata_prefix = "__sil_metadata_"

  let sil_metadata_kinds =
    [ "abstract"
    ; "catch_entry"
    ; "exit_scope"
    ; "nullify"
    ; "loop_back_edge"
    ; "loop_entry"
    ; "loop_exit"
    ; "skip"
    ; "try_entry"
    ; "try_exit"
    ; "unevaluated_mention"
    ; "variable_lifetime_begins" ]


  let sil_metadata_name kind =
    if not (List.mem sil_metadata_kinds kind ~equal:String.equal) then
      L.die InternalError "unknown SIL metadata kind %s" kind ;
    make_toplevel_name (sil_metadata_prefix ^ kind) Location.Unknown


  let sil_metadata_kind ({enclosing_class; name} : QualifiedProcName.t) lang =
    match (enclosing_class, (lang : Lang.t)) with
    | TopLevel, (C | Java) ->
        String.chop_prefix name.value ~prefix:sil_metadata_prefix
        |> Option.filter ~f:(List.mem sil_metadata_kinds ~equal:String.equal)
    | _ ->
        None


  let is_sil_metadata_builtin proc lang = Option.is_some (sil_metadata_kind proc lang)

  let is_builtin (proc : QualifiedProcName.t) lang =
    is_sil_metadata_builtin proc lang
    ||
    match lang with
    | Lang.C ->
        List.mem builtins ~equal:String.equal proc.name.value
    | Lang.Swift ->
        List.mem builtins_swift ~equal:String.equal proc.name.value
    | Lang.Rust ->
        List.mem builtins_rust ~equal:String.equal proc.name.value
    | _ ->
        false
end

module FieldDecl = struct
  type t = {qualified_name: qualified_fieldname; typ: Typ.t; attributes: Attr.t list}

  (* a field a struct inherits from a base class names that class, [Base.f: int]: the Java and
     clang frontends list a class's inherited fields with its own, and a class may inherit two
     fields of the same name, or hide one. A field of no known class ([?], as in the closures the
     transformations make) is written as before. *)
  let pp ~struct_name fmt {qualified_name; typ; attributes} =
    let annotated_typ : Typ.annotated = {typ; attributes} in
    if
      not
        ( TypeName.equal qualified_name.enclosing_class struct_name
        || TypeName.equal qualified_name.enclosing_class TypeName.wildcard )
    then F.fprintf fmt "%a." TypeName.pp qualified_name.enclosing_class ;
    F.fprintf fmt "%a: %a" FieldName.pp qualified_name.name Typ.pp_annotated annotated_typ
end

module Struct = struct
  type t =
    { name: TypeName.t
    ; supers: TypeName.t list
    ; fields: FieldDecl.t list
    ; attributes: Attr.t list
    ; loc: Location.t }

  (* the location is printed after the declaration by [Module.pp], as it is printed after a
     procedure's closing brace *)
  let pp fmt {name; supers; fields; attributes; loc= _} =
    let pp_fields =
      Pp.seq ~print_env:Pp.text_break ~sep:";" (fun fmt ->
          F.fprintf fmt "%a" (FieldDecl.pp ~struct_name:name) )
    in
    let pp_supers =
      Pp.seq ~print_env:Pp.text_break ~sep:"," (fun fmt -> F.fprintf fmt "%a" TypeName.pp)
    in
    (* the attributes come after [=], where the grammar reads them *)
    let pp_attributes fmt =
      List.iter attributes ~f:(fun attr -> F.fprintf fmt "%a " Attr.pp attr)
    in
    if List.exists attributes ~f:Attr.is_alias && List.is_empty fields && not (List.is_empty supers)
    then
      (* a typedef, [type T equals T1, T2]: the parser records it as a struct without fields, whose
         supers are the aliased types *)
      let attributes = List.filter attributes ~f:(fun attr -> not (Attr.is_alias attr)) in
      F.fprintf fmt "%a equals %a%a" TypeName.pp name
        (F.pp_print_list ~pp_sep:(fun fmt () -> F.pp_print_string fmt ", ") TypeName.pp)
        supers
        (fun fmt -> List.iter ~f:(F.fprintf fmt " %a" Attr.pp))
        attributes
    else if List.is_empty supers then
      F.fprintf fmt "%a = %t{@[<hov>%a@]}" TypeName.pp name pp_attributes pp_fields fields
    else
      F.fprintf fmt "%a extends @[<hov>%a@] = %t{@[<hov>%a@]}" TypeName.pp name pp_supers supers
        pp_attributes pp_fields fields
end

module rec Exp : sig
  type call_kind = Virtual | NonVirtual [@@deriving equal]

  type t =
    | Var of Ident.t  (** pure variable: it is not an lvalue *)
    | Load of {exp: t; typ: Typ.t option}
    | Lvar of VarName.t  (** the address of a program variable *)
    | Field of {exp: t; field: qualified_fieldname}  (** field offset *)
    | Index of t * t  (** an array index offset: [exp1[exp2]] *)
    | Const of Const.t
    | If of {cond: BoolExp.t; then_: t; else_: t}
    | Call of
        { proc: QualifiedProcName.t
        ; args: t list
        ; kind: call_kind
        ; attributes: Attr.t list  (** See [Textual.mli]. *)
        ; arg_types: Typ.t option list  (** See [Textual.mli]. *) }
    | Closure of
        { proc: QualifiedProcName.t
        ; captured: t list
        ; params: VarName.t list
        ; attributes: Attr.t list }
    | Apply of {closure: t; args: t list}
    | Typ of Typ.t

  val call_non_virtual : QualifiedProcName.t -> t list -> t

  val call_virtual : QualifiedProcName.t -> t -> t list -> t

  val call_sig : QualifiedProcName.t -> int -> Lang.t -> ProcSig.t

  val contain_regular_call : t -> bool

  val allocate_object : TypeName.t -> t

  val not : t -> t

  val cast : Typ.t -> t -> t

  val vars : t -> Ident.Set.t

  val is_zero_exp : t -> bool

  val is_one_exp : t -> bool

  val pp : F.formatter -> t -> unit
end = struct
  (* TODO(T133190934) *)
  type call_kind = Virtual | NonVirtual [@@deriving equal]

  type t =
    | Var of Ident.t
    | Load of {exp: t; typ: Typ.t option}
    | Lvar of VarName.t
    | Field of {exp: t; field: qualified_fieldname}
    | Index of t * t
    (*  | Sizeof of sizeof_data *)
    | Const of Const.t
    | If of {cond: BoolExp.t; then_: t; else_: t}
    | Call of
        { proc: QualifiedProcName.t
        ; args: t list
        ; kind: call_kind
        ; attributes: Attr.t list
        ; arg_types: Typ.t option list }
    | Closure of
        { proc: QualifiedProcName.t
        ; captured: t list
        ; params: VarName.t list
        ; attributes: Attr.t list }
    | Apply of {closure: t; args: t list}
    | Typ of Typ.t

  let call_non_virtual proc args = Call {proc; args; kind= NonVirtual; attributes= []; arg_types= []}

  let call_virtual proc recv args =
    Call {proc; args= recv :: args; kind= Virtual; attributes= []; arg_types= []}


  let call_sig qualified_name nb_args = function
    | Lang.Hack ->
        ProcSig.Hack {qualified_name; arity= Some nb_args}
    | Lang.Python | Lang.Java | Lang.C | Lang.Rust | Lang.Swift | Lang.ObjectiveC ->
        ProcSig.Other {qualified_name}


  let lnot_proc = ProcDecl.of_unop Unop.LNot

  let is_not = function
    | Call {proc; args= [arg]; kind= NonVirtual} when QualifiedProcName.equal lnot_proc proc ->
        Some arg
    | _ ->
        None


  let not exp = match is_not exp with Some arg -> arg | _ -> call_non_virtual lnot_proc [exp]

  let cast typ exp = call_non_virtual ProcDecl.cast_name [Typ typ; exp]

  let is_zero_exp exp = match exp with Const (Int i) -> Z.equal i Z.zero | _ -> false

  let is_one_exp exp = match exp with Const (Int i) -> Z.equal i Z.one | _ -> false

  let allocate_object typename =
    Call
      { proc= ProcDecl.allocate_object_name
      ; args= [Typ (Typ.Struct typename)]
      ; kind= NonVirtual
      ; attributes= []
      ; arg_types= [] }


  let pp_fun_attributes fmt = function [] -> () | l -> List.iter l ~f:(Attr.pp fmt)

  let rec pp fmt = function
    | Apply {closure; args} ->
        F.fprintf fmt "%a%a" pp closure pp_list args
    | Var id ->
        Ident.pp fmt id
    | Load {exp= Lvar x; typ= None} ->
        F.fprintf fmt "%a" VarName.pp x
    | Load {exp; typ= None} ->
        F.fprintf fmt "[%a]" pp exp
    | Load {exp; typ= Some typ} ->
        F.fprintf fmt "[%a:%a]" pp exp Typ.pp typ
    | Lvar x ->
        F.fprintf fmt "&%a" VarName.pp x
    | Field {exp; field} ->
        (* a space after a number: [0.item.node] would lex as the float [0.] *)
        let sep = match exp with Const (Int _ | Float _) -> " ." | _ -> "." in
        F.fprintf fmt "%a%s%a.%a" pp exp sep TypeName.pp field.enclosing_class FieldName.pp
          field.name
    | Index (e1, e2) ->
        F.fprintf fmt "%a[%a]" pp e1 pp e2
    | Const c ->
        Const.pp fmt c
    | If {cond; then_; else_} ->
        F.fprintf fmt "(if %a then %a else %a)" BoolExp.pp cond pp then_ pp else_
    | Call {proc; args; kind; attributes; arg_types} -> (
        let pp_attributes fmt = List.iter attributes ~f:(F.fprintf fmt "%a " Attr.pp) in
        let typed_args =
          match List.zip args arg_types with
          | Ok typed_args ->
              typed_args
          | Unequal_lengths ->
              List.map args ~f:(fun arg -> (arg, None))
        in
        match kind with
        | Virtual -> (
          match typed_args with
          | (recv, _) :: other ->
              F.fprintf fmt "%t%a.%a%a" pp_attributes pp recv QualifiedProcName.pp proc
                pp_typed_list other
          | _ ->
              L.die InternalError "virtual call with 0 args: %a" QualifiedProcName.pp proc )
        | NonVirtual ->
            F.fprintf fmt "%t%a%a" pp_attributes QualifiedProcName.pp proc pp_typed_list typed_args
        )
    | Closure {proc; captured; params; attributes} ->
        let captured_and_params =
          captured @ List.map params ~f:(fun varname -> Load {exp= Lvar varname; typ= None})
        in
        F.fprintf fmt "@[<hov>%afun (%a) -> %a(%a)@]" pp_fun_attributes attributes
          (pp_list_with_comma VarName.pp) params QualifiedProcName.pp proc (pp_list_with_comma pp)
          captured_and_params
    | Typ typ ->
        F.fprintf fmt "<%a>" Typ.pp typ


  and pp_list fmt l = F.fprintf fmt "(%a)" (pp_list_with_comma pp) l

  and pp_typed_arg fmt = function
    | arg, None ->
        pp fmt arg
    | arg, Some typ ->
        F.fprintf fmt "%a : %a" pp arg Typ.pp typ


  and pp_typed_list fmt l = F.fprintf fmt "(%a)" (pp_list_with_comma pp_typed_arg) l

  let rec contain_regular_call exp =
    match exp with
    | Var _ | Lvar _ | Const _ | Typ _ ->
        false
    | Load {exp} | Field {exp} ->
        contain_regular_call exp
    | Index (exp1, exp2) ->
        contain_regular_call exp1 || contain_regular_call exp2
    | If {cond; then_; else_} ->
        BoolExp.contain_regular_call cond || contain_regular_call then_
        || contain_regular_call else_
    | Call {proc; args} ->
        Stdlib.not (ProcDecl.is_not_regular_proc proc) || List.exists args ~f:contain_regular_call
    | Apply {closure; args} ->
        contain_regular_call closure || List.exists args ~f:contain_regular_call
    | Closure {captured} ->
        List.exists captured ~f:contain_regular_call


  let vars exp =
    let rec vars_aux acc exp =
      match exp with
      | Var id ->
          Ident.Set.add id acc
      | Lvar _ | Const _ | Typ _ ->
          acc
      | Load {exp} | Field {exp} ->
          vars_aux acc exp
      | If {cond; then_; else_} ->
          Ident.Set.union acc (vars_aux (vars_aux (BoolExp.vars cond) then_) else_)
      | Index (exp1, exp2) ->
          vars_aux (vars_aux acc exp1) exp2
      | Apply {closure; args} ->
          List.fold args ~init:(vars_aux acc closure) ~f:vars_aux
      | Call {args} ->
          List.fold args ~init:acc ~f:vars_aux
      | Closure {captured} ->
          List.fold captured ~init:acc ~f:vars_aux
    in
    vars_aux Ident.Set.empty exp
end

and BoolExp : sig
  type t = Exp of Exp.t | Not of t | And of t * t | Or of t * t

  val contain_regular_call : t -> bool

  val pp : F.formatter -> t -> unit [@@warning "-unused-value-declaration"]

  val vars : t -> Ident.Set.t
end = struct
  type t = Exp of Exp.t | Not of t | And of t * t | Or of t * t

  let rec pp fmt bexp =
    match bexp with
    | Exp exp ->
        Exp.pp fmt exp
    | Not bexp ->
        F.fprintf fmt "!(%a)" pp bexp
    | And (bexp1, bexp2) ->
        F.fprintf fmt "(%a) && (%a)" pp bexp1 pp bexp2
    | Or (bexp1, bexp2) ->
        F.fprintf fmt "(%a) || (%a)" pp bexp1 pp bexp2


  let rec contain_regular_call bexp =
    match bexp with
    | Exp exp ->
        Exp.contain_regular_call exp
    | Not bexp ->
        contain_regular_call bexp
    | Or (bexp1, bexp2) | And (bexp1, bexp2) ->
        contain_regular_call bexp1 || contain_regular_call bexp2


  let vars bexp =
    let rec vars_aux acc bexp =
      match bexp with
      | Exp exp ->
          Ident.Set.union acc (Exp.vars exp)
      | Not bexp ->
          vars_aux acc bexp
      | And (bexp1, bexp2) | Or (bexp1, bexp2) ->
          vars_aux (vars_aux acc bexp1) bexp2
    in
    vars_aux Ident.Set.empty bexp
end

module Instr = struct
  type t =
    | Load of {id: Ident.t; exp: Exp.t; typ: Typ.t option; loc: Location.t}
    | Store of {exp1: Exp.t; typ: Typ.t option; exp2: Exp.t; loc: Location.t}
    | Prune of {exp: Exp.t; attributes: Attr.t list; loc: Location.t}
    | Let of {id: Ident.t option; exp: Exp.t; loc: Location.t}

  let loc = function Load {loc} | Store {loc} | Prune {loc} | Let {loc} -> loc

  (* the type of [null] is not a Textual type, and the annotation is optional: it is inferred again
     when the instruction is read back *)
  let is_printable_typ (typ : Typ.t) = match typ with Null -> false | _ -> true

  let pp ?(show_location = false) fmt = function
    | Load {id; exp; typ= Some typ; loc}
      when (not Config.textual_hide_instr_types) && is_printable_typ typ ->
        F.fprintf fmt "%a:%a = load %a%a" Ident.pp id Typ.pp typ Exp.pp exp
          (Location.pp_optional show_location)
          loc
    | Load {id; exp; loc; _} ->
        F.fprintf fmt "%a = load %a%a" Ident.pp id Exp.pp exp
          (Location.pp_optional show_location)
          loc
    | Store {exp1; typ= Some typ; exp2; loc}
      when (not Config.textual_hide_instr_types) && is_printable_typ typ ->
        F.fprintf fmt "store %a <- %a:%a%a" Exp.pp exp1 Exp.pp exp2 Typ.pp typ
          (Location.pp_optional show_location)
          loc
    | Store {exp1; exp2; loc} ->
        F.fprintf fmt "store %a <- %a%a" Exp.pp exp1 Exp.pp exp2
          (Location.pp_optional show_location)
          loc
    | Prune {exp; attributes; loc} ->
        F.fprintf fmt "prune %a%a%a"
          (fun fmt -> List.iter ~f:(F.fprintf fmt "%a " Attr.pp))
          attributes Exp.pp exp
          (Location.pp_optional show_location)
          loc
    | Let {id= None; exp; loc} ->
        F.fprintf fmt "_ = %a%a" Exp.pp exp (Location.pp_optional show_location) loc
    | Let {id= Some id; exp; loc} ->
        F.fprintf fmt "%a = %a%a" Ident.pp id Exp.pp exp (Location.pp_optional show_location) loc


  (* to be ready, an instruction should satisfy 2 properties:
      1) regular calls should only appear as top level expr of Let instruction
      2) Let instruction should only have this kind of expression as argument *)
  let is_ready_for_to_sil_conversion i =
    match i with
    | Load {exp} ->
        not (Exp.contain_regular_call exp)
    | Store {exp1; exp2} ->
        (not (Exp.contain_regular_call exp1)) && not (Exp.contain_regular_call exp2)
    | Prune {exp} ->
        not (Exp.contain_regular_call exp)
    | Let {exp= Call {proc; args= []}} when ProcDecl.is_type_builtin proc ->
        true
    | Let {exp= Call {proc; args}} ->
        (not (ProcDecl.is_not_regular_proc proc))
        && not (List.exists args ~f:Exp.contain_regular_call)
    | Let {exp= _} ->
        false
end

module Terminator = struct
  type node_call = {label: NodeName.t; ssa_args: Exp.t list}

  type t =
    | If of {bexp: BoolExp.t; then_: t; else_: t}
    | Ret of Exp.t
    | Jump of node_call list
    | Throw of Exp.t
    | Unreachable

  let pp_block_call fmt {label; ssa_args} =
    match ssa_args with
    | [] ->
        NodeName.pp fmt label
    | _ ->
        F.fprintf fmt "%a(%a)" NodeName.pp label (pp_list_with_comma Exp.pp) ssa_args


  let rec pp fmt = function
    | If {bexp; then_; else_} ->
        F.fprintf fmt "if %a then %a else %a" BoolExp.pp bexp pp then_ pp else_
    | Ret e ->
        F.fprintf fmt "ret %a" Exp.pp e
    | Jump l ->
        F.fprintf fmt "jmp %a" (pp_list_with_comma pp_block_call) l
    | Throw e ->
        F.fprintf fmt "throw %a" Exp.pp e
    | Unreachable ->
        F.pp_print_string fmt "unreachable"


  let rec contain_regular_call t =
    match t with
    | If {bexp; then_; else_} ->
        BoolExp.contain_regular_call bexp || contain_regular_call then_
        || contain_regular_call else_
    | Ret exp | Throw exp ->
        Exp.contain_regular_call exp
    | Jump _ | Unreachable ->
        false
end

module Node = struct
  module T = struct
    type t =
      { label: NodeName.t
      ; ssa_parameters: (Ident.t * Typ.t) list
      ; exn_succs: NodeName.t list
      ; last: Terminator.t
      ; instrs: Instr.t list
      ; last_loc: Location.t
      ; label_loc: Location.t
      ; attributes: Attr.t list }

    let equal node1 node2 = NodeName.equal node1.label node2.label

    let compare node1 node2 = NodeName.compare node1.label node2.label
  end

  include T

  (* see the specification of Instr.is_ready_for_to_sil_conversion above *)
  let is_ready_for_to_sil_conversion node =
    (not (Terminator.contain_regular_call node.last))
    && List.for_all node.instrs ~f:Instr.is_ready_for_to_sil_conversion


  let pp ?(show_location = false) fmt node =
    let pp_attributes fmt = List.iter node.attributes ~f:(F.fprintf fmt " %a" Attr.pp) in
    let pp_label_with_ssa_params fmt =
      if List.is_empty node.ssa_parameters then
        F.fprintf fmt "#%a%t:" NodeName.pp node.label pp_attributes
      else
        let pp_param fmt (id, typ) = F.fprintf fmt "%a: %a" Ident.pp id Typ.pp typ in
        F.fprintf fmt "#%a(%a)%t:" NodeName.pp node.label (pp_list_with_comma pp_param)
          node.ssa_parameters pp_attributes
    in
    F.fprintf fmt "@\n@[<v 4>%t%a" pp_label_with_ssa_params
      (Location.pp_optional show_location)
      node.label_loc ;
    List.iter ~f:(F.fprintf fmt "@\n%a" (Instr.pp ~show_location)) node.instrs ;
    F.fprintf fmt "@\n%a%a" Terminator.pp node.last
      (Location.pp_optional show_location)
      node.last_loc ;
    if not (List.is_empty node.exn_succs) then
      F.fprintf fmt "@\n.handlers %a" (pp_list_with_comma NodeName.pp) node.exn_succs ;
    F.fprintf fmt "@\n@]"


  module Set = Stdlib.Set.Make (T)
end

module Global = struct
  type t = {name: VarName.t; typ: Typ.t; attributes: Attr.t list; init_exp: Exp.t option}

  (* [init_exp] is not printed: the grammar has no initialiser for a global, so the text would not
     parse, and the translation to SIL does not read it *)
  let pp fmt {name; typ; attributes} =
    let annotated_typ : Typ.annotated = {typ; attributes} in
    F.fprintf fmt "%a: %a" VarName.pp name Typ.pp_annotated annotated_typ
end

module ProcDesc = struct
  type t =
    { procdecl: ProcDecl.t
    ; nodes: Node.t list
    ; fresh_ident: Ident.t option
    ; start: NodeName.t
    ; params: VarName.t list
    ; locals: (VarName.t * Typ.annotated) list
    ; exit_loc: Location.t }

  let is_ready_for_to_sil_conversion {nodes} =
    List.for_all nodes ~f:Node.is_ready_for_to_sil_conversion


  let formals {procdecl; _} = ProcDecl.formals_or_die procdecl ~context:"ProcDesc must have formals"

  let pp_signature fmt ({procdecl; params; _} as t) =
    let pp fmt (typ, id) = F.fprintf fmt "%a: %a" VarName.pp id Typ.pp_annotated typ in
    List.iter procdecl.attributes ~f:(fun attr -> F.fprintf fmt "%a " Attr.pp attr) ;
    let formals_types = formals t in
    match List.zip formals_types params with
    | Ok args ->
        F.fprintf fmt "%a(%a) : %a" QualifiedProcName.pp procdecl.qualified_name
          (pp_list_with_comma pp) args Typ.pp_annotated procdecl.result_type
    | _ ->
        L.die InternalError
          "Textual printing error: params has length %d and formals_types has length %d"
          (List.length params) (List.length formals_types)


  let pp ?(show_location = false) fmt t =
    (* a known location of the procedure is printed on its [define] line; the location after the
       closing brace is its exit's *)
    let header_loc = t.procdecl.qualified_name.name.loc in
    F.fprintf fmt "@[<v 2>define %a {%a" pp_signature t
      (Location.pp_optional (show_location && Location.is_known header_loc))
      header_loc ;
    let pp_local fmt (var, annotated_typ) =
      F.fprintf fmt "%a: %a" VarName.pp var Typ.pp_annotated annotated_typ
    in
    if not (List.is_empty t.locals) then
      F.fprintf fmt "@\n@[<v 4>local %a@]" (pp_list_with_comma pp_local) t.locals ;
    List.iter ~f:(Node.pp ~show_location fmt) t.nodes ;
    F.fprintf fmt "@]\n}%a@\n@\n" (Location.pp_optional show_location) t.exit_loc
end

module Body = struct
  type t = {nodes: Node.t list; locals: (VarName.t * Typ.annotated) list}

  let dummy loc =
    let node : Node.t =
      { label= {value= "entry"; loc}
      ; ssa_parameters= []
      ; exn_succs= []
      ; last= Terminator.Ret (Exp.Const Const.Null)
      ; instrs= []
      ; last_loc= loc
      ; label_loc= loc
      ; attributes= [] }
    in
    {nodes= [node]; locals= []}
end

module SsaVerification = struct
  type error = {id: Ident.t; locations: Location.Set.t}

  let pp_error fmt {id; locations} =
    let pp_location fmt loc = F.fprintf fmt "[%a]" Location.pp loc in
    F.fprintf fmt "ident %a is defined more than once at locations %a" Ident.pp id
      (F.pp_print_list ~pp_sep:(fun fmt () -> F.pp_print_string fmt ", ") pp_location)
      (Location.Set.elements locations)


  let error_to_transform_error error =
    let primary_loc =
      Location.Set.choose_opt error.locations |> Option.value ~default:Location.Unknown
    in
    {loc= primary_loc; msg= lazy (F.asprintf "%a" pp_error error)}


  let run (pdesc : ProcDesc.t) =
    let collect seen id loc =
      match Ident.Map.find_opt id seen with
      | None ->
          Ident.Map.add id (Location.Set.singleton loc) seen
      | Some locations ->
          Ident.Map.add id (Location.Set.add loc locations) seen
    in
    let collect_defs_in_instr seen (instr : Instr.t) =
      match instr with
      | Load {id; loc} when Ident.is_discarded id ->
          ignore loc ;
          seen
      | Load {id; loc} | Let {id= Some id; loc} ->
          collect seen id loc
      | Let _ | Store _ | Prune _ ->
          seen
    in
    let collect_defs_in_node seen (node : Node.t) =
      List.fold node.instrs ~init:seen ~f:collect_defs_in_instr
    in
    let seen = List.fold pdesc.nodes ~f:collect_defs_in_node ~init:Ident.Map.empty in
    let errors =
      Ident.Map.fold
        (fun id locations errors ->
          if Location.Set.cardinal locations > 1 then {id; locations} :: errors else errors )
        seen []
    in
    if not (List.is_empty errors) then
      let transform_errors = List.map errors ~f:error_to_transform_error in
      raise (TextualTransformError transform_errors)
end

module Module = struct
  type decl =
    | Global of Global.t
    | Struct of Struct.t
    | Procdecl of ProcDecl.t
    | Proc of ProcDesc.t

  type t = {attrs: Attr.t list; decls: decl list; sourcefile: SourceFile.t}

  let lang_opt {attrs} =
    let lang_attr =
      List.find attrs ~f:(fun (attr : Attr.t) -> String.equal attr.name Attr.source_language)
    in
    lang_attr |> Option.bind ~f:(fun x -> Attr.values x |> List.hd |> Option.bind ~f:Lang.of_string)


  let lang module_ =
    match lang_opt module_ with
    | Some lang ->
        lang
    | None ->
        L.die InternalError "source_language attribute is either missing or has no value"


  (* Procedure metadata (QualifiedProcName.metadata): the language of a callee and its
     Objective-C method kind, which the Swift frontend gives the Objective-C methods a Swift
     procedure calls. The grammar has no place for it on a call: it is written as the attributes
     [.lang] and [.method_kind] of the callee's declaration, and read back into every use of the
     name. A name has one metadata value in a module; uses that disagree are an error. *)

  let lang_attr_name = "lang"

  let method_kind_attr_name = "method_kind"

  let all_langs : Lang.t list = [C; Hack; Java; Python; Rust; Swift; ObjectiveC]

  let metadata_attributes ({lang; method_kind} : QualifiedProcName.proc_metadata) =
    let attr name value : Attr.t = {name; values= [value]; params= []; loc= Location.Unknown} in
    Option.to_list (Option.map lang ~f:(fun lang -> attr lang_attr_name (Lang.to_string lang)))
    @ Option.to_list
        (Option.map method_kind ~f:(fun (kind : QualifiedProcName.method_kind) ->
             attr method_kind_attr_name
               (match kind with ClassMethod -> "class" | InstanceMethod -> "instance") ) )


  let is_metadata_attribute ({name} : Attr.t) =
    String.equal name lang_attr_name || String.equal name method_kind_attr_name


  (* the attributes of a declaration that give its metadata, or an error message *)
  let metadata_of_attributes attributes : (QualifiedProcName.proc_metadata option, string) result =
    let value name =
      List.filter_map attributes ~f:(fun ({name= name'; values} : Attr.t) ->
          if String.equal name name' then Some values else None )
    in
    let one name ~f =
      match value name with
      | [] ->
          Ok None
      | [[v]] -> (
        match f v with
        | Some x ->
            Ok (Some x)
        | None ->
            Error (F.asprintf "unknown value %S of .%s" v name) )
      | _ ->
          Error (F.asprintf ".%s must be given once, with one value" name)
    in
    let lang_of v = List.find all_langs ~f:(fun lang -> String.equal (Lang.to_string lang) v) in
    let kind_of = function
      | "class" ->
          Some QualifiedProcName.ClassMethod
      | "instance" ->
          Some QualifiedProcName.InstanceMethod
      | _ ->
          None
    in
    match (one lang_attr_name ~f:lang_of, one method_kind_attr_name ~f:kind_of) with
    | Error msg, _ | _, Error msg ->
        Error msg
    | Ok None, Ok None ->
        Ok None
    | Ok lang, Ok method_kind ->
        Ok (Some {QualifiedProcName.lang; method_kind})


  (* [f] applied to the name of every procedure the module declares, defines or calls *)
  let map_proc_names ~f module_ =
    let rec map_exp (exp : Exp.t) : Exp.t =
      match exp with
      | Var _ | Lvar _ | Const _ | Typ _ ->
          exp
      | Load r ->
          Load {r with exp= map_exp r.exp}
      | Field r ->
          Field {r with exp= map_exp r.exp}
      | Index (exp1, exp2) ->
          Index (map_exp exp1, map_exp exp2)
      | If {cond; then_; else_} ->
          If {cond= map_bexp cond; then_= map_exp then_; else_= map_exp else_}
      | Call r ->
          Call {r with proc= f r.proc; args= List.map r.args ~f:map_exp}
      | Closure r ->
          Closure {r with proc= f r.proc; captured= List.map r.captured ~f:map_exp}
      | Apply {closure; args} ->
          Apply {closure= map_exp closure; args= List.map args ~f:map_exp}
    and map_bexp (bexp : BoolExp.t) : BoolExp.t =
      match bexp with
      | Exp exp ->
          Exp (map_exp exp)
      | Not bexp ->
          Not (map_bexp bexp)
      | And (bexp1, bexp2) ->
          And (map_bexp bexp1, map_bexp bexp2)
      | Or (bexp1, bexp2) ->
          Or (map_bexp bexp1, map_bexp bexp2)
    in
    let map_instr (instr : Instr.t) : Instr.t =
      match instr with
      | Load r ->
          Load {r with exp= map_exp r.exp}
      | Store r ->
          Store {r with exp1= map_exp r.exp1; exp2= map_exp r.exp2}
      | Prune r ->
          Prune {r with exp= map_exp r.exp}
      | Let r ->
          Let {r with exp= map_exp r.exp}
    in
    let rec map_terminator (term : Terminator.t) : Terminator.t =
      match term with
      | If {bexp; then_; else_} ->
          If {bexp= map_bexp bexp; then_= map_terminator then_; else_= map_terminator else_}
      | Ret exp ->
          Ret (map_exp exp)
      | Jump calls ->
          Jump
            (List.map calls ~f:(fun (call : Terminator.node_call) ->
                 {call with ssa_args= List.map call.ssa_args ~f:map_exp} ) )
      | Throw exp ->
          Throw (map_exp exp)
      | Unreachable ->
          Unreachable
    in
    let map_procdecl (procdecl : ProcDecl.t) =
      {procdecl with qualified_name= f procdecl.qualified_name}
    in
    let map_decl = function
      | Global global ->
          Global {global with init_exp= Option.map global.init_exp ~f:map_exp}
      | Struct _ as decl ->
          decl
      | Procdecl procdecl ->
          Procdecl (map_procdecl procdecl)
      | Proc pdesc ->
          Proc
            { pdesc with
              procdecl= map_procdecl pdesc.procdecl
            ; nodes=
                List.map pdesc.nodes ~f:(fun (node : Node.t) ->
                    { node with
                      instrs= List.map node.instrs ~f:map_instr
                    ; last= map_terminator node.last } ) }
    in
    {module_ with decls= List.map module_.decls ~f:map_decl}


  (* a procedure name, whatever its metadata and the position it is written at *)
  let proc_name_key ({enclosing_class; name} : QualifiedProcName.t) =
    let enclosing =
      match enclosing_class with
      | TopLevel ->
          ""
      | Enclosing tname ->
          F.asprintf "%a." TypeName.pp tname
    in
    enclosing ^ name.value


  let pp_metadata_opt fmt (metadata : QualifiedProcName.proc_metadata option) =
    match metadata with
    | None ->
        F.pp_print_string fmt "no metadata"
    | Some metadata ->
        Pp.seq ~sep:" " Attr.pp fmt (metadata_attributes metadata)


  exception ProcMetadataConflict of Location.t * string

  (* the metadata of each name that has some, checking that every use of the name has the same *)
  let proc_metadata_table module_ =
    let uses = Core.Hashtbl.create (module String) in
    map_proc_names module_ ~f:(fun proc ->
        Core.Hashtbl.add_multi uses ~key:(proc_name_key proc) ~data:proc ;
        proc )
    |> ignore ;
    Core.Hashtbl.filter_map uses ~f:(fun procs ->
        let metadata = List.map procs ~f:(fun (proc : QualifiedProcName.t) -> proc.metadata) in
        if List.for_all metadata ~f:Option.is_none then None
        else
          match
            List.dedup_and_sort metadata ~compare:[%compare: QualifiedProcName.proc_metadata option]
          with
          | [metadata] ->
              metadata
          | m1 :: m2 :: _ ->
              let (proc : QualifiedProcName.t) = List.hd_exn procs in
              raise
                (ProcMetadataConflict
                   ( proc.name.loc
                   , F.asprintf "%a has two procedure metadata in one module: %a and %a"
                       QualifiedProcName.pp proc pp_metadata_opt m1 pp_metadata_opt m2 ) )
          | [] ->
              None )


  let declare_proc_metadata ~result_type module_ =
    let table = proc_metadata_table module_ in
    if Core.Hashtbl.is_empty table then module_
    else
      let with_metadata (procdecl : ProcDecl.t) =
        match Core.Hashtbl.find table (proc_name_key procdecl.qualified_name) with
        | Some metadata ->
            { procdecl with
              attributes=
                List.filter procdecl.attributes ~f:(fun attr -> not (is_metadata_attribute attr))
                @ metadata_attributes metadata }
        | None ->
            procdecl
      in
      let declared = Core.Hash_set.create (module String) in
      let decls =
        List.map module_.decls ~f:(function
          | Procdecl procdecl ->
              Core.Hash_set.add declared (proc_name_key procdecl.qualified_name) ;
              Procdecl (with_metadata procdecl)
          | Proc pdesc ->
              Core.Hash_set.add declared (proc_name_key pdesc.procdecl.qualified_name) ;
              Proc {pdesc with procdecl= with_metadata pdesc.procdecl}
          | decl ->
              decl )
      in
      (* a name the module only calls is declared, with what the reader assumes of an undeclared
         procedure: unknown formals and the language's default result type *)
      let carriers =
        let names = ref [] in
        map_proc_names module_ ~f:(fun proc ->
            let key = proc_name_key proc in
            if Core.Hashtbl.mem table key && not (Core.Hash_set.mem declared key) then (
              Core.Hash_set.add declared key ;
              names := proc :: !names ) ;
            proc )
        |> ignore ;
        List.rev_map !names ~f:(fun (proc : QualifiedProcName.t) ->
            Procdecl
              (with_metadata
                 { qualified_name= {proc with name= {proc.name with loc= Location.Unknown}}
                 ; formals_types= None
                 ; result_type= Typ.mk_without_attributes result_type
                 ; attributes= [] } ) )
      in
      {module_ with decls= carriers @ decls}


  let read_proc_metadata module_ =
    let table = Core.Hashtbl.create (module String) in
    let decls =
      List.map module_.decls ~f:(fun decl ->
          let read (procdecl : ProcDecl.t) =
            match metadata_of_attributes procdecl.attributes with
            | Error msg ->
                raise (ProcMetadataConflict (procdecl.qualified_name.name.loc, msg))
            | Ok None ->
                procdecl
            | Ok (Some metadata) ->
                let key = proc_name_key procdecl.qualified_name in
                ( match Core.Hashtbl.find table key with
                | Some other when not (QualifiedProcName.equal_proc_metadata other metadata) ->
                    raise
                      (ProcMetadataConflict
                         ( procdecl.qualified_name.name.loc
                         , F.asprintf "%a is declared with two procedure metadata: %a and %a"
                             QualifiedProcName.pp procdecl.qualified_name pp_metadata_opt
                             (Some other) pp_metadata_opt (Some metadata) ) )
                | _ ->
                    Core.Hashtbl.set table ~key ~data:metadata ) ;
                { procdecl with
                  attributes=
                    List.filter procdecl.attributes ~f:(fun attr ->
                        not (is_metadata_attribute attr) ) }
          in
          match decl with
          | Procdecl procdecl ->
              Procdecl (read procdecl)
          | Proc pdesc ->
              Proc {pdesc with procdecl= read pdesc.procdecl}
          | decl ->
              decl )
    in
    let module_ = {module_ with decls} in
    if Core.Hashtbl.is_empty table then module_
    else
      map_proc_names module_ ~f:(fun proc ->
          match Core.Hashtbl.find table (proc_name_key proc) with
          | Some metadata ->
              {proc with metadata= Some metadata}
          | None ->
              proc )


  let pp_attr ~show_location fmt attr =
    let pp = if show_location then Attr.pp_with_loc else Attr.pp in
    F.fprintf fmt "%a@\n@\n" pp attr


  let pp_decl ~show_location fmt = function
    | Global global ->
        F.fprintf fmt "global %a@\n@\n" Global.pp global
    | Proc pdesc ->
        ProcDesc.pp ~show_location fmt pdesc
    | Procdecl procdecl ->
        (* a declaration's location, when it has one, is written after it, as a definition's
           is: no [@?] for the others *)
        let loc = procdecl.qualified_name.name.loc in
        F.fprintf fmt "declare %a%a@\n@\n" ProcDecl.pp procdecl
          (Location.pp_optional (show_location && Location.is_known loc))
          loc
    | Struct struct_ ->
        (* a struct has a location only when it is written: no [@?] for the others *)
        F.fprintf fmt "type %a%a@\n@\n" Struct.pp struct_
          (Location.pp_optional (show_location && Location.is_known struct_.loc))
          struct_.loc


  let pp ?(show_location = false) fmt module_ =
    let quote =
      match lang_opt module_ with
      | Some (C | Java | ObjectiveC | Rust) ->
          true
      | Some (Hack | Python | Swift) | None ->
          false
    in
    let previous = !quote_names in
    quote_names := quote ;
    Exn.protect
      ~f:(fun () ->
        List.iter ~f:(pp_attr ~show_location fmt) module_.attrs ;
        List.iter ~f:(pp_decl ~show_location fmt) module_.decls ;
        F.pp_print_flush fmt () )
      ~finally:(fun () -> quote_names := previous)
end

exception SpecialSyntaxError of Location.t * string
