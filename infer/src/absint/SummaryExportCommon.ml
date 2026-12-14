(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module J = Jsonsummary_t
module L = Logging

exception Unexportable of string

let unexportable what = raise_notrace (Unexportable what)

let empty_type_desc : J.type_desc =
  {array= None; float= None; func= None; int= None; ptr= None; record= None; ref= None; void= false}


let empty_root : J.root = {formal= None; global= None; return= false}

let empty_access : J.access = {deref= false; field= None; index= None; model_field= None}

let empty_term : J.term =
  { and_= None
  ; app= None
  ; app_fn= None
  ; band= None
  ; bnot= None
  ; bor= None
  ; bxor= None
  ; div= None
  ; eq= None
  ; int= None
  ; le= None
  ; lin= None
  ; lt= None
  ; mul= None
  ; ne= None
  ; not= None
  ; or_= None
  ; rem= None
  ; shl= None
  ; shr= None
  ; v= None }


let empty_atom : J.atom = {eq= None; le= None; lt= None; ne= None}

let empty_disjunct_kind : J.disjunct_kind =
  {error= None; exception_= false; exit= false; latent_invalid_access= None; ok= false}


let empty_attribute : J.attribute =
  {allocated= None; invalid= None; must_be_valid= false; written= false}


let empty_bo_condition : J.bo_condition =
  {alloc_size= None; array_access= None; integer_overflow= None}


let empty_bound : J.bound =
  { int= None
  ; length= None
  ; lin= None
  ; max= None
  ; min= None
  ; minf= false
  ; mul= None
  ; offset= None
  ; pinf= false
  ; value= None }


exception Unexportable_procedure of string

(* atdgen writes compact JSON with fields in declaration order, which the schema makes the bytewise
   order of the names, and escapes strings as RFC 8785 does except for U+007F, which RFC 8785 writes
   as itself. The loop below reads [\\u007f] after an escaped backslash as text. *)
let has_escaped_del s = String.is_substring s ~substring:"\\u007f"

let jcs s =
  if not (has_escaped_del s) then s
  else
    let b = Buffer.create (String.length s) in
    let n = String.length s in
    let rec loop i =
      if i < n then
        if Char.equal s.[i] '\\' && i + 1 < n then
          if i + 5 < n && String.equal (String.sub s ~pos:(i + 1) ~len:5) "u007f" then (
            Buffer.add_char b '\x7f' ;
            loop (i + 6) )
          else (
            Buffer.add_char b s.[i] ;
            Buffer.add_char b s.[i + 1] ;
            loop (i + 2) )
        else (
          Buffer.add_char b s.[i] ;
          loop (i + 1) )
    in
    loop 0 ;
    Buffer.contents b


(* section 3 on the producer side. The text is the exporter's own compact output (atdgen, then
   [jcs]), so the scan tracks only strings, numbers, the null literal and nesting. *)
let max_safe_integer = "9007199254740991" (* 2^53 - 1 *)

let max_depth = 512

let is_noncharacter cp = (cp >= 0xFDD0 && cp <= 0xFDEF) || Int.equal (cp land 0xFFFE) 0xFFFE

exception Outside_subset of string

let subset_violation s =
  let n = String.length s in
  let fail what = raise_notrace (Outside_subset what) in
  let hex i =
    if i + 4 > n then fail "a truncated \\u escape"
    else
      match Stdlib.int_of_string_opt ("0x" ^ String.sub s ~pos:i ~len:4) with
      | Some c ->
          c
      | None ->
          fail "a malformed \\u escape"
  in
  let code_point cp =
    if is_noncharacter cp then fail (Printf.sprintf "the noncharacter U+%04X" cp)
  in
  let is_escape_u i = i + 1 < n && Char.equal s.[i] '\\' && Char.equal s.[i + 1] 'u' in
  (* the index after the string's closing quote *)
  let rec string i =
    if i >= n then fail "an unterminated string"
    else
      match s.[i] with
      | '"' ->
          i + 1
      | '\\' when is_escape_u i ->
          let c = hex (i + 2) in
          if c >= 0xD800 && c <= 0xDBFF then
            if is_escape_u (i + 6) then (
              let low = hex (i + 8) in
              if low < 0xDC00 || low > 0xDFFF then fail "a lone surrogate escape" ;
              code_point (0x10000 + ((c - 0xD800) lsl 10) + (low - 0xDC00)) ;
              string (i + 12) )
            else fail "a lone surrogate escape"
          else if c >= 0xDC00 && c <= 0xDFFF then fail "a lone surrogate escape"
          else (
            code_point c ;
            string (i + 6) )
      | '\\' ->
          string (i + 2)
      | c when Char.to_int c < 0x80 ->
          string (i + 1)
      | _ ->
          let d = Stdlib.String.get_utf_8_uchar s i in
          if not (Stdlib.Uchar.utf_decode_is_valid d) then fail "invalid UTF-8" ;
          code_point (Stdlib.Uchar.to_int (Stdlib.Uchar.utf_decode_uchar d)) ;
          string (i + Stdlib.Uchar.utf_decode_length d)
  in
  (* the index after the number *)
  let number i =
    let start = if Char.equal s.[i] '-' then i + 1 else i in
    let rec digits j = if j < n && Char.is_digit s.[j] then digits (j + 1) else j in
    let stop = digits start in
    if stop < n && (Char.equal s.[stop] '.' || Char.equal s.[stop] 'e' || Char.equal s.[stop] 'E')
    then fail "a number with a fraction or an exponent" ;
    let len = stop - start in
    let max_len = String.length max_safe_integer in
    if
      len > max_len
      || Int.equal len max_len
         && String.compare (String.sub s ~pos:start ~len) max_safe_integer > 0
    then
      fail
        (Printf.sprintf "the integer %s, outside +-(2^53-1)" (String.sub s ~pos:i ~len:(stop - i))) ;
    stop
  in
  let rec scan i depth =
    if i < n then
      match s.[i] with
      | '"' ->
          scan (string (i + 1)) depth
      | '[' | '{' ->
          if depth >= max_depth then fail (Printf.sprintf "nesting deeper than %d" max_depth) ;
          scan (i + 1) (depth + 1)
      | ']' | '}' ->
          scan (i + 1) (depth - 1)
      | '-' | '0' .. '9' ->
          scan (number i) depth
      | 'n' ->
          fail "null"
      | _ ->
          (* true, false, separators *)
          scan (i + 1) depth
  in
  match scan 0 0 with () -> None | exception Outside_subset what -> Some what


let sort_by to_string l =
  List.map l ~f:(fun x -> (jcs (to_string x), x))
  |> List.dedup_and_sort ~compare:(fun (k1, _) (k2, _) -> String.compare k1 k2)
  |> List.map ~f:snd


let object_members_problem members =
  match
    List.find members ~f:(fun (key, _) ->
        not (String.for_all key ~f:(fun c -> Char.to_int c < 0x80)) )
  with
  | Some (key, _) ->
      Some (Printf.sprintf "the member name %S is not ASCII" key)
  | None -> (
    match List.find_a_dup members ~compare:(fun (a, _) (b, _) -> String.compare a b) with
    | Some (key, _) ->
        Some (Printf.sprintf "the member name %S appears twice" key)
    | None ->
        None )


let object_members members =
  Option.iter (object_members_problem members) ~f:(fun problem ->
      L.die InternalError "summary export: %s" problem ) ;
  List.sort members ~compare:(fun (a, _) (b, _) -> String.compare a b)


module Counts = struct
  type t = (string, int) Hashtbl.t

  let create () = Hashtbl.create (module String)

  let add ?(n = 1) t what = Hashtbl.update t what ~f:(function None -> n | Some m -> m + n)

  let is_empty = Hashtbl.is_empty

  let to_list t = object_members (Hashtbl.to_alist t)
end

let location (loc : Location.t) : J.location =
  {file= SourceFile.to_string loc.file; line= loc.line; col= max loc.col 0}


let int_kind (ik : Typ.ikind) : J.int_kind =
  match ik with
  | IChar ->
      `Char
  | ISChar ->
      `SChar
  | IUChar ->
      `UChar
  | IBool ->
      `Bool
  | IInt ->
      `Int
  | IUInt ->
      `UInt
  | IShort ->
      `Short
  | IUShort ->
      `UShort
  | ILong ->
      `Long
  | IULong ->
      `ULong
  | ILongLong ->
      `LongLong
  | IULongLong ->
      `ULongLong
  | I128 | IU128 ->
      (* the format has no 128-bit kind (section 5.3): a type of this kind is left out where it
         would appear ([type_expr]), a fact of this kind is omitted from the path condition. This
         version's clang frontend records __int128 as int
         ([CType_to_sil_type.type_desc_of_builtin_type_kind]); other frontends keep it *)
      unexportable "int128"


type ctx =
  { tenv: Tenv.t option
  ; formals: (Mangled.t * Typ.t) list
  ; ret_type: Typ.t
  ; global_type: string -> Typ.t option
  ; register_record: Typ.Name.t -> string }

(* the largest array length the file can hold (section 3) *)
let max_array_length = 9007199254740991 (* 2^53 - 1 *)

(* A type's text nests as atdgen prints it: the type_expr object and its desc object (2 levels),
   then per constructor: [ptr]/[ref] adds its pointee's levels; [array] adds 1 (the array object)
   plus the element's; [func] adds 1 (the func object) plus the deeper of 1 + its deepest parameter
   (the [params] list) and its return type. So a pointer costs 2 levels, an array element 3, a
   return type 3 and a parameter 4.

   The deepest place a type_expr sits in the file, from the schema: export, procedures[],
   procedure, summaries, pulse, specializations[], specialization, disjuncts[], disjunct, kind,
   error (issue), invalid_access, calling_context[], call, signature, formals[], formal: 17
   containers around it (a record's field type has 5, a constructor's formal type 7). Section 3
   allows 512 nested containers, so a type writes at most 512 - 17 = 495 levels; a deeper one is
   absent wherever it stands, and no type can take a record's text, or a procedure's, past the
   bound. *)
let type_context_depth = 17

let max_type_json_depth = max_depth - type_context_depth

(* why a type is not written: the format has no form for it (a type variable, a 128-bit integer, an
   array length outside 2^53 - 1), or its text would be too deep. A function type with an unwritable
   parameter or return type keeps the rest (no [params], no [return]); a too deep one, which makes
   every type around it too deep, makes them absent. *)
type absent = Unwritable | Too_deep

let rec type_expr_depth ctx (t : Typ.t) : (J.type_expr * int, absent) result =
  let open IResult.Let_syntax in
  let* desc, levels =
    match t.desc with
    | Tint (I128 | IU128) ->
        (* no 128-bit kind in the format: absent, as a type variable is *)
        Error Unwritable
    | Tint ik ->
        Ok ({empty_type_desc with int= Some (int_kind ik)}, 0)
    | Tfloat fk ->
        let f =
          match fk with FFloat -> "float" | FDouble -> "double" | FLongDouble -> "long double"
        in
        Ok ({empty_type_desc with float= Some f}, 0)
    | Tvoid ->
        Ok ({empty_type_desc with void= true}, 0)
    | Tptr (pointee, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
        let+ r, d = type_expr_depth ctx pointee in
        ({empty_type_desc with ref= Some r}, d)
    | Tptr
        ( pointee
        , ( Pk_pointer
          | Pk_objc_weak
          | Pk_objc_unsafe_unretained
          | Pk_objc_autoreleasing
          | Pk_objc_nullable_block
          | Pk_objc_nonnull_block ) ) ->
        let+ p, d = type_expr_depth ctx pointee in
        ({empty_type_desc with ptr= Some p}, d)
    | Tstruct name ->
        Ok ({empty_type_desc with record= Some (ctx.register_record name)}, 0)
    | TVar _ ->
        Error Unwritable
    | Tarray {elt; length} ->
        (* a length the file cannot hold makes the type absent, never a length left out (which
           means a flexible array) *)
        let* length =
          match length with
          | None ->
              Ok None
          | Some l -> (
            match IntLit.to_int l with
            | Some n when n >= 0 && n <= max_array_length ->
                Ok (Some n)
            | Some _ | None ->
                Error Unwritable )
        in
        let+ elem, d = type_expr_depth ctx elt in
        ({empty_type_desc with array= Some {J.elem; length}}, 1 + d)
    | Tfun None ->
        Ok ({empty_type_desc with func= Some {J.params= None; ret= None}}, 1)
    | Tfun (Some {params_type; return_type}) ->
        let written = function
          | Ok x ->
              Ok (Some x)
          | Error Unwritable ->
              Ok None
          | Error Too_deep ->
              Error Too_deep
        in
        let* params =
          List.map params_type ~f:(type_expr_depth ctx)
          |> List.fold_result ~init:(Some []) ~f:(fun acc p ->
              match (acc, p) with
              | _, Error Too_deep ->
                  Error Too_deep
              | None, _ | _, Error Unwritable ->
                  Ok None
              | Some acc, Ok p ->
                  Ok (Some (p :: acc)) )
          |> Result.map ~f:(Option.map ~f:List.rev)
        in
        let+ ret = written (type_expr_depth ctx return_type) in
        let deepest = List.fold ~init:0 ~f:(fun m (_, d) -> max m d) in
        let levels =
          1
          + max
              (Option.value_map params ~default:0 ~f:(fun ps -> 1 + deepest ps))
              (Option.value_map ret ~default:0 ~f:snd)
        in
        ( { empty_type_desc with
            func= Some {J.params= Option.map params ~f:(List.map ~f:fst); ret= Option.map ret ~f:fst}
          }
        , levels )
  in
  let depth = 2 + levels in
  if depth > max_type_json_depth then Error Too_deep
  else Ok ({J.const= Typ.is_const t.quals; desc; volatile= Typ.is_volatile t.quals}, depth)


let type_expr ctx t = Result.ok (type_expr_depth ctx t) |> Option.map ~f:fst

(** how the source declares formal [i] of type [typ] (section 5.2). The type alone cannot tell: the
    clang frontend gives a C++ class object passed by value the type of a reference to it
    ([CType_decl] [get_parameters]); [reference_formals] records the declared references. A declared
    reference whose type is not one is unknown. *)
let ref_kind (attrs : ProcAttributes.t) i (typ : Typ.t) : J.ref_kind option =
  match (List.mem attrs.reference_formals i ~equal:Int.equal, typ.desc) with
  | true, Tptr (_, Pk_lvalue_reference) ->
      Some `LvalueRef
  | true, Tptr (_, Pk_rvalue_reference) ->
      Some `RvalueRef
  | true, _ ->
      None
  | false, _ ->
      Some `Value


let signature ctx (attrs : ProcAttributes.t) : J.signature option =
  let open IOption.Let_syntax in
  let* formals =
    List.mapi attrs.formals ~f:(fun i (name, typ, _) ->
        let+ t = type_expr ctx typ in
        {J.name= Mangled.to_string name; ref_kind= ref_kind attrs i typ; type_= t} )
    |> Option.all
  in
  let+ ret = type_expr ctx attrs.ret_type in
  {J.formals; ret; variadic= attrs.is_clang_variadic}


let global_name pvar = Mangled.to_string (Pvar.get_name pvar)

let root_of_pvar ctx pvar : J.root option =
  if Pvar.is_return pvar then Some {empty_root with return= true}
  else if Pvar.is_global pvar then Some {empty_root with global= Some (global_name pvar)}
  else
    List.findi ctx.formals ~f:(fun _ (name, _) -> Mangled.equal name (Pvar.get_name pvar))
    |> Option.map ~f:(fun (i, _) -> {empty_root with formal= Some i})


let root_type ctx (root : J.root) =
  match root with
  | {formal= Some i} ->
      List.nth ctx.formals i |> Option.map ~f:(fun (_, t) -> Typ.mk_ptr t)
  | {global= Some g} ->
      ctx.global_type g |> Option.map ~f:Typ.mk_ptr
  | {return= true} ->
      Some (Typ.mk_ptr ctx.ret_type)
  | _ ->
      None


let lookup_struct ctx name = Option.bind ctx.tenv ~f:(fun tenv -> Tenv.lookup tenv name)

(** the fields record [name] itself declares, sorted by name. For C and C++ records the type
    environment keeps capture's list as it is: in declaration order, with the fields of the bases
    flattened in, and with a name twice when two classes of one type name are merged. *)
let own_fields ctx name =
  match lookup_struct ctx name with
  | None ->
      []
  | Some (s : Struct.t) ->
      List.filter s.fields ~f:(fun (fld : Struct.field) ->
          Typ.Name.equal (Fieldname.get_class_name fld.name) name )
      |> List.sort ~compare:(fun (f1 : Struct.field) (f2 : Struct.field) ->
          String.compare (Fieldname.get_field_name f1.name) (Fieldname.get_field_name f2.name) )


(** a field clang capture names for an anonymous member ([struct S { union { int x; }; }]): no
    program names it, so a path cannot step through it *)
let is_anonymous_member f = String.is_prefix f ~prefix:"__anon_field_"

(** the field named [f] that record [name] itself declares, when exactly one is *)
let own_field ctx name f =
  match
    List.filter (own_fields ctx name) ~f:(fun (fld : Struct.field) ->
        String.equal (Fieldname.get_field_name fld.name) f )
  with
  | [fld] ->
      Some fld
  | _ ->
      None


let field_type ctx name f =
  if is_anonymous_member f then None
  else Option.map (own_field ctx name f) ~f:(fun (fld : Struct.field) -> fld.typ)


let step_type ctx (t : Typ.t option) (step : J.access) =
  let open IOption.Let_syntax in
  let* (t : Typ.t) = t in
  match (t.desc, step) with
  | Tptr (pointee, _), {deref= true} ->
      Some pointee
  | Tptr ({desc= Tstruct name}, _), {field= Some f} ->
      field_type ctx name f |> Option.map ~f:Typ.mk_ptr
  | Tptr ({desc= Tarray {elt}}, _), {index= Some _} ->
      Some (Typ.mk_ptr elt)
  | Tptr (_, _), {index= Some _} ->
      Some t
  | _ ->
      None


let is_model_field f = String.is_prefix f ~prefix:"__infer_"

let path_type ctx (root : J.root) steps =
  List.fold steps ~init:(root_type ctx root) ~f:(step_type ctx)


let field_label fn =
  let f = Fieldname.get_field_name fn in
  if is_model_field f then {empty_access with model_field= Some f}
  else {empty_access with field= Some f}


let field_step ctx ~static fn =
  let f = Fieldname.get_field_name fn in
  if is_model_field f then {empty_access with model_field= Some f}
  else
    match (static : Typ.t option) with
    | Some {desc= Tptr ({desc= Tstruct name}, _) | Tstruct name}
      when Typ.Name.equal (Fieldname.get_class_name fn) name
           && (not (is_anonymous_member f))
           && Option.is_some (own_field ctx name f) ->
        {empty_access with field= Some f}
    | _ ->
        (* an anonymous member, which no program can name; a field the static record inherits
           (capture records no [using] declarations and no static data members, so it lacks what
           C++ lookup of an unqualified name in the derived record needs); a field of a derived
           record (a cast); a record the type environment does not define here; no record at all
           where the path stands (an unknown type, [void *]) *)
        raise_notrace (Unexportable_procedure "unresolved_field")
