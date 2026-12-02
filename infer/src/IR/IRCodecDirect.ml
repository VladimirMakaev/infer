(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module C = IRCodecTypes
module F = Format
module L = Logging

(** The reader of the capture protobuf schema (captureproto/*.proto), hand-written and straight into
    Infer's values: the generated code is used to encode only. Decoding into the generated records
    first and converting them would allocate and promote a full intermediate copy of each row.

    What a stored row guarantees, and when:

    - At load, its header and its zstd frame: the schema version (another major or a newer minor is
      refused), the kind of payload, and the frame's content size and checksum, which cover every
      byte of the payload, including the parts that are never decoded ({!CaptureFormat.payload}).
    - Everything that is decoded is decoded strictly:
    - field numbers are those of the schema, with their wire types; any other field is malformed,
      since a row of a newer minor version is refused before it is decoded;
    - a singular field occurs at most once ({!iter_fields});
    - uint32 values are at most 2^32 - 1, varints at most 64 bits;
    - a nested message is consumed exactly and may not run past its parent;
    - a message made of one oneof holds exactly one case;
    - the message fields the decoders need are present, and values (enumeration codes, table
      indices) are checked as they are decoded.
    - Procedure attributes, CFGs, procedure lists and integer widths are decoded entirely when read.
      Type environments are decoded lazily: a struct is decoded, and checked, when it is looked up,
      and an intern-table entry when something decoded refers to it.

    So a malformed value that nothing ever decodes (an unused intern entry, a struct never looked
    up) is not reported by the analysis. [infer debug --capture-roundtrip] and
    [--capture-check-codec] are the full validators: they decode every entry of every row.

    Intern tables are indexed, not decoded: entry [i] of a table is decoded on its first use only.
    So a reader that touches part of a row (one struct of a type environment) decodes only what that
    part refers to. *)

let malformed = C.malformed

(** {2 Wire format} *)

(** a cursor over [s], reading [pos] up to [lim] *)
type cur = {s: string; mutable pos: int; mutable lim: int}

let[@inline] byte c =
  if c.pos >= c.lim then malformed "truncated at byte %d" c.pos ;
  let b = Char.to_int (String.unsafe_get c.s c.pos) in
  c.pos <- c.pos + 1 ;
  b


(** varints of more than 8 bytes: through [Int64], exact for the 64-bit wire values; the tenth byte
    may only carry bit 63 *)
let varint_slow c acc =
  let rec loop (acc : Int64.t) shift =
    let b = byte c in
    if shift >= 63 && b > 1 then malformed "varint overflows 64 bits (at %d)" (c.pos - 1) ;
    let low = Int64.of_int (b land 0x7f) in
    let acc = Int64.bit_or acc (Int64.shift_left low shift) in
    if b < 0x80 then acc else loop acc (shift + 7)
  in
  loop (Int64.of_int acc) 56


let zigzag64 n = Int64.(bit_xor (shift_right_logical n 1) (neg (bit_and n one)))

(** the low 56 bits of a varint, continuing at [shift]; [slow] takes over past 8 bytes *)
let rec varint_loop c acc shift ~slow =
  if shift >= 56 then slow (varint_slow c acc)
  else
    let b = byte c in
    let acc = acc lor ((b land 0x7f) lsl shift) in
    if b < 0x80 then acc else varint_loop c acc (shift + 7) ~slow


let uint32_max = 0xFFFF_FFFF

(** a [uint32] encoded in more than 8 bytes, which is valid: only the value is range-checked *)
let uint_slow n =
  if Int64.(n >= 0L && n <= of_int uint32_max) then Int64.to_int_exn n
  else malformed "uint32 varint %Lu out of range" n


(** a [uint32] varint (indices, codes, lengths): at most 2^32 - 1 *)
let[@inline] uint c =
  let b = byte c in
  if b < 0x80 then b
  else
    let v = varint_loop c (b land 0x7f) 7 ~slow:uint_slow in
    if v > uint32_max then malformed "uint32 varint %d out of range" v ;
    v


(** any varint (a [bool], or a skipped field): whether it is not zero *)
let varint_nonzero c =
  let b = byte c in
  if b < 0x80 then not (Int.equal b 0)
  else
    let big = ref false in
    let v =
      varint_loop c (b land 0x7f) 7 ~slow:(fun n ->
          big := not (Int64.equal n 0L) ;
          0 )
    in
    !big || not (Int.equal v 0)


let sint_slow n =
  let v = zigzag64 n in
  match Int64.to_int v with
  | Some v ->
      (* re-zigzagged by the caller: undo it *)
      (v lsl 1) lxor (v asr 62)
  | None ->
      malformed "sint64 %Ld out of range" v


(** zigzag varint (sint64) *)
let sint c =
  let raw =
    let b = byte c in
    if b < 0x80 then b else varint_loop c (b land 0x7f) 7 ~slow:sint_slow
  in
  (raw lsr 1) lxor -(raw land 1)


let sint64 c =
  let b = byte c in
  if b < 0x80 then Int64.of_int ((b lsr 1) lxor -(b land 1))
  else
    let slow = ref None in
    let raw =
      varint_loop c (b land 0x7f) 7 ~slow:(fun n ->
          slow := Some n ;
          0 )
    in
    match !slow with Some n -> zigzag64 n | None -> Int64.of_int ((raw lsr 1) lxor -(raw land 1))


let bool c = varint_nonzero c

let wt_varint = 0

let wt_len = 2

(** the end of a length-delimited payload starting at the cursor *)
let len_end c =
  let n = uint c in
  if n > c.lim - c.pos then malformed "length %d runs past its message (at %d)" n c.pos ;
  c.pos + n


let string c =
  let stop = len_end c in
  let v = String.sub c.s ~pos:c.pos ~len:(stop - c.pos) in
  c.pos <- stop ;
  v


let skip c wt =
  match wt with
  | 0 ->
      ignore (varint_nonzero c)
  | 1 ->
      if 8 > c.lim - c.pos then malformed "truncated fixed64" ;
      c.pos <- c.pos + 8
  | 2 ->
      c.pos <- len_end c
  | 5 ->
      if 4 > c.lim - c.pos then malformed "truncated fixed32" ;
      c.pos <- c.pos + 4
  | wt ->
      malformed "wire type %d" wt


(** [f c] on the nested message at the cursor; [f] must read up to the cursor's limit *)
let[@inline] nested c f =
  let stop = len_end c in
  let lim = c.lim in
  c.lim <- stop ;
  let v = f c in
  if c.pos <> stop then malformed "nested message not consumed (%d of %d)" c.pos stop ;
  c.lim <- lim ;
  v


(** a field the schema does not have, or with another wire type: rows of a newer schema minor are
    refused before they are decoded (see {!CaptureFormat.payload}), so it is malformed *)
let other ~what key = malformed "%s: no field %d with wire type %d" what (key lsr 3) (key land 7)

let max_field = (1 lsl 29) - 1

(** a field key: field number 1 to 2^29 - 1 and a wire type of proto3 (0, 1, 2 or 5) *)
let[@inline] field_key c =
  let key = uint c in
  let field = key lsr 3 and wt = key land 7 in
  if field < 1 || field > max_field then malformed "field number %d (at %d)" field c.pos ;
  if not (Int.equal wt 0 || Int.equal wt 1 || Int.equal wt 2 || Int.equal wt 5) then
    malformed "field %d with wire type %d" field wt ;
  key


(** [iter_fields c f]: [f key] for each field of the message up to the limit. A field number may
    occur more than once only if it is in the bit set [repeated] (bit [n] for field [n]): a second
    occurrence of a singular field is malformed, so that no occurrence escapes the decoders. Field
    numbers are below 63 (see captureproto/*.proto); a larger one is not in the schema and the
    decoder refuses it. *)
let[@inline] iter_fields ?(repeated = 0) c f =
  let seen = ref 0 in
  while c.pos < c.lim do
    let key = field_key c in
    let field = key lsr 3 in
    if field < 63 then (
      let bit = 1 lsl field in
      if !seen land bit <> 0 && Int.equal (repeated land bit) 0 then
        malformed "field %d repeated" field ;
      seen := !seen lor bit ) ;
    f key
  done


(** a message made of one oneof: exactly one known case *)
let one_case c ~what f =
  if c.pos >= c.lim then malformed "%s without a case" what ;
  let key = field_key c in
  let v = f key in
  if c.pos < c.lim then malformed "%s with a second case (key %d)" what (field_key c) ;
  v


let unknown_case ~what key =
  malformed "no %s case %d with wire type %d" what (key lsr 3) (key land 7)


(** packed (or not) repeated varints, appended in reverse to [acc] *)
let rev_varints c key acc ~read =
  if Int.equal (key land 7) wt_len then (
    let stop = len_end c in
    let lim = c.lim in
    c.lim <- stop ;
    let acc = ref acc in
    while c.pos < stop do
      acc := read c :: !acc
    done ;
    c.lim <- lim ;
    !acc )
  else if Int.equal (key land 7) wt_varint then read c :: acc
  else malformed "repeated varint field %d with wire type %d" (key lsr 3) (key land 7)


let key f wt = (f lsl 3) lor wt

let[@inline] k_len f = key f wt_len

let[@inline] k_var f = key f wt_varint

let required what = function Some x -> x | None -> malformed "missing %s" what

(** {2 Intern tables, indexed} *)

(** growable spans of the entries of one table *)
module Spans = struct
  (** [a.(2i)], [a.(2i+1)]: start and stop of entry [i] *)
  type t = {mutable a: int array; mutable n: int}

  let create () = {a= [||]; n= 0}

  let add t start stop =
    if 2 * t.n >= Array.length t.a then (
      let a = Array.create ~len:(max 8 (2 * Array.length t.a)) 0 in
      Array.blit ~src:t.a ~src_pos:0 ~dst:a ~dst_pos:0 ~len:(2 * t.n) ;
      t.a <- a ) ;
    t.a.(2 * t.n) <- start ;
    t.a.((2 * t.n) + 1) <- stop ;
    t.n <- t.n + 1
end

type 'a table = {spans: Spans.t; memo: 'a option array; busy: Bytes.t; what: string}

let table what (spans : Spans.t) =
  {spans; memo= Array.create ~len:spans.n None; busy= Bytes.make spans.n '\000'; what}


type dec =
  { src: string
  ; types: Typ.t table
  ; names: Typ.Name.t table
  ; procnames: Procname.t table
  ; files: SourceFile.t array }

(** entry [i] of [t], decoded on first use by [decode] on a cursor over the entry *)
let entry d (t : 'a table) i ~(decode : cur -> 'a) : 'a =
  if i < 0 || i >= t.spans.n then malformed "%s index %d out of a table of %d" t.what i t.spans.n ;
  match Array.unsafe_get t.memo i with
  | Some v ->
      v
  | None ->
      if Char.equal (Bytes.get t.busy i) '\001' then
        malformed "%s entry %d refers to itself" t.what i ;
      Bytes.set t.busy i '\001' ;
      let c = {s= d.src; pos= t.spans.a.(2 * i); lim= t.spans.a.((2 * i) + 1)} in
      let v = decode c in
      if c.pos <> c.lim then malformed "%s entry %d not consumed" t.what i ;
      t.memo.(i) <- Some v ;
      Bytes.set t.busy i '\000' ;
      v


let file d i =
  if i < 0 || i >= Array.length d.files then
    malformed "file index %d out of a table of %d" i (Array.length d.files) ;
  d.files.(i)


(** the [Tables] message at the cursor: spans of its entries, files decoded *)
let read_tables c src =
  let types = Spans.create () and names = Spans.create () and procnames = Spans.create () in
  let files = ref [] in
  nested c (fun c ->
      iter_fields
        ~repeated:((1 lsl 1) lor (1 lsl 2) lor (1 lsl 3) lor (1 lsl 4))
        c
        (fun key ->
          if Int.equal key (k_len 1) || Int.equal key (k_len 2) || Int.equal key (k_len 3) then (
            let stop = len_end c in
            Spans.add (match key lsr 3 with 1 -> types | 2 -> names | _ -> procnames) c.pos stop ;
            c.pos <- stop )
          else if Int.equal key (k_len 4) then
            files := SourceFile.SQLite.deserialize (TEXT (string c)) :: !files
          else other ~what:"tables" key ) ) ;
  { src
  ; types= table "type" types
  ; names= table "type name" names
  ; procnames= table "procedure name" procnames
  ; files= Array.of_list_rev !files }


let empty_dec src =
  { src
  ; types= table "type" (Spans.create ())
  ; names= table "type name" (Spans.create ())
  ; procnames= table "procedure name" (Spans.create ())
  ; files= [||] }


(** {2 Scalars} *)

let qual_name c =
  let parts = ref [] in
  nested c (fun c ->
      iter_fields ~repeated:(1 lsl 1) c (fun key ->
          if Int.equal key (k_len 1) then parts := string c :: !parts
          else other ~what:"qualified name" key ) ) ;
  QualifiedCppName.Codec.of_repr (List.rev !parts)


let mangled c =
  let plain = ref "" and mangled = ref None in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then plain := string c
          else if Int.equal key (k_len 2) then mangled := Some (string c)
          else other ~what:"mangled" key ) ) ;
  Mangled.Codec.of_repr {plain= !plain; mangled= !mangled}


let int_lit c =
  let value = ref None and is_unsigned = ref false and is_pointer = ref false in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then
            value :=
              Some
                (nested c (fun c ->
                     one_case c ~what:"int literal value" (fun key ->
                         if Int.equal key (k_var 1) then Z.of_int64 (sint64 c)
                         else if Int.equal key (k_len 2) then
                           let s = string c in
                           match Z.of_string s with
                           | z ->
                               z
                           | exception _ ->
                               malformed "int literal %S" s
                         else unknown_case ~what:"int literal value" key ) ) )
          else if Int.equal key (k_var 2) then is_unsigned := bool c
          else if Int.equal key (k_var 3) then is_pointer := bool c
          else other ~what:"int literal" key ) ) ;
  IntLit.Codec.of_repr
    { signedness= (if !is_unsigned then Unsigned else Signed)
    ; i= required "int literal value" !value
    ; pointerness= (if !is_pointer then Pointer else NotPointer) }


let location d c : Location.t =
  let file_ = ref 0
  and line = ref 0
  and col = ref 0
  and macro_file = ref None
  and macro_line = ref 0 in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_var 1) then file_ := uint c
          else if Int.equal key (k_var 2) then line := sint c
          else if Int.equal key (k_var 3) then col := sint c
          else if Int.equal key (k_var 4) then macro_file := Some (uint c)
          else if Int.equal key (k_var 5) then macro_line := sint c
          else other ~what:"location" key ) ) ;
  { file= file d !file_
  ; line= !line
  ; col= !col
  ; macro_file_opt= Option.map !macro_file ~f:(file d)
  ; macro_line= !macro_line }


(** {2 Types and names} *)

let erlang_type c : ErlangTypeName.t =
  nested c (fun c ->
      one_case c ~what:"erlang type" (fun key : ErlangTypeName.t ->
          match key with
          | 8 (* 1, varint *) ->
              ignore (bool c) ;
              Any
          | 16 ->
              ignore (bool c) ;
              Atom
          | 24 ->
              ignore (bool c) ;
              Integer
          | 32 ->
              ignore (bool c) ;
              Cons
          | 40 ->
              ignore (bool c) ;
              Nil
          | 48 ->
              Tuple (sint c)
          | 58 (* 7, len *) ->
              let module_name = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_len 1) then module_name := Some (string c)
                      else other ~what:"gen_server pid" key ) ) ;
              GenServerPid {module_name= !module_name}
          | 64 ->
              ignore (bool c) ;
              Map
          | 72 ->
              ignore (bool c) ;
              ModuleInfo
          | key ->
              unknown_case ~what:"erlang type" key ) )


let hack_class c =
  let namespace = ref None and classname = ref "" in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then namespace := Some (string c)
          else if Int.equal key (k_len 2) then classname := string c
          else other ~what:"hack class name" key ) ) ;
  HackClassName.Codec.of_repr {namespace= !namespace; classname= !classname}


let two_strings c ~what =
  let a = ref "" and b = ref "" in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then a := string c
          else if Int.equal key (k_len 2) then b := string c
          else other ~what key ) ) ;
  (!a, !b)


let python_class c : PythonClassName.t =
  nested c (fun c ->
      one_case c ~what:"python class name" (fun key : PythonClassName.t ->
          match key with
          | 10 (* 1, len *) ->
              Builtin
                (C.of_sexp_name ~what:"python builtin type" PythonClassName.builtin_type_of_sexp
                   (string c) )
          | 18 ->
              Globals (string c)
          | 26 ->
              Closure (string c)
          | 34 ->
              BuiltinClosure
                (C.of_sexp_name ~what:"python builtin closure"
                   PythonClassName.builtin_closure_of_sexp (string c) )
          | 42 ->
              let module_name, class_name = two_strings c ~what:"python module class" in
              ClassCompanion {module_name; class_name}
          | 50 ->
              let module_name, class_name = two_strings c ~what:"python module class" in
              ClassInstance {module_name; class_name}
          | 58 ->
              let module_name, attr_name = two_strings c ~what:"python module attribute" in
              ModuleAttribute {module_name; attr_name}
          | 66 ->
              Filename (string c)
          | 74 ->
              Package (string c)
          | 80 (* 10, varint *) ->
              ignore (bool c) ;
              Wildcard
          | key ->
              unknown_case ~what:"python class name" key ) )


let rec swift_class c =
  let mangled = ref "" and plain_name = ref None and args = ref [] in
  nested c (fun c ->
      iter_fields ~repeated:(1 lsl 3) c (fun key ->
          if Int.equal key (k_len 1) then mangled := string c
          else if Int.equal key (k_len 2) then plain_name := Some (string c)
          else if Int.equal key (k_len 3) then args := swift_class c :: !args
          else other ~what:"swift class name" key ) ) ;
  SwiftClassName.Codec.of_repr {mangled= !mangled; plain_name= !plain_name; args= List.rev !args}


let rec typ d i : Typ.t = entry d d.types i ~decode:(typ_entry d)

and typ_entry d c : Typ.t =
  let desc = ref None and quals = ref None in
  iter_fields c (fun key ->
      if Int.equal key (k_len 1) then desc := Some (nested c (typ_desc d))
      else if Int.equal key (k_len 2) then (
        let is_const = ref false
        and is_reference = ref false
        and is_restrict = ref false
        and is_volatile = ref false in
        nested c (fun c ->
            iter_fields c (fun key ->
                if Int.equal key (k_var 1) then is_const := bool c
                else if Int.equal key (k_var 2) then is_reference := bool c
                else if Int.equal key (k_var 3) then is_restrict := bool c
                else if Int.equal key (k_var 4) then is_volatile := bool c
                else other ~what:"type qualifiers" key ) ) ;
        quals :=
          Some
            (Typ.Codec.quals_of_repr
               { is_const= !is_const
               ; is_reference= !is_reference
               ; is_restrict= !is_restrict
               ; is_volatile= !is_volatile } ) )
      else other ~what:"type" key ) ;
  {Typ.desc= required "type desc" !desc; quals= required "type qualifiers" !quals}


and typ_desc d c : Typ.desc =
  one_case c ~what:"type desc" (fun key : Typ.desc ->
      match key with
      | 8 (* 1, varint *) ->
          Tint (C.ikind_of_code (uint c))
      | 16 ->
          Tfloat (C.fkind_of_code (uint c))
      | 24 ->
          ignore (bool c) ;
          Tvoid
      | 34 (* 4, len *) ->
          let params = ref [] and ret = ref 0 in
          nested c (fun c ->
              iter_fields ~repeated:(1 lsl 1) c (fun key ->
                  if Int.equal (key lsr 3) 1 then params := rev_varints c key !params ~read:uint
                  else if Int.equal key (k_var 2) then ret := uint c
                  else other ~what:"function prototype" key ) ) ;
          let params_type = List.rev_map !params ~f:(typ d) in
          Tfun (Some {params_type; return_type= typ d !ret})
      | 40 ->
          ignore (bool c) ;
          Tfun None
      | 50 ->
          let elt = ref 0 and kind = ref 0 in
          nested c (fun c ->
              iter_fields c (fun key ->
                  if Int.equal key (k_var 1) then elt := uint c
                  else if Int.equal key (k_var 2) then kind := uint c
                  else other ~what:"pointer type" key ) ) ;
          Tptr (typ d !elt, C.ptr_kind_of_code !kind)
      | 56 ->
          Tstruct (name d (uint c))
      | 66 ->
          TVar (string c)
      | 74 ->
          let elt = ref 0 and length = ref None and stride = ref None in
          nested c (fun c ->
              iter_fields c (fun key ->
                  if Int.equal key (k_var 1) then elt := uint c
                  else if Int.equal key (k_len 2) then length := Some (int_lit c)
                  else if Int.equal key (k_len 3) then stride := Some (int_lit c)
                  else other ~what:"array type" key ) ) ;
          Tarray {elt= typ d !elt; length= !length; stride= !stride}
      | key ->
          unknown_case ~what:"type desc" key )


and name d i : Typ.Name.t = entry d d.names i ~decode:(name_entry d)

and name_entry d c : Typ.Name.t =
  one_case c ~what:"type name" (fun key : Typ.Name.t ->
      match key with
      | 10 (* 1, len *) ->
          CStruct (qual_name c)
      | 18 ->
          CUnion (qual_name c)
      | 26 ->
          let qname = ref None and tsi = ref None and is_union = ref false in
          nested c (fun c ->
              iter_fields c (fun key ->
                  if Int.equal key (k_len 1) then qname := Some (qual_name c)
                  else if Int.equal key (k_len 2) then tsi := Some (template_spec d c)
                  else if Int.equal key (k_var 3) then is_union := bool c
                  else other ~what:"C++ class name" key ) ) ;
          CppClass
            { name= required "C++ class name" !qname
            ; template_spec_info= required "template spec" !tsi
            ; is_union= !is_union }
      | 34 ->
          let classname, namespace = two_opt_strings c ~what:"C# class name" in
          CSharpClass (CSharpClassName.Codec.of_repr {classname; namespace})
      | 42 ->
          ErlangType (erlang_type c)
      | 50 ->
          HackClass (hack_class c)
      | 58 ->
          let classname, package = two_opt_strings c ~what:"java class name" in
          JavaClass (JavaClassName.Codec.of_repr {classname; package})
      | 66 ->
          ObjcClass (qual_name c)
      | 74 ->
          ObjcProtocol (qual_name c)
      | 82 ->
          PythonClass (python_class c)
      | 90 ->
          SwiftClass (swift_class c)
      | 98 ->
          ObjcBlock (objc_block_sig d c)
      | 106 ->
          CFunction (c_function_sig d c)
      | 114 ->
          SwiftClosure (mangled c)
      | key ->
          unknown_case ~what:"type name" key )


(** [string 1; optional string 2] *)
and two_opt_strings c ~what =
  let a = ref "" and b = ref None in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then a := string c
          else if Int.equal key (k_len 2) then b := Some (string c)
          else other ~what key ) ) ;
  (!a, !b)


and template_spec d c : Typ.template_spec_info =
  nested c (fun c ->
      one_case c ~what:"template spec" (fun key : Typ.template_spec_info ->
          match key with
          | 8 ->
              ignore (bool c) ;
              NoTemplate
          | 18 ->
              let mangled = ref None and args = ref [] in
              nested c (fun c ->
                  iter_fields ~repeated:(1 lsl 2) c (fun key ->
                      if Int.equal key (k_len 1) then mangled := Some (string c)
                      else if Int.equal key (k_len 2) then args := template_arg d c :: !args
                      else other ~what:"template" key ) ) ;
              Template {mangled= !mangled; args= List.rev !args}
          | key ->
              unknown_case ~what:"template spec" key ) )


and template_arg d c : Typ.template_arg =
  nested c (fun c ->
      one_case c ~what:"template argument" (fun key : Typ.template_arg ->
          match key with
          | 8 ->
              TType (typ d (uint c))
          | 16 ->
              TInt (sint64 c)
          | 24 ->
              ignore (bool c) ;
              TNull
          | 32 ->
              ignore (bool c) ;
              TNullPtr
          | 40 ->
              ignore (bool c) ;
              TOpaque
          | key ->
              unknown_case ~what:"template argument" key ) )


and objc_block_sig d c : Typ.objc_block_sig =
  let class_name = ref None and name_ = ref "" and mangled = ref "" in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_var 1) then class_name := Some (uint c)
          else if Int.equal key (k_len 2) then name_ := string c
          else if Int.equal key (k_len 3) then mangled := string c
          else other ~what:"objc block signature" key ) ) ;
  {class_name= Option.map !class_name ~f:(name d); name= !name_; mangled= !mangled}


and c_function_sig d c : Typ.c_function_sig =
  let c_name = ref None and c_mangled = ref None and c_template_args = ref None in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then c_name := Some (qual_name c)
          else if Int.equal key (k_len 2) then c_mangled := Some (string c)
          else if Int.equal key (k_len 3) then c_template_args := Some (template_spec d c)
          else other ~what:"C function signature" key ) ) ;
  { c_name= required "C function name" !c_name
  ; c_mangled= !c_mangled
  ; c_template_args= required "C template args" !c_template_args }


(** {2 Annotations} *)

let rec annot d c : Annot.t =
  let class_name = ref "" and params = ref [] in
  nested c (fun c ->
      iter_fields ~repeated:(1 lsl 2) c (fun key ->
          if Int.equal key (k_len 1) then class_name := string c
          else if Int.equal key (k_len 2) then (
            let pname = ref None and value = ref None in
            nested c (fun c ->
                iter_fields c (fun key ->
                    if Int.equal key (k_len 1) then pname := Some (string c)
                    else if Int.equal key (k_len 2) then value := Some (annot_value d c)
                    else other ~what:"annotation parameter" key ) ) ;
            params :=
              ({name= !pname; value= required "annotation value" !value} : Annot.parameter)
              :: !params )
          else other ~what:"annotation" key ) ) ;
  {class_name= !class_name; parameters= List.rev !params}


and annot_value d c : Annot.value =
  nested c (fun c ->
      one_case c ~what:"annotation value" (fun key : Annot.value ->
          match key with
          | 10 ->
              Str (string c)
          | 16 ->
              Bool (bool c)
          | 26 ->
              let t = ref 0 and value = ref "" in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_var 1) then t := uint c
                      else if Int.equal key (k_len 2) then value := string c
                      else other ~what:"annotation enum" key ) ) ;
              Enum {class_typ= typ d !t; value= !value}
          | 34 ->
              let values = ref [] in
              nested c (fun c ->
                  iter_fields ~repeated:(1 lsl 1) c (fun key ->
                      if Int.equal key (k_len 1) then values := annot_value d c :: !values
                      else other ~what:"annotation array" key ) ) ;
              Array (List.rev !values)
          | 40 ->
              Class (typ d (uint c))
          | 50 ->
              Annot (annot d c)
          | key ->
              unknown_case ~what:"annotation value" key ) )


let annot_item d c : Annot.Item.t =
  let annots = ref [] in
  nested c (fun c ->
      iter_fields ~repeated:(1 lsl 1) c (fun key ->
          if Int.equal key (k_len 1) then annots := annot d c :: !annots
          else other ~what:"annotation item" key ) ) ;
  List.rev !annots


(** {2 Procedure names} *)

let java_like d c ~what =
  let method_name = ref ""
  and params = ref []
  and class_name = ref 0
  and return_type = ref None
  and is_static = ref false in
  nested c (fun c ->
      iter_fields ~repeated:(1 lsl 2) c (fun key ->
          if Int.equal key (k_len 1) then method_name := string c
          else if Int.equal (key lsr 3) 2 then params := rev_varints c key !params ~read:uint
          else if Int.equal key (k_var 3) then class_name := uint c
          else if Int.equal key (k_var 4) then return_type := Some (uint c)
          else if Int.equal key (k_var 5) then is_static := bool c
          else other ~what key ) ) ;
  ( !method_name
  , List.rev_map !params ~f:(typ d)
  , name d !class_name
  , Option.map !return_type ~f:(typ d)
  , !is_static )


let mangled_opt c =
  let m = ref None in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then m := Some (string c)
          else other ~what:"optional mangled name" key ) ) ;
  !m


let objc_cpp_kind c : Procname.ObjC_Cpp.kind =
  nested c (fun c ->
      one_case c ~what:"ObjC/C++ method kind" (fun key : Procname.ObjC_Cpp.kind ->
          match key with
          | 10 ->
              CPPMethod (mangled_opt c)
          | 18 ->
              CPPConstructor (mangled_opt c)
          | 26 ->
              CPPDestructor (mangled_opt c)
          | 32 ->
              ignore (bool c) ;
              ObjCClassMethod
          | 40 ->
              ignore (bool c) ;
              ObjCInstanceMethod
          | key ->
              unknown_case ~what:"ObjC/C++ method kind" key ) )


let procname_entry d c : Procname.t =
  one_case c ~what:"procedure name" (fun key : Procname.t ->
      match key with
      | 10 ->
          Block (objc_block_sig d c)
      | 18 ->
          C (c_function_sig d c)
      | 26 ->
          let method_name, parameters, class_name, return_type, is_static =
            java_like d c ~what:"C# procedure"
          in
          CSharp
            (Procname.Codec.csharp_of_repr
               { method_name
               ; parameters
               ; class_name
               ; return_type
               ; kind= (if is_static then Static else Non_Static) } )
      | 34 ->
          let module_name = ref "" and function_name = ref "" and arity = ref 0 in
          nested c (fun c ->
              iter_fields c (fun key ->
                  if Int.equal key (k_len 1) then module_name := string c
                  else if Int.equal key (k_len 2) then function_name := string c
                  else if Int.equal key (k_var 3) then arity := sint c
                  else other ~what:"erlang procedure" key ) ) ;
          Erlang
            (Procname.Codec.erlang_of_repr
               {module_name= !module_name; function_name= !function_name; arity= !arity} )
      | 42 ->
          let class_name = ref None and function_name = ref "" and arity = ref None in
          nested c (fun c ->
              iter_fields c (fun key ->
                  if Int.equal key (k_len 1) then class_name := Some (hack_class c)
                  else if Int.equal key (k_len 2) then function_name := string c
                  else if Int.equal key (k_var 3) then arity := Some (sint c)
                  else other ~what:"hack procedure" key ) ) ;
          Hack
            (Procname.Codec.hack_of_repr
               {class_name= !class_name; function_name= !function_name; arity= !arity} )
      | 50 ->
          let method_name, parameters, class_name, return_type, is_static =
            java_like d c ~what:"java procedure"
          in
          Java
            (Procname.Codec.java_of_repr
               { method_name
               ; parameters
               ; class_name
               ; return_type
               ; kind= (if is_static then Static else Non_Static) } )
      | 58 ->
          let class_name = ref 0
          and kind = ref None
          and method_name = ref ""
          and params = ref []
          and template_args = ref None in
          nested c (fun c ->
              iter_fields ~repeated:(1 lsl 4) c (fun key ->
                  if Int.equal key (k_var 1) then class_name := uint c
                  else if Int.equal key (k_len 2) then kind := Some (objc_cpp_kind c)
                  else if Int.equal key (k_len 3) then method_name := string c
                  else if Int.equal key (k_len 4) then (
                    let n = ref None in
                    nested c (fun c ->
                        iter_fields c (fun key ->
                            if Int.equal key (k_var 1) then n := Some (uint c)
                            else other ~what:"clang parameter" key ) ) ;
                    params := !n :: !params )
                  else if Int.equal key (k_len 5) then template_args := Some (template_spec d c)
                  else other ~what:"ObjC/C++ procedure" key ) ) ;
          ObjC_Cpp
            { class_name= name d !class_name
            ; kind= required "ObjC/C++ method kind" !kind
            ; method_name= !method_name
            ; parameters= List.rev_map !params ~f:(Option.map ~f:(name d))
            ; template_args= required "template args" !template_args }
      | 66 ->
          nested c (fun c ->
              one_case c ~what:"python procedure" (fun key : Procname.t ->
                  match key with
                  | 10 ->
                      let s = string c in
                      Procname.Python
                        (Builtin
                           ( match PythonProcname.builtin_from_string s with
                           | Some b ->
                               b
                           | None ->
                               malformed "python builtin %S" s ) )
                  | 18 ->
                      let module_name = ref None and function_name = ref "" in
                      nested c (fun c ->
                          iter_fields c (fun key ->
                              if Int.equal key (k_len 1) then module_name := Some (python_class c)
                              else if Int.equal key (k_len 2) then function_name := string c
                              else other ~what:"python regular procedure" key ) ) ;
                      Procname.Python
                        (Regular
                           { module_name= required "python module" !module_name
                           ; function_name= !function_name } )
                  | key ->
                      unknown_case ~what:"python procedure" key ) )
      | 74 ->
          Rust (c_function_sig d c)
      | 82 ->
          nested c (fun c ->
              one_case c ~what:"swift procedure" (fun key : Procname.t ->
                  match key with
                  | 10 ->
                      let class_name = ref 0 and method_name = ref None in
                      nested c (fun c ->
                          iter_fields c (fun key ->
                              if Int.equal key (k_var 1) then class_name := uint c
                              else if Int.equal key (k_len 2) then method_name := Some (mangled c)
                              else other ~what:"swift class method" key ) ) ;
                      Procname.Swift
                        (ClassMethod
                           { class_name= name d !class_name
                           ; method_name= required "swift method name" !method_name } )
                  | 18 ->
                      Procname.Swift (Function {function_name= mangled c})
                  | 26 ->
                      Procname.Swift
                        (Builtin
                           (C.of_sexp_name ~what:"swift builtin" SwiftProcname.builtin_of_sexp
                              (string c) ) )
                  | key ->
                      unknown_case ~what:"swift procedure" key ) )
      | key ->
          unknown_case ~what:"procedure name" key )


let procname d i = entry d d.procnames i ~decode:(procname_entry d)

(** {2 Structs} *)

let fieldname d c : Fieldname.t =
  let class_name = ref 0
  and field_name = ref ""
  and captured_data = ref None
  and is_weak = ref None in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_var 1) then class_name := uint c
          else if Int.equal key (k_len 2) then field_name := string c
          else if Int.equal key (k_len 3) then (
            let mode = ref 0 and fp = ref false in
            nested c (fun c ->
                iter_fields c (fun key ->
                    if Int.equal key (k_var 1) then mode := uint c
                    else if Int.equal key (k_var 2) then fp := bool c
                    else other ~what:"captured data" key ) ) ;
            captured_data :=
              Some
                ( {capture_mode= C.capture_mode_of_code !mode; is_function_pointer= !fp}
                  : Fieldname.captured_data ) )
          else if Int.equal key (k_var 4) then is_weak := Some (bool c)
          else other ~what:"field name" key ) ) ;
  Fieldname.Codec.of_repr
    { class_name= name d !class_name
    ; field_name= !field_name
    ; captured_data= !captured_data
    ; is_weak= !is_weak }


let struct_field d c : Struct.field =
  let fname = ref None and t = ref 0 and annot = ref None and attrs = ref [] in
  nested c (fun c ->
      iter_fields ~repeated:(1 lsl 4) c (fun key ->
          if Int.equal key (k_len 1) then fname := Some (fieldname d c)
          else if Int.equal key (k_var 2) then t := uint c
          else if Int.equal key (k_len 3) then annot := Some (annot_item d c)
          else if Int.equal (key lsr 3) 4 then attrs := rev_varints c key !attrs ~read:uint
          else other ~what:"struct field" key ) ) ;
  { name= required "struct field name" !fname
  ; typ= typ d !t
  ; annot= required "annotation item" !annot
  ; objc_property_attributes= List.rev_map !attrs ~f:C.objc_property_attribute_of_code }


let class_info d c : Struct.ClassInfo.t =
  nested c (fun c ->
      one_case c ~what:"class info" (fun key : Struct.ClassInfo.t ->
          match key with
          | 8 ->
              ignore (bool c) ;
              NoInfo
          | 18 ->
              let tc = ref false in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_var 1) then tc := bool c
                      else other ~what:"C++ class info" key ) ) ;
              CppClassInfo {is_trivially_copyable= !tc}
          | 26 ->
              let kind = ref 0 and loc = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_var 1) then kind := uint c
                      else if Int.equal key (k_len 2) then loc := Some (location d c)
                      else other ~what:"java class info" key ) ) ;
              JavaClassInfo {kind= C.java_class_kind_of_code !kind; loc= !loc}
          | 32 ->
              HackClassInfo (C.hack_class_kind_of_code (uint c))
          | key ->
              unknown_case ~what:"class info" key ) )


(** the [StructDef] message at the cursor *)
let struct_def d c : Struct.t =
  let fields = ref []
  and statics = ref []
  and supers = ref []
  and protocols = ref []
  and methods = ref []
  and exported = ref []
  and annots = ref None
  and info = ref None
  and dummy = ref false
  and source_file = ref None in
  nested c (fun c ->
      iter_fields
        ~repeated:((1 lsl 1) lor (1 lsl 2) lor (1 lsl 3) lor (1 lsl 4) lor (1 lsl 5) lor (1 lsl 6))
        c
        (fun key ->
          match key lsr 3 with
          | 1 when Int.equal key (k_len 1) ->
              fields := struct_field d c :: !fields
          | 2 when Int.equal key (k_len 2) ->
              statics := struct_field d c :: !statics
          | 3 ->
              supers := rev_varints c key !supers ~read:uint
          | 4 ->
              protocols := rev_varints c key !protocols ~read:uint
          | 5 when Int.equal key (k_len 5) ->
              let m = ref 0 and off = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_var 1) then m := uint c
                      else if Int.equal key (k_var 2) then off := Some (sint c)
                      else other ~what:"tenv method" key ) ) ;
              methods := (!m, !off) :: !methods
          | 6 ->
              exported := rev_varints c key !exported ~read:uint
          | 7 when Int.equal key (k_len 7) ->
              annots := Some (annot_item d c)
          | 8 when Int.equal key (k_len 8) ->
              info := Some (class_info d c)
          | 9 when Int.equal key (k_var 9) ->
              dummy := bool c
          | 10 when Int.equal key (k_var 10) ->
              source_file := Some (uint c)
          | _ ->
              other ~what:"struct" key ) ) ;
  let names l = List.rev_map l ~f:(name d) in
  { fields= List.rev !fields
  ; statics= List.rev !statics
  ; supers= names !supers
  ; objc_protocols= names !protocols
  ; methods=
      List.rev_map !methods ~f:(fun (m, off) : Struct.tenv_method ->
          {name= procname d m; llvm_offset= off} )
  ; exported_objc_methods= List.rev_map !exported ~f:(procname d)
  ; annots= required "annotation item" !annots
  ; class_info= required "class info" !info
  ; dummy= !dummy
  ; source_file= Option.map !source_file ~f:(file d) }


(** {2 Rows} *)

(** read the stored row [stored] of [kind]: its header and frame are checked, its payload
    decompressed and its [Tables] (field 2) indexed; [f c key] reads every other field, of which
    those in [repeated] may occur more than once. Returns the tables, whose [src] is the payload. *)
let row ?repeated kind stored ~f =
  let s = CaptureFormat.payload kind stored in
  let c = {s; pos= 0; lim= String.length s} in
  let dec = ref None in
  iter_fields ?repeated c (fun key ->
      if Int.equal key (k_len 2) then dec := Some (read_tables c s) else f c key ) ;
  Option.value !dec ~default:(empty_dec s)


let guard kind f =
  match f () with v -> v | exception C.Malformed what -> CaptureFormat.die_malformed kind what


(** a type environment row: the entries' name indices and the spans of their [StructDef] *)
type tenv_row = {dec: dec; entries: (int * int * int) array  (** name index, def start, def stop *)}

let tenv_row kind s =
  guard kind (fun () ->
      let entries = ref [] in
      let dec =
        row ~repeated:(1 lsl 3) kind s ~f:(fun c key ->
            if Int.equal key (k_len 3) then (
              let nm = ref None and def = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_var 1) then nm := Some (uint c)
                      else if Int.equal key (k_len 2) then (
                        let start = c.pos in
                        let stop = len_end c in
                        (* the span includes the length prefix: [struct_def] reads it *)
                        def := Some (start, stop) ;
                        c.pos <- stop )
                      else other ~what:"tenv entry" key ) ) ;
              let start, stop = required "tenv struct" !def in
              (* proto3 writers omit a name index of 0 *)
              entries := (Option.value !nm ~default:0, start, stop) :: !entries )
            else other ~what:"tenv row" key )
      in
      {dec; entries= Array.of_list_rev !entries} )


let tenv_entry_name kind (r : tenv_row) (n, _, _) = guard kind (fun () -> name r.dec n)

let tenv_entry_struct kind (r : tenv_row) (_, start, stop) =
  guard kind (fun () ->
      let c = {s= r.dec.src; pos= start; lim= stop} in
      struct_def r.dec c )


let procname_list s =
  guard ProcnameList (fun () ->
      let ixs = ref [] in
      let dec =
        row ~repeated:(1 lsl 3) ProcnameList s ~f:(fun c key ->
            if Int.equal (key lsr 3) 3 then ixs := rev_varints c key !ixs ~read:uint
            else other ~what:"procedure name list row" key )
      in
      List.rev_map !ixs ~f:(procname dec) )


(** decode every intern-table entry of a stored row, whether anything refers to it or not: the full
    check of [infer debug --capture-roundtrip], beyond what the analysis decodes *)
let decode_every_entry kind stored =
  guard kind (fun () ->
      let d = row ~repeated:(-1) kind stored ~f:(fun c key -> skip c (key land 7)) in
      for i = 0 to d.types.spans.n - 1 do
        ignore (typ d i : Typ.t)
      done ;
      for i = 0 to d.names.spans.n - 1 do
        ignore (name d i : Typ.Name.t)
      done ;
      for i = 0 to d.procnames.spans.n - 1 do
        ignore (procname d i : Procname.t)
      done )


(** {2 Storing a value} *)

(** the column of [kind] in a database, for messages *)
let column : CaptureFormat.kind -> string = function
  | ProcAttributes ->
      "attributes"
  | Cfg ->
      "cfg"
  | ProcnameList ->
      "procedure names"
  | Tenv ->
      "type environment"
  | IntegerWidths ->
      "integer widths"
  | GlobalTenv ->
      "global type environment"


let checked_codec = ref false

(** [--capture-check-codec] on the stored form [stored] of [value], about to be written: the
    production reader gives back [value] ([equal]), re-encoding that gives the same payload, and
    every intern-table entry decodes, used or not. Dies, naming the column and [key], otherwise. *)
let check_codec kind ~key ~encode ~decode ~equal stored value =
  if Config.capture_check_codec then
    let fail fmt =
      F.kasprintf
        (fun what ->
          L.die InternalError "--capture-check-codec: the %s of %s %s" (column kind) key what )
        fmt
    in
    match decode stored with
    | exception e ->
        fail "does not read back: %s" (Exn.to_string e)
    | decoded ->
        if not (equal value decoded) then fail "does not read back as the value written" ;
        if
          not
            (String.equal
               (CaptureFormat.payload kind (encode decoded))
               (CaptureFormat.payload kind stored) )
        then fail "does not re-encode to the same payload" ;
        decode_every_entry kind stored ;
        if not !checked_codec then (
          (* once per process, in infer-out/stats: the tests assert that the check ran *)
          checked_codec := true ;
          StatsLogging.log_count ~label:"capture_check_codec" ~value:1 )


(** the stored form of [value], [encode value], checked by {!check_codec} *)
let store kind ~key ~encode ~decode ~equal value =
  let stored = encode value in
  if String.length stored >= Config.sqlite_max_blob_size then raise SqliteUtils.DataTooBig ;
  check_codec kind ~key ~encode ~decode ~equal stored value ;
  Sqlite3.Data.BLOB stored


(** a stored value that is not a BLOB *)
let not_a_row kind (data : Sqlite3.Data.t) =
  CaptureFormat.die_malformed kind
    (Printf.sprintf "a %s value where a BLOB was expected" (Sqlite3.Data.to_string_debug data))


(** {2 A name index over a type environment row}

    The struct names of C/C++/ObjC type environments are keyed, without decoding them, by an FNV-1a
    hash of the bytes of their qualified name (the [QualName] message: one length-delimited string
    per part), tagged with the [TypName] case; a looked-up [Typ.Name.t] hashes the same bytes from
    its parts. Entries sharing a key (e.g. the instantiations of one template) are told apart by
    decoding their names. *)

let fnv_prime = 0x100000001b3

let fnv_init = 0x4bf29ce484222325

let[@inline] fnv h b = h lxor b * fnv_prime

let fnv_span s pos stop h =
  let h = ref h in
  for i = pos to stop - 1 do
    h := fnv !h (Char.to_int (String.unsafe_get s i))
  done ;
  !h


let fnv_varint h n =
  let h = ref h and n = ref n in
  while !n >= 0x80 do
    h := fnv !h (!n land 0x7f lor 0x80) ;
    n := !n lsr 7
  done ;
  fnv !h !n


(** the key of a qualified name, from its parts, as they are encoded *)
let qual_name_key ~tag q =
  List.fold (QualifiedCppName.Codec.to_repr q) ~init:(fnv fnv_init tag) ~f:(fun h part ->
      let h = fnv h (k_len 1) in
      let h = fnv_varint h (String.length part) in
      fnv_span part 0 (String.length part) h )


(** the key a looked-up name has, if its kind is indexed *)
let query_key (n : Typ.Name.t) =
  match n with
  | CStruct q ->
      Some (qual_name_key ~tag:1 q)
  | CUnion q ->
      Some (qual_name_key ~tag:2 q)
  | CppClass {name= q} ->
      Some (qual_name_key ~tag:3 q)
  | ObjcClass q ->
      Some (qual_name_key ~tag:8 q)
  | ObjcProtocol q ->
      Some (qual_name_key ~tag:9 q)
  | _ ->
      None


(** the key of entry [i] of the names table, read from its bytes, if its kind is indexed *)
let entry_name_key d i =
  let t = d.names in
  if i < 0 || i >= t.spans.n then malformed "type name index %d out of a table of %d" i t.spans.n ;
  let c = {s= d.src; pos= t.spans.a.(2 * i); lim= t.spans.a.((2 * i) + 1)} in
  (* the parts of a [QualName] message at the cursor, folded the way [qual_name_key] folds the parts
     of a name: other fields and the length encoding do not matter *)
  let qual_name_parts ~tag =
    let h = ref (fnv fnv_init tag) in
    nested c (fun c ->
        iter_fields ~repeated:(1 lsl 1) c (fun key ->
            if Int.equal key (k_len 1) then (
              let stop = len_end c in
              h := fnv !h (k_len 1) ;
              h := fnv_varint !h (stop - c.pos) ;
              h := fnv_span c.s c.pos stop !h ;
              c.pos <- stop )
            else skip c (key land 7) ) ) ;
    !h
  in
  one_case c ~what:"type name" (fun key ->
      match key with
      | 10 | 18 | 66 | 74 ->
          Some (qual_name_parts ~tag:(key lsr 3))
      | 26 ->
          let found = ref None in
          nested c (fun c ->
              iter_fields c (fun key ->
                  if Int.equal key (k_len 1) then found := Some (qual_name_parts ~tag:3)
                  else skip c (key land 7) ) ) ;
          !found
      | _ ->
          skip c (key land 7) ;
          None )
