(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module C = IRCodecTypes
module L = Logging

(** The reader of the capture protobuf schema (captureproto/*.proto), hand-written and straight into
    Infer's values: the generated code is used to encode only. Decoding into the generated records
    first and converting them would allocate and promote a full intermediate copy of each row, and
    the generated decoders do not validate what they read. It checks three things, at different
    times:

    - Decoding is strict, as below, for everything it decodes. Procedure attributes, CFGs, procedure
      lists and integer widths are decoded entirely when read.
    - A wire-schema scan ({!Schema}) checks field numbers, wire types and nesting, but not the
      values (enumeration codes, table indices) of what decoding does not visit: a type environment
      row as a whole when it is loaded, and the intern-table entries an eagerly decoded row never
      refers to.
    - The semantic checks of a struct of a type environment run when it is first decoded, on lookup.

    So validation of malformed rows is incomplete: a wire-valid entry or struct that is never
    decoded may hold an invalid value, and an earlier occurrence of a nested message overwritten by
    a later one is not checked in eagerly decoded rows. Decoding is strict in that:

    - field numbers are 1 to 2^29 - 1, wire types those of proto3, uint32 values at most 2^32 - 1
      and varints at most 64 bits;
    - a known field with the wrong wire type is malformed;
    - a nested message must be consumed exactly, and may not run past its parent;
    - a message made of one oneof must hold exactly one known case: no case, an unknown case or a
      second case (before or after a known one) is malformed;
    - the message fields the decoders need are present;
    - other unknown fields are skipped (fields added by a later minor version of the schema); a
      repeated singular field keeps its last value, as in protobuf.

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


(** a field this decoder does not know: skipped, unless its number is known (then its wire type is
    wrong) *)
let other c ~what ~max_field key =
  let field = key lsr 3 in
  if field >= 1 && field <= max_field then
    malformed "%s field %d with wire type %d" what field (key land 7)
  else skip c (key land 7)


let max_field = (1 lsl 29) - 1

(** a field key: field number 1 to 2^29 - 1 and a wire type of proto3 (0, 1, 2 or 5) *)
let[@inline] field_key c =
  let key = uint c in
  let field = key lsr 3 and wt = key land 7 in
  if field < 1 || field > max_field then malformed "field number %d (at %d)" field c.pos ;
  if not (Int.equal wt 0 || Int.equal wt 1 || Int.equal wt 2 || Int.equal wt 5) then
    malformed "field %d with wire type %d" field wt ;
  key


(** [iter_fields c f]: [f key] for each field of the message up to the limit *)
let[@inline] iter_fields c f =
  while c.pos < c.lim do
    f (field_key c)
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

(** {2 Wire-schema scan}

    [validate msg c] checks the message at the cursor, and everything nested in it, against the
    schema of captureproto/*.proto, without building any value: the wire type of every known field,
    every nested message consumed exactly, one known case in a message made of one oneof, and the
    presence of the message fields the decoders require. Unknown fields of other messages are
    skipped (fields added by a later minor version). It does not check values (enumeration codes,
    table indices): those are checked by the decoders, when a part is decoded. It scans a type
    environment row at load and the intern-table entries an eagerly decoded row did not use, so a
    wire-level problem there is reported even when the part is never decoded. *)
module Schema = struct
  type field =
    | Varint  (** bool, or an enumeration code: any varint *)
    | U32  (** uint32: at most 2^32 - 1 *)
    | Sint  (** sint64 *)
    | Bytes
    | F64
    | Packed_u32  (** repeated uint32, packed or not *)
    | Packed_sint  (** repeated sint64, packed or not *)
    | Msg of string
    | Req of string  (** a message field the decoders require *)

  type msg = {oneof: bool; fields: field option array  (** by field number *)}

  let mk ?(oneof = false) l =
    let n = List.fold l ~init:0 ~f:(fun m (f, _) -> max m f) in
    let fields = Array.create ~len:(n + 1) None in
    List.iter l ~f:(fun (f, k) -> fields.(f) <- Some k) ;
    {oneof; fields}


  let range a b k = List.init (b - a + 1) ~f:(fun i -> (a + i, k))

  let msgs : (string, msg) Stdlib.Hashtbl.t = Stdlib.Hashtbl.create 128

  let def ?oneof name l = Stdlib.Hashtbl.replace msgs name (mk ?oneof l)

  let () =
    (* capture_typ.proto *)
    def "Typ" [(1, Req "TypDesc"); (2, Req "TypeQuals")] ;
    def "TypeQuals" (range 1 4 Varint) ;
    def ~oneof:true "TypDesc"
      [ (1, U32)
      ; (2, U32)
      ; (3, Varint)
      ; (4, Msg "FunProto")
      ; (5, Varint)
      ; (6, Msg "TPtr")
      ; (7, U32)
      ; (8, Bytes)
      ; (9, Msg "TArray") ] ;
    def "FunProto" [(1, Packed_u32); (2, U32)] ;
    def "TPtr" [(1, U32); (2, U32)] ;
    def "TArray" [(1, U32); (2, Msg "IntLit"); (3, Msg "IntLit")] ;
    def "IntLit" [(1, Req "IntLitValue"); (2, Varint); (3, Varint)] ;
    def ~oneof:true "IntLitValue" [(1, Sint); (2, Bytes)] ;
    def "Mangled" [(1, Bytes); (2, Bytes)] ;
    def "QualName" [(1, Bytes)] ;
    def "Location" [(1, U32); (2, Sint); (3, Sint); (4, U32); (5, Sint)] ;
    def ~oneof:true "TemplateSpec" [(1, Varint); (2, Msg "Template")] ;
    def "Template" [(1, Bytes); (2, Msg "TemplateArg")] ;
    def ~oneof:true "TemplateArg" [(1, U32); (2, Sint); (3, Varint); (4, Varint); (5, Varint)] ;
    def ~oneof:true "TypName"
      [ (1, Msg "QualName")
      ; (2, Msg "QualName")
      ; (3, Msg "CppClassName")
      ; (4, Msg "CSharpClassName")
      ; (5, Msg "ErlangTypeName")
      ; (6, Msg "HackClassName")
      ; (7, Msg "JavaClassName")
      ; (8, Msg "QualName")
      ; (9, Msg "QualName")
      ; (10, Msg "PythonClassName")
      ; (11, Msg "SwiftClassName")
      ; (12, Msg "ObjcBlockSig")
      ; (13, Msg "CFunctionSig")
      ; (14, Msg "Mangled") ] ;
    def "CppClassName" [(1, Req "QualName"); (2, Req "TemplateSpec"); (3, Varint)] ;
    def "JavaClassName" [(1, Bytes); (2, Bytes)] ;
    def "CSharpClassName" [(1, Bytes); (2, Bytes)] ;
    def "HackClassName" [(1, Bytes); (2, Bytes)] ;
    def ~oneof:true "PythonClassName"
      ( range 1 4 Bytes
      @ [ (5, Msg "PyModuleClass")
        ; (6, Msg "PyModuleClass")
        ; (7, Msg "PyModuleAttr")
        ; (8, Bytes)
        ; (9, Bytes)
        ; (10, Varint) ] ) ;
    def "PyModuleClass" [(1, Bytes); (2, Bytes)] ;
    def "PyModuleAttr" [(1, Bytes); (2, Bytes)] ;
    def "SwiftClassName" [(1, Bytes); (2, Bytes); (3, Msg "SwiftClassName")] ;
    def ~oneof:true "ErlangTypeName"
      (range 1 5 Varint @ [(6, Sint); (7, Msg "GenServerPid"); (8, Varint); (9, Varint)]) ;
    def "GenServerPid" [(1, Bytes)] ;
    def "ObjcBlockSig" [(1, U32); (2, Bytes); (3, Bytes)] ;
    def "CFunctionSig" [(1, Req "QualName"); (2, Bytes); (3, Req "TemplateSpec")] ;
    def "Annot" [(1, Bytes); (2, Msg "AnnotParam")] ;
    def "AnnotParam" [(1, Bytes); (2, Req "AnnotValue")] ;
    def ~oneof:true "AnnotValue"
      [ (1, Bytes)
      ; (2, Varint)
      ; (3, Msg "AnnotEnum")
      ; (4, Msg "AnnotArray")
      ; (5, U32)
      ; (6, Msg "Annot") ] ;
    def "AnnotEnum" [(1, U32); (2, Bytes)] ;
    def "AnnotArray" [(1, Msg "AnnotValue")] ;
    def "AnnotItem" [(1, Msg "Annot")] ;
    (* capture_procname.proto *)
    def ~oneof:true "Procname"
      [ (1, Msg "ObjcBlockSig")
      ; (2, Msg "CFunctionSig")
      ; (3, Msg "JavaLikeProc")
      ; (4, Msg "ErlangProc")
      ; (5, Msg "HackProc")
      ; (6, Msg "JavaLikeProc")
      ; (7, Msg "ObjcCppProc")
      ; (8, Msg "PythonProc")
      ; (9, Msg "CFunctionSig")
      ; (10, Msg "SwiftProc") ] ;
    def "JavaLikeProc" [(1, Bytes); (2, Packed_u32); (3, U32); (4, U32); (5, Varint)] ;
    def "ErlangProc" [(1, Bytes); (2, Bytes); (3, Sint)] ;
    def "HackProc" [(1, Msg "HackClassName"); (2, Bytes); (3, Sint)] ;
    def "ObjcCppProc"
      [ (1, U32)
      ; (2, Req "ObjcCppKind")
      ; (3, Bytes)
      ; (4, Msg "ClangParameter")
      ; (5, Req "TemplateSpec") ] ;
    def ~oneof:true "ObjcCppKind"
      [(1, Msg "MangledOpt"); (2, Msg "MangledOpt"); (3, Msg "MangledOpt"); (4, Varint); (5, Varint)] ;
    def "MangledOpt" [(1, Bytes)] ;
    def "ClangParameter" [(1, U32)] ;
    def ~oneof:true "PythonProc" [(1, Bytes); (2, Msg "PythonRegular")] ;
    def "PythonRegular" [(1, Req "PythonClassName"); (2, Bytes)] ;
    def ~oneof:true "SwiftProc" [(1, Msg "SwiftClassMethod"); (2, Msg "Mangled"); (3, Bytes)] ;
    def "SwiftClassMethod" [(1, U32); (2, Req "Mangled")] ;
    (* capture_sil.proto *)
    def ~oneof:true "IdentName" (range 1 4 Varint @ [(5, Bytes)]) ;
    def "Ident" [(1, U32); (2, Req "IdentName"); (3, Sint)] ;
    def "Pvar" [(1, Sint); (2, Req "Mangled"); (3, Req "PvarKind"); (4, Msg "Ident"); (5, Varint)] ;
    def ~oneof:true "PvarKind"
      [ (1, U32)
      ; (2, U32)
      ; (3, Msg "AbducedRetvar")
      ; (4, Msg "AbducedRefParam")
      ; (5, Msg "GlobalVar")
      ; (6, Varint) ] ;
    def "AbducedRetvar" [(1, U32); (2, Req "Location")] ;
    def "AbducedRefParam" [(1, U32); (2, Sint); (3, Req "Location")] ;
    def "GlobalVar" ([(1, U32); (2, Req "TemplateSpec")] @ range 3 9 Varint) ;
    def "Fieldname" [(1, U32); (2, Bytes); (3, Msg "CapturedData"); (4, Varint)] ;
    def "CapturedData" [(1, U32); (2, Varint)] ;
    def "CapturedVar"
      [(1, Req "Pvar"); (2, U32); (3, U32); (4, Msg "CapturedInfo"); (5, Msg "ContextInfo")] ;
    def "CapturedInfo" [(1, Req "Location"); (2, U32)] ;
    def "ContextInfo" [(1, Varint); (2, U32)] ;
    def ~oneof:true "Const" [(1, Msg "IntLit"); (2, U32); (3, Bytes); (4, F64); (5, Msg "IdentName")] ;
    def ~oneof:true "Exp"
      [ (1, Msg "Ident")
      ; (2, Msg "UnOp")
      ; (3, Msg "BinOp")
      ; (4, Msg "Exp")
      ; (5, Msg "Closure")
      ; (6, Msg "Const")
      ; (7, Msg "Cast")
      ; (8, Msg "Pvar")
      ; (9, Msg "Lfield")
      ; (10, Msg "Lindex")
      ; (11, Msg "Sizeof") ] ;
    def "UnOp" [(1, U32); (2, Req "Exp"); (3, U32)] ;
    def "Binop" [(1, U32); (2, U32)] ;
    def "BinOp" [(1, Req "Binop"); (2, Req "Exp"); (3, Req "Exp")] ;
    def "Closure" [(1, U32); (2, Msg "ClosureCapture")] ;
    def "ClosureCapture" [(1, Req "Exp"); (2, Req "CapturedVar")] ;
    def "Cast" [(1, U32); (2, Req "Exp")] ;
    def "Lfield" [(1, Req "Exp"); (2, Varint); (3, Req "Fieldname"); (4, U32)] ;
    def "Lindex" [(1, Req "Exp"); (2, Req "Exp")] ;
    def "Subtype" [(1, Req "SubtypeT"); (2, U32)] ;
    def ~oneof:true "SubtypeT" [(1, Varint); (2, Msg "NameList")] ;
    def "NameList" [(1, Packed_u32)] ;
    def "Sizeof" [(1, U32); (2, Sint); (3, Msg "Exp"); (4, Req "Subtype"); (5, Varint)] ;
    def "CallFlags" (range 1 7 Varint @ [(8, Req "AnnotItem")]) ;
    def ~oneof:true "Var" [(1, Msg "Ident"); (2, Msg "Pvar")] ;
    def ~oneof:true "Instr"
      [(1, Msg "Load"); (2, Msg "Store"); (3, Msg "Prune"); (4, Msg "Call"); (5, Msg "Metadata")] ;
    def "Load" [(1, Req "Ident"); (2, Req "Exp"); (3, U32); (4, Req "Location")] ;
    def "Store" [(1, Req "Exp"); (2, U32); (3, Req "Exp"); (4, Req "Location")] ;
    def "Prune" [(1, Req "Exp"); (2, Req "Location"); (3, Varint); (4, U32)] ;
    def "CallArg" [(1, Req "Exp"); (2, U32)] ;
    def "Call"
      [ (1, Req "Ident")
      ; (2, U32)
      ; (3, Req "Exp")
      ; (4, Msg "CallArg")
      ; (5, Req "Location")
      ; (6, Req "CallFlags") ] ;
    def ~oneof:true "Metadata"
      [ (1, Msg "Location")
      ; (2, Msg "TryLoc")
      ; (3, Msg "ExitScope")
      ; (4, Msg "Nullify")
      ; (5, Sint)
      ; (6, Sint)
      ; (7, Sint)
      ; (8, Varint)
      ; (9, Msg "TryLoc")
      ; (10, Msg "TryLoc")
      ; (11, Msg "VariableLifetimeBegins") ] ;
    def "TryLoc" [(1, Sint); (2, Req "Location")] ;
    def "ExitScope" [(1, Msg "Var"); (2, Req "Location")] ;
    def "Nullify" [(1, Req "Pvar"); (2, Req "Location")] ;
    def "VariableLifetimeBegins" [(1, Req "Pvar"); (2, U32); (3, Req "Location"); (4, Varint)] ;
    def "StructField" [(1, Req "Fieldname"); (2, U32); (3, Req "AnnotItem"); (4, Packed_u32)] ;
    def ~oneof:true "ClassInfo"
      [(1, Varint); (2, Msg "CppClassInfo"); (3, Msg "JavaClassInfo"); (4, U32)] ;
    def "CppClassInfo" [(1, Varint)] ;
    def "JavaClassInfo" [(1, U32); (2, Msg "Location")] ;
    def "TenvMethod" [(1, U32); (2, Sint)] ;
    def "StructDef"
      [ (1, Msg "StructField")
      ; (2, Msg "StructField")
      ; (3, Packed_u32)
      ; (4, Packed_u32)
      ; (5, Msg "TenvMethod")
      ; (6, Packed_u32)
      ; (7, Req "AnnotItem")
      ; (8, Req "ClassInfo")
      ; (9, Varint)
      ; (10, U32) ] ;
    (* capture_row.proto *)
    def "Tables" [(1, Msg "Typ"); (2, Msg "TypName"); (3, Msg "Procname"); (4, Bytes)] ;
    def "Formal" [(1, Req "Mangled"); (2, U32); (3, Req "AnnotItem")] ;
    def "VarData" ([(1, Req "Mangled"); (2, U32); (3, Varint); (4, Msg "Ident")] @ range 5 8 Varint) ;
    def "BlockAsArg" [(1, U32); (2, Varint); (3, Varint)] ;
    def ~oneof:true "ObjcAccessor" [(1, Msg "StructField"); (2, Msg "StructField")] ;
    def "SentinelAttr" [(1, Sint); (2, Sint)] ;
    def "ProcAttributes"
      ( [ (1, U32)
        ; (2, Msg "CapturedVar")
        ; (3, Varint)
        ; (4, Bytes)
        ; (5, Msg "Formal")
        ; (6, Packed_sint)
        ; (7, Packed_sint) ]
      @ range 8 23 Varint
      @ [(24, Msg "BlockAsArg")]
      @ range 25 29 Varint
      @ [ (30, Sint)
        ; (31, Bytes)
        ; (32, Msg "SentinelAttr")
        ; (33, U32)
        ; (34, Req "Location")
        ; (35, Msg "Location")
        ; (36, U32)
        ; (37, Msg "VarData")
        ; (38, Msg "ObjcAccessor")
        ; (39, U32)
        ; (40, U32)
        ; (41, Req "AnnotItem") ]
      @ range 42 44 Varint ) ;
    def "StmtNodeKind" [(1, Bytes); (2, Bytes)] ;
    def "PruneNodeKind" [(1, Varint); (2, U32); (3, U32)] ;
    def ~oneof:true "NodeKind"
      [ (1, Varint)
      ; (2, Varint)
      ; (3, Msg "StmtNodeKind")
      ; (4, Varint)
      ; (5, Msg "PruneNodeKind")
      ; (6, Bytes) ] ;
    def "Node"
      [ (1, Sint)
      ; (2, Sint)
      ; (3, Sint)
      ; (4, Packed_sint)
      ; (5, Msg "Instr")
      ; (6, Req "NodeKind")
      ; (7, Req "Location")
      ; (8, Packed_sint)
      ; (9, U32)
      ; (10, Packed_sint)
      ; (11, Sint) ] ;
    def "Procdesc"
      [ (1, Req "ProcAttributes")
      ; (2, Msg "Node")
      ; (3, Sint)
      ; (4, Sint)
      ; (5, Sint)
      ; (6, Msg "Node")
      ; (7, Msg "Node") ] ;
    def "ProcAttributesRow" [(1, U32); (2, Msg "Tables"); (3, Req "ProcAttributes")] ;
    def "CfgRow" [(1, U32); (2, Msg "Tables"); (3, Req "Procdesc")] ;
    def "ProcnameListRow" [(1, U32); (2, Msg "Tables"); (3, Packed_u32)] ;
    def "TenvEntry" [(1, U32); (2, Req "StructDef")] ;
    def "TenvRow" [(1, U32); (2, Msg "Tables"); (3, Msg "TenvEntry")] ;
    def "IntegerWidthsRow" ([(1, U32)] @ range 2 6 Sint)


  (** the schema compiled: messages refer to each other directly, field kinds by number *)
  type kind =
    | KVarint
    | KU32
    | KBytes
    | KF64
    | KPacked_u32
    | KPacked_sint
    | KMsg of compiled
    | KUnknown

  and compiled =
    {cname: string; coneof: bool; mutable kinds: kind array; mutable required: int  (** bit mask *)}

  let compiled : (string, compiled) Stdlib.Hashtbl.t =
    let tbl = Stdlib.Hashtbl.create 128 in
    Stdlib.Hashtbl.iter
      (fun name (m : msg) ->
        Stdlib.Hashtbl.replace tbl name {cname= name; coneof= m.oneof; kinds= [||]; required= 0} )
      msgs ;
    let resolve name =
      match Stdlib.Hashtbl.find_opt tbl name with
      | Some m ->
          m
      | None ->
          L.die InternalError "capture schema: no message %s" name
    in
    Stdlib.Hashtbl.iter
      (fun name (m : msg) ->
        let c = resolve name in
        c.kinds <-
          Array.map m.fields ~f:(function
            | None ->
                KUnknown
            | Some (Varint | Sint) ->
                KVarint
            | Some U32 ->
                KU32
            | Some Bytes ->
                KBytes
            | Some F64 ->
                KF64
            | Some Packed_u32 ->
                KPacked_u32
            | Some Packed_sint ->
                KPacked_sint
            | Some (Msg sub | Req sub) ->
                KMsg (resolve sub) ) ;
        Array.iteri m.fields ~f:(fun f k ->
            match k with Some (Req _) -> c.required <- c.required lor (1 lsl f) | _ -> () ) )
      msgs ;
    tbl


  (** a varint, skipped: at most 10 bytes, the tenth carrying bit 63 only *)
  let skip_varint c =
    let n = ref 0 in
    while
      let b = byte c in
      incr n ;
      if !n >= 10 && (!n > 10 || b > 1) then malformed "varint overflows 64 bits (at %d)" (c.pos - 1) ;
      b >= 0x80
    do
      ()
    done


  let wrong ~name f wt = malformed "%s field %d with wire type %d" name f wt

  let rec validate m c =
    let seen = ref 0 and present = ref 0 in
    while c.pos < c.lim do
      let key = field_key c in
      let f = key lsr 3 and wt = key land 7 in
      incr seen ;
      ( match if f < Array.length m.kinds then Array.unsafe_get m.kinds f else KUnknown with
      | KUnknown ->
          if m.coneof then malformed "no %s case %d with wire type %d" m.cname f wt else skip c wt
      | KVarint ->
          if wt <> wt_varint then wrong ~name:m.cname f wt ;
          skip_varint c
      | KU32 ->
          if wt <> wt_varint then wrong ~name:m.cname f wt ;
          ignore (uint c)
      | KBytes ->
          if wt <> wt_len then wrong ~name:m.cname f wt ;
          c.pos <- len_end c
      | KF64 ->
          if wt <> 1 then wrong ~name:m.cname f wt ;
          skip c 1
      | KPacked_u32 ->
          if Int.equal wt wt_len then (
            let stop = len_end c in
            let lim = c.lim in
            c.lim <- stop ;
            while c.pos < stop do
              ignore (uint c)
            done ;
            c.lim <- lim )
          else if Int.equal wt wt_varint then ignore (uint c)
          else wrong ~name:m.cname f wt
      | KPacked_sint ->
          if Int.equal wt wt_len then (
            let stop = len_end c in
            let lim = c.lim in
            c.lim <- stop ;
            while c.pos < stop do
              skip_varint c
            done ;
            c.lim <- lim )
          else if Int.equal wt wt_varint then skip_varint c
          else wrong ~name:m.cname f wt
      | KMsg sub ->
          if wt <> wt_len then wrong ~name:m.cname f wt ;
          present := !present lor (1 lsl f) ;
          let stop = len_end c in
          let lim = c.lim in
          c.lim <- stop ;
          validate sub c ;
          c.lim <- lim ) ;
      if m.coneof && !seen > 1 then malformed "%s with a second case (field %d)" m.cname f
    done ;
    if m.coneof && Int.equal !seen 0 then malformed "%s without a case" m.cname ;
    let missing = m.required land lnot !present in
    if not (Int.equal missing 0) then missing_field m missing


  and missing_field m missing =
    Array.iteri m.kinds ~f:(fun f k ->
        match k with
        | KMsg sub when missing land (1 lsl f) <> 0 ->
            malformed "%s without its field %d (%s)" m.cname f sub.cname
        | _ ->
            () )


  let find name =
    match Stdlib.Hashtbl.find_opt compiled name with
    | Some m ->
        m
    | None ->
        L.die InternalError "capture schema: no message %s" name


  let tenv_row = find "TenvRow"

  let typ = find "Typ"

  let typ_name = find "TypName"

  let procname = find "Procname"

  (** the message [name] up to the cursor's limit *)
  let message name c = validate (find name) c
end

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
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) || Int.equal key (k_len 2) || Int.equal key (k_len 3) then (
            let stop = len_end c in
            Spans.add (match key lsr 3 with 1 -> types | 2 -> names | _ -> procnames) c.pos stop ;
            c.pos <- stop )
          else if Int.equal key (k_len 4) then
            files := SourceFile.SQLite.deserialize (TEXT (string c)) :: !files
          else other c ~what:"tables" ~max_field:4 key ) ) ;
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
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then parts := string c :: !parts
          else other c ~what:"qualified name" ~max_field:1 key ) ) ;
  QualifiedCppName.Codec.of_repr (List.rev !parts)


let mangled c =
  let plain = ref "" and mangled = ref None in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then plain := string c
          else if Int.equal key (k_len 2) then mangled := Some (string c)
          else other c ~what:"mangled" ~max_field:2 key ) ) ;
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
          else other c ~what:"int literal" ~max_field:3 key ) ) ;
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
          else other c ~what:"location" ~max_field:5 key ) ) ;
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
                      else other c ~what:"gen_server pid" ~max_field:1 key ) ) ;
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
          else other c ~what:"hack class name" ~max_field:2 key ) ) ;
  HackClassName.Codec.of_repr {namespace= !namespace; classname= !classname}


let two_strings c ~what =
  let a = ref "" and b = ref "" in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then a := string c
          else if Int.equal key (k_len 2) then b := string c
          else other c ~what ~max_field:2 key ) ) ;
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
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then mangled := string c
          else if Int.equal key (k_len 2) then plain_name := Some (string c)
          else if Int.equal key (k_len 3) then args := swift_class c :: !args
          else other c ~what:"swift class name" ~max_field:3 key ) ) ;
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
                else other c ~what:"type qualifiers" ~max_field:4 key ) ) ;
        quals :=
          Some
            (Typ.Codec.quals_of_repr
               { is_const= !is_const
               ; is_reference= !is_reference
               ; is_restrict= !is_restrict
               ; is_volatile= !is_volatile } ) )
      else other c ~what:"type" ~max_field:2 key ) ;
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
              iter_fields c (fun key ->
                  if Int.equal (key lsr 3) 1 then params := rev_varints c key !params ~read:uint
                  else if Int.equal key (k_var 2) then ret := uint c
                  else other c ~what:"function prototype" ~max_field:2 key ) ) ;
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
                  else other c ~what:"pointer type" ~max_field:2 key ) ) ;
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
                  else other c ~what:"array type" ~max_field:3 key ) ) ;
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
                  else other c ~what:"C++ class name" ~max_field:3 key ) ) ;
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
          else other c ~what ~max_field:2 key ) ) ;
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
                  iter_fields c (fun key ->
                      if Int.equal key (k_len 1) then mangled := Some (string c)
                      else if Int.equal key (k_len 2) then args := template_arg d c :: !args
                      else other c ~what:"template" ~max_field:2 key ) ) ;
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
          else other c ~what:"objc block signature" ~max_field:3 key ) ) ;
  {class_name= Option.map !class_name ~f:(name d); name= !name_; mangled= !mangled}


and c_function_sig d c : Typ.c_function_sig =
  let c_name = ref None and c_mangled = ref None and c_template_args = ref None in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then c_name := Some (qual_name c)
          else if Int.equal key (k_len 2) then c_mangled := Some (string c)
          else if Int.equal key (k_len 3) then c_template_args := Some (template_spec d c)
          else other c ~what:"C function signature" ~max_field:3 key ) ) ;
  { c_name= required "C function name" !c_name
  ; c_mangled= !c_mangled
  ; c_template_args= required "C template args" !c_template_args }


(** {2 Annotations} *)

let rec annot d c : Annot.t =
  let class_name = ref "" and params = ref [] in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then class_name := string c
          else if Int.equal key (k_len 2) then (
            let pname = ref None and value = ref None in
            nested c (fun c ->
                iter_fields c (fun key ->
                    if Int.equal key (k_len 1) then pname := Some (string c)
                    else if Int.equal key (k_len 2) then value := Some (annot_value d c)
                    else other c ~what:"annotation parameter" ~max_field:2 key ) ) ;
            params :=
              ({name= !pname; value= required "annotation value" !value} : Annot.parameter)
              :: !params )
          else other c ~what:"annotation" ~max_field:2 key ) ) ;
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
                      else other c ~what:"annotation enum" ~max_field:2 key ) ) ;
              Enum {class_typ= typ d !t; value= !value}
          | 34 ->
              let values = ref [] in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_len 1) then values := annot_value d c :: !values
                      else other c ~what:"annotation array" ~max_field:1 key ) ) ;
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
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then annots := annot d c :: !annots
          else other c ~what:"annotation item" ~max_field:1 key ) ) ;
  List.rev !annots


(** {2 Procedure names} *)

let java_like d c ~what =
  let method_name = ref ""
  and params = ref []
  and class_name = ref 0
  and return_type = ref None
  and is_static = ref false in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then method_name := string c
          else if Int.equal (key lsr 3) 2 then params := rev_varints c key !params ~read:uint
          else if Int.equal key (k_var 3) then class_name := uint c
          else if Int.equal key (k_var 4) then return_type := Some (uint c)
          else if Int.equal key (k_var 5) then is_static := bool c
          else other c ~what ~max_field:5 key ) ) ;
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
          else other c ~what:"optional mangled name" ~max_field:1 key ) ) ;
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
                  else other c ~what:"erlang procedure" ~max_field:3 key ) ) ;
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
                  else other c ~what:"hack procedure" ~max_field:3 key ) ) ;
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
              iter_fields c (fun key ->
                  if Int.equal key (k_var 1) then class_name := uint c
                  else if Int.equal key (k_len 2) then kind := Some (objc_cpp_kind c)
                  else if Int.equal key (k_len 3) then method_name := string c
                  else if Int.equal key (k_len 4) then (
                    let n = ref None in
                    nested c (fun c ->
                        iter_fields c (fun key ->
                            if Int.equal key (k_var 1) then n := Some (uint c)
                            else other c ~what:"clang parameter" ~max_field:1 key ) ) ;
                    params := !n :: !params )
                  else if Int.equal key (k_len 5) then template_args := Some (template_spec d c)
                  else other c ~what:"ObjC/C++ procedure" ~max_field:5 key ) ) ;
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
                              else other c ~what:"python regular procedure" ~max_field:2 key ) ) ;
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
                              else other c ~what:"swift class method" ~max_field:2 key ) ) ;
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
                    else other c ~what:"captured data" ~max_field:2 key ) ) ;
            captured_data :=
              Some
                ( {capture_mode= C.capture_mode_of_code !mode; is_function_pointer= !fp}
                  : Fieldname.captured_data ) )
          else if Int.equal key (k_var 4) then is_weak := Some (bool c)
          else other c ~what:"field name" ~max_field:4 key ) ) ;
  Fieldname.Codec.of_repr
    { class_name= name d !class_name
    ; field_name= !field_name
    ; captured_data= !captured_data
    ; is_weak= !is_weak }


let struct_field d c : Struct.field =
  let fname = ref None and t = ref 0 and annot = ref None and attrs = ref [] in
  nested c (fun c ->
      iter_fields c (fun key ->
          if Int.equal key (k_len 1) then fname := Some (fieldname d c)
          else if Int.equal key (k_var 2) then t := uint c
          else if Int.equal key (k_len 3) then annot := Some (annot_item d c)
          else if Int.equal (key lsr 3) 4 then attrs := rev_varints c key !attrs ~read:uint
          else other c ~what:"struct field" ~max_field:4 key ) ) ;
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
                      else other c ~what:"C++ class info" ~max_field:1 key ) ) ;
              CppClassInfo {is_trivially_copyable= !tc}
          | 26 ->
              let kind = ref 0 and loc = ref None in
              nested c (fun c ->
                  iter_fields c (fun key ->
                      if Int.equal key (k_var 1) then kind := uint c
                      else if Int.equal key (k_len 2) then loc := Some (location d c)
                      else other c ~what:"java class info" ~max_field:2 key ) ) ;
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
      iter_fields c (fun key ->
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
                      else other c ~what:"tenv method" ~max_field:2 key ) ) ;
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
              other c ~what:"struct" ~max_field:10 key ) ) ;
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

(** Rows of the kinds decoded lazily (type environments) are scanned as a whole against the wire
    schema before anything is decoded from them. Rows of the other kinds are decoded entirely by the
    strict decoders, which then scan the intern-table entries nobody referred to
    ({!validate_unread}). *)
let validate_whole : CaptureFormat.kind -> bool = function
  | Tenv | GlobalTenv ->
      true
  | ProcAttributes | Cfg | ProcnameList | IntegerWidths ->
      false


(** read the stored row [s] of [kind]: its header is checked, its [Tables] (field 2) indexed and its
    schema minor (field 1) skipped; [f c key] reads every other field. Returns the tables. *)
let row kind s ~f =
  let start, stop = CaptureFormat.payload_bounds kind s in
  let whole = validate_whole kind in
  (* decoded lazily: the whole row, against the wire schema, now *)
  if whole then Schema.validate Schema.tenv_row {s; pos= start; lim= stop} ;
  let c = {s; pos= start; lim= stop} in
  let dec = ref None in
  iter_fields c (fun key ->
      if Int.equal key (k_var 1) then ignore (uint c) (* schema_minor: any minor of this major *)
      else if Int.equal key (k_len 2) then dec := Some (read_tables c s)
      else f c key ) ;
  Option.value !dec ~default:(empty_dec s)


(** scan, against the wire schema, the intern-table entries no decoder has read: after a row is
    decoded entirely, so that the wire structure of an entry nobody refers to is checked too, and an
    entry already decoded (and so checked) is not parsed twice *)
let validate_unread (d : dec) =
  let check (t : _ table) schema =
    for i = 0 to t.spans.n - 1 do
      if Option.is_none (Array.unsafe_get t.memo i) then
        Schema.validate schema {s= d.src; pos= t.spans.a.(2 * i); lim= t.spans.a.((2 * i) + 1)}
    done
  in
  check d.types Schema.typ ;
  check d.names Schema.typ_name ;
  check d.procnames Schema.procname


let guard kind f =
  match f () with v -> v | exception C.Malformed what -> CaptureFormat.die_malformed kind what


(** a type environment row: the entries' name indices and the spans of their [StructDef] *)
type tenv_row = {dec: dec; entries: (int * int * int) array  (** name index, def start, def stop *)}

let tenv_row kind s =
  guard kind (fun () ->
      let entries = ref [] in
      let dec =
        row kind s ~f:(fun c key ->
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
                      else other c ~what:"tenv entry" ~max_field:2 key ) ) ;
              let start, stop = required "tenv struct" !def in
              entries := (required "tenv entry name" !nm, start, stop) :: !entries )
            else other c ~what:"tenv row" ~max_field:3 key )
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
        row ProcnameList s ~f:(fun c key ->
            if Int.equal (key lsr 3) 3 then ixs := rev_varints c key !ixs ~read:uint
            else other c ~what:"procedure name list row" ~max_field:3 key )
      in
      let procnames = List.rev_map !ixs ~f:(procname dec) in
      validate_unread dec ;
      procnames )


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
        iter_fields c (fun key ->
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
