(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2
module F = Format

(** A type environment read from a protobuf row is lazy: looking a struct up before anything forces
    the environment must give what decoding the whole row gives, for every kind of name, for valid
    encodings other than the one Infer writes, and for rows holding several entries of one name. *)

(* ---------------------------------------------------------------- wire surgery *)

(** a field: number, wire type, value bytes (the payload of a length-delimited field, the varint
    bytes otherwise) *)
type field = {num: int; wt: int; raw: string}

let varint_bytes n =
  let b = Buffer.create 4 in
  let rec go n =
    if n < 0x80 then Buffer.add_char b (Char.of_int_exn n)
    else (
      Buffer.add_char b (Char.of_int_exn (n land 0x7f lor 0x80)) ;
      go (n lsr 7) )
  in
  go n ;
  Buffer.contents b


let read_varint s pos =
  let rec go pos shift acc =
    let c = Char.to_int s.[pos] in
    let acc = acc lor ((c land 0x7f) lsl shift) in
    if c < 0x80 then (acc, pos + 1) else go (pos + 1) (shift + 7) acc
  in
  go pos 0 0


let fields s =
  let rec go pos acc =
    if pos >= String.length s then List.rev acc
    else
      let key, pos = read_varint s pos in
      let num = key lsr 3 and wt = key land 7 in
      match wt with
      | 0 ->
          let _, stop = read_varint s pos in
          go stop ({num; wt; raw= String.sub s ~pos ~len:(stop - pos)} :: acc)
      | 2 ->
          let n, pos = read_varint s pos in
          go (pos + n) ({num; wt; raw= String.sub s ~pos ~len:n} :: acc)
      | _ ->
          assert false
  in
  go 0 []


let pack fs =
  String.concat
    (List.map fs ~f:(fun {num; wt; raw} ->
         varint_bytes ((num lsl 3) lor wt)
         ^ if Int.equal wt 2 then varint_bytes (String.length raw) ^ raw else raw ) )


(** the protobuf payload of a type environment row, and the row of a payload *)
let payload row = CaptureFormat.payload Tenv row

let with_payload _row p = CaptureFormat.wrap Tenv p


let map_field num f fs = List.map fs ~f:(fun x -> if Int.equal x.num num then f x else x)

(* ---------------------------------------------------------------- type environments *)

let qual = QualifiedCppName.of_list

let int_typ = Typ.mk (Tint IInt)

let template args = Typ.Template {mangled= None; args= List.map args ~f:(fun t -> Typ.TType t)}

let names : Typ.Name.t list =
  [ CStruct (qual ["c_struct"])
  ; CUnion (qual ["c_union"])
  ; CppClass {name= qual ["ns"; "Klass"]; template_spec_info= NoTemplate; is_union= false}
  ; CppClass {name= qual ["ns"; "Vec"]; template_spec_info= template [int_typ]; is_union= false}
  ; CppClass
      {name= qual ["ns"; "Vec"]; template_spec_info= template [Typ.mk (Tint IChar)]; is_union= false}
  ; ObjcClass (qual ["ObjcClass"])
  ; ObjcProtocol (qual ["ObjcProtocol"])
  ; JavaClass (JavaClassName.make ~package:(Some "a.b") ~classname:"Java") ]


(** each struct has a field naming its own type, so that structs of different names differ *)
let mk_tenv ?(dummy = false) names =
  let tenv = Tenv.create () in
  List.iter names ~f:(fun name ->
      let field = Struct.mk_field (Fieldname.make name "f") int_typ in
      ignore (Tenv.mk_struct tenv ~dummy ~fields:[field] name) ) ;
  tenv


let same_struct a b = Int.equal (Stdlib.compare a b) 0

let row_of tenv = Tenv.to_protobuf Tenv tenv

let lazy_of row = Tenv.of_protobuf Tenv row

let show_name = F.asprintf "%a" Typ.Name.pp

let assert_lookup ~what tenv name expected =
  match (Tenv.lookup tenv name, expected) with
  | Some s, Some e ->
      assert_bool (what ^ ": a different struct for " ^ show_name name) (same_struct s e)
  | None, None ->
      ()
  | Some _, None ->
      assert_failure (what ^ ": found " ^ show_name name)
  | None, Some _ ->
      assert_failure (what ^ ": MISSING " ^ show_name name)


(** every name of [original] looked up first in a fresh lazy decoding of [row], then after forcing
*)
let check_against ~what original row =
  Tenv.fold original ~init:() ~f:(fun name def () ->
      assert_lookup ~what:(what ^ " before force") (lazy_of row) name (Some def) ;
      let forced = lazy_of row in
      Tenv.force forced ;
      assert_lookup ~what:(what ^ " after force") forced name (Some def) )


(** forcing the type environment of [row] dies *)
let assert_malformed ~what row =
  match Tenv.force (lazy_of row) with
  | () ->
      assert_failure (what ^ ": accepted")
  | exception _ ->
      ()


let every_kind_of_name _ =
  let original = mk_tenv names in
  let row = row_of original in
  check_against ~what:"canonical row" original row ;
  (* names that are not there, including another instantiation of a template that is *)
  List.iter
    [ Typ.CStruct (qual ["missing"])
    ; Typ.CppClass
        { name= qual ["ns"; "Vec"]
        ; template_spec_info= template [Typ.mk (Tfloat FDouble)]
        ; is_union= false }
    ; Typ.ObjcClass (qual ["Missing"])
    ; Typ.JavaClass (JavaClassName.make ~package:(Some "a.b") ~classname:"Missing") ]
    ~f:(fun name -> assert_lookup ~what:"missing name" (lazy_of row) name None)


let c_cpp_fallback _ =
  (* [Tenv.lookup] falls back from a C struct to the C++ class of the same name and back *)
  let c_name = Typ.CStruct (qual ["shared"]) in
  let cpp_name =
    Typ.CppClass {name= qual ["shared"]; template_spec_info= NoTemplate; is_union= false}
  in
  let check ~stored ~query =
    let original = mk_tenv [stored] in
    let expected = Tenv.lookup original query in
    assert_bool "the fallback finds the struct" (Option.is_some expected) ;
    assert_lookup ~what:"fallback before force" (lazy_of (row_of original)) query expected
  in
  check ~stored:c_name ~query:cpp_name ;
  check ~stored:cpp_name ~query:c_name


(** the payload of the [Tables] of a tenv row (field 2), rewritten by [f] on its fields *)
let map_tables row f =
  with_payload row
    (pack (map_field 2 (fun t -> {t with raw= pack (f (fields t.raw))}) (fields (payload row))))


(** the qualified name inside a name-table entry (field 2 of [Tables]) holding [part], its payload
    replaced by [f] of its fields *)
let rewrite_qual_name ~part f tables =
  map_field 2
    (fun entry ->
      if String.is_substring entry.raw ~substring:part then
        let rewrite_qual q = {q with raw= f (fields q.raw)} in
        let name_case =
          List.map (fields entry.raw) ~f:(fun case ->
              match case.num with
              | 1 | 2 | 8 | 9 ->
                  rewrite_qual case
              | 3 ->
                  {case with raw= pack (map_field 1 rewrite_qual (fields case.raw))}
              | _ ->
                  case )
        in
        {entry with raw= pack name_case}
      else entry )
    tables


let non_canonical_encodings _ =
  let original = mk_tenv names in
  let row = row_of original in
  List.iter ["c_struct"; "Klass"; "Vec"; "ObjcClass"; "ObjcProtocol"; "c_union"] ~f:(fun part ->
      (* a field the schema does not have, inside the qualified name: malformed, since a row of a
         newer schema minor is refused by its header *)
      let unknown_field =
        map_tables row
          (rewrite_qual_name ~part (fun qs -> pack (qs @ [{num= 100; wt= 0; raw= "\001"}])))
      in
      assert_malformed ~what:("unknown field in the name of " ^ part) unknown_field ;
      (* every part length encoded on two bytes (a redundant 0x00 continuation byte) *)
      let long_length =
        map_tables row
          (rewrite_qual_name ~part (fun qs ->
               String.concat
                 (List.map qs ~f:(fun q ->
                      let n = String.length q.raw in
                      assert (n < 0x80) ;
                      "\010" ^ String.of_char (Char.of_int_exn (n lor 0x80)) ^ "\000" ^ q.raw ) ) )
          )
      in
      check_against ~what:("two-byte part lengths in the name of " ^ part) original long_length )


(* duplicates *)

let entry_name_index entry =
  match List.find (fields entry.raw) ~f:(fun f -> Int.equal f.num 1) with
  | Some f ->
      fst (read_varint f.raw 0)
  | None ->
      0


let duplicate_rows () =
  let a = Typ.CStruct (qual ["dup_a"]) and b = Typ.CStruct (qual ["dup_b"]) in
  let tenv = Tenv.create () in
  let field n = Struct.mk_field (Fieldname.make a n) int_typ in
  ignore (Tenv.mk_struct tenv ~dummy:false ~fields:[field "first"] a) ;
  ignore (Tenv.mk_struct tenv ~dummy:true ~fields:[field "last"] b) ;
  let row = row_of tenv in
  let p = fields (payload row) in
  let entries = List.filter p ~f:(fun f -> Int.equal f.num 3) in
  let ia = entry_name_index (List.nth_exn entries 0) in
  (* the second entry (b's definition) renamed to a: same name index *)
  let same_index =
    let n = ref 0 in
    with_payload row
      (pack
         (List.map p ~f:(fun f ->
              if Int.equal f.num 3 then (
                incr n ;
                if Int.equal !n 2 then
                  { f with
                    raw=
                      pack
                        (map_field 1
                           (fun _ -> {num= 1; wt= 0; raw= varint_bytes ia})
                           (fields f.raw) ) }
                else f )
              else f ) ) )
  in
  (* the same, through a second name-table entry equal to a's *)
  let other_index =
    let tables = List.find_exn p ~f:(fun f -> Int.equal f.num 2) in
    let tf = fields tables.raw in
    let name_entries = List.filter tf ~f:(fun f -> Int.equal f.num 2) in
    let copy = List.nth_exn name_entries ia in
    let new_index = List.length name_entries in
    let n = ref 0 in
    with_payload row
      (pack
         (List.map p ~f:(fun f ->
              if Int.equal f.num 2 then {f with raw= pack (tf @ [copy])}
              else if Int.equal f.num 3 then (
                incr n ;
                if Int.equal !n 2 then
                  { f with
                    raw=
                      pack
                        (map_field 1
                           (fun _ -> {num= 1; wt= 0; raw= varint_bytes new_index})
                           (fields f.raw) ) }
                else f )
              else f ) ) )
  in
  let last = Option.value_exn (Tenv.lookup tenv b) in
  (a, last, [("same name index", same_index); ("equal name, other index", other_index)])


let duplicate_names _ =
  let a, last, rows = duplicate_rows () in
  List.iter rows ~f:(fun (what, row) ->
      let check what tenv = assert_lookup ~what tenv a (Some last) in
      (* a lookup first *)
      let t = lazy_of row in
      check (what ^ ": lookup before force") t ;
      Tenv.force t ;
      check (what ^ ": lookup after force") t ;
      (* forcing first *)
      let t = lazy_of row in
      Tenv.force t ;
      check (what ^ ": force then lookup") t ;
      (* the length counts one struct for the name *)
      assert_equal ~printer:string_of_int ~msg:(what ^ ": length") 1 (Tenv.length (lazy_of row)) ;
      (* a fold sees the last definition, once *)
      let folded = Tenv.fold (lazy_of row) ~init:[] ~f:(fun n d acc -> (n, d) :: acc) in
      assert_equal ~msg:(what ^ ": fold") 1 (List.length folded) ;
      assert_bool
        (what ^ ": fold sees the last definition")
        (same_struct (snd (List.hd_exn folded)) last) ;
      (* a replacement wins over every entry of the name, before or after a lookup *)
      let replacement = Struct.internal_mk_struct ~dummy:true a in
      let t = lazy_of row in
      ignore (Tenv.mk_struct t ~default:replacement a) ;
      Tenv.force t ;
      assert_lookup ~what:(what ^ ": replace then force") t a
        (Some (Option.value_exn (Tenv.lookup t a))) ;
      assert_bool
        (what ^ ": the replacement stays")
        (same_struct (Option.value_exn (Tenv.lookup t a)) replacement) ;
      (* merging into an empty environment *)
      let dst = Tenv.create () in
      Tenv.merge ~src:(lazy_of row) ~dst ;
      check (what ^ ": merge") dst )


let tests =
  "capture_tenv_tests"
  >::: [ "every_kind_of_name" >:: every_kind_of_name
       ; "c_cpp_fallback" >:: c_cpp_fallback
       ; "non_canonical_encodings" >:: non_canonical_encodings
       ; "duplicate_names" >:: duplicate_names ]
