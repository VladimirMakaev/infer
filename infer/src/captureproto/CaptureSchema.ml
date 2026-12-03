(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module D = CaptureWire.Desc

(** The schema of the capture rows, from the linked descriptors: the [capture.proto] text, the
    manifest (one line per allocated number) and the evolution check against the committed manifest.
    Every check that needs more than one declaration lives here, not in the ppx. *)

exception Schema_error of string

let error fmt = Printf.ksprintf (fun s -> raise (Schema_error s)) fmt

(** {1 Fields, resolved to proto} *)

type label = Implicit | Optional | Repeated | Member  (** oneof member *)

type field =
  { name: string
  ; number: int
  ; label: label
  ; ptype: string  (** proto type *)
  ; table: string option
  ; absent: string  (** what an absent field decodes to *) }

type message = {mname: string; fields: field list; oneof: bool; mpos: string}

type enum = {ename: string; values: (string * int) list}

type schema = {messages: message list; enums: enum list}

let rec resolve d = match d.D.kind with D.Alias x -> resolve (Lazy.force x) | _ -> d

let upper_snake s =
  let b = Buffer.create (String.length s + 8) in
  String.iteri s ~f:(fun i c ->
      if Char.is_uppercase c && i > 0 && Char.is_lowercase s.[i - 1] then Buffer.add_char b '_' ;
      Buffer.add_char b (Char.uppercase c) ) ;
  Buffer.contents b


(** walk the descriptors from the roots, collecting messages and enums *)
let build (roots : (string * (string * int * D.card * D.t Lazy.t) list) list) : schema =
  let messages = Hashtbl.create (module String) in
  let enums = Hashtbl.create (module String) in
  let order = ref [] in
  let tables = Hashtbl.create (module String) in
  let add_message m =
    match Hashtbl.find messages m.mname with
    | Some m' ->
        if not (String.equal m.mpos m'.mpos) then
          error "two declarations give the proto name %s: %s and %s" m.mname m.mpos m'.mpos
    | None ->
        Hashtbl.set messages ~key:m.mname ~data:m ;
        order := m.mname :: !order
  in
  let rec visit_message (d : D.t) =
    match d.kind with
    | D.Message {fields; oneof; _} ->
        if not (Hashtbl.mem messages d.name) then (
          (* placeholder against cycles *)
          Hashtbl.set messages ~key:d.name ~data:{mname= d.name; fields= []; oneof; mpos= d.pos} ;
          let fs =
            List.filter_map fields ~f:(fun (f : D.field) ->
                if f.derived then None else Some (field d.name f) )
          in
          let numbers = List.map fs ~f:(fun f -> f.number) in
          if List.contains_dup numbers ~compare:Int.compare then
            error "%s (%s): a number is used twice" d.name d.pos ;
          Hashtbl.set messages ~key:d.name ~data:{mname= d.name; fields= fs; oneof; mpos= d.pos} ;
          order := d.name :: !order )
    | _ ->
        error "%s (%s) is not a message" d.name d.pos
  and type_of ~parent ~fname (card : D.card) (d0 : D.t) : label * string * string option * string =
    let d = resolve d0 in
    let wrapper sub_card inner =
      let wname = parent ^ String.capitalize fname in
      let w =
        { D.name= wname
        ; pos= d.pos ^ " (wrapper)"
        ; kind=
            D.Message
              { fields= [{D.fname= "v"; number= 1; card= sub_card; ty= inner; derived= false}]
              ; oneof= false
              ; reserved= [] } }
      in
      visit_message w ;
      wname
    in
    let msg_label = function
      | D.Req ->
          (Implicit, "malformed")
      | D.Opt ->
          (Optional, "None")
      | D.List ->
          (Repeated, "[]")
      | D.Case ->
          (Member, "-")
      | D.OptList ->
          assert false
    in
    match d.kind with
    | D.Scalar p | D.Custom p -> (
      match card with
      | D.Req ->
          (Implicit, p, None, "default")
      | D.Opt ->
          (Optional, p, None, "None")
      | D.List ->
          (Repeated, p, None, "[]")
      | D.Case ->
          (Member, p, None, "-")
      | D.OptList ->
          (Repeated, wrapper D.Opt (lazy d), None, "[]") )
    | D.Enum values -> (
        if not (Hashtbl.mem enums d.name) then (
          if not (List.exists values ~f:(fun (_, v) -> Int.equal v 0)) then
            error "enum %s has no 0" d.name ;
          Hashtbl.set enums ~key:d.name ~data:{ename= d.name; values} ) ;
        match card with
        | D.Req ->
            (Implicit, d.name, None, "default")
        | D.Opt ->
            (Optional, d.name, None, "None")
        | D.List ->
            (Repeated, d.name, None, "[]")
        | D.Case ->
            (Member, d.name, None, "-")
        | D.OptList ->
            (Repeated, wrapper D.Opt (lazy d), None, "[]") )
    | D.Message _ -> (
        visit_message d ;
        match card with
        | D.OptList ->
            (Repeated, wrapper D.Opt (lazy d), None, "[]")
        | c ->
            let l, a = msg_label c in
            (l, d.name, None, a) )
    | D.Interned {table; entry} -> (
        let e = Lazy.force entry in
        ( match Hashtbl.find tables table with
        | Some n when not (String.equal n e.name) ->
            error "table %s is claimed by %s and %s" table n e.name
        | _ ->
            Hashtbl.set tables ~key:table ~data:e.name ) ;
        visit_message e ;
        match card with
        | D.Req ->
            (Implicit, "uint32", Some table, "malformed")
        | D.Opt ->
            (Implicit, "uint32", Some table, "None")
        | D.List ->
            (Repeated, "uint32", Some table, "[]")
        | D.OptList ->
            (Repeated, "uint32", Some table, "[] (0 = None)")
        | D.Case ->
            (Member, "uint32", Some table, "-") )
    | D.OptAlias x -> (
      match card with
      | D.Req ->
          type_of ~parent ~fname D.Opt (Lazy.force x)
      | D.List ->
          type_of ~parent ~fname D.OptList (Lazy.force x)
      | D.Case ->
          (Member, wrapper D.Opt x, None, "-")
      | D.Opt | D.OptList ->
          error "%s.%s: option of the option alias %s" parent fname d.name )
    | D.ListAlias x -> (
      match card with
      | D.Req ->
          type_of ~parent ~fname D.List (Lazy.force x)
      | D.Case ->
          (Member, wrapper D.List x, None, "-")
      | D.List ->
          (Repeated, wrapper D.List x, None, "[]")
      | D.Opt | D.OptList ->
          error "%s.%s: option of the list alias %s" parent fname d.name )
    | D.Alias _ ->
        assert false
  and field parent (f : D.field) : field =
    let label, ptype, table, absent = type_of ~parent ~fname:f.fname f.card (Lazy.force f.ty) in
    {name= f.fname; number= f.number; label; ptype; table; absent}
  in
  let table_fields = ref [] in
  List.iter roots ~f:(fun (row, payloads) ->
      let payload_fields =
        List.map payloads ~f:(fun (name, number, card, payload) ->
            let label, ptype, table, absent =
              type_of ~parent:row ~fname:name card (Lazy.force payload)
            in
            {name; number; label; ptype; table; absent} )
      in
      add_message
        { mname= row
        ; fields=
            { name= "tables"
            ; number= 1
            ; label= Implicit
            ; ptype= "Tables"
            ; table= None
            ; absent= "empty" }
            :: payload_fields
        ; oneof= false
        ; mpos= "CaptureRow" } ) ;
  Array.iteri CaptureWire.Row.tables ~f:(fun i t ->
      match Hashtbl.find tables t with
      | Some entry ->
          table_fields :=
            {name= t; number= i + 1; label= Repeated; ptype= entry; table= None; absent= "[]"}
            :: !table_fields
      | None ->
          () ) ;
  add_message
    {mname= "Tables"; fields= List.rev !table_fields; oneof= false; mpos= "CaptureWire.Row"} ;
  { messages=
      List.rev_map !order ~f:(fun n -> Hashtbl.find_exn messages n)
      |> List.dedup_and_sort ~compare:(fun a b -> String.compare a.mname b.mname)
  ; enums= Hashtbl.data enums |> List.sort ~compare:(fun a b -> String.compare a.ename b.ename) }


(** {1 The .proto text} *)

let label_text = function
  | Implicit | Member ->
      ""
  | Optional ->
      "optional "
  | Repeated ->
      "repeated "


let proto_text ~major (s : schema) =
  let b = Buffer.create 65536 in
  let p fmt = Printf.bprintf b fmt in
  p "// Generated by CaptureProtoGen from [@@deriving capture]: do not edit.\n" ;
  p "// Interned references (table=...) are uint32 index+1 into the row's Tables; 0 means None.\n\n" ;
  p "syntax = \"proto3\";\n\npackage infer.capture.v%d;\n" major ;
  List.iter s.enums ~f:(fun e ->
      p "\nenum %s {\n" e.ename ;
      List.iter
        (List.sort e.values ~compare:(fun (_, a) (_, b) -> Int.compare a b))
        ~f:(fun (c, v) -> p "  %s_%s = %d;\n" (upper_snake e.ename) (upper_snake c) v) ;
      p "}\n" ) ;
  List.iter s.messages ~f:(fun m ->
      p "\nmessage %s {\n" m.mname ;
      let fields = List.sort m.fields ~compare:(fun a b -> Int.compare a.number b.number) in
      let line indent f =
        p "%s%s%s %s = %d;%s\n" indent (label_text f.label) f.ptype f.name f.number
          (match f.table with Some t -> Printf.sprintf "  // %s" t | None -> "")
      in
      if m.oneof then (
        p "  oneof oneof_case {\n" ;
        List.iter fields ~f:(line "    ") ;
        p "  }\n" )
      else List.iter fields ~f:(line "  ") ;
      p "}\n" ) ;
  Buffer.contents b


(** {1 The manifest: one line per allocated number} *)

let manifest_lines (s : schema) =
  let fl m f =
    Printf.sprintf "%s.%s %d %s %s%s%s absent=%s" m.mname f.name f.number
      ( match f.label with
      | Implicit ->
          "implicit"
      | Optional ->
          "optional"
      | Repeated ->
          "repeated"
      | Member ->
          "member" )
      f.ptype
      (match f.table with Some t -> " table=" ^ t | None -> "")
      (if m.oneof then " oneof" else "")
      f.absent
  in
  List.concat_map s.enums ~f:(fun e ->
      List.map e.values ~f:(fun (c, v) -> Printf.sprintf "%s.%s %d enum" e.ename c v) )
  @ List.concat_map s.messages ~f:(fun m -> List.map m.fields ~f:(fl m))


(** the identity of a manifest line: "Message.<number>" (or "Enum.<number>") *)
let line_key l =
  match String.split l ~on:' ' with
  | name :: number :: _ ->
      let msg = match String.rsplit2 name ~on:'.' with Some (m, _) -> m | None -> name in
      msg ^ "." ^ number
  | _ ->
      error "malformed manifest line: %s" l


(** [check ~committed ~current]: the corrected manifest (the committed lines, then the additions),
    or the list of errors. Within a major only additions with a valid absence policy are allowed. *)
let check ~committed ~current =
  let cur = Hashtbl.create (module String) in
  List.iter current ~f:(fun l -> Hashtbl.set cur ~key:(line_key l) ~data:l) ;
  let com = Hashtbl.create (module String) in
  List.iter committed ~f:(fun l -> Hashtbl.set com ~key:(line_key l) ~data:l) ;
  let errors =
    List.filter_map committed ~f:(fun l ->
        match Hashtbl.find cur (line_key l) with
        | None ->
            Some (Printf.sprintf "removed (needs a major bump): %s" l)
        | Some l' when not (String.equal l l') ->
            Some (Printf.sprintf "changed (needs a major bump): %s\n    now: %s" l l')
        | Some _ ->
            None )
  in
  let additions = List.filter current ~f:(fun l -> not (Hashtbl.mem com (line_key l))) in
  (* a required field is an error only in a message that rows of earlier minors can contain: a new
     message (a new case or field type) cannot occur in them at all *)
  let message_of l =
    match String.lsplit2 (line_key l) ~on:'.' with Some (m, _) -> m | None -> l
  in
  let committed_messages = Hash_set.of_list (module String) (List.map committed ~f:message_of) in
  let bad_additions =
    List.filter_map additions ~f:(fun l ->
        if
          Hash_set.mem committed_messages (message_of l)
          && String.is_suffix l ~suffix:"absent=malformed"
        then
          Some
            (Printf.sprintf
               "new required field, rows of earlier minors lack it (make it an option): %s" l )
        else None )
  in
  match errors @ bad_additions with [] -> Ok (committed @ additions) | errs -> Error errs
