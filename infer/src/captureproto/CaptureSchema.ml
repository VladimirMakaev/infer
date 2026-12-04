(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module D = CaptureWire.Desc

(** The schema of the capture rows, from the linked descriptors: the [capture.proto] text, the
    manifest (one line per allocated number) and the evolution checks against the committed
    manifest. Every check that needs more than one declaration lives here, not in the ppx. *)

exception Schema_error of string

let error fmt = Printf.ksprintf (fun s -> raise (Schema_error s)) fmt

(** {1 Fields, resolved to proto} *)

type label = Implicit | Optional | Repeated | Member  (** oneof member *)

type field =
  { name: string
  ; number: int
  ; label: label
  ; ptype: string  (** proto type *)
  ; mtype: string  (** the type in the manifest: the proto type and, for scalars, the codec *)
  ; table: string option
  ; absent: string  (** what an absent field decodes to *) }

type message =
  { mname: string
  ; fields: field list
  ; oneof: bool
  ; mpos: string
  ; mid: string  (** the declaration's identity *)
  ; mrenamed: (string * string) list }

type enum =
  { ename: string
  ; values: (string * int) list
  ; epos: string
  ; eid: string
  ; erenamed: (string * string) list }

type schema = {messages: message list; enums: enum list}

let rec resolve d = match d.D.kind with D.Alias x -> resolve (Lazy.force x) | _ -> d

let upper_snake s =
  let b = Buffer.create (String.length s + 8) in
  String.iteri s ~f:(fun i c ->
      if Char.is_uppercase c && i > 0 && Char.is_lowercase s.[i - 1] then Buffer.add_char b '_' ;
      Buffer.add_char b (Char.uppercase c) ) ;
  Buffer.contents b


(** the proto name of an enum value: proto3 puts enum values in the scope of their enum's parent *)
let enum_value_name ename c = upper_snake ename ^ "_" ^ upper_snake c

(** a scalar's type in the manifest names its codec when the codec is not the proto type's own
    ([sint64(int)] and [sint64(int64)] accept different ranges; [bytes(IntLit.Z)] is not a string)
*)
let scalar_mtype ~proto ~codec =
  match (proto, codec) with
  | "bool", "bool" | "bytes", "string" | "double", "float" ->
      proto
  | _ ->
      proto ^ "(" ^ codec ^ ")"


(** walk the descriptors from the roots, collecting messages and enums. Two declarations (told apart
    by their identities) with one proto name, an enum and a message with one name, an unknown intern
    table or a table claimed by two types are errors that name both positions. *)
let build (roots : (string * D.card * D.t Lazy.t) list) : schema =
  let messages = Hashtbl.create (module String) in
  let enums = Hashtbl.create (module String) in
  let enum_values = Hashtbl.create (module String) in
  let tables = Hashtbl.create (module String) in
  let claim_message name ~id pos =
    ( match Hashtbl.find enums name with
    | Some e ->
        error "the proto name %s is both the enum of %s and the message of %s" name e.epos pos
    | None ->
        () ) ;
    match Hashtbl.find messages name with
    | Some m when String.equal m.mid id ->
        `Seen
    | Some m ->
        error "two declarations give the proto name %s: %s and %s" name m.mpos pos
    | None ->
        `New
  in
  let rec visit_message (d : D.t) =
    match d.kind with
    | D.Message {fields; oneof} -> (
      match claim_message d.name ~id:d.id d.pos with
      | `Seen ->
          ()
      | `New ->
          let m = {mname= d.name; fields= []; oneof; mpos= d.pos; mid= d.id; mrenamed= d.renamed} in
          (* placeholder against cycles *)
          Hashtbl.set messages ~key:d.name ~data:m ;
          let fs =
            List.filter_map fields ~f:(fun (f : D.field) ->
                if f.derived then None else Some (field ~parent:d f) )
          in
          let numbers = List.map fs ~f:(fun f -> f.number) in
          if List.contains_dup numbers ~compare:Int.compare then
            error "%s (%s): a number is used twice" d.name d.pos ;
          List.iter fs ~f:(fun f ->
              if not (CaptureWire.valid_field_number f.number) then
                error "%s.%s (%s): %d is not a valid field number" d.name f.name d.pos f.number ) ;
          Hashtbl.set messages ~key:d.name ~data:{m with fields= fs} )
    | _ ->
        error "%s (%s) is not a message" d.name d.pos
  and visit_enum (d : D.t) values =
    ( match Hashtbl.find messages d.name with
    | Some m ->
        error "the proto name %s is both the message of %s and the enum of %s" d.name m.mpos d.pos
    | None ->
        () ) ;
    match Hashtbl.find enums d.name with
    | Some e when String.equal e.eid d.id ->
        ()
    | Some e ->
        error "two declarations give the proto enum name %s: %s and %s" d.name e.epos d.pos
    | None ->
        if not (List.exists values ~f:(fun (_, v) -> Int.equal v 0)) then
          error "enum %s (%s) has no 0" d.name d.pos ;
        List.iter values ~f:(fun (c, _) ->
            let vname = enum_value_name d.name c in
            match Hashtbl.find enum_values vname with
            | Some other ->
                error "the enum value name %s is given by %s.%s (%s) and by %s" vname d.name c d.pos
                  other
            | None ->
                Hashtbl.set enum_values ~key:vname
                  ~data:(Printf.sprintf "%s.%s (%s)" d.name c d.pos) ) ;
        Hashtbl.set enums ~key:d.name
          ~data:{ename= d.name; values; epos= d.pos; eid= d.id; erenamed= d.renamed}
  and type_of ~(parent : D.t) ~fname ~number (card : D.card) (d0 : D.t) :
      label * string * string * string option * string =
    let d = resolve d0 in
    let wrapper sub_card inner =
      let wname = parent.name ^ String.capitalize fname in
      let w =
        { D.name= wname
        ; pos= Printf.sprintf "the wrapper of %s.%s" parent.name fname
        ; id= Printf.sprintf "wrapper %s #%d" parent.id number
        ; renamed= []
        ; kind=
            D.Message
              { fields= [{D.fname= "v"; number= 1; card= sub_card; ty= inner; derived= false}]
              ; oneof= false } }
      in
      visit_message w ;
      wname
    in
    let named l n a = (l, n, n, None, a) in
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
    let by_card ~name card =
      match card with
      | D.Req ->
          named Implicit name "default"
      | D.Opt ->
          named Optional name "None"
      | D.List ->
          named Repeated name "[]"
      | D.Case ->
          named Member name "-"
      | D.OptList ->
          named Repeated (wrapper D.Opt (lazy d)) "[]"
    in
    match d.kind with
    | D.Scalar p -> (
        let m = scalar_mtype ~proto:p ~codec:d.name in
        match card with
        | D.OptList ->
            by_card ~name:p card
        | _ ->
            let l, _, _, t, a = by_card ~name:p card in
            (l, p, m, t, a) )
    | D.Enum values ->
        visit_enum d values ;
        by_card ~name:d.name card
    | D.Message _ -> (
        visit_message d ;
        match card with
        | D.OptList ->
            named Repeated (wrapper D.Opt (lazy d)) "[]"
        | c ->
            let l, a = msg_label c in
            named l d.name a )
    | D.Interned {table; entry} -> (
        let e = Lazy.force entry in
        if not (Array.mem CaptureWire.row_tables table ~equal:String.equal) then
          error "%s (%s): unknown intern table %s (the tables are %s)" d.name d.pos table
            (String.concat ~sep:", " (Array.to_list CaptureWire.row_tables)) ;
        ( match Hashtbl.find tables table with
        | Some (n, pos) when not (String.equal n e.name) ->
            error "table %s is claimed by %s (%s) and %s (%s)" table n pos e.name e.pos
        | _ ->
            Hashtbl.set tables ~key:table ~data:(e.name, e.pos) ) ;
        visit_message e ;
        let ref_ l a = (l, "uint32", "uint32", Some table, a) in
        match card with
        | D.Req ->
            ref_ Implicit "malformed"
        | D.Opt ->
            ref_ Implicit "None"
        | D.List ->
            ref_ Repeated "[]"
        | D.OptList ->
            ref_ Repeated "[] (0 = None)"
        | D.Case ->
            ref_ Member "-" )
    | D.OptAlias x -> (
      match card with
      | D.Req ->
          type_of ~parent ~fname ~number D.Opt (Lazy.force x)
      | D.List ->
          type_of ~parent ~fname ~number D.OptList (Lazy.force x)
      | D.Case ->
          named Member (wrapper D.Opt x) "-"
      | D.Opt | D.OptList ->
          error "%s.%s: option of the option alias %s" parent.name fname d.name )
    | D.ListAlias x -> (
      match card with
      | D.Req ->
          type_of ~parent ~fname ~number D.List (Lazy.force x)
      | D.Case ->
          named Member (wrapper D.List x) "-"
      | D.List ->
          named Repeated (wrapper D.List x) "[]"
      | D.Opt | D.OptList ->
          error "%s.%s: option of the list alias %s" parent.name fname d.name )
    | D.Alias _ ->
        assert false
  and field ~parent (f : D.field) : field =
    let label, ptype, mtype, table, absent =
      type_of ~parent ~fname:f.fname ~number:f.number f.card (Lazy.force f.ty)
    in
    {name= f.fname; number= f.number; label; ptype; mtype; table; absent}
  in
  let row_desc name =
    { D.name
    ; pos= "CaptureRow"
    ; id= "row " ^ name
    ; renamed= []
    ; kind= D.Message {fields= []; oneof= false} }
  in
  let row_message ~name fields =
    let d = row_desc name in
    match claim_message name ~id:d.id d.pos with
    | `Seen ->
        error "two rows are named %s" name
    | `New ->
        Hashtbl.set messages ~key:name
          ~data:{mname= name; fields; oneof= false; mpos= d.pos; mid= d.id; mrenamed= []}
  in
  List.iter roots ~f:(fun (row, card, payload) ->
      let label, ptype, mtype, table, absent =
        type_of ~parent:(row_desc row) ~fname:"payload" ~number:2 card (Lazy.force payload)
      in
      row_message ~name:row
        [ { name= "tables"
          ; number= 1
          ; label= Implicit
          ; ptype= "Tables"
          ; mtype= "Tables"
          ; table= None
          ; absent= "empty" }
        ; {name= "payload"; number= 2; label; ptype; mtype; table; absent} ] ) ;
  let table_fields =
    Array.to_list CaptureWire.row_tables
    |> List.filter_mapi ~f:(fun i t ->
        Option.map (Hashtbl.find tables t) ~f:(fun (entry, _) ->
            { name= t
            ; number= i + 1
            ; label= Repeated
            ; ptype= entry
            ; mtype= entry
            ; table= None
            ; absent= "[]" } ) )
  in
  row_message ~name:"Tables" table_fields ;
  { messages= Hashtbl.data messages |> List.sort ~compare:(fun a b -> String.compare a.mname b.mname)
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
        ~f:(fun (c, v) -> p "  %s = %d;\n" (enum_value_name e.ename c) v) ;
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


(** {1 The manifest: one line per allocated number}

    [Message.field number label type [table=t] [oneof] absent=a], [Enum.Value number enum], and
    [Message message] for a message without fields, so that its existence is recorded too. *)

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
      f.mtype
      (match f.table with Some t -> " table=" ^ t | None -> "")
      (if m.oneof then " oneof" else "")
      f.absent
  in
  List.concat_map s.enums ~f:(fun e ->
      List.map e.values ~f:(fun (c, v) -> Printf.sprintf "%s.%s %d enum" e.ename c v) )
  @ List.concat_map s.messages ~f:(fun m ->
      if List.is_empty m.fields then [m.mname ^ " message"] else List.map m.fields ~f:(fl m) )


let tokens l = String.split l ~on:' '

let is_existence_line l = match tokens l with [_; "message"] -> true | _ -> false

(** the identity of a manifest line: "Message.<number>", "Enum.<number>", or "Message message" *)
let line_key l =
  match tokens l with
  | [name; "message"] ->
      name ^ " message"
  | name :: number :: _ :: _ when Option.is_some (Int.of_string_opt number) ->
      let msg = match String.rsplit2 name ~on:'.' with Some (m, _) -> m | None -> name in
      msg ^ "." ^ number
  | _ ->
      error "malformed manifest line: %s" l


(** the message (or enum) a line belongs to *)
let message_of l =
  match tokens l with
  | [name; "message"] ->
      name
  | name :: _ -> (
    match String.rsplit2 name ~on:'.' with Some (m, _) -> m | None -> name )
  | [] ->
      l


(** the derived minor: the number of allocated numbers (existence lines carry none) *)
let minor_of_lines lines = List.count lines ~f:(fun l -> not (is_existence_line l))

let minor roots = minor_of_lines (manifest_lines (build roots))

(** the renames the descriptors declare with [[@pb.was "old"]], as manifest name tokens:
    [(current, old)] *)
let renames (s : schema) =
  let pairs name renamed = List.map renamed ~f:(fun (n, w) -> (name ^ "." ^ n, name ^ "." ^ w)) in
  List.concat_map s.messages ~f:(fun m -> pairs m.mname m.mrenamed)
  @ List.concat_map s.enums ~f:(fun e -> pairs e.ename e.erenamed)


let is_enum_line l = match tokens l with [_; _; "enum"] -> true | _ -> false

(** [l'] is [l] with only the name of the field (or enum value) changed, token by token *)
let name_only_edit l l' =
  match (tokens l, tokens l') with
  | n :: rest, n' :: rest' ->
      List.equal String.equal rest rest'
      && String.equal (message_of l) (message_of l')
      && (not (String.equal n n'))
      && not (is_existence_line l)
  | _ ->
      false


(** a field renamed from [M.old] to [M.new] renames its synthetic wrapper [MOld] to [MNew] too: the
    committed line [l] with the wrapper names of [renames] replaced *)
let rename_wrappers renames l =
  let wrappers =
    List.filter_map renames ~f:(fun (cur, old) ->
        match (String.rsplit2 cur ~on:'.', String.rsplit2 old ~on:'.') with
        | Some (m, n), Some (_, w) ->
            Some (m ^ String.capitalize w, m ^ String.capitalize n)
        | _ ->
            None )
  in
  let rename_token t =
    let msg, member =
      match String.rsplit2 t ~on:'.' with Some (m, x) -> (m, Some x) | None -> (t, None)
    in
    match List.Assoc.find wrappers msg ~equal:String.equal with
    | Some w ->
        Option.value_map member ~default:w ~f:(fun x -> w ^ "." ^ x)
    | None ->
        t
  in
  if List.is_empty wrappers then l else String.concat ~sep:" " (List.map (tokens l) ~f:rename_token)


(** [check ~renames ~committed ~current]: the corrected manifest (the committed lines, with declared
    renames in place, then the additions), or the list of errors. Within a major only additions with
    a valid absence policy are allowed. *)
let check ~renames ~committed ~current =
  let committed = List.map committed ~f:(rename_wrappers renames) in
  let index what lines =
    let tbl = Hashtbl.create (module String) in
    List.iter lines ~f:(fun l ->
        match Hashtbl.add tbl ~key:(line_key l) ~data:l with
        | `Ok ->
            ()
        | `Duplicate ->
            error "%s manifest: two lines for %s" what (line_key l) ) ;
    tbl
  in
  let cur = index "current" current in
  let com = index "committed" committed in
  (* the declaration kind of each name: a message (fields or existence line) or an enum *)
  let kinds lines =
    let tbl = Hashtbl.create (module String) in
    List.iter lines ~f:(fun l ->
        Hashtbl.set tbl ~key:(message_of l) ~data:(if is_enum_line l then `Enum else `Message) ) ;
    tbl
  in
  let current_kinds = kinds current and committed_kinds = kinds committed in
  let kind_name = function `Enum -> "an enum" | `Message -> "a message" in
  let errors = ref [] in
  let err fmt = Printf.ksprintf (fun s -> errors := s :: !errors) fmt in
  let kept =
    List.map committed ~f:(fun l ->
        if is_existence_line l then (
          ( match Hashtbl.find current_kinds (message_of l) with
          | Some `Message ->
              ()
          | Some `Enum | None ->
              err "removed (needs a major bump): %s" l ) ;
          l )
        else
          match Hashtbl.find cur (line_key l) with
          | None ->
              err "removed (needs a major bump): %s" l ;
              l
          | Some l' when String.equal l l' ->
              l
          | Some l' when name_only_edit l l' -> (
              let old_name = List.hd_exn (tokens l) and new_name = List.hd_exn (tokens l') in
              match List.Assoc.find renames new_name ~equal:String.equal with
              | Some w when String.equal w old_name ->
                  l'
              | _ ->
                  err "rename needs [@pb.was %S] on %s (a number cannot be reused): %s\n    now: %s"
                    (Option.value ~default:old_name (List.last (String.split old_name ~on:'.')))
                    new_name l l' ;
                  l )
          | Some l' ->
              err "changed (needs a major bump): %s\n    now: %s" l l' ;
              l )
  in
  let additions =
    List.filter current ~f:(fun l ->
        (not (Hashtbl.mem com (line_key l)))
        (* an existence line of a message the committed manifest already has *)
        && not
             ( is_existence_line l
             && Poly.equal (Hashtbl.find committed_kinds (message_of l)) (Some `Message) ) )
  in
  List.iter additions ~f:(fun l ->
      match Hashtbl.find committed_kinds (message_of l) with
      | None ->
          ()
      | Some kind ->
          let kind' = if is_enum_line l then `Enum else `Message in
          if not (Poly.equal kind kind') then
            err "%s was %s and is now %s (needs a major bump): %s" (message_of l) (kind_name kind)
              (kind_name kind') l
            (* a required field is an error only in a message that rows of earlier minors can contain:
             a new message (a new case or field type) cannot occur in them at all *)
          else if String.is_suffix l ~suffix:"absent=malformed" then
            err "new required field, rows of earlier minors lack it (make it an option): %s" l ) ;
  match List.rev !errors with [] -> Ok (kept @ additions) | errs -> Error errs


(** {1 The committed manifest file} *)

let header ~major =
  Printf.sprintf "# capture schema manifest, major %d: one line per allocated number, append-only"
    major


(** a major as written in VERSION and in the header: a positive decimal without sign or leading zero
*)
let parse_major s =
  if
    (not (String.is_empty s))
    && String.for_all s ~f:Char.is_digit
    && (not (Char.equal s.[0] '0'))
    && String.length s <= 9
  then Some (Int.of_string s)
  else None


(** the major of a manifest file's header, and its lines. The header must be exactly {!header}. *)
let parse_manifest_file lines =
  match List.filter lines ~f:(fun l -> not (String.is_empty l)) with
  | h :: rest -> (
    match String.chop_prefix h ~prefix:"# capture schema manifest, major " with
    | Some tail -> (
        let m = match String.lsplit2 tail ~on:':' with Some (m, _) -> m | None -> tail in
        match parse_major m with
        | Some major when String.equal h (header ~major) ->
            Ok (major, rest)
        | _ ->
            Error ("malformed manifest header: " ^ h) )
    | None ->
        Error ("the manifest does not start with its header: " ^ h) )
  | [] ->
      Error "empty manifest"


(** [manifest_file ~major ~renames ~committed ~current]: the contents of the corrected manifest
    file. When the committed manifest's major is not [major] (a major bump), the manifest starts
    afresh. *)
let manifest_file ~major ~renames ~committed ~current =
  let fresh () = Ok (header ~major :: current) in
  match committed with
  | None ->
      fresh ()
  | Some file -> (
    match parse_manifest_file file with
    | Error e ->
        Error [e]
    | Ok (m, _) when m > major ->
        Error [Printf.sprintf "the manifest's major %d is newer than VERSION's %d" m major]
    | Ok (m, _) when m < major ->
        fresh ()
    | Ok (_, lines) -> (
      match check ~renames ~committed:lines ~current with
      | Ok lines ->
          Ok (header ~major :: lines)
      | Error errs ->
          Error errs ) )


(** [check_history ~major ~renames ~base ~committed ~current]: the committed manifest is exactly the
    one the evolution rules derive from the protected base's manifest and the current descriptors:
    the base's lines (declared renames in place) and the appended additions, each checked by the
    additions rules; or a fresh manifest of a bumped major *)
let check_history ~major ~renames ~base ~committed ~current =
  match (parse_manifest_file base, parse_manifest_file committed) with
  | Error e, _ ->
      Error ["base manifest: " ^ e]
  | _, Error e ->
      Error [e]
  | Ok (mb, _), Ok (mc, _) when mc < mb ->
      Error [Printf.sprintf "the major went down from %d to %d" mb mc]
  | Ok _, Ok (mc, _) when mc <> major ->
      Error [Printf.sprintf "the manifest's major %d is not VERSION's %d" mc major]
  | Ok _, Ok _ -> (
    match manifest_file ~major ~renames ~committed:(Some base) ~current with
    | Error errs ->
        Error errs
    | Ok expected -> (
        let committed = List.filter committed ~f:(fun l -> not (String.is_empty l)) in
        let rec first_difference i e c =
          match (e, c) with
          | [], [] ->
              []
          | l :: _, [] ->
              [Printf.sprintf "line %d missing: %s" i l]
          | [], l :: _ ->
              [Printf.sprintf "line %d is not derived from the descriptors: %s" i l]
          | l :: e', l' :: c' ->
              if String.equal l l' then first_difference (i + 1) e' c'
              else
                [ Printf.sprintf
                    "line %d is not the base's or an appended addition:\n\
                    \    expected: %s\n\
                    \    committed: %s"
                    i l l' ]
        in
        match first_difference 1 expected committed with [] -> Ok () | errs -> Error errs ) )


(** a reader of [major].[minor] reads rows of its major written at its minor or an earlier one *)
let readable ~major ~minor ~row_major ~row_minor = Int.equal row_major major && row_minor <= minor
