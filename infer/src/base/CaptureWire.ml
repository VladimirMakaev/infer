(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

let ( = ), ( <> ), ( < ), ( > ), ( <= ), ( >= ) = Int.(( = ), ( <> ), ( < ), ( > ), ( <= ), ( >= ))

(** Runtime of [[@@deriving capture]]: canonical protobuf wire primitives, a backwards encoder, an
    ordered canonical-only decoder, per-row intern tables, the field contract of the builtin types
    and the combinators the generated contracts are made of, and schema descriptors. *)

exception Malformed of string

let malformed fmt = Printf.ksprintf (fun s -> raise (Malformed s)) fmt

let wt_varint = 0

let wt_fixed64 = 1

let wt_len = 2

let max_tables = 8

(** {1 Descriptors} *)

module Desc = struct
  type card = Req | Opt | List | OptList | Case

  type field =
    { fname: string
    ; number: int
    ; card: card
    ; ty: t Lazy.t
    ; derived: bool  (** not stored: recomputed on decode *) }

  and kind =
    | Scalar of string  (** proto scalar type *)
    | Enum of (string * int) list
    | Message of {fields: field list; oneof: bool; reserved: int list}
    | Interned of {table: string; entry: t Lazy.t}
    | Alias of t Lazy.t
    | OptAlias of t Lazy.t
    | ListAlias of t Lazy.t
    | Custom of string  (** a hand-written field codec: the proto type it is written as *)

  and t = {name: string; kind: kind; pos: string}

  let pos_of (file, line, _, _) = Printf.sprintf "%s:%d" file line

  let scalar name proto = {name; kind= Scalar proto; pos= "CaptureWire"}
end

(** {1 Encoder: written backwards, so a nested length is known when its key is written} *)

module Table0 = struct
  type 'a t = {id: int; name: string; mutable enc: Obj.t; mutable dec: Obj.t}

  let count = ref 0

  let all : (string * Obj.t) list ref = ref []
end

module Enc = struct
  (** a row's intern table: entry bytes to index, open addressing; a slot is live only if its
      generation is the row's, so starting a row is O(1) *)
  type tab =
    { mutable keys: string array
    ; mutable vals: int array
    ; mutable kgen: int array
    ; mutable entries: string array  (** by index *)
    ; mutable count: int
    ; memo_v: Obj.t array
    ; memo_i: int array
    ; memo_gen: int array }

  type row = {tabs: tab array; mutable pool: t list; mutable gen: int}

  and t = {mutable buf: Bytes.t; mutable pos: int; row: row}

  let memo_size = 1024

  let memo_enabled = ref true

  let new_tab () =
    { keys= Array.create ~len:256 ""
    ; vals= Array.create ~len:256 0
    ; kgen= Array.create ~len:256 (-1)
    ; entries= Array.create ~len:64 ""
    ; count= 0
    ; memo_v= Array.create ~len:memo_size (Obj.repr 0)
    ; memo_i= Array.create ~len:memo_size 0
    ; memo_gen= Array.create ~len:memo_size (-1) }


  let make_buf row = {buf= Bytes.create 4096; pos= 4096; row}

  let create () =
    let row = {tabs= Array.init max_tables ~f:(fun _ -> new_tab ()); pool= []; gen= 0} in
    make_buf row


  let reset e = e.pos <- Bytes.length e.buf

  let start_row e =
    reset e ;
    e.row.gen <- e.row.gen + 1 ;
    Array.iter e.row.tabs ~f:(fun tab -> tab.count <- 0)


  let grow e need =
    let len = Bytes.length e.buf in
    let used = len - e.pos in
    let len' = max (2 * len) (used + need + 64) in
    let buf' = Bytes.create len' in
    Bytes.blit ~src:e.buf ~src_pos:e.pos ~dst:buf' ~dst_pos:(len' - used) ~len:used ;
    e.buf <- buf' ;
    e.pos <- len' - used


  let[@inline] ensure e n = if e.pos < n then grow e n

  (** bytes written so far: positions survive a [grow], which moves the content *)
  let[@inline] written e = Bytes.length e.buf - e.pos

  let contents e = Bytes.To_string.sub e.buf ~pos:e.pos ~len:(Bytes.length e.buf - e.pos)

  let[@inline] byte e b =
    ensure e 1 ;
    e.pos <- e.pos - 1 ;
    Bytes.unsafe_set e.buf e.pos (Char.unsafe_of_int b)


  (** unsigned varint of a non-negative int *)
  let varint e n =
    if n >= 0 && n < 0x80 then byte e n
    else (
      ensure e 10 ;
      let rec size n acc = if n < 0x80 && n >= 0 then acc else size (n lsr 7) (acc + 1) in
      let sz = size n 1 in
      let p = e.pos - sz in
      e.pos <- p ;
      let rec go n i =
        if i = sz - 1 then Bytes.unsafe_set e.buf (p + i) (Char.unsafe_of_int (n land 0x7f))
        else (
          Bytes.unsafe_set e.buf (p + i) (Char.unsafe_of_int (n land 0x7f lor 0x80)) ;
          go (n lsr 7) (i + 1) )
      in
      go n 0 )


  (** unsigned varint of the 64 bits of an Int64 *)
  let varint64 e (n : Int64.t) =
    if Int64.(n >= 0L && n <= of_int Int.max_value) then varint e (Int64.to_int_exn n)
    else
      let tmp = Bytes.create 10 in
      let rec go n i =
        let low = Int64.to_int_trunc (Int64.bit_and n 0x7fL) in
        let rest = Int64.shift_right_logical n 7 in
        if Int64.equal rest 0L then (
          Bytes.set tmp i (Char.of_int_exn low) ;
          i + 1 )
        else (
          Bytes.set tmp i (Char.of_int_exn (low lor 0x80)) ;
          go rest (i + 1) )
      in
      let len = go n 0 in
      ensure e len ;
      e.pos <- e.pos - len ;
      Bytes.blit ~src:tmp ~src_pos:0 ~dst:e.buf ~dst_pos:e.pos ~len


  let[@inline] key e n wt = varint e ((n lsl 3) lor wt)

  let zigzag_limit = 1 lsl 61

  let sint e n =
    if n >= -zigzag_limit && n < zigzag_limit then varint e ((n lsl 1) lxor (n asr 62))
    else
      let x = Int64.of_int n in
      varint64 e Int64.(bit_xor (shift_left x 1) (shift_right x 63))


  let sint64 e x = varint64 e Int64.(bit_xor (shift_left x 1) (shift_right x 63))

  let fixed64 e (x : Int64.t) =
    for i = 7 downto 0 do
      byte e (Int64.to_int_trunc (Int64.bit_and (Int64.shift_right_logical x (8 * i)) 0xffL))
    done


  let raw_string e s =
    let n = String.length s in
    ensure e n ;
    e.pos <- e.pos - n ;
    Bytes.From_string.blit ~src:s ~src_pos:0 ~dst:e.buf ~dst_pos:e.pos ~len:n


  let string e s =
    raw_string e s ;
    varint e (String.length s)


  (** [with_scratch e f]: the bytes [f] writes into a fresh buffer of the same row, so that a nested
      intern entry is encoded while its parent message is half written *)
  let with_scratch e f =
    let c =
      match e.row.pool with
      | c :: rest ->
          e.row.pool <- rest ;
          reset c ;
          c
      | [] ->
          make_buf e.row
    in
    f c ;
    let s = contents c in
    e.row.pool <- c :: e.row.pool ;
    s


  (** FNV-1a over the entry bytes, 63-bit *)
  let[@inline] hash_bytes (s : string) =
    let h = ref 0x4bf29ce484222325 in
    for i = 0 to String.length s - 1 do
      h := !h lxor Char.to_int (String.unsafe_get s i) * 0x100000001b3
    done ;
    !h land Int.max_value


  let grow_tab tab gen =
    let cap = 2 * Array.length tab.keys in
    let keys = Array.create ~len:cap "" and vals = Array.create ~len:cap 0 in
    let kgen = Array.create ~len:cap (-1) in
    Array.iteri tab.keys ~f:(fun j k ->
        if tab.kgen.(j) = gen then (
          let h = ref (hash_bytes k land (cap - 1)) in
          while kgen.(!h) = gen do
            h := (!h + 1) land (cap - 1)
          done ;
          keys.(!h) <- k ;
          vals.(!h) <- tab.vals.(j) ;
          kgen.(!h) <- gen ) ) ;
    tab.keys <- keys ;
    tab.vals <- vals ;
    tab.kgen <- kgen


  (** the index of [bytes] in the row's table, appending it if new *)
  let index_of tab gen bytes =
    if 2 * (tab.count + 1) > Array.length tab.keys then grow_tab tab gen ;
    let mask = Array.length tab.keys - 1 in
    let rec probe j =
      if tab.kgen.(j) <> gen then (
        let i = tab.count in
        tab.keys.(j) <- bytes ;
        tab.vals.(j) <- i ;
        tab.kgen.(j) <- gen ;
        if i >= Array.length tab.entries then
          tab.entries <- Array.init (2 * i) ~f:(fun k -> if k < i then tab.entries.(k) else "") ;
        tab.entries.(i) <- bytes ;
        tab.count <- i + 1 ;
        i )
      else if String.equal tab.keys.(j) bytes then tab.vals.(j)
      else probe ((j + 1) land mask)
    in
    probe (hash_bytes bytes land mask)


  (** the memo slot of a value: from its address, a hint only. A hit is confirmed by [phys_equal]; a
      value moved by the GC just misses, and falls back to the exact entry bytes *)
  let[@inline] memo_slot (v : Obj.t) =
    let a : int = Obj.magic v in
    a lxor (a lsr 9) land (memo_size - 1)


  (** the 0-based index of [v] in the row's table, interning it (and the entries it reaches) on
      first occurrence *)
  let intern (type a) e (tbl : a Table0.t) (v : a) : int =
    let tab = e.row.tabs.(tbl.id) in
    let gen = e.row.gen in
    let slot = if !memo_enabled then memo_slot (Obj.repr v) else -1 in
    if slot >= 0 && tab.memo_gen.(slot) = gen && phys_equal tab.memo_v.(slot) (Obj.repr v) then
      tab.memo_i.(slot)
    else
      let (enc : t -> a -> unit) = Obj.obj tbl.enc in
      let bytes = with_scratch e (fun c -> enc c v) in
      let i = index_of tab gen bytes in
      if slot >= 0 then (
        tab.memo_gen.(slot) <- gen ;
        tab.memo_v.(slot) <- Obj.repr v ;
        tab.memo_i.(slot) <- i ) ;
      i


  (** write the table entries of the row as field [number] (one LEN record per entry), backwards *)
  let write_table_entries e ~id ~number =
    let tab = e.row.tabs.(id) in
    (* the last entry first, which comes out last *)
    for i = tab.count - 1 downto 0 do
      string e tab.entries.(i) ;
      key e number wt_len
    done
end

(** {1 Decoder: ordered, canonical only} *)

module Dec = struct
  type dtab =
    { mutable starts: int array
    ; mutable lens: int array
    ; mutable n: int
    ; mutable cache: Obj.t array
    ; mutable state: Bytes.t  (** 0 not decoded, 1 in progress, 2 decoded *) }

  type t =
    { mutable buf: string
    ; mutable pos: int
    ; mutable limit: int
    ; mutable key: int  (** the next key, already read; -1 at the end of the current message *)
    ; tabs: dtab array }

  let new_dtab () = {starts= [||]; lens= [||]; n= 0; cache= [||]; state= Bytes.create 0}

  let create () =
    {buf= ""; pos= 0; limit= 0; key= -1; tabs= Array.init max_tables ~f:(fun _ -> new_dtab ())}


  let[@inline never] fail d fmt =
    Printf.ksprintf (fun s -> raise (Malformed (Printf.sprintf "%s (at byte %d)" s d.pos))) fmt


  let varint_slow d =
    let rec go acc shift =
      if d.pos >= d.limit then fail d "truncated varint"
      else
        let b = Char.to_int (String.unsafe_get d.buf d.pos) in
        d.pos <- d.pos + 1 ;
        if shift = 63 && b > 0 then fail d "varint does not fit in 63 bits"
        else if shift > 63 then fail d "varint longer than 10 bytes"
        else
          let acc = acc lor ((b land 0x7f) lsl shift) in
          if b < 0x80 then (
            if b = 0 && shift > 0 then fail d "non-minimal varint" ;
            acc )
          else go acc (shift + 7)
    in
    go 0 0


  (** an unsigned varint that fits in 63 bits; non-minimal encodings are malformed *)
  let[@inline] varint d =
    if d.pos < d.limit then
      let b = Char.to_int (String.unsafe_get d.buf d.pos) in
      if b < 0x80 then (
        d.pos <- d.pos + 1 ;
        b )
      else varint_slow d
    else fail d "truncated varint"


  let varint64 d : Int64.t =
    let rec go acc shift =
      if d.pos >= d.limit then fail d "truncated varint"
      else
        let b = Char.to_int (String.unsafe_get d.buf d.pos) in
        d.pos <- d.pos + 1 ;
        if shift > 63 || (shift = 63 && b > 1) then fail d "varint longer than 64 bits"
        else
          let low = Int64.of_int (b land 0x7f) in
          let acc = Int64.bit_or acc (Int64.shift_left low shift) in
          if b < 0x80 then (
            if b = 0 && shift > 0 then fail d "non-minimal varint" ;
            acc )
          else go acc (shift + 7)
    in
    go 0L 0


  (** a LEN payload as a string *)
  let string d =
    let len = varint d in
    if len < 0 || d.pos + len > d.limit then fail d "length %d past the end" len ;
    let s = String.sub d.buf ~pos:d.pos ~len in
    d.pos <- d.pos + len ;
    s


  let[@inline] read_key d = if d.pos >= d.limit then d.key <- -1 else d.key <- varint d

  (** the number of the next key; a large number at the end of the message *)
  let[@inline] num d = d.key lsr 3

  let[@inline] wt d = d.key land 7

  let[@inline never] bad_wt d expected =
    fail d "field %d has wire type %d, expected %d" (num d) (wt d) expected


  let[@inline] check_wt d expected = if wt d <> expected then bad_wt d expected

  let missing d n = fail d "required field %d is missing" n

  (** skip every remaining field of the current message, unread: a partial read (an attributes-only
      read of a procedure row) *)
  let skip_rest d =
    while d.key <> -1 do
      ( match wt d with
      | 0 ->
          ignore (varint64 d)
      | 1 ->
          if d.pos + 8 > d.limit then fail d "truncated fixed64" ;
          d.pos <- d.pos + 8
      | 2 ->
          let len = varint d in
          if len < 0 || d.pos + len > d.limit then fail d "length %d past the end" len ;
          d.pos <- d.pos + len
      | w ->
          fail d "field %d: wire type %d" (num d) w ) ;
      read_key d
    done


  let finish d what =
    if d.key <> -1 then fail d "%s: field %d out of order, duplicated or unknown" what (num d)
    else if d.pos <> d.limit then fail d "%s: trailing bytes" what


  (** [sub d f]: the current key's LEN value, decoded by [f] as one message; then the next key *)
  let[@inline] sub d f =
    let len = varint d in
    let stop = d.pos + len in
    if len < 0 || stop > d.limit then fail d "length %d past the end" len ;
    let limit = d.limit in
    d.limit <- stop ;
    read_key d ;
    let v = f d in
    if d.key <> -1 then fail d "field %d out of order, duplicated or unknown" (num d) ;
    d.limit <- limit ;
    read_key d ;
    v


  (** the case number of a oneof body; malformed when the body is empty *)
  let[@inline never] no_oneof_case d what = fail d "%s: no oneof case" what

  let[@inline] case_number d what = if d.key = -1 then no_oneof_case d what else num d

  let no_case d what n = fail d "%s: no case %d" what n

  let bad_enum d what n = fail d "%s: no enum value %d" what n

  let noncanonical d n what = fail d "field %d: %s (not canonical)" n what

  (** decode [f] over [buf\[start, start+len)], keeping the current cursor *)
  let at d buf start len f =
    let buf0 = d.buf and pos0 = d.pos and limit0 = d.limit and key0 = d.key in
    d.buf <- buf ;
    d.pos <- start ;
    d.limit <- start + len ;
    read_key d ;
    let v =
      try f d
      with e ->
        d.buf <- buf0 ;
        d.pos <- pos0 ;
        d.limit <- limit0 ;
        d.key <- key0 ;
        raise e
    in
    finish d "entry" ;
    d.buf <- buf0 ;
    d.pos <- pos0 ;
    d.limit <- limit0 ;
    d.key <- key0 ;
    v
end

(** {1 Intern tables} *)

(** {1 Rows: [Tables tables = 1; payload = 2]} *)
module Table = struct
  type 'a t = 'a Table0.t

  type packed = Packed : 'a t -> packed

  let registry : (string, packed) Hashtbl.t = Hashtbl.create (module String)

  let create (type a) name : a t =
    if Hashtbl.mem registry name then
      raise (Invalid_argument (Printf.sprintf "two interned types claim table %s" name)) ;
    let id = !Table0.count in
    if id >= max_tables then raise (Invalid_argument "too many intern tables") ;
    incr Table0.count ;
    let t : a t = {id; name; enc= Obj.repr 0; dec= Obj.repr 0} in
    Hashtbl.set registry ~key:name ~data:(Packed t) ;
    t


  let init (type a) (t : a t) ~(encode : Enc.t -> a -> unit) ~(decode : Dec.t -> a) =
    t.enc <- Obj.repr encode ;
    t.dec <- Obj.repr decode


  let find name = Hashtbl.find registry name

  let id_of_packed (Packed t) = t.id

  (** start decoding a row: forget the previous row's entries *)
  let[@inline] reset_row (d : Dec.t) = Array.iter d.Dec.tabs ~f:(fun (dt : Dec.dtab) -> dt.n <- 0)

  (** append the entry [buf\[start, start+len)] to table [id] of the row *)
  let push_entry (d : Dec.t) id start len =
    let dt = d.Dec.tabs.(id) in
    let n = dt.n in
    if n >= Array.length dt.starts then (
      let cap = max 16 (2 * n) in
      let grow a z = Array.init cap ~f:(fun i -> if i < n then a.(i) else z) in
      dt.starts <- grow dt.starts 0 ;
      dt.lens <- grow dt.lens 0 ;
      dt.cache <- grow dt.cache (Obj.repr 0) ;
      dt.state <- Bytes.init cap ~f:(fun i -> if i < n then Bytes.get dt.state i else '\000') ) ;
    dt.starts.(n) <- start ;
    dt.lens.(n) <- len ;
    Bytes.unsafe_set dt.state n '\000' ;
    dt.n <- n + 1


  let[@inline never] get_slow (type a) (d : Dec.t) (t : a t) (i : int) : a =
    let dt = d.Dec.tabs.(t.id) in
    if i < 0 || i >= dt.n then Dec.fail d "index %d out of table %s (%d entries)" i t.name dt.n
    else if Char.equal (Bytes.unsafe_get dt.state i) '\001' then
      Dec.fail d "cycle through entry %d of table %s" i t.name
    else (
      Bytes.unsafe_set dt.state i '\001' ;
      let (dec : Dec.t -> a) = Obj.obj t.dec in
      let v = Dec.at d d.Dec.buf dt.starts.(i) dt.lens.(i) dec in
      dt.cache.(i) <- Obj.repr v ;
      Bytes.unsafe_set dt.state i '\002' ;
      v )


  (** entry [i] of the row's table: decoded on first use, then cached *)
  let[@inline] get (type a) (d : Dec.t) (t : a t) (i : int) : a =
    let dt = d.Dec.tabs.(t.id) in
    if i >= 0 && i < dt.n && Char.equal (Bytes.unsafe_get dt.state i) '\002' then
      Obj.obj dt.cache.(i)
    else get_slow d t i
end

module Row = struct
  (** the intern tables of a row, by field number of [Tables] (1-based) *)
  let tables = [|"types"; "names"; "procnames"; "files"|]

  let enc_key = Stdlib.Domain.DLS.new_key Enc.create

  let dec_key = Stdlib.Domain.DLS.new_key Dec.create

  let encode (body : Enc.t -> int -> 'a -> unit) (v : 'a) : string =
    let e = Stdlib.Domain.DLS.get enc_key in
    Enc.start_row e ;
    body e 2 v ;
    let m = Enc.written e in
    for number = Array.length tables downto 1 do
      match Table.find tables.(number - 1) with
      | Some p ->
          Enc.write_table_entries e ~id:(Table.id_of_packed p) ~number
      | None ->
          ()
    done ;
    if Enc.written e <> m then (
      Enc.varint e (Enc.written e - m) ;
      Enc.key e 1 wt_len ) ;
    Enc.contents e


  (** the table id of each [Tables] field number, resolved once *)
  let table_ids =
    lazy
      (Array.map tables ~f:(fun n ->
           match Table.find n with Some p -> Table.id_of_packed p | None -> -1 ) )


  let decode (body : Dec.t -> int -> 'a) (s : string) : 'a =
    let d = Stdlib.Domain.DLS.get dec_key in
    d.Dec.buf <- s ;
    d.Dec.pos <- 0 ;
    d.Dec.limit <- String.length s ;
    Dec.read_key d ;
    Table.reset_row d ;
    if Dec.num d = 1 then (
      let ids = Lazy.force table_ids in
      Dec.check_wt d wt_len ;
      let len = Dec.varint d in
      let stop = d.Dec.pos + len in
      if len = 0 then Dec.noncanonical d 1 "empty tables" ;
      if stop > d.Dec.limit then Dec.fail d "length %d past the end" len ;
      let last = ref 0 in
      while d.Dec.pos < stop do
        let k = Dec.varint d in
        let number = k lsr 3 in
        if k land 7 <> wt_len then Dec.fail d "table %d: wire type %d" number (k land 7) ;
        if number < !last then Dec.noncanonical d number "tables out of order" ;
        last := number ;
        if number < 1 || number > Array.length tables then Dec.fail d "unknown table %d" number ;
        let id = ids.(number - 1) in
        if id < 0 then Dec.fail d "table %s is not linked" tables.(number - 1) ;
        let l = Dec.varint d in
        if l < 0 || d.Dec.pos + l > stop then Dec.fail d "entry length %d past the end" l ;
        Table.push_entry d id d.Dec.pos l ;
        d.Dec.pos <- d.Dec.pos + l
      done ;
      Dec.read_key d ) ;
    let v = body d 2 in
    Dec.finish d "row" ;
    v
end

(** {1 Combinators of the field contract, by kind}

    For a type [t], [enc_field e n v] writes field [n] (omitting an implicit default), [enc_opt]
    keeps presence, [enc_list] is repeated (packed when scalar), [enc_opt_list] is a list of
    options, [enc_case] writes a oneof member (defaults included). [dec_req d n] decodes field [n]
    if it is the next key (else the default, or malformed when required), [dec_opt]/[dec_list]/
    [dec_opt_list] likewise; [dec_case d] decodes the oneof member whose key is current. *)

let rec_list_rev f l =
  let rec go = function
    | [] ->
        ()
    | x :: tl ->
        go tl ;
        f x
  in
  go l


module Msg = struct
  let[@inline] enc_field body e n v =
    let m = Enc.written e in
    body e v ;
    Enc.varint e (Enc.written e - m) ;
    Enc.key e n wt_len


  let[@inline] enc_opt body e n = function None -> () | Some v -> enc_field body e n v

  let enc_list body e n l = rec_list_rev (fun v -> enc_field body e n v) l

  let[@inline] dec_case body d =
    Dec.check_wt d wt_len ;
    Dec.sub d body


  let[@inline] dec_req body d n = if Dec.num d = n then dec_case body d else Dec.missing d n

  let[@inline] dec_opt body d n = if Dec.num d = n then Some (dec_case body d) else None

  let dec_list body d n =
    let rec go () =
      if Dec.num d = n then
        let v = dec_case body d in
        v :: go ()
      else []
    in
    go ()
end

(** packed runs of varints *)
module Packed = struct
  let enc to_int e n l =
    if not (List.is_empty l) then (
      let m = Enc.written e in
      rec_list_rev (fun v -> Enc.varint e (to_int v)) l ;
      Enc.varint e (Enc.written e - m) ;
      Enc.key e n wt_len )


  let dec of_int d n =
    if Dec.num d = n then (
      Dec.check_wt d wt_len ;
      let len = Dec.varint d in
      let stop = d.Dec.pos + len in
      if len = 0 then Dec.noncanonical d n "empty packed run" ;
      if stop > d.Dec.limit then Dec.fail d "length %d past the end" len ;
      let limit = d.Dec.limit in
      d.Dec.limit <- stop ;
      let rec go () =
        if d.Dec.pos < stop then
          let v = of_int (Dec.varint d) in
          v :: go ()
        else []
      in
      let l = go () in
      d.Dec.limit <- limit ;
      Dec.read_key d ;
      if Dec.num d = n then Dec.noncanonical d n "two packed runs" ;
      l )
    else []
end

module Enum = struct
  let[@inline] enc_field code e n v =
    let c = code v in
    if c <> 0 then (
      Enc.varint e c ;
      Enc.key e n wt_varint )


  let[@inline] enc_case code e n v =
    Enc.varint e (code v) ;
    Enc.key e n wt_varint


  let[@inline] enc_opt code e n = function None -> () | Some v -> enc_case code e n v

  let enc_list code e n l = Packed.enc code e n l

  let[@inline] dec_case of_code d =
    Dec.check_wt d wt_varint ;
    let c = Dec.varint d in
    let v = of_code d c in
    Dec.read_key d ;
    v


  let[@inline] dec_req of_code default d n =
    if Dec.num d = n then (
      Dec.check_wt d wt_varint ;
      let c = Dec.varint d in
      if c = 0 then Dec.noncanonical d n "default written" ;
      let v = of_code d c in
      Dec.read_key d ;
      v )
    else default


  let[@inline] dec_opt of_code d n = if Dec.num d = n then Some (dec_case of_code d) else None

  let dec_list of_code d n = Packed.dec (fun c -> of_code d c) d n
end

module Interned = struct
  let[@inline] enc_case tbl e n v =
    Enc.varint e (Enc.intern e tbl v + 1) ;
    Enc.key e n wt_varint


  let enc_field = enc_case

  let[@inline] enc_opt tbl e n = function None -> () | Some v -> enc_case tbl e n v

  let enc_list tbl e n l = Packed.enc (fun v -> Enc.intern e tbl v + 1) e n l

  let enc_opt_list tbl e n l =
    Packed.enc (function None -> 0 | Some v -> Enc.intern e tbl v + 1) e n l


  let[@inline] dec_case tbl d =
    Dec.check_wt d wt_varint ;
    let i = Dec.varint d in
    if i = 0 then Dec.fail d "interned reference 0 where a value is required" ;
    Dec.read_key d ;
    Table.get d tbl (i - 1)


  let[@inline] dec_req tbl d n = if Dec.num d = n then dec_case tbl d else Dec.missing d n

  let[@inline] dec_opt tbl d n = if Dec.num d = n then Some (dec_case tbl d) else None

  let dec_list tbl d n =
    let idx = Packed.dec (fun i -> i) d n in
    List.map idx ~f:(fun i ->
        if i = 0 then Dec.fail d "interned reference 0 in a list" else Table.get d tbl (i - 1) )


  let dec_opt_list tbl d n =
    let idx = Packed.dec (fun i -> i) d n in
    List.map idx ~f:(fun i -> if i = 0 then None else Some (Table.get d tbl (i - 1)))
end

(** wrapper messages: an option or a list where proto3 cannot put one (a oneof member, a list
    element) *)
module Wrap = struct
  let enc_case_opt enc_opt e n v = Msg.enc_field (fun e v -> enc_opt e 1 v) e n v

  let enc_case_list enc_list e n v = Msg.enc_field (fun e v -> enc_list e 1 v) e n v

  let dec_case_opt dec_opt d = Msg.dec_case (fun d -> dec_opt d 1) d

  let dec_case_list dec_list d = Msg.dec_case (fun d -> dec_list d 1) d

  (** a list of options of a non-interned type: repeated wrapper messages *)
  let enc_opt_list enc_opt e n l = Msg.enc_list (fun e v -> enc_opt e 1 v) e n l

  let dec_opt_list dec_opt d n = Msg.dec_list (fun d -> dec_opt d 1) d n

  let invalid what =
    raise (Invalid_argument (Printf.sprintf "capture: %s is not a valid field type" what))
end

(** {1 Builtin types, with the same contract as a derived type} *)

module type SCALAR = sig
  type t

  val name : string

  val proto : string

  val wt : int

  val default : t

  val is_default : t -> bool

  val write : Enc.t -> t -> unit

  val read : Dec.t -> t
end

module MakeScalar (S : SCALAR) = struct
  let[@inline] capture_encode_case e n v =
    S.write e v ;
    Enc.key e n S.wt


  let[@inline] capture_encode_field e n v = if not (S.is_default v) then capture_encode_case e n v

  let[@inline] capture_encode_opt e n = function None -> () | Some v -> capture_encode_case e n v

  let capture_encode_list e n l =
    if S.wt = wt_len then rec_list_rev (fun v -> capture_encode_case e n v) l
    else if not (List.is_empty l) then (
      let m = Enc.written e in
      rec_list_rev (fun v -> S.write e v) l ;
      Enc.varint e (Enc.written e - m) ;
      Enc.key e n wt_len )


  let capture_encode_opt_list e n l = Wrap.enc_opt_list capture_encode_opt e n l

  let[@inline] capture_decode_case d =
    Dec.check_wt d S.wt ;
    let v = S.read d in
    Dec.read_key d ;
    v


  let[@inline] capture_decode_req d n =
    if Dec.num d = n then (
      let v = capture_decode_case d in
      if S.is_default v then Dec.noncanonical d n "default written" ;
      v )
    else S.default


  let[@inline] capture_decode_opt d n = if Dec.num d = n then Some (capture_decode_case d) else None

  let capture_decode_list d n =
    if S.wt = wt_len then
      let rec go () =
        if Dec.num d = n then
          let v = capture_decode_case d in
          v :: go ()
        else []
      in
      go ()
    else if Dec.num d = n then (
      Dec.check_wt d wt_len ;
      let len = Dec.varint d in
      if len = 0 then Dec.noncanonical d n "empty packed run" ;
      let stop = d.Dec.pos + len in
      if stop > d.Dec.limit then Dec.fail d "length %d past the end" len ;
      let limit = d.Dec.limit in
      d.Dec.limit <- stop ;
      let rec go () =
        if d.Dec.pos < stop then
          let v = S.read d in
          v :: go ()
        else []
      in
      let l = go () in
      d.Dec.limit <- limit ;
      Dec.read_key d ;
      if Dec.num d = n then Dec.noncanonical d n "two packed runs" ;
      l )
    else []


  let capture_decode_opt_list d n = Wrap.dec_opt_list capture_decode_opt d n

  let capture_descriptor = lazy (Desc.scalar S.name S.proto)
end
[@@inline]

module CBool = MakeScalar (struct
  type t = bool

  let name = "bool"

  let proto = "bool"

  let wt = wt_varint

  let default = false

  let is_default v = not v

  let write e v = Enc.byte e (if v then 1 else 0)

  let[@inline] read d =
    match Dec.varint d with 0 -> false | 1 -> true | n -> Dec.fail d "bool %d" n
end)

module CInt = MakeScalar (struct
  type t = int

  let name = "int"

  let proto = "sint64"

  let wt = wt_varint

  let default = 0

  let is_default v = v = 0

  let write = Enc.sint

  (* the zigzag value of an int fits in 63 bits: [Dec.varint] (one-byte fast path) reads it, and
     refuses a tenth byte, i.e. a value outside the range of [int] *)
  let[@inline] read d =
    let u = Dec.varint d in
    (u lsr 1) lxor -(u land 1)
end)

module CInt64 = MakeScalar (struct
  type t = Int64.t

  let name = "int64"

  let proto = "sint64"

  let wt = wt_varint

  let default = 0L

  let is_default v = Int64.equal v 0L

  let write = Enc.sint64

  let read d =
    let z = Dec.varint64 d in
    Int64.(bit_xor (shift_right_logical z 1) (neg (bit_and z 1L)))
end)

module CString = MakeScalar (struct
  type t = string

  let name = "string"

  let proto = "bytes"

  let wt = wt_len

  let default = ""

  let is_default v = String.is_empty v

  let write = Enc.string

  let read = Dec.string
end)

module CFloat = MakeScalar (struct
  type t = float

  let name = "float"

  let proto = "double"

  let wt = wt_fixed64

  let default = 0.

  let is_default v = Int64.equal (Int64.bits_of_float v) 0L

  let write e v = Enc.fixed64 e (Int64.bits_of_float v)

  let read d =
    if d.Dec.pos + 8 > d.Dec.limit then Dec.fail d "truncated fixed64" ;
    let x = ref 0L in
    for i = 7 downto 0 do
      let byte = Int64.of_int (Char.to_int d.Dec.buf.[d.Dec.pos + i]) in
      x := Int64.bit_or (Int64.shift_left !x 8) byte
    done ;
    d.Dec.pos <- d.Dec.pos + 8 ;
    Int64.float_of_bits !x
end)
