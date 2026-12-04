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
    | Message of {fields: field list; oneof: bool}
    | Interned of {table: string; entry: t Lazy.t}
    | Alias of t Lazy.t
    | OptAlias of t Lazy.t
    | ListAlias of t Lazy.t

  (** [name] of a scalar is its codec identity ([int], [int64], [IntLit.Z], ...) *)
  and t =
    { name: string  (** the proto name *)
    ; kind: kind
    ; pos: string  (** where it is declared, for diagnostics *)
    ; id: string
          (** the declaration's identity: its kind, module path and type name (a case's payload adds
              the case; a synthetic wrapper is its parent's identity and field number) *)
    ; renamed: (string * string) list
          (** the members renamed within the major, [(name, old name)], from [[@pb.was "old"]] *) }

  let scalar name proto =
    {name; kind= Scalar proto; pos= "CaptureWire"; id= "scalar " ^ name; renamed= []}
end

(** {1 Rows and their intern tables}

    The intern tables a row may carry, by field number of [Tables] (1-based); a table's id is its
    position. An interned type naming another table is refused when it is created. *)
let row_tables = [|"types"; "names"; "procnames"; "files"|]

let n_tables = Array.length row_tables

(* the ints that are field numbers: 1 .. 2^29 - 1, without protobuf's reserved 19000 .. 19999 *)
let max_field = (1 lsl 29) - 1

let valid_field_number n = n >= 1 && n <= max_field && not (n >= 19000 && n <= 19999)

external address_hash : Obj.t -> int = "capture_address_hash"
[@@noalloc]
(** a hash of a value's address, as a hint for the intern memo only: the GC may move the value, so a
    hit is always confirmed with [phys_equal] *)

(** {1 Encoder: written backwards, so a nested length is known when its key is written} *)

module Enc = struct
  (** a row's intern table: entry bytes to index, open addressing; a slot is live only if its
      generation is the row's, so starting a row is O(1) *)
  type tab =
    { mutable keys: string array
    ; mutable vals: int array
    ; mutable kgen: int array
    ; mutable slots: int array  (** [slots.(i)]: the key slot of entry [i], to clear it *)
    ; mutable entries: string array  (** by index *)
    ; mutable count: int
    ; memo_v: Obj.t array
    ; memo_i: int array
    ; memo_gen: int array
    ; mutable memo_used: int array  (** the memo slots written in this row, to clear them *)
    ; mutable memo_n: int }

  type row = {tabs: tab array; mutable pool: t list; mutable gen: int; mutable busy: bool}

  and t = {mutable buf: Bytes.t; mutable pos: int; row: row}

  let memo_size = 1024

  let initial_buffer = 4096

  let max_kept_buffer = 1 lsl 20

  (** the scratch buffers kept between rows *)
  let max_pool = 8

  let small_tab = 256

  let new_tab () =
    { keys= Array.create ~len:small_tab ""
    ; vals= Array.create ~len:small_tab 0
    ; kgen= Array.create ~len:small_tab (-1)
    ; slots= Array.create ~len:64 0
    ; entries= Array.create ~len:64 ""
    ; count= 0
    ; memo_v= Array.create ~len:memo_size (Obj.repr 0)
    ; memo_i= Array.create ~len:memo_size 0
    ; memo_gen= Array.create ~len:memo_size (-1)
    ; memo_used= Array.create ~len:64 0
    ; memo_n= 0 }


  let make_buf row = {buf= Bytes.create initial_buffer; pos= initial_buffer; row}

  let create () =
    let row = {tabs= Array.init n_tables ~f:(fun _ -> new_tab ()); pool= []; gen= 0; busy= false} in
    make_buf row


  let reset e = e.pos <- Bytes.length e.buf

  let start_row e =
    reset e ;
    e.row.gen <- e.row.gen + 1


  (** forget the row: drop the references it holds (entries, keys, memo), buffers above 1 MB and
      scratch buffers beyond {!max_pool} *)
  let end_row e =
    Array.iteri e.row.tabs ~f:(fun id tab ->
        for i = 0 to tab.count - 1 do
          tab.keys.(tab.slots.(i)) <- "" ;
          tab.entries.(i) <- ""
        done ;
        for j = 0 to tab.memo_n - 1 do
          tab.memo_v.(tab.memo_used.(j)) <- Obj.repr 0
        done ;
        tab.count <- 0 ;
        tab.memo_n <- 0 ;
        if Array.length tab.keys > 64 * small_tab then e.row.tabs.(id) <- new_tab () ) ;
    if Bytes.length e.buf > max_kept_buffer then (
      e.buf <- Bytes.create initial_buffer ;
      e.pos <- initial_buffer ) ;
    e.row.pool <-
      List.take
        (List.filter e.row.pool ~f:(fun c -> Bytes.length c.buf <= max_kept_buffer))
        max_pool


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
    for i = 0 to tab.count - 1 do
      let k = tab.entries.(i) in
      let h = ref (hash_bytes k land (cap - 1)) in
      while kgen.(!h) = gen do
        h := (!h + 1) land (cap - 1)
      done ;
      keys.(!h) <- k ;
      vals.(!h) <- i ;
      kgen.(!h) <- gen ;
      tab.slots.(i) <- !h
    done ;
    tab.keys <- keys ;
    tab.vals <- vals ;
    tab.kgen <- kgen


  let grown a n z = Array.init (2 * n) ~f:(fun k -> if k < n then a.(k) else z)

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
        if i >= Array.length tab.entries then (
          tab.entries <- grown tab.entries i "" ;
          tab.slots <- grown tab.slots i 0 ) ;
        tab.entries.(i) <- bytes ;
        tab.slots.(i) <- j ;
        tab.count <- i + 1 ;
        i )
      else if String.equal tab.keys.(j) bytes then tab.vals.(j)
      else probe ((j + 1) land mask)
    in
    probe (hash_bytes bytes land mask)


  (** the 0-based index of [v] in table [id] of the row, interning it (and the entries it reaches)
      on first occurrence. [enc] writes the entry's body. *)
  let intern (type a) e ~id ~(enc : t -> a -> unit) (v : a) : int =
    let tab = e.row.tabs.(id) in
    let gen = e.row.gen in
    let slot = address_hash (Obj.repr v) land (memo_size - 1) in
    if tab.memo_gen.(slot) = gen && phys_equal tab.memo_v.(slot) (Obj.repr v) then tab.memo_i.(slot)
    else
      let bytes = with_scratch e (fun c -> enc c v) in
      let i = index_of tab gen bytes in
      if tab.memo_gen.(slot) <> gen then (
        if tab.memo_n >= Array.length tab.memo_used then
          tab.memo_used <- grown tab.memo_used tab.memo_n 0 ;
        tab.memo_used.(tab.memo_n) <- slot ;
        tab.memo_n <- tab.memo_n + 1 ) ;
      tab.memo_gen.(slot) <- gen ;
      tab.memo_v.(slot) <- Obj.repr v ;
      tab.memo_i.(slot) <- i ;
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
    ; mutable ref_start: int array
    ; mutable ref_len: int array
          (** the references entry [i] makes, for the canonical-order check: [ref_len.(i)]
              references from [ref_start.(i)] in the decoder's [store], in decoding order *)
    ; mutable height: int array
          (** the nesting of entry [i]'s value below the reference to it, through the entries it
              references *)
    ; mutable state: Bytes.t  (** 0 not decoded, 1 in progress, 2 decoded, 3 visited by the check *)
    }

  type t =
    { mutable buf: string
    ; mutable pos: int
    ; mutable limit: int
    ; mutable key: int  (** the next key, already read; -1 at the end of the current message *)
    ; mutable depth: int
    ; mutable reach: int
          (** the deepest nesting of the value decoded so far in this row (or in the entry being
              decoded), counting the values of cached entries at the depth they are referenced *)
    ; mutable deepest: int  (** the deepest nesting met by this decoder, a statistic *)
    ; mutable log: int array
          (** a stack of references, in decoding order: the payload's, then above [base] those of
              the entry being decoded *)
    ; mutable top: int
    ; mutable base: int
    ; mutable store: int array  (** the references of the decoded entries *)
    ; mutable stored: int
    ; mutable slots: int array  (** scratch for the distinct-entries check *)
    ; mutable stack: int array  (** scratch for the canonical-order check *)
    ; mutable busy: bool
    ; tabs: dtab array }

  let max_depth = 256

  let new_dtab () =
    { starts= [||]
    ; lens= [||]
    ; n= 0
    ; cache= [||]
    ; ref_start= [||]
    ; ref_len= [||]
    ; height= [||]
    ; state= Bytes.create 0 }


  let create () =
    { buf= ""
    ; pos= 0
    ; limit= 0
    ; key= -1
    ; depth= 0
    ; reach= 0
    ; deepest= 0
    ; log= [||]
    ; top= 0
    ; base= 0
    ; store= [||]
    ; stored= 0
    ; slots= [||]
    ; stack= [||]
    ; busy= false
    ; tabs= Array.init n_tables ~f:(fun _ -> new_dtab ()) }


  let grow_ints a used need =
    let a' = Array.create ~len:(max 256 (max (2 * Array.length a) (used + need))) 0 in
    Array.blit ~src:a ~src_pos:0 ~dst:a' ~dst_pos:0 ~len:used ;
    a'


  (** log a reference. A repeat of the reference just logged by the same message is dropped: the
      check visits the latest first, so the repeat would find the entry visited *)
  let[@inline] log_ref d code =
    let top = d.top in
    if top = d.base || Array.unsafe_get d.log (top - 1) <> code then (
      if top >= Array.length d.log then d.log <- grow_ints d.log top 1 ;
      Array.unsafe_set d.log top code ;
      d.top <- top + 1 )


  let[@inline never] fail d fmt =
    Printf.ksprintf (fun s -> raise (Malformed (Printf.sprintf "%s (at byte %d)" s d.pos))) fmt


  (* [max_bits] = 62: the value is a non-negative int; 63: the 63 bits of an int's zigzag *)
  let varint_slow d ~max_bits =
    let rec go acc shift =
      if d.pos >= d.limit then fail d "truncated varint"
      else
        let b = Char.to_int (String.unsafe_get d.buf d.pos) in
        d.pos <- d.pos + 1 ;
        if shift >= 63 || (shift = 56 && b lsr (max_bits - 56) > 0) then
          fail d "varint does not fit in %d bits" max_bits
        else
          let acc = acc lor ((b land 0x7f) lsl shift) in
          if b < 0x80 then (
            if b = 0 && shift > 0 then fail d "non-minimal varint" ;
            acc )
          else go acc (shift + 7)
    in
    go 0 0


  (** an unsigned varint below 2^62, so never negative; non-minimal encodings are malformed *)
  let[@inline] varint d =
    if d.pos < d.limit then
      let b = Char.to_int (String.unsafe_get d.buf d.pos) in
      if b < 0x80 then (
        d.pos <- d.pos + 1 ;
        b )
      else varint_slow d ~max_bits:62
    else fail d "truncated varint"


  (** the 63 bits of an unsigned varint, as the [CInt] reader needs them (the result may be
      negative) *)
  let[@inline] varint_u63 d =
    if d.pos < d.limit then
      let b = Char.to_int (String.unsafe_get d.buf d.pos) in
      if b < 0x80 then (
        d.pos <- d.pos + 1 ;
        b )
      else varint_slow d ~max_bits:63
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


  (** a length prefix: [0 <= len <= limit - pos] *)
  let[@inline] len d =
    let n = varint d in
    if n > d.limit - d.pos then fail d "length %d past the end" n ;
    n


  (** a LEN payload as a string *)
  let string d =
    let n = len d in
    let s = String.sub d.buf ~pos:d.pos ~len:n in
    d.pos <- d.pos + n ;
    s


  let[@inline never] bad_key d k =
    fail d "invalid key %d (field %d, wire type %d)" k (k lsr 3) (k land 7)


  (** keys: wire types 0, 1 and 2 only; field numbers 1 .. 2^29-1 without 19000 .. 19999 *)
  let[@inline] read_key d =
    if d.pos >= d.limit then d.key <- -1
    else
      let k = varint d in
      if k land 7 > 2 || not (valid_field_number (k lsr 3)) then bad_key d k ;
      d.key <- k


  (** the number of the next key; a large number at the end of the message *)
  let[@inline] num d = d.key lsr 3

  let[@inline] wt d = d.key land 7

  let[@inline never] bad_wt d expected =
    fail d "field %d has wire type %d, expected %d" (num d) (wt d) expected


  let[@inline] check_wt d expected = if wt d <> expected then bad_wt d expected

  let missing d n = fail d "required field %d is missing" n

  let finish d what =
    if d.key <> -1 then fail d "%s: field %d out of order, duplicated or unknown" what (num d)
    else if d.pos <> d.limit then fail d "%s: trailing bytes" what


  (** the value now reaches nesting [r], deeper than [d.reach]: refused above [max_depth] *)
  let[@inline never] deeper d r =
    if r > max_depth then fail d "nesting deeper than %d" max_depth ;
    d.reach <- r ;
    if r > d.deepest then d.deepest <- r


  (** [sub d f]: the current key's LEN value, decoded by [f] as one message, consumed exactly; then
      the next key *)
  let[@inline] sub d f =
    let n = len d in
    let stop = d.pos + n in
    let limit = d.limit in
    d.limit <- stop ;
    d.depth <- d.depth + 1 ;
    if d.depth > d.reach then deeper d d.depth ;
    read_key d ;
    let v = f d in
    if d.key <> -1 then fail d "field %d out of order, duplicated or unknown" (num d) ;
    if d.pos <> stop then fail d "message not consumed exactly" ;
    d.depth <- d.depth - 1 ;
    d.limit <- limit ;
    read_key d ;
    v


  (** the case number of a oneof body; malformed when the body is empty *)
  let[@inline never] no_oneof_case d what = fail d "%s: no oneof case" what

  let[@inline] case_number d what = if d.key = -1 then no_oneof_case d what else num d

  let no_case d what n = fail d "%s: no case %d" what n

  let bad_enum d what n = fail d "%s: no enum value %d" what n

  let noncanonical d n what = fail d "field %d: %s (not canonical)" n what

  (** decode [f] over [buf\[start, start+len)], keeping the current cursor. Not restored when [f]
      raises: an exception abandons the row, and the next row starts from a fresh cursor. *)
  let at d start n f =
    let pos0 = d.pos and limit0 = d.limit and key0 = d.key in
    d.pos <- start ;
    d.limit <- start + n ;
    d.depth <- d.depth + 1 ;
    if d.depth > d.reach then deeper d d.depth ;
    read_key d ;
    let v = f d in
    finish d "entry" ;
    d.pos <- pos0 ;
    d.limit <- limit0 ;
    d.key <- key0 ;
    d.depth <- d.depth - 1 ;
    v


  (** skip every remaining field of the current message, unread *)
  let skip_rest d =
    while d.key <> -1 do
      ( match wt d with
      | 0 ->
          ignore (varint64 d)
      | 1 ->
          if 8 > d.limit - d.pos then fail d "truncated fixed64" ;
          d.pos <- d.pos + 8
      | _ ->
          let n = len d in
          d.pos <- d.pos + n ) ;
      read_key d
    done


  (** decode lists without growing the stack: the elements in order *)
  let rec rev_append_list acc = function [] -> acc | x :: tl -> rev_append_list (x :: acc) tl

  let list_of_rev l = rev_append_list [] l
end

(** {1 Intern tables} *)

module Table = struct
  type 'a t = {id: int; name: string; mutable enc: Enc.t -> 'a -> unit; mutable dec: Dec.t -> 'a}

  let claimed = Array.create ~len:n_tables false

  let unset _ = raise (Invalid_argument "capture: intern table used before its codec is set")

  (** the table of an interned type: [name] must be one of {!row_tables}, claimed once *)
  let create (type a) name : a t =
    match Array.findi row_tables ~f:(fun _ n -> String.equal n name) with
    | None ->
        raise (Invalid_argument (Printf.sprintf "capture: unknown intern table %s" name))
    | Some (id, _) ->
        if claimed.(id) then
          raise (Invalid_argument (Printf.sprintf "capture: two interned types claim table %s" name)) ;
        claimed.(id) <- true ;
        {id; name; enc= (fun _ _ -> unset ()); dec= unset}


  let init (type a) (t : a t) ~(encode : Enc.t -> a -> unit) ~(decode : Dec.t -> a) =
    t.enc <- encode ;
    t.dec <- decode


  (** start decoding a row: forget the previous row's entries *)
  let[@inline] reset_row (d : Dec.t) = Array.iter d.Dec.tabs ~f:(fun (dt : Dec.dtab) -> dt.n <- 0)

  (** release what the row's decoding holds: the decoded entries, tables above 2^14 entries and
      scratch arrays above 2^16 *)
  let end_row (d : Dec.t) =
    Array.iteri d.Dec.tabs ~f:(fun id (dt : Dec.dtab) ->
        if Array.length dt.starts > 1 lsl 14 then d.Dec.tabs.(id) <- Dec.new_dtab ()
        else (
          for i = 0 to dt.n - 1 do
            dt.cache.(i) <- Obj.repr 0
          done ;
          dt.n <- 0 ) ) ;
    let big a = Array.length a > 1 lsl 16 in
    if big d.Dec.log then d.Dec.log <- [||] ;
    if big d.Dec.store then d.Dec.store <- [||] ;
    if big d.Dec.slots then d.Dec.slots <- [||] ;
    if big d.Dec.stack then d.Dec.stack <- [||]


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
      dt.ref_start <- grow dt.ref_start 0 ;
      dt.ref_len <- grow dt.ref_len 0 ;
      dt.height <- grow dt.height 0 ;
      dt.state <- Bytes.init cap ~f:(fun i -> if i < n then Bytes.get dt.state i else '\000') ) ;
    dt.starts.(n) <- start ;
    dt.lens.(n) <- len ;
    Bytes.unsafe_set dt.state n '\000' ;
    dt.n <- n + 1


  let index_bits = 40

  let[@inline never] get_slow (type a) (d : Dec.t) (t : a t) (i : int) : a =
    let dt = d.Dec.tabs.(t.id) in
    if i < 0 || i >= dt.n then Dec.fail d "index %d out of table %s (%d entries)" i t.name dt.n
    else if Char.equal (Bytes.unsafe_get dt.state i) '\001' then
      Dec.fail d "cycle through entry %d of table %s" i t.name
    else (
      Bytes.unsafe_set dt.state i '\001' ;
      let base = d.Dec.base and mark = d.Dec.top in
      let depth = d.Dec.depth and reach = d.Dec.reach in
      d.Dec.base <- mark ;
      (* the entry's height is measured from the reference to it *)
      d.Dec.reach <- depth ;
      let v = Dec.at d dt.starts.(i) dt.lens.(i) t.dec in
      dt.height.(i) <- d.Dec.reach - depth ;
      if reach > d.Dec.reach then d.Dec.reach <- reach ;
      (* move the entry's references from the log to the store *)
      let n = d.Dec.top - mark and stored = d.Dec.stored in
      if stored + n > Array.length d.Dec.store then
        d.Dec.store <- Dec.grow_ints d.Dec.store stored n ;
      Array.blit ~src:d.Dec.log ~src_pos:mark ~dst:d.Dec.store ~dst_pos:stored ~len:n ;
      dt.ref_start.(i) <- stored ;
      dt.ref_len.(i) <- n ;
      d.Dec.stored <- stored + n ;
      d.Dec.top <- mark ;
      d.Dec.base <- base ;
      dt.cache.(i) <- Obj.repr v ;
      Bytes.unsafe_set dt.state i '\002' ;
      v )


  (** entry [i] of the row's table: decoded on first use, then cached, its value's nesting counted
      where it is referenced; the reference is logged for the canonical-order check *)
  let[@inline] get (type a) (d : Dec.t) (t : a t) (i : int) : a =
    let dt = d.Dec.tabs.(t.id) in
    let v =
      if i >= 0 && i < dt.n && Char.equal (Bytes.unsafe_get dt.state i) '\002' then (
        let r = d.Dec.depth + Array.unsafe_get dt.height i in
        if r > d.Dec.reach then Dec.deeper d r ;
        Obj.obj dt.cache.(i) )
      else get_slow d t i
    in
    Dec.log_ref d ((t.id lsl index_bits) lor i) ;
    v


  external get64u : string -> int -> int64 = "%caml_string_get64u"
  (** after a full row: every entry was referenced, and the entries are numbered in the order the
      encoder interns them (references visited latest first, each entry's references before the
      entry itself). Accepted bytes are then canonical. *)

  (** a hash of [buf\[start, start+len)], eight bytes at a time *)
  let range_hash buf start len =
    let stop = start + len in
    let h = ref 0x4bf29ce484222325 and k = ref start in
    while !k + 8 <= stop do
      let x = !h lxor Int64.to_int_trunc (get64u buf !k) * 0x100000001b3 in
      h := x lxor (x lsr 29) ;
      k := !k + 8
    done ;
    while !k < stop do
      h := !h lxor Char.to_int (String.unsafe_get buf !k) * 0x100000001b3 ;
      incr k
    done ;
    let x = !h in
    x lxor (x lsr 32) land Int.max_value


  let range_equal buf s1 s2 len =
    let rec go k = k >= len || (Char.equal buf.[s1 + k] buf.[s2 + k] && go (k + 1)) in
    go 0


  (** the entries of a table are distinct byte strings, as the encoder interns them *)
  let check_distinct (d : Dec.t) id (dt : Dec.dtab) =
    if dt.n > 1 then (
      let cap = ref 4 in
      while !cap < 2 * dt.n do
        cap := 2 * !cap
      done ;
      let mask = !cap - 1 in
      if Array.length d.Dec.slots < !cap then d.Dec.slots <- Array.create ~len:!cap (-1)
      else Array.fill d.Dec.slots ~pos:0 ~len:!cap (-1) ;
      let slots = d.Dec.slots in
      for i = 0 to dt.n - 1 do
        let start = dt.starts.(i) and len = dt.lens.(i) in
        let h = ref (range_hash d.Dec.buf start len land mask) in
        while slots.(!h) >= 0 do
          let j = slots.(!h) in
          if dt.lens.(j) = len && range_equal d.Dec.buf dt.starts.(j) start len then
            Dec.fail d "table %s: entry %d repeats entry %d" row_tables.(id) i j ;
          h := (!h + 1) land mask
        done ;
        slots.(!h) <- i
      done )


  let check_canonical (d : Dec.t) =
    Array.iteri d.Dec.tabs ~f:(fun id (dt : Dec.dtab) ->
        for i = 0 to dt.n - 1 do
          if not (Char.equal (Bytes.unsafe_get dt.state i) '\002') then
            Dec.fail d "entry %d of table %s is never referenced" i row_tables.(id)
        done ;
        check_distinct d id dt ) ;
    let next = Array.create ~len:n_tables 0 in
    let mask = (1 lsl index_bits) - 1 in
    (* a post-order walk with an explicit stack of codes: [code] visits an entry, [after lor code]
       numbers it once its references are visited. Pushed first, visited last: the references are
       visited latest first. *)
    let after = 1 lsl 61 in
    let sp = ref 0 in
    let push x =
      if !sp >= Array.length d.Dec.stack then d.Dec.stack <- Dec.grow_ints d.Dec.stack !sp 1 ;
      Array.unsafe_set d.Dec.stack !sp x ;
      incr sp
    in
    for k = 0 to d.Dec.top - 1 do
      push d.Dec.log.(k)
    done ;
    while !sp > 0 do
      decr sp ;
      let x = Array.unsafe_get d.Dec.stack !sp in
      let code = x land lnot after in
      let id = code lsr index_bits and i = code land mask in
      let dt = d.Dec.tabs.(id) in
      if x land after <> 0 then (
        if i <> next.(id) then
          Dec.fail d "table %s: entry %d where the canonical order has entry %d" row_tables.(id) i
            next.(id) ;
        next.(id) <- i + 1 )
      else if not (Char.equal (Bytes.unsafe_get dt.state i) '\003') then (
        Bytes.unsafe_set dt.state i '\003' ;
        push (after lor code) ;
        let start = dt.ref_start.(i) in
        for k = start to start + dt.ref_len.(i) - 1 do
          push d.Dec.store.(k)
        done )
    done
end

(** {1 Rows: [Tables tables = 1; payload fields 2, ...]} *)

module Row = struct
  let enc_key = Stdlib.Domain.DLS.new_key Enc.create

  let dec_key = Stdlib.Domain.DLS.new_key Dec.create

  (** the deepest nesting the domain's decoder has met *)
  let deepest_nesting () = (Stdlib.Domain.DLS.get dec_key).Dec.deepest

  (** the words the domain's encoder and decoder keep between rows *)
  let retained_words () =
    Obj.reachable_words (Obj.repr (Stdlib.Domain.DLS.get enc_key))
    + Obj.reachable_words (Obj.repr (Stdlib.Domain.DLS.get dec_key))


  (** the domain's encoder, or a fresh one when it is busy (a re-entrant call) *)
  let encode (body : Enc.t -> int -> 'a -> unit) (v : 'a) : string =
    let shared = Stdlib.Domain.DLS.get enc_key in
    let e = if shared.row.busy then Enc.create () else shared in
    e.row.busy <- true ;
    Exn.protect
      ~finally:(fun () ->
        Enc.end_row e ;
        e.row.busy <- false )
      ~f:(fun () ->
        Enc.start_row e ;
        body e 2 v ;
        let m = Enc.written e in
        for number = n_tables downto 1 do
          Enc.write_table_entries e ~id:(number - 1) ~number
        done ;
        if Enc.written e <> m then (
          Enc.varint e (Enc.written e - m) ;
          Enc.key e 1 wt_len ) ;
        Enc.contents e )


  let decode_with (d : Dec.t) (body : Dec.t -> int -> 'a) (s : string) : 'a =
    d.Dec.buf <- s ;
    d.Dec.pos <- 0 ;
    d.Dec.limit <- String.length s ;
    d.Dec.depth <- 0 ;
    d.Dec.reach <- 0 ;
    d.Dec.top <- 0 ;
    d.Dec.base <- 0 ;
    d.Dec.stored <- 0 ;
    Dec.read_key d ;
    Table.reset_row d ;
    if Dec.num d = 1 then (
      Dec.check_wt d wt_len ;
      let n = Dec.len d in
      let stop = d.Dec.pos + n and limit = d.Dec.limit in
      if n = 0 then Dec.noncanonical d 1 "empty tables" ;
      (* the entries' keys and lengths are read within the tables *)
      d.Dec.limit <- stop ;
      let last = ref 0 in
      while d.Dec.pos < stop do
        let k = Dec.varint d in
        let number = k lsr 3 in
        if k land 7 <> wt_len then Dec.fail d "table %d: wire type %d" number (k land 7) ;
        if number < !last then Dec.noncanonical d number "tables out of order" ;
        last := number ;
        if number < 1 || number > n_tables then Dec.fail d "unknown table %d" number ;
        let l = Dec.len d in
        Table.push_entry d (number - 1) d.Dec.pos l ;
        d.Dec.pos <- d.Dec.pos + l
      done ;
      d.Dec.limit <- limit ;
      Dec.read_key d ) ;
    let v = body d 2 in
    Dec.finish d "row" ;
    Table.check_canonical d ;
    v


  let release (d : Dec.t) =
    Table.end_row d ;
    d.Dec.buf <- "" ;
    d.Dec.busy <- false


  (** the domain's decoder, or a fresh one when it is busy *)
  let decode (body : Dec.t -> int -> 'a) (s : string) : 'a =
    let shared = Stdlib.Domain.DLS.get dec_key in
    let d = if shared.Dec.busy then Dec.create () else shared in
    d.Dec.busy <- true ;
    match decode_with d body s with
    | v ->
        release d ;
        v
    | exception e ->
        release d ;
        raise e
end

(** {1 Combinators of the field contract, by kind}

    For a type [t], [enc_field e n v] writes field [n] (omitting an implicit default), [enc_opt]
    keeps presence, [enc_list] is repeated (packed when scalar), [enc_opt_list] is a list of
    options, [enc_case] writes a oneof member (defaults included). [dec_req d n] decodes field [n]
    if it is the next key (else the default, or malformed when required), [dec_opt]/[dec_list]/
    [dec_opt_list] likewise; [dec_case d] decodes the oneof member whose key is current. *)

(** [f] on the elements of [l], last first (the encoder writes backwards), without growing the stack
*)
let rec_list_rev f l = List.iter (List.rev l) ~f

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
    let rec go acc = if Dec.num d = n then go (dec_case body d :: acc) else Dec.list_of_rev acc in
    go []
end

(** packed runs of varints *)
module Packed = struct
  let enc to_int e n l =
    if not (List.is_empty l) then (
      let m = Enc.written e in
      rec_list_rev (fun v -> Enc.varint e (to_int v)) l ;
      Enc.varint e (Enc.written e - m) ;
      Enc.key e n wt_len )


  (** the elements of a packed run, in order; [read] reads one *)
  let dec_with read d n =
    if Dec.num d = n then (
      Dec.check_wt d wt_len ;
      let len = Dec.len d in
      if len = 0 then Dec.noncanonical d n "empty packed run" ;
      let stop = d.Dec.pos + len in
      let limit = d.Dec.limit in
      d.Dec.limit <- stop ;
      let rec go acc = if d.Dec.pos < stop then go (read d :: acc) else Dec.list_of_rev acc in
      let l = go [] in
      d.Dec.limit <- limit ;
      Dec.read_key d ;
      if Dec.num d = n then Dec.noncanonical d n "two packed runs" ;
      l )
    else []


  let dec of_int d n = dec_with (fun d -> of_int (Dec.varint d)) d n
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
  let[@inline] intern e (tbl : 'a Table.t) v = Enc.intern e ~id:tbl.id ~enc:tbl.enc v

  let[@inline] enc_case tbl e n v =
    Enc.varint e (intern e tbl v + 1) ;
    Enc.key e n wt_varint


  let enc_field = enc_case

  let[@inline] enc_opt tbl e n = function None -> () | Some v -> enc_case tbl e n v

  let enc_list tbl e n l = Packed.enc (fun v -> intern e tbl v + 1) e n l

  let enc_opt_list tbl e n l =
    Packed.enc (function None -> 0 | Some v -> intern e tbl v + 1) e n l


  let[@inline] dec_case tbl d =
    Dec.check_wt d wt_varint ;
    let i = Dec.varint d in
    if i = 0 then Dec.fail d "interned reference 0 where a value is required" ;
    Dec.read_key d ;
    Table.get d tbl (i - 1)


  let[@inline] dec_req tbl d n = if Dec.num d = n then dec_case tbl d else Dec.missing d n

  let[@inline] dec_opt tbl d n = if Dec.num d = n then Some (dec_case tbl d) else None

  (* the entries are fetched in the order of the run, as the canonical-order check needs *)
  let dec_list tbl d n =
    Packed.dec_with
      (fun d ->
        let i = Dec.varint d in
        if i = 0 then Dec.fail d "interned reference 0 in a list" ;
        Table.get d tbl (i - 1) )
      d n


  let dec_opt_list tbl d n =
    Packed.dec_with
      (fun d ->
        let i = Dec.varint d in
        if i = 0 then None else Some (Table.get d tbl (i - 1)) )
      d n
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
end

(** {1 Builtin types, with the same contract as a derived type} *)

module type SCALAR = sig
  type t

  val name : string
  (** the codec identity, in the manifest *)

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
      let rec go acc =
        if Dec.num d = n then go (capture_decode_case d :: acc) else Dec.list_of_rev acc
      in
      go []
    else Packed.dec_with S.read d n


  let capture_decode_opt_list d n = Wrap.dec_opt_list capture_decode_opt d n

  let capture_descriptor = lazy (Desc.scalar S.name S.proto)

  (** a scalar is not a container: its option and list-of-options contract exist *)
  let capture_not_container = ()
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
    let u = Dec.varint_u63 d in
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
    if 8 > d.Dec.limit - d.Dec.pos then Dec.fail d "truncated fixed64" ;
    let x = ref 0L in
    for i = 7 downto 0 do
      let byte = Int64.of_int (Char.to_int d.Dec.buf.[d.Dec.pos + i]) in
      x := Int64.bit_or (Int64.shift_left !x 8) byte
    done ;
    d.Dec.pos <- d.Dec.pos + 8 ;
    Int64.float_of_bits !x
end)
