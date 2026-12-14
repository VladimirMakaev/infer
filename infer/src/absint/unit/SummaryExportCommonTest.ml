(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module C = SummaryExportCommon
module J = Jsonsummary_t
module S = Jsonsummary_j

(* bytes shown with OCaml escapes, so that control characters and U+007F are visible *)
let show s = F.printf "%S@\n" s

(** every object of a JSON value has its members in the bytewise order of their names, which for the
    ASCII names of the schema is the order of RFC 8785 *)
let rec keys_sorted (j : Yojson.Safe.t) =
  match j with
  | `Assoc members ->
      let keys = List.map members ~f:fst in
      List.is_sorted_strictly keys ~compare:String.compare
      && List.for_all members ~f:(fun (_, v) -> keys_sorted v)
  | `List l ->
      List.for_all l ~f:keys_sorted
  | _ ->
      true


(** the schema, from its text (a module the build generates from the .atd): the inventory of its
    records, unions and enums, so that the tests below follow the schema rather than a copy of it *)
module Schema = struct
  (* the text without comments, which nest in ATD as in OCaml *)
  let text =
    lazy
      (let t = Jsonsummary_schema.text in
       let b = Buffer.create (String.length t) in
       let n = String.length t in
       let rec go i depth =
         if i < n then
           if i + 1 < n && Char.equal t.[i] '(' && Char.equal t.[i + 1] '*' then
             go (i + 2) (depth + 1)
           else if depth > 0 && i + 1 < n && Char.equal t.[i] '*' && Char.equal t.[i + 1] ')' then
             go (i + 2) (depth - 1)
           else (
             if Int.equal depth 0 then Buffer.add_char b t.[i] ;
             go (i + 1) depth )
       in
       go 0 0 ;
       Buffer.contents b )


  (** every type definition: its name and its body, up to the next definition *)
  let definitions =
    lazy
      (let parts = Str.split (Str.regexp "^type ") (Lazy.force text) in
       List.filter_map parts ~f:(fun part ->
           match String.lsplit2 part ~on:'=' with
           | Some (head, body) ->
               let name = List.last_exn (String.split (String.strip head) ~on:' ') in
               Some (name, String.strip body)
           | None ->
               None ) )


  let body name = List.Assoc.find_exn (Lazy.force definitions) ~equal:String.equal name

  (* the name in [<json name="...">], else the OCaml name *)
  let wire_name ~default decl =
    if Str.string_match (Str.regexp {|.*<json name="\([^"]*\)">|}) decl 0 then
      Str.matched_group 1 decl
    else default


  let inside ~opening ~closing body =
    let start = String.index_exn body opening + 1 in
    String.sub body ~pos:start ~len:(String.rindex_exn body closing - start)


  (** the wire names of a record's fields, in declaration order *)
  let fields name =
    inside ~opening:'{' ~closing:'}' (body name)
    |> String.split ~on:';'
    |> List.filter_map ~f:(fun decl ->
        match String.lsplit2 decl ~on:':' with
        | Some (field, _) ->
            let field = String.strip field in
            let ocaml =
              String.lstrip ~drop:(fun c -> Char.equal c '?' || Char.equal c '~') field
              |> String.split ~on:' ' |> List.hd_exn
            in
            Some (wire_name ~default:ocaml field)
        | None ->
            None )


  let union_members = fields

  (** the wire names of an enum's values, in declaration order: annotated or not; the open enum's
      fallback (a variant with a payload) is not a value *)
  let enum_values name =
    inside ~opening:'[' ~closing:']' (body name)
    |> String.split ~on:'|'
    |> List.filter_map ~f:(fun decl ->
        let decl = String.strip decl in
        if String.is_empty decl || String.is_substring decl ~substring:" of " then None
        else Some (wire_name ~default:(List.hd_exn (String.split decl ~on:' ')) decl) )


  (** every record type of the schema *)
  let records =
    lazy
      (List.filter_map (Lazy.force definitions) ~f:(fun (name, body) ->
           if String.is_prefix body ~prefix:"{" then Some name else None ) )
end

let%test_module "canonical serialization (RFC 8785)" =
  ( module struct
    let%expect_test "atdgen's escapes become RFC 8785's: U+007F raw, nothing else changes" =
      let loc = {J.col= 0; file= "a\x7fb\n\t\b\x0c\x01\"\\\xc3\xa9/"; line= 1} in
      show (S.string_of_location loc) ;
      show (C.jcs (S.string_of_location loc)) ;
      (* an escaped backslash followed by "u007f" is text, not an escape *)
      show (C.jcs {|{"file":"\\u007f","line":1}|}) ;
      [%expect
        {|
        "{\"file\":\"a\\u007fb\\n\\t\\b\\f\\u0001\\\"\\\\\195\169/\",\"line\":1}"
        "{\"file\":\"a\127b\\n\\t\\b\\f\\u0001\\\"\\\\\195\169/\",\"line\":1}"
        "{\"file\":\"\\\\u007f\",\"line\":1}" |}]


    let%expect_test "members in the bytewise order of their names, defaults omitted" =
      F.printf "%s@\n" (S.string_of_location {J.col= 3; file= "f.c"; line= 7}) ;
      F.printf "%s@\n" (S.string_of_location {J.col= 0; file= "f.c"; line= 7}) ;
      [%expect {|
        {"col":3,"file":"f.c","line":7}
        {"file":"f.c","line":7} |}]


    let%expect_test
        "every record of the schema declares its fields in the bytewise order of their JSON names" =
      let unsorted =
        List.filter (Lazy.force Schema.records) ~f:(fun r ->
            not (List.is_sorted_strictly (Schema.fields r) ~compare:String.compare) )
      in
      F.printf "%d records, unsorted: [%s]@\n"
        (List.length (Lazy.force Schema.records))
        (String.concat ~sep:"; " unsorted) ;
      [%expect {| 41 records, unsorted: [] |}]
  end )


let%test_module "canonical order of unordered lists" =
  ( module struct
    let%expect_test "sort_by: the bytewise order of each element's serialization, no duplicates" =
      let loc file line = {J.col= 0; file; line} in
      [loc "b.c" 2; loc "a.c" 10; loc "a.c" 9; loc "b.c" 2; loc "a.c" 10]
      |> C.sort_by S.string_of_location
      |> List.iter ~f:(fun l -> F.printf "%s@\n" (S.string_of_location l)) ;
      (* "10" sorts before "9": bytes, not numbers *)
      [%expect
        {|
        {"file":"a.c","line":10}
        {"file":"a.c","line":9}
        {"file":"b.c","line":2} |}]


    let%expect_test "sort_by compares the RFC 8785 text: U+007F sorts after every other ASCII byte"
        =
      ["\x7f"; "~"; "a"; "\x01"]
      |> C.sort_by (fun s -> S.string_of_location {J.col= 0; file= s; line= 1})
      |> List.iter ~f:show ;
      [%expect {|
        "\001"
        "a"
        "~"
        "\127" |}]


    let%expect_test "counts: one entry per reason, by name" =
      let c = C.Counts.create () in
      C.Counts.add c "signature" ;
      C.Counts.add ~n:2 c "block" ;
      C.Counts.add c "signature" ;
      List.iter (C.Counts.to_list c) ~f:(fun (k, n) -> F.printf "%s %d@\n" k n) ;
      F.printf "empty: %b %b@\n" (C.Counts.is_empty c) (C.Counts.is_empty (C.Counts.create ())) ;
      [%expect {|
        block 2
        signature 2
        empty: false true |}]


    let%expect_test "object members: sorted by name; a repeated or non-ASCII name is refused" =
      let try_members members =
        match C.object_members members with
        | sorted ->
            S.string_of_counts sorted
        | exception Die.InferInternalError message ->
            (* Logging prints the error and its backtrace before raising: not part of the test *)
            ignore ([%expect.output] : string) ;
            "refused: " ^ message
      in
      (* every result first: a refusal discards the output printed so far *)
      let sorted = try_members [("short", 16); ("long long", 64); ("char", 8); ("long", 64)] in
      let repeated = try_members [("x", 1); ("x", 2)] in
      let non_ascii = try_members [("caf\xc3\xa9", 1)] in
      F.printf "%s@\n" sorted ;
      (* atdgen's writer itself writes whatever list it is given *)
      F.printf "writer alone: %s@\n" (S.string_of_counts [("x", 1); ("x", 2)]) ;
      F.printf "builder: %s@\nbuilder: %s@\n" repeated non_ascii ;
      [%expect
        {|
        {"char":8,"long":64,"long long":64,"short":16}
        writer alone: {"x":1,"x":2}
        builder: refused: summary export: the member name "x" appears twice
        builder: refused: summary export: the member name "caf\195\169" is not ASCII
        |}]
  end )


let%test_module "the JSON subset on the producer side (section 3)" =
  ( module struct
    let check label text =
      F.printf "%-34s %s@\n" label
        (Option.value_map (C.subset_violation text) ~default:"ok" ~f:(fun w -> "REJECTED: " ^ w))


    let%expect_test "inside the subset" =
      check "integers at the limits"
        {|{"a":[0,-1,9007199254740991,-9007199254740991,1000000000000000]}|} ;
      check "booleans, strings that spell null" {|{"a":true,"b":false,"c":"null","n":"1.5e3"}|} ;
      check "escapes" {|{"a":"\"\\\/\b\f\n\r\t\u0001\u00e9\ufffd\ud83d\ude00"}|} ;
      check "raw UTF-8 (U+00E9, U+FFFD, U+10FFFD)"
        "{\"a\":\"\xc3\xa9\xef\xbf\xbd\xf4\x8f\xbf\xbd\"}" ;
      check "U+FDCF and U+FDF0, around the range"
        "{\"a\":\"\xef\xb7\x8f\xef\xb7\xb0\\ufdcf\\ufdf0\"}" ;
      check "nesting 512 deep, arrays" (String.make 512 '[' ^ String.make 512 ']') ;
      check "nesting 512 deep, objects"
        (String.concat (List.init 511 ~f:(fun _ -> {|{"a":|})) ^ "{}" ^ String.make 511 '}') ;
      [%expect
        {|
        integers at the limits             ok
        booleans, strings that spell null  ok
        escapes                            ok
        raw UTF-8 (U+00E9, U+FFFD, U+10FFFD) ok
        U+FDCF and U+FDF0, around the range ok
        nesting 512 deep, arrays           ok
        nesting 512 deep, objects          ok |}]


    let%expect_test "outside the subset" =
      check "null" {|{"a":null}|} ;
      check "fraction" {|{"a":1.5}|} ;
      check "negative zero with a fraction" {|{"a":-0.0}|} ;
      check "exponent" {|{"a":1e3}|} ;
      check "exponent, upper case" {|{"a":[2E-1]}|} ;
      check "2^53" {|{"a":9007199254740992}|} ;
      check "-2^53" {|{"a":-9007199254740992}|} ;
      check "17 digits" {|{"a":12345678901234567}|} ;
      check "U+FFFE, escaped" {|{"a":"\ufffe"}|} ;
      check "U+FFFF, escaped upper case" {|{"a":"\uFFFF"}|} ;
      check "U+FDD0, escaped" {|{"a":"x\ufdd0"}|} ;
      check "U+FDEF, raw" "{\"a\":\"\xef\xb7\xaf\"}" ;
      check "U+FFFE, raw" "{\"a\":\"\xef\xbf\xbe\"}" ;
      check "U+1FFFE, escaped pair" {|{"a":"\ud83f\udffe"}|} ;
      check "U+10FFFF, raw" "{\"a\":\"\xf4\x8f\xbf\xbf\"}" ;
      check "noncharacter in a member name" {|{"\ufdef":1}|} ;
      check "lone high surrogate" {|{"a":"\ud800"}|} ;
      check "lone low surrogate" {|{"a":"\udc00x"}|} ;
      check "high surrogate, then not a low one" {|{"a":"\ud800\u0041"}|} ;
      check "invalid UTF-8 byte" "{\"a\":\"\xff\"}" ;
      check "truncated UTF-8 sequence" "{\"a\":\"\xc3\"}" ;
      check "UTF-8 encoded surrogate" "{\"a\":\"\xed\xa0\x80\"}" ;
      check "nesting 513 deep, arrays" (String.make 513 '[' ^ String.make 513 ']') ;
      check "nesting 513 deep, objects"
        (String.concat (List.init 512 ~f:(fun _ -> {|{"a":|})) ^ "{}" ^ String.make 512 '}') ;
      [%expect
        {|
        null                               REJECTED: null
        fraction                           REJECTED: a number with a fraction or an exponent
        negative zero with a fraction      REJECTED: a number with a fraction or an exponent
        exponent                           REJECTED: a number with a fraction or an exponent
        exponent, upper case               REJECTED: a number with a fraction or an exponent
        2^53                               REJECTED: the integer 9007199254740992, outside +-(2^53-1)
        -2^53                              REJECTED: the integer -9007199254740992, outside +-(2^53-1)
        17 digits                          REJECTED: the integer 12345678901234567, outside +-(2^53-1)
        U+FFFE, escaped                    REJECTED: the noncharacter U+FFFE
        U+FFFF, escaped upper case         REJECTED: the noncharacter U+FFFF
        U+FDD0, escaped                    REJECTED: the noncharacter U+FDD0
        U+FDEF, raw                        REJECTED: the noncharacter U+FDEF
        U+FFFE, raw                        REJECTED: the noncharacter U+FFFE
        U+1FFFE, escaped pair              REJECTED: the noncharacter U+1FFFE
        U+10FFFF, raw                      REJECTED: the noncharacter U+10FFFF
        noncharacter in a member name      REJECTED: the noncharacter U+FDEF
        lone high surrogate                REJECTED: a lone surrogate escape
        lone low surrogate                 REJECTED: a lone surrogate escape
        high surrogate, then not a low one REJECTED: a lone surrogate escape
        invalid UTF-8 byte                 REJECTED: invalid UTF-8
        truncated UTF-8 sequence           REJECTED: invalid UTF-8
        UTF-8 encoded surrogate            REJECTED: invalid UTF-8
        nesting 513 deep, arrays           REJECTED: nesting deeper than 512
        nesting 513 deep, objects          REJECTED: nesting deeper than 512 |}]
  end )


(* Every member of every union and every value of every enum of the schema: the serialization,
   one key per union value, members in name order, and the byte-exact round trip through atdgen's
   reader. The cases are data, so that the inventory test compares the schema with them directly. *)
module Cases = struct
  let loc = {J.col= 0; file= "f.c"; line= 1}

  let v n = {C.empty_term with v= Some n}

  let int s = {C.empty_term with int= Some s}

  let path = {J.root= {C.empty_root with formal= Some 0}; steps= []}

  let int_type = {J.const= false; desc= {C.empty_type_desc with int= Some `Int}; volatile= false}

  let bint s = {C.empty_bound with int= Some s}

  let p = (v 1, int "2")

  let access =
    { J.access_location= loc
    ; address_value= None
    ; calling_context= []
    ; invalidation= Some `Null
    ; invalidation_location= None }


  (* the serialization of every case, by union; [C.empty_*] names every member, so a new member
     does not compile until the schema's empty value has it, and the inventory test then fails until
     it has a case here *)
  let unions : (string * string list) list =
    [ ( "type_desc"
      , List.map ~f:S.string_of_type_desc
          [ {C.empty_type_desc with array= Some {J.elem= int_type; length= Some 4}}
          ; {C.empty_type_desc with float= Some "double"}
          ; {C.empty_type_desc with func= Some {J.params= Some [int_type]; ret= Some int_type}}
          ; {C.empty_type_desc with int= Some `Char}
          ; {C.empty_type_desc with ptr= Some int_type}
          ; {C.empty_type_desc with record= Some "struct s@a.c"}
          ; {C.empty_type_desc with ref= Some int_type}
          ; {C.empty_type_desc with void= true} ] )
    ; ( "root"
      , List.map ~f:S.string_of_root
          [ {C.empty_root with formal= Some 0}
          ; {C.empty_root with global= Some "g"}
          ; {C.empty_root with return= true} ] )
    ; ( "access"
      , List.map ~f:S.string_of_access
          [ {C.empty_access with deref= true}
          ; {C.empty_access with field= Some "next"}
          ; {C.empty_access with index= Some (v 3)}
          ; {C.empty_access with model_field= Some "__infer_backing_array"} ] )
    ; ( "term"
      , List.map ~f:S.string_of_term
          [ {C.empty_term with and_= Some p}
          ; {C.empty_term with app= Some ("f", [v 1])}
          ; {C.empty_term with app_fn= Some (v 1, [v 2])}
          ; {C.empty_term with band= Some p}
          ; {C.empty_term with bnot= Some (v 1)}
          ; {C.empty_term with bor= Some p}
          ; {C.empty_term with bxor= Some p}
          ; {C.empty_term with div= Some p}
          ; {C.empty_term with eq= Some p}
          ; int "-12"
          ; {C.empty_term with le= Some p}
          ; {C.empty_term with lin= Some {J.k= "-1"; terms= [("2", v 1)]}}
          ; {C.empty_term with lt= Some p}
          ; {C.empty_term with mul= Some p}
          ; {C.empty_term with ne= Some p}
          ; {C.empty_term with not= Some (v 1)}
          ; {C.empty_term with or_= Some p}
          ; {C.empty_term with rem= Some p}
          ; {C.empty_term with shl= Some p}
          ; {C.empty_term with shr= Some p}
          ; v 1 ] )
    ; ( "atom"
      , List.map ~f:S.string_of_atom
          [ {C.empty_atom with eq= Some (v 1, int "0")}
          ; {C.empty_atom with le= Some (v 1, int "0")}
          ; {C.empty_atom with lt= Some (v 1, int "0")}
          ; {C.empty_atom with ne= Some (v 1, int "0")} ] )
    ; ( "disjunct_kind"
      , List.map ~f:S.string_of_disjunct_kind
          [ { C.empty_disjunct_kind with
              error=
                Some
                  { J.base_type= "NULLPTR_DEREFERENCE"
                  ; calling_context= []
                  ; invalid_access= Some access
                  ; issue_type= "NULLPTR_DEREFERENCE"
                  ; location= loc
                  ; message= None
                  ; trace= [] } }
          ; {C.empty_disjunct_kind with exception_= true}
          ; {C.empty_disjunct_kind with exit= true}
          ; {C.empty_disjunct_kind with latent_invalid_access= Some access}
          ; {C.empty_disjunct_kind with ok= true} ] )
    ; ( "attribute"
      , List.map ~f:S.string_of_attribute
          [ {C.empty_attribute with allocated= Some "malloc"}
          ; {C.empty_attribute with invalid= Some `Freed}
          ; {C.empty_attribute with must_be_valid= true}
          ; {C.empty_attribute with written= true} ] )
    ; ( "bo_condition"
      , List.map ~f:S.string_of_bo_condition
          [ {C.empty_bo_condition with alloc_size= Some {J.can_be_zero= true; length= [bint "0"]}}
          ; { C.empty_bo_condition with
              array_access=
                Some
                  {J.index= [bint "4"]; last_included= false; length= [bint "4"]; offset= [bint "0"]}
            }
          ; { C.empty_bo_condition with
              integer_overflow= Some {J.kind= `Int; lhs= [bint "1"]; op= `Add; rhs= [bint "2"]} } ]
      )
    ; ( "bound"
      , List.map ~f:S.string_of_bound
          [ bint "-3"
          ; {C.empty_bound with length= Some path}
          ; { C.empty_bound with
              lin= Some {J.k= "1"; terms= [("2", {C.empty_bound with value= Some path})]} }
          ; {C.empty_bound with max= Some (bint "1", bint "2")}
          ; {C.empty_bound with min= Some (bint "1", bint "2")}
          ; {C.empty_bound with minf= true}
          ; {C.empty_bound with mul= Some (bint "1", bint "2")}
          ; {C.empty_bound with offset= Some path}
          ; {C.empty_bound with pinf= true}
          ; {C.empty_bound with value= Some path} ] ) ]


  (* the values of an enum, from the first through [next]: [next] matches without a wildcard, so a
     new value does not compile until it is chained in, and then it is enumerated *)
  let enumerate first next =
    let rec go v acc =
      match next v with None -> List.rev (v :: acc) | Some w -> go w (v :: acc)
    in
    go first []


  let next_language : J.language -> J.language option = function
    | `C ->
        Some `Cpp
    | `Cpp | `Other _ ->
        None


  let next_proc_kind : J.proc_kind -> J.proc_kind option = function
    | `Constructor ->
        Some `Destructor
    | `Destructor ->
        Some `Function
    | `Function ->
        Some `InstanceMethod
    | `InstanceMethod ->
        Some `StaticMethod
    | `StaticMethod | `Other _ ->
        None


  let next_ref_kind : J.ref_kind -> J.ref_kind option = function
    | `LvalueRef ->
        Some `RvalueRef
    | `RvalueRef ->
        Some `Value
    | `Value | `Other _ ->
        None


  let next_int_kind : J.int_kind -> J.int_kind option = function
    | `Char ->
        Some `SChar
    | `SChar ->
        Some `UChar
    | `UChar ->
        Some `Bool
    | `Bool ->
        Some `Short
    | `Short ->
        Some `UShort
    | `UShort ->
        Some `Int
    | `Int ->
        Some `UInt
    | `UInt ->
        Some `Long
    | `Long ->
        Some `ULong
    | `ULong ->
        Some `LongLong
    | `LongLong ->
        Some `ULongLong
    | `ULongLong | `Other _ ->
        None


  let next_invalidation : J.invalidation -> J.invalidation option = function
    | `Closed ->
        Some `ConstantAddress
    | `ConstantAddress ->
        Some `ContainerModified
    | `ContainerModified ->
        Some `Deleted
    | `Deleted ->
        Some `DeletedArray
    | `DeletedArray ->
        Some `EndIterator
    | `EndIterator ->
        Some `Freed
    | `Freed ->
        Some `Null
    | `Null ->
        Some `OptionalEmpty
    | `OptionalEmpty ->
        Some `OutOfScope
    | `OutOfScope | `Other _ ->
        None


  let next_nullness : J.nullness -> J.nullness option = function
    | `Excluded ->
        Some `Pinned
    | `Pinned ->
        Some `Unconstrained
    | `Unconstrained | `Other _ ->
        None


  let next_bo_arith : J.bo_arith -> J.bo_arith option = function
    | `Add ->
        Some `Mul
    | `Mul ->
        Some `Sub
    | `Sub | `Other _ ->
        None


  let next_bo_cmp : J.bo_cmp -> J.bo_cmp option = function
    | `Eq ->
        Some `Ge
    | `Ge ->
        Some `Gt
    | `Gt ->
        Some `Le
    | `Le ->
        Some `Lt
    | `Lt ->
        Some `Ne
    | `Ne | `Other _ ->
        None


  (* by enum: the serialization of every value, and of a value read back from an unknown string *)
  let enums : (string * string list * string) list =
    let e write read first next =
      (List.map (enumerate first next) ~f:write, write (read {|"x_future"|}))
    in
    let entry name (values, unknown) = (name, values, unknown) in
    [ entry "language" (e S.string_of_language S.language_of_string `C next_language)
    ; entry "proc_kind" (e S.string_of_proc_kind S.proc_kind_of_string `Constructor next_proc_kind)
    ; entry "ref_kind" (e S.string_of_ref_kind S.ref_kind_of_string `LvalueRef next_ref_kind)
    ; entry "int_kind" (e S.string_of_int_kind S.int_kind_of_string `Char next_int_kind)
    ; entry "invalidation"
        (e S.string_of_invalidation S.invalidation_of_string `Closed next_invalidation)
    ; entry "nullness" (e S.string_of_nullness S.nullness_of_string `Excluded next_nullness)
    ; entry "bo_arith" (e S.string_of_bo_arith S.bo_arith_of_string `Add next_bo_arith)
    ; entry "bo_cmp" (e S.string_of_bo_cmp S.bo_cmp_of_string `Eq next_bo_cmp) ]


  let union_readers : (string * (string -> string)) list =
    [ ("type_desc", fun s -> S.string_of_type_desc (S.type_desc_of_string s))
    ; ("root", fun s -> S.string_of_root (S.root_of_string s))
    ; ("access", fun s -> S.string_of_access (S.access_of_string s))
    ; ("term", fun s -> S.string_of_term (S.term_of_string s))
    ; ("atom", fun s -> S.string_of_atom (S.atom_of_string s))
    ; ("disjunct_kind", fun s -> S.string_of_disjunct_kind (S.disjunct_kind_of_string s))
    ; ("attribute", fun s -> S.string_of_attribute (S.attribute_of_string s))
    ; ("bo_condition", fun s -> S.string_of_bo_condition (S.bo_condition_of_string s))
    ; ("bound", fun s -> S.string_of_bound (S.bound_of_string s)) ]


  let enum_readers : (string * (string -> string)) list =
    [ ("language", fun s -> S.string_of_language (S.language_of_string s))
    ; ("proc_kind", fun s -> S.string_of_proc_kind (S.proc_kind_of_string s))
    ; ("ref_kind", fun s -> S.string_of_ref_kind (S.ref_kind_of_string s))
    ; ("int_kind", fun s -> S.string_of_int_kind (S.int_kind_of_string s))
    ; ("invalidation", fun s -> S.string_of_invalidation (S.invalidation_of_string s))
    ; ("nullness", fun s -> S.string_of_nullness (S.nullness_of_string s))
    ; ("bo_arith", fun s -> S.string_of_bo_arith (S.bo_arith_of_string s))
    ; ("bo_cmp", fun s -> S.string_of_bo_cmp (S.bo_cmp_of_string s)) ]


  let tag_of_union s =
    match Yojson.Safe.from_string s with `Assoc [(tag, _)] -> Some tag | _ -> None
end

let%test_module "every union and enum of the schema" =
  ( module struct
    let check readers ty s =
      let s = C.jcs s in
      let read = List.Assoc.find_exn readers ~equal:String.equal ty in
      if not (keys_sorted (Yojson.Safe.from_string s)) then F.printf "MEMBERS OUT OF ORDER: %s@\n" s ;
      if not (String.equal (C.jcs (read s)) s) then F.printf "ROUND TRIP CHANGES (%s): %s@\n" ty s ;
      F.printf "%s@\n" s


    let%expect_test "unions: one member each" =
      List.iter Cases.unions ~f:(fun (ty, cases) ->
          F.printf "-- %s@\n" ty ;
          List.iter cases ~f:(fun s ->
              if Option.is_none (Cases.tag_of_union s) then F.printf "NOT ONE KEY (%s): %s@\n" ty s ;
              check Cases.union_readers ty s ) ) ;
      [%expect
        {|
        -- type_desc
        {"array":{"elem":{"desc":{"int":"int"}},"length":4}}
        {"float":"double"}
        {"func":{"params":[{"desc":{"int":"int"}}],"return":{"desc":{"int":"int"}}}}
        {"int":"char"}
        {"ptr":{"desc":{"int":"int"}}}
        {"record":"struct s@a.c"}
        {"ref":{"desc":{"int":"int"}}}
        {"void":true}
        -- root
        {"formal":0}
        {"global":"g"}
        {"return":true}
        -- access
        {"deref":true}
        {"field":"next"}
        {"index":{"v":3}}
        {"model_field":"__infer_backing_array"}
        -- term
        {"and":[{"v":1},{"int":"2"}]}
        {"app":["f",[{"v":1}]]}
        {"app_fn":[{"v":1},[{"v":2}]]}
        {"band":[{"v":1},{"int":"2"}]}
        {"bnot":{"v":1}}
        {"bor":[{"v":1},{"int":"2"}]}
        {"bxor":[{"v":1},{"int":"2"}]}
        {"div":[{"v":1},{"int":"2"}]}
        {"eq":[{"v":1},{"int":"2"}]}
        {"int":"-12"}
        {"le":[{"v":1},{"int":"2"}]}
        {"lin":{"k":"-1","terms":[["2",{"v":1}]]}}
        {"lt":[{"v":1},{"int":"2"}]}
        {"mul":[{"v":1},{"int":"2"}]}
        {"ne":[{"v":1},{"int":"2"}]}
        {"not":{"v":1}}
        {"or":[{"v":1},{"int":"2"}]}
        {"rem":[{"v":1},{"int":"2"}]}
        {"shl":[{"v":1},{"int":"2"}]}
        {"shr":[{"v":1},{"int":"2"}]}
        {"v":1}
        -- atom
        {"eq":[{"v":1},{"int":"0"}]}
        {"le":[{"v":1},{"int":"0"}]}
        {"lt":[{"v":1},{"int":"0"}]}
        {"ne":[{"v":1},{"int":"0"}]}
        -- disjunct_kind
        {"error":{"base_type":"NULLPTR_DEREFERENCE","invalid_access":{"access_location":{"file":"f.c","line":1},"invalidation":"null"},"issue_type":"NULLPTR_DEREFERENCE","location":{"file":"f.c","line":1}}}
        {"exception":true}
        {"exit":true}
        {"latent_invalid_access":{"access_location":{"file":"f.c","line":1},"invalidation":"null"}}
        {"ok":true}
        -- attribute
        {"allocated":"malloc"}
        {"invalid":"freed"}
        {"must_be_valid":true}
        {"written":true}
        -- bo_condition
        {"alloc_size":{"can_be_zero":true,"length":[{"int":"0"}]}}
        {"array_access":{"index":[{"int":"4"}],"length":[{"int":"4"}],"offset":[{"int":"0"}]}}
        {"integer_overflow":{"kind":"int","lhs":[{"int":"1"}],"op":"add","rhs":[{"int":"2"}]}}
        -- bound
        {"int":"-3"}
        {"length":{"root":{"formal":0}}}
        {"lin":{"k":"1","terms":[["2",{"value":{"root":{"formal":0}}}]]}}
        {"max":[{"int":"1"},{"int":"2"}]}
        {"min":[{"int":"1"},{"int":"2"}]}
        {"minf":true}
        {"mul":[{"int":"1"},{"int":"2"}]}
        {"offset":{"root":{"formal":0}}}
        {"pinf":true}
        {"value":{"root":{"formal":0}}}
        |}]


    let%expect_test "enums: every value, and an unknown value kept" =
      List.iter Cases.enums ~f:(fun (ty, values, unknown) ->
          F.printf "-- %s (unknown value reads back as %s)@\n" ty unknown ;
          List.iter values ~f:(check Cases.enum_readers ty) ) ;
      [%expect
        {|
        -- language (unknown value reads back as "x_future")
        "c"
        "cpp"
        -- proc_kind (unknown value reads back as "x_future")
        "constructor"
        "destructor"
        "function"
        "instance_method"
        "static_method"
        -- ref_kind (unknown value reads back as "x_future")
        "lvalue_ref"
        "rvalue_ref"
        "value"
        -- int_kind (unknown value reads back as "x_future")
        "char"
        "signed char"
        "unsigned char"
        "bool"
        "short"
        "unsigned short"
        "int"
        "unsigned int"
        "long"
        "unsigned long"
        "long long"
        "unsigned long long"
        -- invalidation (unknown value reads back as "x_future")
        "closed"
        "constant_address"
        "container_modified"
        "deleted"
        "deleted_array"
        "end_iterator"
        "freed"
        "null"
        "optional_empty"
        "out_of_scope"
        -- nullness (unknown value reads back as "x_future")
        "excluded"
        "pinned"
        "unconstrained"
        -- bo_arith (unknown value reads back as "x_future")
        "add"
        "mul"
        "sub"
        -- bo_cmp (unknown value reads back as "x_future")
        "eq"
        "ge"
        "gt"
        "le"
        "lt"
        "ne"
        |}]


    let%expect_test "the tags above are exactly the schema's" =
      let compare_with ty ~schema ~seen =
        let schema = String.Set.of_list schema and seen = String.Set.of_list seen in
        if String.Set.equal schema seen then F.printf "%s: %d tags@\n" ty (Set.length schema)
        else
          F.printf "%s: MISSING [%s], UNKNOWN [%s]@\n" ty
            (String.concat ~sep:" " (Set.to_list (Set.diff schema seen)))
            (String.concat ~sep:" " (Set.to_list (Set.diff seen schema)))
      in
      List.iter Cases.unions ~f:(fun (ty, cases) ->
          compare_with ty ~schema:(Schema.union_members ty)
            ~seen:(List.filter_map cases ~f:Cases.tag_of_union) ) ;
      List.iter Cases.enums ~f:(fun (ty, values, _) ->
          compare_with ty ~schema:(Schema.enum_values ty)
            ~seen:
              (List.map values ~f:(fun s -> Yojson.Safe.Util.to_string (Yojson.Safe.from_string s))) ) ;
      [%expect
        {|
        type_desc: 8 tags
        root: 3 tags
        access: 4 tags
        term: 21 tags
        atom: 4 tags
        disjunct_kind: 5 tags
        attribute: 4 tags
        bo_condition: 3 tags
        bound: 10 tags
        language: 2 tags
        proc_kind: 5 tags
        ref_kind: 3 tags
        int_kind: 12 tags
        invalidation: 10 tags
        nullness: 3 tags
        bo_arith: 3 tags
        bo_cmp: 6 tags
        |}]
  end )


let%test_module "the empty document" =
  ( module struct
    let%expect_test "every list empty: sections {}, no unexported member, which reads back as {}" =
      let empty =
        { J.format= "infer-summary-export"
        ; infer_version= "v"
        ; procedures= []
        ; sections= C.object_members []
        ; translation_units= []
        ; types= []
        ; unexported= C.Counts.to_list (C.Counts.create ())
        ; version= {J.major= 1; minor= 0} }
      in
      let text = C.jcs (S.string_of_export empty) in
      F.printf "%s@\nunexported read back: %d members@\n" text
        (List.length (S.export_of_string text).unexported) ;
      [%expect
        {|
        {"format":"infer-summary-export","infer_version":"v","procedures":[],"sections":{},"translation_units":[],"types":[],"version":{"major":1,"minor":0}}
        unexported read back: 0 members
        |}]
  end )


let%test_module "a fully populated document" =
  ( module struct
    (* one instance of every record of the schema, every optional field present and every list
       non-empty: the serialization has every object's members in name order *)
    let%expect_test "every record's members in name order" =
      let loc = {J.col= 2; file= "f.c"; line= 1} in
      let int_type =
        {J.const= true; desc= {C.empty_type_desc with int= Some `Int}; volatile= true}
      in
      let path =
        {J.root= {C.empty_root with formal= Some 0}; steps= [{C.empty_access with deref= true}]}
      in
      let v1 = {C.empty_term with v= Some 1} in
      let signature =
        { J.formals= [{J.name= "x"; ref_kind= Some `LvalueRef; type_= int_type}]
        ; ret= int_type
        ; variadic= true }
      in
      let call = {J.callee= "g"; location= loc; signature= Some signature} in
      let invalid_access =
        { J.access_location= loc
        ; address_value= Some 1
        ; calling_context= [call]
        ; invalidation= Some `Freed
        ; invalidation_location= Some loc }
      in
      let issue =
        { J.base_type= "USE_AFTER_FREE"
        ; calling_context= [call]
        ; invalid_access= Some invalid_access
        ; issue_type= "USE_AFTER_FREE"
        ; location= loc
        ; message= Some "m"
        ; trace= [{J.description= "d"; level= 0; location= loc}] }
      in
      let value =
        { J.id= 1
        ; nullness= Some `Pinned
        ; path= Some path
        ; post_attrs= [{C.empty_attribute with written= true}]
        ; post_edges= [({C.empty_access with deref= true}, 1)]
        ; post_only= true
        ; post_unknown= [{C.empty_access with field= Some "f"}]
        ; pre_attrs= [{C.empty_attribute with must_be_valid= true}]
        ; pre_edges= [({C.empty_access with deref= true}, 1)]
        ; rational= true
        ; type_= Some int_type }
      in
      let disjunct =
        { J.analysis_order= true
        ; kind= {C.empty_disjunct_kind with error= Some issue}
        ; omitted= [("edge", 1)]
        ; path_condition=
            { J.atoms= [{C.empty_atom with lt= Some (v1, {C.empty_term with int= Some "0"})}]
            ; int_kinds= [(v1, `Int)] }
        ; skipped_calls= [call]
        ; unknown_values= true
        ; values= [value] }
      in
      let bound = {C.empty_bound with int= Some "0"} in
      let obligation =
        { J.condition=
            { C.empty_bo_condition with
              array_access=
                Some {J.index= [bound]; last_included= true; length= [bound]; offset= [bound]} }
        ; guard= [(`Lt, [bound], [bound])]
        ; location= loc
        ; unknown_guard= true }
      in
      let procedure =
        { J.id= "f"
        ; indirect_calls=
            [{J.callee= path; location= loc; type_= {J.params= Some [int_type]; ret= Some int_type}}]
        ; kind= `InstanceMethod
        ; language= `Cpp
        ; loc
        ; member_name= Some "f"
        ; name= "C::f"
        ; record= Some "class C"
        ; signature
        ; summaries=
            { J.bufferoverrun= Some {J.obligations= [obligation]; omitted= [("symbol", 1)]}
            ; pulse=
                Some
                  { J.disjuncts= [disjunct]
                  ; may_have_dropped_disjuncts= true
                  ; omitted= [("value", 1)]
                  ; specializations=
                      [ { J.aliases= [[path; path]]
                        ; disjuncts= [disjunct]
                        ; dynamic_types= [(path, "class D")]
                        ; may_have_dropped_disjuncts= false } ] } }
        ; translation_unit= "f.cpp" }
      in
      let export =
        { J.format= "infer-summary-export"
        ; infer_version= "v"
        ; procedures= [procedure]
        ; sections=
            C.object_members
              [("pulse", {J.major= 1; minor= 0}); ("bufferoverrun", {J.major= 1; minor= 0})]
        ; translation_units=
            [ { J.file= "f.cpp"
              ; int_widths= Some (C.object_members [("int", 32); ("char", 8)])
              ; target= None } ]
        ; types=
            [ { J.c_name= Some "C"
              ; captures= [{J.by_ref= true; name= "x"; type_= int_type}]
              ; constructors= [signature]
              ; fields= [("x", int_type)]
              ; id= "class C"
              ; opaque= true
              ; supers= ["class B"]
              ; trivially_copyable= Some true } ]
        ; unexported= C.object_members [("signature", 1); ("block", 2)]
        ; version= {J.major= 1; minor= 0} }
      in
      let text = C.jcs (S.string_of_export export) in
      F.printf "members in name order: %b; inside the subset: %b; round trip: %b@\n"
        (keys_sorted (Yojson.Safe.from_string text))
        (Option.is_none (C.subset_violation text))
        (String.equal (C.jcs (S.string_of_export (S.export_of_string text))) text) ;
      [%expect {| members in name order: true; inside the subset: true; round trip: true |}]
  end )


let%test_module "int_kind of every Typ.ikind" =
  ( module struct
    (* a compiler-checked enumeration: [next] matches without a wildcard *)
    let next : Typ.ikind -> Typ.ikind option = function
      | IChar ->
          Some ISChar
      | ISChar ->
          Some IUChar
      | IUChar ->
          Some IBool
      | IBool ->
          Some IInt
      | IInt ->
          Some IUInt
      | IUInt ->
          Some IShort
      | IShort ->
          Some IUShort
      | IUShort ->
          Some ILong
      | ILong ->
          Some IULong
      | IULong ->
          Some ILongLong
      | ILongLong ->
          Some IULongLong
      | IULongLong ->
          Some I128
      | I128 ->
          Some IU128
      | IU128 ->
          None


    let%expect_test "each kind, or the reason it is not exported" =
      let rec all ik = ik :: Option.value_map (next ik) ~default:[] ~f:all in
      List.iter (all IChar) ~f:(fun ik ->
          let shown =
            match C.int_kind ik with
            | k ->
                S.string_of_int_kind k
            | exception C.Unexportable what ->
                "unexportable: " ^ what
          in
          F.printf "%s %s@\n" (Typ.ikind_to_string ik) shown ) ;
      [%expect
        {|
        char "char"
        signed char "signed char"
        unsigned char "unsigned char"
        _Bool "bool"
        int "int"
        unsigned int "unsigned int"
        short "short"
        unsigned short "unsigned short"
        long "long"
        unsigned long "unsigned long"
        long long "long long"
        unsigned long long "unsigned long long"
        __int128_t unexportable: int128
        __uint128_t unexportable: int128 |}]


    let%expect_test "a 128-bit integer type has no form: absent where it would appear, never raised"
        =
      let ctx =
        { C.tenv= None
        ; formals= []
        ; ret_type= StdTyp.void
        ; global_type= (fun _ -> None)
        ; register_record= Typ.Name.to_string }
      in
      let i128 = Typ.mk (Tint I128) and u128 = Typ.mk (Tint IU128) in
      let fn params = Typ.mk (Tfun (Some {params_type= params; return_type= StdTyp.int})) in
      List.iter
        [ ("__int128", i128)
        ; ("unsigned __int128", u128)
        ; ("__int128 *", Typ.mk_ptr i128)
        ; ( "const unsigned __int128 &"
          , Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference
              (Typ.mk ~quals:(Typ.mk_type_quals ~is_const:true ()) (Tint IU128)) )
        ; ("__int128[4]", Typ.mk_array ~length:(IntLit.of_int 4) i128)
        ; ("int (*)(__int128)", Typ.mk_ptr (fn [i128]))
        ; ("int (*)(int)", Typ.mk_ptr (fn [StdTyp.int])) ]
        ~f:(fun (label, t) ->
          F.printf "%-26s %s@\n" label
            (Option.value_map (C.type_expr ctx t) ~default:"(absent)" ~f:S.string_of_type_expr) ) ;
      let signature formals =
        let attrs =
          { (ProcAttributes.default (SourceFile.create "f.c") (Procname.from_string_c_fun "f")) with
            formals=
              List.map formals ~f:(fun (n, t) -> (Mangled.from_string n, t, Annot.Item.empty))
          ; ret_type= StdTyp.int }
        in
        Option.value_map (C.signature ctx attrs) ~default:"(none: unexported, signature)"
          ~f:S.string_of_signature
      in
      F.printf "f(int x)                   %s@\n" (signature [("x", StdTyp.int)]) ;
      F.printf "f(__int128 x)              %s@\n" (signature [("x", i128)]) ;
      F.printf "f(unsigned __int128 *p)    %s@\n" (signature [("p", Typ.mk_ptr u128)]) ;
      [%expect
        {|
        __int128                   (absent)
        unsigned __int128          (absent)
        __int128 *                 (absent)
        const unsigned __int128 &  (absent)
        __int128[4]                (absent)
        int (*)(__int128)          {"desc":{"ptr":{"desc":{"func":{"return":{"desc":{"int":"int"}}}}}}}
        int (*)(int)               {"desc":{"ptr":{"desc":{"func":{"params":[{"desc":{"int":"int"}}],"return":{"desc":{"int":"int"}}}}}}}
        f(int x)                   {"formals":[{"name":"x","ref_kind":"value","type":{"desc":{"int":"int"}}}],"return":{"desc":{"int":"int"}}}
        f(__int128 x)              (none: unexported, signature)
        f(unsigned __int128 *p)    (none: unexported, signature) |}]


    let%expect_test "array lengths within 2^53-1; a return-only 128-bit signature" =
      let ctx =
        { C.tenv= None
        ; formals= []
        ; ret_type= StdTyp.void
        ; global_type= (fun _ -> None)
        ; register_record= Typ.Name.to_string }
      in
      let uchar = Typ.mk (Tint IUChar) in
      let array length = Typ.mk_array ~length uchar in
      let show label t =
        F.printf "%-30s %s@\n" label
          (Option.value_map (C.type_expr ctx t) ~default:"(absent)" ~f:(fun t ->
               let s = S.string_of_type_expr t in
               if String.length s > 60 then Printf.sprintf "(%d bytes)" (String.length s) else s )
          )
      in
      show "unsigned char[2^53-1]" (array (IntLit.of_int 9007199254740991)) ;
      show "unsigned char[2^53]" (array (IntLit.of_int 9007199254740992)) ;
      show "unsigned char[2^64]" (array (IntLit.of_string "18446744073709551616")) ;
      show "unsigned char (*)[2^53]" (Typ.mk_ptr (array (IntLit.of_int 9007199254740992))) ;
      show "unsigned char[]" (Typ.mk_array uchar) ;
      let attrs =
        { (ProcAttributes.default (SourceFile.create "f.c") (Procname.from_string_c_fun "f")) with
          formals= []
        ; ret_type= Typ.mk (Tint I128) }
      in
      F.printf "__int128 f(void)               %s@\n"
        (Option.value_map (C.signature ctx attrs) ~default:"(none: unexported, signature)"
           ~f:S.string_of_signature ) ;
      [%expect
        {|
        unsigned char[2^53-1]          (86 bytes)
        unsigned char[2^53]            (absent)
        unsigned char[2^64]            (absent)
        unsigned char (*)[2^53]        (absent)
        unsigned char[]                {"desc":{"array":{"elem":{"desc":{"int":"unsigned char"}}}}}
        __int128 f(void)               (none: unexported, signature)
        |}]


    let%expect_test "nesting: the deepest written type of each shape, and one level more" =
      let ctx =
        { C.tenv= None
        ; formals= []
        ; ret_type= StdTyp.void
        ; global_type= (fun _ -> None)
        ; register_record= Typ.Name.to_string }
      in
      (* the deepest a text nests (no string in these texts holds a bracket) *)
      let depth text =
        String.fold text ~init:(0, 0) ~f:(fun (d, deepest) c ->
            match c with
            | '[' | '{' ->
                (d + 1, max deepest (d + 1))
            | ']' | '}' ->
                (d - 1, deepest)
            | _ ->
                (d, deepest) )
        |> snd
      in
      (* the deepest place a type sits in the file, as the schema nests it: a formal of a call of
         the calling context of an invalid access of an error disjunct of a specialization *)
      let in_deepest_context type_text =
        {|{"procedures":[{"summaries":{"pulse":{"specializations":[{"disjuncts":[{"kind":{"error":{"invalid_access":{"calling_context":[{"signature":{"formals":[{"type":|}
        ^ type_text ^ "}]}}]}}}}]}]}}}]}"
      in
      F.printf "context: %d containers (type_context_depth %d), budget %d@\n"
        (depth (in_deepest_context "0"))
        C.type_context_depth C.max_type_json_depth ;
      let rec nest k f t = if Int.equal k 0 then t else nest (k - 1) f (f t) in
      let fn params ret = Typ.mk (Tfun (Some {params_type= params; return_type= ret})) in
      let shapes =
        [ ("pointer", (fun t -> Typ.mk_ptr t), 246)
        ; ("array element", (fun t -> Typ.mk_array t), 164)
        ; ("function parameter", (fun t -> fn [t] StdTyp.void), 123)
        ; ("return type", (fun t -> fn [] t), 164) ]
      in
      List.iter shapes ~f:(fun (shape, wrap, deepest) ->
          List.iter
            [deepest; deepest + 1]
            ~f:(fun k ->
              match C.type_expr ctx (nest k wrap StdTyp.int) with
              | Some t ->
                  let text = S.string_of_type_expr t in
                  F.printf "%-18s x%d: depth %d, in the deepest context %d: %s@\n" shape k
                    (depth text)
                    (depth (in_deepest_context text))
                    (Option.value
                       (C.subset_violation (in_deepest_context text))
                       ~default:"inside the subset" )
              | None ->
                  F.printf "%-18s x%d: absent@\n" shape k ) ) ;
      (* the budget exactly: 245 pointers in an array (3 + 2 * 245 + 2 = 495 levels) *)
      ( match C.type_expr ctx (Typ.mk_array (nest 245 (fun t -> Typ.mk_ptr t) StdTyp.int)) with
      | Some t ->
          let text = S.string_of_type_expr t in
          F.printf "array of pointer x245: depth %d, in the deepest context %d: %s@\n" (depth text)
            (depth (in_deepest_context text))
            (Option.value
               (C.subset_violation (in_deepest_context text))
               ~default:"inside the subset" )
      | None ->
          F.printf "array of pointer x245: absent@\n" ) ;
      (* the first pointer chain over the budget, built by hand: what the bound keeps out *)
      let rec pointers k (t : J.type_expr) =
        if Int.equal k 0 then t
        else
          pointers (k - 1)
            {J.const= false; desc= {C.empty_type_desc with ptr= Some t}; volatile= false}
      in
      let over =
        S.string_of_type_expr
          (pointers 247
             {J.const= false; desc= {C.empty_type_desc with int= Some `Int}; volatile= false} )
      in
      F.printf "pointer x247 by hand: depth %d, in the deepest context: %s@\n" (depth over)
        (Option.value (C.subset_violation (in_deepest_context over)) ~default:"inside the subset") ;
      [%expect
        {|
        context: 17 containers (type_context_depth 17), budget 495
        pointer            x246: depth 494, in the deepest context 511: inside the subset
        pointer            x247: absent
        array element      x164: depth 494, in the deepest context 511: inside the subset
        array element      x165: absent
        function parameter x123: depth 494, in the deepest context 511: inside the subset
        function parameter x124: absent
        return type        x164: depth 494, in the deepest context 511: inside the subset
        return type        x165: absent
        array of pointer x245: depth 495, in the deepest context 512: inside the subset
        pointer x247 by hand: depth 496, in the deepest context: nesting deeper than 512
        |}]
  end )


let%test_module "ref_kind: a declared reference by its pointer kind, any other formal by value" =
  ( module struct
    let%expect_test "the formals of void A::f(A& l, const A& c, A&& r, A v, int n), and x" =
      let ctx =
        { C.tenv= None
        ; formals= []
        ; ret_type= StdTyp.void
        ; global_type= (fun _ -> None)
        ; register_record= Typ.Name.to_string }
      in
      let name =
        Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:false
          (QualifiedCppName.of_qual_string "A")
      in
      let a = Typ.mk_struct name
      and const_a = Typ.mk ~quals:(Typ.mk_type_quals ~is_const:true ()) (Tstruct name) in
      let lref t = Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference t
      and rref t = Typ.mk_ptr ~ptr_kind:Pk_rvalue_reference t in
      (* as the clang frontend records them: the class object passed by value [v] has the type of
         a reference to it and is not among the declared references; [x] is a declared reference
         whose type is not one *)
      let attrs =
        { (ProcAttributes.default
             (SourceFile.create "ref_kind.cpp")
             (Procname.from_string_c_fun "f") )
          with
          formals=
            List.map
              [ ("this", Typ.mk_ptr a)
              ; ("l", lref a)
              ; ("c", lref const_a)
              ; ("r", rref a)
              ; ("v", lref a)
              ; ("n", StdTyp.int)
              ; ("x", StdTyp.int) ]
              ~f:(fun (n, t) -> (Mangled.from_string n, t, Annot.Item.empty))
        ; reference_formals= [1; 2; 3; 6]
        ; ret_type= StdTyp.void }
      in
      ( match C.signature ctx attrs with
      | None ->
          F.printf "(none)@\n"
      | Some (signature : J.signature) ->
          List.iter signature.formals ~f:(fun {J.name; ref_kind; type_} ->
              F.printf "%-4s %-12s %s@\n" name
                (Option.value_map ref_kind ~default:"(absent)" ~f:S.string_of_ref_kind)
                (S.string_of_type_expr type_) ) ) ;
      [%expect
        {|
        this "value"      {"desc":{"ptr":{"desc":{"record":"class A"}}}}
        l    "lvalue_ref" {"desc":{"ref":{"desc":{"record":"class A"}}}}
        c    "lvalue_ref" {"desc":{"ref":{"const":true,"desc":{"record":"class A"}}}}
        r    "rvalue_ref" {"desc":{"ref":{"desc":{"record":"class A"}}}}
        v    "value"      {"desc":{"ref":{"desc":{"record":"class A"}}}}
        n    "value"      {"desc":{"int":"int"}}
        x    (absent)     {"desc":{"int":"int"}}
        |}]
  end )


let%test_module "field steps: only a field the static record itself declares (section 6.1)" =
  ( module struct
    let cpp name =
      Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:false
        (QualifiedCppName.of_qual_string name)


    let field cls name = Fieldname.make (cpp cls) name

    let ptr t = Typ.mk_ptr t

    (* the type environment as capture writes it: a record's fields include the fields of its bases,
       flattened in; [using] declarations and static members are not recorded *)
    let ctx =
      let tenv = Tenv.create () in
      let mk ?(supers = []) ?(methods = []) name fields =
        let fields = List.map fields ~f:(fun (cls, f, t) -> Struct.mk_field (field cls f) t) in
        ignore (Tenv.mk_struct tenv ~supers ~fields ~methods (cpp name))
      in
      let int_ptr = ptr StdTyp.int and long_ptr = ptr (Typ.mk (Tint ILong)) in
      (* struct Both : Left, Right, with Left::x an int* and Right::x a long* *)
      mk "Left" [("Left", "x", int_ptr)] ;
      mk "Right" [("Right", "x", long_ptr)] ;
      mk "Both" ~supers:[cpp "Left"; cpp "Right"] [("Left", "x", int_ptr); ("Right", "x", long_ptr)] ;
      (* struct ZDerived : ABase, both declaring y *)
      mk "ABase" [("ABase", "y", StdTyp.int)] ;
      mk "ZDerived"
        ~supers:[cpp "ABase"]
        [ ("ABase", "y", StdTyp.int)
        ; ("ZDerived", "y", Typ.mk (Tint IChar))
        ; ("ZDerived", "z", StdTyp.int) ] ;
      (* a non-virtual diamond: Diamond : Mid1, Mid2, both : Top *)
      mk "Top" [("Top", "t", StdTyp.int)] ;
      mk "Mid1" ~supers:[cpp "Top"] [("Top", "t", StdTyp.int)] ;
      mk "Mid2" ~supers:[cpp "Top"] [("Top", "t", StdTyp.int)] ;
      mk "Diamond" ~supers:[cpp "Mid1"; cpp "Mid2"] [("Top", "t", StdTyp.int)] ;
      (* struct A {int x;}; struct B : A {long x;}; struct C : B {using A::x;}: in C, [x] is A::x *)
      mk "A" [("A", "x", StdTyp.int)] ;
      mk "B" ~supers:[cpp "A"] [("A", "x", StdTyp.int); ("B", "x", Typ.mk (Tint ILong))] ;
      mk "C" ~supers:[cpp "B"] [("A", "x", StdTyp.int); ("B", "x", Typ.mk (Tint ILong))] ;
      (* struct S : ABase {static int y;}: in S, [y] is the static member *)
      mk "S" ~supers:[cpp "ABase"] [("ABase", "y", StdTyp.int)] ;
      (* struct M : ABase {int y();}: in M, [y] is the member function *)
      mk "M"
        ~supers:[cpp "ABase"]
        ~methods:[Procname.from_string_c_fun "M::y" |> Struct.mk_tenv_method]
        [("ABase", "y", StdTyp.int)] ;
      (* struct AU { union { int x; }; }, struct AS { struct { int y; }; }: capture names the
         anonymous members __anon_field_0; struct Real { int __anon_field_0; union { int w; }; } *)
      mk "AU::U" [("AU::U", "x", StdTyp.int)] ;
      mk "AU" [("AU", "__anon_field_0", Typ.mk_struct (cpp "AU::U"))] ;
      mk "AS::S" [("AS::S", "y", StdTyp.int)] ;
      mk "AS" [("AS", "__anon_field_0", Typ.mk_struct (cpp "AS::S"))] ;
      (* two block-local classes of one function, both named S: struct S { int x; } and, in an
         inner block, struct S : Outer { long x; }; capture merges them under one type name *)
      mk "Outer" [("Outer", "x", StdTyp.int)] ;
      mk "S"
        ~supers:[cpp "Outer"]
        [("Outer", "x", StdTyp.int); ("S", "x", StdTyp.int); ("S", "x", Typ.mk (Tint ILong))] ;
      mk "Real::U" [("Real::U", "w", StdTyp.int)] ;
      mk "Real"
        [ ("Real", "__anon_field_0", StdTyp.int)
        ; ("Real", "__anon_field_0", Typ.mk_struct (cpp "Real::U")) ] ;
      { C.tenv= Some tenv
      ; formals= []
      ; ret_type= StdTyp.void
      ; global_type= (fun _ -> None)
      ; register_record= Typ.Name.to_string }


    let at cls = Some (ptr (Typ.mk_struct (cpp cls)))

    let step label ~static fn =
      F.printf "%-44s %s@\n" label
        ( match C.field_step ctx ~static fn with
        | a ->
            S.string_of_access a
        | exception C.Unexportable_procedure why ->
            "procedure unexported: " ^ why )


    let%expect_test "steps" =
      step "Left::x at Left" ~static:(at "Left") (field "Left" "x") ;
      step "Left::x at Both (x in two bases)" ~static:(at "Both") (field "Left" "x") ;
      step "Right::x at Both (x in two bases)" ~static:(at "Both") (field "Right" "x") ;
      step "ABase::y at ZDerived (hidden)" ~static:(at "ZDerived") (field "ABase" "y") ;
      step "ZDerived::y at ZDerived" ~static:(at "ZDerived") (field "ZDerived" "y") ;
      step "Top::t at Mid1 (inherited)" ~static:(at "Mid1") (field "Top" "t") ;
      step "Top::t at Diamond (two Top subobjects)" ~static:(at "Diamond") (field "Top" "t") ;
      step "B::x at C (using A::x: x is A::x there)" ~static:(at "C") (field "B" "x") ;
      step "A::x at C (using A::x, not recorded)" ~static:(at "C") (field "A" "x") ;
      step "ABase::y at S (hidden by a static member)" ~static:(at "S") (field "ABase" "y") ;
      step "ABase::y at M (hidden by a member function)" ~static:(at "M") (field "ABase" "y") ;
      step "ZDerived::z at ABase (base to derived)" ~static:(at "ABase") (field "ZDerived" "z") ;
      step "Left::x, static type void*" ~static:(Some (ptr StdTyp.void)) (field "Left" "x") ;
      step "Left::x, static type unknown" ~static:None (field "Left" "x") ;
      step "Left::x at the record itself, not its address"
        ~static:(Some (Typ.mk_struct (cpp "Left")))
        (field "Left" "x") ;
      step "a model field, any static type" ~static:None (field "Left" "__infer_backing_array") ;
      step "AU's anonymous union" ~static:(at "AU") (field "AU" "__anon_field_0") ;
      step "AS's anonymous struct" ~static:(at "AS") (field "AS" "__anon_field_0") ;
      step "Real: a member spelled __anon_field_0" ~static:(at "Real")
        (field "Real" "__anon_field_0") ;
      step "S::x at S (two classes S, one x each)" ~static:(at "S") (field "S" "x") ;
      step "Outer::x at S" ~static:(at "S") (field "Outer" "x") ;
      [%expect
        {|
        Left::x at Left                              {"field":"x"}
        Left::x at Both (x in two bases)             procedure unexported: unresolved_field
        Right::x at Both (x in two bases)            procedure unexported: unresolved_field
        ABase::y at ZDerived (hidden)                procedure unexported: unresolved_field
        ZDerived::y at ZDerived                      {"field":"y"}
        Top::t at Mid1 (inherited)                   procedure unexported: unresolved_field
        Top::t at Diamond (two Top subobjects)       procedure unexported: unresolved_field
        B::x at C (using A::x: x is A::x there)      procedure unexported: unresolved_field
        A::x at C (using A::x, not recorded)         procedure unexported: unresolved_field
        ABase::y at S (hidden by a static member)    procedure unexported: unresolved_field
        ABase::y at M (hidden by a member function)  procedure unexported: unresolved_field
        ZDerived::z at ABase (base to derived)       procedure unexported: unresolved_field
        Left::x, static type void*                   procedure unexported: unresolved_field
        Left::x, static type unknown                 procedure unexported: unresolved_field
        Left::x at the record itself, not its address {"field":"x"}
        a model field, any static type               {"model_field":"__infer_backing_array"}
        AU's anonymous union                         procedure unexported: unresolved_field
        AS's anonymous struct                        procedure unexported: unresolved_field
        Real: a member spelled __anon_field_0        procedure unexported: unresolved_field
        S::x at S (two classes S, one x each)        procedure unexported: unresolved_field
        Outer::x at S                                procedure unexported: unresolved_field
        |}]


    let%expect_test "the static type of a field step: only for the record's own fields" =
      let ty cls f =
        match C.step_type ctx (at cls) {C.empty_access with field= Some f} with
        | Some t ->
            F.asprintf "%a" (Typ.pp_full Pp.text) t
        | None ->
            "no type"
      in
      List.iter
        [ ("Left", "x")
        ; ("Both", "x")
        ; ("ZDerived", "y")
        ; ("ABase", "y")
        ; ("Mid1", "t")
        ; ("C", "x")
        ; ("S", "x") ]
        ~f:(fun (cls, f) -> F.printf "%s at %s: %s@\n" f cls (ty cls f)) ;
      [%expect
        {|
        x at Left: int**
        x at Both: no type
        y at ZDerived: char*
        y at ABase: int*
        t at Mid1: no type
        x at C: no type
        x at S: no type
        |}]


    let%expect_test "own fields: declared by the record itself, sorted by name" =
      List.iter ["Both"; "Left"; "ZDerived"; "C"] ~f:(fun cls ->
          F.printf "%s: [%s]@\n" cls
            (String.concat ~sep:" "
               (List.map
                  (C.own_fields ctx (cpp cls))
                  ~f:(fun (f : Struct.field) -> Fieldname.to_string f.name) ) ) ) ;
      [%expect
        {|
        Both: []
        Left: [x]
        ZDerived: [y z]
        C: []
        |}]
  end )
