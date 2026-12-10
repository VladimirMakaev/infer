(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging
module SedlexingEncoding = Sedlexing.Latin1

exception LexingError of Textual.Location.t * string

type lexbuf = Sedlexing.lexbuf

module Lexbuf = struct
  include Sedlexing
  include SedlexingEncoding
end

let lex_error (lexbuf : Sedlexing.lexbuf) =
  let pos, _ = Sedlexing.lexing_positions lexbuf in
  let line = pos.Lexing.pos_lnum in
  let col = pos.Lexing.pos_cnum - pos.Lexing.pos_bol in
  let token = SedlexingEncoding.lexeme lexbuf in
  raise (LexingError (Textual.Location.known ~line ~col, token))


(* The location annotations the printer writes at the end of each construct ([@[line:col]],
   [@line], [@?], and in a macro expansion [@[line:col@macro_line]] and [@line@macro_line]; see
   [Textual.Location.pp_optional]) produce no token. Each one is recorded
   against the line of the .sil file it ends, for [TextualParser] to hand to the source file. *)
let annotations : Textual.Location.t IInt.Hash.t = IInt.Hash.create 64

let record_annotation (lexbuf : Sedlexing.lexbuf) location =
  let pos, _ = Sedlexing.lexing_positions lexbuf in
  IInt.Hash.replace annotations pos.Lexing.pos_lnum location


let annotation_numbers lexeme =
  String.filter lexeme ~f:(fun c -> Char.is_digit c || Char.equal c ':')
  |> String.split ~on:':' |> List.map ~f:Int.of_string


(* [@[line:col@macro_line]] or [@line@macro_line]: the location of a construct in a macro expansion
   and the line SIL records for the expansion, which is [-1] when clang gives none; with
   [@[line:col@index:macro_line]] or [@line@index:macro_line], the expansion is in the file
   [index] of the module's [.macro_files] *)
let macro_annotation_numbers lexeme =
  String.chop_prefix_if_exists lexeme ~prefix:"@"
  |> String.filter ~f:(fun c ->
      Char.is_digit c || Char.equal c ':' || Char.equal c '@' || Char.equal c '-' )
  |> String.split_on_chars ~on:[':'; '@']
  |> List.map ~f:Int.of_string


let textual_keywords =
  TextualMenhir.
    [ ("declare", DECLARE)
    ; ("define", DEFINE)
    ; ("else", ELSE)
    ; ("extends", EXTENDS)
    ; ("equals", EQUALS)
    ; ("false", FALSE)
    ; ("float", FLOAT)
    ; ("global", GLOBAL)
    ; ("if", IF)
    ; ("int", INT)
    ; ("jmp", JMP)
    ; ("load", LOAD)
    ; ("local", LOCALKEYWORD)
    ; ("null", NULL)
    ; ("prune", PRUNE)
    ; ("ret", RET)
    ; ("store", STORE)
    ; ("then", THEN)
    ; ("throw", THROW)
    ; ("true", TRUE)
    ; ("type", TYPE)
    ; ("unreachable", UNREACHABLE)
    ; ("void", VOID) ]


let keywords_of_list l = Map.of_alist_exn (module String) l

let digit = [%sedlex.regexp? '0' .. '9']

let digits = [%sedlex.regexp? Plus digit]

let hexdigit = [%sedlex.regexp? digit | 'a' .. 'f' | 'A' .. 'F']

let lower = [%sedlex.regexp? 'a' .. 'z']

let upper = [%sedlex.regexp? 'A' .. 'Z']

let letter = [%sedlex.regexp? lower | upper]

let ident =
  [%sedlex.regexp? (letter | Chars "_$"), Star (letter | digit | Chars "_$" | "::" | ":::")]


(* a name that is not a plain identifier, written between backquotes: `~Foo`, `operator!=` *)
let quoted = [%sedlex.regexp? '`', Plus (Compl ('`' | '\n')), '`']

let any_ident = [%sedlex.regexp? ident | quoted]

(* the name inside a possibly quoted identifier *)
let unquote s =
  let s = String.strip s in
  if String.length s >= 2 && Char.equal s.[0] '`' then String.sub s ~pos:1 ~len:(String.length s - 2)
  else s


(* [prefix.name(] or [name(], where either part may be quoted and so contain dots or parens *)
let split_proc_token lexeme =
  let lexeme = String.rstrip lexeme |> String.chop_suffix_exn ~suffix:"(" in
  let n = String.length lexeme in
  let rec dot_outside_quotes i in_quote =
    if i >= n then None
    else
      match lexeme.[i] with
      | '`' ->
          dot_outside_quotes (i + 1) (not in_quote)
      | '.' when not in_quote ->
          Some i
      | _ ->
          dot_outside_quotes (i + 1) in_quote
  in
  match dot_outside_quotes 0 false with
  | Some i ->
      (Some (unquote (String.prefix lexeme i)), unquote (String.drop_prefix lexeme (i + 1)))
  | None ->
      (None, unquote lexeme)


let binary_numeral_prefix = [%sedlex.regexp? "0", Chars "bB"]

let hex_numeral_prefix = [%sedlex.regexp? "0", Chars "xX"]

let numeral_prefix = [%sedlex.regexp? binary_numeral_prefix | hex_numeral_prefix]

let numeral_digit = [%sedlex.regexp? hexdigit | '_']

let sign = [%sedlex.regexp? Chars "-+"]

let unsigned_integer_literal =
  [%sedlex.regexp?
    (numeral_prefix, Plus numeral_digit | digit, Star numeral_digit), Opt (Chars "lL")]


let integer_literal = [%sedlex.regexp? Opt '-', unsigned_integer_literal]

let exponent_part = [%sedlex.regexp? Chars "eE", Opt sign, digits]

let floating_point_literal =
  [%sedlex.regexp? Opt sign, (digits, ".", Opt digits, Opt exponent_part | digits, exponent_part)]


let blanks = [%sedlex.regexp? Star white_space]

let unescape_string s =
  let len = String.length s in
  let buf = Buffer.create len in
  let rec loop i =
    if i >= len then Buffer.contents buf
    else if Char.equal s.[i] '\\' && i + 1 < len then (
      let c, skip =
        match s.[i + 1] with
        | '\\' ->
            ('\\', 2)
        | '"' ->
            ('"', 2)
        | 'n' ->
            ('\n', 2)
        | 'r' ->
            ('\r', 2)
        | 't' ->
            ('\t', 2)
        | 'b' ->
            ('\b', 2)
        | '0' .. '9' when i + 3 < len -> (
          match int_of_string_opt (String.sub s ~pos:(i + 1) ~len:3) with
          | Some code when code < 256 ->
              (Char.of_int_exn code, 4)
          | _ ->
              ('\\', 1) )
        | _ ->
            ('\\', 1)
      in
      Buffer.add_char buf c ;
      loop (i + skip) )
    else (
      Buffer.add_char buf s.[i] ;
      loop (i + 1) )
  in
  loop 0


(* Where the lexer is in a run of attributes [.name] or [.name = "v", ...]. [name (] is read as one
   token, the name of a procedure and its opening parenthesis, but an attribute without values can
   be followed by a type that is printed with a parenthesis, an array of pointers or a function
   type: in an attribute name, [name (] is read as the name, then the parenthesis. *)
type attribute_context =
  | Outside
  | Name  (** the next token is the name of an attribute *)
  | After_name
  | Values

type context =
  { mutable lexbuf: Sedlexing.lexbuf option  (** the buffer this context belongs to *)
  ; mutable attribute: attribute_context
  ; mutable previous: TextualMenhir.token option
  ; mutable pending: TextualMenhir.token option
        (** a token read in one lexeme with the previous one, to be returned next *) }

let next_attribute_context ctx (token : TextualMenhir.token) =
  let open TextualMenhir in
  match (ctx.attribute, token) with
  | Name, _ ->
      After_name
  | After_name, EQ ->
      Values
  | (After_name | Values), DOT ->
      Name
  | Values, (STRING _ | COMMA) ->
      Values
  | _, DOT -> (
    (* an attribute starts where a type or a declaration may be annotated *)
    match ctx.previous with
    | Some (COLON | LPAREN | PROC_AND_LPAREN _ | COMMA | LABRACKET | STAR) ->
        Name
    | _ ->
        Outside )
  | _ ->
      Outside


let is_attribute_name ctx = match ctx.attribute with Name -> true | _ -> false

let build_mainlex keywords =
  let ctx = {lexbuf= None; attribute= Outside; previous= None; pending= None} in
  let rec mainlex (lexbuf : Sedlexing.lexbuf) =
    let open TextualMenhir in
    match%sedlex lexbuf with
    | Plus white_space ->
        mainlex lexbuf
    | "//", Star (Compl (Chars "\r\n")) ->
        mainlex lexbuf
    | "/*" ->
        comment lexbuf
    | "@[", Plus digit, ":", Plus digit, "@", Opt "-", Plus digit, "]" ->
        ( match macro_annotation_numbers (SedlexingEncoding.lexeme lexbuf) with
        | [line; col; macro_line] ->
            record_annotation lexbuf
              (Textual.Location.Macro {line; col; macro_file= None; macro_line})
        | _ ->
            () ) ;
        mainlex lexbuf
    | "@[", Plus digit, ":", Plus digit, "@", Plus digit, ":", Opt "-", Plus digit, "]" ->
        ( match macro_annotation_numbers (SedlexingEncoding.lexeme lexbuf) with
        | [line; col; index; macro_line] ->
            record_annotation lexbuf
              (Textual.Location.Macro {line; col; macro_file= Some index; macro_line})
        | _ ->
            () ) ;
        mainlex lexbuf
    | "@", Plus digit, "@", Opt "-", Plus digit ->
        ( match macro_annotation_numbers (SedlexingEncoding.lexeme lexbuf) with
        | [line; macro_line] ->
            record_annotation lexbuf
              (Textual.Location.Macro {line; col= -1; macro_file= None; macro_line})
        | _ ->
            () ) ;
        mainlex lexbuf
    | "@", Plus digit, "@", Plus digit, ":", Opt "-", Plus digit ->
        ( match macro_annotation_numbers (SedlexingEncoding.lexeme lexbuf) with
        | [line; index; macro_line] ->
            record_annotation lexbuf
              (Textual.Location.Macro {line; col= -1; macro_file= Some index; macro_line})
        | _ ->
            () ) ;
        mainlex lexbuf
    | "@[", Plus digit, ":", Plus digit, "]" ->
        ( match annotation_numbers (SedlexingEncoding.lexeme lexbuf) with
        | [line; col] ->
            record_annotation lexbuf (Textual.Location.known ~line ~col)
        | _ ->
            () ) ;
        mainlex lexbuf
    | "@", Plus digit ->
        ( match annotation_numbers (SedlexingEncoding.lexeme lexbuf) with
        | [line] ->
            record_annotation lexbuf (Textual.Location.known ~line ~col:(-1))
        | _ ->
            () ) ;
        mainlex lexbuf
    | "@?" ->
        record_annotation lexbuf Textual.Location.Unknown ;
        mainlex lexbuf
    | "&" ->
        AMPERSAND
    | "&&" ->
        AND
    | "->" ->
        ARROW
    | "<-" ->
        ASSIGN
    | "<-", unsigned_integer_literal -> (
        (* [X<-1]: the angle bracket of C++ template arguments, then a negative integer, not the
           [<-] of a store, which is always written with a blank after it *)
        let i = String.subo ~pos:1 (Lexbuf.lexeme lexbuf) in
        match Z.of_string i with
        | i ->
            ctx.pending <- Some (INTEGER i) ;
            LABRACKET
        | exception Invalid_argument _ ->
            lex_error lexbuf )
    | ":" ->
        COLON
    | "," ->
        COMMA
    | "." ->
        DOT
    | "..." ->
        ELLIPSIS
    | "=" ->
        EQ
    | "<" ->
        LABRACKET
    | "{" ->
        LBRACKET
    | "(" ->
        LPAREN
    | "[" ->
        LSBRACKET
    | "!" ->
        NOT
    | "||" ->
        OR
    | ">" ->
        RABRACKET
    | "}" ->
        RBRACKET
    | ")" ->
        RPAREN
    | "]" ->
        RSBRACKET
    | ";" ->
        SEMICOLON
    | "*" ->
        STAR
    | "?" ->
        QUESTION
    | ".handlers " ->
        HANDLERS
    | floating_point_literal -> (
        let f = Lexbuf.lexeme lexbuf in
        match float_of_string_opt f with Some f -> FLOATINGPOINT f | None -> lex_error lexbuf )
    | integer_literal -> (
        let i = Lexbuf.lexeme lexbuf in
        match Z.of_string i with i -> INTEGER i | exception Invalid_argument _ -> lex_error lexbuf )
    | "n", integer_literal -> (
        let lexeme = Lexbuf.lexeme lexbuf in
        let i = String.subo ~pos:1 lexeme in
        match int_of_string_opt i with Some i -> LOCAL i | None -> lex_error lexbuf )
    | "#", ident ->
        let lexeme = Lexbuf.lexeme lexbuf in
        LABEL (String.subo ~pos:1 lexeme)
    | "fun", blanks, "(" ->
        FUN
    | "(", blanks, "fun", blanks, "_", blanks, "->", blanks, "_", blanks, ")" ->
        FUNTYPE
    | ("?" | any_ident), blanks, ".", blanks, any_ident, blanks, "(" -> (
      match split_proc_token (Lexbuf.lexeme lexbuf) with
      | _ when is_attribute_name ctx ->
          (* two attributes without values, [.a .b (]: read the first name alone *)
          Sedlexing.rollback lexbuf ;
          attribute_name lexbuf
      | (Some _ as prefix), id ->
          PROC_AND_LPAREN (prefix, id)
      | None, _ ->
          L.die InternalError "unexpected lexing error" )
    | ident, blanks, "(" -> (
        let lexeme = Lexbuf.lexeme lexbuf in
        match String.split_on_chars lexeme ~on:['('] with
        | [_; _] when is_attribute_name ctx ->
            (* read the name alone, and the parenthesis as the start of the next token *)
            Sedlexing.rollback lexbuf ;
            attribute_name lexbuf
        | [id; _] when String.equal (String.strip id) "if" ->
            IF_AND_LPAREN
        | [id; _] ->
            PROC_AND_LPAREN (None, String.strip id)
        | _ ->
            L.die InternalError "unexpected lexing error" )
    | quoted, blanks, "(" ->
        PROC_AND_LPAREN (None, snd (split_proc_token (Lexbuf.lexeme lexbuf)))
    | "_" ->
        WILDCARD
    | ident ->
        let lexeme = Lexbuf.lexeme lexbuf in
        Option.value ~default:(IDENT lexeme) (Map.find keywords lexeme)
    | quoted ->
        IDENT (unquote (Lexbuf.lexeme lexbuf))
    | '"', Star (Compl ('"' | '\\') | '\\', any), '"', "(" ->
        (* an annotation with parameters, ["Name"(]: the parenthesis follows the string with no
           blank, which tells it from an attribute value followed by a type that starts with a
           parenthesis *)
        let lexeme = Lexbuf.lexeme lexbuf in
        let raw = String.sub ~pos:1 ~len:(String.length lexeme - 3) lexeme in
        STRING_AND_LPAREN (unescape_string raw)
    | '"', Star (Compl ('"' | '\\') | '\\', any), '"' ->
        (* a string literal may contain escape sequences such as backslash-quote *)
        let lexeme = Lexbuf.lexeme lexbuf in
        let raw = String.sub ~pos:1 ~len:(String.length lexeme - 2) lexeme in
        STRING (unescape_string raw)
    | eof ->
        EOF
    | any ->
        lex_error lexbuf
    | _ ->
        assert false
  and attribute_name (lexbuf : Sedlexing.lexbuf) =
    let open TextualMenhir in
    match%sedlex lexbuf with
    | ident ->
        let lexeme = Lexbuf.lexeme lexbuf in
        Option.value ~default:(IDENT lexeme) (Map.find keywords lexeme)
    | _ ->
        lex_error lexbuf
  and comment (lexbuf : Sedlexing.lexbuf) =
    match%sedlex lexbuf with
    | "*/" ->
        mainlex lexbuf
    | any ->
        comment lexbuf
    | eof ->
        lex_error lexbuf (* FIXME give more informative error message *)
    | _ ->
        assert false
  in
  fun lexbuf ->
    ( match ctx.lexbuf with
    | Some buf when phys_equal buf lexbuf ->
        ()
    | _ ->
        ctx.lexbuf <- Some lexbuf ;
        ctx.attribute <- Outside ;
        ctx.previous <- None ;
        ctx.pending <- None ) ;
    let token =
      match ctx.pending with
      | Some token ->
          ctx.pending <- None ;
          token
      | None ->
          mainlex lexbuf
    in
    ctx.attribute <- next_attribute_context ctx token ;
    ctx.previous <- Some token ;
    token


let textual_mainlex = build_mainlex @@ keywords_of_list textual_keywords
