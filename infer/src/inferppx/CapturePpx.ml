(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open Ppxlib
module B = Ast_builder.Default

let ( = ), ( <> ), ( < ), ( > ), ( <= ), ( >= ) = Int.(( = ), ( <> ), ( < ), ( > ), ( <= ), ( >= ))

(** [[@@deriving capture]]: the capture schema written as attributes on the IR types.

    The deriver is purely syntactic and works on one declaration group at a time: it reads no file
    and knows nothing about other modules. A field of type [M.t] compiles to calls into [M]'s field
    contract ([M.capture_encode_field], [M.capture_decode_req], ...), so [M] decides whether it is
    an enum, a message or an interned reference. Every check that needs more than one declaration
    lives in [CaptureProtoGen]. *)

(** {1 Attributes} *)

let pb_ld =
  Attribute.declare "pb" Attribute.Context.label_declaration
    Ast_pattern.(single_expr_payload (eint __))
    Fn.id


let pb_cd =
  Attribute.declare "pb" Attribute.Context.constructor_declaration
    Ast_pattern.(single_expr_payload (eint __))
    Fn.id


let derived_ld =
  Attribute.declare "pb.derived" Attribute.Context.label_declaration
    Ast_pattern.(single_expr_payload __)
    Fn.id


(** a member renamed within the major: [[@pb.was "old name"]] *)
let was_ld =
  Attribute.declare "pb.was" Attribute.Context.label_declaration
    Ast_pattern.(single_expr_payload (estring __))
    Fn.id


let was_cd =
  Attribute.declare "pb.was" Attribute.Context.constructor_declaration
    Ast_pattern.(single_expr_payload (estring __))
    Fn.id


let tuple_cd =
  Attribute.declare "pb.tuple" Attribute.Context.constructor_declaration
    Ast_pattern.(alt_option (single_expr_payload __) (pstr nil))
    Fn.id


let tuple_td =
  Attribute.declare "pb.tuple" Attribute.Context.type_declaration
    Ast_pattern.(alt_option (single_expr_payload __) (pstr nil))
    Fn.id


let interned_td =
  Attribute.declare "pb.interned" Attribute.Context.type_declaration
    Ast_pattern.(single_expr_payload (estring __))
    Fn.id


(** a container type is an option or a list alias, and has no option or list-of-options contract.
    [[@@pb.container]] says so where the deriver cannot see it: on an alias of a container (in the
    [.ml] and the [.mli]) and on an abstract type of a signature *)
let container_td =
  Attribute.declare "pb.container" Attribute.Context.type_declaration Ast_pattern.(pstr nil) ()


let name_td =
  Attribute.declare "pb.name" Attribute.Context.type_declaration
    Ast_pattern.(single_expr_payload (estring __))
    Fn.id


(** {1 Errors: local only} *)

exception Error of Location.t * string

let error ~loc fmt = Printf.ksprintf (fun s -> raise (Error (loc, s))) fmt

(** {1 Names} *)

let suffix name = if String.equal name "t" then "" else "_" ^ name

let contract = function
  | `Ef ->
      "encode_field"
  | `Eo ->
      "encode_opt"
  | `El ->
      "encode_list"
  | `Eol ->
      "encode_opt_list"
  | `Ec ->
      "encode_case"
  | `Dr ->
      "decode_req"
  | `Do ->
      "decode_opt"
  | `Dl ->
      "decode_list"
  | `Dol ->
      "decode_opt_list"
  | `Dc ->
      "decode_case"
  | `Desc ->
      "descriptor"


let all_contract = [`Ef; `Eo; `El; `Eol; `Ec; `Dr; `Do; `Dl; `Dol; `Dc]

let local_name what tname = "capture_" ^ what ^ suffix tname

let builtin = function
  | "bool" ->
      Some "CBool"
  | "int" ->
      Some "CInt"
  | "int64" ->
      Some "CInt64"
  | "string" ->
      Some "CString"
  | "float" ->
      Some "CFloat"
  | _ ->
      None


(** the type a use site refers to: [None] module = this module *)
type target = {modpath: longident option; tname: string}

let target_of_lid ~loc lid =
  match lid with
  | Lident n -> (
    match builtin n with
    | Some m ->
        {modpath= Some (Ldot (Lident "CaptureWire", m)); tname= "t"}
    | None ->
        {modpath= None; tname= n} )
  | Ldot (Lident "Int64", "t") ->
      {modpath= Some (Ldot (Lident "CaptureWire", "CInt64")); tname= "t"}
  | Ldot (Lident "String", "t") ->
      {modpath= Some (Ldot (Lident "CaptureWire", "CString")); tname= "t"}
  | Ldot (m, n) ->
      let rec has_apply = function
        | Lident _ ->
            false
        | Ldot (m, _) ->
            has_apply m
        | Lapply _ ->
            true
      in
      if has_apply m then error ~loc "capture: functor application in a type" ;
      {modpath= Some m; tname= n}
  | Lapply _ ->
      error ~loc "capture: functor application in a type"


let fn_lid {modpath; tname} what =
  let n = local_name what tname in
  match modpath with None -> Lident n | Some m -> Ldot (m, n)


let fn ~loc t what = B.pexp_ident ~loc {txt= fn_lid t (contract what); loc}

let cw ~loc path = B.pexp_ident ~loc {txt= Longident.parse ("CaptureWire." ^ path); loc}

let evar ~loc n = B.evar ~loc n

let pvar ~loc n = B.pvar ~loc n

let eint ~loc n = B.eint ~loc n

let estr ~loc s = B.estring ~loc s

(** {1 Use-site types} *)

type card = Req | Opt | List | OptList | Arr

let rec classify ty : card * target =
  let loc = ty.ptyp_loc in
  match ty.ptyp_desc with
  | Ptyp_constr ({txt= Lident "option"}, [a]) -> (
    match classify a with
    | Req, t ->
        (Opt, t)
    | _ ->
        error ~loc "capture: option of option or of a list: name the inner type" )
  | Ptyp_constr ({txt= Lident "list"}, [a]) -> (
    match classify a with
    | Req, t ->
        (List, t)
    | Opt, t ->
        (OptList, t)
    | _ ->
        error ~loc "capture: list of lists: name the inner type" )
  | Ptyp_constr ({txt= Lident "array"}, [a]) -> (
    match classify a with
    | Req, t ->
        (Arr, t)
    | _ ->
        error ~loc "capture: array of options or lists: name the element type" )
  | Ptyp_constr ({txt; _}, []) ->
      (Req, target_of_lid ~loc txt)
  | Ptyp_constr (_, _ :: _) ->
      error ~loc "capture: type parameters are not supported: write a hand codec"
  | Ptyp_tuple _ ->
      error ~loc "capture: anonymous tuple: name it with a [@@pb.tuple] alias"
  | _ ->
      error ~loc "capture: unsupported type: write a hand codec"


let card_desc ~loc = function
  | Req ->
      [%expr CaptureWire.Desc.Req]
  | Arr ->
      [%expr CaptureWire.Desc.List]
  | Opt ->
      [%expr CaptureWire.Desc.Opt]
  | List ->
      [%expr CaptureWire.Desc.List]
  | OptList ->
      [%expr CaptureWire.Desc.OptList]


(** [enc_stmt e n v ty]: write field [n] of type [ty] holding [v] *)
let enc_stmt ~loc ty n v =
  let e = evar ~loc "_cw_e" in
  let n = eint ~loc n in
  match classify ty with
  | Req, t ->
      [%expr [%e fn ~loc t `Ef] [%e e] [%e n] [%e v]]
  | Opt, t ->
      [%expr [%e fn ~loc t `Eo] [%e e] [%e n] [%e v]]
  | List, t ->
      [%expr [%e fn ~loc t `El] [%e e] [%e n] [%e v]]
  | OptList, t ->
      [%expr [%e fn ~loc t `Eol] [%e e] [%e n] [%e v]]
  | Arr, t ->
      [%expr [%e fn ~loc t `El] [%e e] [%e n] (Array.to_list [%e v])]


let dec_expr ~loc ty n =
  let d = evar ~loc "_cw_d" in
  let n = eint ~loc n in
  match classify ty with
  | Req, t ->
      [%expr [%e fn ~loc t `Dr] [%e d] [%e n]]
  | Opt, t ->
      [%expr [%e fn ~loc t `Do] [%e d] [%e n]]
  | List, t ->
      [%expr [%e fn ~loc t `Dl] [%e d] [%e n]]
  | OptList, t ->
      [%expr [%e fn ~loc t `Dol] [%e d] [%e n]]
  | Arr, t ->
      [%expr Array.of_list ([%e fn ~loc t `Dl] [%e d] [%e n])]


(** a oneof member holding a value of type [ty] *)
let enc_case_stmt ~loc ty n v =
  let e = evar ~loc "_cw_e" in
  let n = eint ~loc n in
  match classify ty with
  | Req, t ->
      [%expr [%e fn ~loc t `Ec] [%e e] [%e n] [%e v]]
  | Opt, t ->
      [%expr CaptureWire.Wrap.enc_case_opt [%e fn ~loc t `Eo] [%e e] [%e n] [%e v]]
  | List, t ->
      [%expr CaptureWire.Wrap.enc_case_list [%e fn ~loc t `El] [%e e] [%e n] [%e v]]
  | OptList, t ->
      [%expr CaptureWire.Wrap.enc_case_list [%e fn ~loc t `Eol] [%e e] [%e n] [%e v]]
  | Arr, t ->
      [%expr CaptureWire.Wrap.enc_case_list [%e fn ~loc t `El] [%e e] [%e n] (Array.to_list [%e v])]


let dec_case_expr ~loc ty =
  let d = evar ~loc "_cw_d" in
  match classify ty with
  | Req, t ->
      [%expr [%e fn ~loc t `Dc] [%e d]]
  | Opt, t ->
      [%expr CaptureWire.Wrap.dec_case_opt [%e fn ~loc t `Do] [%e d]]
  | List, t ->
      [%expr CaptureWire.Wrap.dec_case_list [%e fn ~loc t `Dl] [%e d]]
  | OptList, t ->
      [%expr CaptureWire.Wrap.dec_case_list [%e fn ~loc t `Dol] [%e d]]
  | Arr, t ->
      [%expr Array.of_list (CaptureWire.Wrap.dec_case_list [%e fn ~loc t `Dl] [%e d])]


(** the descriptor of the type a use site refers to *)
let desc_of_ty ~loc ty =
  let card, t = classify ty in
  (card, [%expr lazy (Lazy.force [%e fn ~loc t `Desc])])


(** {1 Declarations} *)

type field =
  { fname: string
  ; floc: location
  ; number: int option
  ; ty: core_type
  ; derived: expression option
  ; was: string option  (** [[@pb.was]] *) }

type payload =
  | Nullary
  | Single of core_type
  | Tuple of core_type list * string list
  | Inline of field list

type ctor = {cname: string; cloc: location; cnumber: int; payload: payload; cwas: string option}

type shape =
  | Record of field list
  | Enum of (string * int * string option) list  (** constructor, number, [[@pb.was]] *)
  | Variant of ctor list
  | TupleAlias of core_type list * string list
  | Alias of core_type  (** [type a = M.t] *)
  | ContainerAlias of core_type  (** [type a = M.t [@@pb.container]], [M.t] a container *)
  | OptAlias of core_type  (** [type a = M.t option] *)
  | ListAlias of core_type  (** [type a = M.t list] *)

let tuple_names ~loc n = function
  | None ->
      List.init n ~f:(fun i -> Printf.sprintf "f%d" (i + 1))
  | Some e ->
      let rec names e =
        match e.pexp_desc with
        | Pexp_construct ({txt= Lident "[]"}, None) ->
            []
        | Pexp_construct ({txt= Lident "::"}, Some {pexp_desc= Pexp_tuple [hd; tl]}) -> (
          match hd.pexp_desc with
          | Pexp_constant (Pconst_string (s, _, _)) ->
              s :: names tl
          | _ ->
              error ~loc "capture: [@pb.tuple] takes a list of string literals" )
        | _ ->
            error ~loc "capture: [@pb.tuple] takes a list of string literals"
      in
      let l = names e in
      if List.length l <> n then
        error ~loc "capture: [@pb.tuple] names %d components, not %d" (List.length l) n ;
      l


(* protobuf field numbers: 1 .. 2^29 - 1, without the reserved 19000 .. 19999 *)
let valid_number n = n >= 1 && n <= (1 lsl 29) - 1 && not (n >= 19000 && n <= 19999)

let check_numbers ~loc what numbers =
  let sorted = List.sort numbers ~compare:Int.compare in
  let rec dup = function
    | a :: (b :: _ as tl) ->
        if a = b then error ~loc "capture: %s: number %d used twice" what a else dup tl
    | _ ->
        ()
  in
  dup sorted


let field_of_ld (ld : label_declaration) =
  let loc = ld.pld_loc in
  let number = Attribute.get pb_ld ld in
  let derived = Attribute.get derived_ld ld in
  ( match (number, derived) with
  | None, None ->
      error ~loc "capture: field %s needs exactly one of [@pb N] or [@pb.derived e]" ld.pld_name.txt
  | Some _, Some _ ->
      error ~loc "capture: field %s has both [@pb N] and [@pb.derived e]" ld.pld_name.txt
  | Some n, None when not (valid_number n) ->
      error ~loc
        "capture: field %s: number %d is not a valid field number (1 .. 2^29-1, not 19000 .. 19999)"
        ld.pld_name.txt n
  | _ ->
      () ) ;
  {fname= ld.pld_name.txt; floc= loc; number; ty= ld.pld_type; derived; was= Attribute.get was_ld ld}


let fields_of ~loc what lds =
  let fields = List.map lds ~f:field_of_ld in
  check_numbers ~loc what (List.filter_map fields ~f:(fun f -> f.number)) ;
  (* a derived expression may read stored fields only *)
  let derived_names =
    List.filter_map fields ~f:(fun f -> Option.map f.derived ~f:(fun _ -> f.fname))
  in
  List.iter fields ~f:(fun f ->
      Option.iter f.derived ~f:(fun e ->
          let free =
            object
              inherit [string list] Ast_traverse.fold as super

              method! expression e acc =
                match e.pexp_desc with
                | Pexp_ident {txt= Lident n} ->
                    n :: acc
                | _ ->
                    super#expression e acc
            end
          in
          let used = free#expression e [] in
          List.iter used ~f:(fun n ->
              if List.mem derived_names n ~equal:String.equal then
                error ~loc:f.floc "capture: [@pb.derived] of %s reads derived field %s" f.fname n ) ) ) ;
  fields


let shape_of_td (td : type_declaration) =
  let loc = td.ptype_loc in
  let what = td.ptype_name.txt in
  if not (List.is_empty td.ptype_params) then
    error ~loc "capture: %s has type parameters: write a hand codec" what ;
  match td.ptype_kind with
  | Ptype_record lds ->
      Record (fields_of ~loc what lds)
  | Ptype_variant cds ->
      let nullary cd =
        match cd.pcd_args with Pcstr_tuple [] -> Option.is_none cd.pcd_res | _ -> false
      in
      let number cd =
        match Attribute.get pb_cd cd with
        | Some n ->
            n
        | None ->
            error ~loc:cd.pcd_loc "capture: constructor %s needs [@pb N]" cd.pcd_name.txt
      in
      if List.exists cds ~f:(fun cd -> Option.is_some cd.pcd_res) then
        error ~loc "capture: %s is a GADT: write a hand codec" what ;
      if List.for_all cds ~f:nullary then (
        let values =
          List.map cds ~f:(fun cd -> (cd.pcd_name.txt, number cd, Attribute.get was_cd cd))
        in
        check_numbers ~loc what (List.map values ~f:(fun (_, n, _) -> n)) ;
        if List.count values ~f:(fun (_, n, _) -> n = 0) <> 1 then
          error ~loc "capture: enum %s needs exactly one value numbered 0" what ;
        if List.exists values ~f:(fun (_, n, _) -> n < 0) then
          error ~loc "capture: enum %s has a negative value" what ;
        Enum values )
      else
        let ctors =
          List.map cds ~f:(fun cd ->
              let n = number cd in
              if not (valid_number n) then
                error ~loc:cd.pcd_loc
                  "capture: case %s: number %d is not a valid field number (1 .. 2^29-1, not 19000 \
                   .. 19999)"
                  cd.pcd_name.txt n ;
              let payload =
                match cd.pcd_args with
                | Pcstr_tuple [] ->
                    Nullary
                | Pcstr_tuple [ty] ->
                    Single ty
                | Pcstr_tuple tys -> (
                  match Attribute.get tuple_cd cd with
                  | Some names ->
                      Tuple (tys, tuple_names ~loc:cd.pcd_loc (List.length tys) names)
                  | None ->
                      error ~loc:cd.pcd_loc "capture: tuple payload of %s needs [@pb.tuple]"
                        cd.pcd_name.txt )
                | Pcstr_record lds ->
                    let fields = fields_of ~loc:cd.pcd_loc cd.pcd_name.txt lds in
                    if List.exists fields ~f:(fun f -> Option.is_some f.derived) then
                      error ~loc:cd.pcd_loc "capture: [@pb.derived] in an inline record" ;
                    Inline fields
              in
              { cname= cd.pcd_name.txt
              ; cloc= cd.pcd_loc
              ; cnumber= n
              ; payload
              ; cwas= Attribute.get was_cd cd } )
        in
        check_numbers ~loc what (List.map ctors ~f:(fun c -> c.cnumber)) ;
        Variant ctors
  | Ptype_abstract -> (
    match td.ptype_manifest with
    | None ->
        error ~loc "capture: %s is abstract: write a hand codec" what
    | Some ({ptyp_desc= Ptyp_tuple tys} as ty) -> (
      match Attribute.get tuple_td td with
      | Some names ->
          TupleAlias (tys, tuple_names ~loc:ty.ptyp_loc (List.length tys) names)
      | None ->
          error ~loc "capture: tuple alias %s needs [@@pb.tuple]" what )
    | Some ty -> (
      match (classify ty, Attribute.get container_td td) with
      | (Req, _), None ->
          Alias ty
      | (Req, _), Some () ->
          ContainerAlias ty
      | (Opt, _), None ->
          OptAlias ty
      | (List, _), None ->
          ListAlias ty
      | ((Opt | List), _), Some () ->
          error ~loc
            "capture: %s is an option or a list alias, a container already: drop [@@pb.container]"
            what
      | ((OptList | Arr), _), _ ->
          error ~loc "capture: alias %s: name the element type" what ) )
  | Ptype_open ->
      error ~loc "capture: open types are not supported"


(** {1 Code generation} *)

let camel s =
  String.split s ~on:'_' |> List.map ~f:String.capitalize |> String.concat
  |> String.substr_replace_all ~pattern:"'" ~with_:"Prime"


let proto_name ~path (td : type_declaration) =
  match Attribute.get name_td td with
  | Some n ->
      n
  | None ->
      let base = String.concat (List.map path ~f:camel) in
      if String.equal td.ptype_name.txt "t" then base else base ^ camel td.ptype_name.txt


let pos_string (loc : location) =
  Printf.sprintf "%s:%d" loc.loc_start.pos_fname loc.loc_start.pos_lnum


let fvar name = "_cw_f_" ^ name

let seq ~loc stmts =
  match List.rev stmts with
  | [] ->
      [%expr ()]
  | last :: rest ->
      List.fold rest ~init:last ~f:(fun acc s -> B.pexp_sequence ~loc s acc)


let stored fields =
  List.filter_map fields ~f:(fun f -> Option.map f.number ~f:(fun n -> (n, f)))
  |> List.sort ~compare:(fun (a, _) (b, _) -> Int.compare a b)


(** statements writing [fields] (bound to [_cw_f_<name>]), highest number first *)
let enc_fields ~loc fields =
  List.rev_map (stored fields) ~f:(fun (n, f) -> enc_stmt ~loc f.ty n (evar ~loc (fvar f.fname)))
  |> seq ~loc


let record_pat ~loc ?ctor fields =
  let p =
    B.ppat_record ~loc
      (List.map fields ~f:(fun f -> ({txt= Lident f.fname; loc}, pvar ~loc (fvar f.fname))))
      Closed
  in
  match ctor with None -> p | Some c -> B.ppat_construct ~loc {txt= Lident c; loc} (Some p)


(** [let _cw_f_a = <decode a> in ... in k], ascending numbers, then the derived fields *)
let dec_fields ~loc fields k =
  let st = stored fields in
  let derived = List.filter fields ~f:(fun f -> Option.is_some f.derived) in
  let with_derived =
    List.fold_right derived ~init:k ~f:(fun f acc ->
        let e = Option.value_exn f.derived in
        let scope =
          List.fold_right st ~init:e ~f:(fun (_, s) acc ->
              [%expr
                let[@ocaml.warning "-26"] [%p pvar ~loc s.fname] = [%e evar ~loc (fvar s.fname)] in
                [%e acc]] )
        in
        [%expr
          let [%p pvar ~loc (fvar f.fname)] = [%e scope] in
          [%e acc]] )
  in
  List.fold_right st ~init:with_derived ~f:(fun (n, f) acc ->
      [%expr
        let [%p pvar ~loc (fvar f.fname)] = [%e dec_expr ~loc f.ty n] in
        [%e acc]] )


let record_exp ~loc fields =
  B.pexp_record ~loc
    (List.map fields ~f:(fun f -> ({txt= Lident f.fname; loc}, evar ~loc (fvar f.fname))))
    None


let comp_fields tys =
  List.mapi tys ~f:(fun i ty ->
      { fname= Printf.sprintf "c%d" (i + 1)
      ; floc= ty.ptyp_loc
      ; number= Some (i + 1)
      ; ty
      ; derived= None
      ; was= None } )


(** inline nested message, written in place *)
let enc_inline_msg ~loc n body =
  [%expr
    let _cw_m = CaptureWire.Enc.written _cw_e in
    [%e body] ;
    CaptureWire.Enc.varint _cw_e (CaptureWire.Enc.written _cw_e - _cw_m) ;
    CaptureWire.Enc.key _cw_e [%e eint ~loc n] CaptureWire.wt_len]


let tname_core ~loc name = B.ptyp_constr ~loc {txt= Lident name; loc} []

let enc_body ~loc ~name shape =
  match shape with
  | Record fields ->
      [%expr
        fun _cw_e ([%p record_pat ~loc fields] : [%t tname_core ~loc name]) ->
          [%e enc_fields ~loc fields]]
  | TupleAlias (tys, _) ->
      let fields = comp_fields tys in
      let pat = B.ppat_tuple ~loc (List.map fields ~f:(fun f -> pvar ~loc (fvar f.fname))) in
      [%expr fun _cw_e [%p pat] -> [%e enc_fields ~loc fields]]
  | Variant ctors ->
      let cases =
        List.map ctors ~f:(fun c ->
            let lid = {txt= Lident c.cname; loc} in
            match c.payload with
            | Nullary ->
                B.case ~lhs:(B.ppat_construct ~loc lid None) ~guard:None
                  ~rhs:
                    [%expr
                      CaptureWire.CBool.capture_encode_case _cw_e [%e eint ~loc c.cnumber] true]
            | Single ty ->
                B.case
                  ~lhs:(B.ppat_construct ~loc lid (Some (pvar ~loc "_cw_v")))
                  ~guard:None
                  ~rhs:(enc_case_stmt ~loc ty c.cnumber (evar ~loc "_cw_v"))
            | Tuple (tys, _) ->
                let fields = comp_fields tys in
                let pat =
                  B.ppat_tuple ~loc (List.map fields ~f:(fun f -> pvar ~loc (fvar f.fname)))
                in
                B.case
                  ~lhs:(B.ppat_construct ~loc lid (Some pat))
                  ~guard:None
                  ~rhs:(enc_inline_msg ~loc c.cnumber (enc_fields ~loc fields))
            | Inline fields ->
                B.case
                  ~lhs:(record_pat ~loc ~ctor:c.cname fields)
                  ~guard:None
                  ~rhs:(enc_inline_msg ~loc c.cnumber (enc_fields ~loc fields)) )
      in
      [%expr
        fun _cw_e (_cw_x : [%t tname_core ~loc name]) -> [%e B.pexp_match ~loc [%expr _cw_x] cases]]
  | Enum _ | Alias _ | ContainerAlias _ | OptAlias _ | ListAlias _ ->
      assert false


let dec_body ~loc ~name ~pname shape =
  match shape with
  | Record fields ->
      [%expr
        fun _cw_d ->
          [%e
            dec_fields ~loc fields [%expr ([%e record_exp ~loc fields] : [%t tname_core ~loc name])]]]
  | TupleAlias (tys, _) ->
      let fields = comp_fields tys in
      let tup = B.pexp_tuple ~loc (List.map fields ~f:(fun f -> evar ~loc (fvar f.fname))) in
      [%expr fun _cw_d -> [%e dec_fields ~loc fields tup]]
  | Variant ctors ->
      let cases =
        List.map ctors ~f:(fun c ->
            let lid = {txt= Lident c.cname; loc} in
            let rhs =
              match c.payload with
              | Nullary ->
                  [%expr
                    if not (CaptureWire.CBool.capture_decode_case _cw_d) then
                      CaptureWire.Dec.noncanonical _cw_d [%e eint ~loc c.cnumber]
                        "nullary case written false" ;
                    [%e B.pexp_construct ~loc lid None]]
              | Single ty ->
                  B.pexp_construct ~loc lid (Some (dec_case_expr ~loc ty))
              | Tuple (tys, _) ->
                  let fields = comp_fields tys in
                  let tup =
                    B.pexp_tuple ~loc (List.map fields ~f:(fun f -> evar ~loc (fvar f.fname)))
                  in
                  [%expr
                    CaptureWire.Msg.dec_case
                      (fun _cw_d ->
                        [%e dec_fields ~loc fields (B.pexp_construct ~loc lid (Some tup))] )
                      _cw_d]
              | Inline fields ->
                  [%expr
                    CaptureWire.Msg.dec_case
                      (fun _cw_d ->
                        [%e
                          dec_fields ~loc fields
                            (B.pexp_construct ~loc lid (Some (record_exp ~loc fields)))] )
                      _cw_d]
            in
            B.case ~lhs:(B.pint ~loc c.cnumber) ~guard:None ~rhs )
        @ [ B.case ~lhs:(pvar ~loc "_cw_n") ~guard:None
              ~rhs:[%expr CaptureWire.Dec.no_case _cw_d [%e estr ~loc pname] _cw_n] ]
      in
      [%expr
        fun _cw_d ->
          ( [%e
              B.pexp_match ~loc [%expr CaptureWire.Dec.case_number _cw_d [%e estr ~loc pname]] cases]
            : [%t tname_core ~loc name] )]
  | Enum _ | Alias _ | ContainerAlias _ | OptAlias _ | ListAlias _ ->
      assert false


(** the operations a container type does not have: an option of it, a list of options of it *)
let invalid_contract = [`Eo; `Eol; `Do; `Dol]

let is_valid ~container what = not (container && List.mem invalid_contract what ~equal:Poly.equal)

(** the field contract of [name], as (function name, expression) bindings; a container omits the
    operations it does not have *)
let contract_bindings ~loc ~name ~interned shape =
  let n what = local_name (contract what) name in
  let body_e = evar ~loc (local_name "encode_body" name) in
  let body_d = evar ~loc (local_name "decode_body" name) in
  let self what = evar ~loc (n what) in
  let fun3 body = [%expr fun _cw_e _cw_n _cw_v -> [%e body]] in
  let fun2 body = [%expr fun _cw_d _cw_n -> [%e body]] in
  let fun1 body = [%expr fun _cw_d -> [%e body]] in
  let enc3 f = fun3 [%expr [%e f] _cw_e _cw_n _cw_v] in
  let dec2 f = fun2 [%expr [%e f] _cw_d _cw_n] in
  let dec1 f = fun1 [%expr [%e f] _cw_d] in
  let forward ~container ty =
    let _, t = classify ty in
    List.filter_map all_contract ~f:(fun what ->
        if not (is_valid ~container what) then None
        else
          let f = fn ~loc t what in
          let e =
            match what with
            | `Ef | `Eo | `El | `Eol | `Ec ->
                enc3 f
            | `Dr | `Do | `Dl | `Dol ->
                dec2 f
            | `Dc | `Desc ->
                dec1 f
          in
          Some (what, e) )
  in
  match shape with
  | Record _ | Variant _ | TupleAlias _ -> (
    match interned with
    | Some _ ->
        let tbl = evar ~loc (local_name "table" name) in
        [ (`Ef, enc3 [%expr CaptureWire.Interned.enc_field [%e tbl]])
        ; (`Eo, enc3 [%expr CaptureWire.Interned.enc_opt [%e tbl]])
        ; (`El, enc3 [%expr CaptureWire.Interned.enc_list [%e tbl]])
        ; (`Eol, enc3 [%expr CaptureWire.Interned.enc_opt_list [%e tbl]])
        ; (`Ec, enc3 [%expr CaptureWire.Interned.enc_case [%e tbl]])
        ; (`Dr, dec2 [%expr CaptureWire.Interned.dec_req [%e tbl]])
        ; (`Do, dec2 [%expr CaptureWire.Interned.dec_opt [%e tbl]])
        ; (`Dl, dec2 [%expr CaptureWire.Interned.dec_list [%e tbl]])
        ; (`Dol, dec2 [%expr CaptureWire.Interned.dec_opt_list [%e tbl]])
        ; (`Dc, dec1 [%expr CaptureWire.Interned.dec_case [%e tbl]]) ]
    | None ->
        [ (`Ef, enc3 [%expr CaptureWire.Msg.enc_field [%e body_e]])
        ; (`Eo, enc3 [%expr CaptureWire.Msg.enc_opt [%e body_e]])
        ; (`El, enc3 [%expr CaptureWire.Msg.enc_list [%e body_e]])
        ; (`Eol, enc3 [%expr CaptureWire.Wrap.enc_opt_list [%e self `Eo]])
        ; (`Ec, enc3 [%expr CaptureWire.Msg.enc_field [%e body_e]])
        ; (`Dr, dec2 [%expr CaptureWire.Msg.dec_req [%e body_d]])
        ; (`Do, dec2 [%expr CaptureWire.Msg.dec_opt [%e body_d]])
        ; (`Dl, dec2 [%expr CaptureWire.Msg.dec_list [%e body_d]])
        ; (`Dol, dec2 [%expr CaptureWire.Wrap.dec_opt_list [%e self `Do]])
        ; (`Dc, dec1 [%expr CaptureWire.Msg.dec_case [%e body_d]]) ] )
  | Enum values ->
      let code = evar ~loc (local_name "code" name) in
      let of_code = evar ~loc (local_name "of_code" name) in
      let default, _, _ = List.find_exn values ~f:(fun (_, v, _) -> v = 0) in
      let default = B.pexp_construct ~loc {txt= Lident default; loc} None in
      [ (`Ef, enc3 [%expr CaptureWire.Enum.enc_field [%e code]])
      ; (`Eo, enc3 [%expr CaptureWire.Enum.enc_opt [%e code]])
      ; (`El, enc3 [%expr CaptureWire.Enum.enc_list [%e code]])
      ; (`Eol, enc3 [%expr CaptureWire.Wrap.enc_opt_list [%e self `Eo]])
      ; (`Ec, enc3 [%expr CaptureWire.Enum.enc_case [%e code]])
      ; (`Dr, dec2 [%expr CaptureWire.Enum.dec_req [%e of_code] [%e default]])
      ; (`Do, dec2 [%expr CaptureWire.Enum.dec_opt [%e of_code]])
      ; (`Dl, dec2 [%expr CaptureWire.Enum.dec_list [%e of_code]])
      ; (`Dol, dec2 [%expr CaptureWire.Wrap.dec_opt_list [%e self `Do]])
      ; (`Dc, dec1 [%expr CaptureWire.Enum.dec_case [%e of_code]]) ]
  | Alias ty ->
      forward ~container:false ty
  | ContainerAlias ty ->
      forward ~container:true ty
  | OptAlias ty ->
      let _, t = classify ty in
      [ (`Ef, enc3 (fn ~loc t `Eo))
      ; (`El, enc3 (fn ~loc t `Eol))
      ; (`Ec, enc3 [%expr CaptureWire.Wrap.enc_case_opt [%e fn ~loc t `Eo]])
      ; (`Dr, dec2 (fn ~loc t `Do))
      ; (`Dl, dec2 (fn ~loc t `Dol))
      ; (`Dc, dec1 [%expr CaptureWire.Wrap.dec_case_opt [%e fn ~loc t `Do]]) ]
  | ListAlias ty ->
      let _, t = classify ty in
      [ (`Ef, enc3 (fn ~loc t `El))
      ; ( `El
        , enc3
            [%expr CaptureWire.Msg.enc_list (fun _cw_e _cw_v -> [%e fn ~loc t `El] _cw_e 1 _cw_v)]
        )
      ; (`Ec, enc3 [%expr CaptureWire.Wrap.enc_case_list [%e fn ~loc t `El]])
      ; (`Dr, dec2 (fn ~loc t `Dl))
      ; (`Dl, dec2 [%expr CaptureWire.Msg.dec_list (fun _cw_d -> [%e fn ~loc t `Dl] _cw_d 1)])
      ; (`Dc, dec1 [%expr CaptureWire.Wrap.dec_case_list [%e fn ~loc t `Dl]]) ]


let fields_desc ~loc fields =
  B.elist ~loc
    (List.map fields ~f:(fun f ->
         let card, ty = desc_of_ty ~loc f.ty in
         let number = Option.value f.number ~default:0 in
         let derived = B.ebool ~loc (Option.is_some f.derived) in
         [%expr
           { CaptureWire.Desc.fname= [%e estr ~loc f.fname]
           ; number= [%e eint ~loc number]
           ; card= [%e card_desc ~loc card]
           ; ty= [%e ty]
           ; derived= [%e derived] }] ) )


let renamed_e ~loc renamed =
  B.elist ~loc (List.map renamed ~f:(fun (n, w) -> [%expr [%e estr ~loc n], [%e estr ~loc w]]))


let renamed_of_fields fields =
  List.filter_map fields ~f:(fun f -> Option.map f.was ~f:(fun w -> (f.fname, w)))


let message_desc ~loc ~pname ~pos ~id ~renamed ?(oneof = false) fields_e =
  [%expr
    { CaptureWire.Desc.name= [%e estr ~loc pname]
    ; pos= [%e estr ~loc pos]
    ; id= [%e estr ~loc id]
    ; renamed= [%e renamed_e ~loc renamed]
    ; kind= CaptureWire.Desc.Message {fields= [%e fields_e]; oneof= [%e B.ebool ~loc oneof]} }]


(** the type of a contract function of type [t] *)
let contract_type ~loc t = function
  | `Ef | `Ec ->
      [%type: CaptureWire.Enc.t -> int -> [%t t] -> unit]
  | `Eo ->
      [%type: CaptureWire.Enc.t -> int -> [%t t] option -> unit]
  | `El ->
      [%type: CaptureWire.Enc.t -> int -> [%t t] list -> unit]
  | `Eol ->
      [%type: CaptureWire.Enc.t -> int -> [%t t] option list -> unit]
  | `Dr ->
      [%type: CaptureWire.Dec.t -> int -> [%t t]]
  | `Do ->
      [%type: CaptureWire.Dec.t -> int -> [%t t] option]
  | `Dl ->
      [%type: CaptureWire.Dec.t -> int -> [%t t] list]
  | `Dol ->
      [%type: CaptureWire.Dec.t -> int -> [%t t] option list]
  | `Dc ->
      [%type: CaptureWire.Dec.t -> [%t t]]
  | `Desc ->
      [%type: CaptureWire.Desc.t Lazy.t]


let descriptor ~loc ~pname ~pos ~id ~interned shape =
  let msg ?(renamed = []) fields_e oneof =
    message_desc ~loc ~pname ~pos ~id:("message " ^ id) ~renamed ~oneof fields_e
  in
  let body =
    match shape with
    | Record fields ->
        msg ~renamed:(renamed_of_fields fields) (fields_desc ~loc fields) false
    | TupleAlias (tys, names) ->
        let fields = List.map2_exn (comp_fields tys) names ~f:(fun f n -> {f with fname= n}) in
        msg (fields_desc ~loc fields) false
    | Variant ctors ->
        let members =
          List.map ctors ~f:(fun c ->
              let sub = pname ^ camel c.cname in
              (* the payload message of a case has its own position, so that two cases whose names
                 give one proto name are told apart by CaptureProtoGen *)
              let cpos = Printf.sprintf "%s (%s)" pos c.cname in
              let cid = Printf.sprintf "message %s(%s)" id c.cname in
              let ty =
                match c.payload with
                | Nullary ->
                    [%expr CaptureWire.CBool.capture_descriptor]
                | Single ty -> (
                  match classify ty with
                  | Req, t ->
                      [%expr lazy (Lazy.force [%e fn ~loc t `Desc])]
                  | _ ->
                      let w =
                        {fname= "v"; floc= loc; number= Some 1; ty; derived= None; was= None}
                      in
                      [%expr
                        lazy
                          [%e
                            message_desc ~loc ~pname:sub ~pos:cpos ~id:cid ~renamed:[]
                              (fields_desc ~loc [w])]] )
                | Tuple (tys, names) ->
                    let fields =
                      List.map2_exn (comp_fields tys) names ~f:(fun f n -> {f with fname= n})
                    in
                    [%expr
                      lazy
                        [%e
                          message_desc ~loc ~pname:sub ~pos:cpos ~id:cid ~renamed:[]
                            (fields_desc ~loc fields)]]
                | Inline fields ->
                    [%expr
                      lazy
                        [%e
                          message_desc ~loc ~pname:sub ~pos:cpos ~id:cid
                            ~renamed:(renamed_of_fields fields) (fields_desc ~loc fields)]]
              in
              [%expr
                { CaptureWire.Desc.fname= [%e estr ~loc (String.uncapitalize c.cname)]
                ; number= [%e eint ~loc c.cnumber]
                ; card= CaptureWire.Desc.Case
                ; ty= [%e ty]
                ; derived= false }] )
        in
        let renamed =
          List.filter_map ctors ~f:(fun c ->
              Option.map c.cwas ~f:(fun w -> (String.uncapitalize c.cname, String.uncapitalize w)) )
        in
        msg ~renamed (B.elist ~loc members) true
    | Enum values ->
        let vs =
          B.elist ~loc
            (List.map values ~f:(fun (c, v, _) -> [%expr [%e estr ~loc c], [%e eint ~loc v]]))
        in
        let renamed =
          List.filter_map values ~f:(fun (c, _, w) -> Option.map w ~f:(fun w -> (c, w)))
        in
        [%expr
          { CaptureWire.Desc.name= [%e estr ~loc pname]
          ; pos= [%e estr ~loc pos]
          ; id= [%e estr ~loc ("enum " ^ id)]
          ; renamed= [%e renamed_e ~loc renamed]
          ; kind= CaptureWire.Desc.Enum [%e vs] }]
    | Alias ty | ContainerAlias ty | OptAlias ty | ListAlias ty ->
        let _, t = classify ty in
        let ctor =
          match shape with
          | Alias _ | ContainerAlias _ ->
              [%expr fun x -> CaptureWire.Desc.Alias x]
          | OptAlias _ ->
              [%expr fun x -> CaptureWire.Desc.OptAlias x]
          | _ ->
              [%expr fun x -> CaptureWire.Desc.ListAlias x]
        in
        [%expr
          { CaptureWire.Desc.name= [%e estr ~loc pname]
          ; pos= [%e estr ~loc pos]
          ; id= [%e estr ~loc ("alias " ^ id)]
          ; renamed= []
          ; kind= [%e ctor] (lazy (Lazy.force [%e fn ~loc t `Desc])) }]
  in
  match interned with
  | Some table ->
      [%expr
        lazy
          { CaptureWire.Desc.name= [%e estr ~loc pname]
          ; pos= [%e estr ~loc pos]
          ; id= [%e estr ~loc ("interned " ^ id)]
          ; renamed= []
          ; kind= CaptureWire.Desc.Interned {table= [%e estr ~loc table]; entry= lazy [%e body]} }]
  | None ->
      [%expr lazy [%e body]]


let vb ~loc name e = B.value_binding ~loc ~pat:(pvar ~loc name) ~expr:e

let is_container = function OptAlias _ | ListAlias _ | ContainerAlias _ -> true | _ -> false

(** a unit value telling whether the type is a container, so that an abstract type in a signature
    must say so with [[@@pb.container]] (or the module does not match its signature), and so that an
    alias must say so exactly when its target is one (or it refers to a witness that is not there)
*)
let container_witness ~container name =
  (if container then "capture_is_container" else "capture_not_container") ^ suffix name


let witness_of_target ~loc ~container {modpath; tname} =
  let n = container_witness ~container tname in
  B.pexp_ident ~loc {txt= (match modpath with None -> Lident n | Some m -> Ldot (m, n)); loc}


let str_type_decl ~ctxt (rec_flag, tds) =
  let loc = Expansion_context.Deriver.derived_item_loc ctxt in
  let path =
    let cp = Expansion_context.Deriver.code_path ctxt in
    Code_path.main_module_name cp :: Code_path.submodule_path cp
  in
  try
    let decls =
      List.map tds ~f:(fun td ->
          let shape = shape_of_td td in
          let interned = Attribute.get interned_td td in
          ( match (interned, shape) with
          | Some _, (Enum _ | Alias _ | ContainerAlias _ | OptAlias _ | ListAlias _) ->
              error ~loc:td.ptype_loc "capture: only a record or a variant can be interned"
          | _ ->
              () ) ;
          (td, shape, interned) )
    in
    let recursive =
      match really_recursive rec_flag tds with Recursive -> true | Nonrecursive -> false
    in
    let tables =
      List.filter_map decls ~f:(fun (td, _, interned) ->
          Option.map interned ~f:(fun table ->
              let name = td.ptype_name.txt in
              [%stri
                let [%p pvar ~loc (local_name "table" name)] :
                    [%t tname_core ~loc name] CaptureWire.Table.t =
                  CaptureWire.Table.create [%e estr ~loc table]] ) )
    in
    let bodies =
      List.concat_map decls ~f:(fun (td, shape, _) ->
          let name = td.ptype_name.txt in
          let pname = proto_name ~path td in
          match shape with
          | Record _ | Variant _ | TupleAlias _ ->
              [ vb ~loc (local_name "encode_body" name) (enc_body ~loc ~name shape)
              ; vb ~loc (local_name "decode_body" name) (dec_body ~loc ~name ~pname shape) ]
          | Enum values ->
              let code_cases =
                List.map values ~f:(fun (c, v, _) ->
                    B.case
                      ~lhs:(B.ppat_construct ~loc {txt= Lident c; loc} None)
                      ~guard:None ~rhs:(eint ~loc v) )
              in
              let of_code_cases =
                List.map values ~f:(fun (c, v, _) ->
                    B.case ~lhs:(B.pint ~loc v) ~guard:None
                      ~rhs:(B.pexp_construct ~loc {txt= Lident c; loc} None) )
                @ [ B.case ~lhs:(pvar ~loc "_cw_n") ~guard:None
                      ~rhs:[%expr CaptureWire.Dec.bad_enum _cw_d [%e estr ~loc pname] _cw_n] ]
              in
              [ vb ~loc (local_name "code" name)
                  [%expr
                    fun (_cw_x : [%t tname_core ~loc name]) ->
                      [%e B.pexp_match ~loc [%expr _cw_x] code_cases]]
              ; vb ~loc (local_name "of_code" name)
                  [%expr
                    fun _cw_d _cw_c ->
                      ( [%e B.pexp_match ~loc [%expr _cw_c] of_code_cases]
                        : [%t tname_core ~loc name] )] ]
          | Alias _ | ContainerAlias _ | OptAlias _ | ListAlias _ ->
              [] )
    in
    let inline_attr = B.attribute ~loc ~name:{txt= "inline"; loc} ~payload:(PStr []) in
    (* inlined: the field and case pairs, on every hot path; the option and list wrappers are
       called, so that every use site does not carry a copy *)
    let hot = function `Ef | `Dr | `Ec | `Dc -> true | _ -> false in
    let contracts_of (td, shape, interned) =
      let name = td.ptype_name.txt in
      List.map (contract_bindings ~loc ~name ~interned shape) ~f:(fun (what, e) ->
          let b = vb ~loc (local_name (contract what) name) e in
          if hot what then {b with pvb_attributes= [inline_attr]} else b )
    in
    (* interned contracts need only the table: they go above the group, non-recursive *)
    let hoisted, contracts =
      List.partition_tf decls ~f:(fun (_, _, interned) -> Option.is_some interned)
      |> fun (i, o) -> (List.concat_map i ~f:contracts_of, List.concat_map o ~f:contracts_of)
    in
    let inits =
      List.filter_map decls ~f:(fun (td, _, interned) ->
          Option.map interned ~f:(fun _ ->
              let name = td.ptype_name.txt in
              [%stri
                let () =
                  CaptureWire.Table.init
                    [%e evar ~loc (local_name "table" name)]
                    ~encode:[%e evar ~loc (local_name "encode_body" name)]
                    ~decode:[%e evar ~loc (local_name "decode_body" name)]] ) )
    in
    let descs =
      List.map decls ~f:(fun (td, shape, interned) ->
          let name = td.ptype_name.txt in
          vb ~loc (local_name "descriptor" name)
            (descriptor ~loc ~pname:(proto_name ~path td) ~pos:(pos_string td.ptype_loc)
               ~id:(String.concat ~sep:"." (path @ [name]))
               ~interned shape ) )
    in
    let nonrec_items l = List.map l ~f:(fun b -> B.pstr_value ~loc Nonrecursive [b]) in
    let witnesses =
      List.map decls ~f:(fun (td, shape, _) ->
          B.pstr_value ~loc Nonrecursive
            [ vb ~loc
                (container_witness ~container:(is_container shape) td.ptype_name.txt)
                [%expr ()] ] )
    in
    (* an alias is a container exactly when its target is one: checked before the forwarding code
       (whose error would name an option contract instead) when the target is in another module,
       after this group's witnesses when it is in this one *)
    let alias_checks ~local =
      List.filter_map decls ~f:(fun (_, shape, _) ->
          match shape with
          | Alias ty | ContainerAlias ty ->
              let _, t = classify ty in
              if Bool.equal local (Option.is_none t.modpath) then
                let w = witness_of_target ~loc ~container:(is_container shape) t in
                Some [%stri let () = [%e w]]
              else None
          | _ ->
              None )
    in
    let code =
      nonrec_items hoisted
      @
      if recursive then [B.pstr_value ~loc Recursive (bodies @ contracts)]
      else nonrec_items bodies @ nonrec_items contracts
    in
    let items =
      [%stri [@@@ocaml.warning "-26-27-32-39"]]
      :: ( alias_checks ~local:false @ tables @ code @ inits @ witnesses @ alias_checks ~local:true
         @ [B.pstr_value ~loc (if recursive then Recursive else Nonrecursive) descs] )
    in
    [B.pstr_include ~loc (B.include_infos ~loc (B.pmod_structure ~loc items))]
  with Error (loc, msg) -> [B.pstr_extension ~loc (Location.error_extensionf ~loc "%s" msg) []]


let pb_attribute (a : attribute) =
  String.equal a.attr_name.txt "pb" || String.is_prefix a.attr_name.txt ~prefix:"pb."


(** numbers live in the [.ml] only: a [[@pb ...]] in a signature is an error *)
let check_no_pb_in_signature (td : type_declaration) =
  let check_attrs ~loc what attrs =
    if List.exists attrs ~f:pb_attribute then
      error ~loc "capture: %s: [@pb ...] attributes belong in the .ml, not in the signature" what
  in
  (* [[@@pb.container]] is the one signature attribute, on an abstract type or an alias *)
  let is_alias ty =
    match classify ty with Req, _ -> true | _ -> false | exception Error _ -> false
  in
  List.iter td.ptype_attributes ~f:(fun a ->
      if pb_attribute a then
        match (a.attr_name.txt, td.ptype_kind, td.ptype_manifest) with
        | "pb.container", Ptype_abstract, None ->
            ()
        | "pb.container", Ptype_abstract, Some ty when is_alias ty ->
            ()
        | "pb.container", _, _ ->
            error ~loc:td.ptype_loc
              "capture: %s: [@@pb.container] belongs on an abstract type or an alias of a \
               container (an option or list alias is one already)"
              td.ptype_name.txt
        | _ ->
            error ~loc:td.ptype_loc "capture: %s: [@@%s] belongs in the .ml, not in the signature"
              td.ptype_name.txt a.attr_name.txt ) ;
  match td.ptype_kind with
  | Ptype_record lds ->
      List.iter lds ~f:(fun ld -> check_attrs ~loc:ld.pld_loc ld.pld_name.txt ld.pld_attributes)
  | Ptype_variant cds ->
      List.iter cds ~f:(fun cd ->
          check_attrs ~loc:cd.pcd_loc cd.pcd_name.txt cd.pcd_attributes ;
          match cd.pcd_args with
          | Pcstr_record lds ->
              List.iter lds ~f:(fun ld ->
                  check_attrs ~loc:ld.pld_loc ld.pld_name.txt ld.pld_attributes )
          | Pcstr_tuple _ ->
              () )
  | Ptype_abstract | Ptype_open ->
      ()


let sig_type_decl ~ctxt (_rec_flag, tds) =
  let loc = Expansion_context.Deriver.derived_item_loc ctxt in
  try
    List.concat_map tds ~f:(fun td ->
        check_no_pb_in_signature td ;
        let name = td.ptype_name.txt in
        let t = tname_core ~loc name in
        let marked = Option.is_some (Attribute.get container_td td) in
        let container =
          match (td.ptype_kind, td.ptype_manifest) with
          | Ptype_abstract, Some ty -> (
            match classify ty with
            | (Opt | List), _ ->
                true
            | _ ->
                marked
            | exception Error _ ->
                false )
          | Ptype_abstract, None ->
              marked
          | _ ->
              false
        in
        let v what ty =
          B.psig_value ~loc
            (B.value_description ~loc
               ~name:{txt= local_name (contract what) name; loc}
               ~type_:ty ~prim:[] )
        in
        (* every type exports its witness: an alias in another module refers to it *)
        let witness =
          [ B.psig_value ~loc
              (B.value_description ~loc
                 ~name:{txt= container_witness ~container name; loc}
                 ~type_:[%type: unit] ~prim:[] ) ]
        in
        List.filter_map (all_contract @ [`Desc]) ~f:(fun what ->
            if is_valid ~container what then Some (v what (contract_type ~loc t what)) else None )
        @ witness )
  with Error (loc, msg) -> [B.psig_extension ~loc (Location.error_extensionf ~loc "%s" msg) []]


let () =
  let str_type_decl = Deriving.Generator.V2.make_noarg str_type_decl in
  let sig_type_decl = Deriving.Generator.V2.make_noarg sig_type_decl in
  Deriving.add "capture" ~str_type_decl ~sig_type_decl |> Deriving.ignore
