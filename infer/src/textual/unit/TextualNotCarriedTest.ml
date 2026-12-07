(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* TextualNotCarried lists the members of the SIL types the Textual round trip does not carry. This
   test checks the list against the typed trees of TextualSil and TextualOfSil (their .cmt, which
   dune builds for the [check] alias this test depends on), so the list cannot drift from the code:

   - every listed member exists in IR or IBase;
   - the read side builds no SIL record as [{X.default with ...}], a field it leaves to its
     default through [TextualNotCarried.kept] is listed, and an IR function with optional
     arguments it applies (a constructor that would default a new member silently) has a reason
     in TextualNotCarried;
   - the print side has no match case that is a catch-all on a SIL variant (TextualOfSil also
     makes warning 4 fatal; a match that turns it off locally names every outer constructor);
   - a field the print side (TextualOfSil and TextualSilCoverage, which takes every exposed SIL
     type apart with a complete pattern) binds to [_] in a SIL record pattern is listed;
   - a field listed as [Missing] of a record the read side builds is left to its default there, and
     a listed field of a record the print side takes apart with a pattern is bound to [_] there. *)

open! IStd
module F = Format
module C = Ocaml_common
module T = C.Typedtree

(* the test runs in _build/default/src/textual/unit *)
let cmt dir lib name =
  F.asprintf "%s/.%s.objs/byte/%s__%s.cmt" dir lib (String.uncapitalize lib) name


let read_impl file =
  match (C.Cmt_format.read_cmt file).cmt_annots with
  | Implementation s ->
      Some s
  | _ ->
      None
  | exception _ ->
      None


(* a type path as the list writes it: [IR.ProcAttributes.t], [IR__ProcAttributes.t] or a local
   alias of an IR module ([SilTyp.t], with [module SilTyp = Typ]) become [ProcAttributes.t]; [None]
   for a type outside IR and IBase *)
let sil_name ~aliases path =
  let comps = String.split ~on:'.' (C.Path.name path) in
  let comps =
    match comps with
    | first :: rest -> (
      match List.Assoc.find aliases first ~equal:String.equal with
      | Some target ->
          String.split ~on:'.' target @ rest
      | None ->
          first :: rest )
    | [] ->
        []
  in
  match comps with
  | ("IR" | "IBase") :: (_ :: _ as rest) ->
      Some (String.concat ~sep:"." rest)
  | first :: rest -> (
    match String.substr_index first ~pattern:"__" with
    | Some i when List.mem ["IR"; "IBase"] (String.prefix first i) ~equal:String.equal ->
        Some (String.concat ~sep:"." (String.drop_prefix first (i + 2) :: rest))
    | _ ->
        None )
  | [] ->
      None


(* IR's record view of an abstract type ([Procdesc.Node.View.t]) stands for the type
   ([Procdesc.Node.t]) *)
let sil_name ~aliases path =
  Option.map (sil_name ~aliases path) ~f:(fun name ->
      match String.chop_suffix name ~suffix:".View.t" with Some t -> t ^ ".t" | None -> name )


let path_of_type ty =
  match C.Types.get_desc ty with C.Types.Tconstr (p, _, _) -> Some p | _ -> None


(* top-level module aliases of a file, [module SilTyp = Typ] *)
let aliases_of (s : T.structure) =
  List.filter_map s.str_items ~f:(fun item ->
      match item.T.str_desc with
      | Tstr_module {mb_id= Some id; mb_expr= {mod_desc= Tmod_ident (p, _)}} ->
          Some (C.Ident.name id, C.Path.name p)
      | _ ->
          None )


let ends_with_default path =
  String.equal (C.Path.last path) "default"
  || String.is_suffix (C.Path.name path) ~suffix:".default"


let rec base_is_default (e : T.expression) =
  match e.exp_desc with
  | Texp_ident (p, _, _) ->
      ends_with_default p
  | Texp_apply ({exp_desc= Texp_ident (p, _, _)}, _) ->
      ends_with_default p
  | Texp_let (_, _, body) ->
      base_is_default body
  | _ ->
      false


let is_kept_marker (e : T.expression) =
  match e.exp_desc with
  | Texp_apply ({exp_desc= Texp_ident (p, _, _)}, _) ->
      String.is_suffix (C.Path.name p) ~suffix:"TextualNotCarried.kept"
  | _ ->
      false


type facts =
  { mutable defaulted: (string * string) list  (** (type, field) left to the default on read *)
  ; mutable built: string list  (** SIL record types the read side builds *)
  ; mutable from_default: string list
        (** SIL record types the read side builds as [{X.default with ...}], which hides the fields
            it leaves to the default *)
  ; mutable optional_calls: string list
        (** IR and IBase functions with optional arguments the read side applies *)
  ; mutable underscore: (string * string) list  (** (type, field) bound to [_] on print *)
  ; mutable catch_alls: (string * string) list
        (** (type, location) of a match case on the print side whose whole pattern is [_] or a
            variable, on a value of a SIL type *)
  ; mutable taken_apart: string list
        (** SIL record types the print side takes apart with a pattern naming every field *) }

let collect file facts ~read_side =
  match read_impl file with
  | None ->
      F.printf "cannot read %s@\n" file
  | Some s ->
      let aliases = aliases_of s in
      let name ty = Option.bind (path_of_type ty) ~f:(sil_name ~aliases) in
      let rec has_optional ty =
        match C.Types.get_desc ty with
        | C.Types.Tarrow (Optional _, _, _, _) ->
            true
        | C.Types.Tarrow (_, _, rest, _) ->
            has_optional rest
        | _ ->
            false
      in
      let expr sub (e : T.expression) =
        ( match e.exp_desc with
        | Texp_apply ({exp_desc= Texp_ident (p, _, vd)}, _)
          when read_side && has_optional vd.val_type -> (
          match sil_name ~aliases p with
          | Some fn when not (List.mem facts.optional_calls fn ~equal:String.equal) ->
              facts.optional_calls <- fn :: facts.optional_calls
          | _ ->
              () )
        | _ ->
            () ) ;
        ( match e.exp_desc with
        | Texp_record {fields; extended_expression} when read_side ->
            let from_default =
              match extended_expression with Some base -> base_is_default base | None -> false
            in
            Array.iter fields ~f:(fun ((ld : C.Data_types.label_description), def) ->
                Option.iter (name ld.lbl_res) ~f:(fun typ ->
                    if from_default && not (List.mem facts.from_default typ ~equal:String.equal)
                    then facts.from_default <- typ :: facts.from_default ;
                    if not (List.mem facts.built typ ~equal:String.equal) then
                      facts.built <- typ :: facts.built ;
                    match def with
                    | T.Kept _ when from_default ->
                        facts.defaulted <- (typ, ld.lbl_name) :: facts.defaulted
                    | T.Overridden (_, v) when is_kept_marker v ->
                        facts.defaulted <- (typ, ld.lbl_name) :: facts.defaulted
                    | _ ->
                        () ) )
        | _ ->
            () ) ;
        C.Tast_iterator.default_iterator.expr sub e
      in
      let pat : type k. C.Tast_iterator.iterator -> k T.general_pattern -> unit =
       fun sub p ->
        ( match p.pat_desc with
        | Tpat_record (fields, closed) when not read_side ->
            List.iter fields ~f:(fun (_, (ld : C.Data_types.label_description), q) ->
                Option.iter (name ld.lbl_res) ~f:(fun typ ->
                    (* a pattern that names every field: [{f1; f2= _}], not [{f1; _}] *)
                    if
                      Poly.equal closed C.Asttypes.Closed
                      && Int.equal (List.length fields) (Array.length ld.lbl_all)
                      && not (List.mem facts.taken_apart typ ~equal:String.equal)
                    then facts.taken_apart <- typ :: facts.taken_apart ;
                    match (q : T.pattern).pat_desc with
                    | Tpat_any ->
                        facts.underscore <- (typ, ld.lbl_name) :: facts.underscore
                    | _ ->
                        () ) )
        | _ ->
            () ) ;
        C.Tast_iterator.default_iterator.pat sub p
      in
      let rec whole_wild : type k. k T.general_pattern -> bool =
       fun p ->
        match p.pat_desc with
        | Tpat_any | Tpat_var _ ->
            true
        | Tpat_alias (q, _, _, _, _) ->
            whole_wild q
        | Tpat_value v ->
            whole_wild (v :> T.pattern)
        | _ ->
            false
      in
      let case : type k. C.Tast_iterator.iterator -> k T.case -> unit =
       fun sub c ->
        ( if (not read_side) && whole_wild c.c_lhs && not c.c_lhs.pat_loc.loc_ghost then
            match name c.c_lhs.pat_type with
            | Some typ ->
                let pos = c.c_lhs.pat_loc.loc_start in
                facts.catch_alls <- (typ, F.asprintf "line %d" pos.pos_lnum) :: facts.catch_alls
            | None ->
                () ) ;
        C.Tast_iterator.default_iterator.case sub c
      in
      let it = {C.Tast_iterator.default_iterator with expr; pat; case} in
      it.structure it s


(* the members every IR and IBase type declares: type -> fields and constructors *)
let variant_types = Hash_set.create (module String)

let declared () =
  let tbl = Hashtbl.create (module String) in
  let add typ member = Hashtbl.add_multi tbl ~key:typ ~data:member in
  let lib_modules dir lib =
    match Stdlib.Sys.readdir (F.asprintf "%s/.%s.objs/byte" dir lib) with
    | files ->
        Array.to_list files
        |> List.filter_map ~f:(fun f ->
            String.chop_suffix f ~suffix:".cmt"
            |> Option.bind ~f:(fun m ->
                String.chop_prefix m ~prefix:(String.uncapitalize lib ^ "__") ) )
    | exception _ ->
        []
  in
  List.iter
    [("../../IR", "IR"); ("../../base", "IBase")]
    ~f:(fun (dir, lib) ->
      List.iter (lib_modules dir lib) ~f:(fun m ->
          match read_impl (cmt dir lib m) with
          | None ->
              ()
          | Some s ->
              let rec structure prefix (s : T.structure) =
                List.iter s.str_items ~f:(fun item ->
                    match item.T.str_desc with
                    | Tstr_type (_, decls) ->
                        List.iter decls ~f:(fun (td : T.type_declaration) ->
                            let typ = prefix ^ C.Ident.name td.typ_id in
                            match td.typ_type.type_kind with
                            | Type_record (lds, _) ->
                                List.iter lds ~f:(fun (ld : C.Types.label_declaration) ->
                                    add typ (C.Ident.name ld.ld_id) )
                            | Type_variant (cds, _) ->
                                Hash_set.add variant_types typ ;
                                List.iter cds ~f:(fun (cd : C.Types.constructor_declaration) ->
                                    let c = C.Ident.name cd.cd_id in
                                    add typ c ;
                                    match cd.cd_args with
                                    | Cstr_record lds ->
                                        List.iter lds ~f:(fun (ld : C.Types.label_declaration) ->
                                            add (typ ^ "." ^ c) (C.Ident.name ld.ld_id) )
                                    | Cstr_tuple _ ->
                                        () )
                            | _ ->
                                add typ "*" )
                    | Tstr_module {mb_id= Some id; mb_expr= {mod_desc= Tmod_structure s'}}
                    | Tstr_module
                        { mb_id= Some id
                        ; mb_expr=
                            {mod_desc= Tmod_constraint ({mod_desc= Tmod_structure s'}, _, _, _)} }
                      ->
                        structure (prefix ^ C.Ident.name id ^ ".") s'
                    | _ ->
                        () )
              in
              structure (m ^ ".") s ) ) ;
  tbl


let pair_compare = Tuple2.compare ~cmp1:String.compare ~cmp2:String.compare

let pair_equal = Tuple2.equal ~eq1:String.equal ~eq2:String.equal

let pp_pair fmt (t, m) = F.fprintf fmt "%s.%s" t m

let report title l =
  match List.dedup_and_sort l ~compare:pair_compare with
  | [] ->
      F.printf "%s: none@\n" title
  | l ->
      F.printf "%s:@\n" title ;
      List.iter l ~f:(fun tf -> F.printf "  %a@\n" pp_pair tf)


let check () =
  let read =
    { defaulted= []
    ; built= []
    ; from_default= []
    ; optional_calls= []
    ; underscore= []
    ; catch_alls= []
    ; taken_apart= [] }
  in
  let print =
    { defaulted= []
    ; built= []
    ; from_default= []
    ; optional_calls= []
    ; underscore= []
    ; catch_alls= []
    ; taken_apart= [] }
  in
  collect (cmt ".." "Textuallib" "TextualSil") read ~read_side:true ;
  collect (cmt ".." "Textuallib" "TextualOfSil") print ~read_side:false ;
  collect (cmt ".." "Textuallib" "TextualSilCoverage") print ~read_side:false ;
  let listed (typ, member) = TextualNotCarried.mem ~typ ~member in
  let decl = declared () in
  report "listed members that IR and IBase do not declare"
    (List.filter_map TextualNotCarried.all ~f:(fun ({typ; member} : TextualNotCarried.t) ->
         match Hashtbl.find decl typ with
         | Some members when String.equal member "*" || List.mem members member ~equal:String.equal
           ->
             None
         | _ ->
             Some (typ, member) ) ) ;
  F.printf "read side: records built from a default: %s@\n"
    ( if List.is_empty read.from_default then "none"
      else String.concat ~sep:", " (List.sort read.from_default ~compare:String.compare) ) ;
  report "read side: left to the default but not listed"
    (List.filter read.defaulted ~f:(fun tf -> not (listed tf))) ;
  F.printf "read side: IR functions with optional arguments it applies, without a reason:%s@\n"
    ( match
        List.filter read.optional_calls ~f:(fun fn ->
            not
              (List.Assoc.mem TextualNotCarried.optional_argument_functions fn ~equal:String.equal) )
        |> List.sort ~compare:String.compare
      with
    | [] ->
        " none"
    | fns ->
        String.concat (List.map fns ~f:(fun fn -> "\n  " ^ fn)) ) ;
  report "print side: catch-all cases on SIL variants"
    (List.filter print.catch_alls ~f:(fun (typ, _) -> Hash_set.mem variant_types typ)) ;
  report "print side: bound to _ but not listed"
    (List.filter print.underscore ~f:(fun tf -> not (listed tf))) ;
  report "read side: listed Missing but given a value where the record is built"
    (List.filter_map TextualNotCarried.all ~f:(fun ({typ; member; cls} : TextualNotCarried.t) ->
         match cls with
         | Missing
           when List.mem read.built typ ~equal:String.equal
                && not (List.mem read.defaulted (typ, member) ~equal:pair_equal) ->
             Some (typ, member)
         | _ ->
             None ) ) ;
  report "print side: listed but not bound to _ where the record is taken apart"
    (List.filter_map TextualNotCarried.all ~f:(fun ({typ; member} : TextualNotCarried.t) ->
         if
           List.mem print.taken_apart typ ~equal:String.equal
           && (not (String.equal member "*"))
           && Hashtbl.find decl typ
              |> Option.exists ~f:(fun ms -> List.mem ms member ~equal:String.equal)
           && not (List.mem print.underscore (typ, member) ~equal:pair_equal)
         then Some (typ, member)
         else None ) ) ;
  F.printf "read side builds %d SIL record types, leaves %d fields to a default@\n"
    (List.length read.built)
    (List.length (List.dedup_and_sort read.defaulted ~compare:pair_compare)) ;
  F.printf "print side takes apart %d SIL record types@\n" (List.length print.taken_apart)


let%expect_test "the not-carried list agrees with TextualSil and TextualOfSil" =
  check () ;
  [%expect
    {|
    listed members that IR and IBase do not declare: none
    read side: records built from a default: none
    read side: left to the default but not listed: none
    read side: IR functions with optional arguments it applies, without a reason: none
    print side: catch-all cases on SIL variants: none
    print side: bound to _ but not listed: none
    read side: listed Missing but given a value where the record is built: none
    print side: listed but not bound to _ where the record is taken apart: none
    read side builds 34 SIL record types, leaves 13 fields to a default
    print side takes apart 50 SIL record types
    |}]
