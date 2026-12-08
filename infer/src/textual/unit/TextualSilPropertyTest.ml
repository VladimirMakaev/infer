(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The SIL round trip as a property: a generated SIL program (procedures and type environment) is
   printed as Textual, parsed, verified and read back, and every member of every SIL value read back
   must equal the one generated, except the members TextualNotCarried lists. A difference is
   reported as the path of the first member that differs.

   Each generator draws every member it builds from its non-default values as well as its default,
   within shapes the C, C++, Objective-C and Java frontends produce. The generators cover a subset
   of those shapes: the coverage test lists the constructors they use, and loops, exception
   handlers and several expression constructors are not generated. The round trip's known
   differences are listed with the documented change each makes; a renamed object is looked up
   under its expected name and compared member by member. *)

open! IStd
module F = Format
module G = Base_quickcheck.Generator

let printf fmt = F.kasprintf print_string fmt

(* a member added to one of the SIL types taken apart here must be given a place in the tree *)
[@@@warning "+missing-record-field-pattern"]

[@@@warning "+partial-match"]

[@@@warnerror "+missing-record-field-pattern"]

[@@@warnerror "+partial-match"]

(** A SIL value as its members. Records and variants carry the name of their SIL type, as
    TextualNotCarried names it, so that a member it lists is not compared. *)
module Tree = struct
  type t =
    | Leaf of string
    | Rec of string * (string * t) list  (** a record: its type and its fields *)
    | Ctor of string * string * t list  (** a constructor: its type, its name and its arguments *)
    | Seq of t list

  let rec to_string = function
    | Leaf s ->
        s
    | Rec (_, fields) ->
        "{"
        ^ String.concat ~sep:"; " (List.map fields ~f:(fun (name, t) -> name ^ "=" ^ to_string t))
        ^ "}"
    | Ctor (_, ctor, []) ->
        ctor
    | Ctor (_, ctor, args) ->
        ctor ^ "(" ^ String.concat ~sep:", " (List.map args ~f:to_string) ^ ")"
    | Seq ts ->
        "[" ^ String.concat ~sep:"; " (List.map ts ~f:to_string) ^ "]"


  let excluded ~typ ~member = TextualNotCarried.mem ~typ ~member

  let short t =
    let s = to_string t in
    if String.length s <= 160 then s else String.prefix s 157 ^ "..."


  type diff = {path: string list; native: string; read_back: string}

  let shorten s = if String.length s <= 160 then s else String.prefix s 157 ^ "..."

  let pp_diff fmt {path; native; read_back} =
    F.fprintf fmt "%s: %s (native) vs %s (read back)" (String.concat ~sep:" / " path)
      (shorten native) (shorten read_back)


  (** every member that differs between [native] and [read_back], first to last *)
  let rec diffs path native read_back =
    let differ () = [{path; native= to_string native; read_back= to_string read_back}] in
    match (native, read_back) with
    | Leaf a, Leaf b ->
        if String.equal a b then [] else differ ()
    | Rec (typ, fields), Rec (typ', fields') when String.equal typ typ' ->
        List.concat_map fields ~f:(fun (member, a) ->
            if excluded ~typ ~member then []
            else
              let path = path @ [typ ^ "." ^ member] in
              match List.Assoc.find fields' ~equal:String.equal member with
              | None ->
                  [{path; native= to_string a; read_back= "(absent)"}]
              | Some b ->
                  diffs path a b )
    | Ctor (typ, ctor, _), _ when excluded ~typ ~member:ctor ->
        []
    | Ctor (typ, ctor, args), Ctor (typ', ctor', args')
      when String.equal typ typ' && String.equal ctor ctor' ->
        diffs_list (path @ [typ ^ "." ^ ctor]) args args'
    | Seq ts, Seq ts' ->
        diffs_list path ts ts'
    | _ ->
        differ ()


  (* elements in the same position are compared; a list longer on one side also differs by its
     length *)
  and diffs_list path ts ts' =
    let n = min (List.length ts) (List.length ts') in
    let common =
      List.concat_mapi
        (List.zip_exn (List.take ts n) (List.take ts' n))
        ~f:(fun i (a, b) -> diffs (path @ [F.sprintf "[%d]" i]) a b)
    in
    if Int.equal (List.length ts) (List.length ts') then common
    else
      let extra l = match List.nth l n with Some t -> short t | None -> "(none)" in
      common
      @ [ { path= path @ ["length"]
          ; native= F.sprintf "%d, [%d] = %s" (List.length ts) n (extra ts)
          ; read_back= F.sprintf "%d, [%d] = %s" (List.length ts') n (extra ts') } ]


  (** a difference's member: its path without the procedure or type it is in and without list
      positions *)
  let member_of_path path =
    let kind =
      List.hd path
      |> Option.value_map ~default:"" ~f:(fun p -> List.hd_exn (String.split p ~on:' '))
    in
    kind ^ ": "
    ^ ( List.tl path |> Option.value ~default:[]
      |> List.filter ~f:(fun seg -> not (String.is_prefix seg ~prefix:"["))
      |> String.concat ~sep:" / " )


  (** every [typ.member] in [t] with the values it takes there, constructors included *)
  let rec iter_members t ~f =
    match t with
    | Leaf _ ->
        ()
    | Rec (typ, fields) ->
        List.iter fields ~f:(fun (member, v) ->
            f (typ ^ "." ^ member) (to_string v) ;
            iter_members v ~f )
    | Ctor (typ, ctor, args) ->
        f typ ctor ;
        List.iter args ~f:(iter_members ~f)
    | Seq ts ->
        List.iter ts ~f:(iter_members ~f)
end

(** SIL values as trees, one complete pattern per type. Idents and nodes are renumbered in the order
    they are met (a node by its position in a walk from the start node), as the export renumbers
    them. *)
module Of = struct
  open Tree

  let bool b = Leaf (Bool.to_string b)

  let int i = Leaf (Int.to_string i)

  let string s = Leaf (F.sprintf "%S" s)

  let option f = function
    | None ->
        Ctor ("option", "None", [])
    | Some x ->
        Ctor ("option", "Some", [f x])


  let list f l = Seq (List.map l ~f)

  let sexp sexp_of x = Leaf (Sexp.to_string (sexp_of x))

  let source_file file = Leaf (SourceFile.to_string file)

  let location ({file; line; col; macro_file_opt; macro_line} : Location.t) =
    Rec
      ( "Location.t"
      , [ ("file", source_file file)
        ; ("line", int line)
        ; ("col", int col)
        ; ("macro_file_opt", option source_file macro_file_opt)
        ; ("macro_line", int macro_line) ] )


  let mangled m = Leaf (Mangled.to_string_full m)

  (* the names the reader is expected to give, while the expected tree of an object is built: a
     class name as it reads back ([renaming]), and the same change in the printed names of the
     procedures, variables and fields that name it ([substitutions], native to expected) *)
  let renaming : (Typ.name -> Typ.name) ref = ref Fn.id

  let substitutions : (string * string) list ref = ref []

  let renamed_sexp sexp_of x =
    let printed = Sexp.to_string (sexp_of x) in
    Leaf
      (List.fold !substitutions ~init:printed ~f:(fun acc (native, expected) ->
           String.substr_replace_all acc ~pattern:native ~with_:expected ) )


  let procname pname = renamed_sexp Procname.sexp_of_t pname

  let pvar pvar = renamed_sexp Pvar.sexp_of_t pvar

  let fieldname f = renamed_sexp Fieldname.sexp_of_t f

  let intlit i = Leaf (IntLit.to_string i)

  let ikind (x : Typ.ikind) =
    let c =
      match x with
      | IChar ->
          "IChar"
      | ISChar ->
          "ISChar"
      | IUChar ->
          "IUChar"
      | IBool ->
          "IBool"
      | IInt ->
          "IInt"
      | IUInt ->
          "IUInt"
      | IShort ->
          "IShort"
      | IUShort ->
          "IUShort"
      | ILong ->
          "ILong"
      | IULong ->
          "IULong"
      | ILongLong ->
          "ILongLong"
      | IULongLong ->
          "IULongLong"
      | I128 ->
          "I128"
      | IU128 ->
          "IU128"
    in
    Ctor ("Typ.ikind", c, [])


  let fkind (x : Typ.fkind) =
    Ctor
      ( "Typ.fkind"
      , (match x with FFloat -> "FFloat" | FDouble -> "FDouble" | FLongDouble -> "FLongDouble")
      , [] )


  let ptr_kind (x : Typ.ptr_kind) =
    let c =
      match x with
      | Pk_pointer ->
          "Pk_pointer"
      | Pk_lvalue_reference ->
          "Pk_lvalue_reference"
      | Pk_rvalue_reference ->
          "Pk_rvalue_reference"
      | Pk_objc_weak ->
          "Pk_objc_weak"
      | Pk_objc_unsafe_unretained ->
          "Pk_objc_unsafe_unretained"
      | Pk_objc_autoreleasing ->
          "Pk_objc_autoreleasing"
      | Pk_objc_nullable_block ->
          "Pk_objc_nullable_block"
      | Pk_objc_nonnull_block ->
          "Pk_objc_nonnull_block"
    in
    Ctor ("Typ.ptr_kind", c, [])


  let type_quals q =
    Rec
      ( "Typ.type_quals"
      , [ ("is_const", bool (Typ.is_const q))
        ; ("is_reference", bool (Typ.is_reference_on_source q))
        ; ("is_restrict", bool (Typ.is_restrict q))
        ; ("is_volatile", bool (Typ.is_volatile q)) ] )


  let rec typ ({desc; quals} : Typ.t) =
    Rec ("Typ.t", [("desc", typ_desc desc); ("quals", type_quals quals)])


  and typ_desc (x : Typ.desc) =
    let c ctor args = Ctor ("Typ.desc", ctor, args) in
    match x with
    | Tint ik ->
        c "Tint" [ikind ik]
    | Tfloat fk ->
        c "Tfloat" [fkind fk]
    | Tvoid ->
        c "Tvoid" []
    | Tfun proto ->
        c "Tfun" [option function_prototype proto]
    | Tptr (t, pk) ->
        c "Tptr" [typ t; ptr_kind pk]
    | Tstruct name ->
        c "Tstruct" [typ_name name]
    | TVar v ->
        c "TVar" [string v]
    | Tarray {elt; length; stride} ->
        c "Tarray"
          [ Rec
              ( "Typ.desc.Tarray"
              , [ ("elt", typ elt)
                ; ("length", option intlit length)
                ; ("stride", option intlit stride) ] ) ]


  and function_prototype ({params_type; return_type} : Typ.function_prototype) =
    Rec
      ( "Typ.function_prototype"
      , [("params_type", list typ params_type); ("return_type", typ return_type)] )


  and typ_name (x : Typ.name) =
    let x = !renaming x in
    let c ctor args = Ctor ("Typ.name", ctor, args) in
    let qualified q = Leaf (QualifiedCppName.to_qual_string q) in
    match x with
    | CStruct q ->
        c "CStruct" [qualified q]
    | CUnion q ->
        c "CUnion" [qualified q]
    | CppClass {name; template_spec_info= info; is_union} ->
        c "CppClass"
          [ Rec
              ( "Typ.name.CppClass"
              , [ ("name", qualified name)
                ; ("template_spec_info", template_spec_info info)
                ; ("is_union", bool is_union) ] ) ]
    | JavaClass name ->
        c "JavaClass" [Leaf (JavaClassName.to_string name)]
    (* Objective-C classes and protocols: their names *)
    | ObjcClass _ ->
        c "ObjcClass" [Leaf (Typ.Name.to_string x)]
    | ObjcProtocol _ ->
        c "ObjcProtocol" [Leaf (Typ.Name.to_string x)]
    | ObjcBlock _ ->
        c "ObjcBlock" [Leaf (Typ.Name.to_string x)]
    (* not built by the C/C++/ObjC/Java frontends *)
    | CSharpClass _ ->
        c "CSharpClass" [Leaf (Typ.Name.to_string x)]
    | ErlangType _ ->
        c "ErlangType" [Leaf (Typ.Name.to_string x)]
    | HackClass _ ->
        c "HackClass" [Leaf (Typ.Name.to_string x)]
    | PythonClass _ ->
        c "PythonClass" [Leaf (Typ.Name.to_string x)]
    | SwiftClass _ ->
        c "SwiftClass" [Leaf (Typ.Name.to_string x)]
    | CFunction _ ->
        c "CFunction" [Leaf (Typ.Name.to_string x)]
    | SwiftClosure _ ->
        c "SwiftClosure" [Leaf (Typ.Name.to_string x)]


  and template_spec_info (x : Typ.template_spec_info) =
    match x with
    | NoTemplate ->
        Ctor ("Typ.template_spec_info", "NoTemplate", [])
    | Template {mangled; args} ->
        Ctor
          ( "Typ.template_spec_info"
          , "Template"
          , [ Rec
                ( "Typ.template_spec_info.Template"
                , [("mangled", option string mangled); ("args", list template_arg args)] ) ] )


  and template_arg (x : Typ.template_arg) =
    let c ctor args = Ctor ("Typ.template_arg", ctor, args) in
    match x with
    | TType t ->
        c "TType" [typ t]
    | TInt i ->
        c "TInt" [Leaf (Int64.to_string i)]
    | TNull ->
        c "TNull" []
    | TNullPtr ->
        c "TNullPtr" []
    | TOpaque ->
        c "TOpaque" []
    | TStructuralValue {typ= t; value} ->
        c "TStructuralValue"
          [Rec ("Typ.template_arg.TStructuralValue", [("typ", typ t); ("value", string value)])]


  let rec annot ({class_name; parameters} : Annot.t) =
    Rec
      ( "Annot.t"
      , [("class_name", string class_name); ("parameters", list annot_parameter parameters)] )


  and annot_parameter ({name; value} : Annot.parameter) =
    Rec ("Annot.parameter", [("name", option string name); ("value", annot_value value)])


  and annot_value (x : Annot.value) =
    let c ctor args = Ctor ("Annot.value", ctor, args) in
    match x with
    | Str s ->
        c "Str" [string s]
    | Bool b ->
        c "Bool" [bool b]
    | Enum {class_typ; value} ->
        c "Enum" [Rec ("Annot.value.Enum", [("class_typ", typ class_typ); ("value", string value)])]
    | Array vs ->
        c "Array" [list annot_value vs]
    | Class t ->
        c "Class" [typ t]
    | Annot a ->
        c "Annot" [annot a]


  let annot_item (item : Annot.Item.t) = list annot item

  (* idents and nodes, renumbered in the order they are met *)
  type numbering =
    {idents: int Ident.Map.t ref; mutable next_ident: int; nodes: int Procdesc.NodeMap.t}

  (* Idents are numbered by definition: each Load's or Call's id gets the next number, and a use
     names the number of the latest definition of its ident met so far (a use met first gets a
     number of its own). The export prints each definition under its own name (Textual is in single
     assignment), so two nodes that define the same ident, as the Java frontend's two prune nodes
     do, read back as two idents with the same uses. *)
  let fresh_number numbering id =
    let n = numbering.next_ident in
    numbering.next_ident <- n + 1 ;
    numbering.idents := Ident.Map.add id n !(numbering.idents) ;
    n


  let ident_def numbering id = Leaf (F.sprintf "n%d" (fresh_number numbering id))

  let ident numbering id =
    let n =
      match Ident.Map.find_opt id !(numbering.idents) with
      | Some n ->
          n
      | None ->
          fresh_number numbering id
    in
    Leaf (F.sprintf "n%d" n)


  let capture_mode (x : CapturedVar.capture_mode) =
    Ctor
      ( "CapturedVar.capture_mode"
      , (match x with ByReference -> "ByReference" | ByValue -> "ByValue")
      , [] )


  let captured_info ({loc; is_formal} : CapturedVar.captured_info) =
    Rec
      ( "CapturedVar.captured_info"
      , [("loc", location loc); ("is_formal", option procname is_formal)] )


  let context_info ({is_checked_for_null; is_internal_pointer_of} : CapturedVar.context_info) =
    Rec
      ( "CapturedVar.context_info"
      , [ ("is_checked_for_null", bool is_checked_for_null)
        ; ("is_internal_pointer_of", option typ is_internal_pointer_of) ] )


  let captured_var
      ({pvar= v; typ= t; capture_mode= mode; captured_from; context_info= ctx} : CapturedVar.t) =
    Rec
      ( "CapturedVar.t"
      , [ ("pvar", pvar v)
        ; ("typ", typ t)
        ; ("capture_mode", capture_mode mode)
        ; ("captured_from", option captured_info captured_from)
        ; ("context_info", option context_info ctx) ] )


  let unop (x : Unop.t) =
    Ctor ("Unop.t", (match x with Neg -> "Neg" | BNot -> "BNot" | LNot -> "LNot"), [])


  let binop (x : Binop.t) =
    let c ctor args = Ctor ("Binop.t", ctor, args) in
    match x with
    | PlusA ik ->
        c "PlusA" [option ikind ik]
    | PlusPI ->
        c "PlusPI" []
    | MinusA ik ->
        c "MinusA" [option ikind ik]
    | MinusPI ->
        c "MinusPI" []
    | MinusPP ->
        c "MinusPP" []
    | Mult ik ->
        c "Mult" [option ikind ik]
    | DivI ->
        c "DivI" []
    | DivF ->
        c "DivF" []
    | Mod ->
        c "Mod" []
    | Shiftlt ->
        c "Shiftlt" []
    | Shiftrt ->
        c "Shiftrt" []
    | Lt ->
        c "Lt" []
    | Gt ->
        c "Gt" []
    | Le ->
        c "Le" []
    | Ge ->
        c "Ge" []
    | Eq ->
        c "Eq" []
    | Ne ->
        c "Ne" []
    | BAnd ->
        c "BAnd" []
    | BXor ->
        c "BXor" []
    | BOr ->
        c "BOr" []
    | LAnd ->
        c "LAnd" []
    | LOr ->
        c "LOr" []


  let const (x : Const.t) =
    let c ctor args = Ctor ("Const.t", ctor, args) in
    match x with
    | Cint i ->
        c "Cint" [intlit i]
    | Cfun pname ->
        c "Cfun" [procname pname]
    | Cstr s ->
        c "Cstr" [string s]
    | Cfloat f ->
        c "Cfloat" [Leaf (Float.to_string f)]
    | Cclass name ->
        c "Cclass" [Leaf (Ident.name_to_string name)]


  let rec exp numbering (x : Exp.t) =
    let c ctor args = Ctor ("Exp.t", ctor, args) in
    let exp = exp numbering in
    match x with
    | Var id ->
        c "Var" [ident numbering id]
    | UnOp (op, e, t) ->
        c "UnOp" [unop op; exp e; option typ t]
    | BinOp (op, e1, e2) ->
        c "BinOp" [binop op; exp e1; exp e2]
    | Exn e ->
        c "Exn" [exp e]
    | Closure {name; captured_vars} ->
        c "Closure"
          [ Rec
              ( "Exp.closure"
              , [ ("name", procname name)
                ; ( "captured_vars"
                  , Seq (List.map captured_vars ~f:(fun (e, cv) -> Seq [exp e; captured_var cv])) )
                ] ) ]
    | Const k ->
        c "Const" [const k]
    | Cast (t, e) ->
        c "Cast" [typ t; exp e]
    | Lvar v ->
        c "Lvar" [pvar v]
    | Lfield ({exp= e; is_implicit}, f, t) ->
        c "Lfield"
          [ Rec ("Exp.lfield_obj_data", [("exp", exp e); ("is_implicit", bool is_implicit)])
          ; fieldname f
          ; typ t ]
    | Lindex (e1, e2) ->
        c "Lindex" [exp e1; exp e2]
    | Sizeof {typ= t; nbytes; dynamic_length; subtype; nullable} ->
        c "Sizeof"
          [ Rec
              ( "Exp.sizeof_data"
              , [ ("typ", typ t)
                ; ("nbytes", option int nbytes)
                ; ("dynamic_length", option exp dynamic_length)
                ; ("subtype", Leaf (F.asprintf "%a" Subtype.pp subtype))
                ; ("nullable", bool nullable) ] ) ]


  let if_kind (x : Sil.if_kind) =
    let c =
      match x with
      | Ik_bexp ->
          "Ik_bexp"
      | Ik_compexch ->
          "Ik_compexch"
      | Ik_dowhile ->
          "Ik_dowhile"
      | Ik_for ->
          "Ik_for"
      | Ik_if ->
          "Ik_if"
      | Ik_land_lor ->
          "Ik_land_lor"
      | Ik_while ->
          "Ik_while"
      | Ik_switch ->
          "Ik_switch"
      | Ik_switch_exhaustive_fallback ->
          "Ik_switch_exhaustive_fallback"
    in
    Ctor ("Sil.if_kind", c, [])


  let callflags
      ({ cf_assign_last_arg
       ; cf_injected_destructor
       ; cf_interface
       ; cf_is_objc_block
       ; cf_is_objc_getter_setter
       ; cf_virtual
       ; cf_return_null_checked
       ; cf_optional_value_caught
       ; cf_caller_ret_annots } :
        CallFlags.t ) =
    Rec
      ( "CallFlags.t"
      , [ ("cf_assign_last_arg", bool cf_assign_last_arg)
        ; ("cf_injected_destructor", bool cf_injected_destructor)
        ; ("cf_interface", bool cf_interface)
        ; ("cf_is_objc_block", bool cf_is_objc_block)
        ; ("cf_is_objc_getter_setter", bool cf_is_objc_getter_setter)
        ; ("cf_virtual", bool cf_virtual)
        ; ("cf_return_null_checked", bool cf_return_null_checked)
        ; ("cf_optional_value_caught", bool cf_optional_value_caught)
        ; ("cf_caller_ret_annots", annot_item cf_caller_ret_annots) ] )


  let var numbering (x : Var.t) =
    match x with
    | LogicalVar id ->
        Ctor ("Var.t", "LogicalVar", [ident numbering id])
    | ProgramVar v ->
        Ctor ("Var.t", "ProgramVar", [pvar v])


  let instr_metadata numbering (x : Sil.instr_metadata) =
    let c ctor args = Ctor ("Sil.instr_metadata", ctor, args) in
    let r ctor fields = c ctor [Rec ("Sil.instr_metadata." ^ ctor, fields)] in
    match x with
    | Abstract loc ->
        c "Abstract" [location loc]
    | CatchEntry {try_id; loc} ->
        r "CatchEntry" [("try_id", int try_id); ("loc", location loc)]
    | ExitScope (vars, loc) ->
        c "ExitScope" [list (var numbering) vars; location loc]
    | Nullify (v, loc) ->
        c "Nullify" [pvar v; location loc]
    | LoopBackEdge {header_id} ->
        r "LoopBackEdge" [("header_id", int header_id)]
    | LoopEntry {header_id} ->
        r "LoopEntry" [("header_id", int header_id)]
    | LoopExit {header_id} ->
        r "LoopExit" [("header_id", int header_id)]
    | Skip ->
        c "Skip" []
    | TryEntry {try_id; loc} ->
        r "TryEntry" [("try_id", int try_id); ("loc", location loc)]
    | TryExit {try_id; loc} ->
        r "TryExit" [("try_id", int try_id); ("loc", location loc)]
    | UnevaluatedMention {pvars; loc} ->
        r "UnevaluatedMention" [("pvars", list pvar pvars); ("loc", location loc)]
    | VariableLifetimeBegins {pvar= v; typ= t; loc; is_cpp_structured_binding} ->
        r "VariableLifetimeBegins"
          [ ("pvar", pvar v)
          ; ("typ", typ t)
          ; ("loc", location loc)
          ; ("is_cpp_structured_binding", bool is_cpp_structured_binding) ]


  let instr numbering (x : Sil.instr) =
    let c ctor args = Ctor ("Sil.instr", ctor, args) in
    let exp = exp numbering in
    match x with
    | Load {id; e; typ= t; loc} ->
        c "Load"
          [ Rec
              ( "Sil.instr.Load"
              , [("id", ident_def numbering id); ("e", exp e); ("typ", typ t); ("loc", location loc)]
              ) ]
    | Store {e1; typ= t; e2; loc} ->
        c "Store"
          [ Rec
              ( "Sil.instr.Store"
              , [("e1", exp e1); ("typ", typ t); ("e2", exp e2); ("loc", location loc)] ) ]
    | Prune (e, loc, is_then, kind) ->
        c "Prune" [exp e; location loc; bool is_then; if_kind kind]
    | Call ((id, ret), callee, args, loc, flags) ->
        c "Call"
          [ ident_def numbering id
          ; typ ret
          ; exp callee
          ; Seq (List.map args ~f:(fun (e, t) -> Seq [exp e; typ t]))
          ; location loc
          ; callflags flags ]
    | Metadata m ->
        c "Metadata" [instr_metadata numbering m]


  let destruction_kind (x : Procdesc.Node.destruction_kind) =
    let c =
      match x with
      | DestrBreakStmt ->
          "DestrBreakStmt"
      | DestrContinueStmt ->
          "DestrContinueStmt"
      | DestrFields ->
          "DestrFields"
      | DestrGotoStmt ->
          "DestrGotoStmt"
      | DestrReturnStmt ->
          "DestrReturnStmt"
      | DestrScope ->
          "DestrScope"
      | DestrTemporariesCleanup ->
          "DestrTemporariesCleanup"
      | DestrVirtualBase ->
          "DestrVirtualBase"
    in
    Ctor ("Procdesc.Node.destruction_kind", c, [])


  let stmt_nodekind (x : Procdesc.Node.stmt_nodekind) =
    let c ctor args = Ctor ("Procdesc.Node.stmt_nodekind", ctor, args) in
    match x with
    | BinaryOperatorStmt s ->
        c "BinaryOperatorStmt" [string s]
    | Call s ->
        c "Call" [string s]
    | Destruction k ->
        c "Destruction" [destruction_kind k]
    | MessageCall s ->
        c "MessageCall" [string s]
    | Scope s ->
        c "Scope" [string s]
    | ( AssertionFailure
      | AtomicCompareExchangeBranch
      | AtomicExpr
      | BetweenJoinAndExit
      | BinaryConditionalStmtInit
      | CallObjCNew
      | CaseStmt
      | ClassCastException
      | CompoundStmt
      | ConditionalStmtBranch
      | ConstructorInit
      | CXXDynamicCast
      | CXXNewExpr
      | CXXStdInitializerListExpr
      | CXXTemporaryMarkerSet
      | CXXTry
      | CXXTypeidExpr
      | DeclStmt
      | DefineBody
      | Erlang
      | ExceptionHandler
      | ExceptionsSink
      | ExprWithCleanups
      | FinallyBranch
      | GCCAsmStmt
      | GenericSelectionExpr
      | IfStmtBranch
      | InitializeDynamicArrayLength
      | InitListExp
      | LoopBody
      | LoopIterIncr
      | LoopIterInit
      | MethodBody
      | MonitorEnter
      | MonitorExit
      | ObjCCPPThrow
      | ObjCIndirectCopyRestoreExpr
      | OutOfBound
      | ReturnStmt
      | Skip
      | SwitchStmt
      | ThisNotNull
      | Throw
      | ThrowNPE
      | UnaryOperator ) as k ->
        c (F.asprintf "%a" Procdesc.Node.pp_stmt k) []


  let prune_node_kind (x : Procdesc.Node.prune_node_kind) =
    let c =
      match x with
      | PruneNodeKind_ExceptionHandler ->
          "PruneNodeKind_ExceptionHandler"
      | PruneNodeKind_FalseBranch ->
          "PruneNodeKind_FalseBranch"
      | PruneNodeKind_InBound ->
          "PruneNodeKind_InBound"
      | PruneNodeKind_IsInstance ->
          "PruneNodeKind_IsInstance"
      | PruneNodeKind_MethodBody ->
          "PruneNodeKind_MethodBody"
      | PruneNodeKind_NotNull ->
          "PruneNodeKind_NotNull"
      | PruneNodeKind_TrueBranch ->
          "PruneNodeKind_TrueBranch"
    in
    Ctor ("Procdesc.Node.prune_node_kind", c, [])


  let nodekind (x : Procdesc.Node.nodekind) =
    let c ctor args = Ctor ("Procdesc.Node.nodekind", ctor, args) in
    match x with
    | Start_node ->
        c "Start_node" []
    | Exit_node ->
        c "Exit_node" []
    | Stmt_node k ->
        c "Stmt_node" [stmt_nodekind k]
    | Join_node ->
        c "Join_node" []
    | Prune_node (b, k, pk) ->
        c "Prune_node" [bool b; if_kind k; prune_node_kind pk]
    | Skip_node s ->
        c "Skip_node" [string s]


  let node_ref numbering node =
    match Procdesc.NodeMap.find_opt node numbering.nodes with
    | Some n ->
        Leaf (F.sprintf "node%d" n)
    | None ->
        Leaf "(a node of another procedure)"


  let node numbering n =
    let { Procdesc.Node.View.id
        ; dist_exit
        ; wto_index
        ; exn
        ; instrs
        ; kind
        ; loc
        ; preds
        ; pname
        ; succs
        ; code_block_exit } =
      Procdesc.Node.view n
    in
    Rec
      ( "Procdesc.Node.t"
      , [ (* where the node is in the graph, and its own id, which the reader gives back *)
          ("position", node_ref numbering n)
        ; ("id", Leaf (F.asprintf "%a" Procdesc.Node.pp_id id))
        ; ("dist_exit", option int dist_exit)
        ; ("wto_index", int wto_index)
        ; ("exn", list (node_ref numbering) exn)
        ; ( "instrs"
          , list (instr numbering)
              (Instrs.fold instrs ~init:[] ~f:(fun acc i -> i :: acc) |> List.rev) )
        ; ("kind", nodekind kind)
        ; ("loc", location loc)
        ; ("preds", list (node_ref numbering) preds)
        ; ("pname", procname pname)
        ; ("succs", list (node_ref numbering) succs)
        ; ("code_block_exit", option (node_ref numbering) code_block_exit) ] )


  let access (x : ProcAttributes.access) =
    Ctor
      ( "ProcAttributes.access"
      , ( match x with
        | Default ->
            "Default"
        | Public ->
            "Public"
        | Private ->
            "Private"
        | Protected ->
            "Protected" )
      , [] )


  let var_data numbering
      ({ name
       ; typ= t
       ; modify_in_block
       ; is_constexpr
       ; is_declared_unused
       ; is_empty_pod_reference_only
       ; is_structured_binding
       ; has_cleanup_attribute
       ; tmp_id } :
        ProcAttributes.var_data ) =
    Rec
      ( "ProcAttributes.var_data"
      , [ ("name", mangled name)
        ; ("typ", typ t)
        ; ("modify_in_block", bool modify_in_block)
        ; ("is_constexpr", bool is_constexpr)
        ; ("is_declared_unused", bool is_declared_unused)
        ; ("is_empty_pod_reference_only", bool is_empty_pod_reference_only)
        ; ("is_structured_binding", bool is_structured_binding)
        ; ("has_cleanup_attribute", bool has_cleanup_attribute)
        ; ("tmp_id", option (ident numbering) tmp_id) ] )


  let block_as_arg_attributes
      ({passed_to; passed_as_noescape_block; in_outer_block} :
        ProcAttributes.block_as_arg_attributes ) =
    Rec
      ( "ProcAttributes.block_as_arg_attributes"
      , [ ("passed_to", procname passed_to)
        ; ("passed_as_noescape_block", bool passed_as_noescape_block)
        ; ("in_outer_block", bool in_outer_block) ] )


  let clang_method_kind (x : ClangMethodKind.t) =
    Ctor ("ClangMethodKind.t", ClangMethodKind.to_string x, [])


  let objc_property_attribute (x : Struct.objc_property_attribute) =
    Ctor
      ( "Struct.objc_property_attribute"
      , (match x with Copy -> "Copy" | Strong -> "Strong" | Weak -> "Weak")
      , [] )


  let struct_field ({name; typ= t; annot= a; objc_property_attributes} : Struct.field) =
    Rec
      ( "Struct.field"
      , [ ("name", fieldname name)
        ; ("typ", typ t)
        ; ("annot", annot_item a)
        ; ("objc_property_attributes", list objc_property_attribute objc_property_attributes) ] )


  let objc_accessor (x : ProcAttributes.objc_accessor_type) =
    match x with
    | Objc_getter f ->
        Ctor ("ProcAttributes.objc_accessor_type", "Objc_getter", [struct_field f])
    | Objc_setter f ->
        Ctor ("ProcAttributes.objc_accessor_type", "Objc_setter", [struct_field f])


  let proc_attributes numbering
      ({ access= acc
       ; captured
       ; changed
       ; exceptions
       ; formals
       ; const_formals
       ; reference_formals
       ; unused_formals
       ; is_abstract
       ; is_bridge_method
       ; is_cpp_const_member_fun
       ; is_cpp_copy_assignment
       ; is_cpp_copy_ctor
       ; is_cpp_coroutine
       ; cpp_scalar_indexed_return
       ; is_cpp_virtual
       ; is_override
       ; is_cpp_move_ctor
       ; is_cpp_empty_user_ctor
       ; is_static_ctor
       ; is_cpp_deleted
       ; is_cpp_implicit
       ; is_defined
       ; is_native
       ; is_java_synchronized_method
       ; is_csharp_synchronized_method
       ; is_async
       ; is_closure_wrapper
       ; swift_captures_self_weakly
       ; is_hack_wrapper
       ; block_as_arg_attributes= block_attrs
       ; is_no_return
       ; is_objc_arc_on
       ; is_specialized
       ; is_synthetic_method
       ; is_clang_variadic
       ; hack_variadic_position
       ; python_args
       ; sentinel_attr
       ; clang_method_kind= kind
       ; loc
       ; loc_instantiated
       ; translation_unit
       ; locals
       ; globals
       ; objc_accessor= accessor
       ; proc_name
       ; ret_type
       ; ret_annots
       ; has_added_return_param
       ; is_ret_type_pod
       ; is_ret_constexpr
       ; cpp_constructor_is_nothrow } :
        ProcAttributes.t ) =
    Rec
      ( "ProcAttributes.t"
      , [ ("access", access acc)
        ; ("captured", list captured_var captured)
        ; ("changed", bool changed)
        ; ("exceptions", list string exceptions)
        ; ( "formals"
          , Seq
              (List.map formals ~f:(fun (name, t, a) ->
                   Rec
                     ( "ProcAttributes.formal"
                     , [("name", mangled name); ("typ", typ t); ("annot", annot_item a)] ) ) ) )
        ; ("const_formals", list int const_formals)
        ; ("reference_formals", list int reference_formals)
        ; ("unused_formals", list int unused_formals)
        ; ("is_abstract", bool is_abstract)
        ; ("is_bridge_method", bool is_bridge_method)
        ; ("is_cpp_const_member_fun", bool is_cpp_const_member_fun)
        ; ("is_cpp_copy_assignment", bool is_cpp_copy_assignment)
        ; ("is_cpp_copy_ctor", bool is_cpp_copy_ctor)
        ; ("is_cpp_coroutine", bool is_cpp_coroutine)
        ; ( "cpp_scalar_indexed_return"
          , option (fun (n, t) -> Seq [typ_name n; typ t]) cpp_scalar_indexed_return )
        ; ("is_cpp_virtual", bool is_cpp_virtual)
        ; ("is_override", bool is_override)
        ; ("is_cpp_move_ctor", bool is_cpp_move_ctor)
        ; ("is_cpp_empty_user_ctor", bool is_cpp_empty_user_ctor)
        ; ("is_static_ctor", bool is_static_ctor)
        ; ("is_cpp_deleted", bool is_cpp_deleted)
        ; ("is_cpp_implicit", bool is_cpp_implicit)
        ; ("is_defined", bool is_defined)
        ; ("is_native", bool is_native)
        ; ("is_java_synchronized_method", bool is_java_synchronized_method)
        ; ("is_csharp_synchronized_method", bool is_csharp_synchronized_method)
        ; ("is_async", bool is_async)
        ; ("is_closure_wrapper", bool is_closure_wrapper)
        ; ("swift_captures_self_weakly", bool swift_captures_self_weakly)
        ; ("is_hack_wrapper", bool is_hack_wrapper)
        ; ("block_as_arg_attributes", option block_as_arg_attributes block_attrs)
        ; ("is_no_return", bool is_no_return)
        ; ("is_objc_arc_on", bool is_objc_arc_on)
        ; ("is_specialized", bool is_specialized)
        ; ("is_synthetic_method", bool is_synthetic_method)
        ; ("is_clang_variadic", bool is_clang_variadic)
        ; ("hack_variadic_position", option int hack_variadic_position)
        ; ("python_args", list string python_args)
        ; ("sentinel_attr", option (fun (a, b) -> Seq [int a; int b]) sentinel_attr)
        ; ("clang_method_kind", clang_method_kind kind)
        ; ("loc", location loc)
        ; ("loc_instantiated", option location loc_instantiated)
        ; ("translation_unit", source_file translation_unit)
        ; ("locals", list (var_data numbering) locals)
        ; ("globals", Seq (List.map globals ~f:(fun (v, t) -> Seq [pvar v; typ t])))
        ; ("objc_accessor", option objc_accessor accessor)
        ; ("proc_name", procname proc_name)
        ; ("ret_type", typ ret_type)
        ; ("ret_annots", annot_item ret_annots)
        ; ("has_added_return_param", bool has_added_return_param)
        ; ("is_ret_type_pod", bool is_ret_type_pod)
        ; ("is_ret_constexpr", bool is_ret_constexpr)
        ; ("cpp_constructor_is_nothrow", option bool cpp_constructor_is_nothrow) ] )


  (** the nodes of [pdesc] in the order of a walk from its start node (normal successors before
      exceptional ones), then the nodes the walk does not reach, by id *)
  let node_order pdesc =
    let start = Procdesc.get_start_node pdesc in
    let seen = ref Procdesc.NodeSet.empty in
    let order = ref [] in
    let rec visit n =
      if not (Procdesc.NodeSet.mem n !seen) then (
        seen := Procdesc.NodeSet.add n !seen ;
        order := n :: !order ;
        List.iter (Procdesc.Node.get_succs n) ~f:visit ;
        List.iter (Procdesc.Node.get_exn n) ~f:visit )
    in
    visit start ;
    let rest =
      Procdesc.get_nodes pdesc
      |> List.filter ~f:(fun n -> not (Procdesc.NodeSet.mem n !seen))
      |> List.sort ~compare:Procdesc.Node.compare
    in
    List.rev !order @ rest


  let procdesc pdesc =
    let {Procdesc.View.attributes; nodes= _; nodes_num; start_node; exit_node; loop_heads; wto} =
      Procdesc.view pdesc
    in
    let ordered = if attributes.is_defined then node_order pdesc else [] in
    let numbering =
      { idents= ref Ident.Map.empty
      ; next_ident= 0
      ; nodes=
          List.foldi ordered ~init:Procdesc.NodeMap.empty ~f:(fun i acc n ->
              Procdesc.NodeMap.add n i acc ) }
    in
    (* the attributes come after the nodes, so that idents are numbered in the order of the code *)
    let nodes = list (node numbering) ordered in
    Rec
      ( "Procdesc.t"
      , [ ("nodes", nodes)
        ; ("attributes", proc_attributes numbering attributes)
        ; ("nodes_num", int nodes_num)
        ; ("start_node", if attributes.is_defined then node_ref numbering start_node else Leaf "-")
        ; ("exit_node", if attributes.is_defined then node_ref numbering exit_node else Leaf "-")
        ; ("loop_heads", Leaf (if Option.is_some loop_heads then "computed" else "-"))
        ; ("wto", Leaf (if Option.is_some wto then "computed" else "-")) ] )


  let java_class_kind (x : Struct.java_class_kind) =
    Ctor
      ( "Struct.java_class_kind"
      , ( match x with
        | Interface ->
            "Interface"
        | AbstractClass ->
            "AbstractClass"
        | NormalClass ->
            "NormalClass" )
      , [] )


  let class_info (x : Struct.ClassInfo.t) =
    let c ctor args = Ctor ("Struct.ClassInfo.t", ctor, args) in
    match x with
    | NoInfo ->
        c "NoInfo" []
    | CppClassInfo {is_trivially_copyable; has_no_move_operations} ->
        c "CppClassInfo"
          [ Rec
              ( "Struct.ClassInfo.t.CppClassInfo"
              , [ ("is_trivially_copyable", bool is_trivially_copyable)
                ; ("has_no_move_operations", bool has_no_move_operations) ] ) ]
    | JavaClassInfo {kind; loc} ->
        c "JavaClassInfo"
          [ Rec
              ( "Struct.ClassInfo.t.JavaClassInfo"
              , [("kind", java_class_kind kind); ("loc", option location loc)] ) ]
    | HackClassInfo _ ->
        c "HackClassInfo" [Leaf (F.asprintf "%a" Struct.ClassInfo.pp x)]


  let tenv_method ({name; llvm_offset} : Struct.tenv_method) =
    Rec ("Struct.tenv_method", [("name", procname name); ("llvm_offset", option int llvm_offset)])


  let struct_
      ({ fields
       ; statics
       ; supers
       ; objc_protocols
       ; methods
       ; exported_objc_methods
       ; annots
       ; class_info= info
       ; dummy
       ; source_file= file } :
        Struct.t ) =
    Rec
      ( "Struct.t"
      , [ ("fields", list struct_field fields)
        ; ("statics", list struct_field statics)
        ; ("supers", list typ_name supers)
        ; ("objc_protocols", list typ_name objc_protocols)
        ; ("methods", list tenv_method methods)
        ; (* named as the native procedure, renaming or not: the reader rebuilds an exported method
             from the parameters its [.objc_exported] attribute prints, which are the native ones *)
          ("exported_objc_methods", list (sexp Procname.sexp_of_t) exported_objc_methods)
        ; ("annots", annot_item annots)
        ; ("class_info", class_info info)
        ; ("dummy", bool dummy)
        ; ("source_file", option source_file file) ] )
end

(* the generators below build values, they do not take them apart *)
[@@@warning "-missing-record-field-pattern"]

(** A generated program: what the builder turns into a [Cfg.t] and a [Tenv.t]. *)
module Program = struct
  type node = {kind: Procdesc.Node.nodekind; loc: Location.t; instrs: Sil.instr list}

  (** the nodes of a body, start node first and exit node last, and each node's successors as
      indices into [nodes], in the order the frontend sets them: that order is the order of each
      node's predecessors *)
  type body =
    { nodes: node list
    ; succs: (int * int list * int list) list  (** node, normal, exceptional *)
    ; creation: int list
          (** the order the frontend creates the nodes in, which gives them their ids *)
    ; code_block_exits: (int * int) list
          (** a node opening a code block and the node closing it ([@autoreleasepool]) *) }

  type proc = {attrs: ProcAttributes.t; body: body option}

  type struct_ =
    { name: Typ.Name.t
    ; fields: Struct.field list
    ; statics: Struct.field list
    ; supers: Typ.Name.t list
    ; methods: Procname.t list
    ; objc_protocols: Typ.Name.t list
    ; exported_objc_methods: Procname.t list
    ; annots: Annot.Item.t
    ; class_info: Struct.ClassInfo.t
    ; source_file: SourceFile.t option
    ; dummy: bool  (** a struct named but not defined in the translation unit *) }

  type t =
    { lang: Textual.Lang.t
    ; sil_source_file: SourceFile.t option
          (** what the frontend passes to TextualOfSil: the clang frontend its source file, the Java
              frontend nothing *)
    ; structs: struct_ list
    ; procs: proc list }

  let build {structs; procs} =
    let tenv = Tenv.create () in
    List.iter structs
      ~f:(fun
          { name
          ; fields
          ; statics
          ; supers
          ; methods
          ; objc_protocols
          ; exported_objc_methods
          ; annots
          ; class_info
          ; source_file
          ; dummy }
        ->
        Tenv.mk_struct tenv ~fields ~statics ~supers
          ~methods:(List.map methods ~f:Struct.mk_tenv_method)
          ~objc_protocols ~exported_objc_methods ~annots ~class_info ?source_file ~dummy name
        |> ignore ) ;
    let cfg = Cfg.create () in
    List.iter procs ~f:(fun {attrs; body} ->
        let pdesc = Cfg.create_proc_desc cfg attrs in
        Option.iter body ~f:(fun {nodes; succs; creation; code_block_exits} ->
            let specs = Array.of_list nodes in
            let created = Array.create ~len:(Array.length specs) None in
            List.iter creation ~f:(fun i ->
                let {kind; loc; instrs} = specs.(i) in
                created.(i) <- Some (Procdesc.create_node pdesc loc kind instrs) ) ;
            let nodes = Array.map created ~f:(fun n -> Option.value_exn n) in
            List.iter code_block_exits ~f:(fun (i, j) ->
                Procdesc.Node.set_code_block_exit nodes.(i) ~code_block_exit:nodes.(j) ) ;
            Procdesc.set_start_node pdesc nodes.(0) ;
            Procdesc.set_exit_node pdesc nodes.(Array.length nodes - 1) ;
            List.iter succs ~f:(fun (i, normal, exn) ->
                let get = List.map ~f:(fun j -> nodes.(j)) in
                Procdesc.node_set_succs pdesc nodes.(i) ~normal:(get normal) ~exn:(get exn) ) ) ) ;
    (cfg, tenv)
end

(** Generators of SIL values, each member drawn from its non-default values as well as its default,
    in the shapes the frontends produce. Where a generator avoids a shape because the frontends
    never produce it, the comment there gives the evidence; other native shapes are not generated
    yet (see the coverage test). *)
module Gen = struct
  let ( let* ) = G.( >>= )

  let ( let+ ) g f = G.map g ~f

  let ( and+ ) = G.both

  let ( and* ) = G.both

  let return = G.return

  let bool = G.bool

  let int_in lo hi = G.int_inclusive lo hi

  (* the default about half the time *)
  let option g = G.option g

  let list_upto n g =
    let* length = int_in 0 n in
    G.list_with_length g ~length


  (* a subset of [l], in order *)
  let subset l =
    let+ keep = G.list_with_length bool ~length:(List.length l) in
    List.filter_map (List.zip_exn l keep) ~f:(fun (x, k) -> Option.some_if k x)


  let is_java (lang : Textual.Lang.t) = match lang with Java -> true | _ -> false

  (* a Java location has a line only and no macro (jTrans.ml get_location, get_start_location,
     get_exit_location: col= -1, macro_file_opt= None) *)
  let location ~lang file =
    let macro_file = SourceFile.create ~check_abs_path:false "gen_macros.h" in
    if is_java lang then
      let+ line = int_in 1 900 in
      {(Location.none file) with line}
    else
      let+ line = int_in 1 900
      and+ col = int_in 1 99
      and+ macro = G.weighted_union [(4., return None); (1., G.map (int_in 1 50) ~f:Option.some)] in
      match macro with
      | None ->
          {(Location.none file) with line; col}
      | Some macro_line ->
          {Location.file; line; col; macro_file_opt= Some macro_file; macro_line}


  (* an instruction's location within its node's statement. The clang frontend places a node at
     its statement's first token and an instruction at that of its subexpression, which is not
     before it; either may come from a macro expansion, each with its own macro line (a call
     written in a macro argument). The Java frontend gives a node and its instructions the line
     of their bytecode (jTrans.ml get_location). *)
  let instr_location ~lang (node_loc : Location.t) =
    if is_java lang then return node_loc
    else
      let macro_file = SourceFile.create ~check_abs_path:false "gen_macros.h" in
      let+ dline = int_in 0 2
      and+ col = int_in 1 99
      and+ macro = G.weighted_union [(4., return None); (1., G.map (int_in 1 50) ~f:Option.some)] in
      let macro_file_opt, macro_line =
        match macro with Some line -> (Some macro_file, line) | None -> (None, -1)
      in
      {node_loc with line= node_loc.line + dline; col; macro_file_opt; macro_line}


  let quals ~lang =
    if is_java lang then
      (* Java types have no qualifiers *)
      return
        (Typ.mk_type_quals_exhaustive ~is_const:false ~is_reference:false ~is_restrict:false
           ~is_volatile:false () )
    else
      let+ is_const = bool and+ is_volatile = bool in
      Typ.mk_type_quals_exhaustive ~is_const ~is_reference:false ~is_restrict:false ~is_volatile ()


  let c_ikinds : Typ.ikind list =
    [ IChar
    ; ISChar
    ; IUChar
    ; IBool
    ; IInt
    ; IUInt
    ; IShort
    ; IUShort
    ; ILong
    ; IULong
    ; ILongLong
    ; IULongLong
    ; I128
    ; IU128 ]


  (* the integer kinds of the Java frontend: int, long, short, char, boolean, byte *)
  let java_ikinds : Typ.ikind list = [IInt; ILong; IShort; IUShort; IBool; ISChar]

  let scalar ~lang =
    if is_java lang then
      G.union
        [ G.map (G.of_list java_ikinds) ~f:(fun ik -> Typ.mk (Tint ik))
        ; G.map (G.of_list [Typ.FFloat; Typ.FDouble]) ~f:(fun fk -> Typ.mk (Tfloat fk)) ]
    else
      let* desc =
        G.union
          [ G.map (G.of_list c_ikinds) ~f:(fun ik -> Typ.Tint ik)
          ; G.map (G.of_list [Typ.FFloat; Typ.FDouble; Typ.FLongDouble]) ~f:(fun fk -> Typ.Tfloat fk)
          ]
      in
      let+ quals = quals ~lang in
      Typ.mk ~quals desc


  (* the shape of a formal or a local *)
  type kind = Scalar | Pointer | Reference | Class_by_value

  (* a type of [kind]: a pointer or reference to a scalar or to one of [classes], a class by value
     ([Class_by_value]: a C++ local; as a formal, clang passes it by reference, CType_decl.ml) *)
  let typ_of_kind ~lang ~classes kind =
    let pointee =
      if List.is_empty classes then scalar ~lang
      else
        G.union
          [ scalar ~lang
          ; (let* name = G.of_list classes in
             let+ quals = quals ~lang in
             Typ.mk ~quals (Tstruct name) ) ]
    in
    match kind with
    | Scalar ->
        scalar ~lang
    | Pointer when is_java lang ->
        (* a Java object is a pointer to its class (JTransType.get_named_type) *)
        G.map (G.of_list classes) ~f:(fun name -> Typ.mk_ptr (Typ.mk_struct name))
    | Pointer ->
        G.map pointee ~f:(fun t -> Typ.mk_ptr ~ptr_kind:Pk_pointer t)
    | Reference ->
        (* a reference type is qualified as one (cType_to_sil_type.ml qual_type_to_sil_type:
           is_reference from the source type) *)
        let* ptr_kind = G.of_list [Typ.Pk_lvalue_reference; Typ.Pk_rvalue_reference] in
        let quals =
          Typ.mk_type_quals_exhaustive ~is_const:false ~is_reference:true ~is_restrict:false
            ~is_volatile:false ()
        in
        G.map pointee ~f:(fun t -> Typ.mk ~quals (Tptr (t, ptr_kind)))
    | Class_by_value ->
        let* name = G.of_list classes in
        G.map (quals ~lang) ~f:(fun quals -> Typ.mk ~quals (Tstruct name))


  let kinds ~lang ~classes ~local =
    if is_java lang then [Scalar; Pointer]
    else
      [Scalar; Pointer; Reference]
      @ if List.is_empty classes then [] else if local then [Class_by_value] else []


  let typ ~lang ~classes =
    let* kind = G.of_list (kinds ~lang ~classes ~local:false) in
    typ_of_kind ~lang ~classes kind


  (* a local's name: clang names it after its declaration's position (cVar_decl.ml
     mk_local_var_mangled_with_location), Java by its source name *)
  let local_name ~lang i =
    let name = F.sprintf "local%d" i in
    if is_java lang then Mangled.from_string name
    else Mangled.mangled name (Utils.string_crc_hex32 (Int.to_string (i * 7)))


  (* a source parameter's name: clang names it with its position (cGeneral_utils.ml
     get_var_name_mangled), Java by its source name *)
  let formal_name ~lang i =
    let name = F.sprintf "arg%d" i in
    if is_java lang then Mangled.from_string name else Mangled.mangled name (Int.to_string i)


  let var_data ~lang ~classes i =
    let* kind = G.of_list (kinds ~lang ~classes ~local:true) in
    let+ typ = typ_of_kind ~lang ~classes kind
    and+ is_constexpr = bool
    and+ is_declared_unused = bool
    and+ is_empty_pod_reference_only = bool
    and+ is_structured_binding = bool
    and+ has_cleanup_attribute = bool in
    (* the flags of a local only the clang frontend sets (jTrans.ml locals: default_var_data) *)
    let c_only b = (not (is_java lang)) && b in
    { ProcAttributes.name= local_name ~lang i
    ; typ
    ; modify_in_block= false (* Objective-C [__block]: see ObjcGen.local *)
    ; is_constexpr= c_only is_constexpr
    ; is_declared_unused= c_only is_declared_unused
    ; is_empty_pod_reference_only= c_only is_empty_pod_reference_only
    ; is_structured_binding= c_only is_structured_binding
    ; has_cleanup_attribute= c_only has_cleanup_attribute
    ; tmp_id= None }


  (* a value of type [typ], as the frontends write one: an integer literal is also stored into a
     floating-point variable, where clang drops the cast (cTrans_utils.ml cast_operation_of_kind,
     IntegralToFloating falls to the default branch) *)
  let value ~lang (typ : Typ.t) =
    match typ.desc with
    | Tint _ when not (is_java lang) ->
        (* clang: a literal, or a unary minus or complement of one, typed by the expression
           (cArithmetic_trans.ml unary_operation: Exp.UnOp (op, e, Some typ)): the operand's type
           after the integer promotions, a value without qualifiers; a literal is an int *)
        let* n = int_in (-5) 1000 in
        let* operand_kind = G.of_list Typ.[IInt; IUInt; ILong; IULong; ILongLong; IULongLong] in
        let promoted = Typ.mk (Tint operand_kind) in
        G.of_list
          [ Exp.int (IntLit.of_int n)
          ; Exp.UnOp (Neg, Exp.int (IntLit.of_int n), Some promoted)
          ; Exp.UnOp (BNot, Exp.int (IntLit.of_int n), Some promoted) ]
    | Tint _ ->
        G.map (int_in (-5) 1000) ~f:(fun n -> Exp.int (IntLit.of_int n))
    | Tfloat _ ->
        G.weighted_union
          ( [(6., G.map (G.of_list [0.5; -2.; 1e10]) ~f:(fun f -> Exp.Const (Cfloat f)))]
          @
          if is_java lang then []
          else [(1., G.map (int_in 0 1000) ~f:(fun n -> Exp.int (IntLit.of_int n)))] )
    | Tptr _ | Tstruct _ | Tarray _ | Tfun _ | Tvoid | TVar _ ->
        return Exp.null


  (* The flags of a call. Java: invokevirtual and invokeinterface calls of an instance method are
     virtual, the latter also interface (jTrans.ml method_invocation). Clang: the flags it sets on
     calls (cTrans.ml, cTrans_utils.ml), drawn independently of the callee; [cf_virtual] only on
     a method; the Objective-C flags are set by ObjcGen, [cf_caller_ret_annots] by the Swift frontend
     only. *)
  let call_flags ~lang (callee : ProcAttributes.t) =
    let is_instance_method =
      match callee.proc_name with
      | Java jname ->
          not (Procname.Java.is_static jname)
      | ObjC_Cpp _ ->
          true
      | _ ->
          false
    in
    if is_java lang then
      let+ virtual_, interface =
        if is_instance_method then G.of_list [(false, false); (true, false); (true, true)]
        else return (false, false)
      in
      {CallFlags.default with cf_virtual= virtual_; cf_interface= interface}
    else
      let+ cf_assign_last_arg = bool
      and+ cf_injected_destructor = bool
      and+ cf_virtual = if is_instance_method then bool else return false
      and+ cf_return_null_checked = bool
      and+ cf_optional_value_caught = bool in
      { CallFlags.default with
        cf_assign_last_arg
      ; cf_injected_destructor
      ; cf_virtual
      ; cf_return_null_checked
      ; cf_optional_value_caught }


  let is_scalar (typ : Typ.t) =
    match typ.desc with Tint _ | Tfloat _ | Tptr _ -> true | _ -> false


  let instr ~lang ~node_loc ~locals ~pname ~(callees : ProcAttributes.t list) =
    let local_pvar ({name} : ProcAttributes.var_data) = Pvar.mk name pname in
    let scalars = List.filter locals ~f:(fun (v : ProcAttributes.var_data) -> is_scalar v.typ) in
    let loc = instr_location ~lang node_loc in
    G.union
      ( ( if List.is_empty scalars then []
          else
            [ (let* v = G.of_list scalars in
               let+ loc in
               [ Sil.Load
                   { id= Ident.create_fresh Ident.knormal
                   ; e= Lvar (local_pvar v)
                   ; typ= v.ProcAttributes.typ
                   ; loc } ] )
            ; (let* v = G.of_list scalars in
               let* e2 = value ~lang v.ProcAttributes.typ in
               let+ loc in
               [Sil.Store {e1= Lvar (local_pvar v); typ= v.ProcAttributes.typ; e2; loc}] ) ]
            @ ( if is_java lang then []
                else
                  [ (* a local's declaration: its lifetime begins (cTrans.ml, the
                     VariableLifetimeBegins of a declared variable) *)
                    (let* v = G.of_list locals in
                     let+ loc in
                     [ Sil.Metadata
                         (VariableLifetimeBegins
                            { pvar= local_pvar v
                            ; typ= v.ProcAttributes.typ
                            ; loc
                            ; is_cpp_structured_binding= v.ProcAttributes.is_structured_binding } )
                     ] )
                  ; (* locals named in an unevaluated operand, as of sizeof (cTrans.ml
                     unevaluated_operand: UnevaluatedMention) *)
                    (let* vs =
                       G.map (subset locals) ~f:(fun l ->
                           if List.is_empty l then [List.hd_exn locals] else l )
                     in
                     let+ loc in
                     [ Sil.Metadata
                         (UnevaluatedMention
                            { pvars=
                                List.map vs ~f:local_pvar
                                |> List.dedup_and_sort ~compare:Pvar.compare
                            ; loc } ) ] ) ] )
            @
            (* [x++] on an integer: load, then store the sum with the kind of the integer
             (cArithmetic_trans.ml unary_operation, PostInc) *)
            match
              List.filter scalars ~f:(fun (v : ProcAttributes.var_data) ->
                  match v.typ.desc with Tint _ -> not (is_java lang) | _ -> false )
            with
            | [] ->
                []
            | ints ->
                [ (let* v = G.of_list ints in
                   let+ loc in
                   let id = Ident.create_fresh Ident.knormal in
                   let typ = v.ProcAttributes.typ in
                   [ Sil.Load {id; e= Lvar (local_pvar v); typ; loc}
                   ; Sil.Store
                       { e1= Lvar (local_pvar v)
                       ; typ
                       ; e2= Exp.BinOp (PlusA (Typ.get_ikind_opt typ), Exp.Var id, Exp.one)
                       ; loc } ] ) ] )
      @
      if List.is_empty callees then []
      else
        [ (let* callee = G.of_list callees in
           let* args =
             G.all
               (List.map callee.ProcAttributes.formals ~f:(fun (_, typ, _) ->
                    G.map (value ~lang typ) ~f:(fun e -> (e, typ)) ) )
           in
           let* flags = call_flags ~lang callee in
           let+ loc in
           (* the type of a call is that of its value: clang types a call by the call expression
              (cTrans.ml callExpr_trans, get_type_from_expr_info): a call that returns a scalar is
              a value of the unqualified type; one that returns a reference is a glvalue of the
              referenced type, an lvalue qualified as a reference, an xvalue not
              (add_reference_if_glvalue) *)
           let ret_typ =
             match callee.ProcAttributes.ret_type.desc with
             | Tptr (t, Pk_lvalue_reference) ->
                 Typ.mk
                   ~quals:
                     (Typ.mk_type_quals_exhaustive ~is_const:false ~is_reference:true
                        ~is_restrict:false ~is_volatile:false () )
                   (Tptr (t, Pk_lvalue_reference))
             | Tptr (t, Pk_rvalue_reference) ->
                 Typ.mk (Tptr (t, Pk_lvalue_reference))
             | desc ->
                 Typ.mk desc
           in
           [ Sil.Call
               ( (Ident.create_fresh Ident.knormal, ret_typ)
               , Exp.Const (Cfun callee.ProcAttributes.proc_name)
               , args
               , loc
               , flags ) ] ) ] )


  (* A conditional on an integer local [x op c]. Clang evaluates the condition in a statement node
     and branches to two prune nodes at its location, the false one pruning on the negation, which
     meet in a join node (cTrans_utils.ml Nodes.create_prune_node, prune_kind; cTrans.ml
     ifStmt_trans). The Java frontend puts the load and the test in both prune nodes, the true one
     pruning on the negation of the test JBir gives, of kind MethodBody, without a join outside
     loops (jTrans.ml instruction, Ifd). [None] when the procedure has no integer local. *)
  let conditional ~lang ~file ~(locals : ProcAttributes.var_data list) ~pname =
    let ints =
      List.filter locals ~f:(fun (v : ProcAttributes.var_data) ->
          match v.typ.desc with Tint _ -> true | _ -> false )
    in
    if List.is_empty ints then return None
    else
      let* v = G.of_list ints in
      let* op = G.of_list Binop.[Eq; Ne; Lt; Gt; Le; Ge] in
      let* c = int_in (-3) 100 in
      let* loc = location ~lang file in
      let id = Ident.create_fresh Ident.knormal in
      let load =
        Sil.Load {id; e= Lvar (Pvar.mk v.ProcAttributes.name pname); typ= v.ProcAttributes.typ; loc}
      in
      let test = Exp.BinOp (op, Var id, Exp.int (IntLit.of_int c)) in
      let negated = Exp.UnOp (LNot, test, None) in
      if is_java lang then
        let prune b e =
          { Program.kind= Prune_node (b, Ik_if, PruneNodeKind_MethodBody)
          ; loc
          ; instrs= [load; Sil.Prune (e, loc, b, Ik_if)] }
        in
        return (Some (None, prune true negated, prune false test, None))
      else
        let* if_kind = G.of_list Sil.[Ik_if; Ik_bexp] in
        let prune b e =
          { Program.kind=
              Prune_node
                (b, if_kind, if b then PruneNodeKind_TrueBranch else PruneNodeKind_FalseBranch)
          ; loc
          ; instrs= [Sil.Prune (e, loc, b, if_kind)] }
        in
        let cond =
          {Program.kind= Stmt_node (BinaryOperatorStmt (Binop.str Pp.text op)); loc; instrs= [load]}
        in
        return
          (Some
             ( Some cond
             , prune true test
             , prune false negated
             , Some {Program.kind= Join_node; loc; instrs= []} ) )


  (* a body: start, one to three statement nodes in a chain, perhaps a conditional, perhaps a goto
     label (clang: a Skip_node named GotoLabel_<label>, cTrans_utils.ml GotoLabel), exit; the
     statements load and store the locals and call [callees]. The start node is at the procedure's
     location (clang: cMethod_trans.ml create_local_procdesc, loc_start; Java: jTrans.ml
     create_cm_procdesc, loc_start). A Java body has an exceptions sink at the exit's location, the
     exceptional successor of every node of the body, whose successors are the exit; the start
     node's exceptional successor is the exit (jTrans.ml create_cm_procdesc, jFrontend.ml
     add_edges). Successors are set in the order the frontend sets them: Java the start node, the
     sink, then the body (jFrontend.ml add_edges); clang node by node. *)
  let body ~lang ~file ~proc_loc ~(locals : ProcAttributes.var_data list) ~pname ~callees =
    let stmt_kinds : Procdesc.Node.stmt_nodekind list =
      if is_java lang then [MethodBody]
      else [MethodBody; DeclStmt; ReturnStmt; Call "f"; BinaryOperatorStmt "Assign"]
    in
    let* conditional =
      G.weighted_union [(1., return None); (2., conditional ~lang ~file ~locals ~pname)]
    in
    (* a body may start with its conditional: the start node then branches (Java: jFrontend.ml
       add_edges, the first nodes of an [if] at pc 0 are its prune nodes) *)
    let* n = int_in (if Option.is_some conditional then 0 else 1) 3 in
    (* a Java statement node holds the translation of its bytecode instruction, never nothing
       (jTrans.ml instruction: every [Instr] node is created with the instruction's SIL) *)
    let min_instrs = if is_java lang then 1 else 0 in
    let* stmts =
      G.list_with_length ~length:n
        (let* kind = G.of_list stmt_kinds and* loc = location ~lang file in
         let+ instrs =
           if List.is_empty locals && List.is_empty callees then return []
           else
             let* length = int_in min_instrs 3 in
             G.map
               (G.list_with_length ~length (instr ~lang ~node_loc:loc ~locals ~pname ~callees))
               ~f:List.concat
         in
         {Program.kind= Stmt_node kind; loc; instrs} )
    in
    let* label =
      if is_java lang then return None
      else
        G.option
          (let* k = int_in 0 9 and* loc = location ~lang file in
           return {Program.kind= Skip_node (F.sprintf "GotoLabel_L%d" k); loc; instrs= []} )
    in
    let+ exit_loc = location ~lang file in
    let start = {Program.kind= Start_node; loc= proc_loc; instrs= []} in
    let exit = {Program.kind= Exit_node; loc= exit_loc; instrs= []} in
    (* the body's nodes after the start node, with their indices: each element is a node and its
       normal successors given the index of the node that follows the element *)
    let nodes = ref [start] in
    let edges = ref [] in
    let add node =
      nodes := !nodes @ [node] ;
      List.length !nodes - 1
    in
    (* [entries next] are the nodes an element is entered by; build each element, returning the
       indices control enters it by and a function setting its exits to [next] *)
    let elements =
      List.map stmts ~f:(fun stmt ->
          let i = add stmt in
          ([i], fun next -> edges := (i, next) :: !edges) )
      @ ( match conditional with
        | None ->
            []
        | Some (cond, pt, pf, join) ->
            let c = Option.map cond ~f:add in
            let t = add pt and f = add pf in
            let j = Option.map join ~f:add in
            Option.iter c ~f:(fun c -> edges := (c, [t; f]) :: !edges) ;
            let entries = match c with Some c -> [c] | None -> [t; f] in
            [ ( entries
              , fun next ->
                  match j with
                  | Some j ->
                      edges := (t, [j]) :: (f, [j]) :: (j, next) :: !edges
                  | None ->
                      edges := (t, next) :: (f, next) :: !edges ) ] )
      @
      match label with
      | None ->
          []
      | Some skip ->
          let i = add skip in
          [([i], fun next -> edges := (i, next) :: !edges)]
    in
    let sink =
      if is_java lang then
        Some (add {Program.kind= Stmt_node ExceptionsSink; loc= exit_loc; instrs= []})
      else None
    in
    let exit_i = add exit in
    (* each element's exits go to the next element's entries, the last one's to the exit *)
    let rec link = function
      | [] ->
          ()
      | [(_, set_exits)] ->
          set_exits [exit_i]
      | (_, set_exits) :: ((entries, _) :: _ as rest) ->
          set_exits entries ;
          link rest
    in
    link elements ;
    let first = match elements with (entries, _) :: _ -> entries | [] -> [exit_i] in
    let body_edges = List.sort !edges ~compare:(fun (a, _) (b, _) -> Int.compare a b) in
    let body_nodes =
      List.init (List.length !nodes) ~f:Fn.id
      |> List.filter ~f:(fun i ->
          i > 0 && i <> exit_i && Option.value_map sink ~default:true ~f:(fun s -> i <> s) )
    in
    match sink with
    | Some sink ->
        (* Java creates the start, exit and sink nodes, then one node per bytecode instruction
           in order (jTrans.ml create_cm_procdesc, jFrontend.ml add_cmethod) *)
        let succs =
          (0, first, [exit_i]) :: (sink, [exit_i], [exit_i])
          :: List.map body_edges ~f:(fun (i, normal) -> (i, normal, [sink]))
        in
        { Program.nodes= !nodes
        ; succs
        ; creation= [0; exit_i; sink] @ body_nodes
        ; code_block_exits= [] }
    | None ->
        (* clang creates the start and exit nodes, then translates a statement list from its last
           statement, creating each node with its successors, which exist by then
           (cMethod_trans.ml create_local_procdesc; cTrans.ml exec_trans_instrs) *)
        let body_edges = List.rev body_edges in
        { Program.nodes= !nodes
        ; succs= List.map body_edges ~f:(fun (i, normal) -> (i, normal, [])) @ [(0, first, [])]
        ; creation= [0; exit_i] @ List.rev body_nodes
        ; code_block_exits= [] }
end

(** C and C++ programs: C functions and methods of C++ classes, as the clang frontend captures them
*)
module CGen = struct
  open Gen

  let lang = Textual.Lang.C

  let file = SourceFile.create ~check_abs_path:false "gen.cpp"

  (* a C++ record as clang names it (CType_decl.ml get_record_typename): a class or struct, a union
     (CUnion), or the specialization of a class or union template with its arguments, which keeps
     whether it is a union (is_union) *)
  let class_name i =
    let template_arg =
      G.union
        [ G.map (scalar ~lang) ~f:(fun t -> Typ.TType t)
        ; G.map (int_in (-4) 64) ~f:(fun n -> Typ.TInt (Int64.of_int n))
        ; return Typ.TNull
        ; return Typ.TNullPtr
        ; return Typ.TOpaque ]
    in
    let name = QualifiedCppName.of_list ["ns"; F.sprintf "C%d" i] in
    G.weighted_union
      [ (3., return (Typ.CppClass {name; template_spec_info= NoTemplate; is_union= false}))
      ; (1., return (Typ.CUnion name))
      ; ( 2.
        , let+ is_union = G.weighted_union [(3., return false); (1., return true)]
          and+ args = list_upto 2 template_arg in
          Typ.CppClass
            { name
            ; template_spec_info= Template {mangled= Some (F.sprintf "N2ns2C%dIiEE" i); args}
            ; is_union } ) ]


  let field cls j =
    let+ typ = typ ~lang ~classes:[] in
    Struct.mk_field (Fieldname.make cls (F.sprintf "f%d" j)) typ


  (* a method's name lists the types of its parameters, [this] excepted *)
  let method_name cls k params =
    Procname.ObjC_Cpp
      (Procname.ObjC_Cpp.make cls (F.sprintf "m%d" k)
         (CPPMethod (Some (F.sprintf "_ZN2ns%dm%dEv" k k)))
         NoTemplate
         (List.map params ~f:Procname.Parameter.of_typ) )


  let function_name k _params =
    Procname.C (Procname.C.c (QualifiedCppName.of_list [F.sprintf "fun%d" k]) NoTemplate)


  (* a pointer or reference whose pointee is const (CType.is_pointer_to_const) *)
  let is_pointer_to_const (typ : Typ.t) =
    match typ.desc with Tptr (pointee, _) -> Typ.is_const pointee.quals | _ -> false


  (* the facts of a procedure clang records. A formal is in [reference_formals] when its source
     type is a reference and in [const_formals] when it points to a const value (CType_decl.ml
     get_method_params: is_reference, is_pointer_to_const; cMethod_trans.ml get_param_indices) *)
  let attrs ~classes ~mk_pname ~this ~is_defined =
    let* params =
      let* n = int_in 0 2 in
      G.all
        (List.init n ~f:(fun i ->
             let* kind = G.of_list (kinds ~lang ~classes ~local:false) in
             let+ typ = typ_of_kind ~lang ~classes kind in
             (formal_name ~lang i, typ, kind) ) )
    in
    let pname = mk_pname (List.map params ~f:snd3) in
    let is_method = Option.is_some this in
    let* is_cpp_const_member_fun = if is_method then bool else return false in
    (* the receiver of a const member function points to a const object (CType_decl.ml
       param_type_of_qual_type: Typ.set_ptr_to_const) *)
    let this_formal =
      Option.map this ~f:(fun cls ->
          let this_typ = Typ.mk_ptr (Typ.mk_struct cls) in
          ( Mangled.from_string "this"
          , (if is_cpp_const_member_fun then Typ.set_ptr_to_const this_typ else this_typ)
          , Scalar ) )
    in
    let all_params = Option.to_list this_formal @ params in
    let formals = List.map all_params ~f:(fun (name, typ, _) -> (name, typ, Annot.Item.empty)) in
    let indices_where f =
      List.filter_mapi all_params ~f:(fun i (_, typ, kind) -> Option.some_if (f typ kind) i)
    in
    let reference_formals =
      indices_where (fun _ kind -> match kind with Reference -> true | _ -> false)
    in
    let const_formals =
      indices_where (fun typ kind ->
          match kind with Pointer | Reference -> is_pointer_to_const typ | _ -> false )
    in
    let method_flag = if is_method then bool else return false in
    let* locals =
      let* n = int_in 0 3 in
      G.all (List.init n ~f:(var_data ~lang ~classes))
    in
    (* a temporary the frontend makes, named with its own id (cVar_decl.ml mk_temp_sil_var:
       Pvar.mk_tmp, whose id the local records, ProcAttributes.default_var_data) *)
    let* temporary =
      G.option
        (let+ typ = typ ~lang ~classes in
         ProcAttributes.default_var_data (Pvar.mk_tmp "__temp_construct_" pname) typ )
    in
    let locals = locals @ Option.to_list temporary in
    (* a function returning a record by value returns it through a last pointer formal
       [__return_param] and returns void (CType_decl.ml get_return_val_and_param_types,
       should_add_return_param) *)
    let* return_param =
      if is_method || List.is_empty classes then return None
      else G.weighted_union [(3., return None); (1., G.map (G.of_list classes) ~f:Option.some)]
    in
    let formals =
      formals
      @ Option.value_map return_param ~default:[] ~f:(fun cls ->
          [(Mangled.from_string "__return_param", Typ.mk_ptr (Typ.mk_struct cls), Annot.Item.empty)] )
    in
    let indices = List.init (List.length formals) ~f:Fn.id in
    let* access =
      if is_method then G.of_list ProcAttributes.[Default; Public; Private; Protected]
      else return ProcAttributes.Default
    and* unused_formals = subset indices
    and* is_cpp_copy_assignment = method_flag
    and* is_cpp_copy_ctor = method_flag
    and* is_cpp_coroutine = bool
    and* is_cpp_virtual = method_flag
    and* is_override = method_flag
    and* is_cpp_move_ctor = method_flag
    and* is_cpp_empty_user_ctor = method_flag
    and* is_static_ctor = bool
    and* is_cpp_deleted = method_flag
    and* is_cpp_implicit = method_flag
    and* is_no_return = bool
    and* is_clang_variadic = bool
    and* sentinel_attr = option (G.both (int_in 0 3) (int_in 0 1))
    and* loc = location ~lang file
    and* loc_instantiated = option (location ~lang file)
    and* ret_type = G.union [return StdTyp.void; scalar ~lang; typ ~lang ~classes]
    and* is_ret_type_pod = bool
    and* is_ret_constexpr = bool
    and* cpp_constructor_is_nothrow = option bool
    and* scalar_indexed = bool in
    let ret_type = if Option.is_some return_param then StdTyp.void else ret_type in
    (* a method returning a reference to a scalar it indexes in its record records the record
       and the element type (cMethod_trans.ml scalar_indexed_return) *)
    let cpp_scalar_indexed_return =
      match (this, ret_type.Typ.desc) with
      | Some cls, Tptr (({desc= Tint _ | Tfloat _} as element), Pk_lvalue_reference)
        when scalar_indexed ->
          Some (cls, element)
      | _ ->
          None
    in
    return
      { (ProcAttributes.default file pname) with
        access
      ; formals
      ; const_formals
      ; reference_formals
      ; unused_formals
      ; is_cpp_const_member_fun
      ; is_cpp_copy_assignment
      ; is_cpp_copy_ctor
      ; is_cpp_coroutine
      ; is_cpp_virtual
      ; is_override
      ; is_cpp_move_ctor
      ; is_cpp_empty_user_ctor
      ; is_static_ctor
      ; is_cpp_deleted
      ; is_cpp_implicit
      ; is_defined
      ; is_no_return
      ; is_clang_variadic
      ; sentinel_attr
      ; clang_method_kind= (if is_method then CPP_INSTANCE else C_FUNCTION)
      ; loc
      ; loc_instantiated
      ; locals= (if is_defined then locals else [])
      ; ret_type
      ; is_ret_type_pod
      ; is_ret_constexpr
      ; cpp_constructor_is_nothrow
      ; has_added_return_param= Option.is_some return_param
      ; cpp_scalar_indexed_return }


  let program =
    let* nb_classes = int_in 0 2 in
    let* classes = G.all (List.init nb_classes ~f:class_name) in
    (* every class has one method; two C functions besides; one declared callee *)
    let procs_names =
      List.map classes ~f:(fun cls -> (method_name cls 0, Some cls))
      @ [(function_name 0, None); (function_name 1, None)]
    in
    let* declared = attrs ~classes ~mk_pname:(function_name 9) ~this:None ~is_defined:false in
    let callees = [declared] in
    let* procs =
      G.all
        (List.map procs_names ~f:(fun (mk_pname, this) ->
             let* attrs = attrs ~classes ~mk_pname ~this ~is_defined:true in
             let+ body =
               body ~lang ~file ~proc_loc:attrs.ProcAttributes.loc
                 ~locals:attrs.ProcAttributes.locals ~pname:attrs.ProcAttributes.proc_name ~callees
             in
             {Program.attrs; body= Some body} ) )
    in
    let* structs =
      G.all
        (List.map classes ~f:(fun name ->
             let+ fields =
               let* n = int_in 0 3 in
               G.all (List.init n ~f:(field name))
             and+ is_trivially_copyable = bool
             and+ has_no_move_operations = bool
             (* a class (not a struct) is annotated as one, and a class of scalars is marked dense
                (CType_decl.ml add_types_from_decl_to_tenv) *)
             and+ annots =
               G.of_list
                 [ Annot.Item.empty
                 ; Annot.Class.cpp
                 ; Annot.Class.cpp @ [Struct.dense_scalar_layout]
                 ; [Struct.dense_scalar_layout] ]
             in
             { Program.name
             ; fields
             ; statics= []
             ; supers= []
             ; methods=
                 List.filter_map procs ~f:(fun {Program.attrs= {proc_name}} ->
                     Option.some_if
                       (Option.exists
                          (Procname.get_class_type_name proc_name)
                          ~f:(Typ.Name.equal name) )
                       proc_name )
             ; objc_protocols= []
             ; exported_objc_methods= []
             ; annots
             ; class_info= CppClassInfo {is_trivially_copyable; has_no_move_operations}
             ; source_file= Some file
             ; dummy= false } ) )
    in
    (* a global array the first defined procedure writes through an index: clang records a global
       of array or struct type a procedure names in its globals (cTrans.ml var_deref_trans:
       CContext.add_global), and the element through Lindex *)
    let* global =
      G.option
        (let* elt = scalar ~lang in
         let* length = int_in 1 8 in
         let* is_const = bool and* is_static_global = bool and* is_thread_local = bool in
         let pvar =
           Pvar.mk_global_exhaustive ~is_constexpr:false ~is_ice:false ~is_pod:true
             ~is_static_local:false ~is_static_global ~is_constant_array:is_const ~is_const
             ~is_volatile:false ~is_weak:false ~is_thread_local ~translation_unit:(Some file)
             ~template_args:NoTemplate (Mangled.from_string "garray")
         in
         (* the stride clang records for a C array: the size of its element, on LP64 *)
         let stride =
           match elt.Typ.desc with
           | Tint (IChar | ISChar | IUChar | IBool) ->
               1
           | Tint (IShort | IUShort) ->
               2
           | Tint (IInt | IUInt) | Tfloat FFloat ->
               4
           | Tint (I128 | IU128) | Tfloat FLongDouble ->
               16
           | _ ->
               8
         in
         let typ = Typ.mk_array ~length:(IntLit.of_int length) ~stride:(IntLit.of_int stride) elt in
         let+ index = int_in 0 (length - 1) and+ value = value ~lang elt in
         (pvar, typ, elt, index, value) )
    in
    let procs =
      match (global, procs) with
      | Some (pvar, typ, elt, index, value), {Program.attrs; body= Some body} :: rest ->
          (* the write is the node's first instruction, at the node's location *)
          let write (node : Program.node) =
            Sil.Store
              { e1= Exp.Lindex (Lvar pvar, Exp.int (IntLit.of_int index))
              ; typ= elt
              ; e2= value
              ; loc= node.loc }
          in
          let nodes =
            List.mapi body.nodes ~f:(fun i (node : Program.node) ->
                if Int.equal i 1 then {node with instrs= write node :: node.instrs} else node )
          in
          {Program.attrs= {attrs with globals= [(pvar, typ)]}; body= Some {body with nodes}} :: rest
      | _ ->
          procs
    in
    (* a struct the translation unit only declares ([struct Fwd;]) is in the type environment as a
       dummy (CType_decl.ml add_types_from_decl_to_tenv: Tenv.mk_struct ~dummy:true); a procedure
       names it through a pointer *)
    let* forward = bool in
    let fwd =
      Typ.CppClass
        {name= QualifiedCppName.of_list ["Fwd"]; template_spec_info= NoTemplate; is_union= false}
    in
    let procs, structs =
      match procs with
      | ({Program.attrs} as first) :: rest when forward ->
          let fwd_local =
            ProcAttributes.default_var_data
              (Pvar.mk (Mangled.mangled "fwd" "fwd") attrs.proc_name)
              (Typ.mk_ptr (Typ.mk_struct fwd))
          in
          ( {first with attrs= {attrs with locals= attrs.locals @ [fwd_local]}} :: rest
          , structs
            @ [ { Program.name= fwd
                ; fields= []
                ; statics= []
                ; supers= []
                ; methods= []
                ; objc_protocols= []
                ; exported_objc_methods= []
                ; annots= Annot.Item.empty
                ; class_info= NoInfo
                ; source_file= None
                ; dummy= true } ] )
      | _ ->
          (procs, structs)
    in
    return
      { Program.lang
      ; sil_source_file= Some file
      ; structs
      ; procs= procs @ [{Program.attrs= declared; body= None}] }
end

(** Java programs: classes with their methods, as the Java frontend captures them *)
module JavaGen = struct
  open Gen

  let lang = Textual.Lang.Java

  let file = SourceFile.create ~check_abs_path:false "Gen.java"

  let class_name i = Typ.Name.Java.from_string (F.sprintf "gen.C%d" i)

  (* annotations, with the element values the Java frontend translates (jAnnotation.ml
     translate_value_exn: strings, booleans, enum constants, arrays, classes) *)
  let annotation =
    let param name value = {Annot.name= Some name; value} in
    G.of_list
      [ Annot.Item.empty
      ; [Annot.nullable]
      ; [{Annot.class_name= "gen.Marker"; parameters= []}]
      ; [ { Annot.class_name= "gen.Param"
          ; parameters= [param "value" (Str "v"); param "flag" (Bool true)] } ]
      ; [ { Annot.class_name= "gen.Kinds"
          ; parameters=
              [ param "kind"
                  (Enum {class_typ= Typ.mk_struct (Typ.Name.Java.from_string "gen.Kind"); value= "A"}
                  )
              ; param "other"
                  (Enum
                     {class_typ= Typ.mk_struct (Typ.Name.Java.from_string "gen.Other"); value= "B"}
                  )
              ; param "items" (Array [Str "a"; Str "b"])
              ; param "type" (Class (Typ.mk_struct (Typ.Name.Java.from_string "gen.C0"))) ] } ] ]


  let field cls j =
    let+ typ = typ ~lang ~classes:[cls] and+ annot = annotation in
    Struct.mk_field ~annot (Fieldname.make cls (F.sprintf "f%d" j)) typ


  let attrs ~classes ~cls ~method_name ~is_defined =
    let* kind = G.of_list Procname.Java.[Non_Static; Static] in
    let* params =
      let* n = int_in 0 2 in
      G.all (List.init n ~f:(fun _ -> typ ~lang ~classes))
    in
    let* ret_type = G.union [return StdTyp.void; typ ~lang ~classes] in
    let pname =
      Procname.make_java ~class_name:cls ~return_type:(Some ret_type) ~method_name
        ~parameters:params ~kind
    in
    let* param_annots = G.all (List.map params ~f:(fun _ -> annotation)) in
    (* a declared method's parameters are named after the method (jTrans.ml
       formals_from_signature: [<method>_arg_<i>]), a defined one's by their source names *)
    let formals =
      List.mapi (List.zip_exn params param_annots) ~f:(fun i (typ, annot) ->
          let name =
            if is_defined then formal_name ~lang i
            else Mangled.from_string (F.sprintf "%s_arg_%d" method_name i)
          in
          (name, typ, annot) )
    in
    let formals =
      match kind with
      | Procname.Java.Non_Static ->
          (Mangled.from_string "this", Typ.mk_ptr (Typ.mk_struct cls), Annot.Item.empty) :: formals
      | Procname.Java.Static ->
          formals
    in
    let* locals =
      let* n = int_in 0 3 in
      G.all (List.init n ~f:(var_data ~lang ~classes))
    in
    let* access = G.of_list ProcAttributes.[Default; Public; Private; Protected]
    and* exceptions = subset ["java.io.IOException"; "java.lang.InterruptedException"]
    and* is_bridge_method = bool
    and* is_synthetic_method = bool
    and* is_java_synchronized_method = bool
    and* loc = location ~lang file
    and* ret_annots = annotation in
    (* The only procedures without a body in a Java capture's cfg are its native methods
       (jTrans.ml create_native_procdesc: native, bridge, synthetic, no location, never
       synchronized); the attributes of the callees it does not define are stored apart
       (jMain.ml store_callee_attributes), not in the cfg *)
    return
      { (ProcAttributes.default file pname) with
        access
      ; exceptions
      ; formals
      ; is_bridge_method
      ; is_synthetic_method
      ; is_java_synchronized_method= is_defined && is_java_synchronized_method
      ; is_native= not is_defined
      ; is_defined
      ; loc= (if is_defined then loc else Location.none file)
      ; locals= (if is_defined then locals else [])
      ; ret_type
      ; ret_annots }


  let program =
    let* nb_classes = int_in 1 3 in
    let classes = List.init nb_classes ~f:class_name in
    let* declared =
      attrs ~classes ~cls:(List.hd_exn classes) ~method_name:"ext" ~is_defined:false
    in
    let callees = [declared] in
    let* procs =
      G.all
        (List.map classes ~f:(fun cls ->
             let* attrs = attrs ~classes ~cls ~method_name:"m" ~is_defined:true in
             let+ body =
               body ~lang ~file ~proc_loc:attrs.ProcAttributes.loc
                 ~locals:attrs.ProcAttributes.locals ~pname:attrs.ProcAttributes.proc_name ~callees
             in
             {Program.attrs; body= Some body} ) )
    in
    let procs = procs @ [{Program.attrs= declared; body= None}] in
    let+ structs =
      G.all
        (List.mapi classes ~f:(fun i name ->
             let+ fields =
               let* n = int_in 0 2 in
               G.all (List.init n ~f:(field name))
             and+ statics =
               let* n = int_in 0 1 in
               G.all (List.init n ~f:(fun j -> field name (j + 5)))
             and+ kind =
               G.of_list ([Interface; AbstractClass; NormalClass] : Struct.java_class_kind list)
             and+ loc = option (location ~lang file)
             and+ annots = annotation
             and+ supers =
               if Int.equal i 0 then return []
               else G.map (G.of_list (List.take classes i)) ~f:(fun s -> [s])
             in
             { Program.name
             ; fields
             ; statics
             ; supers
             ; methods=
                 List.filter_map procs ~f:(fun {Program.attrs= {proc_name}} ->
                     Option.some_if
                       (Option.exists
                          (Procname.get_class_type_name proc_name)
                          ~f:(Typ.Name.equal name) )
                       proc_name )
             ; objc_protocols= []
             ; exported_objc_methods= []
             ; annots
             ; class_info= JavaClassInfo {kind; loc}
             ; source_file= None
             ; dummy= false } ) )
    in
    {Program.lang; sil_source_file= None; structs; procs}
end

(** Objective-C programs: classes, protocols, methods and blocks, as the clang frontend captures a
    .m file *)
module ObjcGen = struct
  open Gen

  let lang = Textual.Lang.C

  let file = SourceFile.create ~check_abs_path:false "gen.m"

  let class_name i = Typ.Name.Objc.from_string (F.sprintf "OC%d" i)

  let protocol_name i =
    Typ.Name.Objc.protocol_from_qual_name (QualifiedCppName.of_qual_string (F.sprintf "P%d" i))


  (* an object pointer of a lifetime clang reads from its qualifier (cType_to_sil_type.ml
     pointer_attribute_of_objc_attribute); [__autoreleasing] qualifies the object of an out
     parameter, [NSError* __autoreleasing*] *)
  let object_ptr ~classes =
    let* name = G.of_list classes in
    let* ptr_kind = G.of_list Typ.[Pk_pointer; Pk_objc_weak; Pk_objc_unsafe_unretained] in
    let obj = Typ.mk_ptr ~ptr_kind (Typ.mk_struct name) in
    G.weighted_union
      [ (4., return obj)
      ; (1., return (Typ.mk_ptr (Typ.mk_ptr ~ptr_kind:Pk_objc_autoreleasing (Typ.mk_struct name))))
      ]


  (* a block pointer: a pointer to a function type, of a nullability clang reads from the block
     type (cType_to_sil_type.ml block_pointer_attr_of_attr_info) *)
  let block_ptr =
    let* ptr_kind = G.of_list Typ.[Pk_pointer; Pk_objc_nullable_block; Pk_objc_nonnull_block] in
    let+ params_type = G.list_with_length ~length:1 (scalar ~lang)
    and+ return_type = G.union [return StdTyp.void; scalar ~lang] in
    Typ.mk_ptr ~ptr_kind (Typ.mk (Tfun (Some {params_type; return_type})))


  let value_typ ~classes = G.union [scalar ~lang; object_ptr ~classes]

  (* an instance variable (cField_decl.ml build_sil_field): its property attributes, plus [Weak]
     when its type is a weak or unsafe_unretained pointer; it is a weak field when [Weak] is among
     them *)
  let field ~classes cls j =
    let* name = G.of_list classes in
    let* ptr_kind = G.of_list Typ.[Pk_pointer; Pk_objc_weak; Pk_objc_unsafe_unretained] in
    let+ props = G.of_list Struct.[[]; [Copy]; [Strong]; [Weak]] in
    let typ = Typ.mk_ptr ~ptr_kind (Typ.mk_struct name) in
    let has a l = List.mem l a ~equal:Struct.equal_objc_property_attribute in
    let props =
      match ptr_kind with
      | (Typ.Pk_objc_weak | Typ.Pk_objc_unsafe_unretained) when not (has Struct.Weak props) ->
          Struct.Weak :: props
      | _ ->
          props
    in
    Struct.mk_field ~objc_property_attributes:props
      (Fieldname.make ~is_weak:(has Struct.Weak props) cls (F.sprintf "_f%d" j))
      typ


  let method_name cls name kind params =
    Procname.ObjC_Cpp
      (Procname.ObjC_Cpp.make cls name kind NoTemplate
         (List.map params ~f:Procname.Parameter.of_typ) )


  (* the facts clang records of an Objective-C method or a block: an instance method's receiver
     [self] (CType_decl.ml get_class_param: OBJC_INSTANCE only), its parameters named with their
     position, whether the translation unit is compiled with ARC (one flag for the whole file:
     Capture.ml tudi_is_objc_arc_on, cMethod_trans.ml), the field an accessor reads or writes
     (cFrontend_decl.ml set_objc_accessor_attr, CAddImplicitGettersSetters.ml), and its kind from
     its name (Derived) *)
  let attrs ~arc ~pname ~self ~params ~ret_type ~is_defined ~locals ~accessor ~captured
      ~block_as_arg =
    let* loc = location ~lang file in
    let formals =
      Option.to_list
        (Option.map self ~f:(fun cls ->
             (Mangled.from_string "self", Typ.mk_ptr (Typ.mk_struct cls), Annot.Item.empty) ) )
      @ List.mapi params ~f:(fun i typ -> (formal_name ~lang i, typ, Annot.Item.empty))
    in
    let clang_method_kind : ClangMethodKind.t =
      match (pname : Procname.t) with
      | Block _ ->
          BLOCK
      | ObjC_Cpp {kind= ObjCClassMethod} ->
          OBJC_CLASS
      | _ ->
          OBJC_INSTANCE
    in
    return
      { (ProcAttributes.default file pname) with
        formals
      ; is_defined
      ; is_objc_arc_on= arc
      ; objc_accessor= accessor
      ; block_as_arg_attributes= block_as_arg
      ; captured
      ; clang_method_kind
      ; loc
      ; locals= (if is_defined then locals else [])
      ; ret_type }


  (* a local of a method: an object, a scalar, or the block it builds; [__block] ones are modified
     in a block (cVar_decl.ml has_block_attribute) *)
  let var_data ~name ~typ ~modify_in_block =
    { ProcAttributes.name
    ; typ
    ; modify_in_block
    ; is_constexpr= false
    ; is_declared_unused= false
    ; is_empty_pod_reference_only= false
    ; is_structured_binding= false
    ; has_cleanup_attribute= false
    ; tmp_id= None }


  let local ~classes i =
    let+ typ = value_typ ~classes and+ modify_in_block = bool in
    var_data ~name:(local_name ~lang i) ~typ ~modify_in_block


  (* The variables a block captures, of the method [owner] that builds it, as clang records them
     (cTrans.ml blockExpr_trans, CVar_decl.captured_vars_from_block_info): a [__block] variable by
     reference, with a reference type, another by value; where each comes from; the context the
     capture-time pass (checkers/ComputeCapturedInfo.ml, --compute-captured-context) adds *)
  let captures ~owner ~(owner_formals : (Mangled.t * Typ.t * Annot.Item.t) list)
      ~(locals : ProcAttributes.var_data list) =
    let candidates =
      List.map owner_formals ~f:(fun (name, typ, _) -> (name, typ, false, true))
      @ List.map locals ~f:(fun (v : ProcAttributes.var_data) ->
          (v.name, v.typ, v.modify_in_block, false) )
    in
    let* chosen = subset candidates in
    G.all
      (List.map chosen ~f:(fun (name, typ, by_ref, is_formal) ->
           let* from_loc = location ~lang file in
           let* context_info =
             G.option
               (let* is_checked_for_null = bool in
                let+ is_internal_pointer_of =
                  G.option (G.of_list [Typ.mk_ptr StdTyp.char; Typ.mk_ptr StdTyp.int])
                in
                {CapturedVar.is_checked_for_null; is_internal_pointer_of} )
           in
           let capture_mode, typ =
             if by_ref then (CapturedVar.ByReference, Typ.mk (Tptr (typ, Pk_lvalue_reference)))
             else (CapturedVar.ByValue, typ)
           in
           return
             { CapturedVar.pvar= Pvar.mk name owner
             ; typ
             ; capture_mode
             ; captured_from=
                 Some {loc= from_loc; is_formal= (if is_formal then Some owner else None)}
             ; context_info } ) )


  let program =
    let* arc = bool in
    let* nb_classes = int_in 1 2 in
    let classes = List.init nb_classes ~f:class_name in
    let* nb_protocols = int_in 0 2 in
    let protocols = List.init nb_protocols ~f:protocol_name in
    (* [run:] takes a block; a method of the first class that the file declares *)
    let* run_block_typ = block_ptr in
    let run_pname = method_name (List.hd_exn classes) "run:" ObjCInstanceMethod [run_block_typ] in
    let* run =
      attrs ~arc ~pname:run_pname
        ~self:(Some (List.hd_exn classes))
        ~params:[run_block_typ] ~ret_type:StdTyp.void ~is_defined:false ~locals:[] ~accessor:None
        ~captured:[] ~block_as_arg:None
    in
    (* [go:], another method of the first class that takes the block *)
    let go_pname = method_name (List.hd_exn classes) "go:" ObjCInstanceMethod [run_block_typ] in
    let* go =
      attrs ~arc ~pname:go_pname
        ~self:(Some (List.hd_exn classes))
        ~params:[run_block_typ] ~ret_type:StdTyp.void ~is_defined:false ~locals:[] ~accessor:None
        ~captured:[] ~block_as_arg:None
    in
    let* per_class =
      G.all
        (List.mapi classes ~f:(fun k cls ->
             let* fields =
               let* n = int_in 0 2 in
               G.all (List.init n ~f:(field ~classes cls))
             in
             (* [m:], defined, which builds a block and passes it to [run:] *)
             let* params = G.list_with_length ~length:1 (value_typ ~classes) in
             let m_pname = method_name cls "m:" ObjCInstanceMethod params in
             let* locals =
               let* n = int_in 0 2 in
               G.all (List.init n ~f:(local ~classes))
             in
             let block_local =
               var_data ~name:(local_name ~lang 9) ~typ:run_block_typ ~modify_in_block:false
             in
             let* m =
               attrs ~arc ~pname:m_pname ~self:(Some cls) ~params ~ret_type:StdTyp.void
                 ~is_defined:true ~locals:(locals @ [block_local]) ~accessor:None ~captured:[]
                 ~block_as_arg:None
             in
             let* line = int_in 1 900 in
             (* named after its file and line, with the hash of clang's mangled name of the block,
                unique to it (cAst_utils.ml create_objc_block_name) *)
             let block_name = F.sprintf "%sgen.m:%d" Config.anonymous_block_prefix line in
             let clang_mangled =
               F.sprintf "__%d-[%s m:]_block_invoke" line (Typ.Name.to_string cls)
             in
             let block_pname =
               Procname.Block
                 { class_name= Some cls
                 ; name= block_name
                 ; mangled= String.prefix (Utils.string_crc_hex32 clang_mangled) 8 }
             in
             let* captured =
               captures ~owner:m_pname ~owner_formals:m.ProcAttributes.formals ~locals
             in
             (* the method [m:] passes the block to, which the block's attributes may record *)
             let* target = G.of_list [run_pname; go_pname] in
             let* block_as_arg =
               G.option
                 (let+ passed_as_noescape_block = bool and+ in_outer_block = bool in
                  {ProcAttributes.passed_to= target; passed_as_noescape_block; in_outer_block} )
             in
             (* the block has the parameters and the result of its block pointer's function type *)
             let block_params, block_ret =
               match run_block_typ.Typ.desc with
               | Tptr ({desc= Tfun (Some {params_type; return_type})}, _) ->
                   (params_type, return_type)
               | _ ->
                   ([], StdTyp.void)
             in
             let* block =
               attrs ~arc ~pname:block_pname ~self:None ~params:block_params ~ret_type:block_ret
                 ~is_defined:true ~locals:[] ~accessor:None ~captured ~block_as_arg
             in
             (* [+make], a class method *)
             let make_pname = method_name cls "make" ObjCClassMethod [] in
             let* make =
               attrs ~arc ~pname:make_pname ~self:None ~params:[]
                 ~ret_type:(Typ.mk_ptr (Typ.mk_struct cls))
                 ~is_defined:true ~locals:[] ~accessor:None ~captured:[] ~block_as_arg:None
             in
             (* the getter and setter of the first field, as clang synthesizes them *)
             let* accessors =
               match fields with
               | [] ->
                   return []
               | (f : Struct.field) :: _ ->
                   (* the property [p] of the ivar [_p]: getter [p], setter [setP:] *)
                   let property =
                     String.chop_prefix_exn (Fieldname.get_field_name f.name) ~prefix:"_"
                   in
                   let getter = method_name cls property ObjCInstanceMethod [] in
                   let setter =
                     method_name cls
                       ("set" ^ String.capitalize property ^ ":")
                       ObjCInstanceMethod [f.typ]
                   in
                   let* g =
                     attrs ~arc ~pname:getter ~self:(Some cls) ~params:[] ~ret_type:f.typ
                       ~is_defined:true ~locals:[] ~accessor:(Some (Objc_getter f)) ~captured:[]
                       ~block_as_arg:None
                   in
                   let+ s =
                     attrs ~arc ~pname:setter ~self:(Some cls) ~params:[f.typ] ~ret_type:StdTyp.void
                       ~is_defined:true ~locals:[] ~accessor:(Some (Objc_setter f)) ~captured:[]
                       ~block_as_arg:None
                   in
                   [g; s]
             in
             return (k, cls, fields, m, block, make, accessors, target) ) )
    in
    let procs_of (_, cls, _, m, block, make, accessors, target) =
      (cls, m, block, make, accessors, target)
    in
    let* procs =
      G.all
        (List.concat_map per_class ~f:(fun c ->
             let cls, m, block, make, accessors, target = procs_of c in
             (* [m:]: load what the block captures, store the block, pass it to [run:], call it;
                read a property through its getter *)
             let owner_body =
               let* loc = location ~lang file in
               let* iloc = instr_location ~lang loc in
               let self_pvar = Pvar.mk (Mangled.from_string "self") m.ProcAttributes.proc_name in
               let self_typ = Typ.mk_ptr (Typ.mk_struct cls) in
               let blk_pvar = Pvar.mk (local_name ~lang 9) m.ProcAttributes.proc_name in
               let loads, captured_vars =
                 List.map block.ProcAttributes.captured ~f:(fun (cv : CapturedVar.t) ->
                     match cv.capture_mode with
                     | ByReference ->
                         ([], (Exp.Lvar cv.pvar, cv))
                     | ByValue ->
                         let id = Ident.create_fresh Ident.knormal in
                         ([Sil.Load {id; e= Lvar cv.pvar; typ= cv.typ; loc= iloc}], (Exp.Var id, cv)) )
                 |> List.unzip
               in
               let store =
                 Sil.Store
                   { e1= Lvar blk_pvar
                   ; typ= run_block_typ
                   ; e2= Closure {name= block.ProcAttributes.proc_name; captured_vars}
                   ; loc= iloc }
               in
               let self_id = Ident.create_fresh Ident.knormal
               and blk_id = Ident.create_fresh Ident.knormal in
               (* a message to an instance is virtual unless it goes to [super]
                  (cMethod_trans.ml get_method_name_from_clang: MCVirtual / MCNoVirtual) *)
               let* virtual_send = bool in
               let send =
                 Sil.Call
                   ( (Ident.create_fresh Ident.knormal, StdTyp.void)
                   , Const (Cfun target)
                   , [(Var self_id, self_typ); (Var blk_id, run_block_typ)]
                   , iloc
                   , {CallFlags.default with cf_virtual= virtual_send} )
               in
               (* calling a block: the builtin [__call_objc_block] with the block pointer, typed by
                  its function type, before the arguments (cTrans.ml create_call_instr,
                  callExpr_trans: cf_is_objc_block) *)
               let block_param_typ = List.hd_exn block.ProcAttributes.formals |> snd3 in
               let* block_arg = value ~lang block_param_typ in
               let fun_typ =
                 match run_block_typ.Typ.desc with Tptr (t, _) -> t | _ -> run_block_typ
               in
               let call_block =
                 Sil.Call
                   ( (Ident.create_fresh Ident.knormal, Typ.mk block.ProcAttributes.ret_type.desc)
                   , Const (Cfun BuiltinDecl.__call_objc_block)
                   , [(Var blk_id, fun_typ); (block_arg, block_param_typ)]
                   , iloc
                   , {CallFlags.default with cf_is_objc_block= true} )
               in
               (* a property read: a call of its getter (cTrans.ml, is_objc_getter_setter_call) *)
               let property_read =
                 match accessors with
                 | (g : ProcAttributes.t) :: _ ->
                     let self_id' = Ident.create_fresh Ident.knormal in
                     [ Sil.Load {id= self_id'; e= Lvar self_pvar; typ= self_typ; loc= iloc}
                     ; Sil.Call
                         ( (Ident.create_fresh Ident.knormal, g.ret_type)
                         , Const (Cfun g.proc_name)
                         , [(Var self_id', self_typ)]
                         , iloc
                         , {CallFlags.default with cf_virtual= true; cf_is_objc_getter_setter= true}
                         ) ]
                 | [] ->
                     []
               in
               let* exit_loc = location ~lang file in
               let* pool = bool in
               let node kind loc instrs = {Program.kind; loc; instrs} in
               let message =
                 node (Stmt_node (MessageCall "run:")) loc
                   ( [ Sil.Load {id= self_id; e= Lvar self_pvar; typ= self_typ; loc= iloc}
                     ; Sil.Load {id= blk_id; e= Lvar blk_pvar; typ= run_block_typ; loc= iloc} ]
                   @ [send; call_block] @ property_read )
               in
               (* [@autoreleasepool { ... }]: a node calling the pool's push opens the block, one
                  calling its pop closes it, the push node's code block exit
                  (cTrans.ml objCAutoreleasePoolStmt_trans) *)
               let pool_call pname =
                 node
                   (Stmt_node (Call (Procname.to_string pname)))
                   loc
                   [ Sil.Call
                       ( (Ident.create_fresh Ident.knormal, StdTyp.void)
                       , Const (Cfun pname)
                       , []
                       , iloc
                       , CallFlags.default ) ]
               in
               let start = node Start_node m.ProcAttributes.loc [] in
               let decl = node (Stmt_node DeclStmt) loc (List.concat loads @ [store]) in
               let exit = node Exit_node exit_loc [] in
               (* created as clang does: start, exit, then the statements from the last (the
                  pool's push and pop before its body) *)
               if pool then
                 return
                   { Program.nodes=
                       [ start
                       ; decl
                       ; pool_call BuiltinDecl.objc_autorelease_pool_push
                       ; message
                       ; pool_call BuiltinDecl.objc_autorelease_pool_pop
                       ; exit ]
                   ; succs= [(4, [5], []); (3, [4], []); (2, [3], []); (1, [2], []); (0, [1], [])]
                   ; creation= [0; 5; 2; 4; 3; 1]
                   ; code_block_exits= [(2, 4)] }
               else
                 return
                   { Program.nodes= [start; decl; message; exit]
                   ; succs= [(2, [3], []); (1, [2], []); (0, [1], [])]
                   ; creation= [0; 3; 2; 1]
                   ; code_block_exits= [] }
             in
             let simple (attrs : ProcAttributes.t) =
               let+ body =
                 body ~lang ~file ~proc_loc:attrs.loc ~locals:attrs.locals ~pname:attrs.proc_name
                   ~callees:[]
               in
               {Program.attrs; body= Some body}
             in
             (let+ b = owner_body in
              {Program.attrs= m; body= Some b} )
             :: simple block :: simple make :: List.map accessors ~f:simple ) )
    in
    (* a class lists the methods its interface declares or its implementation defines
       (objcInterface_decl.ml get_methods); [run:] is declared by the first class *)
    let class_methods cls =
      List.filter_map
        (procs @ [{Program.attrs= run; body= None}; {Program.attrs= go; body= None}])
        ~f:(fun {Program.attrs= {proc_name}} ->
          match proc_name with
          | ObjC_Cpp {class_name} when Typ.Name.equal class_name cls ->
              Some proc_name
          | _ ->
              None )
    in
    let+ structs =
      G.all
        (List.map per_class ~f:(fun (k, cls, fields, _, _, _, _, _) ->
             let methods = class_methods cls in
             let+ objc_protocols = subset protocols and+ exported_objc_methods = subset methods in
             { Program.name= cls
             ; fields
             ; statics= []
             ; supers= (if Int.equal k 0 then [] else [class_name (k - 1)])
             ; methods
             ; objc_protocols
             ; exported_objc_methods
             ; annots= Annot.Class.objc
             ; class_info= NoInfo
             ; source_file= Some file
             ; dummy= false } ) )
    in
    (* a protocol has no fields, methods or source file (objcProtocol_decl.ml) *)
    let protocol_structs =
      List.map protocols ~f:(fun name ->
          { Program.name
          ; fields= []
          ; statics= []
          ; supers= []
          ; methods= []
          ; objc_protocols= []
          ; exported_objc_methods= []
          ; annots= Annot.Item.empty
          ; class_info= NoInfo
          ; source_file= None
          ; dummy= false } )
    in
    { Program.lang
    ; sil_source_file= Some file
    ; structs= structs @ protocol_structs
    ; procs= procs @ [{Program.attrs= run; body= None}; {Program.attrs= go; body= None}] }
end

let objc_programs = [("Objective-C", ObjcGen.program)]

let generators = [("C/C++", CGen.program); ("Java", JavaGen.program)] @ objc_programs

let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg; tenv} : TextualParser.TextualFile.sil), _) -> (cfg, tenv))
  |> Result.map_error ~f:snd


(** The names the reader gives a native object, where they differ: the documented renamings. A
    template specialization without arguments reads back as a plain class (T1); a union template
    specialization as a non-union (T2); an Objective-C method a parameter of which has a pointer
    kind names that parameter by its class (O5). *)
module Renaming = struct
  type family = T1 | T2 | O5

  let equal_family (a : family) b = Poly.equal a b

  let task = function
    | T1 ->
        "textual_pt_t1_empty_template_spec"
    | T2 ->
        "textual_pt_t2_union_template_spec"
    | O5 ->
        "textual_pt_o5_objc_param_kind_procname"


  let all = [T1; T2; O5]

  let rename_name families (name : Typ.name) : Typ.name =
    let active f = List.mem families f ~equal:equal_family in
    match name with
    | CppClass {name; template_spec_info= Template {args= []}} when active T1 ->
        CppClass {name; template_spec_info= NoTemplate; is_union= false}
    | CppClass ({template_spec_info= Template {args= _ :: _}; is_union= true} as cpp) when active T2
      ->
        CppClass {cpp with is_union= false}
    | _ ->
        name


  (* a procedure's expected name: its class renamed, and (O5) a parameter of an Objective-C
     method that is a [__weak] pointer to a class named by that class. The reader rebuilds a
     method's parameters from its formals' types read without the formals' attributes
     (TextualSil.objc_procname_of_unique_name), and a weak pointer's kind is such an attribute; a
     native parameter is named only for a [*] pointer to a class (Procname.Parameter.of_typ) *)
  let rename_procname families ~(formals : Typ.t list) (pname : Procname.t) : Procname.t =
    match pname with
    | ObjC_Cpp {class_name; kind; method_name; parameters; template_args} ->
        let parameters =
          if
            List.mem families O5 ~equal:equal_family
            && Int.equal (List.length parameters) (List.length formals)
          then
            List.map2_exn parameters formals ~f:(fun parameter (formal : Typ.t) ->
                match (parameter, formal.desc) with
                | None, Tptr ({desc= Tstruct cls}, Pk_objc_weak) ->
                    Some cls
                | _ ->
                    parameter )
          else parameters
        in
        let parameters = List.map parameters ~f:(Option.map ~f:(rename_name families)) in
        Procname.ObjC_Cpp
          (Procname.ObjC_Cpp.make (rename_name families class_name) method_name kind template_args
             parameters )
    | _ ->
        pname


  (* the source parameters of a procedure: its formals but an Objective-C method's [self] *)
  let source_formals (attrs : ProcAttributes.t) =
    let formals = List.map attrs.formals ~f:snd3 in
    match attrs.clang_method_kind with
    | OBJC_INSTANCE ->
        List.tl formals |> Option.value ~default:[]
    | _ ->
        formals


  (* the substitutions of the printed names of [program] under [families] *)
  let substitutions families (program : Program.t) =
    (* compared by their printed form: Typ.Name.equal does not tell a union or a template
       specialization from the plain class of the same name *)
    let changed native expected =
      Option.some_if (not (String.equal native expected)) (native, expected)
    in
    let names =
      List.filter_map program.structs ~f:(fun {Program.name} ->
          changed
            (Sexp.to_string (Typ.Name.sexp_of_t name))
            (Sexp.to_string (Typ.Name.sexp_of_t (rename_name families name))) )
    in
    let procnames =
      List.filter_map program.procs ~f:(fun {Program.attrs} ->
          let renamed =
            rename_procname families ~formals:(source_formals attrs) attrs.ProcAttributes.proc_name
          in
          changed
            (Sexp.to_string (Procname.sexp_of_t attrs.proc_name))
            (Sexp.to_string (Procname.sexp_of_t renamed)) )
    in
    (* a procedure's name contains its class's: replace the procedures first *)
    procnames @ names


  let expected_tree families program build =
    let saved_renaming = !Of.renaming and saved_substitutions = !Of.substitutions in
    Of.renaming := rename_name families ;
    Of.substitutions := substitutions families program ;
    Exn.protect ~f:build ~finally:(fun () ->
        Of.renaming := saved_renaming ;
        Of.substitutions := saved_substitutions )
end

(** a difference, and the renaming family it is if it is one *)
type outcome =
  | Differs of (Tree.diff * Renaming.family option) list
  | Not_exported
  | Rejected of string

(* the differences between the native tree and the read-back one, given the expected tree under
   each renaming: a member the read back gives as expected is a renaming row of the family whose
   renaming changed it; every other member is compared with the expected value *)
let compare_renamed ~path ~native ~expected ~expected_by ~read_back =
  let key (d : Tree.diff) = String.concat ~sep:" / " d.path in
  let against_expected = Tree.diffs path expected read_back in
  let differs_from_expected = String.Set.of_list (List.map against_expected ~f:key) in
  let renamed =
    Tree.diffs path native expected
    |> List.filter_map ~f:(fun (d : Tree.diff) ->
        if Set.mem differs_from_expected (key d) then None
        else
          let family =
            List.find_map expected_by ~f:(fun (family, tree) ->
                Option.some_if
                  (List.exists (Tree.diffs path native tree) ~f:(fun d' ->
                       String.equal (key d') (key d) ) )
                  family )
          in
          Some ({d with read_back= d.read_back}, family) )
  in
  List.map against_expected ~f:(fun d -> (d, None)) @ renamed


let export (program : Program.t) =
  let cfg, tenv = Program.build program in
  ( cfg
  , tenv
  , TextualOfSil.to_string ~lang:program.lang ?sil_source_file:program.sil_source_file
      ~filename:"gen.sil" tenv cfg )


(** print, parse, verify and read back [program], and compare every procedure and type it has *)
let round_trip (program : Program.t) =
  match export program with
  | _, _, None ->
      Not_exported
  | cfg, tenv, Some text -> (
      let textual_file = Textual.SourceFile.create "gen.sil" in
      match capture textual_file text with
      | Error errs ->
          (* the first error, without its position *)
          let first =
            List.hd errs
            |> Option.value_map ~default:""
                 ~f:(F.asprintf "%a" (TextualParser.pp_error textual_file))
          in
          Rejected (String.split_lines first |> List.hd |> Option.value ~default:"")
      | Ok (cfg', tenv') ->
          let expected_by build =
            List.map Renaming.all ~f:(fun family ->
                (family, Renaming.expected_tree [family] program build) )
          in
          (* each object is looked up under its expected name, and an object not found under it is
             a difference: no lookup failure is waived *)
          let procs =
            List.concat_map program.procs ~f:(fun {Program.attrs= {proc_name} as attrs} ->
                let pdesc = Procname.Hash.find cfg proc_name in
                let build () = Of.procdesc pdesc in
                let path =
                  [ F.asprintf "%s %a"
                      (if attrs.ProcAttributes.is_defined then "define" else "declare")
                      Procname.pp_verbose proc_name ]
                in
                let expected_name =
                  Renaming.rename_procname Renaming.all ~formals:(Renaming.source_formals attrs)
                    proc_name
                in
                match Procname.Hash.find_opt cfg' expected_name with
                | None ->
                    [ ( { Tree.path= path @ ["(procedure)"]
                        ; native= "defined"
                        ; read_back= F.asprintf "none under %a" Procname.pp_verbose expected_name }
                      , None ) ]
                | Some pdesc' ->
                    compare_renamed ~path ~native:(build ())
                      ~expected:(Renaming.expected_tree Renaming.all program build)
                      ~expected_by:(expected_by build) ~read_back:(Of.procdesc pdesc') )
          in
          let structs =
            List.concat_map program.structs ~f:(fun {Program.name} ->
                let struct_ = Tenv.lookup tenv name |> Option.value_exn in
                let build () = Of.struct_ struct_ in
                let path = [F.asprintf "type %a" Typ.Name.pp name] in
                let expected_name = Renaming.rename_name Renaming.all name in
                match Tenv.lookup tenv' expected_name with
                | None ->
                    [ ( { Tree.path= path @ ["(type)"]
                        ; native= "a struct"
                        ; read_back= F.asprintf "none under %a" Typ.Name.pp expected_name }
                      , None ) ]
                | Some struct' ->
                    compare_renamed ~path ~native:(build ())
                      ~expected:(Renaming.expected_tree Renaming.all program build)
                      ~expected_by:(expected_by build) ~read_back:(Of.struct_ struct') )
          in
          Differs (procs @ structs) )


(* the run: [trials] programs from each generator, program [i] from seed [seed + i] *)
let seed = 0

let trials = 200

let size = 30

(* a rejection message without the values that vary from program to program *)
let rejection_kind msg = Str.global_replace (Str.regexp "[0-9]+") "N" msg

let programs gen =
  List.init trials ~f:(fun i -> G.generate gen ~size ~random:(Splittable_random.of_int (seed + i)))


let%expect_test "the generated programs give each member several values" =
  (* the values each [typ.member] takes in the generated programs, up to two; the constructors of
     each variant type that the programs use *)
  let values = Hashtbl.create (module String) in
  let constructors = Hashtbl.create (module String) in
  let rec visit_constructors (tree : Tree.t) =
    match tree with
    | Leaf _ ->
        ()
    | Rec (_, fields) ->
        List.iter fields ~f:(fun (_, v) -> visit_constructors v)
    | Ctor (typ, ctor, args) ->
        Hashtbl.update constructors typ ~f:(function
          | None ->
              String.Set.singleton ctor
          | Some set ->
              Set.add set ctor ) ;
        List.iter args ~f:visit_constructors
    | Seq ts ->
        List.iter ts ~f:visit_constructors
  in
  List.iter generators ~f:(fun (_, gen) ->
      List.iter (programs gen) ~f:(fun program ->
          let cfg, tenv = Program.build program in
          let trees =
            List.map program.Program.procs ~f:(fun {Program.attrs= {proc_name}} ->
                Of.procdesc (Procname.Hash.find cfg proc_name) )
            @ List.map program.Program.structs ~f:(fun {Program.name} ->
                Of.struct_ (Tenv.lookup tenv name |> Option.value_exn) )
          in
          List.iter trees ~f:(fun tree ->
              visit_constructors tree ;
              Tree.iter_members tree ~f:(fun member value ->
                  Hashtbl.update values member ~f:(function
                    | None ->
                        String.Set.singleton value
                    | Some set when Set.length set >= 2 ->
                        set
                    | Some set ->
                        Set.add set value ) ) ) ) ) ;
  (* the members whose generated values never vary are not tested by this run *)
  let constant =
    Hashtbl.to_alist values
    |> List.filter_map ~f:(fun (member, set) ->
        let typ, m =
          match String.rsplit2 member ~on:'.' with Some (t, m) -> (t, m) | None -> (member, "")
        in
        if Set.length set >= 2 || TextualNotCarried.mem ~typ ~member:m then None else Some member )
    |> List.sort ~compare:String.compare
  in
  printf "%d programs from each of %s, seeds %d..%d, size %d@\n" trials
    (String.concat ~sep:", " (List.map generators ~f:fst))
    seed
    (seed + trials - 1)
    size ;
  printf "members generated with at least two values: %d@\n"
    (Hashtbl.count values ~f:(fun set -> Set.length set >= 2)) ;
  printf "members generated with one value only (%d):@\n" (List.length constant) ;
  List.iter constant ~f:(printf "  %s@\n") ;
  printf "constructors generated, by type:@\n" ;
  Hashtbl.to_alist constructors
  |> List.filter ~f:(fun (typ, _) -> not (String.equal typ "option"))
  |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
  |> List.iter ~f:(fun (typ, set) ->
      printf "  %s: %s@\n" typ (String.concat ~sep:" " (Set.to_list set)) ) ;
  [%expect
    {|
    200 programs from each of C/C++, Java, Objective-C, seeds 0..199, size 30
    members generated with at least two values: 177
    members generated with one value only (2):
      CallFlags.t.cf_caller_ret_annots
      Typ.type_quals.is_restrict
    constructors generated, by type:
      Annot.value: Array Bool Class Enum Str
      Binop.t: Eq Ge Gt Le Lt Ne PlusA
      CapturedVar.capture_mode: ByReference ByValue
      ClangMethodKind.t: BLOCK CPP_INSTANCE C_FUNCTION OBJC_CLASS OBJC_INSTANCE
      Const.t: Cfloat Cfun Cint
      Exp.t: BinOp Closure Const Lindex Lvar UnOp Var
      ProcAttributes.access: Default Private Protected Public
      ProcAttributes.objc_accessor_type: Objc_getter Objc_setter
      Procdesc.Node.nodekind: Exit_node Join_node Prune_node Skip_node Start_node Stmt_node
      Procdesc.Node.prune_node_kind: PruneNodeKind_FalseBranch PruneNodeKind_MethodBody PruneNodeKind_TrueBranch
      Procdesc.Node.stmt_nodekind: BinaryOperatorStmt Call DeclStmt MessageCall Return Stmt between_join_and_exit exceptions sink method_body
      Sil.if_kind: Ik_bexp Ik_if
      Sil.instr: Call Load Metadata Prune Store
      Sil.instr_metadata: UnevaluatedMention VariableLifetimeBegins
      Struct.ClassInfo.t: CppClassInfo JavaClassInfo NoInfo
      Struct.java_class_kind: AbstractClass Interface NormalClass
      Struct.objc_property_attribute: Copy Strong Weak
      Typ.desc: Tarray Tfloat Tfun Tint Tptr Tstruct Tvoid
      Typ.fkind: FDouble FFloat FLongDouble
      Typ.ikind: I128 IBool IChar IInt ILong ILongLong ISChar IShort IU128 IUChar IUInt IULong IULongLong IUShort
      Typ.name: CUnion CppClass JavaClass ObjcClass ObjcProtocol
      Typ.ptr_kind: Pk_lvalue_reference Pk_objc_autoreleasing Pk_objc_nonnull_block Pk_objc_nullable_block Pk_objc_unsafe_unretained Pk_objc_weak Pk_pointer Pk_rvalue_reference
      Typ.template_arg: TInt TNull TNullPtr TOpaque TType
      Typ.template_spec_info: NoTemplate Template
      Unop.t: BNot LNot Neg
    |}]


(** The differences the round trip has today, each the subject of a task. A family is the exact
    member (as [Tree.member_of_path] names it) and the values it changes between, so that any other
    change of the same member, or of a member next to it, is reported with an example. *)
module Known = struct
  type family =
    { task: string
    ; generators: string list
    ; member: string
    ; values: string -> string -> bool
    ; where: string list -> bool  (** a condition on the full path, positions included *) }

  let anywhere _ = true

  (* the result type of a call: the second argument of [Sil.instr.Call] *)
  let call_result path =
    let rec after = function
      | "Sil.instr.Call" :: "[1]" :: "Typ.t.quals" :: _ ->
          true
      | _ :: rest ->
          after rest
      | [] ->
          false
    in
    after path


  let any _ _ = true

  let is_true_to_false a b = String.equal a "true" && String.equal b "false"

  let is_false_to_true a b = String.equal a "false" && String.equal b "true"

  let starts prefix x = String.is_prefix x ~prefix

  let clang = ["C/C++"; "Objective-C"]

  let declare_loc field =
    { task= "textual_f3_locations_do"
    ; generators= clang @ ["Java"]
    ; member= "declare: Procdesc.t.attributes / ProcAttributes.t.loc / Location.t." ^ field
    ; values= any
    ; where= anywhere }


  let decl_quals where flag =
    { task= "textual_pt_c3_decl_quals"
    ; generators= clang
    ; member=
        F.sprintf "declare: Procdesc.t.attributes / %s / Typ.t.quals / Typ.type_quals.%s" where flag
    ; values= is_true_to_false
    ; where= anywhere }


  let call_ret_quals flag =
    { task= "textual_pt_c4_call_ret_quals"
    ; generators= clang
    ; member=
        "define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.quals / \
         Typ.type_quals." ^ flag
    ; values= is_false_to_true
    ; where= call_result }


  let loc_instantiated_macro kind =
    [ { task= "textual_pt_c5_loc_inst_macro"
      ; generators= clang
      ; member=
          kind
          ^ ": Procdesc.t.attributes / ProcAttributes.t.loc_instantiated / option.Some / \
             Location.t.macro_file_opt"
      ; values= (fun a b -> starts "Some(" a && String.equal b "None")
      ; where= anywhere }
    ; { task= "textual_pt_c5_loc_inst_macro"
      ; generators= clang
      ; member=
          kind
          ^ ": Procdesc.t.attributes / ProcAttributes.t.loc_instantiated / option.Some / \
             Location.t.macro_line"
      ; values= (fun _ b -> String.equal b "-1")
      ; where= anywhere } ]


  let families =
    [declare_loc "line"; declare_loc "col"; declare_loc "macro_file_opt"; declare_loc "macro_line"]
    @ [ decl_quals "ProcAttributes.t.formals / ProcAttributes.formal.typ" "is_const"
      ; decl_quals "ProcAttributes.t.formals / ProcAttributes.formal.typ" "is_volatile"
      ; decl_quals "ProcAttributes.t.ret_type" "is_const"
      ; decl_quals "ProcAttributes.t.ret_type" "is_volatile"
      ; call_ret_quals "is_const"
      ; call_ret_quals "is_volatile" ]
    @ loc_instantiated_macro "define" @ loc_instantiated_macro "declare"
    @ [ { task= "textual_pt_c6_cpp_class_info"
        ; generators= ["C/C++"]
        ; member= "type: Struct.t.class_info"
        ; values=
            (fun a b ->
              String.equal a
                "CppClassInfo({is_trivially_copyable=false; has_no_move_operations=false})"
              && String.equal b "NoInfo" )
        ; where= anywhere }
      ; { task= "textual_fields_java"
        ; generators= ["Java"]
        ; member= "type: Struct.t.class_info"
        ; values=
            (fun a b ->
              String.equal a "JavaClassInfo({kind=NormalClass; loc=None})"
              && String.equal b "NoInfo" )
        ; where= anywhere }
      ; { task= "textual_java_class_decls"
        ; generators= ["Java"]
        ; member= "type: Struct.t.fields / length"
        ; values= (fun _ b -> starts "0, " b)
        ; where= anywhere }
      ; { task= "textual_java_class_decls"
        ; generators= ["Java"]
        ; member= "type: Struct.t.statics / length"
        ; values= (fun _ b -> starts "0, " b)
        ; where= anywhere }
      ; { task= "textual_pt_j1_java_formal_names"
        ; generators= ["Java"]
        ; member=
            "declare: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.name"
        ; values=
            (fun a b ->
              (String.equal a "this" || String.is_substring a ~substring:"_arg_")
              && (starts "__arg" b || starts Pvar.unnamed_param_prefix b) )
        ; where= anywhere }
      ; (* the declaration's .reference result qualifier goes to its calls, not to it *)
        { task= "textual_pt_c7_decl_ref_result"
        ; generators= clang
        ; member=
            "declare: Procdesc.t.attributes / ProcAttributes.t.ret_type / Typ.t.quals / \
             Typ.type_quals.is_reference"
        ; values= is_true_to_false
        ; where= anywhere }
      ; { task= "textual_pt_c7_decl_ref_result"
        ; generators= clang
        ; member=
            "define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.quals / \
             Typ.type_quals.is_reference"
        ; values= is_false_to_true
        ; where= call_result } ]


  (* the start node's exceptional edge to the exit (the first node of a body is its start node) *)
  let start_exn_edge generator (diff : Tree.diff) =
    String.equal generator "Java"
    && String.equal (Tree.member_of_path diff.path)
         "define: Procdesc.t.nodes / Procdesc.Node.t.exn / length"
    (* the path is: the procedure, Procdesc.t.nodes, the node's position, ... *)
    && List.nth diff.path 2 |> Option.exists ~f:(String.equal "[0]")
    && starts "1, [0] = node" diff.native
    && starts "0, " diff.read_back


  (* the modules the reader rejects, by the message of their first error *)
  let rejections =
    [ (* a C integer literal stored into a floating-point variable *)
      ( "textual_int_for_float"
      , clang
      , "Textual: Type Error: expression N has type int, while a subtype of float" )
    ; (* a negative integer template argument: [<-] lexes as the store arrow *)
      ( "textual_pt_t3_negative_template_arg"
      , ["C/C++"]
      , "gen.sil, line N, column N: SIL syntax error: unexpected token <-" )
    ; (* a nullable block pointer printed with a stray star is a pointer to a block pointer *)
      ( "textual_pt_o1_objc_ptr_kind_star"
      , ["Objective-C"]
      , "Textual: Type Error: expression nN has type .nullable **(fun _ -> _), while a subtype of \
         (fun _ -> _) was expected" ) ]


  let rejection_task generator msg =
    List.find_map rejections ~f:(fun (task, generators, prefix) ->
        Option.some_if (List.mem generators generator ~equal:String.equal && starts prefix msg) task )


  let last path = List.last path |> Option.value ~default:""

  let ends_with member suffix = String.is_suffix member ~suffix

  let mentions x substring = String.is_substring x ~substring

  (* families whose member is any position of a type, told apart by the values *)
  let by_values generator (diff : Tree.diff) =
    let member = Tree.member_of_path diff.path in
    let native = diff.native and back = diff.read_back in
    let objc = String.equal generator "Objective-C" in
    let c = List.mem clang generator ~equal:String.equal in
    if
      (* a unary operation is read back as an int whatever its type, or none *)
      ends_with member "Exp.t.UnOp"
      && String.equal (last diff.path) "[2]"
      && starts "Some({desc=Tint(IInt)" back
      && not (String.equal native back)
      || ends_with member "Exp.t.UnOp / option.Some / Typ.t.desc / Typ.desc.Tint"
         && String.equal back "IInt"
    then Some "textual_pt_n1_unop_type"
    else if
      (* an ObjC pointer kind written with a stray star: the kind is lost and a pointer level
         added *)
      objc
      && ( ends_with member "Typ.desc.Tptr"
           && String.equal (last diff.path) "[1]"
           && List.mem
                ["Pk_objc_unsafe_unretained"; "Pk_objc_autoreleasing"; "Pk_objc_nullable_block"]
                native ~equal:String.equal
           && String.equal back "Pk_pointer"
         || ends_with member "Typ.desc.Tptr / Typ.t.desc"
            && starts "Tptr(" back
            && not (starts "Tptr(" native) )
    then Some "textual_pt_o1_objc_ptr_kind_star"
    else if
      c && ends_with member "Typ.desc.Tfun" && starts "Some({params_type" native
      && String.equal back "None"
    then Some "textual_pt_o2_fun_prototype"
    else if
      objc
      && ( String.equal member
             "declare: Procdesc.t.attributes / ProcAttributes.t.formals / \
              ProcAttributes.formal.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / \
              Typ.desc.Tstruct / Typ.name.ObjcClass"
         || String.equal member
              "define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.desc / \
               Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.ObjcClass" )
      && String.equal native "class OC0" && String.equal back "class OC1"
    then Some "textual_pt_o3_objc_subclass_decl"
    else if
      (* C7: a declared reference result and its calls' result types *)
      c
      && ( String.equal member
             "declare: Procdesc.t.attributes / ProcAttributes.t.ret_type / Typ.t.desc / \
              Typ.desc.Tptr"
           && String.equal native "Pk_rvalue_reference"
           && String.equal back "Pk_lvalue_reference"
         || String.equal member
              "define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.desc / \
               Typ.desc.Tptr"
            && (let rec at = function
                  | "Sil.instr.Call" :: "[1]" :: "Typ.t.desc" :: _ ->
                      true
                  | _ :: rest ->
                      at rest
                  | [] ->
                      false
                in
                at diff.path )
            && String.equal native "Pk_lvalue_reference"
            && String.equal back "Pk_rvalue_reference" )
    then Some "textual_pt_c7_decl_ref_result"
    else None


  let task ~generator (diff : Tree.diff) =
    if start_exn_edge generator diff then Some "textual_pt_j3_java_start_exn"
    else
      let member = Tree.member_of_path diff.path in
      match
        List.find_map families ~f:(fun {task; generators; member= m; values; where} ->
            Option.some_if
              ( List.mem generators generator ~equal:String.equal
              && String.equal m member && values diff.native diff.read_back && where diff.path )
              task )
      with
      | Some task ->
          Some task
      | None ->
          by_values generator diff
end

let%expect_test "the SIL round trip carries every member TextualNotCarried does not list" =
  List.iter generators ~f:(fun (name, gen) ->
      (* each member that differs: in how many programs, and the first one *)
      let by_member = Hashtbl.create (module String) in
      let record key example =
        Hashtbl.update by_member key ~f:(function
          | None ->
              (1, example)
          | Some (n, first) ->
              (n + 1, first) )
      in
      let same = ref 0 in
      List.iteri (programs gen) ~f:(fun i program ->
          let s = seed + i in
          match round_trip program with
          | Differs [] ->
              incr same
          | Differs diffs ->
              (* each difference classified on its own, then counted once per program and family *)
              List.map diffs ~f:(fun ((diff : Tree.diff), renaming) ->
                  let member = Tree.member_of_path diff.path in
                  match
                    match renaming with
                    | Some family ->
                        Some (Renaming.task family)
                    | None ->
                        Known.task ~generator:name diff
                  with
                  | Some task ->
                      (F.sprintf "[%s] %s" task member, diff)
                  | None ->
                      ("UNEXPECTED: " ^ member, diff) )
              |> List.dedup_and_sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
              |> List.iter ~f:(fun (key, diff) ->
                  record key (F.asprintf "seed %d: %a" s Tree.pp_diff diff) )
          | Not_exported ->
              record "UNEXPECTED: (not exported)" (F.sprintf "seed %d" s)
          | Rejected msg -> (
              let kind = rejection_kind msg in
              match Known.rejection_task name kind with
              | Some task ->
                  record (F.sprintf "[%s] (rejected) %s" task kind) (F.sprintf "seed %d: %s" s msg)
              | None ->
                  record ("UNEXPECTED: (rejected) " ^ kind) (F.sprintf "seed %d: %s" s msg) ) ) ;
      printf "%s: %d of %d programs read back the same; every other member is the same but:@\n" name
        !same trials ;
      Hashtbl.to_alist by_member
      |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
      |> List.iter ~f:(fun (key, (n, example)) ->
          if String.is_prefix key ~prefix:"UNEXPECTED" then
            printf "  %s (%d programs)@\n    %s@\n" key n example
          else printf "  %s (%d programs)@\n" key n ) ) ;
  [%expect
    {|
    C/C++: 0 of 200 programs read back the same; every other member is the same but:
      [textual_f3_locations_do] declare: Procdesc.t.attributes / ProcAttributes.t.loc / Location.t.col (181 programs)
      [textual_f3_locations_do] declare: Procdesc.t.attributes / ProcAttributes.t.loc / Location.t.line (181 programs)
      [textual_f3_locations_do] declare: Procdesc.t.attributes / ProcAttributes.t.loc / Location.t.macro_file_opt (34 programs)
      [textual_f3_locations_do] declare: Procdesc.t.attributes / ProcAttributes.t.loc / Location.t.macro_line (34 programs)
      [textual_int_for_float] (rejected) Textual: Type Error: expression N has type int, while a subtype of float was expected in gen.sil at line N, column N (5 programs)
      [textual_int_for_float] (rejected) Textual: Type Error: expression N has type int, while a subtype of float<double> was expected in gen.sil at line N, column N (7 programs)
      [textual_int_for_float] (rejected) Textual: Type Error: expression N has type int, while a subtype of float<long double> was expected in gen.sil at line N, column N (5 programs)
      [textual_pt_c3_decl_quals] declare: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.typ / Typ.t.quals / Typ.type_quals.is_const (10 programs)
      [textual_pt_c3_decl_quals] declare: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.typ / Typ.t.quals / Typ.type_quals.is_volatile (16 programs)
      [textual_pt_c3_decl_quals] declare: Procdesc.t.attributes / ProcAttributes.t.ret_type / Typ.t.quals / Typ.type_quals.is_const (9 programs)
      [textual_pt_c3_decl_quals] declare: Procdesc.t.attributes / ProcAttributes.t.ret_type / Typ.t.quals / Typ.type_quals.is_volatile (12 programs)
      [textual_pt_c4_call_ret_quals] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.quals / Typ.type_quals.is_const (10 programs)
      [textual_pt_c4_call_ret_quals] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.quals / Typ.type_quals.is_volatile (14 programs)
      [textual_pt_c5_loc_inst_macro] declare: Procdesc.t.attributes / ProcAttributes.t.loc_instantiated / option.Some / Location.t.macro_file_opt (18 programs)
      [textual_pt_c5_loc_inst_macro] declare: Procdesc.t.attributes / ProcAttributes.t.loc_instantiated / option.Some / Location.t.macro_line (18 programs)
      [textual_pt_c5_loc_inst_macro] define: Procdesc.t.attributes / ProcAttributes.t.loc_instantiated / option.Some / Location.t.macro_file_opt (58 programs)
      [textual_pt_c5_loc_inst_macro] define: Procdesc.t.attributes / ProcAttributes.t.loc_instantiated / option.Some / Location.t.macro_line (58 programs)
      [textual_pt_c6_cpp_class_info] type: Struct.t.class_info (46 programs)
      [textual_pt_c7_decl_ref_result] declare: Procdesc.t.attributes / ProcAttributes.t.ret_type / Typ.t.desc / Typ.desc.Tptr (2 programs)
      [textual_pt_c7_decl_ref_result] declare: Procdesc.t.attributes / ProcAttributes.t.ret_type / Typ.t.quals / Typ.type_quals.is_reference (2 programs)
      [textual_pt_c7_decl_ref_result] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.desc / Typ.desc.Tptr (3 programs)
      [textual_pt_c7_decl_ref_result] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.quals / Typ.type_quals.is_reference (3 programs)
      [textual_pt_n1_unop_type] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Exp.t.UnOp / option.Some / Typ.t.desc / Typ.desc.Tint (32 programs)
      [textual_pt_n1_unop_type] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Prune / Exp.t.UnOp (76 programs)
      [textual_pt_n1_unop_type] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.e2 / Exp.t.UnOp / option.Some / Typ.t.desc / Typ.desc.Tint (42 programs)
      [textual_pt_t1_empty_template_spec] declare: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (2 programs)
      [textual_pt_t1_empty_template_spec] declare: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.template_spec_info (7 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (6 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.template_spec_info (21 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.attributes / ProcAttributes.t.locals / ProcAttributes.var_data.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (4 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.attributes / ProcAttributes.t.locals / ProcAttributes.var_data.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.template_spec_info (13 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.attributes / ProcAttributes.t.locals / ProcAttributes.var_data.typ / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (5 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.attributes / ProcAttributes.t.locals / ProcAttributes.var_data.typ / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.template_spec_info (17 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.attributes / ProcAttributes.t.proc_name (21 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.attributes / ProcAttributes.t.ret_type / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (1 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.attributes / ProcAttributes.t.ret_type / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.template_spec_info (5 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (2 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.template_spec_info (6 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Load / Sil.instr.Load.e / Exp.t.Lvar (10 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Load / Sil.instr.Load.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (1 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Load / Sil.instr.Load.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.template_spec_info (6 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Metadata / Sil.instr_metadata.UnevaluatedMention / Sil.instr_metadata.UnevaluatedMention.pvars (8 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Metadata / Sil.instr_metadata.VariableLifetimeBegins / Sil.instr_metadata.VariableLifetimeBegins.pvar (6 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Metadata / Sil.instr_metadata.VariableLifetimeBegins / Sil.instr_metadata.VariableLifetimeBegins.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.template_spec_info (2 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Metadata / Sil.instr_metadata.VariableLifetimeBegins / Sil.instr_metadata.VariableLifetimeBegins.typ / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.template_spec_info (1 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.e1 / Exp.t.Lvar (8 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (1 programs)
      [textual_pt_t1_empty_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.template_spec_info (2 programs)
      [textual_pt_t1_empty_template_spec] type: Struct.t.fields / Struct.field.name (14 programs)
      [textual_pt_t1_empty_template_spec] type: Struct.t.methods / Struct.tenv_method.name (21 programs)
      [textual_pt_t2_union_template_spec] declare: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (2 programs)
      [textual_pt_t2_union_template_spec] declare: Procdesc.t.attributes / ProcAttributes.t.ret_type / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (1 programs)
      [textual_pt_t2_union_template_spec] define: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (5 programs)
      [textual_pt_t2_union_template_spec] define: Procdesc.t.attributes / ProcAttributes.t.locals / ProcAttributes.var_data.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (5 programs)
      [textual_pt_t2_union_template_spec] define: Procdesc.t.attributes / ProcAttributes.t.locals / ProcAttributes.var_data.typ / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (3 programs)
      [textual_pt_t2_union_template_spec] define: Procdesc.t.attributes / ProcAttributes.t.proc_name (5 programs)
      [textual_pt_t2_union_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (3 programs)
      [textual_pt_t2_union_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Load / Sil.instr.Load.e / Exp.t.Lvar (2 programs)
      [textual_pt_t2_union_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Metadata / Sil.instr_metadata.UnevaluatedMention / Sil.instr_metadata.UnevaluatedMention.pvars (3 programs)
      [textual_pt_t2_union_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Metadata / Sil.instr_metadata.VariableLifetimeBegins / Sil.instr_metadata.VariableLifetimeBegins.pvar (2 programs)
      [textual_pt_t2_union_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Metadata / Sil.instr_metadata.VariableLifetimeBegins / Sil.instr_metadata.VariableLifetimeBegins.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (1 programs)
      [textual_pt_t2_union_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Metadata / Sil.instr_metadata.VariableLifetimeBegins / Sil.instr_metadata.VariableLifetimeBegins.typ / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (2 programs)
      [textual_pt_t2_union_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.e1 / Exp.t.Lvar (3 programs)
      [textual_pt_t2_union_template_spec] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.CppClass / Typ.name.CppClass.is_union (4 programs)
      [textual_pt_t2_union_template_spec] type: Struct.t.fields / Struct.field.name (5 programs)
      [textual_pt_t2_union_template_spec] type: Struct.t.methods / Struct.tenv_method.name (5 programs)
      [textual_pt_t3_negative_template_arg] (rejected) gen.sil, line N, column N: SIL syntax error: unexpected token <- (2 programs)
    Java: 0 of 200 programs read back the same; every other member is the same but:
      [textual_f3_locations_do] declare: Procdesc.t.attributes / ProcAttributes.t.loc / Location.t.col (17 programs)
      [textual_f3_locations_do] declare: Procdesc.t.attributes / ProcAttributes.t.loc / Location.t.line (17 programs)
      [textual_fields_java] type: Struct.t.class_info (55 programs)
      [textual_java_class_decls] type: Struct.t.fields / length (170 programs)
      [textual_java_class_decls] type: Struct.t.statics / length (138 programs)
      [textual_pt_j1_java_formal_names] declare: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.name (164 programs)
      [textual_pt_j3_java_start_exn] define: Procdesc.t.nodes / Procdesc.Node.t.exn / length (200 programs)
      [textual_pt_n1_unop_type] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Prune / Exp.t.UnOp (74 programs)
    Objective-C: 0 of 200 programs read back the same; every other member is the same but:
      [textual_f3_locations_do] declare: Procdesc.t.attributes / ProcAttributes.t.loc / Location.t.col (128 programs)
      [textual_f3_locations_do] declare: Procdesc.t.attributes / ProcAttributes.t.loc / Location.t.line (128 programs)
      [textual_f3_locations_do] declare: Procdesc.t.attributes / ProcAttributes.t.loc / Location.t.macro_file_opt (54 programs)
      [textual_f3_locations_do] declare: Procdesc.t.attributes / ProcAttributes.t.loc / Location.t.macro_line (54 programs)
      [textual_int_for_float] (rejected) Textual: Type Error: expression N has type int, while a subtype of float was expected in gen.sil at line N, column N (5 programs)
      [textual_int_for_float] (rejected) Textual: Type Error: expression N has type int, while a subtype of float<double> was expected in gen.sil at line N, column N (8 programs)
      [textual_int_for_float] (rejected) Textual: Type Error: expression N has type int, while a subtype of float<long double> was expected in gen.sil at line N, column N (9 programs)
      [textual_pt_n1_unop_type] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Exp.t.UnOp / option.Some / Typ.t.desc / Typ.desc.Tint (49 programs)
      [textual_pt_o1_objc_ptr_kind_star] (rejected) Textual: Type Error: expression nN has type .nullable **(fun _ -> _), while a subtype of (fun _ -> _) was expected in gen.sil at line N, column N (50 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.captured / CapturedVar.t.typ / Typ.t.desc / Typ.desc.Tptr (16 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.captured / CapturedVar.t.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (16 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.captured / CapturedVar.t.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr (19 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.captured / CapturedVar.t.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (19 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.captured / CapturedVar.t.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr (7 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.captured / CapturedVar.t.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (7 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.typ / Typ.t.desc / Typ.desc.Tptr (51 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (51 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr (20 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (20 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.locals / ProcAttributes.var_data.typ / Typ.t.desc / Typ.desc.Tptr (17 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.locals / ProcAttributes.var_data.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (17 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.locals / ProcAttributes.var_data.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr (19 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.locals / ProcAttributes.var_data.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (19 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.objc_accessor / option.Some / ProcAttributes.objc_accessor_type.Objc_getter / Struct.field.typ / Typ.t.desc / Typ.desc.Tptr (37 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.objc_accessor / option.Some / ProcAttributes.objc_accessor_type.Objc_getter / Struct.field.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (37 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.objc_accessor / option.Some / ProcAttributes.objc_accessor_type.Objc_setter / Struct.field.typ / Typ.t.desc / Typ.desc.Tptr (37 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.objc_accessor / option.Some / ProcAttributes.objc_accessor_type.Objc_setter / Struct.field.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (37 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.ret_type / Typ.t.desc / Typ.desc.Tptr (37 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.attributes / ProcAttributes.t.ret_type / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (37 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.desc / Typ.desc.Tptr (37 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (37 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Load / Sil.instr.Load.typ / Typ.t.desc / Typ.desc.Tptr (16 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Load / Sil.instr.Load.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (16 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Load / Sil.instr.Load.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr (15 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Load / Sil.instr.Load.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (15 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.e2 / Exp.t.Closure / Exp.closure.captured_vars / CapturedVar.t.typ / Typ.t.desc / Typ.desc.Tptr (16 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.e2 / Exp.t.Closure / Exp.closure.captured_vars / CapturedVar.t.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (16 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.e2 / Exp.t.Closure / Exp.closure.captured_vars / CapturedVar.t.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr (19 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.e2 / Exp.t.Closure / Exp.closure.captured_vars / CapturedVar.t.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (19 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.e2 / Exp.t.Closure / Exp.closure.captured_vars / CapturedVar.t.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr (7 programs)
      [textual_pt_o1_objc_ptr_kind_star] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.e2 / Exp.t.Closure / Exp.closure.captured_vars / CapturedVar.t.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (7 programs)
      [textual_pt_o1_objc_ptr_kind_star] type: Struct.t.fields / Struct.field.typ / Typ.t.desc / Typ.desc.Tptr (53 programs)
      [textual_pt_o1_objc_ptr_kind_star] type: Struct.t.fields / Struct.field.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc (53 programs)
      [textual_pt_o2_fun_prototype] declare: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tfun (128 programs)
      [textual_pt_o2_fun_prototype] define: Procdesc.t.attributes / ProcAttributes.t.locals / ProcAttributes.var_data.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tfun (128 programs)
      [textual_pt_o2_fun_prototype] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.desc / Typ.desc.Tfun (128 programs)
      [textual_pt_o2_fun_prototype] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tfun (128 programs)
      [textual_pt_o2_fun_prototype] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Load / Sil.instr.Load.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tfun (128 programs)
      [textual_pt_o2_fun_prototype] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tfun (128 programs)
      [textual_pt_o3_objc_subclass_decl] declare: Procdesc.t.attributes / ProcAttributes.t.formals / ProcAttributes.formal.typ / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.ObjcClass (70 programs)
      [textual_pt_o3_objc_subclass_decl] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Call / Typ.t.desc / Typ.desc.Tptr / Typ.t.desc / Typ.desc.Tstruct / Typ.name.ObjcClass (38 programs)
      [textual_pt_o5_objc_param_kind_procname] define: Procdesc.t.attributes / ProcAttributes.t.captured / CapturedVar.t.captured_from / option.Some / CapturedVar.captured_info.is_formal / option.Some (20 programs)
      [textual_pt_o5_objc_param_kind_procname] define: Procdesc.t.attributes / ProcAttributes.t.captured / CapturedVar.t.pvar (21 programs)
      [textual_pt_o5_objc_param_kind_procname] define: Procdesc.t.attributes / ProcAttributes.t.proc_name (52 programs)
      [textual_pt_o5_objc_param_kind_procname] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Load / Sil.instr.Load.e / Exp.t.Lvar (24 programs)
      [textual_pt_o5_objc_param_kind_procname] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.e1 / Exp.t.Lvar (24 programs)
      [textual_pt_o5_objc_param_kind_procname] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.e2 / Exp.t.Closure / Exp.closure.captured_vars / CapturedVar.t.captured_from / option.Some / CapturedVar.captured_info.is_formal / option.Some (20 programs)
      [textual_pt_o5_objc_param_kind_procname] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.e2 / Exp.t.Closure / Exp.closure.captured_vars / CapturedVar.t.pvar (21 programs)
      [textual_pt_o5_objc_param_kind_procname] define: Procdesc.t.nodes / Procdesc.Node.t.instrs / Sil.instr.Store / Sil.instr.Store.e2 / Exp.t.Closure / Exp.closure.captured_vars / Exp.t.Lvar (5 programs)
      [textual_pt_o5_objc_param_kind_procname] type: Struct.t.methods / Struct.tenv_method.name (52 programs)
    |}]
