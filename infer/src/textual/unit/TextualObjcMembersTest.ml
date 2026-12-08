(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend's Objective-C preanalyses add procedures and calls that the type environment
   and the stored procedures do not otherwise say: a synthesized [dealloc] that its class does not
   list among its methods, and a property setter's call to [copy], which has no procdesc, and no
   stored attributes either when no class declares it. The round trip keeps each as it is: a
   procedure that is none of its class's methods is [.member = "no"], and a declaration says what
   the frontend stored for it ([.stored = "attributes"], [.stored = "none"]). *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let file = SourceFile.create ~check_abs_path:false "m.m"

let loc = {(Location.none file) with line= 4; col= 1}

let objc_class = Typ.Name.Objc.from_string

let ptr name = Typ.mk_ptr (Typ.mk_struct name)

let base = objc_class "Base"

let a = objc_class "A"

let method_ ?(parameters = []) class_name name =
  Procname.ObjC_Cpp
    (Procname.ObjC_Cpp.make class_name name ObjCInstanceMethod NoTemplate parameters)


(* [Base] declares [copy] (its attributes stored only) and [dealloc]; [A] declares [setC:] and
   [setD:]: its synthesized [dealloc] is none of its methods, nor is the [copy] [A] does not
   declare *)
let base_copy = method_ base "copy"

let base_dealloc = method_ base "dealloc"

let a_copy = method_ a "copy"

let a_dealloc = method_ a "dealloc"

let set_c = method_ a "setC:" ~parameters:[Some base]

let set_d = method_ a "setD:" ~parameters:[Some base]

let fill_tenv tenv =
  Tenv.mk_struct tenv ~methods:(List.map [base_copy; base_dealloc] ~f:Struct.mk_tenv_method) base
  |> ignore ;
  Tenv.mk_struct tenv ~supers:[base]
    ~methods:(List.map [set_c; set_d] ~f:Struct.mk_tenv_method)
    ~source_file:file a
  |> ignore


let self typ = (Mangled.from_string "self", typ, Annot.Item.empty)

let attrs ?(formals = []) ?(ret_type = StdTyp.void) ~is_defined pname =
  { (ProcAttributes.default file pname) with
    is_defined
  ; loc
  ; formals
  ; ret_type
  ; clang_method_kind= OBJC_INSTANCE }


(* [pname] calls each of [callees] on its receiver, of type [*A] *)
let define cfg ?(formals = [self (ptr a)]) ?(callees = []) pname =
  let pdesc = Cfg.create_proc_desc cfg (attrs ~formals ~is_defined:true pname) in
  let instrs =
    List.concat_map callees ~f:(fun callee ->
        let id = Ident.create_fresh Ident.knormal in
        [ Sil.Load {id; e= Exp.Lvar (Pvar.mk (Mangled.from_string "self") pname); typ= ptr a; loc}
        ; Sil.Call
            ( (Ident.create_fresh Ident.knormal, ptr base)
            , Exp.Const (Cfun callee)
            , [(Exp.Var id, ptr a)]
            , loc
            , CallFlags.default ) ] )
  in
  let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[]


let capture textual_file text ~attributes_only =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil ~attributes_only textual_file module_
  |> Result.map ~f:(fun (({cfg; tenv} : TextualParser.TextualFile.sil), _) -> (cfg, tenv))
  |> Result.map_error ~f:snd


let%expect_test "synthesized Objective-C members and preanalysis callees read back as captured" =
  let tenv = Tenv.create () in
  fill_tenv tenv ;
  let cfg = Cfg.create () in
  (* the frontend stores the attributes of [Base.copy], which it declares, without a procdesc *)
  TextualOfSil.record_bodiless_method
    (attrs base_copy ~is_defined:false ~formals:[self (ptr base)] ~ret_type:(ptr base)) ;
  (* and of [Base.dealloc], which no procedure of the module calls: it is declared as a C++
     destructor is *)
  TextualOfSil.record_bodiless_method
    (attrs base_dealloc ~is_defined:false ~formals:[self (ptr base)]) ;
  (* the synthesized [dealloc] *)
  define cfg a_dealloc ;
  (* the setters CAddImplicitGettersSetters builds call [copy]: [Base.copy], declared, and
     [A.copy], which no class declares *)
  define cfg set_c
    ~formals:[self (ptr a); (Mangled.from_string "c", ptr base, Annot.Item.empty)]
    ~callees:[base_copy] ;
  define cfg set_d
    ~formals:[self (ptr a); (Mangled.from_string "d", ptr base, Annot.Item.empty)]
    ~callees:[a_copy] ;
  let text = TextualOfSil.to_string ~lang:C ~filename:"m.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      List.exists ["define"; "declare"] ~f:(fun prefix -> String.is_prefix line ~prefix) )
  |> List.sort ~compare:String.compare |> List.iter ~f:print_endline ;
  let textual_file = Textual.SourceFile.create "m.sil" in
  let attributes_only = Cfg.create () in
  ( match capture textual_file text ~attributes_only with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok (back, back_tenv) ->
      let stored cfg pname =
        if Procname.Hash.mem cfg pname then "procdesc"
        else if Procname.Hash.mem attributes_only pname then "attributes"
        else "nothing"
      in
      List.iter [base_copy; base_dealloc; a_copy; a_dealloc; set_c; set_d] ~f:(fun pname ->
          let native = if Procname.Hash.mem cfg pname then "procdesc" else "" in
          let native =
            if String.is_empty native then
              if List.mem [base_copy; base_dealloc] pname ~equal:Procname.equal then "attributes"
              else "nothing"
            else native
          in
          let read = stored back pname in
          printf "%a: %s%s@\n" Procname.pp_unique_id pname read
            (if String.equal read native then "" else " (differs from the capture)") ) ;
      List.iter [base; a] ~f:(fun name ->
          let methods tenv =
            Tenv.lookup tenv name
            |> Option.value_map ~default:[] ~f:(fun ({methods} : Struct.t) ->
                List.map methods ~f:(fun m -> Procname.to_unique_id (Struct.name_of_tenv_method m)) )
            |> List.sort ~compare:String.compare
          in
          printf "%a methods: [%s]%s@\n" Typ.Name.pp name
            (String.concat ~sep:", " (methods back_tenv))
            ( if List.equal String.equal (methods back_tenv) (methods tenv) then ""
              else " (differs from the capture)" ) ) ) ;
  [%expect
    {|
    declare .plain_name = "copy" .member = "no" .stored = "none" A.`copy[instance]`(*A) : *Base
    declare .plain_name = "copy" .stored = "attributes" Base.`copy[instance]`(self: *Base) : *Base
    declare .plain_name = "dealloc" Base.`dealloc[instance]`(self: *Base) : void @[4:1]
    declare .plain_name = "setC:" A.`setC:(class Base)[instance]`(*A, *Base) : void @[4:1]
    declare .plain_name = "setD:" A.`setD:(class Base)[instance]`(*A, *Base) : void @[4:1]
    define .plain_name = "dealloc" .member = "no" A.`dealloc[instance]`(self: *A) : void { @[4:1]
    define .plain_name = "setC:" A.`setC:(class Base)[instance]`(self: *A, c: *Base) : void { @[4:1]
    define .plain_name = "setD:" A.`setD:(class Base)[instance]`(self: *A, d: *Base) : void { @[4:1]
    class Base.copy[instance]: attributes
    class Base.dealloc[instance]: attributes
    class A.copy[instance]: nothing
    class A.dealloc[instance]: procdesc
    class A.setC:(class Base)[instance]: procdesc
    class A.setD:(class Base)[instance]: procdesc
    class Base methods: [class Base.copy[instance], class Base.dealloc[instance]]
    class A methods: [class A.setC:(class Base)[instance], class A.setD:(class Base)[instance]]
    |}]


(* [.stored = "attributes"] says where a declaration's attributes go, not what they are: those of
   [take_stored_bad], whose formal is annotated, and of [plain_stored_ok] are the attributes each
   gets without the marker; [take] has no marker; [defined_stored_ok] is defined, and its procdesc
   is all it gets *)
let%expect_test "a declaration stored as attributes only keeps its attributes" =
  let text ~stored =
    (* blanks without the marker, for the names to have the same locations *)
    let marker = {|.stored = "attributes" |} in
    let stored = if stored then marker else String.make (String.length marker) ' ' in
    F.asprintf
      {|.source_language = "C"
declare %stake_stored_bad(x: .annot = "Nonnull" *int) : void
declare take(x: .annot = "Nonnull" *int) : void
declare %splain_stored_ok(x: *int) : void
define defined_stored_ok(x: .annot = "Nonnull" *int) : void {
  #entry:
    ret null
}
declare %sdefined_stored_ok(x: .annot = "Nonnull" *int) : void
define caller(p: *int) : void {
  #entry:
    n0: *int = load &p
    n1 = take_stored_bad(n0)
    n2 = take(n0)
    n3 = plain_stored_ok(n0)
    n4 = defined_stored_ok(n0)
    ret null
}
|}
      stored stored stored
  in
  (* where the capture puts a procedure, and its attributes *)
  let read ~stored =
    let attributes_only = Cfg.create () in
    match capture (Textual.SourceFile.create "c.sil") (text ~stored) ~attributes_only with
    | Error _ ->
        print_endline "capture failed" ;
        fun _ -> ("nothing", None)
    | Ok (cfg, _) ->
        fun pname ->
          let found =
            List.filter_map
              [("procdesc", cfg); ("attributes", attributes_only)]
              ~f:(fun (where, cfg) ->
                Procname.Hash.find_opt cfg pname
                |> Option.map ~f:(fun pdesc -> (where, Procdesc.get_attributes pdesc)) )
          in
          ( ( if List.is_empty found then "nothing"
              else String.concat ~sep:" and " (List.map found ~f:fst) )
          , List.hd found |> Option.map ~f:snd )
  in
  let marked = read ~stored:true and unmarked = read ~stored:false in
  let pp_attributes =
    Option.value_map ~default:[] ~f:(fun attributes ->
        F.asprintf "%a" ProcAttributes.pp attributes |> String.split_lines )
  in
  let formal_annots =
    Option.value_map ~default:[] ~f:(fun ({formals} : ProcAttributes.t) ->
        List.map formals ~f:(fun (_, _, annots) -> F.asprintf "%a" Annot.Item.pp annots) )
  in
  List.iter ["take_stored_bad"; "take"; "plain_stored_ok"; "defined_stored_ok"] ~f:(fun name ->
      let pname = Procname.from_string_c_fun name in
      let where, attributes = marked pname and where', attributes' = unmarked pname in
      let lines = pp_attributes attributes and lines' = pp_attributes attributes' in
      printf "%s: %s, formal annotations [%s]; without the marker: %s, %s@\n" name where
        (String.concat ~sep:"; " (formal_annots attributes))
        where'
        ( if
            List.equal String.equal lines lines'
            && List.equal String.equal (formal_annots attributes) (formal_annots attributes')
          then "the same attributes"
          else
            F.asprintf "other attributes: %s"
              (String.concat ~sep:" | "
                 (List.filter lines ~f:(fun l -> not (List.mem lines' l ~equal:String.equal))) ) ) ) ;
  [%expect
    {|
    take_stored_bad: attributes, formal annotations [<_Nonnull>]; without the marker: procdesc, the same attributes
    take: procdesc, formal annotations [<_Nonnull>]; without the marker: procdesc, the same attributes
    plain_stored_ok: attributes, formal annotations [<>]; without the marker: procdesc, the same attributes
    defined_stored_ok: procdesc, formal annotations [<_Nonnull>]; without the marker: procdesc, the same attributes
    |}]
