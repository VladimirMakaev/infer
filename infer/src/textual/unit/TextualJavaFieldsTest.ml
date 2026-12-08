(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Java frontend records facts of a method and a class that their types do not say: the classes
   a method's [throws] clause names, that a method is [native], that a class is an interface or an
   abstract class, and which of a class's fields are [static]. Each is written when it is not the
   default, on definitions and declarations, and read back. A class lists the declared callees
   that are its methods: method resolution does not look into an interface. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let java_name = Typ.Name.Java.from_string

let ptr name = Typ.mk_ptr (Typ.mk_struct (java_name name))

let file = SourceFile.create ~check_abs_path:false "Svc.java"

let at line col = {(Location.none file) with line; col}

let java_method ?(kind = Procname.Java.Non_Static) class_name method_name =
  Procname.make_java ~class_name:(java_name class_name) ~return_type:(Some StdTyp.void) ~method_name
    ~parameters:[] ~kind


(* the facts of a method this test sets *)
type facts = {exceptions: string list; native: bool}

let none = {exceptions= []; native= false}

let facts_of (attrs : ProcAttributes.t) = {exceptions= attrs.exceptions; native= attrs.is_native}

let pp_facts fmt {exceptions; native} =
  let items =
    (if List.is_empty exceptions then [] else ["throws " ^ String.concat ~sep:", " exceptions])
    @ if native then ["native"] else []
  in
  F.pp_print_string fmt (if List.is_empty items then "(none)" else String.concat ~sep:" " items)


type proc = {pname: Procname.t; is_defined: bool; facts: facts}

let procs =
  [ { pname= java_method "Svc" "read"
    ; is_defined= true
    ; facts= {none with exceptions= ["java.io.IOException"; "java.lang.InterruptedException"]} }
  ; (* the control: nothing is written for a method whose facts are the defaults *)
    {pname= java_method "Svc" "plain"; is_defined= true; facts= none}
  ; (* declared and called by [plain] *)
    {pname= java_method "Svc" "hash"; is_defined= false; facts= {none with native= true}}
  ; { pname= java_method "Svc" "load"
    ; is_defined= false
    ; facts= {none with exceptions= ["java.io.IOException"]} } ]


let declared = List.filter procs ~f:(fun p -> not p.is_defined)

let add_proc cfg {pname; is_defined; facts= {exceptions; native}} =
  let loc = at 10 3 in
  let this = (Mangled.from_string "this", ptr "Svc", Annot.Item.empty) in
  let attrs =
    { (ProcAttributes.default file pname) with
      is_defined
    ; loc
    ; formals= [this]
    ; ret_type= StdTyp.void
    ; exceptions
    ; is_native= native }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  if is_defined then (
    let calls =
      if Procname.equal pname (java_method "Svc" "plain") then
        (* [this.name], so that [Svc] is declared with its fields *)
        let this_id = Ident.create_fresh Ident.knormal in
        [ Sil.Load
            { id= this_id
            ; e= Exp.Lvar (Pvar.mk (Mangled.from_string "this") pname)
            ; typ= ptr "Svc"
            ; loc }
        ; Sil.Load
            { id= Ident.create_fresh Ident.knormal
            ; e=
                Exp.Lfield
                  ( {exp= Exp.Var this_id; is_implicit= false}
                  , Fieldname.make (java_name "Svc") "name"
                  , Typ.mk_struct (java_name "Svc") )
            ; typ= ptr "java.lang.String"
            ; loc } ]
        @ List.map declared ~f:(fun callee ->
            Sil.Call
              ( (Ident.create_fresh Ident.knormal, StdTyp.void)
              , Exp.Const (Cfun callee.pname)
              , [(Exp.null, ptr "Svc")]
              , loc
              , CallFlags.default ) )
      else []
    in
    let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
    let start = node Start_node [] in
    let body = node (Stmt_node MethodBody) calls in
    let exit = node Exit_node [] in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
    Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] )


(* [interface Shape {}], [abstract class Base {}] (its location known) and
   [class Svc extends Base implements Shape { String name; static int COUNT; }] *)
let classes :
    ( string
    * Struct.java_class_kind
    * Location.t option
    * (string * Typ.t) list
    * (string * Typ.t) list )
    list =
  [ ("Shape", Struct.Interface, None, [], [])
  ; ("Base", Struct.AbstractClass, Some (at 3 1), [], [])
  ; ( "Svc"
    , Struct.NormalClass
    , Some (at 5 1)
    , [("name", ptr "java.lang.String")]
    , [("COUNT", StdTyp.int)] ) ]


(* [Svc] lists its defined methods and the declared [hash], not [load]: a declared callee is a
   method of its class only when the class lists it *)
let svc_methods = ["read"; "plain"; "hash"]

let fill_tenv tenv =
  List.iter classes ~f:(fun (name, kind, loc, fields, statics) ->
      let mk (field, typ) = Struct.mk_field (Fieldname.make (java_name name) field) typ in
      let is_svc = String.equal name "Svc" in
      let supers = if is_svc then [java_name "Base"; java_name "Shape"] else [] in
      let methods =
        if is_svc then
          List.map svc_methods ~f:(fun m -> Struct.mk_tenv_method (java_method "Svc" m))
        else []
      in
      Tenv.mk_struct tenv ~fields:(List.map fields ~f:mk) ~statics:(List.map statics ~f:mk) ~supers
        ~methods
        ~class_info:(JavaClassInfo {kind; loc})
        (java_name name)
      |> ignore )


let pp_kind fmt (kind : Struct.java_class_kind) =
  F.pp_print_string fmt
    ( match kind with
    | Interface ->
        "interface"
    | AbstractClass ->
        "abstract"
    | NormalClass ->
        "class" )


let pp_fields fmt fields =
  Pp.seq ~sep:", "
    (fun fmt ({name} : Struct.field) -> F.pp_print_string fmt (Fieldname.get_field_name name))
    fmt fields


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg; tenv} : TextualParser.TextualFile.sil), _) -> (cfg, tenv))
  |> Result.map_error ~f:snd


let%expect_test "the Java facts of methods and classes are written when set and read back" =
  let tenv = Tenv.create () in
  fill_tenv tenv ;
  let cfg = Cfg.create () in
  List.iter procs ~f:(add_proc cfg) ;
  let text = TextualOfSil.to_string ~lang:Java ~filename:"Svc.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      List.exists ["define"; "declare"; "type"] ~f:(fun prefix -> String.is_prefix line ~prefix) )
  |> List.sort ~compare:String.compare |> List.iter ~f:print_endline ;
  let textual_file = Textual.SourceFile.create "Svc.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok (back, back_tenv) ->
      List.iter procs ~f:(fun {pname; facts} ->
          match Procname.Hash.find_opt back pname with
          | None ->
              printf "%a: no procedure read back@\n" Procname.pp pname
          | Some pdesc ->
              let read = facts_of (Procdesc.get_attributes pdesc) in
              printf "%a: %a%s@\n" Procname.pp pname pp_facts read
                (if Poly.equal read facts then "" else " (differs from the capture)") ) ;
      List.iter classes ~f:(fun (name, kind, _, _, _) ->
          let native = Tenv.lookup tenv (java_name name) |> Option.value_exn in
          match Tenv.lookup back_tenv (java_name name) with
          | None ->
              printf "%s: not read back@\n" name
          | Some ({class_info; fields; statics; methods} : Struct.t) ->
              let read_kind =
                match class_info with JavaClassInfo {kind} -> Some kind | _ -> None
              in
              let same_fields a b =
                List.equal Fieldname.equal
                  (List.map a ~f:(fun ({name} : Struct.field) -> name))
                  (List.map b ~f:(fun ({name} : Struct.field) -> name))
              in
              let method_names methods =
                List.map methods ~f:(fun m -> Procname.get_method (Struct.name_of_tenv_method m))
                |> List.sort ~compare:String.compare
              in
              printf "%s: %a; fields [%a]; statics [%a]; methods [%s]%s@\n" name (Pp.option pp_kind)
                read_kind pp_fields fields pp_fields statics
                (String.concat ~sep:", " (method_names methods))
                ( if
                    Option.exists read_kind ~f:(Poly.equal kind)
                    && same_fields fields native.fields
                    && same_fields statics native.statics
                    && List.equal String.equal (method_names methods) (method_names native.methods)
                  then ""
                  else " (differs from the capture)" ) ) ) ;
  [%expect
    {|
    declare .member .native Svc.hash(*Svc) : void @[10:3]
    declare .throws = "java.io.IOException" Svc.`load`(*Svc) : void @[10:3]
    define .throws = "java.io.IOException", "java.lang.InterruptedException" Svc.read(this: *Svc) : void { @[10:3]
    define Svc.plain(this: *Svc) : void { @[10:3]
    type Base = .abstract {} @[3:1]
    type Shape = .kind = "interface" {}
    type Svc extends Base, Shape = {name: *java::lang::String; COUNT: .static int} @[5:1]
    void Svc.read(): throws java.io.IOException, java.lang.InterruptedException
    void Svc.plain(): (none)
    void Svc.hash(): native
    void Svc.load(): throws java.io.IOException
    Shape: [Some interface]; fields []; statics []; methods []
    Base: [Some abstract]; fields []; statics []; methods []
    Svc: [Some class]; fields [name]; statics [COUNT]; methods [hash, plain, read]
    |}]
