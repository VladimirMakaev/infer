(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Java frontend records that javac generated a method (synthetic: the constructor of a lambda's
   class, an access method) or that it is a bridge to a method with a more specific signature. The
   preanalysis inlines the calls to such a method, and annotation reachability and lineage skip it.
   Each flag is an attribute of the procedure, [.synthetic] and [.bridge], and is read back; a
   method with neither keeps neither. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let loc = Location.none sourcefile

let java_name = Typ.Name.Java.from_string

let ptr name = Typ.mk_ptr (Typ.mk_struct (java_name name))

(* a constructor has no return type, as the Java frontend names it *)
let java_method class_name method_name parameters =
  let return_type =
    if String.equal method_name Procname.Java.constructor_method_name then None
    else Some StdTyp.void
  in
  Procname.make_java ~class_name:(java_name class_name) ~return_type ~method_name ~parameters
    ~kind:Non_Static


(* [C$1.<init>()], the constructor of a lambda's class: synthetic; [C.compareTo(Object)], the
   bridge javac adds for [C.compareTo(C)]: bridge and synthetic; [C.run()]: neither *)
let methods =
  [ (java_method "C$1" Procname.Java.constructor_method_name [], "C$1", true, false)
  ; (java_method "C" "compareTo" [ptr "java.lang.Object"], "C", true, true)
  ; (java_method "C" "run" [], "C", false, false) ]


let program () =
  let cfg = Cfg.create () in
  List.iter methods ~f:(fun (pname, class_name, is_synthetic_method, is_bridge_method) ->
      let attrs =
        { (ProcAttributes.default sourcefile pname) with
          is_defined= true
        ; loc
        ; formals=
            (Mangled.from_string "this", ptr class_name, Annot.Item.empty)
            :: List.mapi (Procname.get_parameters pname) ~f:(fun i _ ->
                (Mangled.from_string (F.sprintf "o%d" i), ptr "java.lang.Object", Annot.Item.empty) )
        ; ret_type= StdTyp.void
        ; is_synthetic_method
        ; is_bridge_method }
      in
      let pdesc = Cfg.create_proc_desc cfg attrs in
      let node kind = Procdesc.create_node pdesc loc kind [] in
      let start = node Start_node in
      let exit = node Exit_node in
      Procdesc.set_start_node pdesc start ;
      Procdesc.set_exit_node pdesc exit ;
      Procdesc.node_set_succs pdesc start ~normal:[exit] ~exn:[] ) ;
  cfg


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let pp_flags fmt (attrs : ProcAttributes.t) =
  let names =
    List.filter_map
      [(attrs.is_synthetic_method, "synthetic"); (attrs.is_bridge_method, "bridge")]
      ~f:(fun (has, name) -> Option.some_if has name)
  in
  F.pp_print_string fmt (if List.is_empty names then "(none)" else String.concat ~sep:" " names)


let print_read_back textual_file text pnames =
  match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok cfg ->
      List.iter pnames ~f:(fun pname ->
          match Procname.Hash.find_opt cfg pname with
          | Some pdesc ->
              printf "%a: %a@\n" Procname.pp pname pp_flags (Procdesc.get_attributes pdesc)
          | None ->
              printf "%a: no procedure@\n" Procname.pp pname )


let%expect_test "a Java method's synthetic and bridge flags are written and read back" =
  let cfg = program () in
  let text =
    TextualOfSil.to_string ~lang:Java ~filename:"C.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"define")
  |> List.iter ~f:print_endline ;
  print_endline "-- read back" ;
  print_read_back
    (Textual.SourceFile.create "C.sil")
    text
    (List.map methods ~f:(fun (pname, _, _, _) -> pname)) ;
  [%expect
    {|
    define C.run(this: *C) : void {
    define .synthetic .bridge C.compareTo_java::lang::Object(this: *C, o0: *java::lang::Object) : void {
    define .synthetic C$1.__sil_java_constructor(this: *C$1) : void {
    -- read back
    C$1.<init>(): synthetic
    void C.compareTo(Object): synthetic bridge
    void C.run(): (none)
    |}]


(* the attributes as written by hand, on a definition, in either order *)
let%expect_test "the flags are read from a hand-written module" =
  let text =
    {|
.source_language = "java"

define .bridge .synthetic C.compareTo(this: *C, o0: *java::lang::Object) : void {
  #entry:
    ret null
}

define .synthetic C.access$000(this: *C) : void {
  #entry:
    ret null
}

define C.run(this: *C) : void {
  #entry:
    ret null
}
|}
  in
  print_read_back
    (Textual.SourceFile.create "hand.sil")
    text
    [ java_method "C" "compareTo" [ptr "java.lang.Object"]
    ; java_method "C" "access$000" []
    ; java_method "C" "run" [] ] ;
  [%expect
    {|
    void C.compareTo(Object): synthetic bridge
    void C.access$000(): synthetic
    void C.run(): (none)
    |}]
