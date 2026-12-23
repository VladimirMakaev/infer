(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module T = SummaryExport.Testing
module C = Absint.SummaryExportCommon
module J = ATDGenerated.Jsonsummary_t
module S = ATDGenerated.Jsonsummary_j

let%expect_test "the language of a translation unit, from its file name" =
  List.iter
    ["a.c"; "a.cc"; "a.cpp"; "a.cxx"; "a.c++"; "a.C"; "a.cp"; "a.CPP"; "a.m"; "a.mm"; "a.h"; "a.rs"]
    ~f:(fun file ->
      F.printf "%-6s %s@\n" file
        ( match T.language_of_unit (SourceFile.create file) with
        | Ok `C ->
            "c"
        | Ok `Cpp ->
            "cpp"
        | Error reason ->
            "unexported: " ^ reason ) ) ;
  [%expect
    {|
    a.c    c
    a.cc   cpp
    a.cpp  cpp
    a.cxx  cpp
    a.c++  cpp
    a.C    cpp
    a.cp   cpp
    a.CPP  cpp
    a.m    unexported: objc
    a.mm   unexported: objc
    a.h    unexported: unknown_language
    a.rs   unexported: unknown_language
    |}]


let%expect_test "record ids: a C record within its translation unit, a C++ record globally" =
  let c_struct = Typ.CStruct (QualifiedCppName.of_qual_string "state") in
  let c_union = Typ.CUnion (QualifiedCppName.of_qual_string "u") in
  let cpp_class =
    Typ.CppClass
      {name= QualifiedCppName.of_qual_string "Ring"; template_spec_info= NoTemplate; is_union= false}
  in
  F.printf "%s@\n%s@\n%s@\n%s@\n%s@\n" (T.record_id "dir/a.c" c_struct) (T.record_id "b.c" c_struct)
    (T.record_id "b.c" c_union) (T.record_id "x.cpp" cpp_class) (T.record_id "y.cc" cpp_class) ;
  [%expect
    {|
    struct state@dir/a.c
    struct state@b.c
    union u@b.c
    class Ring
    class Ring
    |}]


let procedure name =
  { J.id= "f"
  ; indirect_calls= []
  ; kind= `Function
  ; language= `C
  ; loc= {J.col= 0; file= "f.c"; line= 1}
  ; member_name= None
  ; name
  ; record= None
  ; signature=
      { J.formals= []
      ; ret= {J.const= false; desc= {C.empty_type_desc with void= true}; volatile= false}
      ; variadic= false }
  ; summaries= {J.bufferoverrun= None; pulse= None}
  ; translation_unit= "f.c" }


let%expect_test "a procedure outside the JSON subset is not exported (json_subset)" =
  List.iter
    [ ("plain", "f")
    ; ("U+00E9", "caf\xc3\xa9")
    ; ("U+FFFE", "f\xef\xbf\xbe")
    ; ("invalid UTF-8", "f\xff") ]
    ~f:(fun (label, name) ->
      F.printf "%-14s %s@\n" label
        ( match T.serialize_procedure (procedure name) with
        | Ok text ->
            text
        | Error what ->
            "unexported: json_subset (" ^ what ^ ")" ) ) ;
  [%expect
    {|
    plain          {"id":"f","kind":"function","language":"c","loc":{"file":"f.c","line":1},"name":"f","signature":{"formals":[],"return":{"desc":{"void":true}}},"summaries":{},"translation_unit":"f.c"}
    U+00E9         {"id":"f","kind":"function","language":"c","loc":{"file":"f.c","line":1},"name":"café","signature":{"formals":[],"return":{"desc":{"void":true}}},"summaries":{},"translation_unit":"f.c"}
    U+FFFE         unexported: json_subset (the noncharacter U+FFFE)
    invalid UTF-8  unexported: json_subset (invalid UTF-8)
    |}]


let%expect_test "nesting: a procedure is checked at its depth in the file, two levels down" =
  let type_ desc = {J.const= false; desc; volatile= false} in
  let rec pointers k t =
    if Int.equal k 0 then t else pointers (k - 1) (type_ {C.empty_type_desc with ptr= Some t})
  in
  let void = type_ {C.empty_type_desc with void= true} in
  let array elem = type_ {C.empty_type_desc with array= Some {J.elem; length= None}} in
  (* the deepest nesting of a compact text with no bracket inside its strings *)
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
  List.iter
    [pointers 253 void; array (pointers 252 void)]
    ~f:(fun ret ->
      let proc =
        let p = procedure "f" in
        {p with signature= {p.signature with ret}}
      in
      F.printf "depth %d on its own: %s@\n"
        (depth (C.jcs (S.string_of_procedure proc)))
        ( match T.serialize_procedure proc with
        | Ok _ ->
            "exported"
        | Error what ->
            "unexported: json_subset (" ^ what ^ ")" ) ) ;
  [%expect
    {|
    depth 510 on its own: exported
    depth 511 on its own: unexported: json_subset (nesting deeper than 512)
    |}]


let%expect_test "the empty document: the envelope around an empty list of procedures" =
  let prefix, suffix =
    T.split_envelope (T.envelope ~translation_units:[] ~types:[] ~unexported:[])
  in
  (* the version string depends on the build *)
  let prefix =
    Str.global_replace (Str.regexp {|"infer_version":"[^"]*"|}) {|"infer_version":"..."|} prefix
  in
  F.printf "%s|%s@\n" prefix suffix ;
  [%expect
    {| {"format":"infer-summary-export","infer_version":"...","procedures":[|],"sections":{"bufferoverrun":{"major":1,"minor":0},"pulse":{"major":1,"minor":0}},"translation_units":[],"types":[],"version":{"major":1,"minor":1}} |}]


let%test_module "record definitions (section 5.3)" =
  ( module struct
    let cpp name =
      Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:false
        (QualifiedCppName.of_qual_string name)


    (* as capture writes them: the fields of the bases flattened in, in declaration order *)
    let ctx =
      let tenv = Tenv.create () in
      let mk ?(supers = []) name fields =
        let fields =
          List.map fields ~f:(fun (cls, f, t) -> Struct.mk_field (Fieldname.make (cpp cls) f) t)
        in
        ignore (Tenv.mk_struct tenv ~supers ~fields (cpp name))
      in
      mk "Left" [("Left", "x", StdTyp.int)] ;
      mk "Right" [("Right", "x", Typ.mk (Tint ILong))] ;
      mk "Both"
        ~supers:[cpp "Left"; cpp "Right"]
        [("Left", "x", StdTyp.int); ("Right", "x", Typ.mk (Tint ILong)); ("Both", "b", StdTyp.int)] ;
      mk "ABase" [("ABase", "y", StdTyp.int)] ;
      mk "ZDerived"
        ~supers:[cpp "ABase"]
        [ ("ABase", "y", StdTyp.int)
        ; ("ZDerived", "z", StdTyp.int)
        ; ("ZDerived", "y", Typ.mk (Tint IChar)) ] ;
      { C.tenv= Some tenv
      ; formals= []
      ; ret_type= StdTyp.void
      ; global_type= (fun _ -> None)
      ; register_record= Typ.Name.to_string }


    let%expect_test "own fields only, sorted by name; the inherited ones through supers" =
      List.iter ["Left"; "Right"; "Both"; "ABase"; "ZDerived"] ~f:(fun r ->
          F.printf "%s@\n" (S.string_of_record_def (SummaryExport.Testing.record ctx (cpp r))) ) ;
      [%expect
        {|
        {"c_name":"Left","fields":[["x",{"desc":{"int":"int"}}]],"id":"class Left"}
        {"c_name":"Right","fields":[["x",{"desc":{"int":"long"}}]],"id":"class Right"}
        {"c_name":"Both","fields":[["b",{"desc":{"int":"int"}}]],"id":"class Both","supers":["class Left","class Right"]}
        {"c_name":"ABase","fields":[["y",{"desc":{"int":"int"}}]],"id":"class ABase"}
        {"c_name":"ZDerived","fields":[["y",{"desc":{"int":"char"}}],["z",{"desc":{"int":"int"}}]],"id":"class ZDerived","supers":["class ABase"]}
        |}]
  end )


let%test_module "record definitions: all own fields by name, or opaque (section 5.3)" =
  ( module struct
    let cpp name =
      Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:false
        (QualifiedCppName.of_qual_string name)


    let ctx =
      let tenv = Tenv.create () in
      let mk name fields =
        let fields =
          List.map fields ~f:(fun (cls, f, t) -> Struct.mk_field (Fieldname.make (cpp cls) f) t)
        in
        ignore (Tenv.mk_struct tenv ~fields (cpp name))
      in
      (* declared z before a *)
      mk "ZA" [("ZA", "z", StdTyp.int); ("ZA", "a", Typ.mk (Tint IChar))] ;
      (* struct AU { int k; union { int x; }; } *)
      mk "AU::U" [("AU::U", "x", StdTyp.int)] ;
      mk "AU" [("AU", "k", StdTyp.int); ("AU", "__anon_field_0", Typ.mk_struct (cpp "AU::U"))] ;
      (* struct Real { int __anon_field_0; union { int x; }; }: two fields with one name *)
      mk "Real"
        [ ("Real", "__anon_field_0", StdTyp.int)
        ; ("Real", "__anon_field_0", Typ.mk_struct (cpp "AU::U")) ] ;
      (* a field whose type the format has no form for (a template type variable) *)
      mk "Tmpl" [("Tmpl", "n", StdTyp.int); ("Tmpl", "t", Typ.mk (TVar "T"))] ;
      (* two block-local classes S of one function, merged under one type name *)
      mk "S" [("S", "x", StdTyp.int); ("S", "x", Typ.mk (Tint ILong))] ;
      { C.tenv= Some tenv
      ; formals= []
      ; ret_type= StdTyp.void
      ; global_type= (fun _ -> None)
      ; register_record= Typ.Name.to_string }


    let%expect_test
        "an anonymous member, a shared name or an unwritable type make the record opaque" =
      List.iter ["ZA"; "AU"; "Real"; "Tmpl"; "S"; "Undefined"] ~f:(fun r ->
          F.printf "%s@\n" (S.string_of_record_def (SummaryExport.Testing.record ctx (cpp r))) ) ;
      [%expect
        {|
        {"c_name":"ZA","fields":[["a",{"desc":{"int":"char"}}],["z",{"desc":{"int":"int"}}]],"id":"class ZA"}
        {"c_name":"AU","id":"class AU","opaque":true}
        {"c_name":"Real","id":"class Real","opaque":true}
        {"c_name":"Tmpl","id":"class Tmpl","opaque":true}
        {"c_name":"S","id":"class S","opaque":true}
        {"c_name":"Undefined","id":"class Undefined","opaque":true}
        |}]
  end )


let record_ctx tenv =
  { C.tenv
  ; formals= []
  ; ret_type= StdTyp.void
  ; global_type= (fun _ -> None)
  ; register_record= Typ.Name.to_string }


let%expect_test "a record capture saw only declared (a placeholder) is opaque" =
  let tenv = Tenv.create () in
  let declared = Typ.CStruct (QualifiedCppName.of_qual_string "opaque") in
  let empty = Typ.CStruct (QualifiedCppName.of_qual_string "empty") in
  (* struct opaque; struct empty {}; *)
  ignore (Tenv.mk_struct tenv ~dummy:true declared) ;
  ignore (Tenv.mk_struct tenv empty) ;
  List.iter [declared; empty] ~f:(fun r ->
      F.printf "%s@\n" (S.string_of_record_def (T.record (record_ctx (Some tenv)) r)) ) ;
  [%expect
    {|
    {"c_name":"struct opaque","id":"struct opaque","opaque":true}
    {"c_name":"struct empty","id":"struct empty"}
    |}]


let%expect_test "c_name: absent only for the names the clang plugin makes up" =
  let quals = QualifiedCppName.of_list in
  let cpp ?(args = []) q =
    Typ.Name.Cpp.from_qual_name
      ( if List.is_empty args then Typ.NoTemplate
        else Typ.Template {mangled= None; args= List.map args ~f:(fun a -> Typ.TType a)} )
      ~is_union:false (quals q)
  in
  let anonymous = cpp ["anonymous_struct_a.cpp:1:8"] in
  let named = cpp ["not_anonymous_state"] in
  List.iter
    [ Typ.CStruct (quals ["not_anonymous_state"])
    ; Typ.CStruct (quals ["anonymous_struct_x"])
    ; Typ.CStruct (quals ["anonymous_struct__src_a.c:3:9"])
    ; Typ.CUnion (quals ["anonymous_union_a.c:4:3"])
    ; named
    ; cpp ["Outer"; "anonymous_class_a.cpp:2:3"]
    ; cpp ["anonymous_namespace_a.cpp"; "Hidden"]
    ; (* [#line 1 "detail"], an invalid location, a file without an extension *)
      cpp ["anonymous_namespace_detail"; "InDetail"]
    ; cpp ["anonymous_namespace_invalid_loc"; "S"]
    ; cpp ["anonymous_namespace__usr_include_foo"; "S"]
    ; (* declared namespaces: one sharing only [anonymous_namespace], one taken for made up *)
      cpp ["anonymous_namespaces"; "Real"]
    ; cpp ["anonymous_namespace_tools"; "Real"]
    ; (* a tag with an invalid location, a declared tag sharing its prefix, a file without an
         extension *)
      Typ.CStruct (quals ["anonymous_struct"])
    ; Typ.CStruct (quals ["anonymous_structure"])
    ; Typ.CStruct (quals ["anonymous_struct_detail:2:3"])
    ; cpp ["lambda_a.cpp:7_0123abcd"]
    ; cpp ~args:[Typ.mk_ptr (Typ.mk_struct named)] ["Box"]
    ; cpp ~args:[Typ.mk_ptr (Typ.mk_struct anonymous)] ["Box"] ]
    ~f:(fun r ->
      F.printf "%-45s %s@\n" (Typ.Name.to_string r)
        (Option.value (T.record (record_ctx None) r).c_name ~default:"(none)") ) ;
  [%expect
    {|
    struct not_anonymous_state                    struct not_anonymous_state
    struct anonymous_struct_x                     struct anonymous_struct_x
    struct anonymous_struct__src_a.c:3:9          (none)
    union anonymous_union_a.c:4:3                 (none)
    class not_anonymous_state                     not_anonymous_state
    class Outer::anonymous_class_a.cpp:2:3        (none)
    class anonymous_namespace_a.cpp::Hidden       (none)
    class anonymous_namespace_detail::InDetail    (none)
    class anonymous_namespace_invalid_loc::S      (none)
    class anonymous_namespace__usr_include_foo::S (none)
    class anonymous_namespaces::Real              anonymous_namespaces::Real
    class anonymous_namespace_tools::Real         (none)
    struct anonymous_struct                       (none)
    struct anonymous_structure                    struct anonymous_structure
    struct anonymous_struct_detail:2:3            (none)
    class lambda_a.cpp:7_0123abcd                 (none)
    class Box<not_anonymous_state*>               Box<not_anonymous_state*>
    class Box<anonymous_struct_a.cpp:1:8*>        (none)
    |}]


(** {2 The writer}

    On attributes, type environments and CFGs built here as clang capture writes them, with empty
    sections: what the writer adds to the checkers' sections. *)

module Writer = struct
  type proc =
    { pname: Procname.t
    ; attributes: ProcAttributes.t option
    ; summary: bool  (** a Pulse or buffer-overrun summary *)
    ; sections: C.ctx -> J.summaries
    ; cfg: ProcAttributes.t -> Procdesc.t option }

  let c_struct tag = Typ.CStruct (QualifiedCppName.of_qual_string tag)

  let cpp_class name =
    Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:false
      (QualifiedCppName.of_qual_string name)


  let ptr_to name = Typ.mk_ptr (Typ.mk_struct name)

  let define ?class_info tenv name fields =
    let fields = List.map fields ~f:(fun (f, t) -> Struct.mk_field (Fieldname.make name f) t) in
    ignore (Tenv.mk_struct tenv ?class_info ~fields name)


  (* what capture enters for a record it sees only declared *)
  let declare tenv name = ignore (Tenv.mk_struct tenv ~dummy:true name)

  let tenv records =
    let tenv = Tenv.create () in
    List.iter records ~f:(fun f -> f tenv) ;
    tenv


  (** [int name(formals)], defined in [file] (at [loc_file], under a [#line] directive) *)
  let fn ?(summary = true) ?(sections = fun _ -> {J.bufferoverrun= None; pulse= None})
      ?(attributes = true) ?(cfg = fun _ -> None) ?loc_file file name formals =
    let tu = SourceFile.create file in
    let pname = Procname.from_string_c_fun name in
    let attrs =
      { (ProcAttributes.default tu pname) with
        formals= List.map formals ~f:(fun (n, t) -> (Mangled.from_string n, t, Annot.Item.empty))
      ; ret_type= StdTyp.int
      ; loc=
          { (Location.none (Option.value_map loc_file ~default:tu ~f:SourceFile.create)) with
            line= 1
          ; col= 5 } }
    in
    {pname; attributes= Option.some_if attributes attrs; summary; sections; cfg}


  let source ?created ~tenvs procs =
    let find pname = List.find procs ~f:(fun p -> Procname.equal p.pname pname) in
    T.source ?created
      ~attributes:(fun pname -> Option.bind (find pname) ~f:(fun p -> p.attributes))
      ~sections:(fun pname ->
        match find pname with Some {summary= true; sections} -> Some sections | _ -> None )
      ~tenv:(fun tu -> List.Assoc.find tenvs ~equal:String.equal (SourceFile.to_string tu))
      ~procdesc:(fun pname ->
        Option.bind (find pname) ~f:(fun p -> Option.bind p.attributes ~f:p.cfg) )
      ~unit_procedures:(fun _ -> [])
      ~int_widths:(fun _ -> None)
      ()


  (** runs [f] on a fresh directory, then removes it *)
  let in_temp_dir f =
    let dir = IFilename.temp_dir "summary-export-test" "" in
    Exception.try_finally ~f:(fun () -> f dir) ~finally:(fun () -> Utils.rmtree dir)


  (** writes the export of [procs] to [path]; the error it fails with, if any *)
  let write ?source:src ~tenvs ~path procs =
    let src = Option.value src ~default:(source ~tenvs procs) in
    match T.write src ~path (List.map procs ~f:(fun p -> p.pname)) with
    | () ->
        None
    | exception Die.InferExternalError msg ->
        Some ("external error: " ^ String.strip msg)
    | exception Die.InferUserError msg ->
        Some ("user error: " ^ String.strip msg)


  let print_error ~dir error =
    Option.iter error ~f:(fun msg ->
        F.printf "%s@\n" (String.substr_replace_all msg ~pattern:dir ~with_:"<dir>") )


  let print_files dir =
    F.printf "files: %s@\n"
      ( Stdlib.Sys.readdir dir |> Array.to_list |> List.sort ~compare:String.compare
      |> String.concat ~sep:" " )


  let jcs to_string x = C.jcs (to_string x)

  let print_unexported (doc : J.export) =
    F.printf "unexported: %s@\n"
      ( if List.is_empty doc.unexported then "none"
        else
          List.map doc.unexported ~f:(fun (reason, n) -> Printf.sprintf "%s %d" reason n)
          |> String.concat ~sep:", " )


  (** the procedures' ids, the records and [unexported] *)
  let print_outline path =
    let doc = S.export_of_string (In_channel.read_all path) in
    F.printf "procedures: %s@\n"
      (List.map doc.procedures ~f:(fun p -> p.J.id) |> String.concat ~sep:" ") ;
    List.iter doc.types ~f:(fun r -> F.printf "type %s@\n" (jcs S.string_of_record_def r)) ;
    print_unexported doc


  (** the whole document, one element per line, [infer_version] left out *)
  let print_document path =
    let text = In_channel.read_all path in
    let doc = S.export_of_string text in
    F.printf "%s %d.%d, sections %s@\n" doc.format doc.version.major doc.version.minor
      ( List.map doc.sections ~f:(fun (s, (v : J.version)) ->
            Printf.sprintf "%s %d.%d" s v.major v.minor )
      |> String.concat ~sep:", " ) ;
    F.printf "procedures:@\n" ;
    List.iter doc.procedures ~f:(fun p -> F.printf "  %s@\n" (jcs S.string_of_procedure p)) ;
    F.printf "translation_units:@\n" ;
    List.iter doc.translation_units ~f:(fun u ->
        F.printf "  %s@\n" (jcs S.string_of_translation_unit u) ) ;
    F.printf "types:@\n" ;
    List.iter doc.types ~f:(fun r -> F.printf "  %s@\n" (jcs S.string_of_record_def r)) ;
    print_unexported doc ;
    (* the elements above are all of the file, which is the RFC 8785 text of the document *)
    F.printf "the file is the JCS of its document and a newline: %b@\n"
      (String.equal text (jcs S.string_of_export doc ^ "\n"))
end

let%expect_test "a unit whose target is unknown: its procedures as usual, its record marked" =
  let open Writer in
  let tenvs = [("a.c", tenv []); ("b.c", tenv [])] in
  let procs = [fn "a.c" "k" [("x", StdTyp.int)]; fn "b.c" "u" [("x", StdTyp.int)]] in
  let target tu =
    match SourceFile.to_string tu with
    | "a.c" ->
        Some
          (TargetInfo.Known
             { triple= "x86_64-unknown-linux-gnu"
             ; compiler= {id= "clang"; version= "18.1.8"}
             ; macros= [("__x86_64__", Some "1")] } )
    | _ ->
        Some (TargetInfo.Unknown "timed out after 60s")
  in
  let find pname = List.find procs ~f:(fun p -> Procname.equal p.pname pname) in
  let src =
    T.source ~target
      ~attributes:(fun pname -> Option.bind (find pname) ~f:(fun p -> p.attributes))
      ~sections:(fun pname ->
        match find pname with Some {summary= true; sections} -> Some sections | _ -> None )
      ~tenv:(fun tu -> List.Assoc.find tenvs ~equal:String.equal (SourceFile.to_string tu))
      ~procdesc:(fun pname ->
        Option.bind (find pname) ~f:(fun p -> Option.bind p.attributes ~f:p.cfg) )
      ~unit_procedures:(fun _ -> [])
      ~int_widths:(fun _ -> None)
      ()
  in
  in_temp_dir (fun dir ->
      let path = Filename.concat dir "summary-export.json" in
      let error = write ~source:src ~tenvs ~path procs in
      ignore [%expect.output] ;
      print_error ~dir error ;
      let doc = S.export_of_string (In_channel.read_all path) in
      F.printf "procedures: %s@\n"
        (List.map doc.procedures ~f:(fun p -> p.J.id) |> String.concat ~sep:" ") ;
      List.iter doc.translation_units ~f:(fun u ->
          F.printf "%s@\n" (jcs S.string_of_translation_unit u) ) ) ;
  [%expect
    {|
    procedures: k u
    {"file":"a.c","target":{"compiler":{"id":"clang","version":"18.1.8"},"macros":{"__x86_64__":"1"},"triple":"x86_64-unknown-linux-gnu"}}
    {"file":"b.c","target_unknown":"timed out after 60s"}
    |}]


let%expect_test "a unit captured without --summary-export-target: target_unknown, not probed" =
  let open Writer in
  let tenvs = [("a.c", tenv [])] in
  let procs = [fn "a.c" "k" [("x", StdTyp.int)]] in
  let find pname = List.find procs ~f:(fun p -> Procname.equal p.pname pname) in
  let src =
    T.source
      ~target:(fun _ -> Some (TargetInfo.Unknown TargetInfo.not_probed_at_capture))
      ~attributes:(fun pname -> Option.bind (find pname) ~f:(fun p -> p.attributes))
      ~sections:(fun pname ->
        match find pname with Some {summary= true; sections} -> Some sections | _ -> None )
      ~tenv:(fun tu -> List.Assoc.find tenvs ~equal:String.equal (SourceFile.to_string tu))
      ~procdesc:(fun pname ->
        Option.bind (find pname) ~f:(fun p -> Option.bind p.attributes ~f:p.cfg) )
      ~unit_procedures:(fun _ -> [])
      ~int_widths:(fun _ -> None)
      ()
  in
  in_temp_dir (fun dir ->
      let path = Filename.concat dir "summary-export.json" in
      let error = write ~source:src ~tenvs ~path procs in
      ignore [%expect.output] ;
      print_error ~dir error ;
      let doc = S.export_of_string (In_channel.read_all path) in
      F.printf "procedures: %s@\n"
        (List.map doc.procedures ~f:(fun p -> p.J.id) |> String.concat ~sep:" ") ;
      List.iter doc.translation_units ~f:(fun u ->
          F.printf "%s@\n" (jcs S.string_of_translation_unit u) ) ) ;
  [%expect {|
    procedures: k
    {"file":"a.c","target_unknown":"not probed at capture"}
    |}]


let%expect_test "the records of a procedure left out do not reach the file" =
  let open Writer in
  let s = c_struct "s" in
  let tenvs =
    [ ("ok.c", tenv [(fun t -> define t s [("v", StdTyp.int)])])
    ; ("caf\xff.c", tenv [(fun t -> define t s [("v", StdTyp.int)])]) ]
  in
  in_temp_dir (fun dir ->
      let path = Filename.concat dir "summary-export.json" in
      let error =
        write ~tenvs ~path [fn "ok.c" "ok" [("p", ptr_to s)]; fn "caf\xff.c" "bad" [("p", ptr_to s)]]
      in
      ignore [%expect.output] ;
      print_error ~dir error ;
      print_outline path ) ;
  [%expect
    {|
    procedures: ok
    type {"c_name":"struct s","fields":[["v",{"desc":{"int":"int"}}]],"id":"struct s@ok.c"}
    unexported: json_subset 1
    |}]


let%expect_test "128-bit integers: an opaque record, an unexported procedure, never an aborted file"
    =
  let open Writer in
  let i128 = Typ.mk (Tint I128) and u128 = Typ.mk (Tint IU128) in
  let s = c_struct "s128" in
  (* template <class T> struct Box { T v; }; Box<__int128>, Box<unsigned __int128> *)
  let box t =
    Typ.CppClass
      { name= QualifiedCppName.of_qual_string "Box"
      ; template_spec_info= Template {mangled= None; args= [TType t]}
      ; is_union= false }
  in
  let tenvs =
    [ ("c.c", tenv [(fun t -> define t s [("k", StdTyp.int); ("v", i128)])])
    ; ( "t.cpp"
      , tenv
          [ (fun t -> define t (box i128) [("v", i128)])
          ; (fun t -> define t (box u128) [("v", u128)]) ] ) ]
  in
  in_temp_dir (fun dir ->
      let path = Filename.concat dir "summary-export.json" in
      let error =
        write ~tenvs ~path
          [ fn "c.c" "field" [("p", ptr_to s)]
          ; fn "c.c" "formal" [("x", i128)]
          ; fn "c.c" "unsigned_formal" [("p", Typ.mk_ptr u128)]
          ; fn "t.cpp" "template_arg" [("b", ptr_to (box i128))]
          ; fn "t.cpp" "unsigned_template_arg" [("b", ptr_to (box u128))] ]
      in
      ignore [%expect.output] ;
      print_error ~dir error ;
      print_outline path ) ;
  [%expect
    {|
    procedures: field template_arg unsigned_template_arg
    type {"c_name":"Box<__int128_t>","id":"class Box<__int128_t>","opaque":true}
    type {"c_name":"Box<__uint128_t>","id":"class Box<__uint128_t>","opaque":true}
    type {"c_name":"struct s128","id":"struct s128@c.c","opaque":true}
    unexported: signature 2
    |}]


let%expect_test "an array length outside 2^53-1 makes the record opaque, never an aborted file" =
  let open Writer in
  let uchar = Typ.mk (Tint IUChar) in
  let fits = c_struct "fits" and huge = c_struct "huge" in
  let bytes n = [("bytes", Typ.mk_array ~length:(IntLit.of_int n) uchar)] in
  let tenvs =
    [ ( "a.c"
      , tenv
          [ (fun t -> define t fits (bytes 9007199254740991))
          ; (fun t -> define t huge (bytes 9007199254740992)) ] ) ]
  in
  in_temp_dir (fun dir ->
      let path = Filename.concat dir "summary-export.json" in
      let error =
        write ~tenvs ~path
          [fn "a.c" "use_fits" [("p", ptr_to fits)]; fn "a.c" "use_huge" [("p", ptr_to huge)]]
      in
      ignore [%expect.output] ;
      print_error ~dir error ;
      print_outline path ) ;
  [%expect
    {|
    procedures: use_fits use_huge
    type {"c_name":"struct fits","fields":[["bytes",{"desc":{"array":{"elem":{"desc":{"int":"unsigned char"}},"length":9007199254740991}}}]],"id":"struct fits@a.c"}
    type {"c_name":"struct huge","id":"struct huge@a.c","opaque":true}
    unexported: none
    |}]


let%expect_test
    "nested function parameters in a field: written within the budget, else an opaque record" =
  let open Writer in
  (* a field of type T_k * with T_k = void (T_(k-1)), T_0 = int: 4 levels per parameter and 2 for the
     pointer, 4k + 4 in all; the budget is 495: 122 is written (492), 123 is not (496), nor is 126,
     which the envelope alone would have held, nor 127 and 128, which aborted the file *)
  let rec nested k =
    if Int.equal k 0 then StdTyp.int
    else Typ.mk (Tfun (Some {params_type= [nested (k - 1)]; return_type= StdTyp.void}))
  in
  let record k = c_struct (Printf.sprintf "f%d" k) in
  let depths = [122; 123; 126; 127; 128] in
  let tenvs =
    [ ( "a.c"
      , tenv (List.map depths ~f:(fun k t -> define t (record k) [("f", Typ.mk_ptr (nested k))])) )
    ]
  in
  in_temp_dir (fun dir ->
      let path = Filename.concat dir "summary-export.json" in
      let error =
        write ~tenvs ~path
          (List.map depths ~f:(fun k ->
               fn "a.c" (Printf.sprintf "use_f%d" k) [("p", ptr_to (record k))] ) )
      in
      ignore [%expect.output] ;
      print_error ~dir error ;
      let doc = S.export_of_string (In_channel.read_all path) in
      F.printf "procedures: %d@\n" (List.length doc.procedures) ;
      List.iter doc.types ~f:(fun (r : J.record_def) ->
          F.printf "%s: %s@\n" r.id
            ( if r.opaque then "opaque"
              else
                Printf.sprintf "field written (%d bytes)" (String.length (S.string_of_record_def r))
            ) ) ;
      print_unexported doc ) ;
  [%expect
    {|
    procedures: 5
    struct f122@a.c: field written (7790 bytes)
    struct f123@a.c: opaque
    struct f126@a.c: opaque
    struct f127@a.c: opaque
    struct f128@a.c: opaque
    unexported: none
    |}]


let%expect_test
    "a constructor whose signature cannot be written is left out; the record stays defined" =
  let open Writer in
  let s = cpp_class "S" in
  let ctor mangled formal =
    let pname =
      Procname.ObjC_Cpp
        (Procname.ObjC_Cpp.make s "S" (CPPConstructor (Some mangled)) Typ.NoTemplate [])
    in
    let tu = SourceFile.create "s.cpp" in
    let attrs =
      { (ProcAttributes.default tu pname) with
        formals=
          [ (Mangled.from_string "this", Typ.mk_ptr (Typ.mk_struct s), Annot.Item.empty)
          ; (Mangled.from_string "x", formal, Annot.Item.empty) ]
      ; ret_type= StdTyp.void }
    in
    { pname
    ; attributes= Some attrs
    ; summary= false
    ; sections= (fun _ -> {J.bufferoverrun= None; pulse= None})
    ; cfg= (fun _ -> None) }
  in
  let rec nested k =
    if Int.equal k 0 then StdTyp.int
    else Typ.mk (Tfun (Some {params_type= [nested (k - 1)]; return_type= StdTyp.void}))
  in
  (* S(__int128) and S taking a pointer to a function nested 124 parameters deep are left out;
     S(int) is written *)
  let wide = ctor "_ZN1SC1En" (Typ.mk (Tint I128))
  and deep = ctor "_ZN1SC1EPFvvE" (Typ.mk_ptr (nested 124))
  and narrow = ctor "_ZN1SC1Ei" StdTyp.int in
  let tenvs =
    [ ( "s.cpp"
      , tenv
          [ (fun t ->
              ignore
                (Tenv.mk_struct t
                   ~fields:[Struct.mk_field (Fieldname.make s "v") StdTyp.int]
                   ~methods:
                     (List.map [wide; deep; narrow] ~f:(fun c -> Struct.mk_tenv_method c.pname))
                   s ) ) ] ) ]
  in
  in_temp_dir (fun dir ->
      let path = Filename.concat dir "summary-export.json" in
      let error = write ~tenvs ~path [wide; deep; narrow; fn "s.cpp" "use_s" [("p", ptr_to s)]] in
      ignore [%expect.output] ;
      print_error ~dir error ;
      print_outline path ) ;
  [%expect
    {|
    procedures: use_s
    type {"c_name":"S","constructors":[{"formals":[{"name":"this","type":{"desc":{"ptr":{"desc":{"record":"class S"}}}}},{"name":"x","type":{"desc":{"int":"int"}}}],"return":{"desc":{"void":true}}}],"fields":[["v",{"desc":{"int":"int"}}]],"id":"class S"}
    unexported: none
    |}]


let%expect_test "a C++ record is defined by a unit that defines it, whichever comes first" =
  let open Writer in
  let ring = cpp_class "Ring" in
  let defined t =
    define t ring
      ~class_info:
        (Struct.ClassInfo.CppClassInfo {is_trivially_copyable= true; has_no_move_operations= false})
      [("head", StdTyp.int); ("tail", StdTyp.int)]
  in
  (* units are processed in the order of their files *)
  List.iter
    [("a_decl.cpp", "b_def.cpp"); ("b_decl.cpp", "a_def.cpp")]
    ~f:(fun (decl, def) ->
      let tenvs = [(decl, tenv [(fun t -> declare t ring)]); (def, tenv [defined])] in
      in_temp_dir (fun dir ->
          let path = Filename.concat dir "summary-export.json" in
          let printed = [%expect.output] in
          let error =
            write ~tenvs ~path
              [fn decl "ring_peek" [("r", ptr_to ring)]; fn def "ring_size" [("r", ptr_to ring)]]
          in
          (* the log, if any *)
          ignore [%expect.output] ;
          F.printf "%s" printed ;
          print_error ~dir error ;
          F.printf "declared in %s, defined in %s:@\n" decl def ;
          print_outline path ) ) ;
  [%expect
    {|
    declared in a_decl.cpp, defined in b_def.cpp:
    procedures: ring_peek ring_size
    type {"c_name":"Ring","fields":[["head",{"desc":{"int":"int"}}],["tail",{"desc":{"int":"int"}}]],"id":"class Ring","trivially_copyable":true}
    unexported: none
    declared in b_decl.cpp, defined in a_def.cpp:
    procedures: ring_size ring_peek
    type {"c_name":"Ring","fields":[["head",{"desc":{"int":"int"}}],["tail",{"desc":{"int":"int"}}]],"id":"class Ring","trivially_copyable":true}
    unexported: none
    |}]


let%expect_test "a failed export leaves the previous file as it was, and no temporary file" =
  let open Writer in
  let s = c_struct "s" in
  (* a field name only the envelope holds, outside the JSON subset *)
  let tenvs = [("a.c", tenv [(fun t -> define t s [("f\xff", StdTyp.int)])])] in
  let procs = [fn "a.c" "f" [("p", ptr_to s)]] in
  let exception Read_error of string in
  let failing =
    (* reading the procedure's summary fails *)
    T.source
      ~attributes:(fun _ -> (List.hd_exn procs).attributes)
      ~sections:(fun _ -> raise (Read_error "results.db: disk I/O error"))
      ~tenv:(fun _ -> None)
      ~procdesc:(fun _ -> None)
      ~unit_procedures:(fun _ -> [])
      ~int_widths:(fun _ -> None)
      ()
  in
  in_temp_dir (fun dir ->
      let path = Filename.concat dir "summary-export.json" in
      Out_channel.write_all path ~data:"the previous export\n" ;
      let error = write ~tenvs ~path procs in
      ignore [%expect.output] ;
      print_error ~dir error ;
      F.printf "summary-export.json: %S@\n" (In_channel.read_all path) ;
      print_files dir ;
      let printed = [%expect.output] in
      let failure =
        match write ~source:failing ~tenvs ~path procs with
        | _ ->
            "none"
        | exception Read_error msg ->
            msg
      in
      ignore [%expect.output] ;
      F.printf "%sfailure: %s@\n" printed failure ;
      F.printf "summary-export.json: %S@\n" (In_channel.read_all path) ;
      print_files dir ) ;
  [%expect
    {|
    external error: summary export: the envelope would leave the JSON subset (invalid UTF-8); <dir>/summary-export.json was not written
    summary-export.json: "the previous export\n"
    files: summary-export.json
    failure: results.db: disk I/O error
    summary-export.json: "the previous export\n"
    files: summary-export.json
    |}]


let%expect_test "a record an earlier unit defined: what it names is defined by a later unit" =
  let open Writer in
  let ring = cpp_class "Ring" in
  let holder = cpp_class "Holder" in
  (* struct Holder { Ring *ring; }; in both units, Ring only declared in one *)
  let holder_def t = define t holder [("ring", ptr_to ring)] in
  List.iter
    [("a_decl.cpp", "b_def.cpp"); ("b_decl.cpp", "a_def.cpp")]
    ~f:(fun (decl, def) ->
      let tenvs =
        [ (decl, tenv [holder_def; (fun t -> declare t ring)])
        ; (def, tenv [holder_def; (fun t -> define t ring [("value", StdTyp.int)])]) ]
      in
      in_temp_dir (fun dir ->
          let path = Filename.concat dir "summary-export.json" in
          let printed = [%expect.output] in
          let error =
            write ~tenvs ~path
              [fn decl "from_decl" [("h", ptr_to holder)]; fn def "from_def" [("h", ptr_to holder)]]
          in
          (* the log, if any *)
          ignore [%expect.output] ;
          F.printf "%s" printed ;
          print_error ~dir error ;
          F.printf "declared in %s, defined in %s:@\n" decl def ;
          print_outline path ) ) ;
  [%expect
    {|
    declared in a_decl.cpp, defined in b_def.cpp:
    procedures: from_decl from_def
    type {"c_name":"Holder","fields":[["ring",{"desc":{"ptr":{"desc":{"record":"class Ring"}}}}]],"id":"class Holder"}
    type {"c_name":"Ring","fields":[["value",{"desc":{"int":"int"}}]],"id":"class Ring"}
    unexported: none
    declared in b_decl.cpp, defined in a_def.cpp:
    procedures: from_def from_decl
    type {"c_name":"Holder","fields":[["ring",{"desc":{"ptr":{"desc":{"record":"class Ring"}}}}]],"id":"class Holder"}
    type {"c_name":"Ring","fields":[["value",{"desc":{"int":"int"}}]],"id":"class Ring"}
    unexported: none
    |}]


let%expect_test "a part left out of the file names no record" =
  let open Writer in
  let outer = c_struct "Outer" in
  (* struct Outer { struct { int value; } *inner; union { int x; int y; }; }, the inner struct
     declared after [#line 1 "detail\xef\xb7\x90"]: U+FDD0 is outside the subset *)
  let inner = c_struct "anonymous_struct_detail\xef\xb7\x90:1:10" in
  let members = c_struct "anonymous_union_orphan.c:5:3" in
  (* struct Calls { void ( *cb)(struct P *, T); }: the format writes no parameters for [cb] *)
  let p = c_struct "P" in
  let calls = c_struct "Calls" in
  let cb =
    Typ.mk_ptr
      (Typ.mk (Tfun (Some {params_type= [ptr_to p; Typ.mk (TVar "T")]; return_type= StdTyp.void})))
  in
  let dropped = c_struct "dropped" in
  let tenvs =
    [ ( "orphan.c"
      , tenv
          [ (fun t -> define t inner [("value", StdTyp.int)])
          ; (fun t -> define t members [("x", StdTyp.int); ("y", StdTyp.int)])
          ; (fun t ->
              define t outer
                [ ("inner", Typ.mk_ptr (Typ.mk_struct inner))
                ; ("__anon_field_0", Typ.mk_struct members) ] )
          ; (fun t -> define t p [("k", StdTyp.int)])
          ; (fun t -> define t calls [("cb", cb)])
          ; (fun t -> define t dropped [("d", StdTyp.int)]) ] ) ]
  in
  let procs =
    [ fn "orphan.c" "inspect" [("p", ptr_to outer)]
    ; (* a section that met a record in a part it then left out (as Pulse leaves out a
         specialization it cannot write) *)
      fn "orphan.c" "call"
        [("c", ptr_to calls)]
        ~sections:(fun ctx ->
          ignore (ctx.register_record dropped : string) ;
          {J.bufferoverrun= None; pulse= None} ) ]
  in
  in_temp_dir (fun dir ->
      let path = Filename.concat dir "summary-export.json" in
      let error = write ~tenvs ~path procs in
      ignore [%expect.output] ;
      print_error ~dir error ;
      print_outline path ) ;
  [%expect
    {|
    procedures: call inspect
    type {"c_name":"struct Calls","fields":[["cb",{"desc":{"ptr":{"desc":{"func":{"return":{"desc":{"void":true}}}}}}}]],"id":"struct Calls@orphan.c"}
    type {"c_name":"struct Outer","id":"struct Outer@orphan.c","opaque":true}
    unexported: none
    |}]


let%expect_test "a record id elsewhere in the text names no record" =
  let open Writer in
  (* struct Inner { struct { int value; } *data; }, the inner struct declared after
     [#line 1 "types\xef\xb7\x90"]: U+FDD0 is outside the subset, so the export fails if Inner is
     taken in *)
  let inner = cpp_class "Inner" in
  let data = cpp_class "anonymous_struct_types\xef\xb7\x90:3:3" in
  let tenvs =
    [ ( "f.cpp"
      , tenv
          [ (fun t -> define t data [("value", StdTyp.int)])
          ; (fun t -> define t inner [("data", ptr_to data)]) ] ) ]
  in
  (* a call through a pointer the format has no path for ([producer()(p)]) meets Inner and lists
     nothing; the procedure's location names a file that reads like the record's id: after
     [#line 1 "class Inner"], and a file name ending in an escaped quote and [class Inner] *)
  let meets_inner ctx =
    ignore (ctx.C.register_record inner : string) ;
    {J.bufferoverrun= None; pulse= None}
  in
  let procs =
    [ fn "f.cpp" "collides" [] ~loc_file:"class Inner" ~sections:meets_inner
    ; fn "f.cpp" "escaped" [] ~loc_file:"x\"class Inner" ~sections:meets_inner
    ; fn "f.cpp" "entry" [] ]
  in
  in_temp_dir (fun dir ->
      let path = Filename.concat dir "summary-export.json" in
      let error = write ~tenvs ~path procs in
      ignore [%expect.output] ;
      print_error ~dir error ;
      print_outline path ;
      F.printf "locations: %s@\n"
        ( (S.export_of_string (In_channel.read_all path)).procedures
        |> List.map ~f:(fun (p : J.procedure) -> p.loc.file)
        |> String.concat ~sep:", " ) ) ;
  [%expect
    {|
    procedures: collides entry escaped
    unexported: none
    locations: class Inner, f.cpp, x"class Inner
    |}]


let%expect_test "the file's mode: an ordinary file's, never more than the file it replaces" =
  let open Writer in
  let umask = Unix.umask 0o022 in
  let mode file = Printf.sprintf "%o" (Unix.stat file).st_perm in
  Exception.try_finally
    ~finally:(fun () -> ignore (Unix.umask umask : int))
    ~f:(fun () ->
      List.iter [None; Some 0o600; Some 0o664] ~f:(fun replaced ->
          in_temp_dir (fun dir ->
              (* a results directory others can list *)
              Unix.chmod dir ~perm:0o755 ;
              let path = Filename.concat dir "summary-export.json" in
              Option.iter replaced ~f:(fun perm ->
                  Out_channel.write_all path ~data:"the previous export\n" ;
                  Unix.chmod path ~perm ) ;
              (* the file and its directory once the file is created, and while it is written *)
              let file = ref "" in
              let describe () =
                let staging = Filename.dirname !file in
                Printf.sprintf "%s in a %s directory%s" (mode !file) (mode staging)
                  (if String.equal (Filename.dirname staging) dir then " beside it" else "")
              in
              let at_creation = ref "" in
              let while_written = ref "" in
              let probe _ =
                while_written := describe () ;
                {J.bufferoverrun= None; pulse= None}
              in
              let created f =
                file := f ;
                at_creation := describe ()
              in
              let procs = [fn "a.c" "f" [] ~sections:probe] in
              let printed = [%expect.output] in
              let error = write ~source:(source ~created ~tenvs:[] procs) ~tenvs:[] ~path procs in
              ignore [%expect.output] ;
              F.printf "%s" printed ;
              print_error ~dir error ;
              F.printf "%s: created %s, written %s, then %s@\n"
                (Option.value_map replaced ~default:"a new file" ~f:(Printf.sprintf "replacing %o"))
                !at_creation !while_written (mode path) ;
              print_files dir ) ) ) ;
  [%expect
    {|
    a new file: created 644 in a 700 directory beside it, written 644 in a 700 directory beside it, then 644
    files: summary-export.json
    replacing 600: created 644 in a 700 directory beside it, written 644 in a 700 directory beside it, then 600
    files: summary-export.json
    replacing 664: created 644 in a 700 directory beside it, written 644 in a 700 directory beside it, then 644
    files: summary-export.json
    |}]


let%expect_test "a new file is as private as an ordinary file of its directory" =
  let open Writer in
  let umask = Unix.umask 0o022 in
  let mode file = Printf.sprintf "%o" (Unix.stat file).st_perm in
  Exception.try_finally
    ~finally:(fun () -> ignore (Unix.umask umask : int))
    ~f:(fun () ->
      in_temp_dir (fun dir ->
          (* a default ACL that denies the group and others, so that an ordinary file is created 0600
             where the umask alone gives 0644. Where setfacl is missing or fails, only the umask is
             tested; either way the output is the same. *)
          ignore
            ( Stdlib.Sys.command
                (Printf.sprintf "setfacl -d -m g::---,o::--- %s >/dev/null 2>&1"
                   (Filename.quote dir) )
              : int ) ;
          let ordinary = Filename.concat dir "ordinary" in
          Out_channel.write_all ordinary ~data:"" ;
          let path = Filename.concat dir "summary-export.json" in
          let printed = [%expect.output] in
          let error = write ~tenvs:[] ~path [fn "a.c" "f" []] in
          ignore [%expect.output] ;
          F.printf "%s" printed ;
          print_error ~dir error ;
          F.printf "the export's mode is an ordinary file's: %b@\n"
            (String.equal (mode ordinary) (mode path)) ) ) ;
  [%expect {| the export's mode is an ordinary file's: true |}]


let%expect_test "the writer, end to end" =
  let open Writer in
  let state = c_struct "state" in
  let opaque = c_struct "opaque" in
  let ops = c_struct "ops" in
  let ring = cpp_class "Ring" in
  let s = c_struct "s" in
  let sig_only = c_struct "sig_only" in
  let only_here = c_struct "only_here" in
  let cb_type =
    Typ.mk_ptr (Typ.mk (Tfun (Some {params_type= [StdTyp.int]; return_type= StdTyp.int})))
  in
  (* int call_cb(struct ops *o) { return o->cb(1); } *)
  let call_cb_cfg (attrs : ProcAttributes.t) =
    let pdesc = Procdesc.from_proc_attributes attrs in
    let loc = {attrs.loc with line= 2} in
    let o = Pvar.mk (Mangled.from_string "o") attrs.proc_name in
    let n0 = Ident.create Ident.knormal 0 in
    let n1 = Ident.create Ident.knormal 1 in
    let n2 = Ident.create Ident.knormal 2 in
    let instrs : Sil.instr list =
      [ Load {id= n0; e= Lvar o; typ= ptr_to ops; loc}
      ; Load
          { id= n1
          ; e= Lfield ({exp= Var n0; is_implicit= false}, Fieldname.make ops "cb", Typ.mk_struct ops)
          ; typ= cb_type
          ; loc }
      ; Call
          ( (n2, StdTyp.int)
          , Const (Cfun BuiltinDecl.__call_c_function_ptr)
          , [(Var n1, cb_type); (Const (Cint IntLit.one), StdTyp.int)]
          , loc
          , CallFlags.default ) ]
    in
    ignore (Procdesc.create_node pdesc loc (Skip_node "body") instrs) ;
    Some pdesc
  in
  let tenvs =
    [ ("a.c", tenv [(fun t -> define t state [("x", StdTyp.int)])])
    ; ( "b.c"
      , tenv [(fun t -> define t state [("y", Typ.mk (Tint ILong)); ("z", Typ.mk (Tint IChar))])] )
    ; ("caf\xff.c", tenv [(fun t -> define t s [("v", StdTyp.int)])])
    ; ("fwd.c", tenv [(fun t -> declare t opaque)])
    ; ("ops.c", tenv [(fun t -> define t ops [("cb", cb_type)])])
    ; ("ring_decl.cpp", tenv [(fun t -> declare t ring)])
    ; ( "ring_def.cpp"
      , tenv
          [ (fun t ->
              define t ring
                ~class_info:
                  (Struct.ClassInfo.CppClassInfo
                     {is_trivially_copyable= true; has_no_move_operations= false} )
                [("head", StdTyp.int); ("tail", StdTyp.int)] ) ] )
    ; ("sig.c", tenv [(fun t -> define t sig_only [("k", StdTyp.int)])]) ]
  in
  let procs =
    [ fn "a.c" "get_a" [("s", ptr_to state)]
    ; fn "a.c" "unanalyzed" [("p", ptr_to only_here)] ~summary:false
    ; fn "b.c" "get_b" [("s", ptr_to state)]
    ; fn "caf\xff.c" "bad" [("p", ptr_to s)]
    ; fn "fwd.c" "use_opaque" [("p", ptr_to opaque)]
    ; fn "m.m" "objc_fn" []
    ; fn "ops.c" "call_cb" [("o", ptr_to ops)] ~cfg:call_cb_cfg
    ; fn "ring_decl.cpp" "ring_peek" [("r", ptr_to ring)]
    ; fn "ring_def.cpp" "ring_size" [("r", ptr_to ring)]
    ; (* a formal of a type the format cannot write: its records stay out too *)
      fn "sig.c" "generic" [("p", ptr_to sig_only); ("t", Typ.mk (TVar "T"))]
    ; fn "ghost.c" "ghost" [] ~attributes:false
    ; fn "ghost.c" "phantom" [] ~attributes:false ~summary:false ]
  in
  in_temp_dir (fun dir ->
      let path = Filename.concat dir "summary-export.json" in
      let error = write ~tenvs ~path procs in
      ignore [%expect.output] ;
      print_error ~dir error ;
      print_document path ;
      print_files dir ) ;
  [%expect
    {|
    infer-summary-export 1.1, sections bufferoverrun 1.0, pulse 1.0
    procedures:
      {"id":"get_a","kind":"function","language":"c","loc":{"col":5,"file":"a.c","line":1},"name":"get_a","signature":{"formals":[{"name":"s","type":{"desc":{"ptr":{"desc":{"record":"struct state@a.c"}}}}}],"return":{"desc":{"int":"int"}}},"summaries":{},"translation_unit":"a.c"}
      {"id":"get_b","kind":"function","language":"c","loc":{"col":5,"file":"b.c","line":1},"name":"get_b","signature":{"formals":[{"name":"s","type":{"desc":{"ptr":{"desc":{"record":"struct state@b.c"}}}}}],"return":{"desc":{"int":"int"}}},"summaries":{},"translation_unit":"b.c"}
      {"id":"use_opaque","kind":"function","language":"c","loc":{"col":5,"file":"fwd.c","line":1},"name":"use_opaque","signature":{"formals":[{"name":"p","type":{"desc":{"ptr":{"desc":{"record":"struct opaque@fwd.c"}}}}}],"return":{"desc":{"int":"int"}}},"summaries":{},"translation_unit":"fwd.c"}
      {"id":"call_cb","indirect_calls":[{"callee":{"root":{"formal":0},"steps":[{"deref":true},{"field":"cb"},{"deref":true}]},"location":{"col":5,"file":"ops.c","line":2},"type":{"params":[{"desc":{"int":"int"}}],"return":{"desc":{"int":"int"}}}}],"kind":"function","language":"c","loc":{"col":5,"file":"ops.c","line":1},"name":"call_cb","signature":{"formals":[{"name":"o","type":{"desc":{"ptr":{"desc":{"record":"struct ops@ops.c"}}}}}],"return":{"desc":{"int":"int"}}},"summaries":{},"translation_unit":"ops.c"}
      {"id":"ring_peek","kind":"function","language":"cpp","loc":{"col":5,"file":"ring_decl.cpp","line":1},"name":"ring_peek","signature":{"formals":[{"name":"r","type":{"desc":{"ptr":{"desc":{"record":"class Ring"}}}}}],"return":{"desc":{"int":"int"}}},"summaries":{},"translation_unit":"ring_decl.cpp"}
      {"id":"ring_size","kind":"function","language":"cpp","loc":{"col":5,"file":"ring_def.cpp","line":1},"name":"ring_size","signature":{"formals":[{"name":"r","type":{"desc":{"ptr":{"desc":{"record":"class Ring"}}}}}],"return":{"desc":{"int":"int"}}},"summaries":{},"translation_unit":"ring_def.cpp"}
    translation_units:
      {"file":"a.c"}
      {"file":"b.c"}
      {"file":"fwd.c"}
      {"file":"ops.c"}
      {"file":"ring_decl.cpp"}
      {"file":"ring_def.cpp"}
    types:
      {"c_name":"Ring","fields":[["head",{"desc":{"int":"int"}}],["tail",{"desc":{"int":"int"}}]],"id":"class Ring","trivially_copyable":true}
      {"c_name":"struct opaque","id":"struct opaque@fwd.c","opaque":true}
      {"c_name":"struct ops","fields":[["cb",{"desc":{"ptr":{"desc":{"func":{"params":[{"desc":{"int":"int"}}],"return":{"desc":{"int":"int"}}}}}}}]],"id":"struct ops@ops.c"}
      {"c_name":"struct state","fields":[["x",{"desc":{"int":"int"}}]],"id":"struct state@a.c"}
      {"c_name":"struct state","fields":[["y",{"desc":{"int":"long"}}],["z",{"desc":{"int":"char"}}]],"id":"struct state@b.c"}
    unexported: attributes 1, json_subset 1, objc 1, signature 1
    the file is the JCS of its document and a newline: true
    files: summary-export.json
    |}]


(* capture.db's source_files column of the unit's target changed its [Marshal]ed type with the
   unknown-target follow-up ([TargetInfo.t option] -> [TargetInfo.probe option]); it is renamed
   [target_v2], so that an infer-out of an older build fails the format check every reader goes
   through instead of being read with the new type. The fixture is the [results_dir_format] of an
   infer-out made by the previous frontier build, verbatim from its [.infer_runstate.json]. That
   build already writes the CFG format version, so the column's name is the only difference. *)
let results_dir_format_before_target_v2 =
  "db_filename: infer-out/results.db\ndb_schema: "
  ^ {old|
      CREATE TABLE IF NOT EXISTS procedures
        ( proc_uid TEXT PRIMARY KEY NOT NULL
        , proc_attributes BLOB NOT NULL
        , cfg BLOB
        , callees BLOB NOT NULL
        )
    ;

      CREATE TABLE IF NOT EXISTS source_files
        ( source_file TEXT PRIMARY KEY
        , type_environment BLOB NOT NULL
        , integer_type_widths BLOB
        , procedure_names BLOB NOT NULL
        , freshly_captured INT NOT NULL
        , textual TEXT
        , target BLOB )
    ;

      CREATE TABLE IF NOT EXISTS specs
        ( proc_uid TEXT PRIMARY KEY NOT NULL
        , proc_name BLOB NOT NULL
        , report_summary BLOB NOT NULL
        , summary_metadata BLOB
        , AnnotMap BLOB, BufferOverrunAnalysis BLOB, BufferOverrunChecker BLOB, ConfigImpactAnalysis BLOB, Cost BLOB, DisjunctiveDemo BLOB, StaticConstructorStallChecker BLOB, LabResourceLeaks BLOB, LithoRequiredProps BLOB, Pulse BLOB, Purity BLOB, RacerD BLOB, ScopeLeakage BLOB, SIOF BLOB, Lineage BLOB, LineageShape BLOB, Starvation BLOB
        )
    ;

      CREATE TABLE IF NOT EXISTS issue_logs
        ( checker STRING NOT NULL
        , source_file TEXT NOT NULL
        , issue_log BLOB NOT NULL
        , PRIMARY KEY (checker, source_file)
        )
    |old}
  ^ "\ncfg_format: 1"


let%expect_test "an infer-out of a build before target_v2 is refused, not read" =
  let verdict found =
    match ResultsDir.RunState.check_format ~found with
    | Ok () ->
        "read"
    | Error msg ->
        "refused: " ^ List.hd_exn (String.split_lines msg)
  in
  F.printf "previous build's infer-out: %s@\n" (verdict results_dir_format_before_target_v2) ;
  F.printf "the previous schema has [target BLOB]: %b@\n"
    (String.is_substring results_dir_format_before_target_v2 ~substring:", target BLOB )") ;
  F.printf "this build's schema has [target_v2 BLOB]: %b@\n"
    (String.is_substring Database.schema_hum ~substring:", target_v2 BLOB )") ;
  let this_format =
    Printf.sprintf "db_filename: %s\ndb_schema: %s\ncfg_format: %d\nresults_format: %d"
      (ResultsDirEntryName.get_path ~results_dir:"infer-out" AnalysisDB)
      Database.schema_hum Database.cfg_format_version Database.results_format_version
  in
  (* the same tables and procedure format, but analysis results written before they had a format
     version: their error logs have another layout *)
  let format_before_results_version =
    Printf.sprintf "db_filename: %s\ndb_schema: %s\ncfg_format: %d"
      (ResultsDirEntryName.get_path ~results_dir:"infer-out" AnalysisDB)
      Database.schema_hum Database.cfg_format_version
  in
  F.printf "infer-out analysed before the results format: %s@\n"
    (verdict format_before_results_version) ;
  F.printf "this build's infer-out: %s@\n" (verdict this_format) ;
  [%expect
    {|
    previous build's infer-out: refused: Incompatible formats: found
    the previous schema has [target BLOB]: true
    this build's schema has [target_v2 BLOB]: true
    infer-out analysed before the results format: refused: Incompatible formats: found
    this build's infer-out: read
    |}]
