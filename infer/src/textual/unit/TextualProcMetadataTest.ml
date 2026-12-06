(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The Swift frontend gives an Objective-C method that a Swift procedure calls its language and
   its method kind (QualifiedProcName.metadata), from which TextualSil makes an Objective-C class
   or instance method. A call has no place for it in the text: it is written as the attributes
   [.lang] and [.method_kind] of the callee's declaration, which the printer adds when the module
   does not declare the callee, and read back into every use of the name. Two uses of a name with
   different metadata are an error, when printing and when reading. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = Textual.SourceFile.create "objc_calls.sil"

let text =
  {|
.source_language = "swift"

define caller(o: *void) : *void {
  #start:
    n0 = NSFoo.make()
    n1 = NSFoo.bar(n0)
    n2 = NSFoo.bar(n1)
    ret n2
}
|}


let objc kind : Textual.QualifiedProcName.proc_metadata =
  {lang= Some ObjectiveC; method_kind= Some kind}


(* the metadata of each call of [caller], set by [metadata_of] (the frontend's module) or read *)
let map_calls ~f (module_ : Textual.Module.t) =
  let decls =
    List.map module_.decls ~f:(function
      | Textual.Module.Proc pdesc ->
          let nodes =
            List.map pdesc.nodes ~f:(fun (node : Textual.Node.t) ->
                let instrs =
                  List.map node.instrs ~f:(fun (instr : Textual.Instr.t) ->
                      match instr with
                      | Textual.Instr.Let ({exp= Textual.Exp.Call call} as let_) ->
                          Textual.Instr.Let {let_ with exp= Call {call with proc= f call.proc}}
                      | instr ->
                          instr )
                in
                {node with instrs} )
          in
          Textual.Module.Proc {pdesc with nodes}
      | decl ->
          decl )
  in
  {module_ with decls}


let frontend_module ~bar_kinds =
  let module_ =
    match TextualParser.parse_string sourcefile text with
    | Ok module_ ->
        module_
    | Error _ ->
        assert false
  in
  let bar_kinds = ref bar_kinds in
  map_calls module_ ~f:(fun proc ->
      match proc.name.value with
      | "make" ->
          {proc with metadata= Some (objc ClassMethod)}
      | "bar" ->
          let kind = List.hd_exn !bar_kinds in
          bar_kinds := List.tl_exn !bar_kinds ;
          {proc with metadata= Some (objc kind)}
      | _ ->
          proc )


let print_call_metadata module_ =
  map_calls module_ ~f:(fun proc ->
      printf "call %a: %s@\n" Textual.QualifiedProcName.pp proc
        ( match proc.metadata with
        | None ->
            "no metadata"
        | Some {lang; method_kind} ->
            F.asprintf "%s %s"
              (Option.value_map lang ~default:"-" ~f:Textual.Lang.to_string)
              ( match method_kind with
              | Some ClassMethod ->
                  "class method"
              | Some InstanceMethod ->
                  "instance method"
              | None ->
                  "-" ) ) ;
      proc )
  |> ignore


(* the type environment and the callees of [caller] once in SIL *)
let sil_callees (module_ : Textual.Module.t) =
  let open IResult.Let_syntax in
  match
    let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
    TextualParser.TextualFile.textual_to_sil sourcefile module_ |> Result.map_error ~f:snd
  with
  | Error errs ->
      List.map errs ~f:(F.asprintf "%a" (TextualParser.pp_error sourcefile))
  | Ok (({cfg; tenv} : TextualParser.TextualFile.sil), _) ->
      let types =
        Tenv.fold tenv ~init:[] ~f:(fun name _ acc -> Typ.Name.to_string name :: acc)
        |> List.sort ~compare:String.compare
      in
      F.asprintf "types: [%s]" (String.concat ~sep:"; " types)
      :: Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
          Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _ (instr : Sil.instr) ->
              match instr with
              | Call (_, Const (Cfun callee), _, _, _) ->
                  let kind =
                    match callee with
                    | ObjC_Cpp {kind= ObjCClassMethod} ->
                        "Objective-C class method"
                    | ObjC_Cpp {kind= ObjCInstanceMethod} ->
                        "Objective-C instance method"
                    | _ ->
                        "other"
                  in
                  F.asprintf "%a: %s" Procname.pp callee kind :: acc
              | _ ->
                  acc ) )
      |> List.rev


let%expect_test "the metadata of a call is written on the callee's declaration and read back" =
  let module_ = frontend_module ~bar_kinds:[InstanceMethod; InstanceMethod] in
  let filename = Stdlib.Filename.temp_file "objc_calls" ".sil" in
  TextualSil.dump_module ~show_location:false ~filename module_ ;
  let printed = In_channel.read_all filename in
  Stdlib.Sys.remove filename ;
  ignore ([%expect.output] : string) ;
  String.split_lines printed
  |> List.filter ~f:(String.is_prefix ~prefix:"declare")
  |> List.iter ~f:print_endline ;
  match TextualParser.parse_string sourcefile printed with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error sourcefile) err)
  | Ok back ->
      print_call_metadata back ;
      let before = sil_callees module_ and after = sil_callees back in
      List.iter after ~f:print_endline ;
      printf "same SIL types and callees as the frontend's module: %b@\n"
        (List.equal String.equal before after) ;
      [%expect
        {|
        declare .lang = "Objective-C" .method_kind = "class" NSFoo.make(...) : *void
        declare .lang = "Objective-C" .method_kind = "instance" NSFoo.bar(...) : *void
        call NSFoo.make: Objective-C class method
        call NSFoo.bar: Objective-C instance method
        call NSFoo.bar: Objective-C instance method
        NSFoo.make: Objective-C class method
        NSFoo.bar: Objective-C instance method
        NSFoo.bar: Objective-C instance method
        types: []
        same SIL types and callees as the frontend's module: true
        |}]


let%expect_test "two uses of a name with different metadata cannot be written" =
  let module_ = frontend_module ~bar_kinds:[InstanceMethod; ClassMethod] in
  let filename = Stdlib.Filename.temp_file "objc_calls" ".sil" in
  ( match TextualSil.dump_module ~show_location:false ~filename module_ with
  | () ->
      print_endline "written"
  | exception Textual.TextualTransformError errors ->
      List.iter errors ~f:(fun ({msg} : Textual.transform_error) -> print_endline (Lazy.force msg))
  ) ;
  Stdlib.Sys.remove filename ;
  [%expect
    {| NSFoo.bar has two procedure metadata in one module: .lang = "Objective-C" .method_kind = "class" and .lang = "Objective-C" .method_kind = "instance" |}]


let read text =
  match TextualParser.parse_string sourcefile text with
  | Ok module_ ->
      print_call_metadata module_
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error sourcefile) err)


let%expect_test "two declarations of a name with different metadata are an error" =
  read
    {|
.source_language = "swift"

declare .lang = "Objective-C" .method_kind = "instance" NSFoo.bar(...) : *void

declare .lang = "Objective-C" .method_kind = "class" NSFoo.bar(...) : *void

define caller(o: *void) : *void {
  #start:
    n0 = NSFoo.bar(o)
    ret n0
}
|} ;
  [%expect
    {| objc_calls.sil, line 6, column 53: SIL syntax error: NSFoo.bar is declared with two procedure metadata: .lang = "Objective-C" .method_kind = "instance" and .lang = "Objective-C" .method_kind = "class" |}]


let%expect_test "an unknown method kind is an error" =
  read
    {|
.source_language = "swift"

declare .lang = "Objective-C" .method_kind = "static" NSFoo.bar(...) : *void

define caller(o: *void) : *void {
  #start:
    n0 = NSFoo.bar(o)
    ret n0
}
|} ;
  [%expect
    {| objc_calls.sil, line 4, column 54: SIL syntax error: unknown value "static" of .method_kind |}]
