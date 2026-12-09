(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The clang frontend gives a pointer to the Objective-C builtin [Class] ([objc_class*]) the type of
   [Class] itself, but a pointer to a nullability-qualified [Class] all its levels: [Class*] is
   [objc_class*] and [Class _Nonnull* _Nullable] is [objc_class***]. Its SIL loads, stores and
   returns a [Class*] cell at another depth of pointers to [objc_class] than the cell's own type.
   These procedures, as Textual writes them, are verified and read back with their own types. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

(* the export of
   [Class _Nonnull* _Nullable find_classes(void); Class* find_classes_plain(void);
    Class first_bad(void) { return find_classes()[0]; }
    int local_bad(void) { Class* classes = find_classes(); return classes != 0; }
    Class first_plain_bad(void) { return find_classes_plain()[0]; }]
   and, as controls, the same shapes with a pointer to a struct [A] *)
let text =
  {|
.source_language = "C"

declare find_classes() : .annot = "Nullable" ***objc_class

declare find_classes_plain() : *objc_class

declare find_as() : ***A

type objc_class = {}

type A = {}

define first_bad() : *objc_class {
  #entry:
      n0 = find_classes()
      n1:**objc_class = load n0[0]
      ret n1
}

define local_bad() : int {
  local classes: *objc_class
  #entry:
      n1 = find_classes()
      store &classes <- n1:***objc_class
      n0:*objc_class = load &classes
      ret 0
}

define first_plain_bad() : *objc_class {
  #entry:
      n0 = find_classes_plain()
      n1:*objc_class = load n0[0]
      ret n1
}

define a_first_ok() : **A {
  #entry:
      n0 = find_as()
      n1:**A = load n0[0]
      ret n1
}
|}


let pp_typ = Typ.pp_full Pp.text

let%expect_test "Class pointers at another depth are verified and read back with their types" =
  let sourcefile = Textual.SourceFile.create "class_ptr.sil" in
  ( match
      let open IResult.Let_syntax in
      let* module_ = TextualParser.parse_string sourcefile text in
      let* module_ =
        TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd
      in
      TextualParser.TextualFile.textual_to_sil sourcefile module_ |> Result.map_error ~f:snd
    with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error sourcefile) err)
  | Ok (({cfg} : TextualParser.TextualFile.sil), _) ->
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          if Procdesc.is_defined pdesc then (
            printf "%a: returns %a; locals [%a]@\n" Procname.pp (Procdesc.get_proc_name pdesc)
              pp_typ (Procdesc.get_ret_type pdesc)
              (Pp.seq ~sep:", " (fun fmt ({name; typ} : ProcAttributes.var_data) ->
                   F.fprintf fmt "%a: %a" Mangled.pp name pp_typ typ ) )
              (Procdesc.get_locals pdesc) ;
            Procdesc.iter_instrs
              (fun _ (instr : Sil.instr) ->
                match instr with
                | Load {e; typ} ->
                    printf "  load %a : %a@\n" Exp.pp e pp_typ typ
                | Store {e1; typ} ->
                    printf "  store %a : %a@\n" Exp.pp e1 pp_typ typ
                | _ ->
                    () )
              pdesc ) ) ) ;
  [%expect
    {|
    a_first_ok: returns A**; locals []
      load n$0[0] : A**
      store &return : A**
    first_bad: returns objc_class*; locals []
      load n$0[0] : objc_class**
      store &return : objc_class*
    first_plain_bad: returns objc_class*; locals []
      load n$0[0] : objc_class*
      store &return : objc_class*
    local_bad: returns int; locals [classes: objc_class*]
      store &classes : objc_class***
      load &classes : objc_class*
      store &return : int
    |}]


let verify name text =
  let sourcefile = Textual.SourceFile.create name in
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string sourcefile text in
    TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd
  with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error sourcefile) err)
  | Ok _ ->
      printf "verified@\n"


(* first_bad's shape with a pointer to another struct, [**A] returned as [*A], is still a type
   error *)
let%expect_test "a pointer to another struct at another depth is still rejected" =
  verify "struct_ptr.sil"
    {|
.source_language = "C"

declare find_as() : ***A

type A = {}

define a_first_bad() : *A {
  #entry:
      n0 = find_as()
      n1:**A = load n0[0]
      ret n1
}
|} ;
  [%expect
    {| Textual: Type Error: expression n1 has type **A, while a subtype of *A was expected in struct_ptr.sil at line 12, column 6 |}]


(* only the builtin's own name: a specialization [objc_class<int>] of a C++ template of that name is
   another struct, at either end *)
let%expect_test "a template specialization named objc_class is still rejected" =
  verify "template_ptr.sil"
    {|
.source_language = "C"

type objc_class<int> = {}

define deeper_given_bad(p: **objc_class<int>) : *objc_class<int> {
  #entry:
      ret p
}

define deeper_expected_bad(p: *objc_class<int>) : ***objc_class<int> {
  #entry:
      ret p
}
|} ;
  [%expect
    {|
    Textual: Type Error: expression [&p:**objc_class<int>] has type **objc_class<int>, while a subtype of *objc_class<int> was expected in template_ptr.sil at line 8, column 10
    Textual: Type Error: expression [&p:*objc_class<int>] has type *objc_class<int>, while a subtype of ***objc_class<int> was expected in template_ptr.sil at line 13, column 10
    |}]


(* only in C languages, where the clang frontend makes the builtin *)
let%expect_test "objc_class at another depth is still rejected in Java" =
  verify "java_ptr.sil"
    {|
.source_language = "java"

type objc_class = {}

define deeper_given_bad(p: **objc_class) : *objc_class {
  #entry:
      ret p
}
|} ;
  [%expect
    {| Textual: Type Error: expression [&p:**objc_class] has type **objc_class, while a subtype of *objc_class was expected in java_ptr.sil at line 8, column 10 |}]
