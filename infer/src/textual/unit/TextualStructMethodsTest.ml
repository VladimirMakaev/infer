(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The methods of a C++ class read back from Textual: the class's declared methods as well as its
   defined ones (the clang frontend lists both), in the order the module names them, and not the
   destructor the frontend adds for the members ([__infer_inner_destructor_]). The Pulse models
   look a declared constructor up there, and starvation takes the first destructor it finds. A Java
   class keeps its defined methods only (sorted, as Tenv keeps every Java class's). *)

open! IStd
module F = Format

let print_methods ~lang_name text =
  let sourcefile = Textual.SourceFile.create "methods.sil" in
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string sourcefile (F.asprintf text lang_name) in
    let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
    TextualParser.TextualFile.textual_to_sil sourcefile module_ |> Result.map_error ~f:snd
  with
  | Error errs ->
      List.iter errs ~f:(fun err ->
          F.printf "%s@\n" (String.strip (TextualParser.error_to_string sourcefile err)) )
  | Ok ({tenv}, _) ->
      Tenv.fold tenv ~init:[] ~f:(fun name (str : Struct.t) acc ->
          if str.dummy || List.is_empty str.methods then acc else (name, str) :: acc )
      |> List.sort ~compare:(fun (n1, _) (n2, _) -> Typ.Name.compare n1 n2)
      |> List.iter ~f:(fun (name, (str : Struct.t)) ->
          F.printf "%a methods: %a@\n" Typ.Name.pp name (Pp.seq ~sep:", " Procname.pp)
            (List.map str.methods ~f:Struct.name_of_tenv_method) ;
          if String.equal lang_name "C" then (
            F.printf "  constructors: %a@\n" (Pp.seq ~sep:", " Procname.pp)
              (Tenv.find_cpp_constructor tenv name) ;
            (* what starvation's guard inference takes: the first method that is a destructor *)
            F.printf "  first destructor: %a@\n" (Pp.option Procname.pp)
              (List.find_map str.methods ~f:(fun m ->
                   let pname = Struct.name_of_tenv_method m in
                   Option.some_if (Procname.is_destructor pname) pname ) ) ) )


let%expect_test "a C++ class lists its declared constructor and no inner destructor" =
  print_methods ~lang_name:"C"
    {|
.source_language = "%s"

type n::Name = .annot = "Cpp-Class" {id: int}

declare .plain_name = "Name" n::Name.`Name{6541921535815989833}`(*n::Name) : void

declare .plain_name = "__infer_inner_destructor_~Name" n::Name.`__infer_inner_destructor_~Name(12055039924836047270)`(*n::Name) : void

declare .plain_name = "get" n::Name.`get(11)`(*n::Name) : int

define .plain_name = "~Name" n::Name.`~Name(12055039924836047270)`(this: *n::Name) : void {
  #b0:
      n0:*n::Name = load &this
      n2 = .injected n::Name.`__infer_inner_destructor_~Name(12055039924836047270)`(n0)
      ret null
}

define .plain_name = "__infer_inner_destructor_~Name" n::Name.`__infer_inner_destructor_~Name(12055039924836047270)`(this: *n::Name) : void {
  #b0:
      ret null
}

define .plain_name = "user" `user{1}`(x: *n::Name) : int {
  #b0:
      n0:*n::Name = load &x
      n1 = n::Name.`Name{6541921535815989833}`(n0)
      n2 = n::Name.`get(11)`(n0)
      ret n2
}
|} ;
  [%expect
    {|
    class n::Name methods: n::Name::Name, n::Name::get, n::Name::~Name
      constructors: n::Name::Name
      first destructor: [Some n::Name::~Name]
    |}]


let%expect_test "a Java class keeps its defined methods only" =
  print_methods ~lang_name:"java"
    {|
.source_language = "%s"

type A = {}

type B = {}

declare A.declared() : void

declare B.callee(*B) : void

define A.second(this: *A) : void {
  #b0:
      ret null
}

define A.first(this: *A, b: *B) : void {
  #b0:
      n0:*B = load &b
      n1 = B.callee(n0)
      ret null
}
|} ;
  [%expect {| class A methods: void A.first(B), void A.second() |}]
