(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C++ procedure read back from Textual has the procname it was captured with when its class is
   a template specialization over a function type, a reference or a volatile type, and when its
   name has a [.], as the name of a lambda class has, made of its file name. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sourcefile = SourceFile.invalid __FILE__

let cpp_class ?(args = []) name : Typ.Name.t =
  CppClass
    { name= QualifiedCppName.of_qual_string name
    ; template_spec_info= (if List.is_empty args then NoTemplate else Template {mangled= None; args})
    ; is_union= false }


let add cfg cls name mangled ?(template_args = Typ.NoTemplate) () =
  let pname =
    Procname.ObjC_Cpp (Procname.ObjC_Cpp.make cls name (CPPMethod (Some mangled)) template_args [])
  in
  let attrs =
    { (ProcAttributes.default sourcefile pname) with
      is_defined= true
    ; clang_method_kind= CPP_INSTANCE
    ; formals= [(Mangled.from_string "this", Typ.mk_ptr (Typ.mk_struct cls), Annot.Item.empty)]
    ; ret_type= StdTyp.void }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let start = Procdesc.create_node pdesc Location.dummy Start_node [] in
  let exit = Procdesc.create_node pdesc Location.dummy Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[exit] ~exn:[] ;
  pname


let read_back text =
  let sourcefile = Textual.SourceFile.create "names.sil" in
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string sourcefile text in
    let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
    TextualParser.TextualFile.textual_to_sil sourcefile module_ |> Result.map_error ~f:snd
  with
  | Ok (({cfg} : TextualParser.TextualFile.sil), _) ->
      Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc -> Procdesc.get_proc_name pdesc :: acc)
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error sourcefile) err) ;
      []


let%expect_test
    "procnames of specializations over functions, references and volatile types, and of lambdas" =
  let cfg = Cfg.create () in
  let fn_int = Typ.mk (Tfun (Some {params_type= []; return_type= StdTyp.int})) in
  let function_ = cpp_class "folly::Function" ~args:[TType fn_int] in
  let ref_int = Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference StdTyp.int in
  let field_ref = cpp_class "optional_field_ref" ~args:[TType ref_int] in
  let volatile_int = Typ.mk ~quals:(Typ.mk_type_quals ~is_volatile:true ()) (Tint IInt) in
  let deleter = cpp_class "std::default_delete" ~args:[TType volatile_int] in
  let lambda = cpp_class "lambda_folly_function.cpp:111_d4122032" in
  let originals =
    [ add cfg function_ "call" "_ZN5folly8FunctionIFivEE4callEv" ()
    ; add cfg field_ref "has_value" "_ZN18optional_field_refIRiE9has_valueEv" ()
    ; add cfg deleter "operator()" "_ZNKSt14default_deleteIViEclEv" ()
    ; add cfg lambda "operator()" "5747824619435856085" ()
    ; add cfg function_ "Function<(lambda_at_folly_function.cpp:111:24)>" "17915962030405916440"
        ~template_args:(Template {mangled= None; args= [TType (Typ.mk_struct lambda)]})
        () ]
  in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"names.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  let back = read_back text in
  List.iter originals ~f:(fun pname ->
      printf "%a: %s@\n" Procname.pp_unique_id pname
        (if List.mem back pname ~equal:Procname.equal then "same procname" else "ANOTHER procname") ) ;
  [%expect
    {|
    class folly::Function<(_fn_ [] -> int)>::call(_ZN5folly8FunctionIFivEE4callEv): same procname
    class optional_field_ref<int&>::has_value(_ZN18optional_field_refIRiE9has_valueEv): same procname
    class std::default_delete<int volatile >::operator()(_ZNKSt14default_deleteIViEclEv): same procname
    class lambda_folly_function.cpp:111_d4122032::operator()(5747824619435856085): same procname
    class folly::Function<(_fn_ [] -> int)>::Function<(lambda_at_folly_function.cpp:111:24)>(17915962030405916440): same procname
    |}]


(* The name of a function template instance carries its template arguments, which may have [::] in
   them: [folly::split<char[10],_std::string,_std::string>] is the function [split<...>] of the
   namespace [folly], which the models of [folly::split] match. *)
let%expect_test "a function template instance keeps its qualified name" =
  let cfg = Cfg.create () in
  let split =
    Procname.C
      (Procname.C.c
         (QualifiedCppName.of_list ["folly"; "split<char[10],_std::string,_std::string>"])
         ~mangled:"8765130322842030647" NoTemplate )
  in
  let attrs =
    {(ProcAttributes.default sourcefile split) with is_defined= true; ret_type= StdTyp.void}
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  let start = Procdesc.create_node pdesc Location.dummy Start_node [] in
  let exit = Procdesc.create_node pdesc Location.dummy Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[exit] ~exn:[] ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"names.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  List.iter (read_back text) ~f:(fun pname ->
      match pname with
      | Procname.C {c_name} ->
          printf "%a: %s, components [%s]@\n" Procname.pp_unique_id pname
            (if Procname.equal pname split then "same procname" else "ANOTHER procname")
            (String.concat ~sep:"; " (QualifiedCppName.to_list c_name))
      | _ ->
          printf "%a: not a C function@\n" Procname.pp_unique_id pname ) ;
  [%expect
    {| folly::split<char[10],_std::string,_std::string>{8765130322842030647}: same procname, components [folly; split<char[10],_std::string,_std::string>] |}]


(* A class nested in a specialization has a [::] inside its name's template arguments: the class
   [Locked] of [ns::Mutexed<ns::Payload>] has the components [ns], [Mutexed<ns::Payload>] and
   [Locked], and its methods are named after them. *)
let%expect_test "a class nested in a specialization keeps its qualified name" =
  let cfg = Cfg.create () in
  let locked : Typ.Name.t =
    CppClass
      { name= QualifiedCppName.of_list ["ns"; "Mutexed<ns::Payload>"; "Locked"]
      ; template_spec_info= NoTemplate
      ; is_union= false }
  in
  let unlock = add cfg locked "unlock" "_ZN2ns7MutexedINS_7PayloadEE6Locked6unlockEv" () in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"names.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  List.iter (read_back text) ~f:(fun pname ->
      printf "%a: %s, class components [%s]@\n" Procname.pp_unique_id pname
        (if Procname.equal pname unlock then "same procname" else "ANOTHER procname")
        ( Procname.get_class_type_name pname
        |> Option.value_map ~default:"none" ~f:(fun cls ->
            Typ.Name.qual_name cls |> QualifiedCppName.to_list |> String.concat ~sep:"; " ) ) ) ;
  [%expect
    {| class ns::Mutexed<ns::Payload>::Locked::unlock(_ZN2ns7MutexedINS_7PayloadEE6Locked6unlockEv): same procname, class components [ns; Mutexed<ns::Payload>; Locked] |}]
