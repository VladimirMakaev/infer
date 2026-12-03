(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

let class_name ?(args = []) name =
  let template =
    if List.is_empty args then Typ.NoTemplate else Typ.Template {mangled= None; args}
  in
  Typ.Name.Cpp.from_qual_name template ~is_union:false (QualifiedCppName.of_qual_string name)


let class_typ ?args name = Typ.mk_struct (class_name ?args name)

let reference typ = Typ.mk (Typ.Tptr (typ, Typ.Pk_lvalue_reference))

let pointer typ = Typ.mk (Typ.Tptr (typ, Typ.Pk_pointer))

let scalar = Typ.mk (Typ.Tint Typ.ILong)

let vector ?(element = scalar) ?(allocator = "std::allocator") () =
  let alloc = class_typ ~args:[Typ.TType element] allocator in
  reference (class_typ ~args:[Typ.TType element; Typ.TType alloc] "std::vector")


let formals ?element ?allocator ?(comparator = "std::ranges::less") ?(projection = "std::identity")
    prefix sort_class =
  [ pointer (class_typ (prefix ^ "::ranges::" ^ sort_class))
  ; vector ?element ?allocator ()
  ; reference (class_typ comparator)
  ; reference (class_typ projection)
  ; pointer (class_typ "std::__wrap_iter") ]


let cpp_method prefix sort_class method_name =
  Procname.ObjC_Cpp
    (Procname.ObjC_Cpp.make
       (class_name (prefix ^ "::ranges::" ^ sort_class))
       method_name (Procname.ObjC_Cpp.CPPMethod None) Typ.NoTemplate [] )


let c_function prefix sort_class method_name =
  Procname.from_string_c_fun (prefix ^ "::ranges::" ^ sort_class ^ "::" ^ method_name)


let dispatch_in_throwaway_context ?actuals proc formal_types =
  let matchers = PulseModelsCpp.RangesSort.matchers ~load_formal_types:(fun _ -> formal_types) in
  let dispatcher = Absint.ProcnameDispatcher.Call.make_dispatcher matchers in
  let actuals = Option.value actuals ~default:formal_types in
  let args =
    List.map actuals ~f:(fun typ ->
        let value = PulseAbstractValue.mk_fresh () in
        { FuncArg.exp= Exp.Var (Ident.create_fresh Ident.knormal)
        ; typ
        ; arg_payload= (value, PulseValueHistory.epoch) } )
  in
  Option.is_some (dispatcher (Tenv.create (), proc) proc args)


let dispatch ?actuals proc formal_types =
  PulseAbstractValue.throwaway_context (fun () ->
      dispatch_in_throwaway_context ?actuals proc formal_types )


let%test_unit "both standard libraries dispatch templated range overloads" =
  List.iter ["std"; "std::__1"; "std::__2"; "std::__ndk1"; "std::__Cr"] ~f:(fun prefix ->
      List.iter ["__sort"; "__sort_fn"] ~f:(fun sort_class ->
          List.iter ["operator()"; "operator()<808535461cf752b2>"] ~f:(fun method_name ->
              let types = formals prefix sort_class in
              List.iter [cpp_method; c_function] ~f:(fun make_proc ->
                  assert (dispatch (make_proc prefix sort_class method_name) types) ) ) ) )


let%test_unit "range overloads with custom callbacks or unsupported elements decline" =
  let proc = cpp_method "std" "__sort" "operator()<808535461cf752b2>" in
  List.iter
    [ formals ~comparator:"custom::Less" "std" "__sort"
    ; formals ~projection:"custom::Projection" "std" "__sort"
    ; formals ~element:(pointer scalar) "std" "__sort"
    ; formals ~element:(class_typ "custom::Item") "std" "__sort"
    ; formals ~allocator:"custom::Allocator" "std" "__sort"
    ; formals "std" "__sort_fn" ]
    ~f:(fun types -> assert (not (dispatch proc types)))


let%test_unit "iterator overloads and arity mismatches decline" =
  let proc = cpp_method "std" "__sort_fn" "operator()<808535461cf752b2>" in
  let types = formals "std" "__sort_fn" in
  assert (not (dispatch proc (List.drop types 1))) ;
  assert (not (dispatch ~actuals:(List.drop types 1) proc types)) ;
  assert (not (dispatch ~actuals:(types @ [scalar]) proc types)) ;
  let iterator_types =
    [ List.hd_exn types
    ; pointer scalar
    ; pointer scalar
    ; class_typ "std::ranges::less"
    ; class_typ "std::identity"
    ; List.last_exn types ]
  in
  assert (not (dispatch proc iterator_types))


let%test_unit "lookalike namespaces and different operators decline" =
  let types = formals "std" "__sort" in
  List.iter [cpp_method; c_function] ~f:(fun make_proc ->
      assert (not (dispatch (make_proc "custom" "__sort" "operator()") types)) ;
      assert (not (dispatch (make_proc "std" "__sort" "other") types)) ;
      assert (not (dispatch (make_proc "std" "other" "operator()") types)) ) ;
  assert (
    not (dispatch (cpp_method "std::custom" "__sort" "operator()") (formals "std::custom" "__sort")) )
