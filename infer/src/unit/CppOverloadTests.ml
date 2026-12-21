(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2

let class_name ?(info = Typ.NoTemplate) name =
  Typ.Name.Cpp.from_qual_name info ~is_union:false (QualifiedCppName.of_qual_string name)


let s = Typ.mk_struct (class_name "S")

let t = Typ.mk_struct (class_name "T")

(** a type the IR gives to no other C++ type *)
let long = StdTyp.long

(** a type the IR also gives to every enumeration *)
let int = StdTyp.int

let q ?(const = false) ?(volatile = false) (typ : Typ.t) =
  {typ with quals= Typ.mk_type_quals ~is_const:const ~is_volatile:volatile ()}


let lref typ = Typ.mk_ptr ~ptr_kind:Pk_lvalue_reference typ

let rref typ = Typ.mk_ptr ~ptr_kind:Pk_rvalue_reference typ

let ptr typ = Typ.mk_ptr typ

let by_ref typ = {CppOverload.typ; by_reference= true}

let by_value typ = {CppOverload.typ; by_reference= false}

let specialization name args =
  Typ.mk_struct (class_name name ~info:(Typ.Template {mangled= None; args}))


let template name types = specialization name (List.map types ~f:(fun t -> Typ.TType t))

let c ?(variadic = false) candidate formals = CppOverload.Signature {candidate; formals; variadic}

let select candidates actuals = CppOverload.select (List.map candidates ~f:Lazy.from_val) actuals

let printer = Option.value_map ~default:"undecided" ~f:(fun name -> "selects " ^ name)

(** [expected] in both declaration orders *)
let assert_selects ~msg expected candidates actuals =
  assert_equal ~msg ~printer expected (select candidates actuals) ;
  assert_equal ~msg:(msg ^ ", reversed") ~printer expected (select (List.rev candidates) actuals)


let copy_and_move_of typ =
  [c "copy" [by_ref (lref (q ~const:true typ))]; c "move" [by_ref (rref typ)]]


let copy_and_move = copy_and_move_of s

let tests =
  "cpp_overload"
  >::: [ ( "rvalue_reference_binds_rvalue_first"
         >:: fun _ ->
         assert_selects ~msg:"rvalue" (Some "move") copy_and_move [rref s] ;
         assert_selects ~msg:"lvalue" (Some "copy") copy_and_move [lref s] ;
         assert_selects ~msg:"const rvalue" (Some "copy") copy_and_move [rref (q ~const:true s)] )
       ; ( "both_copy_constructors"
         >:: fun _ ->
         let copies =
           [c "const" [by_ref (lref (q ~const:true s))]; c "nonconst" [by_ref (lref s)]]
         in
         assert_selects ~msg:"rvalue binds only const" (Some "const") copies [rref s] ;
         assert_selects ~msg:"lvalue prefers fewer cv" (Some "nonconst") copies [lref s] ;
         assert_selects ~msg:"const lvalue" (Some "const") copies [lref (q ~const:true s)] )
       ; ( "reference_keeps_volatile"
         >:: fun _ ->
         let refs =
           [c "cv" [by_ref (rref (q ~const:true ~volatile:true s))]; c "plain" [by_ref (rref s)]]
         in
         assert_selects ~msg:"volatile rvalue" (Some "cv") refs [rref (q ~volatile:true s)] ;
         let lrefs =
           [ c "const" [by_ref (lref (q ~const:true s)); by_ref (lref (q ~const:true long))]
           ; c "cv" [by_ref (lref (q ~const:true ~volatile:true s)); by_ref (rref long)] ]
         in
         assert_selects ~msg:"const volatile lvalue reference binds no rvalue" (Some "const") lrefs
           [rref s; rref long] )
       ; ( "reference_to_pointer"
         >:: fun _ ->
         let candidates =
           [ c "exact" [by_ref (lref (q ~const:true (ptr long)))]
           ; c "converted" [by_ref (rref (ptr (q ~const:true long)))] ]
         in
         assert_selects ~msg:"binding beats a converted temporary" (Some "exact") candidates
           [rref (ptr long)] ;
         assert_selects ~msg:"C++17 and C++20 disagree on an lvalue" None
           [c "converted" [by_ref (rref (ptr (q ~const:true long)))]]
           [lref (ptr long)] )
       ; ( "pointer_qualification"
         >:: fun _ ->
         let drop =
           [ c "cv"
               [ by_value (ptr (q ~const:true ~volatile:true long))
               ; by_ref (lref (q ~const:true long)) ]
           ; c "plain" [by_value (ptr long); by_ref (rref long)] ]
         in
         assert_selects ~msg:"pointee const is not dropped" (Some "cv") drop
           [rref (ptr (q ~const:true long)); rref long] ;
         let nested =
           [ c "const_const"
               [ by_value (ptr (q ~const:true (ptr (q ~const:true long))))
               ; by_ref (lref (q ~const:true long)) ]
           ; c "const" [by_value (ptr (ptr (q ~const:true long))); by_ref (rref long)] ]
         in
         assert_selects ~msg:"intermediate const" (Some "const_const") nested
           [rref (ptr (ptr long)); rref long] ;
         let rank =
           [ c "cv" [by_value (ptr (q ~const:true ~volatile:true long))]
           ; c "const" [by_value (ptr (q ~const:true long))] ]
         in
         assert_selects ~msg:"less qualified target" (Some "const") rank [rref (ptr long)] ;
         assert_selects ~msg:"identity before qualification" (Some "plain")
           [c "plain" [by_value (ptr long)]; c "const" [by_value (ptr (q ~const:true long))]]
           [lref (ptr long)] )
       ; ( "class_taken_by_value"
         >:: fun _ ->
         assert_selects ~msg:"volatile source" (Some "value")
           [ c "value" [by_value (lref s); by_value (ptr long)]
           ; c "reference" [by_ref (lref (q ~const:true s)); by_value (ptr long)] ]
           [lref (q ~volatile:true s); lref (ptr long)] )
       ; ( "converted_from_another_type"
         >:: fun _ ->
         assert_selects ~msg:"a converting constructor of another class" (Some "move")
           (c "other" [by_ref (lref (q ~const:true t))] :: copy_and_move)
           [rref s] ;
         assert_selects ~msg:"the copy and move constructors for another type" (Some "cv")
           ( c "plain" [by_ref (rref t)]
           :: c "cv" [by_ref (rref (q ~const:true ~volatile:true t))]
           :: copy_and_move )
           [rref (q ~volatile:true t)] ;
         assert_selects ~msg:"... and for a pointer" (Some "exact")
           ( c "exact" [by_ref (lref (q ~const:true (ptr long)))]
           :: c "converted" [by_ref (rref (ptr (q ~const:true long)))]
           :: copy_and_move )
           [rref (ptr long)] ;
         assert_selects ~msg:"never selected itself" None copy_and_move [rref t] )
       ; ( "undecided"
         >:: fun _ ->
         assert_selects ~msg:"arithmetic conversion" None
           [c "long" [by_value long]; c "double" [by_value StdTyp.double]]
           [rref long] ;
         assert_selects ~msg:"tie" None
           [c "value" [by_value long]; c "reference" [by_ref (lref (q ~const:true long))]]
           [rref long] ;
         assert_selects ~msg:"no viable candidate" None [c "move" [by_ref (rref s)]] [lref s] ;
         assert_selects ~msg:"value category unknown" None [c "move" [by_ref (rref long)]] [long] ;
         assert_selects ~msg:"template specialization" None
           [c "move" [by_ref (rref s)]; CppOverload.Undecided "template"]
           [rref s] ;
         assert_selects ~msg:"a deleted function is no candidate" (Some "move")
           [c "move" [by_ref (rref s)]; CppOverload.Deleted]
           [rref s] ;
         assert_equal ~msg:"no candidate after the first undecided one is forced" ~printer None
           (CppOverload.select
              [ Lazy.from_val (CppOverload.Undecided "template")
              ; lazy (assert_failure "forced after an undecided candidate") ]
              [rref s] ) )
       ; ( "arity"
         >:: fun _ ->
         assert_selects ~msg:"fewer parameters than arguments: not viable" (Some "move")
           [c "default" []; c "move" [by_ref (rref s)]]
           [rref s] ;
         assert_selects ~msg:"more parameters: default arguments may make it the best" None
           [ c "copy" [by_ref (lref (q ~const:true s))]
           ; c "defaulted" [by_ref (rref s); by_value long] ]
           [rref s] ;
         assert_selects ~msg:"... but it is never selected itself" None
           [c "defaulted" [by_ref (rref s); by_value long]]
           [rref s] ;
         assert_selects ~msg:"... while a candidate better for the arguments is" (Some "move")
           [ c "move" [by_ref (rref s)]
           ; c "defaulted" [by_ref (lref (q ~const:true s)); by_value long] ]
           [rref s] ;
         assert_selects ~msg:"... and one not viable for the arguments is no candidate" (Some "copy")
           [ c "copy" [by_ref (lref (q ~const:true s))]
           ; c "defaulted" [by_ref (rref s); by_value long] ]
           [lref s] ;
         assert_selects ~msg:"an ellipsis takes arguments by the worst conversion" (Some "move")
           [c ~variadic:true "ellipsis" []; c "move" [by_ref (rref s)]]
           [rref s] ;
         assert_selects ~msg:"an ellipsis left without arguments" (Some "variadic")
           [ c "copy" [by_ref (lref (q ~const:true s))]
           ; c ~variadic:true "variadic" [by_ref (rref s)] ]
           [rref s] ;
         assert_selects ~msg:"same arithmetic type by value" (Some "value")
           [c "value" [by_value long]]
           [long] )
       ; ( "ambiguous_types"
         >:: fun _ ->
         assert_selects ~msg:"an enumeration is an int too" None
           [c "const_ref" [by_ref (lref (q ~const:true int))]; c "rvalue_ref" [by_ref (rref int)]]
           [rref int] ;
         assert_selects ~msg:"by value" None [c "value" [by_value int]] [int] ;
         assert_selects ~msg:"below a pointer" None
           [ c "exact" [by_ref (lref (q ~const:true (ptr int)))]
           ; c "converted" [by_ref (rref (ptr (q ~const:true int)))] ]
           [rref (ptr int)] ;
         assert_selects ~msg:"a pointer by value" None
           [c "plain" [by_value (ptr int)]; c "const" [by_value (ptr (q ~const:true int))]]
           [lref (ptr int)] ;
         assert_selects ~msg:"void" None
           [c "value" [by_value (ptr StdTyp.void)]]
           [lref (ptr StdTyp.void)] ;
         assert_selects ~msg:"in the type arguments of a class template" None
           (copy_and_move_of (template "Box" [int]))
           [rref (template "Box" [int])] ;
         assert_selects ~msg:"... unlike other type arguments" (Some "move")
           (copy_and_move_of (template "Box" [long]))
           [rref (template "Box" [long])] ;
         let integral = specialization "Tag" [Typ.TInt 1L] in
         assert_selects ~msg:"an integral template argument, whose type the IR drops" None
           (copy_and_move_of integral)
           [rref integral] ;
         let null = specialization "Tag" [Typ.TNullPtr] in
         assert_selects ~msg:"a null pointer template argument" None (copy_and_move_of null)
           [rref null] ;
         let fn = Typ.mk (Tfun (Some {Typ.params_type= [long]; return_type= long})) in
         let function_tag = template "FunctionTag" [fn] in
         assert_selects
           ~msg:"a function type, without its exception specification and ellipsis in the IR"
           None (copy_and_move_of function_tag)
           [rref function_tag] ;
         assert_selects ~msg:"a pointer to function" None
           [c "plain" [by_value (ptr fn)]; c "const" [by_value (ptr (q ~const:true fn))]]
           [lref (ptr fn)] ;
         let unknown_length = Typ.mk_array long in
         assert_selects ~msg:"an array of unknown length" None (copy_and_move_of unknown_length)
           [rref unknown_length] ;
         let known_length = Typ.mk_array ~length:(IntLit.of_int 3) long in
         assert_selects ~msg:"... unlike one of a known length" (Some "move")
           (copy_and_move_of known_length)
           [rref known_length] ;
         let restricted = ptr {long with quals= Typ.mk_type_quals ~is_restrict:true ()} in
         assert_selects ~msg:"restrict" None [c "plain" [by_value restricted]] [lref restricted] ;
         let closure = Typ.mk_struct (class_name "lambda_closure_3_0123abcd") in
         assert_selects ~msg:"a closure type, shared by the instantiations of its context" None
           (copy_and_move_of closure)
           [rref closure] ;
         let anonymous = Typ.mk_struct (class_name "anonymous_struct_3_1") in
         assert_selects ~msg:"an unnamed class" None (copy_and_move_of anonymous) [rref anonymous]
         ) ]
