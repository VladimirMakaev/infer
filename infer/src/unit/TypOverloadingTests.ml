(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2

let class_typ qualifiers =
  Typ.mk_struct
    (Typ.Name.Cpp.from_qual_name Typ.NoTemplate ~is_union:false
       (QualifiedCppName.of_list qualifiers) )


let const t = Typ.mk ~quals:(Typ.mk_type_quals ~is_const:true ()) t.Typ.desc

let volatile t = Typ.mk ~quals:(Typ.mk_type_quals ~is_volatile:true ()) t.Typ.desc

let const_volatile t =
  Typ.mk ~quals:(Typ.mk_type_quals ~is_const:true ~is_volatile:true ()) t.Typ.desc


let lref t = Typ.mk (Tptr (t, Pk_lvalue_reference))

let rref t = Typ.mk (Tptr (t, Pk_rvalue_reference))

let cls = class_typ ["C"]

let other = class_typ ["B"]

let closure = class_typ ["lambda_probe"]

let std_function = class_typ ["std"; "function"]

(** a reference formal *)
let ref_ formal = {Typ.formal; by_reference= true}

(** a formal taken by value: of class type, the frontend types it as an lvalue reference *)
let by_value formal =
  let formal = match formal.Typ.desc with Tstruct _ -> lref formal | _ -> formal in
  {Typ.formal; by_reference= false}


let printer = Option.value ~default:"none"

let check ~msg expected candidates actuals =
  assert_equal ~msg ~printer expected (Typ.select_overload candidates actuals)


let binds ~msg expected formal actual =
  check ~msg (Option.some_if expected "it") [("it", [formal])] [actual]


let test_reference_eligibility _ =
  binds ~msg:"T&& binds T&&" true (ref_ (rref cls)) (rref cls) ;
  binds ~msg:"const T&& binds T&&" true (ref_ (rref (const cls))) (rref cls) ;
  binds ~msg:"T&& binds no const T&&" false (ref_ (rref cls)) (rref (const cls)) ;
  binds ~msg:"T&& binds no T&" false (ref_ (rref cls)) (lref cls) ;
  binds ~msg:"const T& binds T&" true (ref_ (lref (const cls))) (lref cls) ;
  binds ~msg:"T& binds no const T&" false (ref_ (lref cls)) (lref (const cls)) ;
  binds ~msg:"const T& binds T&&" true (ref_ (lref (const cls))) (rref cls) ;
  binds ~msg:"const T& binds const T&&" true (ref_ (lref (const cls))) (rref (const cls)) ;
  binds ~msg:"T& binds no T&&" false (ref_ (lref cls)) (rref cls) ;
  binds ~msg:"T by value binds T&&" true (by_value cls) (rref cls) ;
  binds ~msg:"T by value binds T&" true (by_value cls) (lref cls) ;
  binds ~msg:"int by value binds int&&" true (by_value StdTyp.int) (rref StdTyp.int) ;
  binds ~msg:"T&& binds no other class" false (ref_ (rref other)) (rref cls)


let this = by_value (Typ.mk_ptr cls)

let actuals args = Typ.mk_ptr cls :: args

let copy = ("copy", [this; ref_ (lref (const cls))])

let move = ("move", [this; ref_ (rref cls)])

let test_rvalue_priority _ =
  check ~msg:"rvalue, copy declared first" (Some "move") [copy; move] (actuals [rref cls]) ;
  check ~msg:"rvalue, move declared first" (Some "move") [move; copy] (actuals [rref cls]) ;
  check ~msg:"lvalue" (Some "copy") [copy; move] (actuals [lref cls]) ;
  check ~msg:"const lvalue" (Some "copy") [move; copy] (actuals [lref (const cls)]) ;
  check ~msg:"const rvalue" (Some "copy") [move; copy] (actuals [rref (const cls)]) ;
  check ~msg:"rvalue, copy only" (Some "copy") [copy] (actuals [rref cls]) ;
  check ~msg:"lvalue, move only" None [move] (actuals [lref cls]) ;
  let const_move = ("const move", [this; ref_ (rref (const cls))]) in
  check ~msg:"rvalue, less qualified" (Some "move") [const_move; move] (actuals [rref cls])


let test_mutable_reference _ =
  let mutable_ref = ("mutable", [this; ref_ (lref other)]) in
  let const_ref = ("const", [this; ref_ (lref (const other))]) in
  check ~msg:"rvalue skips the mutable reference" (Some "const") [const_ref; mutable_ref]
    (actuals [rref other]) ;
  check ~msg:"rvalue skips the mutable reference, either order" (Some "const")
    [mutable_ref; const_ref]
    (actuals [rref other]) ;
  check ~msg:"lvalue selects the mutable reference" (Some "mutable") [const_ref; mutable_ref]
    (actuals [lref other]) ;
  check ~msg:"rvalue binds a class taken by value" (Some "by value")
    [("by value", [this; by_value other])]
    (actuals [rref other])


let test_arguments_bind_separately _ =
  let marker = class_typ ["Marker"] in
  let mixed = ("mixed", [this; ref_ (lref (const other)); by_value marker]) in
  check ~msg:"const reference and by-value class, two rvalues" (Some "mixed") [mixed]
    (actuals [rref other; rref marker]) ;
  let first = ("first", [this; ref_ (lref (const other)); ref_ (rref marker)]) in
  let second = ("second", [this; ref_ (rref other); ref_ (lref (const marker))]) in
  let both = ("both", [this; ref_ (rref other); ref_ (rref marker)]) in
  check ~msg:"better on every argument" (Some "both") [first; second; both]
    (actuals [rref other; rref marker]) ;
  check ~msg:"neither better: the first" (Some "first") [first; second]
    (actuals [rref other; rref marker])


let test_exact_over_conversion _ =
  let exact = ("exact", [this; ref_ (lref (const closure))]) in
  let conversion = ("conversion", [this; ref_ (rref std_function)]) in
  check ~msg:"exact const reference over converting rvalue reference" (Some "exact")
    [conversion; exact]
    (actuals [rref closure]) ;
  check ~msg:"conversion when it is the only one" (Some "conversion") [conversion]
    (actuals [rref closure]) ;
  check ~msg:"conversion by value" (Some "by value")
    [("by value", [this; by_value std_function])]
    (actuals [rref closure])


let test_volatile _ =
  binds ~msg:"T&& binds no volatile T&&" false (ref_ (rref cls)) (rref (volatile cls)) ;
  binds ~msg:"const volatile T&& binds volatile T&&" true
    (ref_ (rref (const_volatile cls)))
    (rref (volatile cls)) ;
  binds ~msg:"const volatile T& binds no T&&" false (ref_ (lref (const_volatile cls))) (rref cls) ;
  binds ~msg:"const volatile T& binds T&" true (ref_ (lref (const_volatile cls))) (lref cls) ;
  binds ~msg:"const T& binds no volatile T&" false (ref_ (lref (const cls))) (lref (volatile cls)) ;
  let cv_move = ("const volatile", [this; ref_ (rref (const_volatile cls))]) in
  check ~msg:"volatile rvalue, const volatile declared first" (Some "const volatile") [cv_move; move]
    (actuals [rref (volatile cls)]) ;
  check ~msg:"volatile rvalue, const volatile declared last" (Some "const volatile") [move; cv_move]
    (actuals [rref (volatile cls)]) ;
  check ~msg:"rvalue, fewer qualifiers" (Some "move") [cv_move; move] (actuals [rref cls]) ;
  let const_refs = ("const", [this; ref_ (lref (const cls)); ref_ (lref (const StdTyp.int))]) in
  let cv_ref =
    ("const volatile", [this; ref_ (lref (const_volatile cls)); ref_ (rref StdTyp.int)])
  in
  let rvalues = actuals [rref cls; rref StdTyp.int] in
  check ~msg:"rvalues skip the const volatile reference" (Some "const") [cv_ref; const_refs] rvalues ;
  check ~msg:"rvalues skip the const volatile reference, either order" (Some "const")
    [const_refs; cv_ref] rvalues


let test_pointer_qualification _ =
  let pointer = Typ.mk_ptr StdTyp.int in
  let exact = ("exact", [this; ref_ (lref (const pointer))]) in
  let qualification = ("qualification", [this; ref_ (rref (Typ.mk_ptr (const StdTyp.int)))]) in
  check ~msg:"binding the pointer beats converting it" (Some "exact") [exact; qualification]
    (actuals [rref pointer]) ;
  check ~msg:"binding the pointer beats converting it, either order" (Some "exact")
    [qualification; exact]
    (actuals [rref pointer]) ;
  check ~msg:"the conversion when it is the only one" (Some "qualification") [qualification]
    (actuals [rref pointer]) ;
  let by_value_qualification = ("by value", [this; by_value (Typ.mk_ptr (const StdTyp.int))]) in
  check ~msg:"by value too" (Some "exact") [by_value_qualification; exact] (actuals [rref pointer])


let test_scalar_move_probe _ =
  let candidates =
    [("const int&", [ref_ (lref (const StdTyp.int))]); ("int&&", [ref_ (rref StdTyp.int)])]
  in
  check ~msg:"rvalue" (Some "int&&") candidates [rref StdTyp.int] ;
  check ~msg:"lvalue" (Some "const int&") candidates [lref StdTyp.int]


let tests =
  "typ_overloading"
  >::: [ "reference_eligibility" >:: test_reference_eligibility
       ; "rvalue_priority" >:: test_rvalue_priority
       ; "mutable_reference" >:: test_mutable_reference
       ; "arguments_bind_separately" >:: test_arguments_bind_separately
       ; "exact_over_conversion" >:: test_exact_over_conversion
       ; "volatile" >:: test_volatile
       ; "pointer_qualification" >:: test_pointer_qualification
       ; "scalar_move_probe" >:: test_scalar_move_probe ]
