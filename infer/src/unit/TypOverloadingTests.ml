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


let with_quals ?is_const ?is_volatile t =
  Typ.mk ~quals:(Typ.mk_type_quals ?is_const ?is_volatile ()) t.Typ.desc


let const t = with_quals ~is_const:true t

let volatile t = with_quals ~is_volatile:true t

let const_volatile t = with_quals ~is_const:true ~is_volatile:true t

let lref t = Typ.mk (Tptr (t, Pk_lvalue_reference))

let rref t = Typ.mk (Tptr (t, Pk_rvalue_reference))

let ptr = Typ.mk_ptr

let cls = class_typ ["C"]

let other = class_typ ["B"]

let closure = class_typ ["lambda_probe"]

let std_function = class_typ ["std"; "function"]

(** [long] stands for one C++ type; [int] also types enums *)
let long = StdTyp.long

(** a reference formal *)
let ref_ formal = {Typ.formal; by_reference= true}

(** a formal taken by value: of class type, the frontend types it as an lvalue reference *)
let by_value formal =
  let formal = match formal.Typ.desc with Tstruct _ -> lref formal | _ -> formal in
  {Typ.formal; by_reference= false}


let printer = Option.value ~default:"none"

let check ~msg expected candidates actuals =
  assert_equal ~msg ~printer expected (Typ.select_overload candidates actuals)


(** [candidates] in both orders *)
let check_both ~msg expected candidates actuals =
  check ~msg expected candidates actuals ;
  check ~msg:(msg ^ ", reversed") expected (List.rev candidates) actuals


let this = by_value (ptr cls)

let actuals args = ptr cls :: args

let copy = ("copy", [this; ref_ (lref (const cls))])

let move = ("move", [this; ref_ (rref cls)])

let test_rvalue_priority _ =
  check_both ~msg:"rvalue" (Some "move") [copy; move] (actuals [rref cls]) ;
  check_both ~msg:"lvalue" (Some "copy") [copy; move] (actuals [lref cls]) ;
  check_both ~msg:"const lvalue" (Some "copy") [copy; move] (actuals [lref (const cls)]) ;
  check_both ~msg:"const rvalue" (Some "copy") [copy; move] (actuals [rref (const cls)]) ;
  check ~msg:"rvalue, copy only" (Some "copy") [copy] (actuals [rref cls]) ;
  check ~msg:"lvalue, move only" None [move] (actuals [lref cls]) ;
  let const_move = ("const move", [this; ref_ (rref (const cls))]) in
  check_both ~msg:"rvalue, fewer cv-qualifiers" (Some "move") [const_move; move]
    (actuals [rref cls])


let test_lvalue_references _ =
  let mutable_ref = ("mutable", [this; ref_ (lref other)]) in
  let const_ref = ("const", [this; ref_ (lref (const other))]) in
  check_both ~msg:"an rvalue binds no mutable lvalue reference" (Some "const")
    [mutable_ref; const_ref]
    (actuals [rref other]) ;
  check_both ~msg:"an lvalue prefers the mutable reference" (Some "mutable") [const_ref; mutable_ref]
    (actuals [lref other])


let test_arguments_bind_separately _ =
  let marker = class_typ ["Marker"] in
  let mixed = ("mixed", [this; ref_ (lref (const other)); by_value marker]) in
  check ~msg:"const reference and by-value class, two rvalues" (Some "mixed") [mixed]
    (actuals [rref other; rref marker]) ;
  let first = ("first", [this; ref_ (lref (const other)); ref_ (rref marker)]) in
  let second = ("second", [this; ref_ (rref other); ref_ (lref (const marker))]) in
  let both = ("both", [this; ref_ (rref other); ref_ (rref marker)]) in
  check ~msg:"better for every argument" (Some "both") [first; second; both]
    (actuals [rref other; rref marker]) ;
  check ~msg:"neither better: the declaration order" (Some "first") [first; second]
    (actuals [rref other; rref marker])


let test_by_value_class _ =
  (* the identity conversion, whatever the qualifiers of the argument and the constructors that
     copy it *)
  let refs = ("references", [this; ref_ (lref (const other)); ref_ (lref (const long))]) in
  let value = ("by value", [this; by_value other; ref_ (rref long)]) in
  check_both ~msg:"volatile lvalue" (Some "by value") [refs; value]
    (actuals [lref (volatile other); rref long]) ;
  check_both ~msg:"rvalue" (Some "by value") [refs; value] (actuals [rref other; rref long])


let test_closure _ =
  let exact = ("exact", [this; ref_ (lref (const closure))]) in
  let conversion = ("conversion", [this; ref_ (rref std_function)]) in
  check_both ~msg:"the closure's own type over a conversion" (Some "exact") [conversion; exact]
    (actuals [rref closure]) ;
  check ~msg:"the conversion when it is the only one" (Some "conversion") [conversion]
    (actuals [rref closure]) ;
  check ~msg:"by value" (Some "by value")
    [("by value", [this; by_value std_function])]
    (actuals [rref closure]) ;
  (* the types of two [std::function] do not say which one the closure converts to: their template
     arguments are functions without a prototype *)
  let function_of mangled =
    Typ.mk_struct
      (Typ.Name.Cpp.from_qual_name
         (Template {mangled= Some mangled; args= [TType (Typ.mk (Tfun None))]})
         ~is_union:false
         (QualifiedCppName.of_list ["std"; "function"]) )
  in
  let returns_int =
    ("returns int", [this; ref_ (rref (function_of "FivE")); ref_ (lref (const long))])
  in
  let takes_long = ("takes long", [this; ref_ (rref (function_of "FvlE")); ref_ (rref long)]) in
  check ~msg:"two conversions: the declaration order" (Some "returns int") [returns_int; takes_long]
    (actuals [rref closure; rref long]) ;
  check ~msg:"two conversions: the declaration order, reversed" (Some "takes long")
    [takes_long; returns_int]
    (actuals [rref closure; rref long])


let test_volatile _ =
  let cv_move = ("const volatile", [this; ref_ (rref (const_volatile cls))]) in
  check_both ~msg:"volatile rvalue" (Some "const volatile") [move; cv_move]
    (actuals [rref (volatile cls)]) ;
  check_both ~msg:"rvalue, fewer cv-qualifiers" (Some "move") [cv_move; move] (actuals [rref cls]) ;
  let const_refs = ("const", [this; ref_ (lref (const cls)); ref_ (lref (const long))]) in
  let cv_ref = ("const volatile", [this; ref_ (lref (const_volatile cls)); ref_ (rref long)]) in
  check_both ~msg:"rvalues bind no reference to a const volatile object" (Some "const")
    [cv_ref; const_refs]
    (actuals [rref cls; rref long]) ;
  let volatile_ref = ("volatile", [this; ref_ (lref (const_volatile cls)); ref_ (rref long)]) in
  check_both ~msg:"a volatile lvalue binds only a reference to a volatile object" (Some "volatile")
    [const_refs; volatile_ref]
    (actuals [lref (volatile cls); rref long])


let test_pointer_qualification _ =
  let exact = ("exact", [this; ref_ (lref (const (ptr long)))]) in
  let qualification = ("qualification", [this; ref_ (rref (ptr (const long)))]) in
  check_both ~msg:"binding the pointer over converting it" (Some "exact") [qualification; exact]
    (actuals [rref (ptr long)]) ;
  check ~msg:"the conversion when it is the only one" (Some "qualification") [qualification]
    (actuals [rref (ptr long)]) ;
  let by_value_qualification = ("by value", [this; by_value (ptr (const long))]) in
  check_both ~msg:"by value too" (Some "exact") [by_value_qualification; exact]
    (actuals [rref (ptr long)]) ;
  (* a qualification conversion keeps the qualifiers of each level: the second argument of the
     candidate that drops them binds better *)
  let keeps = ("keeps", [this; by_value (ptr (const_volatile long)); ref_ (lref (const long))]) in
  let drops = ("drops", [this; by_value (ptr long); ref_ (rref long)]) in
  check_both ~msg:"const is kept" (Some "keeps") [keeps; drops]
    (actuals [rref (ptr (const long)); rref long]) ;
  (* a level that gains a qualifier needs const at each level above it *)
  let const_above =
    ("const above", [this; by_value (ptr (const (ptr (const long)))); ref_ (lref (const long))])
  in
  let no_const_above =
    ("no const above", [this; by_value (ptr (ptr (const long))); ref_ (rref long)])
  in
  check_both ~msg:"const above the gained qualifier" (Some "const above")
    [const_above; no_const_above]
    (actuals [rref (ptr (ptr long)); rref long]) ;
  (* the conversion to the type with fewer cv-qualifiers *)
  let to_const = ("const", [this; by_value (ptr (const long))]) in
  let to_const_volatile = ("const volatile", [this; by_value (ptr (const_volatile long))]) in
  check_both ~msg:"fewer cv-qualifiers" (Some "const") [to_const_volatile; to_const]
    (actuals [rref (ptr long)])


let test_ambiguous_types _ =
  let candidates typ =
    [("const ref", [ref_ (lref (const typ))]); ("rvalue ref", [ref_ (rref typ)])]
  in
  check_both ~msg:"rvalue" (Some "rvalue ref") (candidates long) [rref long] ;
  check_both ~msg:"lvalue" (Some "const ref") (candidates long) [lref long] ;
  (* an enum is typed as int: the declaration order *)
  check ~msg:"int rvalue" (Some "const ref") (candidates StdTyp.int) [rref StdTyp.int]


let tests =
  "typ_overloading"
  >::: [ "rvalue_priority" >:: test_rvalue_priority
       ; "lvalue_references" >:: test_lvalue_references
       ; "arguments_bind_separately" >:: test_arguments_bind_separately
       ; "by_value_class" >:: test_by_value_class
       ; "closure" >:: test_closure
       ; "volatile" >:: test_volatile
       ; "pointer_qualification" >:: test_pointer_qualification
       ; "ambiguous_types" >:: test_ambiguous_types ]
