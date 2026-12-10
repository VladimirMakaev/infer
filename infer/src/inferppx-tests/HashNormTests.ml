(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd

type record = {s: string; i: int} [@@deriving equal, hash, normalize]

let custom_hash_calls = ref 0

type custom_key = {key: string; ignored: int [@ignore]}
[@@deriving equal, hash, normalize]
[@@normalize.hash
  fun ~default:_ _ ->
    incr custom_hash_calls ;
    0]

(* always return ["foo"] (when [suffix] is not provided), but hopefully we
   fool the compiler to return something that's not physically equal *)
let make_foo ?(suffix = "") () = "foo" ^ suffix

let%test "custom_normalizer_hash_collisions_preserve_equality_and_public_hash" =
  HashNormalizer.reset_all_normalizers () ;
  custom_hash_calls := 0 ;
  let a = {key= make_foo (); ignored= 0} in
  let b = {key= make_foo (); ignored= 1} in
  let c = {key= make_foo ~suffix:"bar" (); ignored= 0} in
  let public_hash = hash_custom_key a in
  let public_hash_unchanged = Int.equal !custom_hash_calls 0 in
  let a' = hash_normalize_custom_key a in
  let b' = hash_normalize_custom_key b in
  let c' = hash_normalize_custom_key c in
  public_hash_unchanged && !custom_hash_calls > 0
  && Int.equal public_hash (hash_custom_key a)
  && phys_equal a' b'
  && (not (phys_equal a' c'))
  && equal_custom_key a a' && equal_custom_key c c'


let%test "custom_normalizer_hash_reset" =
  HashNormalizer.reset_all_normalizers () ;
  let a = {key= make_foo (); ignored= 0} in
  let a' = hash_normalize_custom_key a in
  HashNormalizer.reset_all_normalizers () ;
  let b = {key= make_foo (); ignored= 1} in
  let b' = hash_normalize_custom_key b in
  equal_custom_key a' b' && (not (phys_equal a' b')) && phys_equal b b'


let%test "first_normalize_phys_equal" =
  HashNormalizer.reset_all_normalizers () ;
  let a = {s= make_foo (); i= 5} in
  let a' = hash_normalize_record a in
  phys_equal a a'


let%test "second_normalize_not_phys_equal" =
  HashNormalizer.reset_all_normalizers () ;
  let a = {s= make_foo (); i= 5} in
  let _ = hash_normalize_record a in
  let b = {s= make_foo (); i= 5} in
  let b' = hash_normalize_record b in
  equal_record b b' && not (phys_equal b b')


let%test "string_normalize" =
  HashNormalizer.reset_all_normalizers () ;
  let foo1 = make_foo () in
  let foo2 = make_foo () in
  (* assumptions *)
  String.equal foo1 foo2
  && (not (phys_equal foo1 foo2))
  &&
  let foo1' = HashNormalizer.String.hash_normalize foo1 in
  let foo2' = HashNormalizer.String.hash_normalize foo2 in
  String.equal foo1 foo1' && String.equal foo2 foo2' && phys_equal foo1' foo2'
  && phys_equal foo1 foo1'


type tuple = string * int * string [@@deriving equal, hash, normalize]

let%test "tuple_test" =
  HashNormalizer.reset_all_normalizers () ;
  let a = (make_foo (), 5, make_foo ()) in
  let ((s1, _, s2) as a') = hash_normalize_tuple a in
  let b = (make_foo (), 5, make_foo ()) in
  let b' = hash_normalize_tuple b in
  equal_tuple a a' && phys_equal a' b' && phys_equal s1 s2


type variant =
  | NoArgs
  | String of string
  | Int of int
  | Tuple of int * string
  | Record of {i: int; s: string}
  | NonInline of record
[@@deriving equal, hash, normalize]

let%test "variant_test" =
  HashNormalizer.reset_all_normalizers () ;
  let a = Record {i= 4; s= make_foo ()} in
  let a' = hash_normalize_variant a in
  let b = Record {i= 4; s= make_foo ()} in
  let b' = hash_normalize_variant b in
  equal_variant a a' && phys_equal a' b'


type record_with_ignore = {x: string; y: int [@ignore]} [@@deriving equal, hash, normalize]

let%test "record_with_ignore_test" =
  HashNormalizer.reset_all_normalizers () ;
  let a = {x= make_foo (); y= 0} in
  let a' = hash_normalize_record_with_ignore a in
  let b = {x= make_foo (); y= 1} in
  let b' = hash_normalize_record_with_ignore b in
  equal_record_with_ignore a a'
  && phys_equal a' b' (* normalization still happens *)
  && phys_equal a a' (* but ignores completely the [y] field *)


type ignored_string = (string[@ignore]) [@@deriving equal, hash, normalize]

let%test "ignored_string_test" =
  HashNormalizer.reset_all_normalizers () ;
  let a = "xxx" in
  let a' = hash_normalize_ignored_string a in
  let b = "yyy" in
  let b' = hash_normalize_ignored_string b in
  (* equality ignores value *)
  equal_ignored_string a b
  (* possible bug in ppx_hash: hashing does not ignores value *)
  (* [Int.equal (hash_ignored_string a) (hash_ignored_string b)] this is false *)
  &&
  (* normalization does not happen *)
  not (phys_equal a' b')


let part_hash_calls = ref 0

type part = {label: string}
[@@deriving equal, hash, normalize]
[@@normalize.hash
  fun ~default:_ {label} ->
    incr part_hash_calls ;
    String.length label]

type whole = {left: part; right: part list; flag: bool; note: string [@ignore]}
[@@deriving equal, hash, normalize]

let%test "default_normalizer_hash_uses_the_parts_normalizer_hashes" =
  part_hash_calls := 0 ;
  let w = {left= {label= "a"}; right= [{label= "bb"}; {label= "c"}]; flag= true; note= "x"} in
  let h = normalizer_hash_whole w in
  (* each part is hashed once, by its own normalizer hash *)
  Int.equal !part_hash_calls 3
  && Int.equal h (normalizer_hash_whole {w with note= "a different, ignored note"})
  && not (Int.equal h (normalizer_hash_whole {w with flag= false}))


type shortcut = Short of string | Long of string list
[@@deriving equal, hash, normalize]
[@@normalize.hash fun ~default v -> match v with Short s -> String.length s | Long _ -> default v]

let%test "normalizer_hash_override_falls_back_to_the_default" =
  Int.equal (normalizer_hash_shortcut (Short "abc")) 3
  && Int.equal
       (normalizer_hash_shortcut (Long ["x"; "y"]))
       (normalizer_hash_shortcut (Long ["x"; "y"]))
  && not
       (Int.equal
          (normalizer_hash_shortcut (Long ["x"; "y"]))
          (normalizer_hash_shortcut (Long ["y"; "x"])) )


let%test "equal_values_have_equal_normalizer_hashes" =
  let a = Record {i= 4; s= make_foo ()} and b = Record {i= 4; s= make_foo ()} in
  let c = {x= make_foo (); y= 0} and d = {x= make_foo (); y= 1} in
  Int.equal (normalizer_hash_variant a) (normalizer_hash_variant b)
  && Int.equal (normalizer_hash_record_with_ignore c) (normalizer_hash_record_with_ignore d)
  && Int.equal (normalizer_hash_ignored_string "xxx") (normalizer_hash_ignored_string "yyy")


(* Normalizing an instruction hashes it, and every enclosing value of a callee whose template
   arguments are deep. Here [shortcut_part] has a cheap normalizer hash and holds a tree whose
   unfolding has 2^20 nodes; hashing each [enclosing] value must use that cheap hash rather than walk
   the tree. When the enclosing hash walked its parts, these 400 lookups took about 11 s of CPU;
   using the parts' hashes they take well under a tenth of a second. *)
type tree = Leaf | Node of tree * tree [@@deriving equal, hash, normalize]

type shortcut_part = {key: string; tree: tree}
[@@deriving equal, hash, normalize] [@@normalize.hash fun ~default:_ {key} -> String.hash key]

type enclosing = Enclosing of shortcut_part * int [@@deriving equal, hash, normalize]

let%test "normalizer_hash_uses_a_part's_shortcut_instead_of_walking_it" =
  HashNormalizer.reset_all_normalizers () ;
  let rec deep n =
    if Int.equal n 0 then Leaf
    else
      let t = deep (n - 1) in
      Node (t, t)
  in
  let part = {key= "callee"; tree= deep 20} in
  let budget = 2.0 in
  let start = Stdlib.Sys.time () in
  let rec normalize_all i =
    Int.equal i 400
    || Float.(Stdlib.Sys.time () -. start < budget)
       &&
       ( ignore (hash_normalize_enclosing (Enclosing (part, i))) ;
         normalize_all (i + 1) )
  in
  normalize_all 0 && Float.(Stdlib.Sys.time () -. start < budget)


type ignored_elements =
  {values: (int[@ignore]) list; maybe: (string[@ignore]) option; kept: int list}
[@@deriving equal, hash, normalize]

let%test "ignored_elements_inside_lists_and_options_share_a_representative" =
  HashNormalizer.reset_all_normalizers () ;
  let a = {values= [7]; maybe= Some (make_foo ()); kept= [1]} in
  let b = {values= [8]; maybe= Some (make_foo ~suffix:"bar" ()); kept= [1]} in
  let c = {values= [7]; maybe= Some (make_foo ()); kept= [2]} in
  let a' = hash_normalize_ignored_elements a in
  let b' = hash_normalize_ignored_elements b in
  let c' = hash_normalize_ignored_elements c in
  equal_ignored_elements a b
  && Int.equal (normalizer_hash_ignored_elements a) (normalizer_hash_ignored_elements b)
  && phys_equal a' b'
  && (not (equal_ignored_elements a c))
  && not (phys_equal a' c')


(* A class template specialization has no mangled name, so the hash of its name composes those of
   its arguments. This one nests 16 levels with the same argument twice at each level, so its
   unfolding has 2^16 names; repeated lookups of the same name must not unfold it again. *)
let%test "unmangled_template_name_is_not_unfolded_at_every_lookup" =
  HashNormalizer.reset_all_normalizers () ;
  let name = IR.QualifiedCppName.of_qual_string "Tree" in
  let node args =
    IR.Typ.CppClass
      {name; template_spec_info= IR.Typ.Template {mangled= None; args}; is_union= false}
  in
  let rec deep n =
    if Int.equal n 0 then node []
    else
      let t = IR.Typ.TType (IR.Typ.mk_struct (deep (n - 1))) in
      node [t; t]
  in
  let nested = deep 16 in
  ignore (IR.Typ.normalizer_hash_name nested) ;
  let budget = 2.0 in
  let start = Stdlib.Sys.time () in
  let rec lookups i =
    Int.equal i 400
    || Float.(Stdlib.Sys.time () -. start < budget)
       &&
       ( ignore (IR.Typ.normalizer_hash_name nested) ;
         lookups (i + 1) )
  in
  lookups 0 && Float.(Stdlib.Sys.time () -. start < budget)


(* An instruction holding an integer constant keeps the previous instruction hash, which hashes
   its types structurally; for the same shared 2^16-name template type it must not unfold it again
   at every lookup either. *)
let%test "integer_constant_instruction_does_not_unfold_its_template_type_at_every_lookup" =
  HashNormalizer.reset_all_normalizers () ;
  let name = IR.QualifiedCppName.of_qual_string "Tree" in
  let node args =
    IR.Typ.CppClass
      {name; template_spec_info= IR.Typ.Template {mangled= None; args}; is_union= false}
  in
  let rec deep n =
    if Int.equal n 0 then node []
    else
      let t = IR.Typ.TType (IR.Typ.mk_struct (deep (n - 1))) in
      node [t; t]
  in
  let id = IR.Ident.create IR.Ident.knormal 1 in
  let call =
    IR.Sil.Call
      ( (id, IR.StdTyp.void)
      , IR.Exp.Const (IR.Const.Cfun (IR.Procname.from_string_c_fun "sink"))
      , [ (IR.Exp.Var id, IR.Typ.mk_struct (deep 16))
        ; (IR.Exp.Const (IR.Const.Cint IR.IntLit.zero), IR.StdTyp.int) ]
      , IBase.Location.dummy
      , IR.CallFlags.default )
  in
  let canonical = IR.Sil.hash_normalize_instr call in
  let budget = 2.0 in
  let start = Stdlib.Sys.time () in
  let rec lookups i =
    Int.equal i 400
    || Float.(Stdlib.Sys.time () -. start < budget)
       &&
       ( ignore (IR.Sil.hash_normalize_instr canonical) ;
         lookups (i + 1) )
  in
  lookups 0 && Float.(Stdlib.Sys.time () -. start < budget)


let chain_tests = ref 0

type chain = Last of string | Link of chain
[@@deriving equal, hash, normalize]
[@@normalize.hash
  let rec ends_empty = function Last s -> String.is_empty s | Link chain -> ends_empty chain in
  HashNormalizer.legacy_when
    (fun chain ->
      incr chain_tests ;
      ends_empty chain )
    ~legacy:(fun _ -> 0)]

let%test "legacy_when_tests_a_value_once_and_not_its_parts" =
  let rec link n last = if Int.equal n 0 then last else Link (link (n - 1) last) in
  chain_tests := 0 ;
  let h = normalizer_hash_chain (link 50 (Last "x")) in
  let tested_once = Int.equal !chain_tests 1 in
  tested_once
  && Int.equal (normalizer_hash_chain (link 50 (Last ""))) 0
  && Int.equal h (normalizer_hash_chain (link 50 (Last "x")))


let counted_hashes = ref 0

type counted = {size: int; weight: int}
[@@deriving equal, hash, normalize]
[@@normalize.hash
  fun ~default counted ->
    incr counted_hashes ;
    default counted]

let%test "storing_a_key_hashes_it_once_also_when_the_table_grows" =
  HashNormalizer.reset_all_normalizers () ;
  counted_hashes := 0 ;
  let keys = List.init 100 ~f:(fun size -> {size; weight= 1}) in
  List.iter keys ~f:(fun key -> ignore (hash_normalize_counted key)) ;
  let stored_once = Int.equal !counted_hashes 100 in
  List.for_all keys ~f:(fun key -> phys_equal key (hash_normalize_counted {key with weight= 1}))
  && stored_once


(* An expression without integer constants is hashed from its parts, and each of its
   sub-expressions is a key too: hashing it must not look for integer constants in every
   sub-expression again. Storing this sum of 1,600 terms took about 8 s of CPU when it did, and
   0.14 s with the structural hash. *)
let%test "deep_integer_free_expression_is_not_rescanned_at_every_level" =
  HashNormalizer.reset_all_normalizers () ;
  let x = IR.Exp.Var (IR.Ident.create IR.Ident.knormal 1) in
  let half = IR.Exp.Const (IR.Const.Cfloat 0.5) in
  let sum =
    List.fold (List.range 0 1600) ~init:x ~f:(fun sum _ ->
        IR.Exp.BinOp (IR.Binop.PlusA None, sum, half) )
  in
  let store = IR.Sil.Store {e1= x; typ= IR.StdTyp.float; e2= sum; loc= IBase.Location.dummy} in
  let start = Stdlib.Sys.time () in
  ignore (IR.Sil.hash_normalize_instr store) ;
  let fast = Float.(Stdlib.Sys.time () -. start < 1.0) in
  (* comparing it with an integer constant still keeps the structural hash *)
  let compared = IR.Exp.BinOp (IR.Binop.Ne, sum, IR.Exp.zero) in
  fast && Int.equal (IR.Exp.normalizer_hash compared) (IR.Exp.hash compared)


type qualified_ignores =
  { elements: (int[@equal.ignore] [@hash.ignore]) list
  ; note: string [@equal.ignore] [@hash.ignore]
  ; salt: int }
[@@deriving equal, hash, normalize]

let%test "parts_equality_leaves_out_by_qualified_attributes_share_a_representative" =
  HashNormalizer.reset_all_normalizers () ;
  let a = {elements= [7]; note= "a"; salt= 0} in
  let b = {elements= [8]; note= "b"; salt= 0} in
  let c = {elements= [7]; note= "a"; salt= 1} in
  let a' = hash_normalize_qualified_ignores a in
  let b' = hash_normalize_qualified_ignores b in
  let c' = hash_normalize_qualified_ignores c in
  equal_qualified_ignores a b
  && Int.equal (normalizer_hash_qualified_ignores a) (normalizer_hash_qualified_ignores b)
  && phys_equal a' b'
  && (not (equal_qualified_ignores a c))
  && not (phys_equal a' c')
