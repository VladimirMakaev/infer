(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2
module F = Format

(* What a call sees of the nullability of a callee whose declarations differ between translation
   units. The declarations come from captures in any order, so the answer must not depend on it. *)

let annot class_name = {Annot.class_name; parameters= []}

let attributes ?(proc_name = Procname.from_string_c_fun "f") ?(ret_annots = []) formals =
  { (ProcAttributes.default (SourceFile.invalid __FILE__) proc_name) with
    formals=
      List.mapi formals ~f:(fun i annots ->
          (Mangled.from_string (Printf.sprintf "p%d" i), Typ.mk_ptr StdTyp.char, annots) )
  ; ret_type= Typ.mk_ptr StdTyp.char
  ; ret_annots }


let none = {DeclaredNullability.nonnull= false; nullable= false}

let nonnull = {DeclaredNullability.nonnull= true; nullable= false}

let nullable = {DeclaredNullability.nonnull= false; nullable= true}

let both = {DeclaredNullability.nonnull= true; nullable= true}

let decl ?(ret = none) formals = {DeclaredNullability.formals; ret}

let pp fmt {DeclaredNullability.formals; ret} =
  let pp_one fmt {DeclaredNullability.nonnull; nullable} =
    F.pp_print_string fmt
      ( match (nonnull, nullable) with
      | false, false ->
          "-"
      | true, false ->
          "nonnull"
      | false, true ->
          "nullable"
      | true, true ->
          "both" )
  in
  F.fprintf fmt "(%a) -> %a" (Pp.comma_seq pp_one) formals pp_one ret


let assert_decl ~msg expected actual =
  assert_equal ~msg ~cmp:DeclaredNullability.equal ~printer:(F.asprintf "%a" pp) expected actual


let of_attributes _ =
  let of_annots ?ret_annots formals =
    DeclaredNullability.of_attributes (attributes ?ret_annots formals)
  in
  let check ~msg expected actual =
    assert_equal ~msg ~cmp:[%equal: DeclaredNullability.t option]
      ~printer:(F.asprintf "%a" (Pp.option pp))
      expected actual
  in
  check ~msg:"nonnull type"
    (Some (decl [nonnull; none]))
    (of_annots [[annot Annotations.nonnull]; []]) ;
  check ~msg:"nonnull attribute"
    (Some (decl [none; nonnull]))
    (of_annots [[]; [annot Annotations.nonnull_parameter]]) ;
  check ~msg:"nullable result"
    (Some (decl ~ret:nullable [none]))
    (of_annots ~ret_annots:[annot Annotations.nullable] [[]]) ;
  check ~msg:"other annotations say nothing" None
    (of_annots
       ~ret_annots:[annot Annotations.null_unspecified]
       [[annot Annotations.takes_fd_ownership]] ) ;
  check ~msg:"no annotation" None (of_annots [[]; []])


let unit name = SourceFile.create ~check_rel_path:false name

let here = unit "unit_here"

(* what a call from [caller] sees, [declarations] being the declarations of every unit *)
let resolve ?(caller = here) declarations =
  DeclaredNullability.resolve
    ~local:(List.Assoc.find declarations caller ~equal:SourceFile.equal)
    (List.map declarations ~f:snd)


let local_contract_wins _ =
  let mine = decl ~ret:nullable [nonnull; none] in
  let theirs = decl ~ret:nonnull [nullable; none] in
  let declarations = [(here, mine); (unit "unit_there", theirs)] in
  assert_decl ~msg:"what the calling unit declares holds there"
    (decl ~ret:nullable [nonnull; none])
    (resolve declarations) ;
  assert_decl ~msg:"and the other unit keeps its own"
    (decl ~ret:nonnull [nullable; none])
    (resolve ~caller:(unit "unit_there") declarations)


let union_where_the_calling_unit_says_nothing _ =
  let declarations =
    [(here, decl [nonnull; none]); (unit "unit_there", decl ~ret:nullable [none; nonnull])]
  in
  assert_decl ~msg:"positions the calling unit leaves open take the others' declarations"
    (decl ~ret:nullable [nonnull; nonnull])
    (resolve declarations) ;
  assert_decl ~msg:"a unit that declares nothing sees every declaration"
    (decl ~ret:nullable [nonnull; nonnull])
    (resolve ~caller:(unit "unit_silent") declarations)


let contradictions_elsewhere_are_nullable _ =
  let declarations =
    [ (unit "unit_one", decl ~ret:nonnull [nonnull])
    ; (unit "unit_two", decl ~ret:nullable [nullable]) ]
  in
  assert_decl
    ~msg:"the null case of the result stays possible, and the argument is not required"
    (decl ~ret:nullable [nullable]) (resolve declarations) ;
  assert_decl ~msg:"a declaration that contradicts itself is no contract of its own"
    (decl [nullable])
    (resolve [(here, decl [both]); (unit "unit_there", decl [nonnull])])


let declarations_of_different_arity _ =
  assert_decl ~msg:"no position is dropped"
    (decl [nonnull; nullable])
    (resolve
       [(here, decl []); (unit "unit_one", decl [nonnull]); (unit "unit_two", decl [none; nullable])] )


let the_local_declaration_need_not_be_listed _ =
  let mine = decl ~ret:nullable [nonnull] and theirs = decl ~ret:nonnull [nullable] in
  assert_decl ~msg:"listed or not, the calling unit's declaration is the same contract"
    (DeclaredNullability.resolve ~local:(Some mine) [mine; theirs])
    (DeclaredNullability.resolve ~local:(Some mine) [theirs])


let order_does_not_matter _ =
  let rec permutations = function
    | [] ->
        [[]]
    | rows ->
        List.concat_mapi rows ~f:(fun i row ->
            List.filteri rows ~f:(fun j _ -> not (Int.equal i j))
            |> permutations
            |> List.map ~f:(List.cons row) )
  in
  let declarations =
    [ (unit "unit_a", decl ~ret:nullable [nonnull])
    ; (unit "unit_b", decl [nullable; nonnull])
    ; (unit "unit_c", decl ~ret:nonnull [none; none; nullable])
    ; (unit "unit_d", decl [nonnull]) ]
  in
  List.iter (unit "unit_silent" :: List.map declarations ~f:fst) ~f:(fun caller ->
      let results =
        List.map (permutations declarations) ~f:(resolve ~caller)
        |> List.dedup_and_sort ~compare:(fun d1 d2 ->
            String.compare (F.asprintf "%a" pp d1) (F.asprintf "%a" pp d2) )
      in
      assert_equal ~msg:"one answer for every order" ~printer:Int.to_string 1 (List.length results) )


let stored_text _ =
  let d = decl ~ret:nullable [nonnull; none; both] in
  ( match DeclaredNullability.SQLite.serialize d with
  | TEXT text ->
      assert_equal ~msg:"one character per formal, then the result" ~cmp:String.equal ~printer:Fn.id
        "n-b:q" text
  | _ ->
      assert_failure "stored as text" ) ;
  assert_decl ~msg:"round trip" d
    (DeclaredNullability.SQLite.deserialize (DeclaredNullability.SQLite.serialize d))


let recorded_procedures _ =
  assert_bool "C functions" (DeclaredNullability.records (Procname.from_string_c_fun "f")) ;
  assert_bool "not Java methods"
    (not
       (DeclaredNullability.records
          (Procname.make_java ~class_name:(Typ.Name.Java.from_string "A") ~return_type:None
             ~method_name:"m" ~parameters:[] ~kind:Procname.Java.Non_Static ) ) )


let tests =
  "declared_nullability"
  >::: [ "of_attributes" >:: of_attributes
       ; "local_contract_wins" >:: local_contract_wins
       ; "union_where_the_calling_unit_says_nothing" >:: union_where_the_calling_unit_says_nothing
       ; "contradictions_elsewhere_are_nullable" >:: contradictions_elsewhere_are_nullable
       ; "declarations_of_different_arity" >:: declarations_of_different_arity
       ; "the_local_declaration_need_not_be_listed" >:: the_local_declaration_need_not_be_listed
       ; "order_does_not_matter" >:: order_does_not_matter
       ; "stored_text" >:: stored_text
       ; "recorded_procedures" >:: recorded_procedures ]
