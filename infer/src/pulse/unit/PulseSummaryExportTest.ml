(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module AbstractValue = PulseAbstractValue
module Access = PulseAccess
module Atom = PulseFormulaAtom
module Term = PulseFormulaTerm
module Invalidation = PulseInvalidation
module Attribute = PulseAttribute
module T = PulseSummaryExport.Testing
module C = Absint.SummaryExportCommon
module S = ATDGenerated.Jsonsummary_j

(* every test runs in a throwaway context: the values it creates leave Pulse's fresh-value counters
   as they were, so other test modules of this library see the same value names *)
let isolated f = AbstractValue.throwaway_context f

let formal i = {C.empty_root with formal= Some i}

let return = {C.empty_root with return= true}

let struct_name name = Typ.CStruct (QualifiedCppName.of_qual_string name)

let field ?(record = "s") name = Access.FieldAccess (Fieldname.make (struct_name record) name)

(** [f(struct s *p)] where [struct s {struct s *next; int data; int f; int g;}],
    [struct u {int i; double d;}] and [struct v {int *ptr;}]; [formal_type] is the type of [p] *)
let ctx ?(formal_type = Typ.mk_ptr (Typ.mk_struct (struct_name "s"))) ?formals () : C.ctx =
  let tenv = Tenv.create () in
  let mk name fields =
    ignore
      (Tenv.mk_struct tenv
         ~fields:
           (List.map fields ~f:(fun (f, t) ->
                Struct.mk_field (Fieldname.make (struct_name name) f) t ) )
         (struct_name name) )
  in
  mk "s"
    [ ("next", Typ.mk_ptr (Typ.mk_struct (struct_name "s")))
    ; ("data", StdTyp.int)
    ; ("f", StdTyp.int)
    ; ("g", StdTyp.int) ] ;
  mk "u" [("i", StdTyp.int); ("d", Typ.mk (Tfloat FDouble))] ;
  mk "v" [("ptr", Typ.mk_ptr StdTyp.int)] ;
  mk "a" [("f", Typ.mk (Tfloat FDouble))] ;
  mk "b" [("f", StdTyp.int)] ;
  { C.tenv= Some tenv
  ; formals= Option.value formals ~default:[(Mangled.from_string "p", formal_type)]
  ; ret_type= Typ.mk_ptr StdTyp.int
  ; global_type= (fun _ -> None)
  ; register_record= Typ.Name.to_string }


let index v = Access.ArrayAccess (StdTyp.int, v)

let var v = Term.Var v

(** fresh values for [names], created in that order: the raw ids follow the creation order *)
let fresh names = List.map names ~f:(fun n -> (n, AbstractValue.mk_fresh ()))

let lookup vs n = List.Assoc.find_exn vs ~equal:String.equal n

let numbering ?(roots = []) ?(pre_edges = []) ?(post_edges = []) ?(atoms = []) ?(kinds = [])
    ?(consts = []) ?(decorations = []) ?(values = []) () =
  T.numbering (ctx ()) ~roots ~pre_edges ~post_edges ~atoms ~kinds ~consts ~decorations ~values


let same (l1, b1) (l2, b2) = List.equal String.equal l1 l2 && Bool.equal b1 b2

let print (lines, analysis_order) =
  List.iter lines ~f:(F.printf "%s@\n") ;
  F.printf "analysis_order: %b@\n" analysis_order


(** the output under every creation order given, each also with every edge list reversed: they must
    all be byte-identical *)
let canonical_under orders build =
  let outputs =
    List.concat_map orders ~f:(fun order ->
        [isolated (fun () -> build ~order ~rev:false); isolated (fun () -> build ~order ~rev:true)] )
  in
  let first = List.hd_exn outputs in
  F.printf "identical under %d raw orders: %b@\n" (List.length outputs)
    (List.for_all outputs ~f:(same first)) ;
  print first


let maybe_rev ~rev l = if rev then List.rev l else l

let%test_module "canonical value numbering (section 12.3)" =
  ( module struct
    let%expect_test "numbers come from the structure, not from the raw ids" =
      canonical_under
        [ ["p"; "s"; "n"; "d"; "d2"; "u1"; "u2"]
        ; ["u2"; "u1"; "d2"; "d"; "n"; "s"; "p"]
        ; ["u2"; "d"; "p"; "u1"; "n"; "d2"; "s"] ]
        (fun ~order ~rev ->
          let v = lookup (fresh order) in
          numbering
            ~roots:[(formal 0, v "p", `Pre)]
            ~pre_edges:
              (maybe_rev ~rev
                 [ (v "p", Access.Dereference, v "s")
                 ; (v "s", field "next", v "n")
                 ; (v "s", field "data", v "d") ] )
            ~post_edges:
              (maybe_rev ~rev [(v "p", Access.Dereference, v "s"); (v "s", field "data", v "d2")])
            ~atoms:
              [ Atom.LessThan (var (v "u1"), var (v "u2"))
              ; Atom.LessThan (var (v "u2"), var (v "d"))
              ; Atom.NotEqual (var (v "d2"), var (v "u1")) ]
            ~values:[v "u1"; v "u2"]
            () ) ;
      [%expect
        {|
        identical under 6 raw orders: true
        value 1 pre {"root":{"formal":0}}
        value 2 pre {"root":{"formal":0},"steps":[{"deref":true}]}
        value 3 pre {"root":{"formal":0},"steps":[{"deref":true},{"field":"data"}]}
        value 4 pre {"root":{"formal":0},"steps":[{"deref":true},{"field":"next"}]}
        value 5 post {"root":{"formal":0},"steps":[{"deref":true},{"field":"data"}]}
        value 6 internal
        value 7 internal
        atom {"lt":[{"v":6},{"v":3}]}
        atom {"lt":[{"v":7},{"v":6}]}
        atom {"ne":[{"int":"0"},{"lin":{"terms":[["-1",{"v":7}],["1",{"v":5}]]}}]}
        post 1 {"deref":true} 2
        post 2 {"field":"data"} 5
        pre 1 {"deref":true} 2
        pre 2 {"field":"data"} 3
        pre 2 {"field":"next"} 4
        analysis_order: false
        |}]


    let%expect_test
        "tied index edges with crossed aliases: the path of a value is the least among all \
         equal-depth candidates, not the first one visited" =
      (* a[i] -> s1, a[j] -> s2; s1.f -> x, s1.g -> y, s2.f -> y, s2.g -> x; x < 5. Before, reversing
         only the two index edges moved the atom from one of x, y to the other. *)
      canonical_under
        [["p"; "a"; "i"; "j"; "s1"; "s2"; "x"; "y"]; ["y"; "x"; "s2"; "s1"; "j"; "i"; "a"; "p"]]
        (fun ~order ~rev ->
          let v = lookup (fresh order) in
          numbering
            ~roots:[(formal 0, v "p", `Pre)]
            ~pre_edges:
              ( [(v "p", Access.Dereference, v "a")]
              @ maybe_rev ~rev [(v "a", index (v "i"), v "s1"); (v "a", index (v "j"), v "s2")]
              @ maybe_rev ~rev
                  [ (v "s1", field "f", v "x")
                  ; (v "s1", field "g", v "y")
                  ; (v "s2", field "f", v "y")
                  ; (v "s2", field "g", v "x") ] )
            ~atoms:[Atom.LessThan (var (v "x"), Term.Const (Q.of_int 5))]
            ~values:[v "i"; v "j"]
            () ) ;
      [%expect
        {|
        identical under 4 raw orders: true
        value 1 pre {"root":{"formal":0}}
        value 2 pre {"root":{"formal":0},"steps":[{"deref":true}]}
        value 3 pre {"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":7}}]}
        value 4 pre {"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":8}}]}
        value 5 pre {"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":7}},{"field":"f"}]}
        value 6 pre {"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":7}},{"field":"g"}]}
        value 7 internal
        value 8 internal
        atom {"lt":[{"v":5},{"int":"5"}]}
        pre 1 {"deref":true} 2
        pre 2 {"index":{"v":7}} 3
        pre 2 {"index":{"v":8}} 4
        pre 3 {"field":"f"} 5
        pre 3 {"field":"g"} 6
        pre 4 {"field":"f"} 6
        pre 4 {"field":"g"} 5
        analysis_order: false
        |}]


    let%expect_test "a decorated value under a[i] and a[j]: the decoration decides" =
      canonical_under
        [["p"; "a"; "i"; "j"; "x"; "y"]; ["y"; "x"; "j"; "i"; "a"; "p"]]
        (fun ~order ~rev ->
          let v = lookup (fresh order) in
          numbering
            ~roots:[(formal 0, v "p", `Pre)]
            ~pre_edges:
              ( [(v "p", Access.Dereference, v "a")]
              @ maybe_rev ~rev [(v "a", index (v "i"), v "x"); (v "a", index (v "j"), v "y")] )
            ~decorations:[(v "x", {|{"allocated":"malloc"}|})]
            ~values:[v "i"; v "j"]
            () ) ;
      [%expect
        {|
        identical under 4 raw orders: true
        value 1 pre {"root":{"formal":0}}
        value 2 pre {"root":{"formal":0},"steps":[{"deref":true}]}
        value 3 pre {"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":5}}]}
        value 4 pre {"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":6}}]} [{"allocated":"malloc"}]
        value 5 internal
        value 6 internal
        pre 1 {"deref":true} 2
        pre 2 {"index":{"v":5}} 3
        pre 2 {"index":{"v":6}} 4
        analysis_order: false
        |}]


    let%expect_test "the issue names one of two interchangeable values: it keeps one id" =
      canonical_under
        [["u1"; "u2"]; ["u2"; "u1"]]
        (fun ~order ~rev:_ ->
          let v = lookup (fresh order) in
          numbering
            ~atoms:
              [ Atom.NotEqual (var (v "u1"), Term.Const Q.zero)
              ; Atom.NotEqual (var (v "u2"), Term.Const Q.zero) ]
            ~decorations:[(v "u1", "issue")]
            ~values:[v "u1"; v "u2"]
            () ) ;
      [%expect
        {|
        identical under 4 raw orders: true
        value 1 internal
        value 2 internal [issue]
        atom {"ne":[{"int":"0"},{"v":1}]}
        atom {"ne":[{"int":"0"},{"v":2}]}
        analysis_order: false
        |}]


    let%expect_test "non-isomorphic components of one class are ordered by their keys" =
      (* every value has two <> neighbours: a 6-cycle and two triangles that refinement cannot tell
         apart; the components' keys can *)
      let names =
        List.map ["c1"; "c2"; "c3"; "c4"; "c5"; "c6"; "a1"; "a2"; "a3"; "b1"; "b2"; "b3"] ~f:Fn.id
      in
      canonical_under
        [names; List.rev names]
        (fun ~order ~rev ->
          let v = lookup (fresh order) in
          let ring l =
            List.mapi l ~f:(fun i x ->
                Atom.NotEqual (var (v x), var (v (List.nth_exn l ((i + 1) mod List.length l)))) )
          in
          numbering
            ~atoms:
              (maybe_rev ~rev
                 ( ring ["c1"; "c2"; "c3"; "c4"; "c5"; "c6"]
                 @ ring ["a1"; "a2"; "a3"]
                 @ ring ["b1"; "b2"; "b3"] ) )
            ~values:(List.map names ~f:v) () ) ;
      [%expect
        {|
        identical under 4 raw orders: true
        value 1 internal
        value 2 internal
        value 3 internal
        value 4 internal
        value 5 internal
        value 6 internal
        value 7 internal
        value 8 internal
        value 9 internal
        value 10 internal
        value 11 internal
        value 12 internal
        atom {"ne":[{"int":"0"},{"lin":{"terms":[["-1",{"v":12}],["1",{"v":10}]]}}]}
        atom {"ne":[{"int":"0"},{"lin":{"terms":[["-1",{"v":12}],["1",{"v":11}]]}}]}
        atom {"ne":[{"int":"0"},{"lin":{"terms":[["-1",{"v":2}],["1",{"v":1}]]}}]}
        atom {"ne":[{"int":"0"},{"lin":{"terms":[["-1",{"v":3}],["1",{"v":1}]]}}]}
        atom {"ne":[{"int":"0"},{"lin":{"terms":[["-1",{"v":3}],["1",{"v":2}]]}}]}
        atom {"ne":[{"int":"0"},{"lin":{"terms":[["-1",{"v":5}],["1",{"v":4}]]}}]}
        atom {"ne":[{"int":"0"},{"lin":{"terms":[["-1",{"v":6}],["1",{"v":4}]]}}]}
        atom {"ne":[{"int":"0"},{"lin":{"terms":[["-1",{"v":6}],["1",{"v":5}]]}}]}
        atom {"ne":[{"int":"0"},{"lin":{"terms":[["-1",{"v":8}],["1",{"v":10}]]}}]}
        atom {"ne":[{"int":"0"},{"lin":{"terms":[["-1",{"v":8}],["1",{"v":7}]]}}]}
        atom {"ne":[{"int":"0"},{"lin":{"terms":[["-1",{"v":9}],["1",{"v":11}]]}}]}
        atom {"ne":[{"int":"0"},{"lin":{"terms":[["-1",{"v":9}],["1",{"v":7}]]}}]}
        analysis_order: false
        |}]


    let%expect_test "an integer-kind fact, a constant and a post-only root" =
      canonical_under
        [["p"; "r"; "m"; "u"; "c"]; ["c"; "u"; "m"; "r"; "p"]]
        (fun ~order ~rev:_ ->
          let v = lookup (fresh order) in
          numbering
            ~roots:[(formal 0, v "p", `Pre); (return, v "r", `Post)]
            ~post_edges:[(v "r", Access.Dereference, v "m")]
            ~atoms:[Atom.LessThan (var (v "u"), var (v "c"))]
            ~kinds:[(var (v "u"), Typ.IUChar)]
            ~consts:[(v "c", Q.of_int 5)]
            ~decorations:[(v "m", {|{"allocated":"malloc"}|})]
            ~values:[v "u"]
            () ) ;
      [%expect
        {|
        identical under 4 raw orders: true
        value 1 pre {"root":{"formal":0}}
        value 2 post {"root":{"return":true}}
        value 3 post {"root":{"return":true},"steps":[{"deref":true}]} [{"allocated":"malloc"}]
        value 4 internal
        atom {"lt":[{"v":4},{"int":"5"}]}
        kind {"v":4} "unsigned char"
        post 2 {"deref":true} 3
        analysis_order: false
        |}]


    (** [n] values with [x <> y] for every ordered pair: each interchangeable with every other one,
        so individualization-refinement visits [n!] leaves *)
    let clique n =
      isolated (fun () ->
          let vs = List.init n ~f:(fun _ -> AbstractValue.mk_fresh ()) in
          let atoms =
            List.concat_map vs ~f:(fun x ->
                List.filter_map vs ~f:(fun y ->
                    if AbstractValue.equal x y then None else Some (Atom.NotEqual (var x, var y)) ) )
          in
          numbering ~atoms ~values:vs () )


    let%expect_test
        "tie budget: 6! = 720 leaves are canonized, 7! fall back to the analysis's order" =
      F.printf "6 values: analysis_order %b@\n" (snd (clique 6)) ;
      F.printf "7 values: analysis_order %b@\n" (snd (clique 7)) ;
      [%expect
        {|
        6 values: analysis_order false
        7 values: analysis_order true
        |}]
  end )


let ( let* ) r f =
  match (r : _ PulseSatUnsat.t) with Sat (phi, _) -> f phi | Unsat _ -> PulseFormula.ttrue


let operand v = PulseFormula.AbstractValueOperand v

let int_operand n = PulseFormula.ConstOperand (Cint (IntLit.of_int n))

let%test_module "the disjunct as the export writes it, under every raw order (section 12.3)" =
  ( module struct
    (* the whole exported disjunct under each creation order, each with every edge list reversed *)
    let exported_under orders build =
      let outputs =
        List.concat_map orders ~f:(fun order ->
            [ isolated (fun () -> S.string_of_disjunct (build ~order ~rev:false))
            ; isolated (fun () -> S.string_of_disjunct (build ~order ~rev:true)) ] )
      in
      let first = List.hd_exn outputs in
      F.printf "identical under %d raw orders: %b@\n%s@\n" (List.length outputs)
        (List.for_all outputs ~f:(String.equal first))
        first


    let%expect_test
        "integrality: a cell read as an int through a[i].i and as a double through a[j].d is not \
         an integer, so an internal value equal to twice its contents is rational; internal value \
         equal to twice its contents is not rational" =
      (* f(struct u *p): p[i].i and p[j].d alias one cell c; w = 2c *)
      exported_under
        [ ["slot"; "a"; "i"; "j"; "e1"; "e2"; "f1"; "f2"; "c"; "w"]
        ; ["w"; "c"; "f2"; "f1"; "e2"; "e1"; "j"; "i"; "a"; "slot"] ]
        (fun ~order ~rev ->
          let v = lookup (fresh order) in
          let formula =
            let* phi =
              PulseFormula.and_equal_binop (v "w") (Mult None) (int_operand 2)
                (operand (v "c"))
                PulseFormula.ttrue
            in
            phi
          in
          T.disjunct
            (ctx ~formal_type:(Typ.mk_ptr (Typ.mk_struct (struct_name "u"))) ())
            ~roots:[(formal 0, v "slot", `Pre)]
            ~pre_edges:
              ( [(v "slot", Access.Dereference, v "a")]
              @ maybe_rev ~rev [(v "a", index (v "i"), v "e1"); (v "a", index (v "j"), v "e2")]
              @ [ (v "e1", field ~record:"u" "i", v "f1")
                ; (v "e2", field ~record:"u" "d", v "f2")
                ; (v "f1", Access.Dereference, v "c")
                ; (v "f2", Access.Dereference, v "c") ] )
            ~post_edges:[] ~formula ~post_attrs:[] ~named_by_issue:[] ) ;
      [%expect
        {|
        identical under 4 raw orders: true
        {"kind":{"ok":true},"path_condition":{"atoms":[{"eq":[{"int":"0"},{"lin":{"terms":[["-1",{"v":8}],["2",{"v":7}]]}}]}]},"values":[{"id":1,"path":{"root":{"formal":0}},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},2]],"type":{"desc":{"ptr":{"desc":{"ptr":{"desc":{"record":"struct u"}}}}}}},{"id":2,"nullness":"excluded","path":{"root":{"formal":0},"steps":[{"deref":true}]},"post_unknown":[{"index":{"v":10}},{"index":{"v":9}}],"pre_edges":[[{"index":{"v":10}},4],[{"index":{"v":9}},3]],"type":{"desc":{"ptr":{"desc":{"record":"struct u"}}}}},{"id":3,"path":{"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":9}}]},"post_unknown":[{"field":"d"}],"pre_edges":[[{"field":"d"},5]],"type":{"desc":{"ptr":{"desc":{"record":"struct u"}}}}},{"id":4,"path":{"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":10}}]},"post_unknown":[{"field":"i"}],"pre_edges":[[{"field":"i"},6]],"type":{"desc":{"ptr":{"desc":{"record":"struct u"}}}}},{"id":5,"path":{"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":9}},{"field":"d"}]},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},7]],"type":{"desc":{"ptr":{"desc":{"float":"double"}}}}},{"id":6,"path":{"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":10}},{"field":"i"}]},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},7]],"type":{"desc":{"ptr":{"desc":{"int":"int"}}}}},{"id":7,"path":{"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":9}},{"field":"d"},{"deref":true}]},"type":{"desc":{"float":"double"}}},{"id":8,"rational":true},{"id":9},{"id":10}]}
        |}]


    let%expect_test
        "nullness: two pointers the file cannot tell apart, one non-null only by a fact the file \
         leaves out" =
      (* f(struct v *p): q1 = p[i].ptr, q2 = p[j].ptr; w = 1 /. q1 *)
      exported_under
        [ ["slot"; "a"; "i"; "j"; "e1"; "e2"; "f1"; "f2"; "q1"; "q2"; "w"]
        ; ["w"; "q2"; "q1"; "f2"; "f1"; "e2"; "e1"; "j"; "i"; "a"; "slot"] ]
        (fun ~order ~rev ->
          let v = lookup (fresh order) in
          let formula =
            let* phi =
              PulseFormula.and_equal_binop (v "w") DivF (int_operand 1)
                (operand (v "q1"))
                PulseFormula.ttrue
            in
            phi
          in
          T.disjunct
            (ctx ~formal_type:(Typ.mk_ptr (Typ.mk_struct (struct_name "v"))) ())
            ~roots:[(formal 0, v "slot", `Pre)]
            ~pre_edges:
              ( [(v "slot", Access.Dereference, v "a")]
              @ maybe_rev ~rev [(v "a", index (v "i"), v "e1"); (v "a", index (v "j"), v "e2")]
              @ maybe_rev ~rev
                  [ (v "e1", field ~record:"v" "ptr", v "f1")
                  ; (v "e2", field ~record:"v" "ptr", v "f2")
                  ; (v "f1", Access.Dereference, v "q1")
                  ; (v "f2", Access.Dereference, v "q2") ] )
            ~post_edges:[] ~formula ~post_attrs:[] ~named_by_issue:[] ) ;
      [%expect
        {|
        identical under 4 raw orders: true
        {"kind":{"ok":true},"omitted":{"float_division":1},"path_condition":{},"values":[{"id":1,"path":{"root":{"formal":0}},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},2]],"type":{"desc":{"ptr":{"desc":{"ptr":{"desc":{"record":"struct v"}}}}}}},{"id":2,"nullness":"excluded","path":{"root":{"formal":0},"steps":[{"deref":true}]},"post_unknown":[{"index":{"v":10}},{"index":{"v":11}}],"pre_edges":[[{"index":{"v":10}},3],[{"index":{"v":11}},4]],"type":{"desc":{"ptr":{"desc":{"record":"struct v"}}}}},{"id":3,"path":{"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":10}}]},"post_unknown":[{"field":"ptr"}],"pre_edges":[[{"field":"ptr"},5]],"type":{"desc":{"ptr":{"desc":{"record":"struct v"}}}}},{"id":4,"path":{"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":11}}]},"post_unknown":[{"field":"ptr"}],"pre_edges":[[{"field":"ptr"},6]],"type":{"desc":{"ptr":{"desc":{"record":"struct v"}}}}},{"id":5,"path":{"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":10}},{"field":"ptr"}]},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},7]],"type":{"desc":{"ptr":{"desc":{"ptr":{"desc":{"int":"int"}}}}}}},{"id":6,"path":{"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":11}},{"field":"ptr"}]},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},8]],"type":{"desc":{"ptr":{"desc":{"ptr":{"desc":{"int":"int"}}}}}}},{"id":7,"nullness":"excluded","path":{"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":10}},{"field":"ptr"},{"deref":true}]},"type":{"desc":{"ptr":{"desc":{"int":"int"}}}}},{"id":8,"nullness":"unconstrained","path":{"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":11}},{"field":"ptr"},{"deref":true}]},"type":{"desc":{"ptr":{"desc":{"int":"int"}}}}},{"id":9,"rational":true},{"id":10},{"id":11}]}
        |}]


    let%expect_test "integrality keeps field identity: b->f read through an a* types nothing" =
      (* f(struct b *p, struct a *q) with p == q; struct a {double f;}, struct b {int f;}; the cell
         is reached by b::f: through q (an a* ) it has no type, so it is an integer, and w = 2c is not
         rational. Typed through a::f by name, it would be int and double, so not an integer. *)
      exported_under
        [["s0"; "s1"; "v"; "fb"; "c"; "w"]; ["w"; "c"; "fb"; "v"; "s1"; "s0"]]
        (fun ~order ~rev ->
          let v = lookup (fresh order) in
          let formula =
            let* phi =
              PulseFormula.and_equal_binop (v "w") (Mult None) (int_operand 2)
                (operand (v "c"))
                PulseFormula.ttrue
            in
            phi
          in
          T.disjunct
            (ctx
               ~formals:
                 [ (Mangled.from_string "p", Typ.mk_ptr (Typ.mk_struct (struct_name "b")))
                 ; (Mangled.from_string "q", Typ.mk_ptr (Typ.mk_struct (struct_name "a"))) ]
               () )
            ~roots:[(formal 0, v "s0", `Pre); (formal 1, v "s1", `Pre)]
            ~pre_edges:
              ( maybe_rev ~rev
                  [(v "s0", Access.Dereference, v "v"); (v "s1", Access.Dereference, v "v")]
              @ [(v "v", field ~record:"b" "f", v "fb"); (v "fb", Access.Dereference, v "c")] )
            ~post_edges:[] ~formula ~post_attrs:[] ~named_by_issue:[] ) ;
      [%expect
        {|
        identical under 4 raw orders: true
        {"kind":{"ok":true},"path_condition":{"atoms":[{"eq":[{"int":"0"},{"lin":{"terms":[["-1",{"v":6}],["2",{"v":5}]]}}]}]},"values":[{"id":1,"path":{"root":{"formal":0}},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},3]],"type":{"desc":{"ptr":{"desc":{"ptr":{"desc":{"record":"struct b"}}}}}}},{"id":2,"path":{"root":{"formal":1}},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},3]],"type":{"desc":{"ptr":{"desc":{"ptr":{"desc":{"record":"struct a"}}}}}}},{"id":3,"nullness":"excluded","path":{"root":{"formal":0},"steps":[{"deref":true}]},"post_unknown":[{"field":"f"}],"pre_edges":[[{"field":"f"},4]],"type":{"desc":{"ptr":{"desc":{"record":"struct b"}}}}},{"id":4,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"f"}]},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},5]],"type":{"desc":{"ptr":{"desc":{"int":"int"}}}}},{"id":5,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"f"},{"deref":true}]},"type":{"desc":{"int":"int"}}},{"id":6,"rational":true}]}
        |}]


    let%expect_test "integrality: a path with no static type blocks the type-based seed" =
      (* f(int *p) and a global g with no type: both reach the cell c; w = 2c *)
      exported_under
        [["s0"; "sg"; "c"; "w"]; ["w"; "c"; "sg"; "s0"]]
        (fun ~order ~rev ->
          let v = lookup (fresh order) in
          let formula =
            let* phi =
              PulseFormula.and_equal_binop (v "w") (Mult None) (int_operand 2)
                (operand (v "c"))
                PulseFormula.ttrue
            in
            phi
          in
          T.disjunct
            (ctx ~formals:[(Mangled.from_string "p", Typ.mk_ptr StdTyp.int)] ())
            ~roots:[(formal 0, v "s0", `Pre); ({C.empty_root with global= Some "g"}, v "sg", `Pre)]
            ~pre_edges:
              (maybe_rev ~rev
                 [(v "s0", Access.Dereference, v "c"); (v "sg", Access.Dereference, v "c")] )
            ~post_edges:[] ~formula ~post_attrs:[] ~named_by_issue:[] ) ;
      [%expect
        {|
        identical under 4 raw orders: true
        {"kind":{"ok":true},"path_condition":{"atoms":[{"eq":[{"int":"0"},{"lin":{"terms":[["-1",{"v":4}],["2",{"v":3}]]}}]}]},"values":[{"id":1,"path":{"root":{"formal":0}},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},3]],"type":{"desc":{"ptr":{"desc":{"ptr":{"desc":{"int":"int"}}}}}}},{"id":2,"path":{"root":{"global":"g"}},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},3]]},{"id":3,"nullness":"unconstrained","path":{"root":{"formal":0},"steps":[{"deref":true}]},"type":{"desc":{"ptr":{"desc":{"int":"int"}}}}},{"id":4,"rational":true}]}
        |}]


    let%expect_test "a linear equality is written the same whichever variable Pulse solves it for" =
      (* f(struct s *p): x = p->f, y = p->g, z = x + y, z = 3: Pulse keeps x + y = 3 solved for the
         variable its raw ids pick *)
      exported_under
        [["slot"; "s"; "ff"; "fg"; "x"; "y"; "z"]; ["z"; "y"; "x"; "fg"; "ff"; "s"; "slot"]]
        (fun ~order ~rev ->
          let v = lookup (fresh order) in
          let formula =
            let* phi =
              PulseFormula.and_equal_binop (v "z") (PlusA None)
                (operand (v "x"))
                (operand (v "y"))
                PulseFormula.ttrue
            in
            let* phi = PulseFormula.and_equal (operand (v "z")) (int_operand 3) phi in
            phi
          in
          T.disjunct (ctx ())
            ~roots:[(formal 0, v "slot", `Pre)]
            ~pre_edges:
              ( [(v "slot", Access.Dereference, v "s")]
              @ maybe_rev ~rev
                  [ (v "s", field "f", v "ff")
                  ; (v "s", field "g", v "fg")
                  ; (v "ff", Access.Dereference, v "x")
                  ; (v "fg", Access.Dereference, v "y") ] )
            ~post_edges:[] ~formula ~post_attrs:[] ~named_by_issue:[] ) ;
      [%expect
        {|
        identical under 4 raw orders: true
        {"kind":{"ok":true},"path_condition":{"atoms":[{"eq":[{"int":"3"},{"lin":{"terms":[["1",{"v":5}],["1",{"v":6}]]}}]}]},"values":[{"id":1,"path":{"root":{"formal":0}},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},2]],"type":{"desc":{"ptr":{"desc":{"ptr":{"desc":{"record":"struct s"}}}}}}},{"id":2,"nullness":"excluded","path":{"root":{"formal":0},"steps":[{"deref":true}]},"post_unknown":[{"field":"f"},{"field":"g"}],"pre_edges":[[{"field":"f"},3],[{"field":"g"},4]],"type":{"desc":{"ptr":{"desc":{"record":"struct s"}}}}},{"id":3,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"f"}]},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},5]],"type":{"desc":{"ptr":{"desc":{"int":"int"}}}}},{"id":4,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"g"}]},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},6]],"type":{"desc":{"ptr":{"desc":{"int":"int"}}}}},{"id":5,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"f"},{"deref":true}]},"type":{"desc":{"int":"int"}}},{"id":6,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"g"},{"deref":true}]},"type":{"desc":{"int":"int"}}}]}
        |}]


    (* f(struct s *p) with x = p->f, y = p->g, z = p->data, built with [facts] *)
    let three_fields ~order ~rev facts =
      let v = lookup (fresh order) in
      T.disjunct (ctx ())
        ~roots:[(formal 0, v "slot", `Pre)]
        ~pre_edges:
          ( [(v "slot", Access.Dereference, v "s")]
          @ maybe_rev ~rev
              [ (v "s", field "f", v "ff")
              ; (v "s", field "g", v "fg")
              ; (v "s", field "data", v "fd")
              ; (v "ff", Access.Dereference, v "x")
              ; (v "fg", Access.Dereference, v "y")
              ; (v "fd", Access.Dereference, v "z") ] )
        ~post_edges:[] ~formula:(facts v) ~post_attrs:[] ~named_by_issue:[]


    let names = ["slot"; "s"; "ff"; "fg"; "fd"; "x"; "y"; "z"; "t1"; "t2"; "t3"]

    let%expect_test "a system of linear equalities is written the same whatever basis Pulse keeps" =
      (* x + y = 3 and y + z = 4: Pulse solves them for the variables its raw ids pick *)
      exported_under
        [names; List.rev names]
        (fun ~order ~rev ->
          three_fields ~order ~rev (fun v ->
              let* phi =
                PulseFormula.and_equal_binop (v "t1") (PlusA None)
                  (operand (v "x"))
                  (operand (v "y"))
                  PulseFormula.ttrue
              in
              let* phi = PulseFormula.and_equal (operand (v "t1")) (int_operand 3) phi in
              let* phi =
                PulseFormula.and_equal_binop (v "t2") (PlusA None)
                  (operand (v "y"))
                  (operand (v "z"))
                  phi
              in
              let* phi = PulseFormula.and_equal (operand (v "t2")) (int_operand 4) phi in
              phi ) ) ;
      [%expect
        {|
        identical under 4 raw orders: true
        {"kind":{"ok":true},"path_condition":{"atoms":[{"eq":[{"int":"3"},{"lin":{"terms":[["1",{"v":7}],["1",{"v":8}]]}}]},{"eq":[{"int":"4"},{"lin":{"terms":[["1",{"v":6}],["1",{"v":8}]]}}]}]},"values":[{"id":1,"path":{"root":{"formal":0}},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},2]],"type":{"desc":{"ptr":{"desc":{"ptr":{"desc":{"record":"struct s"}}}}}}},{"id":2,"nullness":"excluded","path":{"root":{"formal":0},"steps":[{"deref":true}]},"post_unknown":[{"field":"data"},{"field":"f"},{"field":"g"}],"pre_edges":[[{"field":"data"},3],[{"field":"f"},4],[{"field":"g"},5]],"type":{"desc":{"ptr":{"desc":{"record":"struct s"}}}}},{"id":3,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"data"}]},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},6]],"type":{"desc":{"ptr":{"desc":{"int":"int"}}}}},{"id":4,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"f"}]},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},7]],"type":{"desc":{"ptr":{"desc":{"int":"int"}}}}},{"id":5,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"g"}]},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},8]],"type":{"desc":{"ptr":{"desc":{"int":"int"}}}}},{"id":6,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"data"},{"deref":true}]},"type":{"desc":{"int":"int"}}},{"id":7,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"f"},{"deref":true}]},"type":{"desc":{"int":"int"}}},{"id":8,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"g"},{"deref":true}]},"type":{"desc":{"int":"int"}}}]}
        |}]


    let%expect_test
        "a system of three inequalities, kept by Pulse as a tableau, is written the same" =
      (* x + y <= 5, x - y <= 1, y + z <= 7: Pulse's simplex keeps them as rows over slack values *)
      exported_under
        [names; List.rev names]
        (fun ~order ~rev ->
          three_fields ~order ~rev (fun v ->
              let* phi =
                PulseFormula.and_equal_binop (v "t1") (PlusA None)
                  (operand (v "x"))
                  (operand (v "y"))
                  PulseFormula.ttrue
              in
              let* phi = PulseFormula.and_less_equal (operand (v "t1")) (int_operand 5) phi in
              let* phi =
                PulseFormula.and_equal_binop (v "t2") (MinusA None)
                  (operand (v "x"))
                  (operand (v "y"))
                  phi
              in
              let* phi = PulseFormula.and_less_equal (operand (v "t2")) (int_operand 1) phi in
              let* phi =
                PulseFormula.and_equal_binop (v "t3") (PlusA None)
                  (operand (v "y"))
                  (operand (v "z"))
                  phi
              in
              let* phi = PulseFormula.and_less_equal (operand (v "t3")) (int_operand 7) phi in
              phi ) ) ;
      [%expect
        {|
        identical under 4 raw orders: true
        {"kind":{"ok":true},"path_condition":{"atoms":[{"eq":[{"int":"-4"},{"lin":{"terms":[["-1",{"v":9}],["-2",{"v":8}],["1",{"v":10}]]}}]},{"eq":[{"int":"0"},{"lin":{"terms":[["-1",{"v":6}],["-1",{"v":8}],["1",{"v":14}]]}}]},{"eq":[{"int":"5"},{"lin":{"terms":[["1",{"v":12}],["1",{"v":9}],["2",{"v":8}]]}}]},{"eq":[{"int":"5"},{"lin":{"terms":[["1",{"v":13}],["1",{"v":9}]]}}]},{"eq":[{"int":"5"},{"lin":{"terms":[["1",{"v":7}],["1",{"v":8}],["1",{"v":9}]]}}]},{"eq":[{"int":"7"},{"lin":{"terms":[["1",{"v":11}],["1",{"v":6}],["1",{"v":8}]]}}]},{"le":[{"int":"0"},{"v":10}]},{"le":[{"int":"0"},{"v":11}]},{"le":[{"int":"0"},{"v":9}]},{"le":[{"v":12},{"int":"1"}]},{"le":[{"v":13},{"int":"5"}]},{"le":[{"v":14},{"int":"7"}]}]},"values":[{"id":1,"path":{"root":{"formal":0}},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},2]],"type":{"desc":{"ptr":{"desc":{"ptr":{"desc":{"record":"struct s"}}}}}}},{"id":2,"nullness":"excluded","path":{"root":{"formal":0},"steps":[{"deref":true}]},"post_unknown":[{"field":"data"},{"field":"f"},{"field":"g"}],"pre_edges":[[{"field":"data"},3],[{"field":"f"},4],[{"field":"g"},5]],"type":{"desc":{"ptr":{"desc":{"record":"struct s"}}}}},{"id":3,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"data"}]},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},6]],"type":{"desc":{"ptr":{"desc":{"int":"int"}}}}},{"id":4,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"f"}]},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},7]],"type":{"desc":{"ptr":{"desc":{"int":"int"}}}}},{"id":5,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"g"}]},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},8]],"type":{"desc":{"ptr":{"desc":{"int":"int"}}}}},{"id":6,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"data"},{"deref":true}]},"type":{"desc":{"int":"int"}}},{"id":7,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"f"},{"deref":true}]},"type":{"desc":{"int":"int"}}},{"id":8,"path":{"root":{"formal":0},"steps":[{"deref":true},{"field":"g"},{"deref":true}]},"type":{"desc":{"int":"int"}}},{"id":9},{"id":10},{"id":11},{"id":12},{"id":13},{"id":14}]}
        |}]


    let%expect_test "the reversed raw order reverses the raw orders, not the export" =
      (* what --summary-export-reverse-raw-order does: the export visits sets of values and lists of
         edges in the reverse order, and writes the same file *)
      isolated (fun () ->
          let a = AbstractValue.mk_fresh () in
          let b = AbstractValue.mk_fresh () in
          let c = AbstractValue.mk_fresh () in
          let name v =
            if AbstractValue.equal v a then "a" else if AbstractValue.equal v b then "b" else "c"
          in
          let show () =
            F.printf "values %s, edges %s@\n"
              (String.concat ~sep:" " (List.map ~f:name (T.raw_elements [b; c; a])))
              (String.concat ~sep:" " (T.raw_list ["e1"; "e2"; "e3"]))
          in
          show () ;
          T.with_raw_order_reversed show ) ;
      let export () =
        isolated (fun () ->
            S.string_of_disjunct
              (three_fields ~order:names ~rev:false (fun v ->
                   let* phi =
                     PulseFormula.and_equal_binop (v "t1") (PlusA None)
                       (operand (v "x"))
                       (operand (v "y"))
                       PulseFormula.ttrue
                   in
                   let* phi = PulseFormula.and_equal (operand (v "t1")) (int_operand 3) phi in
                   let* phi =
                     PulseFormula.and_equal_binop (v "t2") (PlusA None)
                       (operand (v "y"))
                       (operand (v "z"))
                       phi
                   in
                   let* phi = PulseFormula.and_equal (operand (v "t2")) (int_operand 4) phi in
                   phi ) ) )
      in
      F.printf "the export is the same in the reversed raw order: %b@\n"
        (String.equal (export ()) (T.with_raw_order_reversed export)) ;
      [%expect
        {|
        values a b c, edges e1 e2 e3
        values c b a, edges e3 e2 e1
        the export is the same in the reversed raw order: true
        |}]


    let%expect_test "pinned current behaviour: a disequality outside the systems" =
      (* x + y = 3 and x <> 0, with x = p->f and y = p->g. The system is written in reduced form;
         the disequality is written as Pulse keeps it, in the solved form its raw ids choose
         (section 12.3) *)
      isolated (fun () ->
          three_fields ~order:names ~rev:false (fun v ->
              let* phi =
                PulseFormula.and_equal_binop (v "t1") (PlusA None)
                  (operand (v "x"))
                  (operand (v "y"))
                  PulseFormula.ttrue
              in
              let* phi = PulseFormula.and_equal (operand (v "t1")) (int_operand 3) phi in
              let* phi =
                PulseFormula.prune_binop ~negated:false Ne (operand (v "x")) (int_operand 0) phi
              in
              phi ) )
      |> fun dj ->
      F.printf "%s@\n" (S.string_of_path_condition dj.ATDGenerated.Jsonsummary_t.path_condition) ;
      [%expect
        {| {"atoms":[{"eq":[{"int":"1"},{"or":[{"lt":[{"int":"0"},{"v":7}]},{"lt":[{"v":7},{"int":"0"}]}]}]},{"eq":[{"int":"3"},{"lin":{"terms":[["1",{"v":7}],["1",{"v":8}]]}}]},{"ne":[{"int":"3"},{"v":8}]}]} |}]


    let%expect_test "integrality is sound in either allocation order" =
      (* f(int a, int x) with x = a + c * b and y = a - b, b and y internal. With c = 1, b and y
         are integers (b = x - a); with c = 2 they need not be (b = (x - a) / 2). Which values the
         export proves integral follows Pulse's solved form (section 12.4); a value it does not
         flag rational must be an integer in every case. *)
      List.iter [1; 2] ~f:(fun c ->
          let results =
            List.map [false; true] ~f:(fun flip ->
                isolated (fun () ->
                    let s = AbstractValue.mk_fresh () in
                    let t = AbstractValue.mk_fresh () in
                    let v1 = AbstractValue.mk_fresh () in
                    let v2 = AbstractValue.mk_fresh () in
                    let v3 = AbstractValue.mk_fresh () in
                    let v4 = AbstractValue.mk_fresh () in
                    let a, b, x, y = if flip then (v1, v2, v3, v4) else (v3, v4, v1, v2) in
                    let unsat = ref false in
                    let conj phi atom =
                      match
                        PulseFormula.Formula.Normalizer.and_atom atom
                          (phi.PulseFormula.phi, RevList.empty)
                          ~add_term:false
                      with
                      | Sat (f, _) ->
                          {phi with PulseFormula.phi= f}
                      | Unsat _ ->
                          unsat := true ;
                          phi
                    in
                    let formula =
                      conj
                        (conj PulseFormula.ttrue
                           (Atom.Equal
                              (Term.Var x, Term.Add (Var a, Mult (Const (Q.of_int c), Var b))) ) )
                        (Atom.Equal (Term.Var y, Term.Add (Var a, Minus (Var b))))
                    in
                    let edges = [(s, Access.Dereference, a); (t, Access.Dereference, x)] in
                    let dj =
                      T.disjunct
                        (ctx
                           ~formals:
                             [ (Mangled.from_string "a", StdTyp.int)
                             ; (Mangled.from_string "x", StdTyp.int) ]
                           () )
                        ~roots:[(formal 0, s, `Pre); (formal 1, t, `Pre)]
                        ~pre_edges:edges ~post_edges:edges ~formula ~post_attrs:[]
                        ~named_by_issue:[]
                    in
                    (* the internal values are b and y: integers exactly when c = 1 *)
                    let internal =
                      List.filter dj.values ~f:(fun (value : ATDGenerated.Jsonsummary_t.value) ->
                          Option.is_none value.path )
                    in
                    ( !unsat
                    , List.length internal
                    , List.for_all internal ~f:(fun (value : ATDGenerated.Jsonsummary_t.value) ->
                          value.rational || Int.equal c 1 ) ) ) )
          in
          List.iter2_exn [false; true] results ~f:(fun flip (unsat, internal, sound) ->
              F.printf
                "x = a + %d * b, %s order: unsat %b, internal values %d, every one not flagged \
                 rational is an integer: %b@\n"
                c
                (if flip then "flipped" else "first")
                unsat internal sound ) ) ;
      [%expect
        {|
        x = a + 1 * b, first order: unsat false, internal values 2, every one not flagged rational is an integer: true
        x = a + 1 * b, flipped order: unsat false, internal values 2, every one not flagged rational is an integer: true
        x = a + 2 * b, first order: unsat false, internal values 2, every one not flagged rational is an integer: true
        x = a + 2 * b, flipped order: unsat false, internal values 2, every one not flagged rational is an integer: true
        |}]


    let%expect_test "attributes and the issue tell tied values apart" =
      (* f(struct s *p): p[i] and p[j]; the post allocates p[i]'s cell, the issue names p[j] *)
      let trace =
        PulseTrace.Immediate {location= Location.dummy; history= PulseValueHistory.epoch}
      in
      exported_under
        [["slot"; "a"; "i"; "j"; "x"; "y"]; ["y"; "x"; "j"; "i"; "a"; "slot"]]
        (fun ~order ~rev ->
          let v = lookup (fresh order) in
          T.disjunct (ctx ())
            ~roots:[(formal 0, v "slot", `Pre)]
            ~pre_edges:
              ( [(v "slot", Access.Dereference, v "a")]
              @ maybe_rev ~rev [(v "a", index (v "i"), v "x"); (v "a", index (v "j"), v "y")] )
            ~post_edges:[] ~formula:PulseFormula.ttrue
            ~post_attrs:[(v "x", Attribute.Allocated (CMalloc, trace))]
            ~named_by_issue:[v "j"] ) ;
      [%expect
        {|
        identical under 4 raw orders: true
        {"kind":{"ok":true},"path_condition":{},"values":[{"id":1,"path":{"root":{"formal":0}},"post_unknown":[{"deref":true}],"pre_edges":[[{"deref":true},2]],"type":{"desc":{"ptr":{"desc":{"ptr":{"desc":{"record":"struct s"}}}}}}},{"id":2,"nullness":"excluded","path":{"root":{"formal":0},"steps":[{"deref":true}]},"post_unknown":[{"index":{"v":5}},{"index":{"v":6}}],"pre_edges":[[{"index":{"v":5}},3],[{"index":{"v":6}},4]],"type":{"desc":{"ptr":{"desc":{"record":"struct s"}}}}},{"id":3,"path":{"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":5}}]},"post_attrs":[{"allocated":"malloc"}],"type":{"desc":{"ptr":{"desc":{"record":"struct s"}}}}},{"id":4,"path":{"root":{"formal":0},"steps":[{"deref":true},{"index":{"v":6}}]},"type":{"desc":{"ptr":{"desc":{"record":"struct s"}}}}},{"id":5},{"id":6}]}
        |}]
  end )


let%test_module "the export leaves Pulse's fresh-value counters as it found them" =
  ( module struct
    let counters () =
      isolated (fun () -> (AbstractValue.mk_fresh_restricted (), AbstractValue.mk_fresh ()))


    let moved f =
      let r1, f1 = counters () in
      (try ignore (f ()) with Exit -> ()) ;
      let r2, f2 = counters () in
      not (AbstractValue.equal r1 r2 && AbstractValue.equal f1 f2)


    let%expect_test "without_fresh_values restores them, also when its function raises" =
      isolated (fun () ->
          let make () = AbstractValue.mk_fresh () in
          let make_and_raise () =
            ignore (make ()) ;
            raise Exit
          in
          F.printf "control, a fresh value made directly: moved %b@\n" (moved make) ;
          F.printf "made without fresh values: moved %b@\n"
            (moved (fun () -> T.without_fresh_values make)) ;
          F.printf "made, then raised, without fresh values: moved %b@\n"
            (moved (fun () -> T.without_fresh_values make_and_raise)) ) ;
      [%expect
        {|
        control, a fresh value made directly: moved true
        made without fresh values: moved false
        made, then raised, without fresh values: moved false
        |}]


    let%expect_test "the nullness probe does not depend on where the counters are" =
      (* a1 = 1, 0 <= y, p * x + y <= 0 with a1 a restricted value; the last atom is added as it
         is, without the slack the solver would make for it, so that the probe makes one. The
         formula's values are made and the counters put back, as for a summary read from disk: the
         probe's slack collides with a1, or not, depending on how far the counters moved. *)
      let formula () =
        AbstractValue.throwaway_context (fun () ->
            let p = AbstractValue.mk_fresh () in
            let x = AbstractValue.mk_fresh () in
            let y = AbstractValue.mk_fresh () in
            let a1 = AbstractValue.mk_fresh_restricted () in
            let phi =
              let* phi = PulseFormula.and_equal (operand a1) (int_operand 1) PulseFormula.ttrue in
              let* phi = PulseFormula.and_less_equal (int_operand 0) (operand y) phi in
              match
                PulseFormula.Formula.Normalizer.and_atom
                  (Atom.LessEqual (Term.Add (Mult (Var p, Var x), Var y), Term.Const Q.zero))
                  (phi.PulseFormula.phi, RevList.empty)
                  ~add_term:false
              with
              | Sat (f, _) ->
                  {phi with PulseFormula.phi= f}
              | Unsat _ ->
                  phi
            in
            (phi, p) )
      in
      let answers probe =
        List.map [0; 20] ~f:(fun moved ->
            isolated (fun () ->
                let phi, p = formula () in
                for _ = 1 to moved do
                  ignore (AbstractValue.mk_fresh_restricted ())
                done ;
                probe phi p ) )
        |> List.map ~f:Bool.to_string |> String.concat ~sep:" "
      in
      let unseeded phi p =
        AbstractValue.throwaway_context (fun () ->
            match
              PulseFormula.prune_binop ~negated:false Eq (operand p)
                (ConstOperand (Cint IntLit.zero)) phi
            with
            | Unsat _ ->
                true
            | Sat _ ->
                false )
      in
      F.printf "control, the probe with the counters moved by 0 and 20: %s@\n" (answers unseeded) ;
      F.printf "the export's probe, the same: %s@\n" (answers T.formula_excludes_zero) ;
      [%expect
        {|
        control, the probe with the counters moved by 0 and 20: true false
        the export's probe, the same: false false
        |}]


    let%expect_test "the nullness probe runs without fresh values" =
      isolated (fun () ->
          let v = AbstractValue.mk_fresh () in
          let x = AbstractValue.mk_fresh () in
          let y = AbstractValue.mk_fresh () in
          let w = AbstractValue.mk_fresh () in
          let z = AbstractValue.mk_fresh () in
          (* v * x + y <= 0 *)
          let phi =
            let* phi =
              PulseFormula.and_equal_binop w (Mult None) (operand v) (operand x) PulseFormula.ttrue
            in
            let* phi = PulseFormula.and_equal_binop z (PlusA None) (operand w) (operand y) phi in
            let* phi = PulseFormula.and_less_equal (operand z) (int_operand 0) phi in
            phi
          in
          F.printf "moved %b@\n" (moved (fun () -> T.formula_excludes_zero phi v)) ) ;
      [%expect {| moved false |}]
  end )


let%test_module "omitted counts" =
  ( module struct
    let%expect_test "the counts are read once everything that counts into them is computed" =
      (* as the section counts a disjunct left out of the main summary and one left out of a
         specialization: both are counted however the two lists are built *)
      let result, counts =
        T.counting (fun omitted ->
            let specializations =
              C.Counts.add omitted "disjunct" ;
              ["specialization"]
            in
            let main =
              C.Counts.add omitted "disjunct" ;
              ["main"]
            in
            (main, specializations) )
      in
      F.printf "%s %s %s@\n"
        (String.concat (fst result))
        (String.concat (snd result))
        (S.string_of_counts counts) ;
      [%expect {| main specialization {"disjunct":2} |}]
  end )


let%test_module "every Pulse constructor the export maps" =
  ( module struct
    let loc = Location.none (SourceFile.create "f.c")

    (* a compiler-checked enumeration: [next] matches without a wildcard *)
    let invalidations : Invalidation.t list =
      [ CFree
      ; ComparedToNullInThisProcedure loc
      ; ConstantDereference IntLit.zero
      ; ConstantDereference (IntLit.of_int 8)
      ; CppDelete
      ; CppDeleteArray
      ; EndIterator
      ; FClose (Procname.from_string_c_fun "fclose")
      ; GoneOutOfScope (Pvar.mk_global (Mangled.from_string "g"), StdTyp.int)
      ; OptionalEmpty
      ; StdVector PushBack
      ; CppMap (FollyF14Value, Insert)
      ; HandedOverToStream (Procname.from_string_c_fun "fdopen")
      ; StdString PushBack
      ; StdContainer (Deque, PushBack)
      ; OutOfBounds Span
      ; OutOfBounds StringView
      ; CppDestructedInPlace ]


    (* no wildcard: a new invalidation does not compile until it is listed above *)
    let _listed : Invalidation.t -> unit = function
      | CFree
      | ComparedToNullInThisProcedure _
      | ConstantDereference _
      | CppDelete
      | CppDeleteArray
      | EndIterator
      | FClose _
      | GoneOutOfScope _
      | OptionalEmpty
      | StdVector _
      | CppMap _
      | HandedOverToStream _
      | StdString _
      | StdContainer _
      | OutOfBounds _
      | CppDestructedInPlace ->
          ()


    let%expect_test "invalidations" =
      List.iter invalidations ~f:(fun inv ->
          F.printf "%a -> %s@\n" Invalidation.pp inv (S.string_of_invalidation (T.invalidation inv)) ) ;
      [%expect
        {|
        CFree(was invalidated by call to `free()`) -> "freed"
        ComparedToNullInThisProcedure(f.c:-1) -> "null"
        ConstantDereference(is assigned to the null pointer) -> "null"
        ConstantDereference(is assigned to the constant 8) -> "constant_address"
        CppDelete(was invalidated by `delete`) -> "deleted"
        CppDelete(was invalidated by `delete[]`) -> "deleted_array"
        is pointed to by the `end()` iterator -> "end_iterator"
        FClose(was invalidated by call to `fclose()`) -> "closed"
        is the address of a stack variable `#GB<>$g` whose lifetime has ended -> "out_of_scope"
        is assigned an empty value -> "optional_empty"
        StdVector(was potentially invalidated by `std::vector::push_back`) -> "container_modified"
        CppMap(was potentially invalidated by `folly::F14ValueMap::insert`) -> "container_modified"
        HandedOverToStream(was handed over to the stream returned by `fdopen()`) -> "handed_over_to_stream"
        StdString(was potentially invalidated by `std::basic_string::push_back`) -> "container_modified"
        StdContainer(was invalidated by `std::deque::push_back`) -> "container_modified"
        lies outside the bounds of the view it was taken from -> "out_of_bounds"
        lies outside the bounds of the view it was taken from -> "out_of_bounds"
        was destroyed by an explicit destructor call -> "destructed_in_place"
        |}]


    let allocators : Attribute.allocator list =
      [ CMalloc
      ; CustomMalloc (Procname.from_string_c_fun "my_malloc")
      ; CRealloc
      ; CustomRealloc (Procname.from_string_c_fun "my_realloc")
      ; CppNew
      ; CppNewArray
      ; JavaResource (JavaClassName.make ~package:(Some "java.io") ~classname:"FileInputStream")
      ; CSharpResource (CSharpClassName.make ~namespace:(Some "System.IO") ~classname:"Stream")
      ; ObjCAlloc
      ; SwiftAlloc
      ; HackBuilderResource (HackClassName.make "Builder")
      ; Awaitable
      ; FileDescriptor (Procname.from_string_c_fun "open") ]


    let _listed : Attribute.allocator -> unit = function
      | CMalloc
      | CustomMalloc _
      | CRealloc
      | CustomRealloc _
      | CppNew
      | CppNewArray
      | JavaResource _
      | CSharpResource _
      | ObjCAlloc
      | SwiftAlloc
      | HackBuilderResource _
      | Awaitable
      | FileDescriptor _ ->
          ()


    let%expect_test "allocators: other languages' resources are not exported (section 6.7)" =
      List.iter allocators ~f:(fun a ->
          F.printf "%a -> %s@\n" Attribute.pp_allocator a
            (Option.value (T.allocator a) ~default:"(not exported)") ) ;
      [%expect
        {|
        malloc -> malloc
        my_malloc (custom malloc) -> custom_malloc
        realloc -> realloc
        my_realloc (custom realloc) -> custom_realloc
        new -> new
        new[] -> new_array
        java resource java.io.FileInputStream -> (not exported)
        csharp resource System.IO.Stream -> (not exported)
        alloc -> (not exported)
        alloc -> (not exported)
        hack builder Builder -> (not exported)
        awaitable -> (not exported)
        file descriptor -> file_descriptor
        |}]
  end )
