(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module C = SummaryExportCommon
module S = Jsonsummary_j
module T = BufferOverrunSummaryExport.Testing
module PO = BufferOverrunProofObligations
module Bound = Bounds.Bound
module ItvPure = Itv.ItvPure

let proc = Procname.from_string_c_fun "f"

let pvar name = Pvar.mk (Mangled.from_string name) proc

(* the integer widths of an LP64 C target *)
let c_widths : IntegerWidths.t =
  {char_width= 8; short_width= 16; int_width= 32; long_width= 64; longlong_width= 64}


(** [f(int x, int* p, int n)] *)
let ctx : C.ctx =
  { tenv= None
  ; formals=
      [ (Mangled.from_string "x", StdTyp.int)
      ; (Mangled.from_string "p", Typ.mk_ptr StdTyp.int)
      ; (Mangled.from_string "n", StdTyp.int) ]
  ; ret_type= StdTyp.int
  ; global_type= (fun _ -> None)
  ; register_record= (fun name -> Typ.Name.to_string name) }


let path_of name = Symb.SymbolPath.of_pvar (pvar name)

let deref p = Symb.SymbolPath.deref ~deref_kind:Deref_CPointer p

let value name = Bound.of_normal_path Symb.Symbol.make_onevalue ~unsigned:false (path_of name)

let shown f =
  match f () with
  | s ->
      s
  | exception C.Unexportable what ->
      "omitted: " ^ what
  | exception C.Unexportable_procedure what ->
      "procedure unexported: " ^ what


let show ?(ctx = ctx) label b =
  F.printf "%-30s %s@\n" label (shown (fun () -> S.string_of_bound (T.bound ctx b)))


(** [g(struct s* q)] with [struct s {int len;}] in the type environment *)
let ctx_s : C.ctx =
  let s = Typ.CStruct (QualifiedCppName.of_qual_string "s") in
  let tenv = Tenv.create () in
  ignore (Tenv.mk_struct tenv ~fields:[Struct.mk_field (Fieldname.make s "len") StdTyp.int] s) ;
  {ctx with tenv= Some tenv; formals= [(Mangled.from_string "q", Typ.mk_ptr (Typ.mk_struct s))]}


(* the interval of an [Itv.t], which is never bottom here *)
let pure (itv : Itv.t) : ItvPure.t = match itv with NonBottom p -> p | Bottom -> ItvPure.zero

let two = Option.value_exn (Ints.NonZeroInt.of_big_int (Z.of_int 2))

let%expect_test "bounds: constants, infinities, symbols as paths, linear forms, min/max, products" =
  let x = value "x" and n = value "n" in
  show "-oo" Bound.minf ;
  show "+oo" Bound.pinf ;
  show "constant" (Bound.of_int (-3)) ;
  show "x" x ;
  show "offset of p (the formal)"
    (Bound.of_offset_path ~is_void:false Symb.Symbol.make_onevalue (path_of "p")) ;
  show "length of p (the formal)"
    (Bound.of_length_path ~is_void:false Symb.Symbol.make_onevalue (path_of "p")) ;
  show "2x + n + 3"
    (Bound.plus_l ~weak:false (Bound.mult_const_l two x)
       (Bound.plus_l ~weak:false n (Bound.of_int 3)) ) ;
  show "min(0, x)" (Bound.of_minmax_bound_min Bound.zero x) ;
  show "-min(2, x) + 1, a signed MinMax"
    (Bound.plus_l ~weak:false (Bound.neg (Bound.underapprox_min (Bound.of_int 2) x)) Bound.one) ;
  show "max(x, n)" (Bound.of_minmax_bound_max x n) ;
  show "1 + x * n" (Bound.mk_MultB (Z.one, x, n)) ;
  show "a local" (value "local") ;
  [%expect
    {|
    -oo                            {"minf":true}
    +oo                            {"pinf":true}
    constant                       {"int":"-3"}
    x                              {"value":{"root":{"formal":0},"steps":[{"deref":true}]}}
    offset of p (the formal)       {"offset":{"root":{"formal":1},"steps":[{"deref":true}]}}
    length of p (the formal)       {"length":{"root":{"formal":1},"steps":[{"deref":true}]}}
    2x + n + 3                     {"lin":{"k":"3","terms":[["1",{"value":{"root":{"formal":2},"steps":[{"deref":true}]}}],["2",{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}]]}}
    min(0, x)                      {"min":[{"int":"0"},{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}]}
    -min(2, x) + 1, a signed MinMax {"lin":{"k":"1","terms":[["-1",{"min":[{"int":"2"},{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}]}]]}}
    max(x, n)                      {"max":[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}},{"value":{"root":{"formal":2},"steps":[{"deref":true}]}}]}
    1 + x * n                      {"lin":{"k":"1","terms":[["1",{"mul":[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}},{"value":{"root":{"formal":2},"steps":[{"deref":true}]}}]}]]}}
    a local                        omitted: symbol
    |}]


let%expect_test "symbols with no core path are omitted (section 9.3)" =
  (* the ends of the values of *p, as Inferbo makes them when *p may stand for several elements *)
  let lb, ub =
    let itv = Itv.of_normal_path ~unsigned:false (deref (path_of "p")) in
    (Itv.ItvPure.lb (pure itv), Itv.ItvPure.ub (pure itv))
  in
  show "lower end of *p" lb ;
  show "upper end of *p" ub ;
  F.printf "the two ends are %s@\n" (if Bound.equal lb ub then "equal" else "distinct") ;
  (* strlen of *p: a location Inferbo models *)
  show "strlen of p"
    (Bound.of_normal_path Symb.Symbol.make_onevalue ~unsigned:false
       (Symb.SymbolPath.append_field (deref (path_of "p")) (BufferOverrunField.c_strlen ())) ) ;
  (* a real field next to it is a path, when the type environment resolves it (section 6.1) *)
  let len p =
    Bound.of_normal_path Symb.Symbol.make_onevalue ~unsigned:false
      (Symb.SymbolPath.append_field
         (deref (path_of p))
         (Fieldname.make (Typ.CStruct (QualifiedCppName.of_qual_string "s")) "len") )
  in
  show ~ctx:ctx_s "q->len" (len "q") ;
  show "p->len, p an int*" (len "p") ;
  [%expect
    {|
    lower end of *p                omitted: symbol
    upper end of *p                omitted: symbol
    the two ends are distinct
    strlen of p                    omitted: symbol
    q->len                         {"value":{"root":{"formal":0},"steps":[{"deref":true},{"field":"len"},{"deref":true}]}}
    p->len, p an int*              omitted: symbol
    |}]


let itv_of_ints lo hi = ItvPure.join (ItvPure.of_int lo) (ItvPure.of_int hi)

let x_pure = pure (Itv.of_normal_path ~unsigned:false (path_of "x"))

let condition label view =
  F.printf "%-24s %s@\n" label (shown (fun () -> S.string_of_bo_condition (T.condition ctx view)))


let%expect_test "conditions: every kind, operands kept apart" =
  condition "array access"
    (VArrayAccess
       { offset= ItvPure.of_int 1
       ; idx= x_pure
       ; size= ItvPure.of_int 8
       ; last_included= false
       ; void_ptr= false
       ; row= false } ) ;
  condition "array access, <= length"
    (VArrayAccess
       { offset= ItvPure.zero
       ; idx= ItvPure.of_int 2
       ; size= itv_of_ints 4 6
       ; last_included= true
       ; void_ptr= false
       ; row= false } ) ;
  (* the checker compares a length made non-negative ([ArrayAccessCondition.check]) *)
  condition "array access, length -5..6"
    (VArrayAccess
       { offset= ItvPure.zero
       ; idx= ItvPure.of_int 2
       ; size= itv_of_ints (-5) 6
       ; last_included= false
       ; void_ptr= false
       ; row= false } ) ;
  condition "array access, void *"
    (VArrayAccess
       { offset= ItvPure.zero
       ; idx= ItvPure.of_int 2
       ; size= ItvPure.of_int 4
       ; last_included= false
       ; void_ptr= true
       ; row= false } ) ;
  condition "array access, row index"
    (VArrayAccess
       { offset= ItvPure.zero
       ; idx= ItvPure.of_int 4
       ; size= ItvPure.of_int 4
       ; last_included= false
       ; void_ptr= false
       ; row= true } ) ;
  condition "alloc size" (VAllocSize {length= x_pure; can_be_zero= true}) ;
  condition "overflow, mult"
    (VBinaryOperation {binop= `Mult; typ= IInt; lhs= x_pure; rhs= ItvPure.of_int 3}) ;
  condition "overflow, minus"
    (VBinaryOperation {binop= `Minus; typ= IUChar; lhs= ItvPure.of_int 1; rhs= x_pure}) ;
  [%expect
    {|
    array access             {"array_access":{"index":[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}],"length":[{"int":"8"}],"offset":[{"int":"1"}]}}
    array access, <= length  {"array_access":{"index":[{"int":"2"}],"last_included":true,"length":[{"int":"4"},{"int":"6"}],"offset":[{"int":"0"}]}}
    array access, length -5..6 {"array_access":{"index":[{"int":"2"}],"length":[{"int":"0"},{"int":"6"}],"offset":[{"int":"0"}]}}
    array access, void *     omitted: void_ptr
    array access, row index  omitted: row
    alloc size               {"alloc_size":{"can_be_zero":true,"length":[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}]}}
    overflow, mult           {"integer_overflow":{"kind":"int","lhs":[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}],"op":"mul","rhs":[{"int":"3"}]}}
    overflow, minus          {"integer_overflow":{"kind":"unsigned char","lhs":[{"int":"1"}],"op":"sub","rhs":[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}]}}
    |}]


let%expect_test "guards: comparisons between pure intervals; anything else is an unknown guard" =
  let x = Itv.of_normal_path ~unsigned:false (path_of "x") in
  let local = Itv.of_normal_path ~unsigned:false (path_of "local") in
  let guard label elements =
    let comparisons, unknown = T.guard ctx elements in
    F.printf "%-28s %s unknown_guard=%b@\n" label
      (String.concat ~sep:" " (List.map comparisons ~f:S.string_of_comparison))
      unknown
  in
  guard "x < 10" [Some (Binop.Lt, x, Itv.of_int 10)] ;
  guard "x >= 0, then x < 10" [Some (Binop.Lt, x, Itv.of_int 10); Some (Binop.Ge, x, Itv.zero)] ;
  guard "a local" [Some (Binop.Lt, local, Itv.of_int 10)] ;
  guard "not recorded" [None] ;
  guard "x < 10 and not recorded" [Some (Binop.Lt, x, Itv.of_int 10); None] ;
  guard "none" [] ;
  [%expect
    {|
    x < 10                       ["lt",[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}],[{"int":"10"}]] unknown_guard=false
    x >= 0, then x < 10          ["ge",[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}],[{"int":"0"}]] ["lt",[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}],[{"int":"10"}]] unknown_guard=false
    a local                       unknown_guard=true
    not recorded                  unknown_guard=true
    x < 10 and not recorded      ["lt",[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}],[{"int":"10"}]] unknown_guard=true
    none                          unknown_guard=false
    |}]


let%expect_test "a section: obligations in canonical order, omissions counted, empty is absent" =
  let loc ?(file = "f.c") line =
    Location.{line; col= 2; file= SourceFile.create file; macro_file_opt= None; macro_line= -1}
  in
  let traces = BufferOverrunTrace.Set.bottom in
  let latest_prune = BufferOverrunDomain.LatestPrune.top in
  let conds =
    PO.ConditionSet.empty
    |> PO.ConditionSet.add_array_access (loc 7) ~offset:ItvPure.zero ~idx:x_pure
         ~size:(ItvPure.of_int 4) ~last_included:false ~idx_traces:traces ~arr_traces:traces
         ~latest_prune
    |> PO.ConditionSet.add_alloc_size (loc 3) ~can_be_zero:false ~length:x_pure traces latest_prune
    (* an obligation instantiated from a callee keeps the callee's location (section 9.2) *)
    |> PO.ConditionSet.add_alloc_size (loc ~file:"callee.c" 9) ~can_be_zero:true ~length:x_pure
         traces latest_prune
    |> PO.ConditionSet.add_alloc_size (loc 5) ~can_be_zero:false
         ~length:(pure (Itv.of_normal_path ~unsigned:false (path_of "local")))
         traces latest_prune
  in
  let section =
    BufferOverrunSummaryExport.export ctx (PO.ConditionSet.for_summary conds)
    |> Option.value_map ~default:"absent" ~f:S.string_of_bufferoverrun_section
  in
  F.printf "%s@\nempty: %s@\n" section
    ( BufferOverrunSummaryExport.export ctx (PO.ConditionSet.for_summary PO.ConditionSet.empty)
    |> Option.value_map ~default:"absent" ~f:S.string_of_bufferoverrun_section ) ;
  [%expect
    {|
    {"obligations":[{"condition":{"alloc_size":{"can_be_zero":true,"length":[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}]}},"location":{"col":2,"file":"callee.c","line":9}},{"condition":{"alloc_size":{"length":[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}]}},"location":{"col":2,"file":"f.c","line":3}},{"condition":{"array_access":{"index":[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}],"length":[{"int":"4"}],"offset":[{"int":"0"}]}},"location":{"col":2,"file":"f.c","line":7}}],"omitted":{"symbol":1}}
    empty: absent
    |}]


let%test_module "obligations through the export, with Inferbo's own state" =
  ( module struct
    module Dom = BufferOverrunDomain

    let loc ?(file = "f.c") line =
      Location.{line; col= 2; file= SourceFile.create file; macro_file_opt= None; macro_line= -1}


    let traces = BufferOverrunTrace.Set.bottom

    let x_val = Dom.Val.of_itv (Itv.of_normal_path ~unsigned:false (path_of "x"))

    let export ctx checked =
      BufferOverrunSummaryExport.export ctx (PO.ConditionSet.for_summary checked)
      |> Option.value_map ~default:"absent" ~f:S.string_of_bufferoverrun_section


    let%expect_test
        "guards from Inferbo's pruning: a comparison of pure intervals is written, one with a \
         pointer is an unknown guard" =
      (* a latest pruning, built as Inferbo builds one: prune pairs set on a memory *)
      let pruned (v, bop, lhs, rhs) =
        let oenv =
          BufferOverrunOndemandEnv.mk
            (Procdesc.from_proc_attributes
               (ProcAttributes.default (SourceFile.invalid __FILE__) proc) )
            (Tenv.create ()) c_widths
        in
        let pairs =
          Dom.PrunePairs.add
            (AbsLoc.Loc.of_pvar (pvar "pruned"))
            (Dom.PrunedVal.make v (Dom.PruningExp.make bop ~lhs ~rhs))
            Dom.PrunePairs.empty
        in
        Dom.Mem.init (fun _ -> None) oenv
        |> Dom.Mem.set_prune_pairs pairs |> Dom.Mem.get_latest_prune
      in
      (* a value that is 0 or the address of p: a pointer and an interval at once, which Inferbo does
         not compare as intervals ([Val.lift_cmp_itv]); its interval alone would give [0 < 0] *)
      let mixed =
        Dom.Val.join (Dom.Val.of_itv Itv.zero) (Dom.Val.of_loc (AbsLoc.Loc.of_pvar (pvar "p")))
      in
      let access line latest_prune =
        PO.ConditionSet.add_array_access (loc line) ~offset:ItvPure.zero ~idx:x_pure
          ~size:(ItvPure.of_int 4) ~last_included:false ~idx_traces:traces ~arr_traces:traces
          ~latest_prune
      in
      PO.ConditionSet.empty
      |> access 1 (pruned (x_val, Binop.Lt, x_val, Dom.Val.of_itv (Itv.of_int 10)))
      |> access 2 (pruned (x_val, Binop.Lt, mixed, Dom.Val.of_itv Itv.zero))
      |> export ctx |> F.printf "%s@\n" ;
      [%expect
        {| {"obligations":[{"condition":{"array_access":{"index":[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}],"length":[{"int":"4"}],"offset":[{"int":"0"}]}},"guard":[["lt",[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}],[{"int":"10"}]]],"location":{"col":2,"file":"f.c","line":1}},{"condition":{"array_access":{"index":[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}],"length":[{"int":"4"}],"offset":[{"int":"0"}]}},"location":{"col":2,"file":"f.c","line":2},"unknown_guard":true}]} |}]


    let%expect_test "an overflow with distinct operands of a non-commutative operator" =
      let n_pure = pure (Itv.of_normal_path ~unsigned:false (path_of "n")) in
      PO.ConditionSet.empty
      |> PO.ConditionSet.add_binary_operation c_widths (loc 4) proc (MinusA (Some IInt)) ~lhs:x_pure
           ~rhs:n_pure ~lhs_traces:traces ~rhs_traces:traces ~latest_prune:Dom.LatestPrune.top
      |> export ctx |> F.printf "%s@\n" ;
      [%expect
        {| {"obligations":[{"condition":{"integer_overflow":{"kind":"int","lhs":[{"value":{"root":{"formal":0},"steps":[{"deref":true}]}}],"op":"sub","rhs":[{"value":{"root":{"formal":2},"steps":[{"deref":true}]}}]}},"location":{"col":2,"file":"f.c","line":4}}]} |}]


    let%expect_test "an obligation instantiated from a callee keeps the callee's location" =
      (* callee g(int x) requires an allocation of x elements at callee.c:9; f(int x, int *p, int
         n) calls g(n) at f.c:20 *)
      let callee = Procname.from_string_c_fun "g" in
      let summary =
        PO.ConditionSet.empty
        |> PO.ConditionSet.add_alloc_size (loc ~file:"callee.c" 9) ~can_be_zero:false ~length:x_pure
             traces Dom.LatestPrune.top
        |> PO.ConditionSet.for_summary
      in
      let n = Bound.of_normal_path Symb.Symbol.make_onevalue ~unsigned:false (path_of "n") in
      let eval_sym_trace ~mode:_ =
        { Dom.eval_sym= (fun _ _ -> AbstractDomain.Types.NonBottom n)
        ; eval_locpath= (fun _ -> AbsLoc.PowLoc.unknown)
        ; eval_func_ptrs= (fun _ -> FuncPtr.Set.bottom)
        ; trace_of_sym= (fun _ -> traces) }
      in
      PO.ConditionSet.subst summary eval_sym_trace callee (loc 20) Dom.LatestPrune.top
      |> export ctx |> F.printf "%s@\n" ;
      [%expect
        {| {"obligations":[{"condition":{"alloc_size":{"length":[{"value":{"root":{"formal":2},"steps":[{"deref":true}]}}]}},"location":{"col":2,"file":"callee.c","line":9}}]} |}]
  end )


(* the comparisons of guards; no wildcard: a new operator does not compile until it is listed *)
let next_binop : Binop.t -> Binop.t option = function
  | PlusA _ ->
      Some PlusPI
  | PlusPI ->
      Some (MinusA None)
  | MinusA _ ->
      Some MinusPI
  | MinusPI ->
      Some MinusPP
  | MinusPP ->
      Some (Mult None)
  | Mult _ ->
      Some DivI
  | DivI ->
      Some DivF
  | DivF ->
      Some Mod
  | Mod ->
      Some Shiftlt
  | Shiftlt ->
      Some Shiftrt
  | Shiftrt ->
      Some Lt
  | Lt ->
      Some Gt
  | Gt ->
      Some Le
  | Le ->
      Some Ge
  | Ge ->
      Some Eq
  | Eq ->
      Some Ne
  | Ne ->
      Some BAnd
  | BAnd ->
      Some BXor
  | BXor ->
      Some BOr
  | BOr ->
      Some LAnd
  | LAnd ->
      Some LOr
  | LOr ->
      None


let%expect_test "bo_cmp: the comparison operators, every other one an unknown guard" =
  let rec all op = op :: Option.value_map (next_binop op) ~default:[] ~f:all in
  List.iter (all (PlusA None)) ~f:(fun op ->
      F.printf "%-8s %s@\n" (Binop.str Pp.text op)
        (Option.value_map (T.bo_cmp op) ~default:"(unknown guard)" ~f:S.string_of_bo_cmp) ) ;
  [%expect
    {|
    +        (unknown guard)
    +        (unknown guard)
    -        (unknown guard)
    -        (unknown guard)
    -        (unknown guard)
    *        (unknown guard)
    /        (unknown guard)
    /.       (unknown guard)
    %        (unknown guard)
    <<       (unknown guard)
    >>       (unknown guard)
    <        "lt"
    >        "gt"
    <=       "le"
    >=       "ge"
    ==       "eq"
    !=       "ne"
    &        (unknown guard)
    ^        (unknown guard)
    |        (unknown guard)
    &&       (unknown guard)
    ||       (unknown guard)
    |}]
