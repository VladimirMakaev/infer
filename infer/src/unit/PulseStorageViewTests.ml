(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2
module View = Pulselib.PulseStorageView
module Value = Pulselib.PulseAbstractValue
module History = Pulselib.PulseValueHistory
module Base = Pulselib.PulseBaseDomain
module Memory = Pulselib.PulseBaseMemory

let bytes n = View.Offset.of_int (Z.of_int n)

let scalar_typ = Typ.mk (Tint IInt)

let cell ?(offset = View.Offset.zero) ?(typ = scalar_typ) base width =
  {View.location= {base; byte_offset= offset}; width= View.Width.known (Z.of_int width); typ}


let contents v = (v, History.epoch)

let expect_value expected actual =
  assert_bool "a physical view was confused with a different or invalidated view"
    (Option.exists actual ~f:(fun (v, _) -> Value.equal v expected))


let expect_unknown actual =
  assert_bool "stale or incompatible view was reused" (Option.is_none actual)


let distinct x y = Value.equal x y

let cache_tests =
  "pulse_byte_storage_views"
  >::: [ ( "integer sizes use target bytes and unknown ABI sizes stay symbolic"
         >:: fun _ ->
         let widths =
           { IntegerWidths.char_width= 8
           ; short_width= 16
           ; int_width= 32
           ; long_width= 64
           ; longlong_width= 64 }
         in
         assert_bool "short access width was not two bytes"
           (Option.exists
              (View.Width.of_integer_type widths (Typ.mk (Tint IUShort)))
              ~f:(View.Width.equal (View.Width.known (Z.of_int 2))) ) ;
         expect_unknown
           (View.Width.of_integer_type widths (Typ.mk (Tptr (Typ.mk (Tint IInt), Pk_pointer)))) ;
         expect_unknown (View.Width.of_integer_type widths (Typ.mk (Tfloat FLongDouble))) )
       ; ( "element stride and access width are independent"
         >:: fun _ ->
         let base = Value.mk_fresh () in
         let word = Value.mk_fresh () in
         let byte = Value.mk_fresh () in
         let words = cell ~offset:(View.Offset.scale (Z.of_int 4) (bytes 1)) base 4 in
         let bytes = cell ~offset:(bytes 1) base 1 in
         let state = View.cache_read words (contents word) View.empty in
         let state = View.cache_read bytes (contents byte) state in
         expect_value word (View.find words state) ;
         expect_value byte (View.find bytes state) ;
         expect_unknown (View.find (cell ~offset:(View.Offset.of_int (Z.of_int 4)) base 1) state) )
       ; ( "same byte offset different widths do not share scalar values"
         >:: fun _ ->
         let base = Value.mk_fresh () in
         let word = Value.mk_fresh () in
         let state = View.cache_read (cell base 4) (contents word) View.empty in
         expect_value word (View.find (cell base 4) state) ;
         expect_unknown (View.find (cell base 1) state) )
       ; ( "same bytes with different scalar interpretations do not share values"
         >:: fun _ ->
         let base, signed, unsigned = (Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh ()) in
         let signed_key = cell base 4 in
         let unsigned_key = cell ~typ:(Typ.mk (Tint IUInt)) base 4 in
         let state =
           View.cache_read signed_key (contents signed) View.empty
           |> View.cache_read unsigned_key (contents unsigned)
         in
         expect_value signed (View.find signed_key state) ;
         expect_value unsigned (View.find unsigned_key state) ;
         let state = View.write unsigned_key (contents unsigned) state in
         expect_unknown (View.find signed_key state) ;
         let float_key = cell ~typ:(Typ.mk (Tfloat FFloat)) base 4 in
         expect_unknown (View.find float_key state) )
       ; ( "writes forget exactly the potentially overlapping known ranges"
         >:: fun _ ->
         let base = Value.mk_fresh () in
         let old = Value.mk_fresh () in
         let written = Value.mk_fresh () in
         let ranges = [(0, 1); (0, 4); (1, 2); (4, 4); (8, 2)] in
         List.iter
           [(0, 1); (2, 4); (4, 4)]
           ~f:(fun (start, width) ->
             let state =
               List.fold ranges ~init:View.empty ~f:(fun state (off, size) ->
                   View.cache_read (cell ~offset:(bytes off) base size) (contents old) state )
             in
             let state =
               View.write ~may_alias:distinct
                 (cell ~offset:(bytes start) base width)
                 (contents written) state
             in
             List.iter ranges ~f:(fun (off, size) ->
                 let actual = View.find (cell ~offset:(bytes off) base size) state in
                 if Int.equal start off && Int.equal width size then expect_value written actual
                 else if start < off + size && off < start + width then expect_unknown actual
                 else expect_value old actual ) ) )
       ; ( "different unproved bases may overlap"
         >:: fun _ ->
         let first = Value.mk_fresh () in
         let second = Value.mk_fresh () in
         let old = Value.mk_fresh () in
         let state =
           View.cache_read (cell ~offset:(bytes 100) second 4) (contents old) View.empty
         in
         let state = View.write (cell first 4) (contents (Value.mk_fresh ())) state in
         expect_unknown (View.find (cell ~offset:(bytes 100) second 4) state) )
       ; ( "zero pointer metadata is not a heap allocation"
         >:: fun _ ->
         let zero = Value.mk_fresh () in
         let value = Value.mk_fresh () in
         let views =
           View.bind ~pointer:zero {base= zero; byte_offset= View.Offset.zero} View.empty
         in
         let views = View.cache_read (cell zero 4) (contents value) views in
         let domain = {Base.empty with storage_views= views} in
         assert_bool "storage metadata allocated a numeric pointer"
           (not (Memory.is_allocated domain.heap zero)) ;
         assert_bool "storage metadata produced an ordinary separating edge"
           (Memory.is_empty domain.heap) ;
         expect_value value (View.find (cell zero 4) domain.storage_views) )
       ; ( "late zero and cancellation retain the same logical view"
         >:: fun _ ->
         let base = Value.mk_fresh () in
         let index = Value.mk_fresh () in
         let value = Value.mk_fresh () in
         let symbolic = cell ~offset:(View.Offset.of_var index) base 2 in
         let state = View.cache_read symbolic (contents value) View.empty in
         let state =
           View.normalize ~get_repr:Fn.id
             ~as_int:(fun v -> Option.some_if (Value.equal v index) Z.zero)
             state
         in
         expect_value value (View.find (cell base 2) state) ;
         let offset =
           View.Offset.sub
             (View.Offset.scale (Z.of_int 4) (View.Offset.of_var index))
             (View.Offset.scale (Z.of_int 4) (View.Offset.of_var index))
         in
         assert_bool "cancellation kept a distinct cell key"
           (View.Offset.equal offset View.Offset.zero) )
       ; ( "alias conflicts cannot resurrect a third stale cache"
         >:: fun _ ->
         let base = Value.mk_fresh () in
         let offsets = List.init 3 ~f:(fun _ -> Value.mk_fresh ()) in
         let a = Value.mk_fresh () in
         let b = Value.mk_fresh () in
         let state =
           List.foldi offsets ~init:View.empty ~f:(fun i state offset ->
               View.cache_read
                 (cell ~offset:(View.Offset.of_var offset) base 4)
                 (contents (if Int.equal i 1 then b else a))
                 state )
         in
         let state =
           View.normalize ~get_repr:Fn.id
             ~as_int:(fun v -> Option.some_if (List.mem offsets v ~equal:Value.equal) Z.zero)
             state
         in
         expect_unknown (View.find (cell base 4) state) ;
         assert_bool "forgotten cache lost its invalidation marker"
           (View.has_cell (cell base 4) state) )
       ; ( "symbolic widths remain separate and invalidate possible overlaps"
         >:: fun _ ->
         let base = Value.mk_fresh () in
         let size = Value.mk_fresh () in
         let value = Value.mk_fresh () in
         let symbolic =
           { View.location= {base; byte_offset= bytes 1}
           ; width= View.Width.symbolic size
           ; typ= scalar_typ }
         in
         let state = View.cache_read (cell base 4) (contents value) View.empty in
         expect_unknown (View.find symbolic state) ;
         let state = View.write ~may_alias:distinct symbolic (contents value) state in
         expect_unknown (View.find (cell base 4) state) ;
         let state =
           View.normalize ~get_repr:Fn.id
             ~as_int:(fun v -> Option.some_if (Value.equal v size) (Z.of_int 2))
             state
         in
         expect_value value (View.find (cell ~offset:(bytes 1) base 2) state) )
       ; ( "call substitution translates bases offsets widths and values"
         >:: fun _ ->
         let base, index, width, value =
           (Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh ())
         in
         let caller_base, caller_index, caller_width, caller_value =
           (Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh ())
         in
         let symbolic =
           { View.location= {base; byte_offset= View.Offset.of_var index}
           ; width= View.Width.symbolic width
           ; typ= scalar_typ }
         in
         let state = View.cache_read symbolic (contents value) View.empty in
         let subst =
           [(base, caller_base); (index, caller_index); (width, caller_width); (value, caller_value)]
         in
         let state =
           View.map
             ~f:(fun v ->
               List.find_map subst ~f:(fun (old, replacement) ->
                   Option.some_if (Value.equal old v) replacement )
               |> Option.value ~default:v )
             state
         in
         let caller =
           { View.location= {base= caller_base; byte_offset= View.Offset.of_var caller_index}
           ; width= View.Width.symbolic caller_width
           ; typ= scalar_typ }
         in
         expect_value caller_value (View.find caller state) ;
         expect_unknown (View.find symbolic state) )
       ; ( "base-domain substitution carries view metadata without creating heap edges"
         >:: fun _ ->
         let base, replacement, value = (Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh ()) in
         let domain =
           {Base.empty with storage_views= View.cache_read (cell base 4) (contents value) View.empty}
         in
         match Base.subst_var ~for_summary:false (base, replacement) domain with
         | Pulselib.PulseSatUnsat.Unsat {reason} ->
             assert_failure (reason ())
         | Pulselib.PulseSatUnsat.Sat domain ->
             expect_value value (View.find (cell replacement 4) domain.storage_views) ;
             expect_unknown (View.find (cell base 4) domain.storage_views) ;
             assert_bool "substitution allocated a numeric pointer" (Memory.is_empty domain.heap) )
       ; ( "joins retain agreement and forget branch-specific values"
         >:: fun _ ->
         let base = Value.mk_fresh () in
         let a = Value.mk_fresh () in
         let b = Value.mk_fresh () in
         let left = View.cache_read (cell base 4) (contents a) View.empty in
         let right = View.cache_read (cell base 4) (contents b) View.empty in
         expect_value a (View.find (cell base 4) (View.join left left)) ;
         expect_unknown (View.find (cell base 4) (View.join left right)) ;
         expect_unknown (View.find (cell base 4) (View.join left View.empty)) )
       ; ( "read caches and conditional writes have different summary effects"
         >:: fun _ ->
         let base = Value.mk_fresh () in
         let value = Value.mk_fresh () in
         let read = View.cache_read (cell base 4) (contents value) View.empty in
         assert_bool "a cached read became a write" (not (View.has_effects read)) ;
         let written = View.write (cell base 4) (contents value) View.empty in
         let joined = View.join written View.empty in
         assert_bool "one-sided write disappeared at a join" (View.has_effects joined) ;
         let writes = View.fold_writes joined ~init:0 ~f:(fun count _ _ -> count + 1) in
         assert_equal 1 writes ;
         expect_unknown (View.find (cell base 4) joined) )
       ; ( "summary reachability includes metadata dependencies without heap edges"
         >:: fun _ ->
         let pointer, base, index, width, value =
           ( Value.mk_fresh ()
           , Value.mk_fresh ()
           , Value.mk_fresh ()
           , Value.mk_fresh ()
           , Value.mk_fresh () )
         in
         let location = {View.base; byte_offset= View.Offset.of_var index} in
         let state = View.bind ~pointer location View.empty in
         let state =
           View.cache_read
             {View.location; width= View.Width.symbolic width; typ= scalar_typ}
             (contents value) state
         in
         let rec closure pending reached =
           match pending with
           | [] ->
               reached
           | next :: rest when Value.Set.mem next reached ->
               closure rest reached
           | next :: rest ->
               closure
                 (Value.Set.elements (View.references_from next state) @ rest)
                 (Value.Set.add next reached)
         in
         let reached = closure [pointer] Value.Set.empty in
         List.iter [pointer; base; index; width; value] ~f:(fun v ->
             assert_bool "summary discarded a live metadata dependency" (Value.Set.mem v reached) ) ;
         let filtered = View.filter ~is_live:(fun v -> Value.Set.mem v reached) state in
         expect_value value
           (View.find {View.location; width= View.Width.symbolic width; typ= scalar_typ} filtered) ;
         assert_bool "dead-root filter retained views"
           (View.is_empty (View.filter ~is_live:(fun _ -> false) state)) )
       ; ( "unproved pointer bindings are not chosen arbitrarily"
         >:: fun _ ->
         let pointer = Value.mk_fresh () in
         let first = Value.mk_fresh () in
         let second = Value.mk_fresh () in
         let state = View.bind ~pointer {base= first; byte_offset= bytes 0} View.empty in
         let state = View.bind ~pointer {base= second; byte_offset= bytes 0} state in
         assert_bool "ambiguous storage origin was selected"
           (Option.is_none (View.resolve ~pointer state)) )
       ; ( "joins and filtering never narrow an ambiguous origin"
         >:: fun _ ->
         let pointer, first, second = (Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh ()) in
         let single = View.bind ~pointer {base= first; byte_offset= bytes 0} View.empty in
         let ambiguous = View.bind ~pointer {base= second; byte_offset= bytes 0} single in
         assert_bool "join selected one possible origin"
           (Option.is_none (View.resolve ~pointer (View.join single ambiguous))) ;
         let filtered = View.filter ~is_live:(fun v -> not (Value.equal v second)) ambiguous in
         assert_bool "filter selected one possible origin"
           (Option.is_none (View.resolve ~pointer filtered)) )
       ; ( "same-width integer and float caches coexist until a write to either"
         >:: fun _ ->
         let base, integer, real, written =
           (Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh ())
         in
         let integer_key = cell base 4 in
         let float_key = cell ~typ:(Typ.mk (Tfloat FFloat)) base 4 in
         let state =
           View.cache_read integer_key (contents integer) View.empty
           |> View.cache_read float_key (contents real)
         in
         expect_value integer (View.find integer_key state) ;
         expect_value real (View.find float_key state) ;
         let state = View.write integer_key (contents written) state in
         expect_value written (View.find integer_key state) ;
         expect_unknown (View.find float_key state) )
       ; ( "a symbolic-offset write at a known width forgets every possibly overlapping view"
         >:: fun _ ->
         let base, other, index, old, written =
           ( Value.mk_fresh ()
           , Value.mk_fresh ()
           , Value.mk_fresh ()
           , Value.mk_fresh ()
           , Value.mk_fresh () )
         in
         let fixed = cell ~offset:(bytes 8) base 4 in
         let elsewhere = cell other 4 in
         let target = cell ~offset:(View.Offset.of_var index) base 4 in
         let state =
           View.cache_read fixed (contents old) View.empty
           |> View.cache_read elsewhere (contents old)
           |> View.write ~may_alias:distinct target (contents written)
         in
         expect_unknown (View.find fixed state) ;
         expect_value old (View.find elsewhere state) ;
         expect_value written (View.find target state) )
       ; ( "empty views keep the state's JSON shape"
         >:: fun _ ->
         let has_views_key domain =
           String.is_substring
             (Yojson.Safe.to_string (Base.yojson_of_t domain))
             ~substring:"storage_views"
         in
         assert_bool "empty views added a JSON field" (not (has_views_key Base.empty)) ;
         let views =
           View.cache_read (cell (Value.mk_fresh ()) 4) (contents (Value.mk_fresh ())) View.empty
         in
         assert_bool "nonempty views were omitted from JSON"
           (has_views_key {Base.empty with storage_views= views}) )
       ; ( "an unrecorded write is invisible to every observer except the untouched proof"
         >:: fun _ ->
         let key = cell (Value.mk_fresh ()) 4 in
         let marked = View.note_unrecorded_write View.empty in
         assert_bool "an unrecorded write made the relation nonempty" (View.is_empty marked) ;
         assert_bool "an unrecorded write changed comparison" (View.equal marked View.empty) ;
         assert_bool "an unrecorded write changed the state's JSON"
           (not
              (String.is_substring
                 (Yojson.Safe.to_string (Base.yojson_of_t {Base.empty with storage_views= marked}))
                 ~substring:"storage_views" ) ) ;
         assert_bool "an empty relation did not prove untouched bytes"
           (View.untouched key View.empty) ;
         assert_bool "an unrecorded write still proved untouched bytes"
           (not (View.untouched key marked)) ;
         assert_bool "a join dropped an unrecorded write"
           ( (not (View.untouched key (View.join View.empty marked)))
           && not (View.untouched key (View.join marked View.empty)) ) ;
         assert_bool "a later unrecorded write allocated again"
           (phys_equal (View.note_unrecorded_write marked) marked) )
       ; ( "filtering out a dead base keeps its writes but not its read caches"
         >:: fun _ ->
         let live, dead = (Value.mk_fresh (), Value.mk_fresh ()) in
         let key = cell live 4 in
         let is_live v = not (Value.equal v dead) in
         let with_live_read = View.cache_read key (contents (Value.mk_fresh ())) View.empty in
         let read_only =
           View.cache_read (cell dead 4) (contents (Value.mk_fresh ())) with_live_read
           |> View.filter ~is_live
         in
         expect_unknown (View.find (cell dead 4) read_only) ;
         assert_bool "control: dropping a dead read cache counted as a write"
           (View.untouched key read_only) ;
         let havocked =
           View.havoc ~may_alias:distinct dead with_live_read |> View.filter ~is_live
         in
         assert_bool "fixture: the live read cache was invalidated"
           (Option.is_some (View.find key havocked)) ;
         assert_bool "a dropped havocked base let the bytes count as unwritten"
           (not (View.untouched key havocked)) ;
         let written =
           View.write ~may_alias:distinct (cell dead 4)
             (contents (Value.mk_fresh ()))
             with_live_read
           |> View.filter ~is_live
         in
         expect_unknown (View.find (cell dead 4) written) ;
         assert_bool "a dropped written view let the bytes count as unwritten"
           (not (View.untouched key written)) )
       ; ( "filtering keeps a dropped write when nothing else is left"
         >:: fun _ ->
         let dead = Value.mk_fresh () in
         let key = cell (Value.mk_fresh ()) 4 in
         let is_live v = not (Value.equal v dead) in
         let filter_to_empty views =
           let views = View.filter ~is_live views in
           assert_bool "fixture: something survived the filter" (View.is_empty views) ;
           views
         in
         let read_only =
           filter_to_empty (View.cache_read (cell dead 4) (contents (Value.mk_fresh ())) View.empty)
         in
         assert_bool "control: dropping the only read cache counted as a write"
           (View.untouched key read_only) ;
         let bound_only =
           filter_to_empty
             (View.bind ~pointer:dead {base= Value.mk_fresh (); byte_offset= bytes 0} View.empty)
         in
         assert_bool "control: dropping the only pointer binding counted as a write"
           (View.untouched key bound_only) ;
         let havocked = filter_to_empty (View.havoc ~may_alias:distinct dead View.empty) in
         assert_bool
           "a dropped havocked base that emptied the relation let the bytes count as unwritten"
           (not (View.untouched key havocked)) ;
         let written =
           filter_to_empty
             (View.write ~may_alias:distinct (cell dead 4)
                (contents (Value.mk_fresh ()))
                View.empty )
         in
         assert_bool
           "a dropped written view that emptied the relation let the bytes count as unwritten"
           (not (View.untouched key written)) ;
         (* every later step returns an empty relation as it is *)
         List.iter
           [ ("filter", View.filter ~is_live:(fun _ -> false))
           ; ("normalize", View.normalize ~get_repr:Fn.id ~as_int:(fun _ -> None))
           ; ("map", fun views -> View.map ~f:Fn.id views) ]
           ~f:(fun (what, f) ->
             let views = f havocked in
             assert_bool (what ^ " made an emptied relation nonempty") (View.is_empty views) ;
             assert_bool
               (what ^ " lost the write of an emptied relation")
               (not (View.untouched key views)) ) ) ]


module Domain = Pulselib.PulseAbductiveDomain
module Formula = Pulselib.PulseFormula
module Origin = Pulselib.PulseValueOrigin
module Path = Pulselib.PulsePathContext
module Interproc = Pulselib.PulseInterproc
module IRAttributes = Attributes

let target_widths : IntegerWidths.t =
  {char_width= 8; short_width= 16; int_width= 32; long_width= 64; longlong_width= 64}


let fixture_attrs name ~formals =
  let pname = Procname.from_string_c_fun name in
  let file = SourceFile.create ~check_abs_path:false ~check_rel_path:false (name ^ ".cpp") in
  let attrs = ProcAttributes.default file pname in
  {attrs with formals; is_defined= true; loc= {Location.dummy with file; line= 1; col= 1}}


let with_context attrs f =
  (* The normal OUnit fixture initializes the results DB before forking its test workers. *)
  ignore AnalyzerTester.StructuredSil.dummy_typ ;
  let saved = AnalysisGlobalState.save () in
  let language = Language.get_language () in
  let tenv = Tenv.create () in
  let proc_desc = Procdesc.from_proc_attributes attrs in
  let cfg = Cfg.create () in
  ignore (Cfg.create_proc_desc cfg attrs) ;
  IRAttributes.store ~proc_desc:(Some proc_desc) attrs ~analysis:false ;
  SourceFiles.add attrs.ProcAttributes.translation_unit cfg (Tenv.FileLocal tenv)
    (Some target_widths) ;
  Language.set_language Clang ;
  AnalysisGlobalState.initialize proc_desc tenv ;
  Exn.protect
    ~f:(fun () -> f tenv proc_desc)
    ~finally:(fun () ->
      AnalysisGlobalState.restore saved ;
      Language.set_language language )


let view_formals =
  List.map
    [ ("data", Typ.mk_ptr (Typ.mk (Tint IUChar)))
    ; ("offset", Typ.mk (Tint IInt))
    ; ("width", Typ.mk (Tint IInt)) ]
    ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))


let read_formal attrs name state =
  let var = Var.of_pvar (Pvar.mk (Mangled.from_string name) attrs.ProcAttributes.proc_name) in
  let state, origin = Domain.Stack.eval History.epoch var state in
  Domain.Memory.eval_edge (Origin.addr_hist origin) Pulselib.PulseAccess.Dereference state


let initial_view_state tenv attrs =
  let state = Domain.mk_initial tenv attrs in
  let state, (base, _) = read_formal attrs "data" state in
  let state, (offset, _) = read_formal attrs "offset" state in
  let state, (width, _) = read_formal attrs "width" state in
  let key =
    { View.location= {base; byte_offset= View.Offset.of_var offset}
    ; width= View.Width.symbolic width
    ; typ= scalar_typ }
  in
  (state, key, base, offset, width)


let summarize (attrs : ProcAttributes.t) state =
  match Domain.Summary.of_post attrs attrs.loc state with
  | Pulselib.PulseSatUnsat.Sat (Ok summary) ->
      summary
  | Pulselib.PulseSatUnsat.Unsat {reason} ->
      assert_failure (reason ())
  | Pulselib.PulseSatUnsat.Sat (Error _) ->
      assert_failure "fixture produced a summary diagnostic"


let equal_integer value integer state =
  match
    Formula.and_equal (AbstractValueOperand value)
      (ConstOperand (Cint (IntLit.of_int integer)))
      state.Domain.path_condition
  with
  | Pulselib.PulseSatUnsat.Sat (formula, _) ->
      Domain.set_path_condition formula state
  | Pulselib.PulseSatUnsat.Unsat {reason} ->
      assert_failure (reason ())


let apply_result tenv proc_desc (attrs : ProcAttributes.t) summary actuals state =
  let analysis_data : Pulselib.PulseSummary.t InterproceduralAnalysis.t =
    { proc_desc
    ; tenv
    ; err_log= Errlog.empty ()
    ; analyze_dependency= (fun ?specialization:_ _ -> Error AnalysisResult.UnknownProcedure)
    ; add_errlog= (fun _ _ -> ()) }
  in
  let formals =
    List.map attrs.ProcAttributes.formals ~f:(fun (name, typ, _) ->
        (Pvar.mk name attrs.proc_name, typ) )
  in
  let actuals = List.map2_exn formals actuals ~f:(fun (_, typ) value -> (contents value, typ)) in
  Interproc.apply_summary analysis_data Path.initial ~callee_proc_name:attrs.proc_name attrs.loc
    ~callee_summary:summary ~captured_formals:[] ~captured_actuals:[] ~formals ~actuals state


let apply tenv proc_desc attrs summary actuals state =
  match apply_result tenv proc_desc attrs summary actuals state with
  | Pulselib.PulseSatUnsat.Sat (Pulselib.PulseResult.Ok (state, _, subst, _)), None ->
      (state, subst)
  | Pulselib.PulseSatUnsat.Unsat {reason}, _ ->
      assert_failure (reason ())
  | _ ->
      assert_failure "fixture call produced an error or contradiction"


(** a callee whose summary reads [(data, 0, 4 bytes)]; [f caller apply] where [apply actual caller]
    calls it with [data = actual] and returns the caller after the call and the caller value the
    read was bound to *)
let with_read_callee name f =
  let attrs = fixture_attrs name ~formals:view_formals in
  with_context attrs (fun tenv proc_desc ->
      let state, _, callee_base, _, _ = initial_view_state tenv attrs in
      let source_value = Value.mk_fresh () in
      let callee_views = View.cache_read (cell callee_base 4) (contents source_value) View.empty in
      let summary =
        state
        |> Domain.set_storage_views `Pre callee_views
        |> Domain.set_storage_views `Post callee_views
        |> summarize attrs
      in
      let caller = Domain.mk_initial tenv (fixture_attrs (name ^ "_caller") ~formals:[]) in
      let apply_read actual caller =
        let caller, subst =
          apply tenv proc_desc attrs summary [actual; Value.mk_fresh (); Value.mk_fresh ()] caller
        in
        (caller, Value.Map.find_opt source_value subst)
      in
      f caller apply_read )


let ambiguous_binding ~pointer views =
  views
  |> View.bind ~pointer {base= Value.mk_fresh (); byte_offset= bytes 1}
  |> View.bind ~pointer {base= Value.mk_fresh (); byte_offset= bytes 2}


let cyclic_binding ~pointer views =
  let other = Value.mk_fresh () in
  views
  |> View.bind ~pointer {base= other; byte_offset= bytes 1}
  |> View.bind ~pointer:other {base= pointer; byte_offset= bytes (-1)}


(** [summary] as stored by a binary whose Pulse states had no storage views: its pre and post are
    three-field blocks *)
let legacy_layout (summary : Domain.Summary.t) : Domain.Summary.t =
  let legacy_base (base : Base.t) =
    let block = Obj.new_block 0 3 in
    Obj.set_field block 0 (Obj.repr base.heap) ;
    Obj.set_field block 1 (Obj.repr base.stack) ;
    Obj.set_field block 2 (Obj.repr base.attrs) ;
    block
  in
  let pre = Domain.Summary.get_pre summary in
  let post = Domain.Summary.get_post summary in
  let block = Obj.dup (Obj.repr summary) in
  assert_bool "post and pre are no longer the first fields of a state"
    (phys_equal (Obj.field block 0) (Obj.repr post) && phys_equal (Obj.field block 1) (Obj.repr pre)) ;
  Obj.set_field block 0 (legacy_base post) ;
  Obj.set_field block 1 (legacy_base pre) ;
  Obj.obj block


let pulse_payload summary : Pulselib.PulseSummary.t =
  { Pulselib.PulseSummary.main=
      { Pulselib.PulseSummary.pre_post_list= [Pulselib.PulseExecutionDomain.ContinueProgram summary]
      ; non_disj= Pulselib.PulseNonDisjunctiveDomain.Summary.bottom
      ; exit_conditions= [] }
  ; specialized= Specialization.Pulse.Map.empty
  ; failed= Specialization.Pulse.Map.empty }


let first_state (payload : Pulselib.PulseSummary.t) =
  match payload.main.pre_post_list with
  | [Pulselib.PulseExecutionDomain.ContinueProgram summary] ->
      summary
  | _ ->
      assert_failure "the stored Pulse payload lost its pre/post"


(** the reviewer's fixture: a callee whose summary reads [(data, 0, 4 bytes)], called from a caller
    with formals; [run before] runs [before] on the caller, calls the callee with [data] and returns
    whether the caller's views were empty before the call and whether the read extended the caller
    pre; [run_full before] returns the caller's attributes, its state after the call and the read *)
let with_read_summary name f =
  let attrs = fixture_attrs name ~formals:view_formals in
  with_context attrs (fun tenv proc_desc ->
      let state, _, callee_base, _, _ = initial_view_state tenv attrs in
      let source_value = Value.mk_fresh () in
      let callee_views = View.cache_read (cell callee_base 4) (contents source_value) View.empty in
      let summary =
        state
        |> Domain.set_storage_views `Pre callee_views
        |> Domain.set_storage_views `Post callee_views
        |> summarize attrs
      in
      let caller_attrs = fixture_attrs (name ^ "_caller") ~formals:view_formals in
      let run_full before =
        let caller, _, base, _, _ = initial_view_state tenv caller_attrs in
        let caller = before caller_attrs base caller in
        let caller, subst =
          apply tenv proc_desc attrs summary [base; Value.mk_fresh (); Value.mk_fresh ()] caller
        in
        let read = Value.Map.find_opt source_value subst |> Option.value_exn |> fst in
        (caller_attrs, caller, read, base)
      in
      let run before =
        let views_before_call = ref View.empty in
        let _, caller, read, base =
          run_full (fun attrs base caller ->
              let caller = before attrs base caller in
              views_before_call := Domain.get_storage_views caller `Post ;
              caller )
        in
        let pre_extended =
          Option.exists
            (View.find (cell base 4) (Domain.get_storage_views caller `Pre))
            ~f:(fun (v, _) -> Value.equal v read)
        in
        (View.is_empty !views_before_call, pre_extended)
      in
      f ~tenv ~proc_desc run run_full )


let native_write (attrs : ProcAttributes.t) base caller =
  Domain.Memory.add_edge Path.initial (contents base) Pulselib.PulseAccess.Dereference
    (contents (Value.mk_fresh ()))
    attrs.loc caller


let grand_caller_binds ~tenv ~proc_desc run_full before =
  let caller_attrs, caller, read, _ = run_full before in
  let caller_summary = summarize caller_attrs caller in
  let x, entry = (Value.mk_fresh (), Value.mk_fresh ()) in
  let grand =
    Domain.mk_initial tenv (fixture_attrs "storage_grand_caller" ~formals:[])
    |> Domain.set_storage_views `Post (View.cache_read (cell x 4) (contents entry) View.empty)
  in
  let _, subst =
    apply tenv proc_desc caller_attrs caller_summary [x; Value.mk_fresh (); Value.mk_fresh ()] grand
  in
  Option.exists (Value.Map.find_opt read subst) ~f:(fun (v, _) -> Value.equal v entry)


let with_unrelated_view caller =
  Domain.set_storage_views `Post
    (View.cache_read (cell (Value.mk_fresh ()) 4) (contents (Value.mk_fresh ())) View.empty)
    caller


let summary_states (summary : Pulselib.PulseSummary.summary) =
  List.map summary.pre_post_list ~f:(function
    | Pulselib.PulseExecutionDomain.ContinueProgram astate
    | Pulselib.PulseExecutionDomain.ExceptionRaised astate ->
        astate
    | Pulselib.PulseExecutionDomain.Stopped stopped ->
        Pulselib.PulseExecutionDomain.summary_of_stopped_execution stopped )


let payload_states (payload : Pulselib.PulseSummary.t) =
  summary_states payload.main
  @ List.concat_map (Specialization.Pulse.Map.bindings payload.specialized) ~f:(fun (_, summary) ->
      summary_states summary )


(** a payload holding [summary] in a continuing, an exceptional and an exiting disjunct, and in a
    specialization *)
let payload_with_every_disjunct_kind summary : Pulselib.PulseSummary.t =
  let exit =
    { Pulselib.PulseExecutionDomain.location= Location.dummy
    ; kind= NormalExit
    ; fatal_callee= None
    ; failure_origins= Pulselib.PulseAttribute.FailureOriginSet.empty }
  in
  let main : Pulselib.PulseSummary.summary =
    { pre_post_list=
        [ Pulselib.PulseExecutionDomain.ContinueProgram summary
        ; Pulselib.PulseExecutionDomain.ExceptionRaised summary
        ; Pulselib.PulseExecutionDomain.Stopped
            (Pulselib.PulseExecutionDomain.ExitProgram {astate= summary; exit}) ]
    ; non_disj= Pulselib.PulseNonDisjunctiveDomain.Summary.bottom
    ; exit_conditions= [] }
  in
  { main
  ; specialized=
      Specialization.Pulse.Map.singleton Specialization.Pulse.bottom
        {main with pre_post_list= [Pulselib.PulseExecutionDomain.ContinueProgram summary]}
  ; failed= Specialization.Pulse.Map.empty }


(** the payload as the two Pulse read points return it: lazy load, and the merge of a stored payload
*)
let read_back ~proc_name blob =
  let loaded =
    Payloads.SQLite.deserialize_pulse_payload_opt (Sqlite3.Data.BLOB blob)
    |> SafeLazy.force_option |> Option.value_exn
  in
  let _, merge = Payloads.SQLite.serialize ~proc_name Payloads.empty in
  let merged =
    match
      List.nth_exn
        (merge ~old_pulse_payload:(Some (Sqlite3.Data.BLOB blob)))
        (PayloadId.Variants.to_rank PayloadId.Pulse)
    with
    | Sqlite3.Data.BLOB merged ->
        (Marshal.from_string merged 0 : Pulselib.PulseSummary.t)
    | _ ->
        assert_failure "the merge dropped the stored Pulse payload"
  in
  [("load", loaded); ("merge", merged)]


(** the callee [writer(data, offset, width)]; with [~write:true] it writes through [q = data + 1], a
    pointer derived by arithmetic that no heap edge from a formal reaches *)
let writer_summary ~tenv ~write =
  let attrs = fixture_attrs "storage_writer" ~formals:view_formals in
  let state, _, base, _, _ = initial_view_state tenv attrs in
  let state =
    if write then (
      let q = Value.mk_fresh () in
      let state =
        match
          Formula.and_equal_binop q PlusPI (AbstractValueOperand base)
            (ConstOperand (Cint IntLit.one)) state.Domain.path_condition
        with
        | Pulselib.PulseSatUnsat.Sat (formula, _) ->
            Domain.set_path_condition formula state
        | Pulselib.PulseSatUnsat.Unsat {reason} ->
            assert_failure (reason ())
      in
      let state =
        Domain.Memory.add_edge Path.initial (contents q) Pulselib.PulseAccess.Dereference
          (contents (Value.mk_fresh ()))
          attrs.loc state
      in
      assert_bool "fixture: the writer's write left its views non-empty"
        (View.is_empty (Domain.get_storage_views state `Post)) ;
      assert_bool "fixture: the writer's write was not marked"
        (not (View.untouched (cell base 4) (Domain.get_storage_views state `Post))) ;
      state )
    else state
  in
  (attrs, summarize attrs state)


let call_writer ~tenv ~proc_desc ~write _caller_attrs base caller =
  let attrs, summary = writer_summary ~tenv ~write in
  let post = (Domain.Summary.get_post summary).storage_views in
  assert_bool "fixture: the writer's summary has views" (View.is_empty post) ;
  assert_bool
    (Printf.sprintf "fixture: write=%b but the summary's flag says the opposite" write)
    (Bool.equal write (not (View.untouched (cell base 4) post))) ;
  fst (apply tenv proc_desc attrs summary [base; Value.mk_fresh (); Value.mk_fresh ()] caller)


(** [writer] as above, which after its write reads [(data, +8, 4 bytes)], bytes the write did not
    touch: its relation is then non-empty and still flagged *)
let call_writer_then_read ~tenv ~proc_desc _caller_attrs base caller =
  let attrs = fixture_attrs "storage_writer_then_read" ~formals:view_formals in
  let state, _, callee_base, _, _ = initial_view_state tenv attrs in
  let q = Value.mk_fresh () in
  let state =
    match
      Formula.and_equal_binop q PlusPI (AbstractValueOperand callee_base)
        (ConstOperand (Cint IntLit.one)) state.Domain.path_condition
    with
    | Pulselib.PulseSatUnsat.Sat (formula, _) ->
        Domain.set_path_condition formula state
    | Pulselib.PulseSatUnsat.Unsat {reason} ->
        assert_failure (reason ())
  in
  let state =
    Domain.Memory.add_edge Path.initial (contents q) Pulselib.PulseAccess.Dereference
      (contents (Value.mk_fresh ()))
      attrs.loc state
  in
  let later =
    View.cache_read (cell ~offset:(bytes 8) callee_base 4) (contents (Value.mk_fresh ()))
  in
  let summary =
    state
    |> Domain.set_storage_views `Pre (later View.empty)
    |> Domain.set_storage_views `Post (later (Domain.get_storage_views state `Post))
    |> summarize attrs
  in
  let post = (Domain.Summary.get_post summary).storage_views in
  assert_bool "fixture: the writer's summary has no views" (not (View.is_empty post)) ;
  assert_bool "fixture: the writer's summary lost its flag"
    (not (View.untouched (cell base 4) post)) ;
  fst (apply tenv proc_desc attrs summary [base; Value.mk_fresh (); Value.mk_fresh ()] caller)


(** the caller reads [(data,0,4)] through a callee, runs [between], reads it again the same way;
    whether the second read reused the first read's value *)
let reread name between =
  let attrs = fixture_attrs name ~formals:view_formals in
  with_context attrs (fun tenv proc_desc ->
      let state, _, callee_base, _, _ = initial_view_state tenv attrs in
      let source_value = Value.mk_fresh () in
      let callee_views = View.cache_read (cell callee_base 4) (contents source_value) View.empty in
      let reader =
        state
        |> Domain.set_storage_views `Pre callee_views
        |> Domain.set_storage_views `Post callee_views
        |> summarize attrs
      in
      let caller_attrs = fixture_attrs (name ^ "_caller") ~formals:view_formals in
      let caller, _, base, _, _ = initial_view_state tenv caller_attrs in
      let read caller =
        let caller, subst =
          apply tenv proc_desc attrs reader [base; Value.mk_fresh (); Value.mk_fresh ()] caller
        in
        (caller, Value.Map.find_opt source_value subst |> Option.value_exn |> fst)
      in
      let caller, first = read caller in
      let caller = between ~tenv ~proc_desc caller_attrs base caller in
      let _, second = read caller in
      Value.equal first second )


(** the callee [writer(data, offset, width)]: it reads [(data, +8, 4 bytes)] at entry, so its
    relation is non-empty, then writes through [q = data + 1] with a native store. With
    [~bound:true] its relation also binds [q] to [(data, +1)] (the havoc then lands on the live root
    [data]); with [~bound:false] it does not (the havoc lands on [q] itself, which no live value
    reaches at summary creation). *)
let derived_writer_summary ~tenv ~bound =
  let attrs =
    fixture_attrs
      (if bound then "storage_derived_writer_bound" else "storage_derived_writer")
      ~formals:view_formals
  in
  let state, _, base, _, _ = initial_view_state tenv attrs in
  let q = Value.mk_fresh () in
  let state =
    match
      Formula.and_equal_binop q PlusPI (AbstractValueOperand base) (ConstOperand (Cint IntLit.one))
        state.Domain.path_condition
    with
    | Pulselib.PulseSatUnsat.Sat (formula, _) ->
        Domain.set_path_condition formula state
    | Pulselib.PulseSatUnsat.Unsat {reason} ->
        assert_failure (reason ())
  in
  let entry_read = View.cache_read (cell ~offset:(bytes 8) base 4) (contents (Value.mk_fresh ())) in
  let post_views = entry_read View.empty in
  let post_views =
    if bound then View.bind ~pointer:q {base; byte_offset= bytes 1} post_views else post_views
  in
  let state =
    state
    |> Domain.set_storage_views `Pre (entry_read View.empty)
    |> Domain.set_storage_views `Post post_views
  in
  let state =
    Domain.Memory.add_edge Path.initial (contents q) Pulselib.PulseAccess.Dereference
      (contents (Value.mk_fresh ()))
      attrs.loc state
  in
  let views = Domain.get_storage_views state `Post in
  assert_bool "fixture: the writer's relation became empty" (not (View.is_empty views)) ;
  assert_bool "fixture: the write went to the flag, not the relation"
    (View.untouched (cell base 4) (View.keep_unrecorded_writes ~from:views View.empty)) ;
  assert_bool "fixture: inside the writer the write was not recorded"
    (not (View.untouched (cell base 4) views)) ;
  (attrs, base, summarize attrs state)


let call_derived_writer ~tenv ~proc_desc ~bound _caller_attrs base caller =
  let attrs, _, summary = derived_writer_summary ~tenv ~bound in
  fst (apply tenv proc_desc attrs summary [base; Value.mk_fresh (); Value.mk_fresh ()] caller)


(** the callee [writer(data, offset, width)]: its relation holds only a binding of a pointer that no
    live value reaches. With [~write:true] it then writes through [q = data + 1], which the relation
    does not bind, so [q] is havocked. At summary creation the binding and [q] are both dropped: the
    stored relation is empty, and only its unrecorded write can say that the bytes were written. *)
let dead_binding_writer_summary ~tenv ~write =
  let attrs =
    fixture_attrs
      (if write then "storage_dead_binding_writer" else "storage_dead_binding_no_write")
      ~formals:view_formals
  in
  let state, _, base, _, _ = initial_view_state tenv attrs in
  let q = Value.mk_fresh () in
  let state =
    match
      Formula.and_equal_binop q PlusPI (AbstractValueOperand base) (ConstOperand (Cint IntLit.one))
        state.Domain.path_condition
    with
    | Pulselib.PulseSatUnsat.Sat (formula, _) ->
        Domain.set_path_condition formula state
    | Pulselib.PulseSatUnsat.Unsat {reason} ->
        assert_failure (reason ())
  in
  let views =
    View.bind ~pointer:(Value.mk_fresh ())
      {base= Value.mk_fresh (); byte_offset= bytes 0}
      View.empty
  in
  let state = Domain.set_storage_views `Post views state in
  let state =
    if write then (
      let state =
        Domain.Memory.add_edge Path.initial (contents q) Pulselib.PulseAccess.Dereference
          (contents (Value.mk_fresh ()))
          attrs.loc state
      in
      let views = Domain.get_storage_views state `Post in
      assert_bool "fixture: the writer's relation was empty at the write"
        (not (View.is_empty views)) ;
      let q = Formula.get_var_repr state.Domain.path_condition q in
      assert_bool
        (Format.asprintf "fixture: the write did not havoc exactly q; views=%a" View.pp views)
        (List.equal Value.equal [q]
           (View.fold_havocked views ~init:[] ~f:(fun bases v -> v :: bases)) ) ;
      assert_bool "fixture: the write went to the flag, not to the relation"
        (View.untouched (cell base 4) (View.keep_unrecorded_writes ~from:views View.empty)) ;
      state )
    else state
  in
  let summary = summarize attrs state in
  let post = (Domain.Summary.get_post summary).storage_views in
  assert_bool
    (Format.asprintf "fixture: the stored relation is not empty; post=%a" View.pp post)
    (View.is_empty post) ;
  (attrs, base, summary)


let call_dead_binding_writer ~tenv ~proc_desc ~write _caller_attrs base caller =
  let attrs, _, summary = dead_binding_writer_summary ~tenv ~write in
  fst (apply tenv proc_desc attrs summary [base; Value.mk_fresh (); Value.mk_fresh ()] caller)


(** the callee [writer(data, offset, width)] stores into its own local [buf]; with [~read:true] it
    first reads [(data, +8, 4 bytes)], so its relation is non-empty at the store. Returns the
    summary's post relation and [data]. *)
let local_writer_summary ~tenv ~read =
  let attrs =
    fixture_attrs
      (if read then "storage_local_writer_after_read" else "storage_local_writer")
      ~formals:view_formals
  in
  let state, _, base, _, _ = initial_view_state tenv attrs in
  let entry_read = View.cache_read (cell ~offset:(bytes 8) base 4) (contents (Value.mk_fresh ())) in
  let state =
    if read then
      state
      |> Domain.set_storage_views `Pre (entry_read View.empty)
      |> Domain.set_storage_views `Post (entry_read View.empty)
    else state
  in
  let buf = Var.of_pvar (Pvar.mk (Mangled.from_string "buf") attrs.proc_name) in
  let state, buf_origin = Domain.Stack.eval History.epoch buf state in
  let state =
    Domain.Memory.add_edge Path.initial (Origin.addr_hist buf_origin)
      Pulselib.PulseAccess.Dereference
      (contents (Value.mk_fresh ()))
      attrs.loc state
  in
  let views = Domain.get_storage_views state `Post in
  if read then
    assert_bool "fixture: the store to buf forgot the read of data, which it cannot alias"
      (Option.is_some (View.find (cell ~offset:(bytes 8) base 4) views))
  else assert_bool "fixture: the store to buf left views" (View.is_empty views) ;
  ((Domain.Summary.get_post (summarize attrs state)).storage_views, base)


let state_tests =
  "pulse_byte_storage_state"
  >::: [ ( "summary keeps live view dependencies and trims dead roots without allocation"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_summary" ~formals:view_formals in
         with_context attrs (fun tenv _ ->
             let state, key, base, offset, width = initial_view_state tenv attrs in
             let value, dead = (Value.mk_fresh (), Value.mk_fresh ()) in
             let views =
               View.bind ~pointer:base key.location View.empty
               |> View.cache_read key (contents value)
               |> View.cache_read (cell dead 4) (contents (Value.mk_fresh ()))
             in
             let state =
               state |> Domain.set_storage_views `Pre views |> Domain.set_storage_views `Post views
             in
             let summary = summarize attrs state in
             let pre, post = (Domain.Summary.get_pre summary, Domain.Summary.get_post summary) in
             expect_value value (View.find key pre.storage_views) ;
             expect_value value (View.find key post.storage_views) ;
             expect_unknown (View.find (cell dead 4) post.storage_views) ;
             List.iter [base; offset; width; value] ~f:(fun v ->
                 assert_bool "live dependency disappeared from the summary"
                   ( Value.Set.mem v (View.references_from base post.storage_views)
                   || Value.equal v base ) ) ;
             assert_bool "view metadata allocated its numeric base"
               (not (Domain.Summary.is_heap_allocated summary base)) ) )
       ; ( "state and summary normalize late zero offsets and symbolic widths"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_late_zero" ~formals:view_formals in
         with_context attrs (fun tenv _ ->
             let state, key, base, offset, width = initial_view_state tenv attrs in
             let value = Value.mk_fresh () in
             let views = View.cache_read key (contents value) View.empty in
             let state =
               state
               |> Domain.set_storage_views `Pre views
               |> Domain.set_storage_views `Post views
               |> equal_integer offset 0 |> equal_integer width 2
             in
             expect_value value (View.find (cell base 2) (Domain.get_storage_views state `Post)) ;
             let summary = summarize attrs state in
             let base = Formula.get_var_repr (Domain.Summary.get_path_condition summary) base in
             expect_value value
               (View.find (cell base 2) (Domain.Summary.get_post summary).storage_views) ) )
       ; ( "ordinary writes and ended lifetimes invalidate caches but local slots do not"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_native_write" ~formals:view_formals in
         with_context attrs (fun tenv _ ->
             let state, _, base, _, _ = initial_view_state tenv attrs in
             let value = Value.mk_fresh () in
             let views = View.cache_read (cell base 4) (contents value) View.empty in
             let state =
               state |> Domain.set_storage_views `Pre views |> Domain.set_storage_views `Post views
             in
             let var = Var.of_pvar (Pvar.mk (Mangled.from_string "local") attrs.proc_name) in
             let address = contents (Value.mk_fresh ()) in
             let state = Domain.Stack.add var (Origin.OnStack {var; addr_hist= address}) state in
             let state =
               Domain.Memory.add_edge Path.initial address Pulselib.PulseAccess.Dereference
                 (contents (Value.mk_fresh ()))
                 attrs.loc state
             in
             expect_value value (View.find (cell base 4) (Domain.get_storage_views state `Post)) ;
             let changed =
               Domain.Memory.add_edge Path.initial (contents base) Pulselib.PulseAccess.Dereference
                 (contents (Value.mk_fresh ()))
                 attrs.loc state
             in
             expect_unknown (View.find (cell base 4) (Domain.get_storage_views changed `Post)) ;
             let ended =
               Domain.AddressAttributes.invalidate (contents base)
                 Pulselib.PulseInvalidation.CppDestructedInPlace attrs.loc state
             in
             expect_unknown (View.find (cell base 4) (Domain.get_storage_views ended `Post)) ;
             let reconstructed = Domain.AddressAttributes.begin_cpp_lifetime base ended in
             expect_unknown (View.find (cell base 4) (Domain.get_storage_views reconstructed `Post)) )
         )
       ; ( "legacy array element writes invalidate their region and keep unrelated local storage"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_array_write" ~formals:[] in
         with_context attrs (fun tenv _ ->
             let array, other, index, value, sibling =
               ( Value.mk_fresh ()
               , Value.mk_fresh ()
               , Value.mk_fresh ()
               , Value.mk_fresh ()
               , Value.mk_fresh () )
             in
             let add_slot name address state =
               let var = Var.of_pvar (Pvar.mk (Mangled.from_string name) attrs.proc_name) in
               Domain.Stack.add var (Origin.OnStack {var; addr_hist= contents address}) state
             in
             let state =
               Domain.mk_initial tenv attrs |> add_slot "array" array |> add_slot "other" other
             in
             let state, element =
               Domain.Memory.eval_edge (contents array)
                 (Pulselib.PulseAccess.ArrayAccess (scalar_typ, index))
                 state
             in
             let state, _ =
               Domain.Memory.eval_edge element Pulselib.PulseAccess.Dereference state
             in
             let views =
               View.cache_read (cell ~offset:(bytes 4) array 4) (contents value) View.empty
               |> View.cache_read (cell other 4) (contents sibling)
             in
             let state = state |> Domain.set_storage_views `Post views in
             assert_bool "local array subobject was treated as caller-owned storage"
               (Domain.is_storage_address_of_local state (fst element)) ;
             assert_bool "an array index scalar was treated as part of local byte storage"
               (not (Domain.is_storage_address_of_local state index)) ;
             let state =
               Domain.Memory.add_edge Path.initial element Pulselib.PulseAccess.Dereference
                 (contents (Value.mk_fresh ()))
                 attrs.loc state
             in
             let views = Domain.get_storage_views state `Post in
             expect_unknown (View.find (cell ~offset:(bytes 4) array 4) views) ;
             expect_value sibling (View.find (cell other 4) views) ) )
       ; ( "model pointer payloads are not native local subobject addresses"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_model_pointer" ~formals:[] in
         with_context attrs (fun tenv _ ->
             let holder, pointer = (Value.mk_fresh (), Value.mk_fresh ()) in
             let var = Var.of_pvar (Pvar.mk (Mangled.from_string "holder") attrs.proc_name) in
             let field =
               Fieldname.make
                 (Typ.CStruct (QualifiedCppName.of_list ["__infer_pulse_model"]))
                 "pointer"
             in
             let state =
               Domain.mk_initial tenv attrs
               |> Domain.Stack.add var (Origin.OnStack {var; addr_hist= contents holder})
               |> Domain.Memory.add_edge Path.initial (contents holder)
                    (Pulselib.PulseAccess.FieldAccess field) (contents pointer) attrs.loc
             in
             assert_bool "a model's pointer payload was given the holder's local lifetime"
               (not (Domain.is_storage_address_of_local state pointer)) ) )
       ; ( "unknown effects and overwrite entry points invalidate logical storage"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_unknown_effect" ~formals:[] in
         with_context attrs (fun tenv _ ->
             let base, value = (Value.mk_fresh (), Value.mk_fresh ()) in
             let state =
               Domain.mk_initial tenv attrs
               |> Domain.set_storage_views `Post
                    (View.cache_read (cell base 4) (contents value) View.empty)
             in
             List.iter
               [ (fun state -> Domain.apply_unknown_effect History.epoch base state)
               ; (fun state -> Domain.overwrite_contents History.epoch base state) ]
               ~f:(fun action ->
                 let changed = action state in
                 expect_unknown (View.find (cell base 4) (Domain.get_storage_views changed `Post)) ) )
         )
       ; ( "callee pre reads reuse the identical caller view through a real summary call"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_callee_read" ~formals:view_formals in
         with_context attrs (fun tenv proc_desc ->
             let state, key, _, _, _ = initial_view_state tenv attrs in
             let source_value = Value.mk_fresh () in
             let views = View.cache_read key (contents source_value) View.empty in
             let summary =
               state
               |> Domain.set_storage_views `Pre views
               |> Domain.set_storage_views `Post views
               |> summarize attrs
             in
             let base, offset, width, expected =
               (Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh ())
             in
             let caller_key =
               { View.location= {base; byte_offset= View.Offset.of_var offset}
               ; width= View.Width.symbolic width
               ; typ= scalar_typ }
             in
             let caller =
               Domain.mk_initial tenv (fixture_attrs "storage_caller" ~formals:[])
               |> Domain.set_storage_views `Post
                    (View.cache_read caller_key (contents expected) View.empty)
             in
             let caller, subst = apply tenv proc_desc attrs summary [base; offset; width] caller in
             expect_value expected (Value.Map.find_opt source_value subst) ;
             expect_value expected (View.find caller_key (Domain.get_storage_views caller `Post)) ;
             assert_bool "callee pre materialization allocated a numeric storage pointer"
               (not (Memory.is_allocated (caller.post :> Base.t).heap base)) ) )
       ; ( "callee reads through a derived caller pointer use the same physical bytes"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_derived_pointer_callee" ~formals:view_formals in
         with_context attrs (fun tenv proc_desc ->
             let state, key, _, _, _ = initial_view_state tenv attrs in
             let source_value = Value.mk_fresh () in
             let views = View.cache_read key (contents source_value) View.empty in
             let summary =
               state
               |> Domain.set_storage_views `Pre views
               |> Domain.set_storage_views `Post views
               |> summarize attrs
             in
             let base, pointer, offset, width, expected =
               ( Value.mk_fresh ()
               , Value.mk_fresh ()
               , Value.mk_fresh ()
               , Value.mk_fresh ()
               , Value.mk_fresh () )
             in
             let caller_key =
               { View.location=
                   {base; byte_offset= View.Offset.add (bytes 8) (View.Offset.of_var offset)}
               ; width= View.Width.symbolic width
               ; typ= scalar_typ }
             in
             let views =
               View.bind ~pointer {base; byte_offset= bytes 8} View.empty
               |> View.cache_read caller_key (contents expected)
             in
             let caller =
               Domain.mk_initial tenv (fixture_attrs "storage_derived_pointer_caller" ~formals:[])
               |> Domain.set_storage_views `Post views
             in
             let _, subst = apply tenv proc_desc attrs summary [pointer; offset; width] caller in
             expect_value expected (Value.Map.find_opt source_value subst) ) )
       ; ( "an invalidated caller post never falls back to its stale pre value"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_callee_after_write" ~formals:view_formals in
         with_context attrs (fun tenv proc_desc ->
             let state, key, _, _, _ = initial_view_state tenv attrs in
             let source_value = Value.mk_fresh () in
             let views = View.cache_read key (contents source_value) View.empty in
             let summary =
               state
               |> Domain.set_storage_views `Pre views
               |> Domain.set_storage_views `Post views
               |> summarize attrs
             in
             let base, offset, width, old =
               (Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh ())
             in
             let caller_key =
               { View.location= {base; byte_offset= View.Offset.of_var offset}
               ; width= View.Width.symbolic width
               ; typ= scalar_typ }
             in
             let pre = View.cache_read caller_key (contents old) View.empty in
             let caller =
               Domain.mk_initial tenv (fixture_attrs "storage_caller_after_write" ~formals:[])
               |> Domain.set_storage_views `Pre pre
               |> Domain.set_storage_views `Post (View.forget_write caller_key pre)
             in
             let caller, subst = apply tenv proc_desc attrs summary [base; offset; width] caller in
             let actual = Value.Map.find_opt source_value subst in
             assert_bool "a stale pre read survived a post write"
               (Option.exists actual ~f:(fun (value, _) -> not (Value.equal value old))) ;
             expect_value old (View.find caller_key (Domain.get_storage_views caller `Pre)) ) )
       ; ( "coordinate producer reads precede negative-offset dependent views"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_dependent_coordinates" ~formals:view_formals in
         with_context attrs (fun tenv proc_desc ->
             let state, _, base, _, _ = initial_view_state tenv attrs in
             let index, value = (Value.mk_fresh (), Value.mk_fresh ()) in
             let dependent base index =
               cell ~offset:(View.Offset.add (bytes (-4)) (View.Offset.of_var index)) base 2
             in
             let views =
               View.cache_read (cell base 4) (contents index) View.empty
               |> View.cache_read (dependent base index) (contents value)
             in
             let summary =
               state
               |> Domain.set_storage_views `Pre views
               |> Domain.set_storage_views `Post views
               |> summarize attrs
             in
             let base, index, expected, offset, width =
               ( Value.mk_fresh ()
               , Value.mk_fresh ()
               , Value.mk_fresh ()
               , Value.mk_fresh ()
               , Value.mk_fresh () )
             in
             let views =
               View.cache_read (cell base 4) (contents index) View.empty
               |> View.cache_read (dependent base index) (contents expected)
             in
             let caller =
               Domain.mk_initial tenv (fixture_attrs "storage_dependency_caller" ~formals:[])
               |> Domain.set_storage_views `Post views
             in
             let _, subst = apply tenv proc_desc attrs summary [base; offset; width] caller in
             expect_value expected (Value.Map.find_opt value subst) ) )
       ; ( "cyclic view values with fixed coordinates still check known caller contents"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_fixed_cycle" ~formals:view_formals in
         with_context attrs (fun tenv proc_desc ->
             let state, _, base, _, _ = initial_view_state tenv attrs in
             let views = View.cache_read (cell base 4) (contents base) View.empty in
             let summary =
               state
               |> Domain.set_storage_views `Pre views
               |> Domain.set_storage_views `Post views
               |> summarize attrs
             in
             let base, null, offset, width =
               (Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh ())
             in
             let caller =
               Domain.mk_initial tenv (fixture_attrs "storage_cycle_caller" ~formals:[])
               |> Domain.set_storage_views `Post
                    (View.cache_read (cell base 4) (contents null) View.empty)
               |> equal_integer base 42 |> equal_integer null 0
             in
             match apply_result tenv proc_desc attrs summary [base; offset; width] caller with
             | Pulselib.PulseSatUnsat.Unsat _, _ ->
                 ()
             | _ ->
                 assert_failure "callee equated a known null read with a nonnull input pointer" ) )
       ; ( "callee write effects invalidate overlapping caller widths"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_callee_write" ~formals:view_formals in
         with_context attrs (fun tenv proc_desc ->
             let state, key, _, offset, width = initial_view_state tenv attrs in
             let old, written = (Value.mk_fresh (), Value.mk_fresh ()) in
             let pre = View.cache_read key (contents old) View.empty in
             let narrow = {key with width= View.Width.known Z.one} in
             let post = View.write narrow (contents written) pre in
             let summary =
               state |> Domain.set_storage_views `Pre pre
               |> Domain.set_storage_views `Post post
               |> equal_integer offset 0 |> equal_integer width 4 |> summarize attrs
             in
             let base, offset, width, caller_old, half =
               ( Value.mk_fresh ()
               , Value.mk_fresh ()
               , Value.mk_fresh ()
               , Value.mk_fresh ()
               , Value.mk_fresh () )
             in
             let views =
               View.cache_read (cell base 4) (contents caller_old) View.empty
               |> View.cache_read (cell base 2) (contents half)
             in
             let caller =
               Domain.mk_initial tenv (fixture_attrs "storage_write_caller" ~formals:[])
               |> Domain.set_storage_views `Post views
               |> equal_integer offset 0 |> equal_integer width 4
             in
             let caller, subst = apply tenv proc_desc attrs summary [base; offset; width] caller in
             let views = Domain.get_storage_views caller `Post in
             expect_unknown (View.find (cell base 4) views) ;
             expect_unknown (View.find (cell base 2) views) ;
             let value = Value.Map.find_opt written subst |> Option.value_exn |> fst in
             expect_value value (View.find (cell base 1) views) ) )
       ; ( "returned pointer bindings retain caller byte coordinates"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_callee_pointer" ~formals:view_formals in
         with_context attrs (fun tenv proc_desc ->
             let state, key, base, _, _ = initial_view_state tenv attrs in
             let pointer = Value.mk_fresh () in
             let return_var = Var.of_pvar (Pvar.get_ret_pvar attrs.proc_name) in
             let state, origin = Domain.Stack.eval History.epoch return_var state in
             let state =
               Domain.Memory.add_edge Path.initial (Origin.addr_hist origin)
                 Pulselib.PulseAccess.Dereference (contents pointer) attrs.loc state
             in
             let location =
               {View.base; byte_offset= View.Offset.add key.location.byte_offset (bytes 4)}
             in
             let summary =
               state
               |> Domain.set_storage_views `Post (View.bind ~pointer location View.empty)
               |> summarize attrs
             in
             let base, offset, width = (Value.mk_fresh (), Value.mk_fresh (), Value.mk_fresh ()) in
             let caller =
               Domain.mk_initial tenv (fixture_attrs "storage_pointer_caller" ~formals:[])
             in
             let caller, subst = apply tenv proc_desc attrs summary [base; offset; width] caller in
             let pointer = Value.Map.find_opt pointer subst |> Option.value_exn |> fst in
             let location =
               View.resolve ~pointer (Domain.get_storage_views caller `Post) |> Option.value_exn
             in
             assert_bool "returned view used the callee storage base"
               (Value.equal location.base base) ;
             assert_bool "returned view lost its byte-offset expression"
               (View.Offset.equal location.byte_offset
                  (View.Offset.add (View.Offset.of_var offset) (bytes 4)) ) ) )
       ; ( "view scalar sharing is an implicit precondition, not a heap allocation"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_shared_pre" ~formals:view_formals in
         with_context attrs (fun tenv _ ->
             let state, key, base, _, _ = initial_view_state tenv attrs in
             let value = Value.mk_fresh () in
             let second = {key with width= View.Width.known Z.one} in
             let pre =
               View.cache_read key (contents value) View.empty
               |> View.cache_read second (contents value)
             in
             let summary = state |> Domain.set_storage_views `Pre pre |> summarize attrs in
             assert_bool "view-value sharing was lost from manifest/latent assumptions"
               (Domain.Summary.pre_heap_has_assumptions summary) ;
             assert_bool "sharing allocated the numeric base"
               (not (Domain.Summary.is_heap_allocated summary base)) ) )
       ; ( "zero numeric base remains feasible and unallocated in a view summary"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_null_base" ~formals:view_formals in
         with_context attrs (fun tenv _ ->
             let state, key, base, offset, width = initial_view_state tenv attrs in
             let value = Value.mk_fresh () in
             let views =
               View.bind ~pointer:base key.location View.empty
               |> View.cache_read key (contents value)
             in
             let summary =
               state
               |> Domain.set_storage_views `Pre views
               |> Domain.set_storage_views `Post views
               |> equal_integer base 0 |> equal_integer offset 0 |> equal_integer width 2
               |> summarize attrs
             in
             let formula = Domain.Summary.get_path_condition summary in
             let base = Formula.get_var_repr formula base in
             assert_bool "storage metadata made a null numeric pointer valid"
               (not (Domain.Summary.is_heap_allocated summary base)) ;
             expect_value value
               (View.find (cell base 2) (Domain.Summary.get_pre summary).storage_views) ) )
       ; ( "a joined write must not resurrect pre-state bytes"
         >:: fun _ ->
         with_read_callee "storage_joined_write" (fun caller apply_read ->
             let base, stale = (Value.mk_fresh (), Value.mk_fresh ()) in
             let caller_key = cell base 4 in
             let pre = View.cache_read caller_key (contents stale) View.empty in
             let caller = Domain.set_storage_views `Pre pre caller in
             let branch () =
               Domain.set_storage_views `Post
                 (View.write caller_key (contents (Value.mk_fresh ())) pre)
                 caller
             in
             let joined, _ =
               Pulselib.PulseJoin.join (branch (), Path.initial) (branch (), Path.initial)
             in
             assert_bool "join did not record its unknown write"
               (View.is_all_havocked (Domain.get_storage_views joined `Post)) ;
             expect_value stale (View.find caller_key (Domain.get_storage_views joined `Pre)) ;
             let _, read = apply_read base joined in
             assert_bool "the call resurrected the pre-state value after joined writes"
               (Option.exists read ~f:(fun (value, _) -> not (Value.equal value stale))) ) )
       ; ( "a callee read after a possible write does not extend the caller pre"
         >:: fun _ ->
         with_read_callee "storage_no_pre_extension" (fun caller apply_read ->
             let base = Value.mk_fresh () in
             let caller =
               Domain.set_storage_views `Post
                 (View.write (cell base 2) (contents (Value.mk_fresh ())) View.empty)
                 caller
             in
             let caller, read = apply_read base caller in
             let read = Option.value_exn read |> fst in
             expect_unknown (View.find (cell base 4) (Domain.get_storage_views caller `Pre)) ;
             expect_value read (View.find (cell base 4) (Domain.get_storage_views caller `Post)) )
         )
       ; ( "ambiguous or cyclic caller bindings must not reuse raw-base caches"
         >:: fun _ ->
         with_read_callee "storage_unresolved_read" (fun caller apply_read ->
             List.iter [ambiguous_binding; cyclic_binding] ~f:(fun bind ->
                 let pointer, stale = (Value.mk_fresh (), Value.mk_fresh ()) in
                 let views =
                   View.cache_read (cell pointer 4) (contents stale) View.empty |> bind ~pointer
                 in
                 expect_unknown (View.resolve_root ~pointer views) ;
                 let caller = Domain.set_storage_views `Post views caller in
                 let caller, read = apply_read pointer caller in
                 assert_bool "an unresolved coordinate reused a raw-base cache"
                   (Option.exists read ~f:(fun (value, _) -> not (Value.equal value stale))) ;
                 let read = Option.value_exn read |> fst in
                 let cached views =
                   View.fold_cells views ~init:false ~f:(fun found _ contents ->
                       found || Option.exists contents ~f:(fun (value, _) -> Value.equal value read) )
                 in
                 assert_bool "an unresolved coordinate populated a cache"
                   (not
                      ( cached (Domain.get_storage_views caller `Post)
                      || cached (Domain.get_storage_views caller `Pre) ) ) ) ) )
       ; ( "unresolved callee write coordinates invalidate every caller view"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_unresolved_write" ~formals:view_formals in
         with_context attrs (fun tenv proc_desc ->
             let state, _, callee_base, _, _ = initial_view_state tenv attrs in
             let written = Value.mk_fresh () in
             let summary =
               state
               |> Domain.set_storage_views `Post
                    (View.write (cell callee_base 4) (contents written) View.empty)
               |> summarize attrs
             in
             let call bind =
               let pointer, unrelated = (Value.mk_fresh (), Value.mk_fresh ()) in
               let views =
                 View.cache_read (cell unrelated 4) (contents (Value.mk_fresh ())) View.empty
                 |> bind ~pointer
               in
               let caller =
                 Domain.mk_initial tenv
                   (fixture_attrs "storage_unresolved_write_caller" ~formals:[])
                 |> Domain.set_storage_views `Post views
               in
               let caller, subst =
                 apply tenv proc_desc attrs summary
                   [pointer; Value.mk_fresh (); Value.mk_fresh ()]
                   caller
               in
               (Domain.get_storage_views caller `Post, subst, pointer)
             in
             List.iter [ambiguous_binding; cyclic_binding] ~f:(fun bind ->
                 let views, _, _ = call bind in
                 assert_bool "an unresolved write left caller views valid"
                   (View.is_all_havocked views) ) ;
             let first = Value.mk_fresh () in
             let unique ~pointer views =
               View.bind ~pointer {base= first; byte_offset= bytes 1} views
             in
             let views, subst, _ = call unique in
             assert_bool "a resolved write invalidated every view"
               (not (View.is_all_havocked views)) ;
             let value = Value.Map.find_opt written subst |> Option.value_exn |> fst in
             expect_value value (View.find (cell ~offset:(bytes 1) first 4) views) ) )
       ; ( "unknown effects through unresolved pointers invalidate every view"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_unresolved_havoc" ~formals:[] in
         with_context attrs (fun tenv _ ->
             let pointer = Value.mk_fresh () in
             let views =
               View.cache_read
                 (cell (Value.mk_fresh ()) 4)
                 (contents (Value.mk_fresh ()))
                 View.empty
             in
             let havoc views =
               Domain.mk_initial tenv attrs
               |> Domain.set_storage_views `Post views
               |> Domain.havoc_storage_views pointer
               |> fun state -> Domain.get_storage_views state `Post
             in
             List.iter [ambiguous_binding; cyclic_binding] ~f:(fun bind ->
                 assert_bool "an unresolved pointer left views valid"
                   (View.is_all_havocked (havoc (bind ~pointer views))) ) ;
             let unique =
               View.bind ~pointer {base= Value.mk_fresh (); byte_offset= bytes 1} views
             in
             assert_bool "a resolved pointer invalidated every view"
               (not (View.is_all_havocked (havoc unique))) ) )
       ; ( "payloads stored before storage views are read with empty views and reused"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_legacy_callee" ~formals:view_formals in
         with_context attrs (fun tenv proc_desc ->
             let state, _, _, _, _ = initial_view_state tenv attrs in
             let summary = summarize attrs state in
             let blob = Marshal.to_string (pulse_payload (legacy_layout summary)) [Closures] in
             let check_upgraded what upgraded =
               let pre = Domain.Summary.get_pre upgraded in
               let post = Domain.Summary.get_post upgraded in
               assert_bool
                 (what ^ ": a three-field state survived")
                 (Int.equal (Obj.size (Obj.repr pre)) 4 && Int.equal (Obj.size (Obj.repr post)) 4) ;
               assert_bool (what ^ ": views were not empty")
                 (View.is_empty pre.storage_views && View.is_empty post.storage_views) ;
               assert_bool
                 (what ^ ": the stored heap changed")
                 ( Memory.equal pre.heap (Domain.Summary.get_pre summary).heap
                 && Memory.equal post.heap (Domain.Summary.get_post summary).heap )
             in
             let loaded =
               Payloads.SQLite.deserialize_pulse_payload_opt (Sqlite3.Data.BLOB blob)
               |> SafeLazy.force_option |> Option.value_exn |> first_state
             in
             check_upgraded "load" loaded ;
             let _, merge =
               Payloads.SQLite.serialize ~proc_name:attrs.ProcAttributes.proc_name Payloads.empty
             in
             let merged =
               match
                 List.nth_exn
                   (merge ~old_pulse_payload:(Some (Sqlite3.Data.BLOB blob)))
                   (PayloadId.Variants.to_rank PayloadId.Pulse)
               with
               | Sqlite3.Data.BLOB merged ->
                   first_state (Marshal.from_string merged 0)
               | _ ->
                   assert_failure "the merge dropped the stored Pulse payload"
             in
             check_upgraded "merge" merged ;
             let caller =
               Domain.mk_initial tenv (fixture_attrs "storage_legacy_caller" ~formals:[])
             in
             let caller, _ =
               apply tenv proc_desc attrs loaded
                 [Value.mk_fresh (); Value.mk_fresh (); Value.mk_fresh ()]
                 caller
             in
             assert_bool "reusing a stored payload produced views"
               (View.is_empty (Domain.get_storage_views caller `Post)) ) )
       ; ( "control: with no write a callee read extends the caller pre"
         >:: fun _ ->
         with_read_summary "storage_r2_control" (fun ~tenv:_ ~proc_desc:_ run _ ->
             let _, extended = run (fun _ _ caller -> caller) in
             assert_bool "the fixture cannot observe a pre extension" extended ) )
       ; ( "control: a native write made while views exist blocks the pre extension"
         >:: fun _ ->
         with_read_summary "storage_r2_write_with_views" (fun ~tenv:_ ~proc_desc:_ run _ ->
             let empty_before, extended =
               run (fun attrs base caller -> with_unrelated_view caller |> native_write attrs base)
             in
             assert_bool "fixture: views were expected before the call" (not empty_before) ;
             assert_bool "a recorded native write still let the read extend the caller pre"
               (not extended) ) )
       ; ( "a native write made before any view exists blocks the pre extension"
         >:: fun _ ->
         with_read_summary "storage_r2_write_without_views" (fun ~tenv:_ ~proc_desc:_ run _ ->
             let empty_before, extended = run native_write in
             assert_bool "fixture: no views were expected before the call" empty_before ;
             assert_bool
               "the caller wrote *data natively, then a callee read of (data,0,4) was recorded in \
                the caller pre as entry contents"
               (not extended) ) )
       ; ( "an unknown call made before any view exists blocks the pre extension"
         >:: fun _ ->
         with_read_summary "storage_r2_unknown_without_views" (fun ~tenv:_ ~proc_desc:_ run _ ->
             let empty_before, extended =
               run (fun _ base caller -> Domain.apply_unknown_effect History.epoch base caller)
             in
             assert_bool "fixture: no views were expected before the call" empty_before ;
             assert_bool
               "an unknown call havocked data, then a callee read of (data,0,4) was recorded in \
                the caller pre as entry contents"
               (not extended) ) )
       ; ( "control: when the write is recorded the grand-caller does not bind the read to its \
            entry bytes"
         >:: fun _ ->
         with_read_summary "storage_r2_consequence_control" (fun ~tenv ~proc_desc _ run_full ->
             assert_bool "a recorded write still bound the read to the entry bytes"
               (not
                  (grand_caller_binds ~tenv ~proc_desc run_full (fun attrs base caller ->
                       with_unrelated_view caller |> native_write attrs base ) ) ) ) )
       ; ( "the caller's post-write read is not bound to the grand-caller's entry bytes"
         >:: fun _ ->
         with_read_summary "storage_r2_consequence" (fun ~tenv ~proc_desc _ run_full ->
             assert_bool
               "the caller overwrote *data before its callee read (data,0,4), yet the grand-caller \
                bound that read to its cached entry contents of (x,0,4)"
               (not (grand_caller_binds ~tenv ~proc_desc run_full native_write)) ) )
       ; ( "a model write through set_post_edges blocks the pre extension"
         >:: fun _ ->
         with_read_summary "storage_model_write" (fun ~tenv:_ ~proc_desc:_ run _ ->
             let edges =
               Memory.Edges.add Pulselib.PulseAccess.Dereference
                 (contents (Value.mk_fresh ()))
                 Memory.Edges.empty
             in
             let empty_before, extended =
               run (fun _ base caller -> Domain.set_post_edges base edges caller)
             in
             assert_bool "fixture: no views were expected before the call" empty_before ;
             assert_bool "a model write let the read extend the caller pre" (not extended) ) )
       ; ( "a join keeps an unrecorded write of either branch"
         >:: fun _ ->
         with_read_summary "storage_joined_unrecorded" (fun ~tenv:_ ~proc_desc:_ run _ ->
             let empty_before, extended =
               run (fun attrs base caller ->
                   let written = native_write attrs base caller in
                   fst (Pulselib.PulseJoin.join (caller, Path.initial) (written, Path.initial)) )
             in
             assert_bool "fixture: no views were expected before the call" empty_before ;
             assert_bool "a branch's write was lost by the join" (not extended) ) )
       ; ( "a callee's writes its relation could not describe reach the caller"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_callee_unrecorded" ~formals:view_formals in
         with_context attrs (fun tenv proc_desc ->
             let state, _, callee_base, _, _ = initial_view_state tenv attrs in
             let views =
               View.cache_read (cell callee_base 4) (contents (Value.mk_fresh ())) View.empty
             in
             let summary post =
               state
               |> Domain.set_storage_views `Pre views
               |> Domain.set_storage_views `Post post
               |> summarize attrs
             in
             let untouched_after summary =
               let base = Value.mk_fresh () in
               let caller =
                 Domain.mk_initial tenv
                   (fixture_attrs "storage_callee_unrecorded_caller" ~formals:[])
               in
               let caller, _ =
                 apply tenv proc_desc attrs summary
                   [base; Value.mk_fresh (); Value.mk_fresh ()]
                   caller
               in
               View.untouched (cell (Value.mk_fresh ()) 4) (Domain.get_storage_views caller `Post)
             in
             assert_bool "control: a callee read alone counted as a write"
               (untouched_after (summary views)) ;
             assert_bool "the callee's unrecorded write did not reach the caller"
               (not (untouched_after (summary (View.note_unrecorded_write views)))) ) )
       ; ( "payloads with views keep them through both read points"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_views_round_trip" ~formals:view_formals in
         with_context attrs (fun tenv _ ->
             let state, key, base, _, _ = initial_view_state tenv attrs in
             let pre =
               View.bind ~pointer:base key.location View.empty
               |> View.cache_read key (contents (Value.mk_fresh ()))
             in
             let post = View.write (cell base 1) (contents (Value.mk_fresh ())) pre in
             let summary =
               state |> Domain.set_storage_views `Pre pre
               |> Domain.set_storage_views `Post post
               |> summarize attrs
             in
             let expected_pre = (Domain.Summary.get_pre summary).storage_views in
             let expected_post = (Domain.Summary.get_post summary).storage_views in
             assert_bool "fixture: the summary lost its views"
               (not (View.is_empty expected_pre || View.is_empty expected_post)) ;
             let blob = Marshal.to_string (pulse_payload summary) [Closures] in
             List.iter (read_back ~proc_name:attrs.ProcAttributes.proc_name blob)
               ~f:(fun (what, payload) ->
                 let read = first_state payload in
                 assert_bool
                   (what ^ ": stored views were dropped or changed")
                   ( View.equal expected_pre (Domain.Summary.get_pre read).storage_views
                   && View.equal expected_post (Domain.Summary.get_post read).storage_views ) ) ) )
       ; ( "every stored disjunct kind and specialization is read with empty views"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_legacy_kinds" ~formals:view_formals in
         with_context attrs (fun tenv _ ->
             let state, _, _, _, _ = initial_view_state tenv attrs in
             let summary = summarize attrs state in
             let blob =
               Marshal.to_string
                 (payload_with_every_disjunct_kind (legacy_layout summary))
                 [Closures]
             in
             List.iter (read_back ~proc_name:attrs.ProcAttributes.proc_name blob)
               ~f:(fun (what, payload) ->
                 let states = payload_states payload in
                 assert_bool
                   (what ^ ": a disjunct or specialization was lost")
                   (Int.equal (List.length states) 4) ;
                 List.iter states ~f:(fun state ->
                     let pre = Domain.Summary.get_pre state in
                     let post = Domain.Summary.get_post state in
                     assert_bool
                       (what ^ ": a three-field state survived")
                       ( Int.equal (Obj.size (Obj.repr pre)) 4
                       && Int.equal (Obj.size (Obj.repr post)) 4 ) ;
                     assert_bool (what ^ ": views were not empty")
                       (View.is_empty pre.storage_views && View.is_empty post.storage_views) ) ) )
         )
       ; ( "the summary export counts views it cannot encode as omitted"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_export" ~formals:view_formals in
         with_context attrs (fun tenv _ ->
             let state, key, _, _, _ = initial_view_state tenv attrs in
             let ctx : Absint.SummaryExportCommon.ctx =
               { tenv= Some tenv
               ; formals= List.map view_formals ~f:(fun (name, typ, _) -> (name, typ))
               ; ret_type= StdTyp.void
               ; global_type= (fun _ -> None)
               ; register_record= Typ.Name.to_string }
             in
             let omits_views summary =
               let section = Pulselib.PulseSummaryExport.export ctx (pulse_payload summary) in
               List.exists section.disjuncts
                 ~f:(fun (disjunct : ATDGenerated.Jsonsummary_t.disjunct) ->
                   List.Assoc.mem disjunct.omitted ~equal:String.equal "storage_views" )
             in
             let views = View.cache_read key (contents (Value.mk_fresh ())) View.empty in
             assert_bool "a disjunct without views was counted as omitting views"
               (not (omits_views (summarize attrs state))) ;
             assert_bool "a disjunct with views was exported as complete"
               (omits_views
                  ( state
                  |> Domain.set_storage_views `Pre views
                  |> Domain.set_storage_views `Post views
                  |> summarize attrs ) ) ) )
       ; ( "a model write through set_post_cell blocks the pre extension"
         >:: fun _ ->
         with_read_summary "storage_model_cell_write" (fun ~tenv:_ ~proc_desc:_ run _ ->
             let edges =
               Memory.Edges.add Pulselib.PulseAccess.Dereference
                 (contents (Value.mk_fresh ()))
                 Memory.Edges.empty
             in
             let empty_before, extended =
               run (fun (attrs : ProcAttributes.t) base caller ->
                   Domain.set_post_cell Path.initial (contents base)
                     (edges, Pulselib.PulseAttribute.Attributes.empty)
                     attrs.loc caller )
             in
             assert_bool "fixture: no views were expected before the call" empty_before ;
             assert_bool "a model write through set_post_cell let the read extend the caller pre"
               (not extended) ) )
       ; ( "a join keeps the left branch's unrecorded write when neither side is returned as is"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_join_left" ~formals:[] in
         with_context attrs (fun tenv _ ->
             let key = cell (Value.mk_fresh ()) 4 in
             let branch ~flagged =
               let views = View.cache_read key (contents (Value.mk_fresh ())) View.empty in
               Domain.mk_initial tenv attrs
               |> Domain.set_storage_views `Post
                    (if flagged then View.note_unrecorded_write views else views)
             in
             let joined_untouched lhs rhs =
               assert_bool "fixture: the branches' views are equal"
                 (not
                    (View.equal
                       (Domain.get_storage_views lhs `Post)
                       (Domain.get_storage_views rhs `Post) ) ) ;
               let joined, _ = Pulselib.PulseJoin.join (lhs, Path.initial) (rhs, Path.initial) in
               View.untouched key (Domain.get_storage_views joined `Post)
             in
             assert_bool "control: a join of unflagged branches counted as a write"
               (joined_untouched (branch ~flagged:false) (branch ~flagged:false)) ;
             assert_bool "the left branch's unrecorded write was lost by the join"
               (not (joined_untouched (branch ~flagged:true) (branch ~flagged:false))) ;
             assert_bool "the right branch's unrecorded write was lost by the join"
               (not (joined_untouched (branch ~flagged:false) (branch ~flagged:true))) ) )
       ; ( "control: a callee that writes nothing leaves the caller's bytes untouched"
         >:: fun _ ->
         with_read_summary "storage_callee_writes_nothing" (fun ~tenv ~proc_desc run _ ->
             let empty_before, extended = run (call_writer ~tenv ~proc_desc ~write:false) in
             assert_bool "fixture: no views were expected before the read" empty_before ;
             assert_bool "control: the read did not extend the caller pre" extended ) )
       ; ( "control: the flag on a non-empty callee relation reaches the caller"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_flag_nonempty" ~formals:view_formals in
         with_context attrs (fun tenv proc_desc ->
             let state, _, callee_base, _, _ = initial_view_state tenv attrs in
             let views =
               View.cache_read (cell callee_base 4) (contents (Value.mk_fresh ())) View.empty
               |> View.note_unrecorded_write
             in
             let summary =
               state
               |> Domain.set_storage_views `Pre views
               |> Domain.set_storage_views `Post views
               |> summarize attrs
             in
             let caller =
               Domain.mk_initial tenv (fixture_attrs "storage_flag_nonempty_caller" ~formals:[])
             in
             let caller, _ =
               apply tenv proc_desc attrs summary
                 [Value.mk_fresh (); Value.mk_fresh (); Value.mk_fresh ()]
                 caller
             in
             assert_bool "control: a non-empty flagged callee relation did not reach the caller"
               (not
                  (View.untouched
                     (cell (Value.mk_fresh ()) 4)
                     (Domain.get_storage_views caller `Post) ) ) ) )
       ; ( "the flag on an empty callee relation reaches the caller"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_flag_empty" ~formals:view_formals in
         with_context attrs (fun tenv proc_desc ->
             let state, _, _, _, _ = initial_view_state tenv attrs in
             let summary =
               state
               |> Domain.set_storage_views `Post (View.note_unrecorded_write View.empty)
               |> summarize attrs
             in
             assert_bool "fixture: summary lost the flag"
               (not
                  (View.untouched
                     (cell (Value.mk_fresh ()) 4)
                     (Domain.Summary.get_post summary).storage_views ) ) ;
             let caller =
               Domain.mk_initial tenv (fixture_attrs "storage_flag_empty_caller" ~formals:[])
             in
             let caller, _ =
               apply tenv proc_desc attrs summary
                 [Value.mk_fresh (); Value.mk_fresh (); Value.mk_fresh ()]
                 caller
             in
             assert_bool
               "the callee's relation was empty but flagged; after the call the caller's bytes \
                still count as untouched"
               (not
                  (View.untouched
                     (cell (Value.mk_fresh ()) 4)
                     (Domain.get_storage_views caller `Post) ) ) ) )
       ; ( "a callee's write through data+1 blocks a later callee read from extending the caller pre"
         >:: fun _ ->
         with_read_summary "storage_callee_write_then_read" (fun ~tenv ~proc_desc run _ ->
             let empty_before, extended = run (call_writer ~tenv ~proc_desc ~write:true) in
             assert_bool "fixture: no views were expected before the read" empty_before ;
             assert_bool
               "writer(data) wrote *(data+1), then a callee read of (data,0,4) was recorded in the \
                caller pre as entry contents"
               (not extended) ) )
       ; ( "the grand-caller does not bind a read made after a callee write to its entry bytes"
         >:: fun _ ->
         with_read_summary "storage_callee_write_consequence" (fun ~tenv ~proc_desc _ run_full ->
             assert_bool
               "the caller called writer(data), which wrote *(data+1), before its callee read \
                (data,0,4), yet the grand-caller bound that read to its cached entry contents of \
                (x,0,4)"
               (not
                  (grand_caller_binds ~tenv ~proc_desc run_full
                     (call_writer ~tenv ~proc_desc ~write:true) ) ) ) )
       ; ( "control: with no write between them a second callee read reuses the first"
         >:: fun _ ->
         assert_bool "control: the caller's cached bytes were not reused"
           (reread "storage_reread_control" (fun ~tenv ~proc_desc ->
                call_writer ~tenv ~proc_desc ~write:false ) ) )
       ; ( "a callee write through data+1 (empty callee relation) invalidates the caller's cached \
            bytes"
         >:: fun _ ->
         assert_bool
           "writer(data) wrote *(data+1) between two callee reads of (data,0,4), yet the second \
            read reused the first read's value"
           (not
              (reread "storage_reread_after_write" (fun ~tenv ~proc_desc ->
                   call_writer ~tenv ~proc_desc ~write:true ) ) ) )
       ; ( "a callee write through data+1 (non-empty flagged callee relation) invalidates the \
            caller's cached bytes"
         >:: fun _ ->
         assert_bool
           "writer(data) wrote *(data+1), then read (data,8,4), between two callee reads of \
            (data,0,4), yet the second read reused the first read's value"
           (not (reread "storage_reread_after_write_nonempty" call_writer_then_read)) )
       ; ( "control: a bound derived write survives summary creation"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_derived_bound_summary" ~formals:[] in
         with_context attrs (fun tenv _ ->
             let _, base, summary = derived_writer_summary ~tenv ~bound:true in
             let post = (Domain.Summary.get_post summary).storage_views in
             assert_bool
               (Format.asprintf "control: the summary forgot the write; post=%a" View.pp post)
               (not (View.untouched (cell base 4) post)) ) )
       ; ( "an unbound derived write in a non-empty relation survives summary creation"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_derived_unbound_summary" ~formals:[] in
         with_context attrs (fun tenv _ ->
             let _, base, summary = derived_writer_summary ~tenv ~bound:false in
             let post = (Domain.Summary.get_post summary).storage_views in
             assert_bool
               (Format.asprintf
                  "writer(data) read (data,8,4), then wrote *(data+1); its summary's relation says \
                   (data,0,4) is untouched; post=%a"
                  View.pp post )
               (not (View.untouched (cell base 4) post)) ) )
       ; ( "control: a bound derived write invalidates the caller's cached bytes"
         >:: fun _ ->
         assert_bool "control: the caller's cached bytes were reused after a recorded write"
           (not
              (reread "storage_derived_reread_bound" (fun ~tenv ~proc_desc ->
                   call_derived_writer ~tenv ~proc_desc ~bound:true ) ) ) )
       ; ( "an unbound derived write (non-empty callee relation) invalidates the caller's cached \
            bytes"
         >:: fun _ ->
         assert_bool
           "writer(data) read (data,8,4), then wrote *(data+1), between two callee reads of \
            (data,0,4), yet the second read reused the first read's value"
           (not
              (reread "storage_derived_reread" (fun ~tenv ~proc_desc ->
                   call_derived_writer ~tenv ~proc_desc ~bound:false ) ) ) )
       ; ( "control: after a bound derived write a callee read does not extend the caller pre"
         >:: fun _ ->
         with_read_summary "storage_derived_pre_bound" (fun ~tenv ~proc_desc run _ ->
             let _, extended = run (call_derived_writer ~tenv ~proc_desc ~bound:true) in
             assert_bool "control: the read extended the caller pre after a recorded write"
               (not extended) ) )
       ; ( "after an unbound derived write a callee read does not extend the caller pre"
         >:: fun _ ->
         with_read_summary "storage_derived_pre" (fun ~tenv ~proc_desc run _ ->
             let _, extended = run (call_derived_writer ~tenv ~proc_desc ~bound:false) in
             assert_bool
               "writer(data) read (data,8,4), then wrote *(data+1); a later callee read of \
                (data,0,4) was recorded in the caller pre as entry contents"
               (not extended) ) )
       ; ( "the grand-caller does not bind a read made after an unbound derived write to its entry \
            bytes"
         >:: fun _ ->
         with_read_summary "storage_derived_consequence" (fun ~tenv ~proc_desc _ run_full ->
             assert_bool
               "the caller called writer(data), which read (data,8,4) and wrote *(data+1), before \
                its callee read (data,0,4), yet the grand-caller bound that read to its cached \
                entry contents of (x,0,4)"
               (not
                  (grand_caller_binds ~tenv ~proc_desc run_full
                     (call_derived_writer ~tenv ~proc_desc ~bound:false) ) ) ) )
       ; ( "control: dropping a dead binding at summary creation is not a write"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_dead_binding_summary_control" ~formals:[] in
         with_context attrs (fun tenv _ ->
             let _, base, summary = dead_binding_writer_summary ~tenv ~write:false in
             let post = (Domain.Summary.get_post summary).storage_views in
             assert_bool
               (Format.asprintf "control: dropping a dead binding flagged a write; post=%a" View.pp
                  post )
               (View.untouched (cell base 4) post) ) )
       ; ( "control: a callee that only drops a dead binding lets a second callee read reuse the \
            first"
         >:: fun _ ->
         assert_bool "control: the caller's cached bytes were not reused"
           (reread "storage_dead_binding_reread_control" (fun ~tenv ~proc_desc ->
                call_dead_binding_writer ~tenv ~proc_desc ~write:false ) ) )
       ; ( "a write whose dropped havocked base empties the relation survives summary creation"
         >:: fun _ ->
         let attrs = fixture_attrs "storage_dead_binding_summary" ~formals:[] in
         with_context attrs (fun tenv _ ->
             let _, base, summary = dead_binding_writer_summary ~tenv ~write:true in
             let post = (Domain.Summary.get_post summary).storage_views in
             assert_bool
               (Format.asprintf
                  "writer(data) wrote *(data+1) while its relation held only a dead binding; its \
                   summary's empty relation says (data,0,4) is untouched; post=%a"
                  View.pp post )
               (not (View.untouched (cell base 4) post)) ) )
       ; ( "a write that only an empty summary relation records invalidates the caller's cached \
            bytes"
         >:: fun _ ->
         assert_bool
           "writer(data) wrote *(data+1) while its relation held only a dead binding, between two \
            callee reads of (data,0,4), yet the second read reused the first read's value"
           (not
              (reread "storage_dead_binding_reread" (fun ~tenv ~proc_desc ->
                   call_dead_binding_writer ~tenv ~proc_desc ~write:true ) ) ) )
       ; ( "after a write that only an empty summary relation records a callee read does not \
            extend the caller pre"
         >:: fun _ ->
         with_read_summary "storage_dead_binding_pre" (fun ~tenv ~proc_desc run _ ->
             let _, extended = run (call_dead_binding_writer ~tenv ~proc_desc ~write:true) in
             assert_bool
               "writer(data) wrote *(data+1) while its relation held only a dead binding; a later \
                callee read of (data,0,4) was recorded in the caller pre as entry contents"
               (not extended) ) )
       ; ( "the grand-caller does not bind a read made after a write that only an empty summary \
            relation records to its entry bytes"
         >:: fun _ ->
         with_read_summary "storage_dead_binding_consequence" (fun ~tenv ~proc_desc _ run_full ->
             assert_bool
               "the caller called writer(data), which wrote *(data+1) while its relation held only \
                a dead binding, before its callee read (data,0,4), yet the grand-caller bound that \
                read to its cached entry contents of (x,0,4)"
               (not
                  (grand_caller_binds ~tenv ~proc_desc run_full
                     (call_dead_binding_writer ~tenv ~proc_desc ~write:true) ) ) ) )
       ; ( "known imprecision: a store to a callee's own local counts as a write in its summary"
         >:: fun _ ->
         (* The store cannot reach the caller's storage: inside the callee, [havoc_storage_views]
            knows that [buf] is local and keeps the read of [data]. The summary loses that: on an
            empty relation the store is only marked, and on a non-empty one [filter] drops [buf],
            which is dead, and keeps the write. Either way a caller of the summary forgets its cached
            bytes. Sound, but skipping writes to local storage where they are recorded would be more
            precise. *)
         let attrs = fixture_attrs "storage_local_writer_summary" ~formals:[] in
         with_context attrs (fun tenv _ ->
             List.iter [false; true] ~f:(fun read ->
                 let post, base = local_writer_summary ~tenv ~read in
                 assert_bool
                   (Format.asprintf
                      "read=%b: the summary no longer counts writer(data)'s store into its own \
                       local as a write; if that is intended, make this a precision test; post=%a"
                      read View.pp post )
                   (not (View.untouched (cell base 4) post)) ) ) ) ]


let tests = "PulseStorageViewTests" >::: [cache_tests; state_tests]
