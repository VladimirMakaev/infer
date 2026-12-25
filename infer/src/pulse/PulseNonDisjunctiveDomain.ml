(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module IRAttributes = Attributes
open PulseBasicInterface
module AbductiveDomain = PulseAbductiveDomain
module BaseMemory = PulseBaseMemory
module BaseStack = PulseBaseStack
module DecompilerExpr = PulseDecompilerExpr
module ExecutionDomain = PulseExecutionDomain
module PathContext = PulsePathContext

(** Unnecessary copies are tracked in two places:

    - In non-disjunctive domain (here), we keep track of a map from (copy var, source address
      (optional)) -> Modified/ Copied heap snapshot
    - In attributes ({!PulseBaseAddressAttributes}) of each disjunct where we keep track of
    - source address -> copy var ({!CopiedVar})
    - copy address -> source address ({!SourceOriginOfCopy})

    In order to determine if a source/copy variable is modified,

    - When a source variable goes out of scope, we first lookup the CopiedVar from the attributes of
      source address and then lookup the snapshot from the non-disjunctive domain
    - When a copy variable goes out of scope, we first lookup the corresponding source address which
      we can then use to loopkup the snapshot from the non-disjunctive domain

    Then we compare the snapshot heap with the current heap (see {!PulseNonDisjunctiveOperations}.)
*)
open AbstractDomain.Types

module MakeDomainFromTotalOrder (M : AbstractDomain.Comparable) = struct
  type t = M.t

  let leq ~lhs ~rhs = M.leq ~lhs ~rhs

  (* NOTE: This [join] definition is incorrect when given arguments do not have a total order. Make sure
     that the function is always applied to the arguments that have a total order. *)
  let join x y = if leq ~lhs:x ~rhs:y then y else x

  let widen ~prev ~next ~num_iters:_ = join prev next

  let pp fmt = M.pp fmt
end

type copy_spec_t =
  | Copied of
      { source_typ: Typ.t option
      ; source_opt: DecompilerExpr.source_expr option
      ; node: Procdesc.Node.t
      ; location: Location.t
      ; copied_location: (Procname.t * Location.t) option
      ; heap: BaseMemory.t
      ; from: Attribute.CopyOrigin.t
      ; timestamp: Timestamp.t }
  | Modified of
      { source_typ: Typ.t option
      ; source_opt: DecompilerExpr.source_expr option
      ; node: Procdesc.Node.t
      ; location: Location.t
      ; copied_location: (Procname.t * Location.t) option
      ; from: Attribute.CopyOrigin.t
      ; copied_timestamp: Timestamp.t }
[@@deriving equal]

module CopySpec = MakeDomainFromTotalOrder (struct
  type t = copy_spec_t [@@deriving equal]

  let leq ~lhs ~rhs =
    match (lhs, rhs) with
    | Copied _, _ ->
        true
    | Modified _, Copied _ ->
        false
    | Modified _, Modified _ ->
        true


  let pp fmt = function
    | Copied {source_typ; heap; location; from; timestamp} ->
        Format.fprintf fmt "@[%a (value of type %a) at %a@ with heap= %a@ (timestamp: %d)@]"
          Attribute.CopyOrigin.pp from
          (Pp.option (Typ.pp Pp.text))
          source_typ Location.pp location BaseMemory.pp heap
          (timestamp :> int)
    | Modified _ ->
        Format.fprintf fmt "modified"
end)

module CopyVar = struct
  type t =
    { copied_into: Attribute.CopiedInto.t
    ; source_addr_opt: AbstractValue.t option
    ; copy_addr_opt: AbstractValue.t option }
  [@@deriving compare]

  let pp fmt {copied_into; source_addr_opt} =
    match source_addr_opt with
    | Some source_addr ->
        Format.fprintf fmt "%a copied with source_addr %a" Attribute.CopiedInto.pp copied_into
          AbstractValue.pp source_addr
    | None ->
        Format.fprintf fmt "%a copied" Attribute.CopiedInto.pp copied_into
end

type parameter_spec_t =
  | Unmodified of {typ: Typ.t; location: Location.t; heap: BaseMemory.t}
  | Modified
[@@deriving equal]

module ParameterSpec = MakeDomainFromTotalOrder (struct
  type t = parameter_spec_t [@@deriving equal]

  let leq ~lhs ~rhs =
    match (lhs, rhs) with
    | Unmodified _, _ ->
        true
    | Modified, Unmodified _ ->
        false
    | Modified, Modified ->
        true


  let pp fmt = function
    | Unmodified {typ; heap; location} ->
        Format.fprintf fmt "@[const refable (value of type %a) at %a@ with heap= %a@]"
          (Typ.pp Pp.text) typ Location.pp location BaseMemory.pp heap
    | Modified ->
        Format.fprintf fmt "modified"
end)

module ParameterVar = struct
  type t = Var.t [@@deriving compare]

  let pp fmt = Var.pp fmt
end

module DestructorChecked = AbstractDomain.FiniteSet (Var)

module Captured = struct
  include
    AbstractDomain.FiniteMultiMap
      (struct
        include Pvar

        let pp = Pvar.pp Pp.text
      end)
      (struct
        type t = CapturedVar.capture_mode [@@deriving compare]

        let pp f x = F.pp_print_string f (CapturedVar.string_of_capture_mode x)
      end)

  let mem_var var x =
    match (var : Var.t) with ProgramVar pvar -> mem pvar x | LogicalVar _ -> false


  let is_captured_by_ref var x =
    match (var : Var.t) with
    | ProgramVar pvar ->
        find_all pvar x
        |> List.exists ~f:(fun mode -> CapturedVar.equal_capture_mode mode ByReference)
    | LogicalVar _ ->
        false
end

module CopyMap = struct
  include AbstractDomain.Map (CopyVar) (CopySpec)

  let remove_var var x =
    filter
      (fun {copied_into} _ ->
        match copied_into with
        | IntoVar {copied_var} | IntoIntermediate {copied_var} ->
            not (Var.equal var copied_var)
        | IntoField _ ->
            true )
      x
end

module ParameterMap = AbstractDomain.Map (ParameterVar) (ParameterSpec)

(** the copies into variables that reached the end of their scope on a path where they were made *)
module ReachedEnd = AbstractDomain.FiniteSet (CopyVar)

(** the intermediates whose source is used by another argument of the call they are passed to *)
module SharedIntermediates = AbstractDomain.FiniteSet (Var)

module Locked = AbstractDomain.BooleanOr
module TrackedLoc = AbstractDomain.FiniteMultiMap (Location) (Timestamp)

module CapturedSource = struct
  type t = {source: AbstractValue.t; location: Location.t; timestamp: Timestamp.t}
  [@@deriving compare]

  let pp fmt {source; location; timestamp} =
    F.fprintf fmt "%a at %a (timestamp: %d)" AbstractValue.pp source Location.pp location
      (timestamp :> int)
end

module CapturedSources = AbstractDomain.FiniteSet (CapturedSource)
module ClosureCaptures = AbstractDomain.FiniteMultiMap (AbstractValue) (CapturedSource)
module EscapedCopies = AbstractDomain.FiniteSet (CopyVar)

(** The value domain [Val] is conceptually a collection, i.e. a set or a map, that has a bottom
    value and an element can be added to it, e.g. using [f_add_v] in the [add] function. *)
module MakeMapToCollection
    (Key : PrettyPrintable.PrintableOrderedType)
    (Val : AbstractDomain.WithBottom) =
struct
  include AbstractDomain.Map (Key) (Val)

  let value_with_bottom = Option.value ~default:Val.bottom

  let find k x = find_opt k x |> value_with_bottom

  let add k f_add_v x = update k (fun v_opt -> Some (f_add_v (value_with_bottom v_opt))) x
end

module MakeSetWithTrackedLoc (Key : PrettyPrintable.PrintableOrderedType) = struct
  include MakeMapToCollection (Key) (TrackedLoc)

  let add k loc timestamp map = add k (TrackedLoc.add loc timestamp) map
end

module Loads = struct
  module IdentToVars = AbstractDomain.FiniteMultiMap (Ident) (Var)
  module LoadedVars = MakeSetWithTrackedLoc (Var)
  include AbstractDomain.PairWithBottom (IdentToVars) (LoadedVars)

  let add loc timestamp ident var (ident_to_vars, loaded_vars) =
    (IdentToVars.add ident var ident_to_vars, LoadedVars.add var loc timestamp loaded_vars)


  let get_all ident (ident_to_vars, _) = IdentToVars.find_all ident ident_to_vars

  let add_use loc timestamp var (ident_to_vars, loaded_vars) =
    (ident_to_vars, LoadedVars.add var loc timestamp loaded_vars)


  let is_loaded var (_, loaded_vars) = LoadedVars.mem var loaded_vars

  let get_loaded_locations var (_, loaded_vars) = LoadedVars.find var loaded_vars
end

module PVar = struct
  type t = Pvar.t [@@deriving compare]

  let pp = Pvar.pp Pp.text
end

module Stores = MakeSetWithTrackedLoc (PVar)

module CalleeWithUnknown = struct
  type t = V of {copy_tgt: Exp.t option; callee: Procname.t} | Unknown [@@deriving compare]

  let pp_copy_tgt f copy_tgt = Option.iter copy_tgt ~f:(fun tgt -> F.fprintf f "(%a)" Exp.pp tgt)

  let pp f = function
    | V {copy_tgt; callee} ->
        F.fprintf f "%a%a" Procname.pp callee pp_copy_tgt copy_tgt
    | Unknown ->
        F.pp_print_string f "unknown"


  let of_call (call_exp : Exp.t) actuals =
    match call_exp with
    | Const (Cfun callee) | Closure {name= callee} ->
        let copy_tgt =
          match actuals with
          | (tgt, _) :: _
            when Option.exists (IRAttributes.load callee) ~f:(fun attrs ->
                     attrs.ProcAttributes.is_cpp_copy_ctor
                     || attrs.ProcAttributes.is_cpp_copy_assignment
                     || attrs.ProcAttributes.is_cpp_move_ctor ) ->
              Some tgt
          | _ ->
              None
        in
        V {copy_tgt; callee}
    | _ ->
        Unknown


  let is_copy_to_field_or_global = function
    | V {copy_tgt= Some (Lindex _ | Lfield _); callee} ->
        Option.exists (IRAttributes.load callee) ~f:(fun attrs ->
            attrs.ProcAttributes.is_cpp_copy_assignment || attrs.ProcAttributes.is_cpp_copy_ctor )
    | V {copy_tgt= Some (Lvar pvar); callee} ->
        Pvar.is_global pvar
        && Option.exists (IRAttributes.load callee) ~f:(fun attrs ->
            attrs.ProcAttributes.is_cpp_copy_assignment )
    | V _ ->
        false
    | Unknown ->
        true


  let is_moved = function
    | V {callee} ->
        Option.exists (IRAttributes.load callee) ~f:(fun attrs ->
            attrs.ProcAttributes.is_cpp_move_ctor )
    | Unknown ->
        true
end

module CalleesWithLoc = struct
  include MakeSetWithTrackedLoc (CalleeWithUnknown)

  let is_copy_to_field_or_global x =
    exists (fun callee _ -> CalleeWithUnknown.is_copy_to_field_or_global callee) x


  let is_moved x = exists (fun callee _ -> CalleeWithUnknown.is_moved callee) x
end

module PassedTo = struct
  include MakeMapToCollection (Var) (CalleesWithLoc)

  let add var callee loc timestamp x = add var (CalleesWithLoc.add callee loc timestamp) x

  let is_copied_to_field_or_global var x =
    find_opt var x |> Option.exists ~f:CalleesWithLoc.is_copy_to_field_or_global


  let is_moved var x = find_opt var x |> Option.exists ~f:CalleesWithLoc.is_moved
end

(** a copy made at a given location *)
module CopyVarAtSite = struct
  type t = {copy_var: CopyVar.t; location: Location.t} [@@deriving compare]

  let pp fmt {copy_var; location} =
    F.fprintf fmt "%a at %a" CopyVar.pp copy_var Location.pp location
end

(** for a copy whose source is a part of a variable, e.g. a field of a local, the calls that may
    read the value it copied *)
module SourceUses = struct
  include MakeMapToCollection (CopyVarAtSite) (CalleesWithLoc)

  let add site callee loc timestamp x = add site (CalleesWithLoc.add callee loc timestamp) x
end

let copy_spec_location (spec : CopySpec.t) =
  match spec with Copied {location} | Modified {location} -> location


(** for a copy whose source is a part of a variable, the copy as it was when an assignment gave the
    source a new value: a later copy of the same source into a field of the same name replaces it in
    the copy map, but it still has to be checked, against the uses of its own site *)
module OverwrittenCopies = AbstractDomain.Map (CopyVarAtSite) (CopySpec)

let is_part_of_variable (source_opt : DecompilerExpr.source_expr option) =
  match source_opt with
  | Some (PVar _, rev_accesses) ->
      List.exists rev_accesses ~f:(fun (access : DecompilerExpr.access) ->
          match access with
          | FieldAccess _ | ArrayAccess _ | CaptureFieldAccess _ ->
              true
          | Dereference | MethodCall _ ->
              false )
  | Some _ | None ->
      false


type callee_footprint =
  { formal_values: AbstractValue.t option list
  ; heap: BaseMemory.t
  ; escapes: (int * Fieldname.t list) list }

(* No footprint for a precondition that names a global: what the callee reads through it, maybe the
   caller's source through an address stored there, does not hang off a formal. *)
let callee_footprint_of_pre formals ~escapes ({stack; heap} : PulseBaseDomain.t) =
  if BaseStack.exists (fun var _ -> Var.is_global var) stack then None
  else
    let formal_values =
      List.map formals ~f:(fun formal ->
          BaseStack.find_opt (Var.of_pvar formal) stack
          |> Option.bind ~f:(fun cell ->
              BaseMemory.find_edge_opt (ValueOrigin.value cell) Dereference heap )
          |> Option.map ~f:fst )
    in
    Some {formal_values; heap; escapes}


module AddressPairs = Stdlib.Set.Make (struct
  type t = AbstractValue.t * AbstractValue.t [@@deriving compare]
end)

(* The addresses of the caller that the callee may read through its formal [formal], which the
   caller passes [address]: walking the caller's heap from [address] and one of the callee's
   preconditions from the formal's value together, along the edges both have, every address the
   walk reaches is one the callee computed, and [address] itself is one it reads if the
   precondition has any edge out of the formal's value. Array indices of the caller and of the
   callee are unrelated values, so any array access matches any other. The walk follows the
   callee's precondition only, so it stays as small as that. A part of the formal's object that the
   callee hands to a function it calls ([escapes]) may be read whole: the addresses on the way to it
   and everything it reaches count too. [None] if the walk goes too deep. *)
let footprint_touches {formal_values; heap; escapes} ~formal ~get_repr address astate =
  match List.nth formal_values formal with
  | None | Some None ->
      None
  | Some (Some formal_value) -> (
      let max_depth = 8 in
      let callee_edges node =
        BaseMemory.find_opt node heap
        |> Option.value_map ~default:[] ~f:(fun edges ->
            BaseMemory.Edges.fold edges ~init:[] ~f:(fun acc (access, (target, _)) ->
                (access, target) :: acc ) )
      in
      let matches (caller : Access.t) (callee : Access.t) =
        match (caller, callee) with
        | FieldAccess f1, FieldAccess f2 ->
            Fieldname.equal f1 f2
        | Dereference, Dereference | ArrayAccess _, ArrayAccess _ ->
            true
        | (FieldAccess _ | Dereference | ArrayAccess _), _ ->
            false
      in
      let exception Too_deep in
      let rec walk todo visited touched =
        match todo with
        | [] ->
            touched
        | (depth, caller_node, callee_node) :: todo ->
            let next =
              List.concat_map (callee_edges callee_node) ~f:(fun (callee_access, callee_next) ->
                  AbductiveDomain.Memory.fold_edges caller_node astate ~init:[]
                    ~f:(fun next (caller_access, (caller_next, _)) ->
                      if matches caller_access callee_access then
                        (get_repr caller_next, callee_next) :: next
                      else next ) )
            in
            if (not (List.is_empty next)) && depth >= max_depth then raise_notrace Too_deep ;
            let todo, visited, touched =
              List.fold next ~init:(todo, visited, touched)
                ~f:(fun (todo, visited, touched) ((caller_next, callee_next) as pair) ->
                  let touched = AbstractValue.Set.add caller_next touched in
                  if AddressPairs.mem pair visited then (todo, visited, touched)
                  else
                    ( (depth + 1, caller_next, callee_next) :: todo
                    , AddressPairs.add pair visited
                    , touched ) )
            in
            walk todo visited touched
      in
      let touched =
        if List.is_empty (callee_edges formal_value) then AbstractValue.Set.empty
        else AbstractValue.Set.singleton address
      in
      let escaped touched =
        List.fold escapes ~init:touched ~f:(fun touched (index, fields) ->
            if not (Int.equal index formal) then touched
            else
              let rec follow node touched fields =
                let touched = AbstractValue.Set.add node touched in
                match fields with
                | [] ->
                    AbstractValue.Set.union touched
                      (AbductiveDomain.reachable_addresses_from (Seq.return node) astate `Post)
                | field :: fields -> (
                  match AbductiveDomain.Memory.find_edge_opt node (FieldAccess field) astate with
                  | Some (next, _) ->
                      follow (get_repr next) touched fields
                  | None ->
                      (* the caller never reached that part, so nothing of its own is there *)
                      touched )
              in
              follow address touched fields )
      in
      try
        Some
          ( walk
              [(0, address, formal_value)]
              (AddressPairs.singleton (address, formal_value))
              touched
          |> escaped )
      with Too_deep -> None )


module CopyOrder = struct
  type t =
    { nodes_at: Procdesc.Node.t list Location.Map.t Lazy.t
          (** the nodes holding an instruction at each location *)
    ; reachable: Procdesc.NodeSet.t Procdesc.NodeHash.t
          (** memo: the nodes reachable from a node along one or more edges *) }

  let make proc_desc =
    let nodes_at =
      lazy
        (Procdesc.fold_nodes proc_desc ~init:Location.Map.empty ~f:(fun acc node ->
             let add acc loc =
               Location.Map.update loc
                 (fun nodes -> Some (node :: Option.value nodes ~default:[]))
                 acc
             in
             Instrs.fold (Procdesc.Node.get_instrs node)
               ~init:(add acc (Procdesc.Node.get_loc node))
               ~f:(fun acc instr -> add acc (Sil.location_of_instr instr)) ) )
    in
    {nodes_at; reachable= Procdesc.NodeHash.create 8}


  let reachable_from {reachable} node =
    match Procdesc.NodeHash.find_opt reachable node with
    | Some nodes ->
        nodes
    | None ->
        let succs n = Procdesc.Node.get_succs n @ Procdesc.Node.get_exn n in
        let rec walk to_visit visited =
          match to_visit with
          | [] ->
              visited
          | n :: rest ->
              if Procdesc.NodeSet.mem n visited then walk rest visited
              else walk (succs n @ rest) (Procdesc.NodeSet.add n visited)
        in
        let nodes = walk (succs node) Procdesc.NodeSet.empty in
        Procdesc.NodeHash.add reachable node nodes ;
        nodes


  (** Whether a use recorded at [location] can run after [copy_node] in the same call: some node
      holding an instruction there is [copy_node] itself or reachable from it, over normal and
      exceptional edges. A location no node holds may still run after it. *)
  let may_run_after ({nodes_at} as order) ~copy_node location =
    match Location.Map.find_opt location (Lazy.force nodes_at) with
    | None ->
        true
    | Some nodes ->
        List.exists nodes ~f:(fun node ->
            Procdesc.Node.equal node copy_node
            || Procdesc.NodeSet.mem node (reachable_from order copy_node) )


  let is_on_cycle order node = Procdesc.NodeSet.mem node (reachable_from order node)
end

module IntraDomElt = struct
  type t =
    { copy_map: CopyMap.t
    ; parameter_map: ParameterMap.t
    ; destructor_checked: DestructorChecked.t
    ; captured: Captured.t
    ; closure_captures: ClosureCaptures.t
    ; escaped_sources: CapturedSources.t
    ; escaped_copies: EscapedCopies.t
    ; locked: Locked.t
    ; loads: Loads.t
    ; stores: Stores.t
    ; passed_to: PassedTo.t
    ; source_uses: SourceUses.t
    ; overwritten_copies: OverwrittenCopies.t
    ; reached_end: ReachedEnd.t
    ; shared_intermediates: SharedIntermediates.t
    ; intermediates_with_moved_source: SharedIntermediates.t
    ; suspensions: TrackedLoc.t }
  [@@deriving abstract_domain]

  let pp fmt
      { copy_map
      ; parameter_map
      ; destructor_checked
      ; captured
      ; closure_captures
      ; escaped_sources
      ; escaped_copies
      ; locked
      ; loads
      ; passed_to
      ; source_uses
      ; overwritten_copies
      ; reached_end
      ; shared_intermediates
      ; intermediates_with_moved_source
      ; suspensions } =
    F.fprintf fmt
      "@[@[copy map: %a@],@ @[parameter map: %a@],@ @[destructor checked: %a@],@ @[captured: \
       %a@],@ @[locked: %a@],@ @[loads: %a@],@ @[passed to: %a@],@ @[source uses: %a@],@ \
       @[overwritten copies: %a@],@ @[reached end: %a@],@ @[shared intermediates: %a@],@ \
       @[intermediates with moved source: %a@],@ @[closure captures: %a@],@ @[escaped sources: \
       %a@],@ @[escaped copies: %a@],@ @[suspensions: %a@]@]"
      CopyMap.pp copy_map ParameterMap.pp parameter_map DestructorChecked.pp destructor_checked
      Captured.pp captured Locked.pp locked Loads.pp loads PassedTo.pp passed_to SourceUses.pp
      source_uses OverwrittenCopies.pp overwritten_copies ReachedEnd.pp reached_end
      SharedIntermediates.pp shared_intermediates SharedIntermediates.pp
      intermediates_with_moved_source ClosureCaptures.pp closure_captures CapturedSources.pp
      escaped_sources EscapedCopies.pp escaped_copies TrackedLoc.pp suspensions


  let bottom =
    { copy_map= CopyMap.empty
    ; parameter_map= ParameterMap.empty
    ; destructor_checked= DestructorChecked.empty
    ; captured= Captured.bottom
    ; closure_captures= ClosureCaptures.bottom
    ; escaped_sources= CapturedSources.empty
    ; escaped_copies= EscapedCopies.empty
    ; locked= Locked.bottom
    ; loads= Loads.bottom
    ; stores= Stores.bottom
    ; passed_to= PassedTo.bottom
    ; source_uses= SourceUses.bottom
    ; overwritten_copies= OverwrittenCopies.empty
    ; reached_end= ReachedEnd.empty
    ; shared_intermediates= SharedIntermediates.empty
    ; intermediates_with_moved_source= SharedIntermediates.empty
    ; suspensions= TrackedLoc.bottom }


  let is_bottom
      { copy_map
      ; parameter_map
      ; destructor_checked
      ; captured
      ; closure_captures
      ; escaped_sources
      ; escaped_copies
      ; locked
      ; loads
      ; stores
      ; passed_to
      ; source_uses
      ; overwritten_copies
      ; reached_end
      ; shared_intermediates
      ; intermediates_with_moved_source
      ; suspensions } =
    TrackedLoc.is_bottom suspensions && CopyMap.is_bottom copy_map
    && OverwrittenCopies.is_bottom overwritten_copies
    && ReachedEnd.is_bottom reached_end
    && SharedIntermediates.is_bottom shared_intermediates
    && SharedIntermediates.is_bottom intermediates_with_moved_source
    && ParameterMap.is_bottom parameter_map
    && DestructorChecked.is_bottom destructor_checked
    && Captured.is_bottom captured && Locked.is_bottom locked && Loads.is_bottom loads
    && Stores.is_bottom stores && PassedTo.is_bottom passed_to && SourceUses.is_bottom source_uses
    && ClosureCaptures.is_bottom closure_captures
    && CapturedSources.is_bottom escaped_sources
    && EscapedCopies.is_bottom escaped_copies


  let mark_copy_as_modified ?(reached_end = false) ?copy_addr ?(get_repr = Fn.id) ~is_modified
      ~copied_into ~source_addr_opt ({copy_map} as astate_n) =
    let equal_address left right = AbstractValue.equal (get_repr left) (get_repr right) in
    let matches CopyVar.{copied_into= into; source_addr_opt= source; copy_addr_opt= address} =
      Attribute.CopiedInto.equal into copied_into
      && Option.equal equal_address source source_addr_opt
      && Option.equal equal_address address copy_addr
    in
    let astate_n =
      if reached_end then
        { astate_n with
          reached_end=
            CopyMap.fold
              (fun key _ reached -> if matches key then ReachedEnd.add key reached else reached)
              copy_map astate_n.reached_end }
      else astate_n
    in
    let copy_map =
      CopyMap.mapi
        (fun key (spec : CopySpec.t) ->
          match spec with
          | Copied
              { source_typ
              ; source_opt
              ; from
              ; node
              ; copied_location
              ; location
              ; heap= copy_heap
              ; timestamp= copied_timestamp }
            when matches key && is_modified copy_heap copied_timestamp ->
              Logging.d_printfln_escaped "Copy/source modified!" ;
              let modified : copy_spec_t =
                Modified
                  {source_typ; source_opt; node; location; copied_location; from; copied_timestamp}
              in
              modified
          | _ ->
              spec )
        copy_map
    in
    {astate_n with copy_map}


  let mark_copies_into_var_as_modified var ({copy_map} as astate_n) =
    let copy_map =
      CopyMap.mapi
        (fun CopyVar.{copied_into} (copy_spec : CopySpec.t) : CopySpec.t ->
          match (copied_into, copy_spec) with
          | ( IntoVar {copied_var}
            , Copied
                { source_typ
                ; source_opt
                ; from
                ; node
                ; copied_location
                ; location
                ; timestamp= copied_timestamp } )
            when Var.equal var copied_var ->
              Modified
                {source_typ; source_opt; node; location; copied_location; from; copied_timestamp}
          | _ ->
              copy_spec )
        copy_map
    in
    {astate_n with copy_map}


  let get_unmodified_copy_vars {copy_map} =
    CopyMap.fold
      (fun CopyVar.{copied_into} (spec : CopySpec.t) vars ->
        match (copied_into, spec) with
        | (IntoVar {copied_var} | IntoIntermediate {copied_var}), Copied _ ->
            Var.Set.add copied_var vars
        | _ ->
            vars )
      copy_map Var.Set.empty
    |> Var.Set.elements


  let mark_parameter_as_modified ~is_modified ~var ({parameter_map} as astate_n) =
    let parameter_map =
      match ParameterMap.find_opt var parameter_map with
      | Some (Unmodified {heap= copy_heap}) when is_modified copy_heap Timestamp.t0 ->
          Logging.d_printfln_escaped "Parameter %a modified!" Var.pp var ;
          ParameterMap.add var Modified parameter_map
      | _ ->
          parameter_map
    in
    {astate_n with parameter_map}


  let checked_via_destructor var astate_n =
    {astate_n with destructor_checked= DestructorChecked.add var astate_n.destructor_checked}


  (* A copy-map entry keeps the node, location and timestamp of one path (see [CopySpec.join]),
     while the uses of the source are collected from all of them, each with its own path-local
     timestamp. So a use is only compared with the copy if it can follow it in the control flow,
     and the copy's own call, which every path that makes the copy records too, is not a use.
     A source that is a part of [pvar] is mostly read without loading or passing [pvar] itself, so
     the calls that may read the value this copy copied ([source_uses]) count as uses too. Each of
     those was recorded on a path where this copy had run and its source had kept the value it
     copied, so it runs after the copy, whatever its location: only a destructor is left out. *)
  let is_never_used_after_copy_into_intermediate_or_field ~copy_order copy_var pvar
      (copy_node : Procdesc.Node.t) (copied_location : Location.t) (copied_timestamp : Timestamp.t)
      {passed_to; source_uses; loads; stores; escaped_copies} =
    let is_after_copy ?(ignore_copy_site = false) =
      TrackedLoc.exists (fun location timestamp ->
          SourceFile.equal copied_location.file location.file
          && copied_location.line <= location.line
          && (not (ignore_copy_site && Location.equal copied_location location))
          && (copied_timestamp :> int) < (timestamp :> int)
          && CopyOrder.may_run_after copy_order ~copy_node location )
    in
    let source_var = Var.of_pvar pvar in
    let is_passed_to_non_destructor_after_copy callees =
      CalleesWithLoc.exists
        (fun callee tracked_loc ->
          match callee with
          | V {callee; copy_tgt} ->
              let is_defining_copy =
                match (copy_var.CopyVar.copied_into, copy_tgt) with
                | IntoIntermediate {copied_var}, Some (Exp.Lvar pvar | Lindex (Lvar pvar, _)) ->
                    Var.equal copied_var (Var.of_pvar pvar)
                    && Option.exists (IRAttributes.load callee) ~f:(fun attrs ->
                        attrs.ProcAttributes.is_cpp_copy_ctor )
                | IntoField {field}, Some (Exp.Lfield (_, target_field, _)) ->
                    (* the call that made this copy: a copy into the same field at the same
                       location, which can run again after the copy only around a cycle *)
                    Fieldname.equal field target_field
                    && TrackedLoc.mem copied_location tracked_loc
                    && (not (CopyOrder.is_on_cycle copy_order copy_node))
                    && Option.exists (IRAttributes.load callee) ~f:(fun attrs ->
                        attrs.ProcAttributes.is_cpp_copy_assignment
                        || attrs.ProcAttributes.is_cpp_copy_ctor )
                | _ ->
                    false
              in
              (* Timestamps from different loop paths are joined. Another path's execution of
                 this same constructor is part of the copy, not a use after it. Actual loop
                 copies remain excluded separately by the reporting loop guard. *)
              is_after_copy ~ignore_copy_site:is_defining_copy tracked_loc
              && not (Procname.is_destructor callee)
          | Unknown ->
              false )
        callees
    in
    let is_loaded_after_copy = Loads.get_loaded_locations source_var loads |> is_after_copy in
    let is_stored_after_copy = Stores.find pvar stores |> is_after_copy in
    let is_source_used_after_copy =
      CalleesWithLoc.exists
        (fun callee _ ->
          match (callee : CalleeWithUnknown.t) with
          | V {callee} ->
              not (Procname.is_destructor callee)
          | Unknown ->
              true )
        (SourceUses.find {copy_var; location= copied_location} source_uses)
    in
    not
      ( EscapedCopies.mem copy_var escaped_copies
      || is_loaded_after_copy || is_stored_after_copy
      || is_passed_to_non_destructor_after_copy (PassedTo.find source_var passed_to)
      || is_source_used_after_copy )


  module CopiedSet = PrettyPrintable.MakePPSet (Attribute.CopiedInto)

  let is_lvalue_ref_param ~ref_formals pvar =
    Option.exists (List.Assoc.find ref_formals ~equal:Pvar.equal pvar) ~f:(fun typ ->
        not (Typ.is_rvalue_reference typ) )


  (* A variable the procedure captured by reference belongs to the enclosing scope, exactly like a
     variable it got through an lvalue reference: the procedure cannot see how the enclosing one
     still uses it, nor how many times it is itself called, so moving out of it is not safe. *)
  let is_captured_by_ref_var ~ref_captures pvar = List.mem ref_captures pvar ~equal:Pvar.equal

  let get_copied ~ref_formals ~ptr_formals ~ref_captures ~copy_order ~has_dropped_disjuncts
      ( { copy_map
        ; overwritten_copies
        ; captured
        ; reached_end
        ; shared_intermediates
        ; intermediates_with_moved_source
        ; suspensions } as astate_n ) =
    let modified =
      CopyMap.fold
        (fun CopyVar.{copied_into} (copy_spec : CopySpec.t) acc ->
          match copy_spec with Modified _ -> CopiedSet.add copied_into acc | Copied _ -> acc )
        copy_map CopiedSet.empty
    in
    (* Does [var] get read after [ts]? A plain load counts, and so does being handed to a call --
       but not to its own destructor, which a coroutine frame runs after the suspension for every
       variable it holds and which would otherwise make every such variable look read. *)
    let is_read_after (ts : Timestamp.t) var =
      let after = TrackedLoc.exists (fun _ t -> (ts :> int) < (t :> int)) in
      after (Loads.get_loaded_locations var astate_n.loads)
      || CalleesWithLoc.exists
           (fun callee tracked_loc ->
             ( match (callee : CalleeWithUnknown.t) with
               | V {callee} ->
                   not (Procname.is_destructor callee)
               | Unknown ->
                   true )
             && after tracked_loc )
           (PassedTo.find var astate_n.passed_to)
    in
    let is_captured copy_into =
      match (copy_into : Attribute.CopiedInto.t) with
      | IntoVar {copied_var= ProgramVar pvar} | IntoIntermediate {copied_var= ProgramVar pvar} ->
          Captured.mem pvar captured
      | _ ->
          false
    in
    (* the overwritten copies whose entry in the copy map a later copy at another site replaced *)
    let displaced =
      OverwrittenCopies.fold
        (fun {CopyVarAtSite.copy_var; location} spec displaced ->
          if
            Option.exists (CopyMap.find_opt copy_var copy_map) ~f:(fun current ->
                not (Location.equal location (copy_spec_location current)) )
          then (copy_var, spec) :: displaced
          else displaced )
        overwritten_copies []
    in
    List.fold
      (CopyMap.bindings copy_map @ displaced)
      ~init:[]
      ~f:(fun acc ((CopyVar.{copied_into} as copy_var), (copy_spec : CopySpec.t)) ->
        match (copied_into, copy_spec) with
        | _, _ when is_captured copied_into ->
            acc
        | IntoIntermediate {copied_var}, _
          when SharedIntermediates.mem copied_var shared_intermediates ->
            acc
        | IntoIntermediate {copied_var}, _
          when SharedIntermediates.mem copied_var intermediates_with_moved_source ->
            (* The source is moved from after this copy, so the copy is what the later move has
               left to move: replacing it with a move would empty the source before then. This is
               checked before the "source is never used later" rule below, which only sees whole
               variables and so cannot tell that a field of the source was moved out of. *)
            acc
        | (IntoVar _ | IntoIntermediate _), Copied _
          when has_dropped_disjuncts && not (ReachedEnd.mem copy_var reached_end) ->
            (* The copy is checked at the end of the scope of its variable, and this procedure
               abandoned some of its states, so a path that made the copy and would have modified
               it may be among the ones never explored: say nothing.

               When nothing was abandoned, not reaching that end is not a reason to stay silent.
               Every path Pulse explored either kept the copy unmodified or marked it modified --
               an assignment to the copy does so whichever paths survive -- so a copy still
               recorded as [Copied] here is unnecessary on all of them. Requiring the end to be
               reached as well would make the report depend on which disjuncts survive, so sound
               pruning of an infeasible path would silently delete a genuine report. *)
            acc
        | _, Copied _ when CopiedSet.mem copied_into modified ->
            acc
        | ( (IntoField _ | IntoIntermediate _)
          , ( Copied
                { node
                ; location
                ; copied_location
                ; source_typ
                ; source_opt= Some (PVar pvar, _) as source_opt
                ; from
                ; timestamp= copied_timestamp }
            | Modified
                { node
                ; location
                ; copied_location
                ; source_typ
                ; source_opt= Some (PVar pvar, _) as source_opt
                ; from
                ; copied_timestamp } ) ) ->
            if
              (not (Pvar.is_global pvar))
              && (not (is_lvalue_ref_param ~ref_formals pvar))
              && (not (List.Assoc.mem ptr_formals ~equal:Pvar.equal pvar))
              && (not (is_captured_by_ref_var ~ref_captures pvar))
              &&
              (* Note: We should NOT use [copied_location] here, because which is highly liked a
                    location of another procedure, so is unhelpful to reason about intra-procedrual
                    order. *)
              is_never_used_after_copy_into_intermediate_or_field ~copy_order copy_var pvar node
                location copied_timestamp astate_n
            then
              (* if source var is never used later on, we can still suggest removing the copy even though the copy is modified *)
              (copied_into, source_typ, source_opt, node, location, copied_location, from) :: acc
            else acc
        | IntoVar {copied_var}, Copied {source_opt= Some (PVar pvar, _); timestamp= copied_timestamp}
          when is_lvalue_ref_param ~ref_formals pvar
               && TrackedLoc.exists
                    (fun _ suspended ->
                      (copied_timestamp :> int) < (suspended :> int)
                      && is_read_after suspended copied_var )
                    suspensions ->
            (* The copy is of something the caller only lent this frame, the frame suspends while
               holding it, and it reads the copy after resuming. The advice is to bind a reference
               instead, but the caller is free to change the object while the coroutine is
               suspended, so that reference would read a value the copy was taken to preserve.
               Each condition is load-bearing: a synchronous function cannot be interrupted, a
               source the frame owns cannot change under it, and a copy that is not read after the
               suspension could have been a reference after all. *)
            acc
        | _, Copied {node; location; copied_location; source_typ; source_opt; from} ->
            (copied_into, source_typ, source_opt, node, location, copied_location, from) :: acc
        | _, Modified _ ->
            acc )


  let get_const_refable_parameters {parameter_map; captured; loads; passed_to} =
    ParameterMap.fold
      (fun var (parameter_spec_t : ParameterSpec.t) acc ->
        if Captured.is_captured_by_ref var captured then acc
        else if
          (Loads.is_loaded var loads || Captured.mem_var var captured)
          && (not (PassedTo.is_copied_to_field_or_global var passed_to))
          && not (PassedTo.is_moved var passed_to)
        then
          match parameter_spec_t with
          | Modified ->
              acc
          | Unmodified {location; typ= copied_source_typ} ->
              (var, copied_source_typ, location) :: acc
        else acc )
      parameter_map []


  let add_var copied_into ~copy_addr ~source_addr_opt res astate_n =
    (* Different disjuncts may create different copy objects at the same source site. Their
       lazy reads can introduce different abstract values in an otherwise unchanged source. *)
    { astate_n with
      copy_map=
        CopyMap.add
          {copied_into; source_addr_opt; copy_addr_opt= Some copy_addr}
          res astate_n.copy_map }


  let remove_var var astate_n = {astate_n with copy_map= CopyMap.remove_var var astate_n.copy_map}

  let has_intermediate_copies {copy_map} =
    CopyMap.exists
      (fun CopyVar.{copied_into; source_addr_opt} _ ->
        match (copied_into, source_addr_opt) with IntoIntermediate _, Some _ -> true | _ -> false )
      copy_map


  (* The order of evaluation of the arguments of a call is unspecified, so a variable that is copied
     into an intermediate for one argument and also used by another argument cannot be moved. *)
  let mark_intermediates_with_shared_source actuals astate ({copy_map} as astate_n) =
    let get_repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
    let equal_address left right = AbstractValue.equal (get_repr left) (get_repr right) in
    let intermediates_of (actual, actual_addr_opt) =
      CopyMap.fold
        (fun CopyVar.{copied_into; source_addr_opt} _ intermediates ->
          match (copied_into, source_addr_opt) with
          | IntoIntermediate {copied_var}, Some source ->
              let is_actual =
                match (actual : Exp.t) with
                | Lvar pvar when Var.equal copied_var (Var.of_pvar pvar) ->
                    true
                | _ ->
                    Option.exists actual_addr_opt ~f:(fun actual_addr ->
                        BaseStack.find_opt copied_var
                          (astate.AbductiveDomain.post :> PulseBaseDomain.t).stack
                        |> Option.exists ~f:(fun target ->
                            equal_address actual_addr (ValueOrigin.value target) ) )
              in
              if is_actual then (copied_var, source) :: intermediates else intermediates
          | _ ->
              intermediates )
        copy_map []
    in
    let actuals =
      List.mapi actuals ~f:(fun index ((_, address) as actual) ->
          (index, address, intermediates_of actual) )
    in
    List.fold actuals ~init:astate_n ~f:(fun astate_n (index, _, intermediates) ->
        List.fold intermediates ~init:astate_n ~f:(fun astate_n (copied_var, source) ->
            let shared =
              List.exists actuals ~f:(fun (other_index, address, copies) ->
                  (not (Int.equal index other_index))
                  && ( Option.exists address ~f:(equal_address source)
                     || List.exists copies ~f:(fun (_, other_source) ->
                         equal_address source other_source ) ) )
            in
            if shared then
              { astate_n with
                shared_intermediates=
                  SharedIntermediates.add copied_var astate_n.shared_intermediates }
            else astate_n ) )


  (* The copies into a field or an intermediate whose source is a part of a variable, e.g. a field
     of a local, with the address of that source. A whole variable is left out: the loads and
     calls that name it are its uses. *)
  let field_source_copies {copy_map} =
    CopyMap.fold
      (fun ({CopyVar.copied_into; source_addr_opt} as copy_var) (spec : CopySpec.t) copies ->
        match (copied_into, source_addr_opt, spec) with
        | ( (IntoField _ | IntoIntermediate _)
          , Some source
          , (Copied {source_opt} | Modified {source_opt}) )
          when is_part_of_variable source_opt ->
            (copy_var, source) :: copies
        | _ ->
            copies )
      copy_map []


  (* Each copy-map entry stands for the copies made at one or more sites, and on this path only the
     sites in the source's [LiveCopies] copied the value it holds now. A call may read that value
     if one of the addresses it reads can reach the source -- the variable owning it, an enclosing
     object, the source itself, or a reference or a pointer to it -- or is a part of the source.
     The [footprints] of a callee known to read only what its preconditions show narrow this to the
     addresses those touch from the matching formals. An integer argument may hold an address (a
     cast keeps the value), so [integer_reads] count by what they reach, never narrowed. *)
  let record_source_uses loc timestamp call_exp actuals copies ~reads ~integer_reads ~footprints
      astate ({source_uses} as astate_n) =
    let get_repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
    let live =
      List.filter_map copies ~f:(fun (copy_var, source) ->
          let sites =
            AbductiveDomain.AddressAttributes.get_live_copies source astate
            |> Option.value_map ~default:[] ~f:(fun sites ->
                Attribute.CopySites.elements sites
                |> List.filter ~f:(fun {Attribute.CopySite.copied_into} ->
                    Attribute.CopiedInto.equal copied_into copy_var.CopyVar.copied_into ) )
          in
          if List.is_empty sites then None else Some (copy_var, get_repr source, sites) )
    in
    if List.is_empty live then astate_n
    else
      let reads = List.map reads ~f:(fun (formal, address) -> (formal, get_repr address)) in
      let integer_reads = List.map integer_reads ~f:get_repr in
      let roots = List.map reads ~f:snd @ integer_reads in
      (* computed once for all the sources *)
      let read_addresses =
        lazy
          (let reachable addresses =
             AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq addresses) astate `Post
           in
           let pointers = List.map reads ~f:snd in
           let narrowed =
             if List.is_empty pointers then AbstractValue.Set.empty
             else
               match Lazy.force footprints with
               | None ->
                   reachable pointers
               | Some footprints -> (
                   let exception Give_up in
                   try
                     List.fold reads ~init:AbstractValue.Set.empty
                       ~f:(fun touched (formal, address) ->
                         List.fold footprints ~init:touched ~f:(fun touched footprint ->
                             match footprint_touches footprint ~formal ~get_repr address astate with
                             | Some more ->
                                 AbstractValue.Set.union more touched
                             | None ->
                                 raise_notrace Give_up ) )
                   with Give_up -> reachable pointers )
           in
           if List.is_empty integer_reads then narrowed
           else AbstractValue.Set.union narrowed (reachable integer_reads) )
      in
      (* Only the source itself, or an argument that is a part of it: a copy may share a part of its
         source in the heap (the model of [std::basic_string]'s copy constructor shares the length),
         and reading the copy does not read the source. *)
      let is_read source =
        let read_addresses = Lazy.force read_addresses in
        AbstractValue.Set.mem source read_addresses
        || List.exists roots ~f:(fun address -> AbstractValue.Set.mem address read_addresses)
           &&
           let parts =
             AbductiveDomain.reachable_addresses_from (Seq.return source)
               ~edge_filter:(function
                 | Access.FieldAccess _ | ArrayAccess _ -> true | Dereference -> false )
               astate `Post
           in
           List.exists roots ~f:(fun address ->
               AbstractValue.Set.mem address read_addresses && AbstractValue.Set.mem address parts )
      in
      let callee = CalleeWithUnknown.of_call call_exp actuals in
      let read_sources = ref [] in
      let is_read source =
        match List.Assoc.find !read_sources ~equal:AbstractValue.equal source with
        | Some read ->
            read
        | None ->
            let read = is_read source in
            read_sources := (source, read) :: !read_sources ;
            read
      in
      let source_uses =
        List.fold live ~init:source_uses ~f:(fun source_uses (copy_var, source, sites) ->
            if is_read source then
              List.fold sites ~init:source_uses ~f:(fun source_uses {Attribute.CopySite.location} ->
                  SourceUses.add {copy_var; location} callee loc timestamp source_uses )
            else source_uses )
      in
      {astate_n with source_uses}


  (* Called when an assignment gives the source of this copy a new value on this path, before its
     [LiveCopies] end: if the copy recorded in the copy map is one of them, keep it, see
     [OverwrittenCopies]. *)
  let keep_overwritten_copy (copy_var, source) astate ({copy_map; overwritten_copies} as astate_n) =
    match CopyMap.find_opt copy_var copy_map with
    | Some spec ->
        let location = copy_spec_location spec in
        let is_live =
          AbductiveDomain.AddressAttributes.get_live_copies source astate
          |> Option.exists ~f:(fun sites ->
              Attribute.CopySites.mem
                {Attribute.CopySite.copied_into= copy_var.CopyVar.copied_into; location}
                sites )
        in
        if is_live then
          { astate_n with
            overwritten_copies=
              OverwrittenCopies.add {CopyVarAtSite.copy_var; location} spec overwritten_copies }
        else astate_n
    | None ->
        astate_n


  (* A suspension point: the coroutine gives control back to its caller here, so anything the
     frame only borrows may be a different value when it resumes. *)
  let record_suspension loc timestamp astate_n =
    {astate_n with suspensions= TrackedLoc.add loc timestamp astate_n.suspensions}


  let mark_intermediate_with_moved_source copied_var astate_n =
    { astate_n with
      intermediates_with_moved_source=
        SharedIntermediates.add copied_var astate_n.intermediates_with_moved_source }


  let add_field copied_field ~source_addr_opt res astate_n =
    { astate_n with
      copy_map=
        CopyMap.add
          {copied_into= IntoField {field= copied_field}; source_addr_opt; copy_addr_opt= None}
          res astate_n.copy_map }


  let add_parameter parameter_var res astate_n =
    {astate_n with parameter_map= ParameterMap.add parameter_var res astate_n.parameter_map}


  let is_checked_via_destructor var {destructor_checked} =
    DestructorChecked.mem var destructor_checked


  let set_captured_variables exp astate_n =
    match exp with
    | Exp.Closure {captured_vars} ->
        List.fold captured_vars ~init:astate_n
          ~f:(fun astate_n (captured_exp, {CapturedVar.pvar; capture_mode}) ->
            let captured = Captured.add pvar capture_mode astate_n.captured in
            let captured =
              match (captured_exp : Exp.t) with
              | Lvar tmp when Pvar.is_frontend_tmp tmp ->
                  (* the clang frontend copies arrays captured by value into a temporary and
                     captures its address *)
                  Captured.add tmp capture_mode captured
              | _ ->
                  captured
            in
            {astate_n with captured} )
    | _ ->
        astate_n


  (* Address identity follows closure copies and reference/pointer aliases in the heap, without
     retaining an old binding when a pointer is reassigned. Do not follow reference captures here:
     they are the sources of uses, not additional closures passed as arguments. *)
  let captured_sources_of_addresses ?(filter = fun _ -> true) addresses astate {closure_captures} =
    if ClosureCaptures.is_bottom closure_captures then CapturedSources.empty
    else
      let reachable =
        AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq addresses)
          ~edge_filter:(function
            | Access.FieldAccess field ->
                not (Fieldname.is_capture_field_in_closure_by_ref field)
            | Dereference | ArrayAccess _ ->
                true )
          astate `Post
      in
      let get_repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
      ClosureCaptures.fold
        (fun closure captured sources ->
          if AbstractValue.Set.mem (get_repr closure) reachable && filter closure then
            CapturedSources.add captured sources
          else sources )
        closure_captures CapturedSources.empty


  let record_capture_uses loc (timestamp : Timestamp.t) ~escapes sources astate
      ({copy_map; loads; escaped_copies} as astate_n) =
    if CapturedSources.is_bottom sources then astate_n
    else
      let roots =
        CapturedSources.fold
          (fun {CapturedSource.source; timestamp= captured_timestamp} roots ->
            if (captured_timestamp :> int) <= (timestamp :> int) then source :: roots else roots )
          sources []
      in
      let reachable =
        AbductiveDomain.reachable_addresses_from (Stdlib.List.to_seq roots) astate `Post
      in
      let get_repr = Formula.get_var_repr astate.AbductiveDomain.path_condition in
      let loads, escaped_copies =
        CopyMap.fold
          (fun ({CopyVar.source_addr_opt} as copy_var) (spec : CopySpec.t) (loads, escaped_copies)
             ->
            match (source_addr_opt, spec) with
            | ( Some source
              , ( Copied {source_opt= Some (PVar pvar, _)}
                | Modified {source_opt= Some (PVar pvar, _)} ) )
              when AbstractValue.Set.mem (get_repr source) reachable ->
                ( Loads.add_use loc timestamp (Var.of_pvar pvar) loads
                , if escapes then EscapedCopies.add copy_var escaped_copies else escaped_copies )
            | _ ->
                (loads, escaped_copies) )
          copy_map (loads, escaped_copies)
      in
      {astate_n with loads; escaped_copies}


  (* An opaque callback consumer may retain a pointee it sees now, even if a captured pointer is
     later reassigned. Preserve the reachable addresses at the escape as well as the capture. *)
  let freeze_escaped_sources loc timestamp sources astate =
    CapturedSources.fold
      (fun {CapturedSource.source} frozen ->
        let reachable = AbductiveDomain.reachable_addresses_from (Seq.return source) astate `Post in
        AbstractValue.Set.fold
          (fun source frozen ->
            CapturedSources.add {CapturedSource.source; location= loc; timestamp} frozen )
          reachable frozen )
      sources CapturedSources.empty


  let record_closure_store loc timestamp ~rhs_addr ~is_escape astate astate_n =
    let is_cpp_closure =
      Option.exists (Formula.get_dynamic_type rhs_addr astate.AbductiveDomain.path_condition)
        ~f:(fun {Formula.typ} ->
          match typ.Typ.desc with Tstruct (CppClass _) -> true | _ -> false )
    in
    let astate_n =
      if is_cpp_closure && not (ClosureCaptures.mem rhs_addr astate_n.closure_captures) then
        let closure_captures =
          AbductiveDomain.Memory.fold_edges rhs_addr astate ~init:astate_n.closure_captures
            ~f:(fun captures (access, (source, _)) ->
              match access with
              | Access.FieldAccess field when Fieldname.is_capture_field_in_closure_by_ref field ->
                  AbductiveDomain.Memory.find_edge_opt source Dereference astate
                  |> Option.value_map ~default:captures ~f:(fun (source, _) ->
                      ClosureCaptures.add rhs_addr
                        {CapturedSource.source; location= loc; timestamp}
                        captures )
              | _ ->
                  captures )
        in
        {astate_n with closure_captures}
      else astate_n
    in
    let sources = captured_sources_of_addresses [rhs_addr] astate astate_n in
    if CapturedSources.is_bottom sources || not (is_escape ()) then astate_n
    else
      let sources = freeze_escaped_sources loc timestamp sources astate in
      let escaped_sources = CapturedSources.join astate_n.escaped_sources sources in
      record_capture_uses loc timestamp ~escapes:true escaped_sources astate
        {astate_n with escaped_sources}


  let record_closure_load ~src ~dst astate astate_n =
    let sources = captured_sources_of_addresses [src] astate astate_n in
    if CapturedSources.is_bottom sources then astate_n
    else
      let closure_captures =
        CapturedSources.fold
          (fun captured captures -> ClosureCaptures.add dst captured captures)
          sources astate_n.closure_captures
      in
      {astate_n with closure_captures}


  let record_closure_call loc timestamp ~callee ~actuals ~has_new_unknown_effect astate astate_n =
    if
      ClosureCaptures.is_bottom astate_n.closure_captures
      && CapturedSources.is_bottom astate_n.escaped_sources
    then astate_n
    else
      let is_lambda_constructor =
        Option.exists callee ~f:(fun pname ->
            Procname.is_constructor pname && Procname.is_lambda pname )
      in
      (* Generated lambda constructors copy their reference captures without reading the sources.
         Their bodies are not always captured, so retain this relation independently of a summary. *)
      let astate_n =
        match actuals with
        | target :: source :: _ when is_lambda_constructor ->
            record_closure_load ~src:source ~dst:target astate astate_n
        | _ ->
            astate_n
      in
      let is_copy_or_alias =
        is_lambda_constructor
        || Option.exists callee ~f:(fun pname ->
            Procname.is_destructor pname || Procname.is_std_move pname
            (* A discarded expression evaluates its address through this pure frontend builtin;
               it neither invokes nor retains the callback. *)
            || Procname.equal pname BuiltinDecl.__infer_skip
            || Procname.equal pname BuiltinDecl.__infer_skip_discard_value
            || Option.exists (IRAttributes.load pname) ~f:(fun attrs ->
                attrs.ProcAttributes.is_cpp_copy_ctor || attrs.ProcAttributes.is_cpp_copy_assignment
                || attrs.ProcAttributes.is_cpp_move_ctor ) )
      in
      let sources =
        if is_copy_or_alias then CapturedSources.empty
        else captured_sources_of_addresses actuals astate astate_n
      in
      (* A known invocation uses its captures now. An opaque callee can also keep the callback and
       invoke it after subsequent copies, so its reference sources carry an escape obligation. *)
      let is_opaque =
        Option.value_map callee ~default:true ~f:(fun pname ->
            (not (Procname.is_cpp_lambda pname))
            && not
                 (Option.exists (IRAttributes.load pname) ~f:(fun attrs ->
                      attrs.ProcAttributes.is_defined ) ) )
      in
      let escaping_sources =
        if is_copy_or_alias then CapturedSources.empty
        else if is_opaque then sources
        else captured_sources_of_addresses ~filter:has_new_unknown_effect actuals astate astate_n
      in
      let escaping_sources = freeze_escaped_sources loc timestamp escaping_sources astate in
      let escaped_sources = CapturedSources.join astate_n.escaped_sources escaping_sources in
      let astate_n = {astate_n with escaped_sources} in
      record_capture_uses loc timestamp ~escapes:false sources astate astate_n
      |> record_capture_uses loc timestamp ~escapes:true escaped_sources astate


  let set_locked astate_n = {astate_n with locked= true}

  let is_locked {locked} = locked

  let set_load loc tstamp ident var astate_n =
    {astate_n with loads= Loads.add loc tstamp ident var astate_n.loads}


  let set_store loc timestamp var astate_n =
    {astate_n with stores= Stores.add var loc timestamp astate_n.stores}


  let get_loaded_locations var {loads} =
    Loads.get_loaded_locations var loads |> TrackedLoc.get_all_keys


  let set_passed_to loc timestamp call_exp actuals ({loads; passed_to} as astate_n) =
    let new_callee = CalleeWithUnknown.of_call call_exp actuals in
    let vars =
      List.fold actuals ~init:Var.Set.empty ~f:(fun acc (actual, _) ->
          match (actual : Exp.t) with
          | Lvar pvar when not (Pvar.is_frontend_tmp pvar) ->
              Var.Set.add (Var.of_pvar pvar) acc
          | Var ident ->
              List.fold (Loads.get_all ident loads) ~init:acc ~f:(fun acc var ->
                  Var.Set.add var acc )
          | _ ->
              acc )
    in
    let passed_to =
      Var.Set.fold (fun var acc -> PassedTo.add var new_callee loc timestamp acc) vars passed_to
    in
    {astate_n with passed_to}
end

module IntraDom = struct
  include AbstractDomain.TopLifted (IntraDomElt)

  let bottom = NonTop IntraDomElt.bottom

  let is_bottom = get ~default:false IntraDomElt.is_bottom

  let mark_copy_as_modified ?reached_end ?copy_addr ?get_repr ~is_modified ~copied_into
      ~source_addr_opt =
    map
      (IntraDomElt.mark_copy_as_modified ?reached_end ?copy_addr ?get_repr ~is_modified ~copied_into
         ~source_addr_opt )


  let mark_copies_into_var_as_modified var = map (IntraDomElt.mark_copies_into_var_as_modified var)

  let get_unmodified_copy_vars = get ~default:[] IntraDomElt.get_unmodified_copy_vars

  let mark_parameter_as_modified ~is_modified ~var =
    map (IntraDomElt.mark_parameter_as_modified ~is_modified ~var)


  let checked_via_destructor var = map (IntraDomElt.checked_via_destructor var)

  let get_copied ~ref_formals ~ptr_formals ~ref_captures ~copy_order ~has_dropped_disjuncts =
    get ~default:[]
      (IntraDomElt.get_copied ~ref_formals ~ptr_formals ~ref_captures ~copy_order
         ~has_dropped_disjuncts )


  let get_const_refable_parameters = get ~default:[] IntraDomElt.get_const_refable_parameters

  let add_var copied_into ~copy_addr ~source_addr_opt res =
    map (IntraDomElt.add_var copied_into ~copy_addr ~source_addr_opt res)


  let remove_var var = map (IntraDomElt.remove_var var)

  let has_intermediate_copies = get ~default:false IntraDomElt.has_intermediate_copies

  let mark_intermediates_with_shared_source actuals astate =
    map (IntraDomElt.mark_intermediates_with_shared_source actuals astate)


  let field_source_copies = get ~default:[] IntraDomElt.field_source_copies

  let record_source_uses loc timestamp call_exp actuals copies ~reads ~integer_reads ~footprints
      astate =
    map
      (IntraDomElt.record_source_uses loc timestamp call_exp actuals copies ~reads ~integer_reads
         ~footprints astate )


  let keep_overwritten_copy copy astate = map (IntraDomElt.keep_overwritten_copy copy astate)

  let mark_intermediate_with_moved_source copied_var =
    map (IntraDomElt.mark_intermediate_with_moved_source copied_var)


  let record_suspension loc timestamp = map (IntraDomElt.record_suspension loc timestamp)

  let add_field copied_field ~source_addr_opt res =
    map (IntraDomElt.add_field copied_field ~source_addr_opt res)


  let add_parameter parameter_var res = map (IntraDomElt.add_parameter parameter_var res)

  let is_checked_via_destructor var = get ~default:true (IntraDomElt.is_checked_via_destructor var)

  let set_captured_variables exp = map (IntraDomElt.set_captured_variables exp)

  let record_closure_store loc timestamp ~rhs_addr ~is_escape astate =
    map (IntraDomElt.record_closure_store loc timestamp ~rhs_addr ~is_escape astate)


  let record_closure_load ~src ~dst astate = map (IntraDomElt.record_closure_load ~src ~dst astate)

  let record_closure_call loc timestamp ~callee ~actuals ~has_new_unknown_effect astate =
    map
      (IntraDomElt.record_closure_call loc timestamp ~callee ~actuals ~has_new_unknown_effect astate)


  let set_locked = map IntraDomElt.set_locked

  let is_locked = function Top -> true | NonTop elt -> IntraDomElt.is_locked elt

  let set_load loc tstamp ident var = map (IntraDomElt.set_load loc tstamp ident var)

  let set_store loc tstamp var = map (IntraDomElt.set_store loc tstamp var)

  let get_loaded_locations var = get ~default:[] (IntraDomElt.get_loaded_locations var)

  let is_captured var astate_n =
    match ((var : Var.t), (astate_n : t)) with
    | LogicalVar _, _ ->
        false
    | ProgramVar x, NonTop {captured} ->
        Captured.mem x captured
    | ProgramVar _, Top ->
        true


  let set_passed_to loc timestamp call_exp actuals =
    map (IntraDomElt.set_passed_to loc timestamp call_exp actuals)


  let get_passed_to var ~f = function
    | Top ->
        `Top
    | NonTop {IntraDomElt.passed_to} ->
        let callees =
          PassedTo.find var passed_to |> CalleesWithLoc.filter (fun callee _ -> f callee)
        in
        `PassedTo callees


  let is_lifetime_extended var astate_n =
    is_captured var astate_n
    ||
    match
      get_passed_to var astate_n ~f:(function
        | CalleeWithUnknown.V {callee} ->
            not (Procname.is_shared_ptr_observer callee)
        | CalleeWithUnknown.Unknown ->
            true )
    with
    | `Top ->
        true
    | `PassedTo callees ->
        not (CalleesWithLoc.is_empty callees)
end

module InterDom = struct
  include AbstractDomain.TopLifted (TransitiveInfo)

  let bottom = NonTop TransitiveInfo.bottom

  let is_bottom = get ~default:false TransitiveInfo.is_bottom

  let remember_dropped_elements dropped = map (TransitiveInfo.remember_dropped_elements ~dropped)

  let add_specialized_direct_callee procname specialisation loc =
    map (TransitiveInfo.add_specialized_direct_callee procname specialisation loc)


  let yojson_of_t info_or_top =
    let info = match info_or_top with Top -> TransitiveInfo.bottom | NonTop info -> info in
    TransitiveInfo.yojson_of_t info


  let apply_summary ~callee_pname ~call_loc ~summary ~skip_transitive_accesses non_disj =
    match (non_disj, summary) with
    | Top, _ | _, Top ->
        Top
    | NonTop non_disj, NonTop summary ->
        let non_disj =
          if skip_transitive_accesses then non_disj
          else TransitiveInfo.apply_summary ~callee_pname ~call_loc ~summary non_disj
        in
        NonTop non_disj
end

module OverApproxDomain = struct
  include AbstractDomain.BottomLifted (struct
    type t = AbductiveDomain.t * PathContext.t

    let pp fmt pair = Pp.pair ~fst:AbductiveDomain.pp ~snd:PathContext.pp fmt pair

    let leq ~lhs:(astate_lhs, _) ~rhs:(astate_rhs, _) =
      AbductiveDomain.leq ~lhs:astate_lhs ~rhs:astate_rhs


    let join = PulseJoin.join

    let widen ~prev ~next ~num_iters:_ = join prev next
  end)

  (* this is dodgy but we won't need this for long (famous last words...)  and it behaves the way we
     want for now: when we reach top and start joining with a non-top, non-bottom abstract state,
     then the result is that abstract state again and not top, which means we start "remembering"
     (and joining) abstract states even after reaching top. We never really reach top anyway, top is
     used by {!AbstractInterpreter} as a hack for when there are no executable disjuncts
     (so... bottom!) *)
  let top = bottom

  (* *cough*... see [top] above *)
  let is_top = is_bottom

  let join lhs rhs = if Config.pulse_over_approximate_reasoning then join lhs rhs else bottom

  let widen ~prev ~next ~num_iters =
    if Config.pulse_over_approximate_reasoning then widen ~prev ~next ~num_iters else bottom


  let pp_with_kind pp_kind fmt astate_path =
    let pp fmt (astate, path) = PulsePp.pp pp_kind (Some path) fmt astate in
    AbstractDomain.BottomLiftedUtils.pp pp fmt astate_path
end

type t =
  { intra: IntraDom.t
  ; inter: InterDom.t
  ; has_dropped_disjuncts: AbstractDomain.BooleanOr.t
  ; astate: OverApproxDomain.t }
[@@deriving abstract_domain]

let pp_with_kind pp_kind fmt
    ({intra; inter; has_dropped_disjuncts; astate} [@warning "missing-record-field-pattern"]) =
  F.fprintf fmt "@[over-approx: %a@\n%a,@ %a%s@]"
    (OverApproxDomain.pp_with_kind pp_kind)
    astate IntraDom.pp intra InterDom.pp inter
    (if has_dropped_disjuncts then " (some disjuncts dropped)" else "")


let pp fmt non_disj = pp_with_kind TEXT fmt non_disj

let bottom =
  {intra= IntraDom.bottom; inter= InterDom.bottom; has_dropped_disjuncts= false; astate= Bottom}


let is_bottom
    ({intra; inter; has_dropped_disjuncts; astate} [@warning "missing-record-field-pattern"]) =
  IntraDom.is_bottom intra && InterDom.is_bottom inter
  && AbstractDomain.BooleanOr.is_bottom has_dropped_disjuncts
  && OverApproxDomain.is_bottom astate


let top =
  { intra= IntraDom.top
  ; inter= InterDom.top
  ; has_dropped_disjuncts= true
  ; astate= OverApproxDomain.top }


let is_top ({intra; inter; has_dropped_disjuncts; astate} [@warning "missing-record-field-pattern"])
    =
  IntraDom.is_top intra && InterDom.is_top inter && has_dropped_disjuncts
  && OverApproxDomain.is_top astate


let bottom_keeping_dropped_disjuncts
    ({has_dropped_disjuncts} [@warning "missing-record-field-pattern"]) =
  {bottom with has_dropped_disjuncts}


let top_keeping_dropped_disjuncts ({has_dropped_disjuncts} [@warning "missing-record-field-pattern"])
    =
  {top with has_dropped_disjuncts}


(* faster? *)
let join lhs rhs = if is_bottom lhs then rhs else if is_bottom rhs then lhs else join lhs rhs

let map_intra f ({intra} as x) = {x with intra= f intra}

let map_inter f ({inter} as x) = {x with inter= f inter}

let mark_copy_as_modified ?reached_end ?copy_addr ?get_repr ~is_modified ~copied_into
    ~source_addr_opt =
  map_intra
    (IntraDom.mark_copy_as_modified ?reached_end ?copy_addr ?get_repr ~is_modified ~copied_into
       ~source_addr_opt )


let mark_copies_into_var_as_modified var = map_intra (IntraDom.mark_copies_into_var_as_modified var)

let get_unmodified_copy_vars {intra} = IntraDom.get_unmodified_copy_vars intra

let mark_parameter_as_modified ~is_modified ~var =
  map_intra (IntraDom.mark_parameter_as_modified ~is_modified ~var)


let checked_via_destructor var = map_intra (IntraDom.checked_via_destructor var)

let has_dropped_disjuncts {has_dropped_disjuncts} = has_dropped_disjuncts

let get_copied ~ref_formals ~ptr_formals ~ref_captures ~copy_order {intra; has_dropped_disjuncts} =
  IntraDom.get_copied ~ref_formals ~ptr_formals ~ref_captures ~copy_order ~has_dropped_disjuncts
    intra


let get_const_refable_parameters {intra} = IntraDom.get_const_refable_parameters intra

let add_var copied_into ~copy_addr ~source_addr_opt res =
  map_intra (IntraDom.add_var copied_into ~copy_addr ~source_addr_opt res)


let remove_var var = map_intra (IntraDom.remove_var var)

let has_intermediate_copies {intra} = IntraDom.has_intermediate_copies intra

let mark_intermediates_with_shared_source actuals astate =
  map_intra (IntraDom.mark_intermediates_with_shared_source actuals astate)


type field_source_copy = CopyVar.t * AbstractValue.t

let field_source_copies {intra} = IntraDom.field_source_copies intra

let field_source_copy_source (_, source) = source

let record_source_uses loc timestamp call_exp actuals copies ~reads ~integer_reads ~footprints
    astate =
  map_intra
    (IntraDom.record_source_uses loc timestamp call_exp actuals copies ~reads ~integer_reads
       ~footprints astate )


let keep_overwritten_copy copy astate = map_intra (IntraDom.keep_overwritten_copy copy astate)

let mark_intermediate_with_moved_source copied_var =
  map_intra (IntraDom.mark_intermediate_with_moved_source copied_var)


let record_suspension loc timestamp = map_intra (IntraDom.record_suspension loc timestamp)

let add_field copied_field ~source_addr_opt res =
  map_intra (IntraDom.add_field copied_field ~source_addr_opt res)


let add_parameter parameter_var res = map_intra (IntraDom.add_parameter parameter_var res)

let is_checked_via_destructor var {intra} = IntraDom.is_checked_via_destructor var intra

let set_captured_variables exp = map_intra (IntraDom.set_captured_variables exp)

let record_closure_store loc timestamp ~rhs_addr ~is_escape astate =
  map_intra (IntraDom.record_closure_store loc timestamp ~rhs_addr ~is_escape astate)


let record_closure_load ~src ~dst astate = map_intra (IntraDom.record_closure_load ~src ~dst astate)

let record_closure_call loc timestamp ~callee ~actuals ~has_new_unknown_effect astate =
  map_intra
    (IntraDom.record_closure_call loc timestamp ~callee ~actuals ~has_new_unknown_effect astate)


let set_locked = map_intra IntraDom.set_locked

let is_locked {intra} = IntraDom.is_locked intra

let set_load loc tstamp ident var astate_n =
  if Ident.is_none ident then astate_n
  else map_intra (IntraDom.set_load loc tstamp ident var) astate_n


let set_store loc tstamp var = map_intra (IntraDom.set_store loc tstamp var)

let get_loaded_locations var {intra} = IntraDom.get_loaded_locations var intra

let set_passed_to loc timestamp call_exp actuals =
  map_intra (IntraDom.set_passed_to loc timestamp call_exp actuals)


let is_lifetime_extended var {intra} = IntraDom.is_lifetime_extended var intra

let remember_dropped_disjuncts disjuncts non_disj =
  let non_disj =
    if List.is_empty disjuncts then non_disj else {non_disj with has_dropped_disjuncts= true}
  in
  List.fold disjuncts ~init:non_disj ~f:(fun non_disj (exec, path) ->
      match exec with
      | ExecutionDomain.ContinueProgram astate ->
          let inter =
            InterDom.remember_dropped_elements astate.AbductiveDomain.transitive_info non_disj.inter
          in
          let astate = OverApproxDomain.join (NonBottom (astate, path)) non_disj.astate in
          {non_disj with inter; astate}
      | _ ->
          non_disj )


let add_specialized_direct_callee procname specialisation loc non_disj =
  map_inter (InterDom.add_specialized_direct_callee procname specialisation loc) non_disj


let bind (execs, non_disj) ~f =
  List.rev execs
  |> List.fold ~init:([], bottom) ~f:(fun (acc, joined_non_disj) elt ->
      let l, new_non_disj = f elt non_disj in
      (l @ acc, join joined_non_disj new_non_disj) )


(* start executing each disjunct with an empty non-disjunctive domain; the non-disjunctive state
   before the instruction will be executed separately by [exec] below from [AbstractInterpreter]
   calling Pulse.ml's [exec_instr_non_disj] *)
let for_disjunct_exec_instr non_disj = {non_disj with astate= Bottom}

let exec non_disj ~exec_instr =
  if Config.pulse_over_approximate_reasoning then
    match non_disj.astate with
    | Bottom ->
        bottom
    | NonBottom (astate, path) ->
        (* move the abstract state from the non-disjunctive part into a single disjunct *)
        let non_disj = {non_disj with astate= Bottom} in
        (* set the context to "non-disjunctive" *)
        let path = PathContext.set_is_non_disj path in
        let exec_states_paths, non_disj =
          exec_instr ((ExecutionDomain.ContinueProgram astate, path), non_disj)
        in
        let astate =
          List.fold exec_states_paths ~init:Bottom ~f:(fun astate_join (exec_state, path) ->
              match (exec_state : ExecutionDomain.t) with
              | ContinueProgram astate ->
                  OverApproxDomain.join astate_join (NonBottom (astate, path))
              | _ ->
                  (* TODO: we may want separate over-approximate states for other kinds of
                     disjuncts, especially for exceptional disjuncts *)
                  astate_join )
        in
        if OverApproxDomain.is_bottom astate then bottom else {non_disj with astate}
  else non_disj


let join_to_astate astate non_disj =
  {non_disj with astate= OverApproxDomain.join non_disj.astate astate}


let astate_is_bottom {astate} = OverApproxDomain.is_bottom astate

type summary =
  { transitive_info: InterDom.t
  ; has_dropped_disjuncts: AbstractDomain.BooleanOr.t
  ; astate: AbductiveDomain.Summary.t AbstractDomain.Types.bottom_lifted
  ; move_operation_copies: AbstractDomain.BooleanOr.t
        (** the procedure is a move operation and copies rather than moves, so [std::move] into it
            buys nothing *) }

let make_summary proc_attributes location
    ({inter= transitive_info; has_dropped_disjuncts; astate} : t) =
  let astate =
    match astate with
    | Bottom ->
        Bottom
    | NonBottom (astate, _path) -> (
      match AbductiveDomain.Summary.of_post proc_attributes location astate with
      | Sat (Ok summary) ->
          NonBottom summary
      | _ ->
          (* TODO(join): we should be more lenient here *) Bottom )
  in
  {transitive_info; has_dropped_disjuncts; astate; move_operation_copies= false}


let apply_summary ~callee_pname ~call_loc ~skip_transitive_accesses (non_disj : t) summary =
  let non_disj =
    { non_disj with
      has_dropped_disjuncts=
        AbstractDomain.BooleanOr.join non_disj.has_dropped_disjuncts summary.has_dropped_disjuncts
    }
  in
  map_inter
    (InterDom.apply_summary ~callee_pname ~call_loc ~skip_transitive_accesses
       ~summary:summary.transitive_info )
    non_disj


module Summary = struct
  type t = summary

  let yojson_of_t {transitive_info} = InterDom.yojson_of_t transitive_info

  let pp fmt {transitive_info; has_dropped_disjuncts; astate; move_operation_copies} =
    F.fprintf fmt "over-approx:@[%a@]@\n%a%s%s"
      (AbstractDomain.BottomLiftedUtils.pp AbductiveDomain.Summary.pp)
      astate InterDom.pp transitive_info
      (if has_dropped_disjuncts then " (some disjuncts dropped)" else "")
      (if move_operation_copies then " (move operation copies)" else "")


  let bottom =
    { transitive_info= InterDom.bottom
    ; has_dropped_disjuncts= AbstractDomain.BooleanOr.bottom
    ; astate= Bottom
    ; move_operation_copies= AbstractDomain.BooleanOr.bottom }


  let join
      { transitive_info= transitive_info1
      ; has_dropped_disjuncts= has_dropped_disjuncts1
      ; astate= astate1
      ; move_operation_copies= move_operation_copies1 }
      { transitive_info= transitive_info2
      ; has_dropped_disjuncts= has_dropped_disjuncts2
      ; astate= astate2
      ; move_operation_copies= move_operation_copies2 } =
    { transitive_info= InterDom.join transitive_info1 transitive_info2
    ; has_dropped_disjuncts=
        AbstractDomain.BooleanOr.join has_dropped_disjuncts1 has_dropped_disjuncts2
    ; astate= AbstractDomain.BottomLiftedUtils.join PulseJoin.join_summaries astate1 astate2
    ; move_operation_copies=
        AbstractDomain.BooleanOr.join move_operation_copies1 move_operation_copies2 }


  let get_transitive_info_if_not_top {transitive_info} =
    match transitive_info with Top -> None | NonTop transitive_info -> Some transitive_info


  let has_dropped_disjuncts {has_dropped_disjuncts} = has_dropped_disjuncts

  let get_pre_post {astate} = astate

  let set_move_operation_copies move_operation_copies summary = {summary with move_operation_copies}

  let move_operation_copies {move_operation_copies} = move_operation_copies
end
