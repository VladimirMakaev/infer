(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging

type arg = int [@@deriving compare, equal]

type family =
  | Self
  | Destructor of Typ.Name.t
  | Constructors of Typ.Name.t
  | CallOperator of Typ.Name.t
  | Function of Procname.t
  | Unresolved of string
[@@deriving compare, equal]

type escape = HandsToUnknown of arg list | Stores of {value: arg; into: arg}
[@@deriving compare, equal]

type t = {calls: family list; escapes: escape list option} [@@deriving compare, equal]

let pp_family fmt = function
  | Self ->
      F.pp_print_string fmt "self"
  | Destructor name ->
      F.fprintf fmt "destructor of %a" Typ.Name.pp name
  | Constructors name ->
      F.fprintf fmt "constructors of %a" Typ.Name.pp name
  | CallOperator name ->
      F.fprintf fmt "operator() of %a" Typ.Name.pp name
  | Function pname ->
      Procname.pp fmt pname
  | Unresolved why ->
      F.fprintf fmt "unresolved (%s)" why


let pp fmt {calls; escapes} =
  F.fprintf fmt "calls [%a]; escapes %s"
    (Pp.semicolon_seq ~print_env:Pp.text_break pp_family)
    calls
    ( match escapes with
    | None ->
        "undeclared"
    | Some l ->
        Printf.sprintf "%d declared" (List.length l) )


let undeclared = {calls= []; escapes= None}

let opaque why = {undeclared with calls= [Unresolved why]}

let calls calls = {undeclared with calls}

let with_escapes escapes t = {t with escapes= Some escapes}

let union = function
  | [] ->
      undeclared
  | [t] ->
      t
  | ts ->
      { calls= List.concat_map ts ~f:(fun {calls} -> calls)
      ; escapes=
          List.fold ts ~init:(Some []) ~f:(fun acc {escapes} ->
              match (acc, escapes) with Some l, Some l' -> Some (l @ l') | _ -> None ) }


(** the classes a static type reaches through pointers, references, arrays and template arguments *)
let rec classes_of_typ acc (typ : Typ.t) =
  match typ.desc with
  | Tptr (typ, _) | Tarray {elt= typ} ->
      classes_of_typ acc typ
  | Tstruct name ->
      if List.mem acc name ~equal:Typ.Name.equal then acc
      else
        let acc = name :: acc in
        let args =
          match name with
          | CppClass {template_spec_info= Template {args}} ->
              List.filter_map args ~f:(function Typ.TType typ -> Some typ | _ -> None)
          | _ ->
              []
        in
        List.fold args ~init:acc ~f:classes_of_typ
  | Tint _ | Tfloat _ | Tvoid | Tfun _ | TVar _ ->
      acc


let lifetime_of_arg_classes _tenv args =
  List.fold args ~init:[] ~f:(fun acc (_, typ) -> classes_of_typ acc typ)
  |> List.rev
  |> List.concat_map ~f:(fun name -> [Constructors name; Destructor name])


(* the [operator()] methods of a class, template instances included (["operator()<int>"]) *)
let call_operators tenv name =
  let is_call_operator pname =
    let meth = Procname.get_method pname in
    String.equal "operator()" (String.lsplit2 meth ~on:'<' |> Option.value_map ~default:meth ~f:fst)
  in
  match Tenv.lookup tenv name with
  | Some {Struct.methods} ->
      List.filter_map methods ~f:(fun {Struct.name} -> Option.some_if (is_call_operator name) name)
  | None ->
      []


(* [Typ.strip_ptr] asserts on a non-pointer: a callable often arrives by value *)
let pointee (typ : Typ.t) = match typ.desc with Tptr (pointee, _) -> pointee | _ -> typ

let callable tenv ((exp : Exp.t), (typ : Typ.t)) =
  match exp with
  | Const (Cfun pname) ->
      Function pname
  | _ -> (
    match (pointee typ).desc with
    | Tstruct name when List.exists (call_operators tenv name) ~f:Procname.is_cpp_lambda ->
        (* a lambda's class is final: its dynamic type is its static type *)
        CallOperator name
    | _ ->
        Unresolved "callable resolved from the abstract state" )


let expand tenv ~callee = function
  | Self ->
      Some (Procname.Set.singleton callee)
  | Destructor name ->
      Some
        (Option.value_map
           (Tenv.find_cpp_destructor tenv name)
           ~default:Procname.Set.empty ~f:Procname.Set.singleton )
  | Constructors name ->
      Some (Procname.Set.of_list (Tenv.find_cpp_constructor tenv name))
  | CallOperator name ->
      Some (Procname.Set.of_list (call_operators tenv name))
  | Function pname ->
      Some (Procname.Set.singleton pname)
  | Unresolved _ ->
      None


let expansion tenv ~callee {calls} =
  List.fold_until calls ~init:Procname.Set.empty
    ~f:(fun acc family ->
      match expand tenv ~callee family with
      | None ->
          Stop None
      | Some set ->
          Continue (Procname.Set.union acc set) )
    ~finish:Option.some


let covers tenv ~callee t pname =
  Option.value_map (expansion tenv ~callee t) ~default:true ~f:(Procname.Set.mem pname)


let reported = DLS.new_key (fun () -> String.Hash_set.create ())

let violation ~model what =
  let msg =
    F.asprintf "the model of %a %s, which its declared callee effects do not allow" Procname.pp
      model what
  in
  if Config.debug_exceptions then L.die InternalError "%s" msg
  else if not (Hash_set.mem (DLS.get reported) msg) then (
    Hash_set.add (DLS.get reported) msg ;
    L.internal_error "%s@\n" msg )


module Running = struct
  type model_frame =
    { callee: Procname.t
    ; declared: t Lazy.t
    ; allowed: Procname.Set.t option Lazy.t  (** [None]: anything *) }

  type frame = Procedure  (** a procedure's own analysis *) | Model of model_frame

  let stack : frame list DLS.key = DLS.new_key (fun () -> [])

  let push frame ~f =
    let saved = DLS.get stack in
    DLS.set stack (frame :: saved) ;
    Exn.protect ~f ~finally:(fun () -> DLS.set stack saved)


  let with_procedure ~f = push Procedure ~f

  let with_model tenv ~callee declared ~f =
    let allowed = lazy (expansion tenv ~callee (Lazy.force declared)) in
    push (Model {callee; declared; allowed}) ~f


  let check_model {callee; allowed} pname ~what =
    match Lazy.force allowed with
    | Some allowed when not (Procname.Set.mem pname allowed) ->
        violation ~model:callee (F.asprintf "%s %a" what Procname.pp pname)
    | _ ->
        ()


  let outside_model what pname =
    let msg =
      F.asprintf "code outside a model the engine selected %s %a with a capability" what Procname.pp
        pname
    in
    if Config.debug_exceptions then L.die InternalError "%s" msg
    else if not (Hash_set.mem (DLS.get reported) msg) then (
      Hash_set.add (DLS.get reported) msg ;
      L.internal_error "%s@\n" msg )


  (* a capability is only ever used while the model it was given to runs: under any other frame it
     is a capability that escaped its model, or one obtained some other way *)
  let check_capability pname ~what =
    match DLS.get stack with
    | Model frame :: _ ->
        check_model frame pname ~what
    | Procedure :: _ | [] ->
        outside_model what pname


  (* the engine's own requests are made under its procedure frame *)
  let check_summary_request pname =
    let what = "asked for the summary of" in
    match DLS.get stack with
    | Model frame :: _ ->
        check_model frame pname ~what
    | Procedure :: _ ->
        ()
    | [] ->
        outside_model what pname


  let check_dispatch pname = check_capability pname ~what:"ran"

  let check_capability_summary_request pname =
    check_capability pname ~what:"asked for the summary of"


  let summary_request_without_capability pname =
    match DLS.get stack with
    | Model {callee} :: _ ->
        violation ~model:callee
          (F.asprintf "asked for the summary of %a without a capability" Procname.pp pname)
    | Procedure :: _ | [] ->
        outside_model "asked for the summary of" pname


  let check_unknown_call () =
    match DLS.get stack with
    | Model {callee; declared} :: _ -> (
      match (Lazy.force declared).escapes with
      | Some escapes
        when not (List.exists escapes ~f:(function HandsToUnknown _ -> true | _ -> false)) ->
          violation ~model:callee "handed its arguments to unknown code"
      | _ ->
          () )
    | Procedure :: _ | [] ->
        ()


  let depth () = List.length (DLS.get stack)
end

let reported_violations () = Hash_set.to_list (DLS.get reported)
