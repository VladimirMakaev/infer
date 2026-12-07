(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging

type nullability = {nonnull: bool; nullable: bool} [@@deriving equal]

type t = {formals: nullability list; ret: nullability} [@@deriving equal]

let none = {nonnull= false; nullable= false}

(* the class names the clang frontend gives these annotations; [Annotations] defines them but is
   not visible from here *)
let of_annots annots =
  let has class_names =
    List.exists annots ~f:(fun {Annot.class_name} ->
        List.mem class_names class_name ~equal:String.equal )
  in
  {nonnull= has ["Nonnull"; "NonnullParameter"]; nullable= has ["Nullable"]}


let of_attributes ({formals; ret_annots} : ProcAttributes.t) =
  let t =
    { formals= List.map formals ~f:(fun (_, _, annots) -> of_annots annots)
    ; ret= of_annots ret_annots }
  in
  Option.some_if (List.exists (t.ret :: t.formals) ~f:(fun n -> n.nonnull || n.nullable)) t


let is_explicit {nonnull; nullable} = not (Bool.equal nonnull nullable)

let union n1 n2 = {nonnull= n1.nonnull || n2.nonnull; nullable= n1.nullable || n2.nullable}

let rec union_formals formals1 formals2 =
  match (formals1, formals2) with
  | [], formals | formals, [] ->
      formals
  | n1 :: formals1, n2 :: formals2 ->
      union n1 n2 :: union_formals formals1 formals2


let resolve ~local declarations =
  let all =
    List.fold
      (Option.to_list local @ declarations)
      ~init:{formals= []; ret= none}
      ~f:(fun all t -> {formals= union_formals all.formals t.formals; ret= union all.ret t.ret})
  in
  let resolve_one local declared =
    if is_explicit local then local
    else if declared.nullable then {nonnull= false; nullable= true}
    else declared
  in
  let rec resolve_formals local declared =
    match (local, declared) with
    | [], declared ->
        List.map declared ~f:(resolve_one none)
    | local :: locals, declared :: declareds ->
        resolve_one local declared :: resolve_formals locals declareds
    | _ :: _, [] ->
        (* [all] includes [local] *)
        []
  in
  let local = Option.value local ~default:{formals= []; ret= none} in
  {formals= resolve_formals local.formals all.formals; ret= resolve_one local.ret all.ret}


let records proc_name = Procname.is_clang proc_name && not (Procname.is_objc_method proc_name)

module SQLite = struct
  type nonrec t = t

  (* one character per formal, then one for the result: readable in the database *)
  let to_char = function
    | {nonnull= false; nullable= false} ->
        '-'
    | {nonnull= true; nullable= false} ->
        'n'
    | {nonnull= false; nullable= true} ->
        'q'
    | {nonnull= true; nullable= true} ->
        'b'


  let of_char = function
    | '-' ->
        none
    | 'n' ->
        {nonnull= true; nullable= false}
    | 'q' ->
        {nonnull= false; nullable= true}
    | 'b' ->
        {nonnull= true; nullable= true}
    | c ->
        L.die InternalError "unexpected declared nullability '%c'" c


  let serialize {formals; ret} =
    Sqlite3.Data.TEXT (String.of_char_list (List.map formals ~f:to_char @ [':'; to_char ret]))


  let deserialize (data : Sqlite3.Data.t) =
    match data with
    | TEXT text -> (
      match String.lsplit2 text ~on:':' with
      | Some (formals, ret) when Int.equal (String.length ret) 1 ->
          {formals= String.to_list formals |> List.map ~f:of_char; ret= of_char ret.[0]}
      | _ ->
          L.die InternalError "unexpected declared nullability %s" text )
    | _ ->
        L.die InternalError "declared nullability is stored as text"
end
