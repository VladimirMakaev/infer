(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging

(* The captured call graph: the procedures with a CFG, numbered, keyed by their unique ids so that
   no procedure attributes have to be loaded, and for each one the calls to procedures with a CFG.
   The name of a procedure is only known if some procedure calls it, which is the case of every
   member of a component with more than one procedure. *)
type graph = {names: Procname.t option array; succs: int list array}

let load_graph () =
  let db = Database.get_database CaptureDatabase in
  let stmt = Sqlite3.prepare db "SELECT proc_uid, callees FROM procedures WHERE cfg IS NOT NULL" in
  let ids = Hashtbl.create (module String) in
  let rev_callees = ref [] in
  SqliteUtils.result_fold_rows db ~log:"loading captured callees" stmt ~init:() ~f:(fun () stmt ->
      let proc_uid = Sqlite3.column_text stmt 0 in
      if not (Hashtbl.mem ids proc_uid) then (
        Hashtbl.set ids ~key:proc_uid ~data:(Hashtbl.length ids) ;
        let callees : Procname.t list = Sqlite3.column stmt 1 |> Procname.SQLiteList.deserialize in
        rev_callees := callees :: !rev_callees ) ) ;
  let callees = Array.of_list_rev !rev_callees in
  let names = Array.create ~len:(Array.length callees) None in
  let id_of_callee =
    let cache = Procname.Hash.create 1024 in
    fun callee ->
      match Procname.Hash.find_opt cache callee with
      | Some id_opt ->
          id_opt
      | None ->
          let id_opt = Hashtbl.find ids (Procname.to_unique_id callee) in
          Option.iter id_opt ~f:(fun id -> names.(id) <- Some callee) ;
          Procname.Hash.add cache callee id_opt ;
          id_opt
  in
  let succs =
    Array.map callees ~f:(fun callees ->
        List.filter_map callees ~f:id_of_callee |> List.dedup_and_sort ~compare:Int.compare )
  in
  {names; succs}


(* Tarjan's algorithm, without recursion; returns the components with more than one node *)
let nontrivial_components succs =
  let n = Array.length succs in
  let index = Array.create ~len:n (-1) in
  let lowlink = Array.create ~len:n 0 in
  let on_stack = Array.create ~len:n false in
  let counter = ref 0 in
  let stack = Stack.create () in
  let components = ref [] in
  let enter calls v =
    index.(v) <- !counter ;
    lowlink.(v) <- !counter ;
    incr counter ;
    Stack.push stack v ;
    on_stack.(v) <- true ;
    Stack.push calls (v, ref succs.(v))
  in
  let visit root =
    let calls = Stack.create () in
    enter calls root ;
    while not (Stack.is_empty calls) do
      let v, to_visit = Stack.top_exn calls in
      match !to_visit with
      | w :: rest ->
          to_visit := rest ;
          if index.(w) < 0 then enter calls w
          else if on_stack.(w) then lowlink.(v) <- Int.min lowlink.(v) index.(w)
      | [] -> (
          Stack.pop calls |> ignore ;
          Stack.top calls
          |> Option.iter ~f:(fun (u, _) -> lowlink.(u) <- Int.min lowlink.(u) lowlink.(v)) ;
          if Int.equal lowlink.(v) index.(v) then
            let rec pop component =
              let w = Stack.pop_exn stack in
              on_stack.(w) <- false ;
              if Int.equal w v then w :: component else pop (w :: component)
            in
            match pop [] with
            | _ :: _ :: _ as component ->
                components := component :: !components
            | _ ->
                () )
    done
  in
  for v = 0 to n - 1 do
    if index.(v) < 0 then visit v
  done ;
  !components


let compare_procs (arity1, proc_name1) (arity2, proc_name2) =
  let compare_arity = Int.compare arity1 arity2 in
  if Int.equal compare_arity 0 then Procname.compare proc_name1 proc_name2 else compare_arity


let components =
  SafeLazy.make
    ( lazy
      (let {names; succs} = load_graph () in
       let components = nontrivial_components succs in
       L.debug Analysis Quiet "Found %d recursive components in the captured call graph@\n"
         (List.length components) ;
       List.fold components ~init:Procname.Map.empty ~f:(fun members_of component ->
           let members =
             List.filter_map component ~f:(fun v ->
                 Option.map names.(v) ~f:(fun proc_name ->
                     let arity =
                       Attributes.load proc_name
                       |> Option.value_map ~default:0 ~f:(fun attrs ->
                           List.length attrs.ProcAttributes.formals )
                     in
                     (arity, proc_name) ) )
             |> List.sort ~compare:compare_procs |> List.map ~f:snd
           in
           List.fold members ~init:members_of ~f:(fun members_of proc_name ->
               Procname.Map.add proc_name members members_of ) ) ) )


let members proc_name = Procname.Map.find_opt proc_name (SafeLazy.force components)

let force () = SafeLazy.force components |> ignore
