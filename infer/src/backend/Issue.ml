(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging

type err_desc_ = Localise.error_desc

(* compare the descs that stand for issues' own (see [Localise.identity_desc]), so that a reworded
   message neither merges nor splits issues *)
let compare_err_desc_ = Localise.compare_identity

type err_key_ = Errlog.err_key = private
  {severity: IssueType.severity; issue_type: IssueType.t; err_desc: err_desc_}
[@@deriving compare]

(* NOTE: field order determines how issues are sorted *)
type t =
  { err_data: Errlog.err_data
  ; err_key: err_key_
  ; proc_location_opt: Location.t option
  ; proc_name: Procname.t }
[@@deriving compare]

(** Wrapper of an issue that compares all parts except the procname *)
type err_data_ = Errlog.err_data

(* no derived compare for err_data; just compare the locations *)
let compare_err_data_ (err_data1 : Errlog.err_data) (err_data2 : Errlog.err_data) =
  Location.compare err_data1.loc err_data2.loc


type t_ignore_duplicates = t =
  { err_data: err_data_
  ; err_key: err_key_
  ; proc_location_opt: Location.t option
  ; proc_name: Procname.t [@ignore] }
[@@deriving compare]

(* If two issues are identical except for their procnames, they are probably duplicate reports on
     two different instantiations of the same template. We don't want to spam users by reporting
     identical warning on the same line. Accomplish this by sorting without regard to procname, then
     de-duplicating. *)
(* [deduped] keeps one issue of each group of [issues] equal by [compare], in order: the one kept
   also stands for the reports of the others, which nothing will show ([Errlog.absorb]) *)
let keep_origins ~compare issues deduped =
  let names_no_value {err_data} =
    Option.is_none err_data.Errlog.origin.shown && List.is_empty err_data.Errlog.origin.values
  in
  if List.for_all issues ~f:names_no_value then deduped
  else
    let groups =
      List.sort ~compare issues
      |> List.group ~break:(fun issue1 issue2 -> compare issue1 issue2 <> 0)
    in
    List.map2_exn deduped groups ~f:(fun kept group ->
        let err_data =
          List.fold group ~init:kept.err_data ~f:(fun err_data other ->
              if phys_equal other kept then err_data
              else
                Errlog.absorb
                  ~same_procedure:(Procname.equal kept.proc_name other.proc_name)
                  err_data other.err_data )
        in
        if phys_equal err_data kept.err_data then kept else {kept with err_data} )


let sort_filter_issues issues =
  let issues' =
    (* FIXME(T54950303) replace use of filtering with deduplicate *)
    let compare = if Config.filtering then compare_t_ignore_duplicates else compare in
    List.dedup_and_sort ~compare issues |> keep_origins ~compare issues
  in
  ( if Config.developer_mode then
      let num_pruned_issues = List.length issues - List.length issues' in
      if num_pruned_issues > 0 then
        L.user_warning "Note: pruned %d duplicate issues@\n" num_pruned_issues ) ;
  issues'
