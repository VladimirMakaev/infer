(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd

(* file used only to apply the deriver through [inline] and commit the generated functions
   so as to track changes *)

type record = {s: string; i: int; i_opt: int option}
[@@deriving equal, hash] [@@deriving_inline normalize]

include
  struct
    [@@@ocaml.warning "-60"]
    let _ = fun (_ : record) -> ()
    include
      struct
        [@@@ocaml.warning "-32-39"]
        let rec normalizer_hash_record { s; i; i_opt;_} =
          HashNormalizer.mix
            (HashNormalizer.mix
               (HashNormalizer.mix 0
                  (HashNormalizer.String.normalizer_hash s))
               (Stdlib.Hashtbl.hash i))
            ((HashNormalizer.hash_option Stdlib.Hashtbl.hash) i_opt)
        let _ = normalizer_hash_record
      end
    let (hash_normalize_find_opt_record, hash_normalize_add_record) =
      let module H =
        (Stdlib.Hashtbl.Make)(struct
                                type nonrec t = record HashNormalizer.keyed
                                let equal (key : t) (key' : t) =
                                  equal_record key.HashNormalizer.value
                                    key'.HashNormalizer.value
                                let _ = equal
                                let hash (key : t) = key.HashNormalizer.hash
                                let _ = hash
                              end) in
        let table : record H.t Domain.DLS.key =
          Domain.DLS.new_key (fun () -> H.create 16) in
        let () =
          HashNormalizer.register_reset
            (fun () -> H.reset @@ (Domain.DLS.get table)) in
        ((fun hash t ->
            H.find_opt (Domain.DLS.get table)
              { HashNormalizer.hash = hash; value = t }),
          (fun hash t ->
             H.add (Domain.DLS.get table)
               { HashNormalizer.hash = hash; value = t } t))
    let _ = hash_normalize_find_opt_record
    and _ = hash_normalize_add_record
    let rec hash_normalize_record =
      let normalize t =
        let { s; i; i_opt } = t in
        let s' = HashNormalizer.String.hash_normalize s in
        if phys_equal s s' then t else { s = s'; i; i_opt } in
      fun t ->
        let key_hash = normalizer_hash_record t in
        match hash_normalize_find_opt_record key_hash t with
        | Some t' -> t'
        | None ->
            let normalized = normalize t in
            let normalized_hash =
              if phys_equal normalized t
              then key_hash
              else normalizer_hash_record normalized in
            (hash_normalize_add_record normalized_hash normalized; normalized)
    and hash_normalize_record_opt =
      function
      | Some _ as some_t ->
          IOption.map_changed ~equal:phys_equal ~f:hash_normalize_record
            some_t
      | None -> None
    and hash_normalize_record_list ts =
      IList.map_changed ~equal:phys_equal ~f:hash_normalize_record ts
    let _ = hash_normalize_record
    and _ = hash_normalize_record_opt
    and _ = hash_normalize_record_list
  end[@@ocaml.doc "@inline"]
[@@@end]

type tuple = string * int * string [@@deriving equal, hash] [@@deriving_inline normalize]

include
  struct
    [@@@ocaml.warning "-60"]
    let _ = fun (_ : tuple) -> ()
    include
      struct
        [@@@ocaml.warning "-32-39"]
        let rec normalizer_hash_tuple (h0, h1, h2) =
          HashNormalizer.mix
            (HashNormalizer.mix
               (HashNormalizer.mix 0
                  (HashNormalizer.String.normalizer_hash h0))
               (Stdlib.Hashtbl.hash h1))
            (HashNormalizer.String.normalizer_hash h2)
        let _ = normalizer_hash_tuple
      end
    let (hash_normalize_find_opt_tuple, hash_normalize_add_tuple) =
      let module H =
        (Stdlib.Hashtbl.Make)(struct
                                type nonrec t = tuple HashNormalizer.keyed
                                let equal (key : t) (key' : t) =
                                  equal_tuple key.HashNormalizer.value
                                    key'.HashNormalizer.value
                                let _ = equal
                                let hash (key : t) = key.HashNormalizer.hash
                                let _ = hash
                              end) in
        let table : tuple H.t Domain.DLS.key =
          Domain.DLS.new_key (fun () -> H.create 16) in
        let () =
          HashNormalizer.register_reset
            (fun () -> H.reset @@ (Domain.DLS.get table)) in
        ((fun hash t ->
            H.find_opt (Domain.DLS.get table)
              { HashNormalizer.hash = hash; value = t }),
          (fun hash t ->
             H.add (Domain.DLS.get table)
               { HashNormalizer.hash = hash; value = t } t))
    let _ = hash_normalize_find_opt_tuple
    and _ = hash_normalize_add_tuple
    let rec hash_normalize_tuple =
      let normalize t =
        let (x0, x1, x2) = t in
        let x2' = HashNormalizer.String.hash_normalize x2 in
        let x0' = HashNormalizer.String.hash_normalize x0 in
        if (phys_equal x2 x2') && (phys_equal x0 x0')
        then t
        else (x0', x1, x2') in
      fun t ->
        let key_hash = normalizer_hash_tuple t in
        match hash_normalize_find_opt_tuple key_hash t with
        | Some t' -> t'
        | None ->
            let normalized = normalize t in
            let normalized_hash =
              if phys_equal normalized t
              then key_hash
              else normalizer_hash_tuple normalized in
            (hash_normalize_add_tuple normalized_hash normalized; normalized)
    and hash_normalize_tuple_opt =
      function
      | Some _ as some_t ->
          IOption.map_changed ~equal:phys_equal ~f:hash_normalize_tuple
            some_t
      | None -> None
    and hash_normalize_tuple_list ts =
      IList.map_changed ~equal:phys_equal ~f:hash_normalize_tuple ts
    let _ = hash_normalize_tuple
    and _ = hash_normalize_tuple_opt
    and _ = hash_normalize_tuple_list
  end[@@ocaml.doc "@inline"]
[@@@end]

type variant =
  | NoArgs
  | String of string
  | Int of int
  | Tuple of int * string
  | Record of {i: int; s: string}
  | NonInline of record
[@@deriving equal, hash] [@@deriving_inline normalize]

include
  struct
    [@@@ocaml.warning "-60"]
    let _ = fun (_ : variant) -> ()
    include
      struct
        [@@@ocaml.warning "-32-39"]
        let rec normalizer_hash_variant t =
          match t with
          | NoArgs -> 0
          | String h0 ->
              HashNormalizer.mix 1 (HashNormalizer.String.normalizer_hash h0)
          | Int h0 -> HashNormalizer.mix 2 (Stdlib.Hashtbl.hash h0)
          | Tuple (h0, h1) ->
              HashNormalizer.mix
                (HashNormalizer.mix 3 (Stdlib.Hashtbl.hash h0))
                (HashNormalizer.String.normalizer_hash h1)
          | Record { i; s;_} ->
              HashNormalizer.mix
                (HashNormalizer.mix 4 (Stdlib.Hashtbl.hash i))
                (HashNormalizer.String.normalizer_hash s)
          | NonInline h0 -> HashNormalizer.mix 5 (normalizer_hash_record h0)
        let _ = normalizer_hash_variant
      end
    let (hash_normalize_find_opt_variant, hash_normalize_add_variant) =
      let module H =
        (Stdlib.Hashtbl.Make)(struct
                                type nonrec t = variant HashNormalizer.keyed
                                let equal (key : t) (key' : t) =
                                  equal_variant key.HashNormalizer.value
                                    key'.HashNormalizer.value
                                let _ = equal
                                let hash (key : t) = key.HashNormalizer.hash
                                let _ = hash
                              end) in
        let table : variant H.t Domain.DLS.key =
          Domain.DLS.new_key (fun () -> H.create 16) in
        let () =
          HashNormalizer.register_reset
            (fun () -> H.reset @@ (Domain.DLS.get table)) in
        ((fun hash t ->
            H.find_opt (Domain.DLS.get table)
              { HashNormalizer.hash = hash; value = t }),
          (fun hash t ->
             H.add (Domain.DLS.get table)
               { HashNormalizer.hash = hash; value = t } t))
    let _ = hash_normalize_find_opt_variant
    and _ = hash_normalize_add_variant
    let rec hash_normalize_variant =
      let normalize t =
        match t with
        | NoArgs -> t
        | String x0 ->
            let x0' = HashNormalizer.String.hash_normalize x0 in
            if phys_equal x0 x0' then t else String x0'
        | Int _ -> t
        | Tuple (x0, x1) ->
            let x1' = HashNormalizer.String.hash_normalize x1 in
            if phys_equal x1 x1' then t else Tuple (x0, x1')
        | Record { i; s } ->
            let s' = HashNormalizer.String.hash_normalize s in
            if phys_equal s s' then t else Record { i; s = s' }
        | NonInline x0 ->
            let x0' = hash_normalize_record x0 in
            if phys_equal x0 x0' then t else NonInline x0' in
      fun t ->
        let key_hash = normalizer_hash_variant t in
        match hash_normalize_find_opt_variant key_hash t with
        | Some t' -> t'
        | None ->
            let normalized = normalize t in
            let normalized_hash =
              if phys_equal normalized t
              then key_hash
              else normalizer_hash_variant normalized in
            (hash_normalize_add_variant normalized_hash normalized;
             normalized)
    and hash_normalize_variant_opt =
      function
      | Some _ as some_t ->
          IOption.map_changed ~equal:phys_equal ~f:hash_normalize_variant
            some_t
      | None -> None
    and hash_normalize_variant_list ts =
      IList.map_changed ~equal:phys_equal ~f:hash_normalize_variant ts
    let _ = hash_normalize_variant
    and _ = hash_normalize_variant_opt
    and _ = hash_normalize_variant_list
  end[@@ocaml.doc "@inline"]
[@@@end]

module SourceFile = struct
  type t =
    | HashedBuckOut of string
        (** source file only exists during build under some non-deterministic prefix; however, the
            value here has been post processed to remove non-determinism *)
    | Invalid of {ml_source_file: string}
    | Absolute of string
    | RelativeProjectRoot of string  (** path of the source file relative to the project root *)
    | RelativeProjectRootAndWorkspace of
        { workspace_rel_root: string
              (** path relative to the workspace of the project root with respect to which the
                  source file was captured *)
        ; rel_path: string  (** path of the source file relative to the project root *) }
  [@@deriving equal, hash] [@@deriving_inline normalize]


include
  struct
    [@@@ocaml.warning "-60"]
    let _ = fun (_ : t) -> ()
    include
      struct
        [@@@ocaml.warning "-32-39"]
        let rec normalizer_hash t =
          match t with
          | HashedBuckOut h0 ->
              HashNormalizer.mix 0 (HashNormalizer.String.normalizer_hash h0)
          | Invalid { ml_source_file;_} ->
              HashNormalizer.mix 1
                (HashNormalizer.String.normalizer_hash ml_source_file)
          | Absolute h0 ->
              HashNormalizer.mix 2 (HashNormalizer.String.normalizer_hash h0)
          | RelativeProjectRoot h0 ->
              HashNormalizer.mix 3 (HashNormalizer.String.normalizer_hash h0)
          | RelativeProjectRootAndWorkspace { workspace_rel_root; rel_path;_}
              ->
              HashNormalizer.mix
                (HashNormalizer.mix 4
                   (HashNormalizer.String.normalizer_hash workspace_rel_root))
                (HashNormalizer.String.normalizer_hash rel_path)
        let _ = normalizer_hash
      end
    let (hash_normalize_find_opt, hash_normalize_add) =
      let module H =
        (Stdlib.Hashtbl.Make)(struct
                                type nonrec t = t HashNormalizer.keyed
                                let equal (key : t) (key' : t) =
                                  equal key.HashNormalizer.value
                                    key'.HashNormalizer.value
                                let _ = equal
                                let hash (key : t) = key.HashNormalizer.hash
                                let _ = hash
                              end) in
        let table : t H.t Domain.DLS.key =
          Domain.DLS.new_key (fun () -> H.create 16) in
        let () =
          HashNormalizer.register_reset
            (fun () -> H.reset @@ (Domain.DLS.get table)) in
        ((fun hash t ->
            H.find_opt (Domain.DLS.get table)
              { HashNormalizer.hash = hash; value = t }),
          (fun hash t ->
             H.add (Domain.DLS.get table)
               { HashNormalizer.hash = hash; value = t } t))
    let _ = hash_normalize_find_opt
    and _ = hash_normalize_add
    let rec hash_normalize =
      let normalize t =
        match t with
        | HashedBuckOut x0 ->
            let x0' = HashNormalizer.String.hash_normalize x0 in
            if phys_equal x0 x0' then t else HashedBuckOut x0'
        | Invalid { ml_source_file } ->
            let ml_source_file' =
              HashNormalizer.String.hash_normalize ml_source_file in
            if phys_equal ml_source_file ml_source_file'
            then t
            else Invalid { ml_source_file = ml_source_file' }
        | Absolute x0 ->
            let x0' = HashNormalizer.String.hash_normalize x0 in
            if phys_equal x0 x0' then t else Absolute x0'
        | RelativeProjectRoot x0 ->
            let x0' = HashNormalizer.String.hash_normalize x0 in
            if phys_equal x0 x0' then t else RelativeProjectRoot x0'
        | RelativeProjectRootAndWorkspace { workspace_rel_root; rel_path } ->
            let rel_path' = HashNormalizer.String.hash_normalize rel_path in
            let workspace_rel_root' =
              HashNormalizer.String.hash_normalize workspace_rel_root in
            if
              (phys_equal rel_path rel_path') &&
                (phys_equal workspace_rel_root workspace_rel_root')
            then t
            else
              RelativeProjectRootAndWorkspace
                {
                  workspace_rel_root = workspace_rel_root';
                  rel_path = rel_path'
                } in
      fun t ->
        let key_hash = normalizer_hash t in
        match hash_normalize_find_opt key_hash t with
        | Some t' -> t'
        | None ->
            let normalized = normalize t in
            let normalized_hash =
              if phys_equal normalized t
              then key_hash
              else normalizer_hash normalized in
            (hash_normalize_add normalized_hash normalized; normalized)
    and hash_normalize_opt =
      function
      | Some _ as some_t ->
          IOption.map_changed ~equal:phys_equal ~f:hash_normalize some_t
      | None -> None
    and hash_normalize_list ts =
      IList.map_changed ~equal:phys_equal ~f:hash_normalize ts
    let _ = hash_normalize
    and _ = hash_normalize_opt
    and _ = hash_normalize_list
  end[@@ocaml.doc "@inline"]
  [@@@end]
end

module Location = struct
  type t =
    { file: SourceFile.t  (** The name of the source file *)
    ; line: int  (** The line number. -1 means "do not know" *)
    ; col: int  (** The column number. -1 means "do not know" *)
    ; macro_file_opt: SourceFile.t option
          (** If the location is coming from macro expansion, the name of the file macro is defined
              in *)
    ; macro_line: int  (** If the location is coming from macro expansion, the line number *) }
  [@@deriving equal, hash] [@@deriving_inline normalize]


include
  struct
    [@@@ocaml.warning "-60"]
    let _ = fun (_ : t) -> ()
    include
      struct
        [@@@ocaml.warning "-32-39"]
        let rec normalizer_hash
          { file; line; col; macro_file_opt; macro_line;_} =
          HashNormalizer.mix
            (HashNormalizer.mix
               (HashNormalizer.mix
                  (HashNormalizer.mix
                     (HashNormalizer.mix 0 (SourceFile.normalizer_hash file))
                     (Stdlib.Hashtbl.hash line)) (Stdlib.Hashtbl.hash col))
               ((HashNormalizer.hash_option SourceFile.normalizer_hash)
                  macro_file_opt)) (Stdlib.Hashtbl.hash macro_line)
        let _ = normalizer_hash
      end
    let (hash_normalize_find_opt, hash_normalize_add) =
      let module H =
        (Stdlib.Hashtbl.Make)(struct
                                type nonrec t = t HashNormalizer.keyed
                                let equal (key : t) (key' : t) =
                                  equal key.HashNormalizer.value
                                    key'.HashNormalizer.value
                                let _ = equal
                                let hash (key : t) = key.HashNormalizer.hash
                                let _ = hash
                              end) in
        let table : t H.t Domain.DLS.key =
          Domain.DLS.new_key (fun () -> H.create 16) in
        let () =
          HashNormalizer.register_reset
            (fun () -> H.reset @@ (Domain.DLS.get table)) in
        ((fun hash t ->
            H.find_opt (Domain.DLS.get table)
              { HashNormalizer.hash = hash; value = t }),
          (fun hash t ->
             H.add (Domain.DLS.get table)
               { HashNormalizer.hash = hash; value = t } t))
    let _ = hash_normalize_find_opt
    and _ = hash_normalize_add
    let rec hash_normalize =
      let normalize t =
        let { file; line; col; macro_file_opt; macro_line } = t in
        let macro_file_opt' = SourceFile.hash_normalize_opt macro_file_opt in
        let file' = SourceFile.hash_normalize file in
        if
          (phys_equal macro_file_opt macro_file_opt') &&
            (phys_equal file file')
        then t
        else
          {
            file = file';
            line;
            col;
            macro_file_opt = macro_file_opt';
            macro_line
          } in
      fun t ->
        let key_hash = normalizer_hash t in
        match hash_normalize_find_opt key_hash t with
        | Some t' -> t'
        | None ->
            let normalized = normalize t in
            let normalized_hash =
              if phys_equal normalized t
              then key_hash
              else normalizer_hash normalized in
            (hash_normalize_add normalized_hash normalized; normalized)
    and hash_normalize_opt =
      function
      | Some _ as some_t ->
          IOption.map_changed ~equal:phys_equal ~f:hash_normalize some_t
      | None -> None
    and hash_normalize_list ts =
      IList.map_changed ~equal:phys_equal ~f:hash_normalize ts
    let _ = hash_normalize
    and _ = hash_normalize_opt
    and _ = hash_normalize_list
  end[@@ocaml.doc "@inline"]
  [@@@end]
end

module CSharpClassName = struct
  type t = {classname: string; namespace: string option}
  [@@deriving equal, hash] [@@deriving_inline normalize]


include
  struct
    [@@@ocaml.warning "-60"]
    let _ = fun (_ : t) -> ()
    include
      struct
        [@@@ocaml.warning "-32-39"]
        let rec normalizer_hash { classname; namespace;_} =
          HashNormalizer.mix
            (HashNormalizer.mix 0
               (HashNormalizer.String.normalizer_hash classname))
            ((HashNormalizer.hash_option
                HashNormalizer.String.normalizer_hash) namespace)
        let _ = normalizer_hash
      end
    let (hash_normalize_find_opt, hash_normalize_add) =
      let module H =
        (Stdlib.Hashtbl.Make)(struct
                                type nonrec t = t HashNormalizer.keyed
                                let equal (key : t) (key' : t) =
                                  equal key.HashNormalizer.value
                                    key'.HashNormalizer.value
                                let _ = equal
                                let hash (key : t) = key.HashNormalizer.hash
                                let _ = hash
                              end) in
        let table : t H.t Domain.DLS.key =
          Domain.DLS.new_key (fun () -> H.create 16) in
        let () =
          HashNormalizer.register_reset
            (fun () -> H.reset @@ (Domain.DLS.get table)) in
        ((fun hash t ->
            H.find_opt (Domain.DLS.get table)
              { HashNormalizer.hash = hash; value = t }),
          (fun hash t ->
             H.add (Domain.DLS.get table)
               { HashNormalizer.hash = hash; value = t } t))
    let _ = hash_normalize_find_opt
    and _ = hash_normalize_add
    let rec hash_normalize =
      let normalize t =
        let { classname; namespace } = t in
        let namespace' = HashNormalizer.String.hash_normalize_opt namespace in
        let classname' = HashNormalizer.String.hash_normalize classname in
        if
          (phys_equal namespace namespace') &&
            (phys_equal classname classname')
        then t
        else { classname = classname'; namespace = namespace' } in
      fun t ->
        let key_hash = normalizer_hash t in
        match hash_normalize_find_opt key_hash t with
        | Some t' -> t'
        | None ->
            let normalized = normalize t in
            let normalized_hash =
              if phys_equal normalized t
              then key_hash
              else normalizer_hash normalized in
            (hash_normalize_add normalized_hash normalized; normalized)
    and hash_normalize_opt =
      function
      | Some _ as some_t ->
          IOption.map_changed ~equal:phys_equal ~f:hash_normalize some_t
      | None -> None
    and hash_normalize_list ts =
      IList.map_changed ~equal:phys_equal ~f:hash_normalize ts
    let _ = hash_normalize
    and _ = hash_normalize_opt
    and _ = hash_normalize_list
  end[@@ocaml.doc "@inline"]
  [@@@end]
end

module JavaClassName = struct
  type t = {classname: string; namespace: string option}
  [@@deriving equal, hash] [@@deriving_inline normalize]


include
  struct
    [@@@ocaml.warning "-60"]
    let _ = fun (_ : t) -> ()
    include
      struct
        [@@@ocaml.warning "-32-39"]
        let rec normalizer_hash { classname; namespace;_} =
          HashNormalizer.mix
            (HashNormalizer.mix 0
               (HashNormalizer.String.normalizer_hash classname))
            ((HashNormalizer.hash_option
                HashNormalizer.String.normalizer_hash) namespace)
        let _ = normalizer_hash
      end
    let (hash_normalize_find_opt, hash_normalize_add) =
      let module H =
        (Stdlib.Hashtbl.Make)(struct
                                type nonrec t = t HashNormalizer.keyed
                                let equal (key : t) (key' : t) =
                                  equal key.HashNormalizer.value
                                    key'.HashNormalizer.value
                                let _ = equal
                                let hash (key : t) = key.HashNormalizer.hash
                                let _ = hash
                              end) in
        let table : t H.t Domain.DLS.key =
          Domain.DLS.new_key (fun () -> H.create 16) in
        let () =
          HashNormalizer.register_reset
            (fun () -> H.reset @@ (Domain.DLS.get table)) in
        ((fun hash t ->
            H.find_opt (Domain.DLS.get table)
              { HashNormalizer.hash = hash; value = t }),
          (fun hash t ->
             H.add (Domain.DLS.get table)
               { HashNormalizer.hash = hash; value = t } t))
    let _ = hash_normalize_find_opt
    and _ = hash_normalize_add
    let rec hash_normalize =
      let normalize t =
        let { classname; namespace } = t in
        let namespace' = HashNormalizer.String.hash_normalize_opt namespace in
        let classname' = HashNormalizer.String.hash_normalize classname in
        if
          (phys_equal namespace namespace') &&
            (phys_equal classname classname')
        then t
        else { classname = classname'; namespace = namespace' } in
      fun t ->
        let key_hash = normalizer_hash t in
        match hash_normalize_find_opt key_hash t with
        | Some t' -> t'
        | None ->
            let normalized = normalize t in
            let normalized_hash =
              if phys_equal normalized t
              then key_hash
              else normalizer_hash normalized in
            (hash_normalize_add normalized_hash normalized; normalized)
    and hash_normalize_opt =
      function
      | Some _ as some_t ->
          IOption.map_changed ~equal:phys_equal ~f:hash_normalize some_t
      | None -> None
    and hash_normalize_list ts =
      IList.map_changed ~equal:phys_equal ~f:hash_normalize ts
    let _ = hash_normalize
    and _ = hash_normalize_opt
    and _ = hash_normalize_list
  end[@@ocaml.doc "@inline"]
  [@@@end]
end

type recursive1 = {one_a: string; one_b: recursive2} [@@deriving equal, hash]

and recursive2 = {two_a: string; two_b: recursive1 option} [@@deriving_inline normalize]

include
  struct
    [@@@ocaml.warning "-60"]
    let _ = fun (_ : recursive1) -> ()
    let _ = fun (_ : recursive2) -> ()
    include
      struct
        [@@@ocaml.warning "-32-39"]
        let rec normalizer_hash_recursive1 { one_a; one_b;_} =
          HashNormalizer.mix
            (HashNormalizer.mix 0
               (HashNormalizer.String.normalizer_hash one_a))
            (normalizer_hash_recursive2 one_b)
        and normalizer_hash_recursive2 { two_a; two_b;_} =
          HashNormalizer.mix
            (HashNormalizer.mix 0
               (HashNormalizer.String.normalizer_hash two_a))
            ((HashNormalizer.hash_option normalizer_hash_recursive1) two_b)
        let _ = normalizer_hash_recursive1
        and _ = normalizer_hash_recursive2
      end
    let (hash_normalize_find_opt_recursive1, hash_normalize_add_recursive1) =
      let module H =
        (Stdlib.Hashtbl.Make)(struct
                                type nonrec t =
                                  recursive1 HashNormalizer.keyed
                                let equal (key : t) (key' : t) =
                                  equal_recursive1 key.HashNormalizer.value
                                    key'.HashNormalizer.value
                                let _ = equal
                                let hash (key : t) = key.HashNormalizer.hash
                                let _ = hash
                              end) in
        let table : recursive1 H.t Domain.DLS.key =
          Domain.DLS.new_key (fun () -> H.create 16) in
        let () =
          HashNormalizer.register_reset
            (fun () -> H.reset @@ (Domain.DLS.get table)) in
        ((fun hash t ->
            H.find_opt (Domain.DLS.get table)
              { HashNormalizer.hash = hash; value = t }),
          (fun hash t ->
             H.add (Domain.DLS.get table)
               { HashNormalizer.hash = hash; value = t } t))
    let _ = hash_normalize_find_opt_recursive1
    and _ = hash_normalize_add_recursive1
    let (hash_normalize_find_opt_recursive2, hash_normalize_add_recursive2) =
      let module H =
        (Stdlib.Hashtbl.Make)(struct
                                type nonrec t =
                                  recursive2 HashNormalizer.keyed
                                let equal (key : t) (key' : t) =
                                  equal_recursive2 key.HashNormalizer.value
                                    key'.HashNormalizer.value
                                let _ = equal
                                let hash (key : t) = key.HashNormalizer.hash
                                let _ = hash
                              end) in
        let table : recursive2 H.t Domain.DLS.key =
          Domain.DLS.new_key (fun () -> H.create 16) in
        let () =
          HashNormalizer.register_reset
            (fun () -> H.reset @@ (Domain.DLS.get table)) in
        ((fun hash t ->
            H.find_opt (Domain.DLS.get table)
              { HashNormalizer.hash = hash; value = t }),
          (fun hash t ->
             H.add (Domain.DLS.get table)
               { HashNormalizer.hash = hash; value = t } t))
    let _ = hash_normalize_find_opt_recursive2
    and _ = hash_normalize_add_recursive2
    let rec hash_normalize_recursive1 =
      let normalize t =
        let { one_a; one_b } = t in
        let one_b' = hash_normalize_recursive2 one_b in
        let one_a' = HashNormalizer.String.hash_normalize one_a in
        if (phys_equal one_b one_b') && (phys_equal one_a one_a')
        then t
        else { one_a = one_a'; one_b = one_b' } in
      fun t ->
        let key_hash = normalizer_hash_recursive1 t in
        match hash_normalize_find_opt_recursive1 key_hash t with
        | Some t' -> t'
        | None ->
            let normalized = normalize t in
            let normalized_hash =
              if phys_equal normalized t
              then key_hash
              else normalizer_hash_recursive1 normalized in
            (hash_normalize_add_recursive1 normalized_hash normalized;
             normalized)
    and hash_normalize_recursive1_opt =
      function
      | Some _ as some_t ->
          IOption.map_changed ~equal:phys_equal ~f:hash_normalize_recursive1
            some_t
      | None -> None
    and hash_normalize_recursive1_list ts =
      IList.map_changed ~equal:phys_equal ~f:hash_normalize_recursive1 ts
    and hash_normalize_recursive2 =
      let normalize t =
        let { two_a; two_b } = t in
        let two_b' = hash_normalize_recursive1_opt two_b in
        let two_a' = HashNormalizer.String.hash_normalize two_a in
        if (phys_equal two_b two_b') && (phys_equal two_a two_a')
        then t
        else { two_a = two_a'; two_b = two_b' } in
      fun t ->
        let key_hash = normalizer_hash_recursive2 t in
        match hash_normalize_find_opt_recursive2 key_hash t with
        | Some t' -> t'
        | None ->
            let normalized = normalize t in
            let normalized_hash =
              if phys_equal normalized t
              then key_hash
              else normalizer_hash_recursive2 normalized in
            (hash_normalize_add_recursive2 normalized_hash normalized;
             normalized)
    and hash_normalize_recursive2_opt =
      function
      | Some _ as some_t ->
          IOption.map_changed ~equal:phys_equal ~f:hash_normalize_recursive2
            some_t
      | None -> None
    and hash_normalize_recursive2_list ts =
      IList.map_changed ~equal:phys_equal ~f:hash_normalize_recursive2 ts
    let _ = hash_normalize_recursive1
    and _ = hash_normalize_recursive1_opt
    and _ = hash_normalize_recursive1_list
    and _ = hash_normalize_recursive2
    and _ = hash_normalize_recursive2_opt
    and _ = hash_normalize_recursive2_list
  end[@@ocaml.doc "@inline"]
[@@@end]

type passthrough = record option [@@deriving equal, hash] [@@deriving_inline normalize]

let _ = fun (_ : passthrough) -> ()

include
  struct
    [@@@ocaml.warning "-32-39"]
    let rec normalizer_hash_passthrough t =
      (HashNormalizer.hash_option normalizer_hash_record) t
    let _ = normalizer_hash_passthrough
  end

let rec hash_normalize_passthrough = hash_normalize_record_opt
and hash_normalize_passthrough_opt =
  function
  | Some _ as some_t ->
      IOption.map_changed ~equal:phys_equal ~f:hash_normalize_passthrough
        some_t
  | None -> None
and hash_normalize_passthrough_list ts =
  IList.map_changed ~equal:phys_equal ~f:hash_normalize_passthrough ts
let _ = hash_normalize_passthrough
and _ = hash_normalize_passthrough_opt
and _ = hash_normalize_passthrough_list
[@@@end]
