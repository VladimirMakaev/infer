(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

let is_small_type typ tenv = Tenv.is_trivially_copyable tenv typ

let is_pair_small_type typ1 typ2 tenv = is_small_type typ1 tenv && is_small_type typ2 tenv

let dispatch : (unit, Tenv.t -> bool, unit) ProcnameDispatcher.TypName.dispatcher =
  let open ProcnameDispatcher.TypName in
  make_dispatcher
    [ (-"folly" &:: "FunctionRef" &--> fun _ -> true)
    ; -"folly" &:: "Optional" < capt_typ >--> is_small_type
    ; (-"std" &:: "filesystem" &:: "directory_iterator" <>--> fun _ -> true)
    ; (-"std" &:: "filesystem" &:: "recursive_directory_iterator" <>--> fun _ -> true)
    ; -"std" &:: "optional" < capt_typ >--> is_small_type
    ; -"std" &:: "pair" < capt_typ &+ capt_typ >--> is_pair_small_type ]


let is_known_cheap_copy tenv typ_name =
  Option.value_map (dispatch () typ_name) ~default:false ~f:(fun f -> f tenv)


(* Eigen's own view classes, whose copy constructors copy members and run no other code: a stock
   mutable [Eigen::Ref] and its bases declare theirs [= default], and [Eigen::Stride] copies its
   two strides. *)
type eigen_view_class = MutableRef | ViewBase | Stride

let eigen_view_class_dispatch :
    (unit, eigen_view_class option, unit) ProcnameDispatcher.TypName.dispatcher =
  let open ProcnameDispatcher.TypName in
  let view_base = Some ViewBase in
  make_dispatcher
    [ (* [Ref<const T>] is left out: it holds a [T] of its own, which its copy constructor
         default-constructs, and that can allocate. *)
      ( -"Eigen" &:: "Ref" < capt_typ
      &+...>--> fun (viewed : Typ.t) -> Option.some_if (not (Typ.is_const viewed.quals)) MutableRef
      )
    ; -"Eigen" &:: "RefBase" &--> view_base
    ; -"Eigen" &:: "MapBase" &--> view_base
    ; -"Eigen" &:: "MatrixBase" &--> view_base
    ; -"Eigen" &:: "ArrayBase" &--> view_base
    ; -"Eigen" &:: "DenseBase" &--> view_base
    ; -"Eigen" &:: "DenseCoeffsBase" &--> view_base
    ; -"Eigen" &:: "EigenBase" &--> view_base
    ; -"Eigen" &:: "Stride" &--> Some Stride ]


let eigen_view_class name = Option.join (eigen_view_class_dispatch () name)

(* The records among [fields], pushed onto [todo], if every field is an integer or a record. *)
let push_integer_records fields todo =
  List.fold_result fields ~init:todo ~f:(fun todo ({typ= {Typ.desc}} : Struct.field) ->
      match desc with Tint _ -> Ok todo | Tstruct name -> Ok (name :: todo) | _ -> Error () )
  |> Result.ok


(* Each record in [todo], and each record held in one, is trivially copyable, so that copying it runs
   no constructor code, and holds integers and such records only, possibly none. Each record is
   looked up once. *)
let rec are_integer_records tenv visited todo =
  match todo with
  | [] ->
      true
  | name :: todo when Typ.Name.Set.mem name visited ->
      are_integer_records tenv visited todo
  | name :: todo -> (
    match Tenv.lookup tenv name with
    | Some {fields; dummy= false; class_info= CppClassInfo {is_trivially_copyable= true}} ->
        Option.exists
          (push_integer_records fields todo)
          ~f:(are_integer_records tenv (Typ.Name.Set.add name visited))
    | _ ->
        false )


(* A base of a view is one of Eigen's view bases or else is trivially copyable. Eigen's view bases
   derive from one another only; their bases are checked when the capture has their record, which
   it adds only for a base that translated code uses. The fields of all bases are checked with those
   of the view: the capture lists them among its fields. *)
let rec are_view_bases tenv supers =
  List.for_all supers ~f:(fun base ->
      match eigen_view_class base with
      | Some ViewBase ->
          Option.for_all (Tenv.lookup tenv base) ~f:(fun {Struct.supers} ->
              are_view_bases tenv supers )
      | _ ->
          Tenv.is_trivially_copyable tenv (Typ.mk_struct base) )


(* Eigen's stride is accepted for its members, which are checked like those of the view, so that a
   specialization holding more than integers is not. *)
let push_stride_members tenv name todo =
  match Tenv.lookup tenv name with
  | Some {fields; supers= []; dummy= false} ->
      Result.of_option (push_integer_records fields todo) ~error:()
  | _ ->
      Error ()


(* The captured view holds pointers, integers, Eigen's stride and trivially copyable records of
   integers, and its bases run no copy code of their own. Anything else, such as a member that an
   Eigen plugin adds, may do more work when copied than copying the view. *)
let has_view_layout tenv name =
  match Tenv.lookup tenv name with
  | Some {fields; supers; dummy= false} ->
      are_view_bases tenv supers
      && List.fold_result fields ~init:[] ~f:(fun todo ({typ= {Typ.desc}} : Struct.field) ->
             match desc with
             | Tptr _ | Tint _ ->
                 Ok todo
             | Tstruct field_name -> (
               match eigen_view_class field_name with
               | Some Stride ->
                   push_stride_members tenv field_name todo
               | _ ->
                   Ok (field_name :: todo) )
             | _ ->
                 Error () )
         |> Result.ok
         |> Option.exists ~f:(are_integer_records tenv Typ.Name.Set.empty)
  | _ ->
      false


let is_shallow_copy_view tenv typ_name =
  match eigen_view_class typ_name with
  | Some MutableRef ->
      has_view_layout tenv typ_name
  | _ ->
      false
