(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

(* Textual has no overloading, so the Textual name of a Java method is its name followed by its
   parameter types: [m(int, java.lang.String)] is [m_I_java.lang.String]. Reading it back removes
   the suffix that the procedure's own parameter types give. *)

let constructor_name = "__sil_java_constructor"

let suffix_of_parameters (parameters : Typ.t list) =
  let exception No_letter in
  let letter_of_ikind (ikind : Typ.ikind) =
    match ikind with
    | IInt ->
        "I"
    | IBool ->
        "B"
    | ISChar ->
        "C"
    | IUShort | IShort ->
        (* [char] and [short] share a letter: such overloads get the same Textual name *)
        "S"
    | ILong ->
        "L"
    | _ ->
        raise No_letter
  in
  let rec pp_typ f ({desc} : Typ.t) =
    match desc with
    | Tint ikind ->
        F.pp_print_string f (letter_of_ikind ikind)
    | Tfloat FFloat ->
        F.pp_print_string f "F"
    | Tfloat FDouble ->
        F.pp_print_string f "D"
    | Tptr (typ, _) ->
        pp_typ f typ
    | Tstruct (JavaClass java_class_name) ->
        JavaClassName.pp_with_verbosity ~verbose:true f java_class_name
    | Tarray {elt} ->
        F.fprintf f "A__%a" pp_typ elt
    | _ ->
        raise No_letter
  in
  match F.asprintf "%a" (Pp.seq ~sep:"" (fun f typ -> F.fprintf f "_%a" pp_typ typ)) parameters with
  | suffix ->
      Some suffix
  | exception No_letter ->
      None


let to_textual ~method_name parameters =
  let method_name = if String.equal method_name "<init>" then constructor_name else method_name in
  Option.map (suffix_of_parameters parameters) ~f:(fun suffix -> method_name ^ suffix)


let of_textual name parameters =
  (* a Textual name holds [::] where Java has [.]: in the class names of the suffix, and in the
     method name itself when it embeds a class name, as the frontend's synthetic lambda methods
     [access_a.b.C$Lambda$_1_0] do. A Java method name has no [:]. *)
  let dotted = String.substr_replace_all name ~pattern:"::" ~with_:"." in
  let method_name =
    match suffix_of_parameters parameters with
    | Some suffix
      when (not (String.is_empty suffix))
           && String.is_suffix dotted ~suffix
           && String.length dotted > String.length suffix ->
        String.drop_suffix dotted (String.length suffix)
    | _ ->
        dotted
  in
  if String.equal method_name constructor_name then "<init>" else method_name
