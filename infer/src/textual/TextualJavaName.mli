(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** The Textual name of a Java method. Textual has no overloading, so the name carries the parameter
    types: [m(int, java.lang.String)] is [m_I_java.lang.String], and [<init>] is
    [__sil_java_constructor]. *)

val to_textual : method_name:string -> Typ.t list -> string option
(** the Textual name of a Java method with these parameter types; [None] for a parameter type that
    has no Textual spelling *)

val of_textual : string -> Typ.t list -> string
(** the Java method name of a Textual name, given the method's parameter types (without the
    receiver): the suffix those types give is removed, if the name has it, and
    [__sil_java_constructor] is [<init>]. A name without the suffix is the method name itself. *)
