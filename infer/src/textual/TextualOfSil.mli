(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val from_c : SourceFile.t -> string -> Tenv.t -> Cfg.t -> unit
(** generate a .sil (named [filename]) file from the source file, containing all the functions and
    type declarations in the given cfg. Procedures that use a construct Textual cannot express are
    printed as declarations; if the conversion fails anyway, the failure is logged and no file is
    written. *)

val from_java : filename:string -> Tenv.t -> Cfg.t -> unit
(** generate a .sil file with name [filename] containing all the functions in the given cfg (Java)
*)

val record_bodiless_method : ProcAttributes.t -> unit
(** the clang frontend records each C++ method it stores without a procdesc; the next module printed
    declares the destructors and constructors among them of the classes it declares *)

val to_string :
     lang:Textual.Lang.t
  -> ?sil_source_file:SourceFile.t
  -> ?load_attributes:(Procname.t -> ProcAttributes.t option)
  -> filename:string
  -> Tenv.t
  -> Cfg.t
  -> string option
(** return textual SIL as a string, or [None] if the conversion failed (the failure is logged).
    [load_attributes] gives the stored attributes of a procedure the module does not have, such as
    an overridden method of a supertype (default: none) *)

val is_conversion_error : exn -> bool
(** the exceptions the conversion recovers from: errors raised on input it cannot handle.
    Interrupts, timeouts, resource exhaustion and exits are not among them and stop infer. Exposed
    for tests. *)
