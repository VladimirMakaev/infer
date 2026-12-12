(*
 * Copyright (c) 2009-2013, Monoidics ltd.
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Control Flow Graph for Interprocedural Analysis *)

(** A control-flow graph is a collection of all the CFGs for the procedure names in a file *)
type t = Procdesc.t Procname.Hash.t

val get_all_defined_proc_names : t -> Procname.t list
(** get all the procedure names that are defined in the current file *)

val has_closure_type : Procdesc.t -> bool
(** the procedure has the type of a C function's or an Objective-C block's closure
    ([Typ.Name.CFunction], [Typ.Name.ObjcBlock]) somewhere: only Pulse builds them, so no captured
    procedure should have one *)

val closure_type_procedures_label : string
(** the capture stats count ([count.capture_closure_type_procedures]) of the procedures [store]
    found with a closure type *)

val store : ?check_closure_types:bool -> SourceFile.t -> t -> unit
(** Save the individual [Procdesc.t] and [ProcAttributes.t] to the database for the procedures in
    the cfg. With [check_closure_types] (default: [--store-textual]), each procedure is also checked
    with [has_closure_type]; one that has a closure type is stored all the same and counted in the
    capture stats under [closure_type_procedures_label]. *)

(** {2 Functions for manipulating an interprocedural CFG} *)

val create : unit -> t
(** create a new empty cfg *)

val create_proc_desc : t -> ProcAttributes.t -> Procdesc.t
(** Create a new procdesc. If the procedure is defined, you need to create and set the start/exit
    nodes after creating the procedure. *)

val iter_sorted : t -> f:(Procdesc.t -> unit) -> unit
(** Iterate over all the proc descs in the cfg in ascending order *)

val fold_sorted : t -> init:'a -> f:('a -> Procdesc.t -> 'a) -> 'a
(** Fold over all the proc descs in the cfg in ascending order *)

val pp_proc_signatures : Format.formatter -> t -> unit
