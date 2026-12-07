(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

val proc_decl_to_sil : Textual.Lang.t -> Textual.SourceFile.t -> Textual.ProcDecl.t -> Procname.t
[@@warning "-unused-value-declaration"]

val typ_to_sil : Textual.Lang.t -> Textual.Typ.t -> Typ.t

val call_arg_types : TextualDecls.t -> Textual.ProcDesc.t -> Textual.Exp.t -> Typ.t list option
(** [call_arg_types decls pdesc call]: the types that the arguments of [call], a call in [pdesc],
    are read back with when no type is written after them: their formals', or their own for a C
    callee with unknown formals. [None] for a callee [decls] does not declare. *)

val module_to_sil :
     ?locate_proc_errors:bool
  -> ?attributes_only:Cfg.t
  -> ?external_procs:Textual.ProcDesc.t list
  -> Textual.Lang.t
  -> Textual.Module.t
  -> TextualDecls.t
  -> (Cfg.t * Tenv.t, Textual.transform_error list) result
(** convert a Textual unit into Infer internal representation (cfg + tenv). During the process the
    textual representation undergoes several transformations. The result is passed as the third
    element of the returned tuple. The [external_procs] are captured as declarations: their
    signatures, with no body. With [locate_proc_errors] (default [false]), an internal error while
    translating a procedure is returned as a transformation error located at that procedure instead
    of being raised. With [attributes_only], a C declaration that no procedure of the module calls
    gets its procdesc without a body there instead of in the returned cfg: storing it stores its
    attributes only, and it does not change the order the cfg lists the module's procedures in. *)

module CallFlagAttributes : sig
  val of_sil : CallFlags.t -> Textual.Attr.t list
  (** the attributes printed on a SIL call, one per call flag set other than [cf_virtual] and
      [cf_caller_ret_annots] (whose annotations TextualOfSil and the Swift frontend write as
      [.annot] attributes) *)
end

module PruneAttributes : sig
  val of_sil : is_then_branch:bool -> Sil.if_kind -> Textual.Attr.t list
  (** the attributes printed on a SIL prune: [.false] on the else-branch of its condition, and the
      kind of the condition unless it is an [if] *)
end

module NodeKindAttributes : sig
  val of_sil : Procdesc.Node.nodekind -> Textual.Attr.t list
  (** the attributes printed on the label of a SIL node: none for a method body, a prune, the start
      or the exit node; [.join], [.skip = "reason"], or [.stmt = "Kind"] with the kind's argument as
      a second value *)
end

val dump_module : show_location:bool -> filename:string -> Textual.Module.t -> unit
(** generate a .sil file with name [filename] with all the content of the input module *)

val default_return_type : Textual.Lang.t -> Textual.Location.t -> Textual.Typ.t

val parse_template_args : string -> Textual.TemplateArg.t list option
(** the C++ template arguments in the text [<arg, ...>] *)

val hack_dict_type_name : Typ.name

val hack_dict_iter_type_name : Typ.name

val hack_vec_type_name : Typ.name

val hack_vec_iter_type_name : Typ.name

val hack_bool_type_name : Typ.name

val hack_int_type_name : Typ.name

val hack_float_type_name : Typ.name

val hack_string_type_name : Typ.name

val hack_splated_vec_type_name : Typ.name

val hack_mixed_type_name : Typ.name

val hack_awaitable_type_name : Typ.name

val hack_mixed_static_companion_type_name : Typ.name

val hack_builtins_type_name : Typ.name

val hack_root_type_name : Typ.name

val python_bool_type_name : Typ.name

val python_dict_type_name : Typ.name

val python_int_type_name : Typ.name

val python_string_type_name : Typ.name

val python_none_type_name : Typ.name

val python_mixed_type_name : Typ.name

val swift_mixed_type_name : Typ.name

val python_tuple_type_name : Typ.name

val wildcard_sil_fieldname : Textual.Lang.t -> string -> Fieldname.t

val textual_ext : string
(* Extension used by Textual files *)

val to_filename : string -> string
(* Normalize and flatten an input path into a file name *)
