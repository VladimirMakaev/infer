(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open PulseBasicInterface
open PulseModelsImport

val dispatch : Tenv.t -> Procname.t -> ValueOrigin.t FuncArg.t list -> model option

val dispatch_builtins :
  Procname.t -> ValueOrigin.t FuncArg.t list -> (unit -> unit PulseModelsDSL.model_monad) option

val select :
  Tenv.t -> Procname.t -> ValueOrigin.t FuncArg.t list -> (model * declaration list) option
(** the model Pulse runs for this call, Python and Swift builtins included, with the declarations of
    the matcher that selected it ({!PulseModelsImport.Declared.collect}) *)

val declared_effects :
  Tenv.t -> Procname.t -> (Exp.t * Typ.t) list -> declaration list -> PulseModelEffects.t
(** what those declarations allow for this call site *)

val static_effect :
     Tenv.t
  -> Procname.t
  -> (Exp.t * Typ.t) list
  -> CallFlags.t
  -> [`NoModel | `Model of PulseModelEffects.t | `Unresolved of string]
(** What a SIL call runs when Pulse executes it, read with no abstract state, given the procedure of
    its [Const (Cfun _)] call expression (for any other call expression the engine resolves the
    target from the abstract state), its static arguments and its flags:
    - [`Unresolved why] when the engine rewrites the target or the arguments before it selects a
      model (a virtual call, any Hack call, an Objective-C dispatch call): anything may run;
    - [`NoModel] when no model matches: Pulse runs the callee's own summary;
    - [`Model e]: what the declarations of the selected matcher allow, read exactly as the engine
      reads them when it runs the model; a matcher that declares nothing allows no procedure. *)

val check_static_effect :
     Tenv.t
  -> sil_callee:Procname.t
  -> sil_args:(Exp.t * Typ.t) list
  -> CallFlags.t
  -> callee:Procname.t
  -> args:(Exp.t * Typ.t) list
  -> declaration list
  -> unit
(** for the engine, under [--debug-exceptions]: stops the analysis unless [static_effect] of the
    call as the engine received it covers what the model it selected after its rewrites may run *)
