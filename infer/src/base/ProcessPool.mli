(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Pool of parallel workers that can both receive tasks from the orchestrator process and start
    doing tasks on their own. Unix pipes are used for communication, all while refreshing a task bar
    periodically.

    Due to ondemand analysis, workers may do tasks unprompted (eg, when analysing a procedure, a
    process will typically end up analysing all its callees). Thus, children need to update the main
    process (which is in charge of the task bar) whenever they start analysing a new procedure, and
    whenever they resume analysing a previous procedure. This is more complicated than what, eg,
    `ParMap` can handle because of the bidirectional flow between children and parents.

    The children send "Ready" or "I'm working on task <some string>" messages that are used to
    respectively send them more tasks ("Do x") or update the task bar with the description provided
    by the child.

    See also {!module-WorkerPoolState}. *)

(** A [('work, 'final) t] process pool accepts tasks of type ['work] and produces an array of
    results of type ['final]. ['work] and ['final] will be marshalled over a Unix pipe.*)
type (_, _, _) t

module Worker : sig
  (** the number matches the index of the worker in the array of final results *)
  type id = private int [@@deriving show]
end

val create :
     ?with_primary_db:bool
  -> jobs:int
  -> child_prologue:(Worker.id -> unit)
  -> f:('work -> 'result option)
  -> child_epilogue:(Worker.id -> 'final)
  -> tasks:(unit -> ('work, 'result, WorkerPoolState.worker_id) TaskGenerator.t)
  -> unit
  -> ('work, 'final, 'result) t
(** Create a new pool of processes running [jobs] jobs in parallel *)

val run : (_, 'final, _) t -> 'final option Array.t
(** use the processes in the given process pool to run all the given tasks in parallel and return
    the results of the epilogues *)

val run_as_child : unit -> never_returns
(** run a child that has been started by [create_process], on platforms where [fork] is not
    available. The child will take care of executing the proper code. Once it has started, it
    receives order from the parent through [stdin], and send status updates through [stdout]. *)

type ('a, 'b) doer = 'a -> 'b option

val write_final_message : Out_channel.t -> slot:int -> 'final option -> unit
(** what a worker sends its parent when it is done: the result of its epilogue *)

val read_final_messages :
  keep_going:bool -> In_channel.t list -> on_crash:(int -> 'final option) -> 'final option Array.t
(** read the final message of each worker from its own channel; with [keep_going], a message that
    cannot be read gives [None] and the channel is drained so that its worker can exit, and the
    other channels are still read; without it, the analysis dies *)

val read_update : Unix.file_descr -> buffer:Bytes.t -> 'message option
(** one message from a worker's updates pipe, read into [buffer]; [None] if the pipe ends before a
    whole message, in its header or in its body: its worker has exited *)

val run_sequentially : finish:('b option -> 'a -> 'a option) -> f:('a, 'b) doer -> 'a list -> unit
(** Run the tasks sequentially *)
