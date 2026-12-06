(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A Textual declaration does not name its formals, and a declared procedure read back names them by
   position. clang names the receiver of a C++ instance method [this], and a thread-safety capability
   of a declared method names the field it locks from it: [AcquireCapability("mu")] on [A::lock] locks
   [this->mu]. The receiver of a declared C++ instance method is read back as [this]; the other formals,
   and those of a function or a method without receiver, keep their positional names. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let%expect_test "the receiver of a declared C++ instance method is read back as this" =
  let textual_file = Textual.SourceFile.create "A.sil" in
  ( match
      capture textual_file
        {|
.source_language = "C"

type A = {mu: int}

declare .plain_name = "lock" A.`lock(_ZN1A4lockEi)`(*A, int) : .annot = "AcquireCapability"("mu") void

declare .noreturn .plain_name = "die" A.`die(_ZN1A3dieEv)`(*A) : void

declare .plain_name = "make" A.`make(_ZN1A4makeEi)`(int) : .annot = "Nonnull" *A

declare lock_a(*A) : .annot = "AcquireCapability"("a") void
|}
    with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok cfg ->
      Cfg.iter_sorted cfg ~f:(fun pdesc ->
          let attrs = Procdesc.get_attributes pdesc in
          printf "%a (%s): formals %a@\n" Procname.pp (Procdesc.get_proc_name pdesc)
            (ClangMethodKind.to_string attrs.clang_method_kind)
            (Pp.seq ~sep:", " Mangled.pp) (List.map attrs.formals ~f:fst3) ) ) ;
  [%expect
    {|
    lock_a (C_FUNCTION): formals __arg0
    A::die (CPP_INSTANCE): formals this
    A::lock (CPP_INSTANCE): formals this, __arg1
    A::make (CPP_CLASS): formals __arg0
    |}]
