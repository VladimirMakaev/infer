(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A C/C++ procedure without a body is declared with the names of its formals, [name: typ]: the
   annotations of a declared procedure name its formals (a thread-safety capability
   [ACQUIRE(mu)] names the formal [mu]), and the analyses resolve them by these names. Read back,
   a written name is the name clang gives the formal, with its index among the source parameters;
   a formal the declaration does not name keeps its positional name. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let sil_of_text text =
  let sourcefile = Textual.SourceFile.create "names.sil" in
  match
    let open IResult.Let_syntax in
    let* module_ = TextualParser.parse_string sourcefile text in
    let* module_ = TextualParser.TextualFile.verify sourcefile module_ |> Result.map_error ~f:snd in
    TextualParser.TextualFile.textual_to_sil sourcefile module_ |> Result.map_error ~f:snd
  with
  | Ok (({cfg} : TextualParser.TextualFile.sil), _) ->
      cfg
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error sourcefile) err) ;
      Cfg.create ()


(* [Mangled.to_string_full] of clang's [Mangled.mangled "mu" "0"] is [mu{mu{0}}]: the plain name,
   then the mangled one, which holds the plain name and the parameter's index *)
let print_declared_formals cfg =
  Cfg.iter_sorted cfg ~f:(fun pdesc ->
      if not (Procdesc.is_defined pdesc) then
        printf "%s(%s)@\n"
          (Procname.get_method (Procdesc.get_proc_name pdesc))
          ( List.map (Procdesc.get_formals pdesc) ~f:(fun (name, _, _) ->
                Mangled.to_string_full name )
          |> String.concat ~sep:", " ) )


(* [lock_mutex] and [Guard::lock] name their formals, [unlock_mutex] and [Guard::unlock] do not *)
let declarations =
  {|
.source_language = "C"

type Mutex = {m: int}

type Guard = {g: int}

declare lock_mutex(mu: *Mutex) : .annot = "AcquireCapability"("mu") void

declare unlock_mutex(*Mutex) : .annot = "ReleaseCapability"("mu") void

declare .plain_name = "lock" Guard.`lock(5)`(this: *Guard, mu: *Mutex, other: *Mutex) : .annot = "AcquireCapability"("mu") void

declare .plain_name = "unlock" Guard.`unlock(6)`(*Guard, *Mutex) : .annot = "ReleaseCapability"("mu") void
|}


let%expect_test "a declaration names its formals as clang does, and an unnamed one keeps positions"
    =
  print_declared_formals (sil_of_text declarations) ;
  [%expect
    {|
    lock_mutex(mu{mu{0}})
    unlock_mutex(__arg0)
    lock(this, mu{mu{0}}, other{other{1}})
    unlock(this, __arg1)
    |}]


let sourcefile = SourceFile.invalid __FILE__

let add_declared cfg name ~formals =
  let attrs =
    { (ProcAttributes.default sourcefile (Procname.from_string_c_fun name)) with
      is_defined= false
    ; formals=
        List.mapi formals ~f:(fun index (name, typ) ->
            (Mangled.mangled name (Int.to_string index), typ, Annot.Item.empty) )
    ; ret_type= StdTyp.void }
  in
  Cfg.create_proc_desc cfg attrs |> ignore


let%expect_test "a procedure without a body is declared with the names of its formals" =
  let cfg = Cfg.create () in
  let mutex = Typ.mk_ptr (Typ.mk_struct (Typ.CStruct (QualifiedCppName.of_qual_string "Mutex"))) in
  add_declared cfg "lock_mutex" ~formals:[("mu", mutex); ("count", StdTyp.int)] ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"names.sil" (Tenv.create ()) cfg
    |> Option.value ~default:"no textual"
  in
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"declare")
  |> List.iter ~f:print_endline ;
  [%expect {| declare lock_mutex(mu: *Mutex, count: int) : void |}]
