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


(* A Java method without a body (native, abstract, or a callee of another class) has the formals
   the Java frontend gives it from its signature (JTrans.formals_from_signature): [this] for the
   receiver of an instance method, then [<method>_arg_<k>]. The declaration writes no names: they
   follow from the procname, and read back as the frontend gives them. *)
let java_sourcefile = SourceFile.create ~check_abs_path:false "C.java"

let class_c = Typ.Name.Java.from_string "C"

let java_object = Typ.mk_ptr (Typ.mk_struct (Typ.Name.Java.from_string "java.lang.Object"))

let receiver = Typ.mk_ptr (Typ.mk_struct class_c)

let add_java_declared cfg ?(native = false) ?(abstract = false) ?(exceptions = []) ~kind ~ret
    method_name parameters =
  let pname =
    Procname.make_java ~class_name:class_c
      ~return_type:
        (if String.equal method_name Procname.Java.constructor_method_name then None else Some ret)
      ~method_name ~parameters ~kind
  in
  let receivers =
    match kind with Procname.Java.Non_Static -> [("this", receiver)] | Procname.Java.Static -> []
  in
  let formals =
    receivers @ List.mapi parameters ~f:(fun k typ -> (F.asprintf "%s_arg_%d" method_name k, typ))
  in
  let attrs =
    { (ProcAttributes.default java_sourcefile pname) with
      is_defined= false
    ; is_native= native
    ; is_abstract= abstract
    ; exceptions
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type= ret }
  in
  Cfg.create_proc_desc cfg attrs |> ignore


let java_declared () =
  let cfg = Cfg.create () in
  add_java_declared cfg ~native:true ~kind:Static ~ret:(Typ.mk (Tfloat FDouble)) "ext"
    [StdTyp.float; StdTyp.float] ;
  add_java_declared cfg ~native:true ~kind:Non_Static ~ret:StdTyp.void "inst" [StdTyp.int] ;
  add_java_declared cfg ~exceptions:["java.io.IOException"] ~kind:Non_Static ~ret:StdTyp.void
    Procname.Java.constructor_method_name [StdTyp.int; java_object] ;
  add_java_declared cfg ~abstract:true ~exceptions:["java.io.IOException"] ~kind:Non_Static
    ~ret:java_object "abs" [java_object] ;
  add_java_declared cfg ~native:true ~kind:Static ~ret:StdTyp.void "none" [] ;
  cfg


let read_back_java text =
  let textual_file = Textual.SourceFile.create "C.sil" in
  match TextualParser.parse_string textual_file text with
  | Error _ ->
      print_endline "syntax error" ;
      Cfg.create ()
  | Ok module_ -> (
    match TextualParser.TextualFile.translate_keeping_procs textual_file module_ with
    | Error (_, errs) ->
        List.iter errs ~f:(fun err ->
            print_endline
              ("rejected: " ^ String.strip (TextualParser.error_to_string textual_file err)) ) ;
        Cfg.create ()
    | Ok {sil= {cfg}} ->
        cfg )


(* a name a Java declaration writes is kept; only the formals it does not name are derived *)
let%expect_test "a Java declaration keeps the names it writes" =
  print_declared_formals
    (read_back_java
       {|
.source_language = "Java"

type C = {}

declare .native C.both(this: *C, count: int, int) : void

declare .static .native C.first(left: float, float) : void
|} ) ;
  [%expect {|
    both(this, count, both_arg_1)
    first(left, first_arg_1)
    |}]


let%expect_test "a Java declaration's formals read back with the names the Java frontend gives them"
    =
  let cfg = java_declared () in
  let text =
    TextualOfSil.to_string ~lang:Java ~filename:"C.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  String.split_lines text
  |> List.filter ~f:(String.is_prefix ~prefix:"declare")
  |> List.iter ~f:print_endline ;
  print_endline "-- native" ;
  print_declared_formals cfg ;
  print_endline "-- read back" ;
  print_declared_formals (read_back_java text) ;
  [%expect
    {|
    declare .throws = "java.io.IOException" C.__sil_java_constructor_I_java::lang::Object(*C, int, *java::lang::Object) : void
    declare .throws = "java.io.IOException" C.abs_java::lang::Object(*C, *java::lang::Object) : *java::lang::Object
    declare .static .native C.ext_F_F(float, float) : float<double>
    declare .native C.inst_I(*C, int) : void
    declare .static .native C.none() : void
    -- native
    <init>(this, <init>_arg_0, <init>_arg_1)
    abs(this, abs_arg_0)
    ext(ext_arg_0, ext_arg_1)
    inst(this, inst_arg_0)
    none()
    -- read back
    <init>(this, <init>_arg_0, <init>_arg_1)
    abs(this, abs_arg_0)
    ext(ext_arg_0, ext_arg_1)
    inst(this, inst_arg_0)
    none()
    |}]
