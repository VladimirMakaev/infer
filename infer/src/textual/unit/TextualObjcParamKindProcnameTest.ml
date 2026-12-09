(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* The parameters of an Objective-C procname are the classes of its formals as
   [Procname.Parameter.of_typ] gives them: the class of a plain pointer to a class, and nothing for
   another pointer kind, such as the [__weak] pointer of [-(void)setF:(__weak B* )f] (CType_decl.ml
   builds the procname from the formals' types). A declaration writes a formal's pointer kind as
   its own attribute ([f: .weak *B]); the procedure read back has the procname of the capture. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let file = SourceFile.create ~check_abs_path:false "f.m"

let loc = {(Location.none file) with line= 10; col= 3}

let class_a = Typ.Name.Objc.from_string "A"

let class_b = Typ.Name.Objc.from_string "B"

let strong_b = Typ.mk_ptr (Typ.mk_struct class_b)

let weak_b = Typ.mk_ptr ~ptr_kind:Pk_objc_weak (Typ.mk_struct class_b)

let self = ("self", Typ.mk_ptr (Typ.mk_struct class_a))

let objc_method ?(kind = Procname.ObjC_Cpp.ObjCInstanceMethod) name formal_types =
  Procname.ObjC_Cpp
    (Procname.ObjC_Cpp.make class_a name kind NoTemplate
       (List.map formal_types ~f:Procname.Parameter.of_typ) )


(* bad: [-(void)setF:(__weak B* )f], defined *)
let set_f = objc_method "setF:" [weak_b]

(* bad: [+(void)make:(__weak B* )b], a class method, defined *)
let make = objc_method ~kind:ObjCClassMethod "make:" [weak_b]

(* bad: [-(void)keep:(__weak B* )b], declared, called by [-(void)run] *)
let keep = objc_method "keep:" [weak_b]

(* ok: [-(void)take:(B* )b], a plain pointer to a class, defined *)
let take = objc_method "take:" [strong_b]

(* ok: [-(void)run], which calls [keep:] with its local [B* w], a plain pointer, as clang passes
   it to a [__weak] formal *)
let run = objc_method "run" []

let procs =
  [ (set_f, [self; ("f", weak_b)], true)
  ; (make, [("b", weak_b)], true)
  ; (keep, [self; ("b", weak_b)], false)
  ; (take, [self; ("b", strong_b)], true)
  ; (run, [self], true) ]


let add_proc cfg (pname, formals, is_defined) =
  let attrs =
    { (ProcAttributes.default file pname) with
      is_defined
    ; loc
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type= StdTyp.void
    ; clang_method_kind=
        ( match (pname : Procname.t) with
        | ObjC_Cpp {kind= ObjCClassMethod} ->
            OBJC_CLASS
        | _ ->
            OBJC_INSTANCE ) }
  in
  let pdesc = Cfg.create_proc_desc cfg attrs in
  if is_defined then (
    let instrs =
      if Procname.equal pname run then (
        let pvar name = Pvar.mk (Mangled.from_string name) run in
        let self_id = Ident.create_fresh Ident.knormal in
        let w_id = Ident.create_fresh Ident.knormal in
        Procdesc.set_attributes pdesc
          {attrs with locals= [ProcAttributes.default_var_data (pvar "w") strong_b]} ;
        [ Sil.Load {id= self_id; e= Exp.Lvar (pvar "self"); typ= snd self; loc}
        ; Sil.Load {id= w_id; e= Exp.Lvar (pvar "w"); typ= strong_b; loc}
        ; Sil.Call
            ( (Ident.create_fresh Ident.knormal, StdTyp.void)
            , Exp.Const (Cfun keep)
            , [(Exp.Var self_id, snd self); (Exp.Var w_id, strong_b)]
            , loc
            , {CallFlags.default with cf_virtual= true} ) ] )
      else []
    in
    let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
    let start = node Start_node [] in
    let body = node (Stmt_node MethodBody) instrs in
    let exit = node Exit_node [] in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
    Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] )


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let%expect_test "a method with a weak class pointer formal is read back with its procname" =
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv ~source_file:file class_a |> ignore ;
  Tenv.mk_struct tenv ~source_file:file class_b |> ignore ;
  let cfg = Cfg.create () in
  List.iter procs ~f:(add_proc cfg) ;
  let text = TextualOfSil.to_string ~lang:C ~filename:"f.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line ->
      List.exists ["define"; "declare"] ~f:(fun prefix -> String.is_prefix line ~prefix) )
  |> List.sort ~compare:String.compare |> List.iter ~f:print_endline ;
  let textual_file = Textual.SourceFile.create "f.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      List.iter procs ~f:(fun (pname, _, is_defined) ->
          printf "%a (%s): %s@\n" Procname.pp_unique_id pname
            (if is_defined then "defined" else "declared")
            ( match Procname.Hash.find_opt back pname with
            | Some pdesc when Bool.equal (Procdesc.is_defined pdesc) is_defined ->
                "read back with this procname"
            | Some _ ->
                "read back with this procname, definedness DIFFERS"
            | None ->
                "NO procedure read back with this procname" ) ) ;
      Procname.Hash.find_opt back run
      |> Option.iter ~f:(fun pdesc ->
          Procdesc.iter_instrs
            (fun _ (instr : Sil.instr) ->
              match instr with
              | Call (_, Const (Cfun callee), args, _, _) ->
                  let types = List.map args ~f:snd in
                  printf "run calls %a with %a%s@\n" Procname.pp_unique_id callee
                    (Pp.seq ~sep:", " (Typ.pp_full Pp.text))
                    types
                    ( if
                        Procname.equal callee keep && List.equal Typ.equal types [snd self; strong_b]
                      then ""
                      else " (differs from the capture)" )
              | _ ->
                  () )
            pdesc ) ) ;
  [%expect
    {|
    declare .plain_name = "keep:" .member = "no" A.`keep:[instance]`(self: *A, b: .weak *B) : void @[10:3]
    define .plain_name = "make:" .member = "no" A.`make:[class]`(b: .weak *B) : void { @[10:3]
    define .plain_name = "run" .member = "no" A.`run[instance]`(self: *A) : void { @[10:3]
    define .plain_name = "setF:" .member = "no" A.`setF:[instance]`(self: *A, f: .weak *B) : void { @[10:3]
    define .plain_name = "take:" .member = "no" A.`take:(class B)[instance]`(self: *A, b: *B) : void { @[10:3]
    class A.setF:[instance] (defined): read back with this procname
    class A.make:[class] (defined): read back with this procname
    class A.keep:[instance] (declared): read back with this procname
    class A.take:(class B)[instance] (defined): read back with this procname
    class A.run[instance] (defined): read back with this procname
    run calls class A.keep:[instance] with A*, B*
    |}]
