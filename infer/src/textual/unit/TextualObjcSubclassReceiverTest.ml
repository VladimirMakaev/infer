(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A message to an inherited Objective-C method passes the receiver of the subclass, while the
   method's own receiver points to its class (CType_decl.get_class_param). A method the module only
   calls is declared from a call: the declaration takes the method's own classes, and each call its
   arguments' own. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let file = SourceFile.create ~check_abs_path:false "f.m"

let loc = {(Location.none file) with line= 10; col= 3}

let objc_class = Typ.Name.Objc.from_string

let ptr name = Typ.mk_ptr (Typ.mk_struct name)

(* [@interface Animal], [@interface Bird : Animal], [@interface Chick : Bird] and the unrelated
   [@interface Other] *)
let animal = objc_class "Animal"

let bird = objc_class "Bird"

let chick = objc_class "Chick"

let other = objc_class "Other"

let fill_tenv tenv =
  Tenv.mk_struct tenv ~source_file:file animal |> ignore ;
  Tenv.mk_struct tenv ~supers:[animal] ~source_file:file bird |> ignore ;
  Tenv.mk_struct tenv ~supers:[bird] ~source_file:file chick |> ignore ;
  Tenv.mk_struct tenv ~source_file:file other |> ignore


let objc_method cls name parameters =
  Procname.ObjC_Cpp (Procname.ObjC_Cpp.make cls name ObjCInstanceMethod NoTemplate parameters)


(* declared: [-[Animal run:(int)x]], [-[Animal take:(Animal* )a]], [-[Animal hop]] and
   [-[Other run:(int)x]]; defined: [-[Animal fill]] and the callers [-[Animal paint]],
   [-[Bird draw]], [-[Chick spin]] and [-[Other poke]], in this order in the module *)
let run = objc_method animal "run:" [None]

let take = objc_method animal "take:" [Some animal]

let hop = objc_method animal "hop" []

let other_run = objc_method other "run:" [None]

let fill = objc_method animal "fill" []

let paint = objc_method animal "paint" []

let draw = objc_method bird "draw" []

let spin = objc_method chick "spin" []

let poke = objc_method other "poke" []

let self cls = ("self", ptr cls)

(* the calls of each caller: the callee and the native types of its arguments, the receiver first;
   an argument is the caller's [self] or a local of the type given. The last call of a callee
   in the module is the one its declaration is made from. *)
let calls =
  [ ( paint
    , [ (* ok: [[self run:1]] on an [Animal] itself *)
        (run, [ptr animal; StdTyp.int])
      ; (* ok: [[self take:self]] *)
        (take, [ptr animal; ptr animal]) ] )
  ; ( draw
    , [ (* bad: [[self take:c]] on a [Bird], the last call of [take:]; clang gives the [Chick* c]
           the class of the formal, [Animal*] *)
        (take, [ptr bird; ptr animal])
      ; (* bad: [[self fill]] on a [Bird], the only call of [fill], defined in the module *)
        (fill, [ptr bird]) ] )
  ; ( spin
    , [ (* bad: [[self run:2]] on a [Chick], the last call of [run:] *)
        (run, [ptr chick; StdTyp.int])
      ; (* bad: [[self hop]] on a [Chick], the only call of [hop] *)
        (hop, [ptr chick]) ] )
  ; ( poke
    , [ (* ok: [[self run:3]], the method of a class without superclass *)
        (other_run, [ptr other; StdTyp.int]) ] ) ]


let declared =
  [ (run, [self animal; ("x", StdTyp.int)])
  ; (take, [self animal; ("a", ptr animal)])
  ; (hop, [self animal])
  ; (other_run, [self other; ("x", StdTyp.int)]) ]


let callers = [(paint, animal); (draw, bird); (spin, chick); (poke, other)]

let add_proc_with_attrs cfg (attrs : ProcAttributes.t) instrs =
  let pdesc = Cfg.create_proc_desc cfg attrs in
  if attrs.is_defined then (
    let node kind instrs = Procdesc.create_node pdesc loc kind instrs in
    let start = node Start_node [] in
    let body = node (Stmt_node MethodBody) instrs in
    let exit = node Exit_node [] in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
    Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ) ;
  pdesc


let add_proc cfg ~is_defined pname formals instrs =
  add_proc_with_attrs cfg
    { (ProcAttributes.default file pname) with
      is_defined
    ; loc
    ; formals=
        List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
    ; ret_type= StdTyp.void
    ; clang_method_kind= OBJC_INSTANCE }
    instrs


(* a caller loads [self] and its local [p] of each type its calls pass, then makes the calls *)
let add_caller cfg (caller, cls) =
  let my_calls = List.Assoc.find_exn calls caller ~equal:Procname.equal in
  let pvar name = Pvar.mk (Mangled.from_string name) caller in
  let load name typ =
    let id = Ident.create_fresh Ident.knormal in
    (Exp.Var id, Sil.Load {id; e= Exp.Lvar (pvar name); typ; loc})
  in
  let self_exp, load_self = load "self" (ptr cls) in
  let locals = ref [] in
  let loads = ref [load_self] in
  let arg i typ =
    if Int.equal i 0 then (self_exp, typ)
    else
      let name = F.sprintf "p%d" (List.length !locals) in
      locals := ProcAttributes.default_var_data (pvar name) typ :: !locals ;
      let exp, instr = load name typ in
      loads := instr :: !loads ;
      (exp, typ)
  in
  let call_instrs =
    List.map my_calls ~f:(fun (callee, types) ->
        let args = List.mapi types ~f:arg in
        Sil.Call
          ( (Ident.create_fresh Ident.knormal, StdTyp.void)
          , Exp.Const (Cfun callee)
          , args
          , loc
          , {CallFlags.default with cf_virtual= true} ) )
  in
  let pdesc = add_proc cfg ~is_defined:true caller [self cls] (List.rev !loads @ call_instrs) in
  Procdesc.set_attributes pdesc {(Procdesc.get_attributes pdesc) with locals= List.rev !locals}


let capture textual_file text =
  let open IResult.Let_syntax in
  let* module_ = TextualParser.parse_string textual_file text in
  let* module_ = TextualParser.TextualFile.verify textual_file module_ |> Result.map_error ~f:snd in
  TextualParser.TextualFile.textual_to_sil textual_file module_
  |> Result.map ~f:(fun (({cfg} : TextualParser.TextualFile.sil), _) -> cfg)
  |> Result.map_error ~f:snd


let call_args pdesc =
  Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _ (instr : Sil.instr) ->
      match instr with
      | Call (_, Const (Cfun callee), args, _, _) ->
          (callee, List.map args ~f:snd) :: acc
      | _ ->
          acc )
  |> List.rev


let pp_types = Pp.seq ~sep:", " (Typ.pp_full Pp.text)

let same b = if b then "" else " (differs from the capture)"

let%expect_test "an inherited method's declaration keeps its classes, and each call its own" =
  let tenv = Tenv.create () in
  fill_tenv tenv ;
  let cfg = Cfg.create () in
  List.iter declared ~f:(fun (pname, formals) ->
      add_proc cfg ~is_defined:false pname formals [] |> ignore ) ;
  add_proc cfg ~is_defined:true fill [self animal] [] |> ignore ;
  List.iter callers ~f:(add_caller cfg) ;
  let text = TextualOfSil.to_string ~lang:C ~filename:"f.sil" tenv cfg |> Option.value_exn in
  ignore ([%expect.output] : string) ;
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_prefix line ~prefix:"declare")
  |> List.sort ~compare:String.compare |> List.iter ~f:print_endline ;
  let textual_file = Textual.SourceFile.create "f.sil" in
  ( match capture textual_file text with
  | Error errs ->
      List.iter errs ~f:(fun err -> printf "%a@\n" (TextualParser.pp_error textual_file) err)
  | Ok back ->
      List.iter declared ~f:(fun (pname, _) ->
          let formals pdesc = List.map (Procdesc.get_pvar_formals pdesc) ~f:snd in
          let native = formals (Procname.Hash.find cfg pname) in
          match Procname.Hash.find_opt back pname with
          | None ->
              printf "declared %a: no procedure read back@\n" Procname.pp_unique_id pname
          | Some pdesc ->
              let back = formals pdesc in
              printf "declared %a: formals %a%s@\n" Procname.pp_unique_id pname pp_types back
                (same (List.equal Typ.equal native back)) ) ;
      List.iter callers ~f:(fun (caller, _) ->
          let native = call_args (Procname.Hash.find cfg caller) in
          let back =
            Procname.Hash.find_opt back caller |> Option.value_map ~default:[] ~f:call_args
          in
          match List.zip native back with
          | Unequal_lengths ->
              printf "%a: %d calls read back instead of %d@\n" Procname.pp_unique_id caller
                (List.length back) (List.length native)
          | Ok pairs ->
              List.iter pairs ~f:(fun ((callee, native), (callee', back)) ->
                  printf "%a calls %a with %a%s@\n" Procname.pp_unique_id caller
                    Procname.pp_unique_id callee' pp_types back
                    (same (Procname.equal callee callee' && List.equal Typ.equal native back)) ) )
  ) ;
  [%expect
    {|
    declare .plain_name = "fill" .member = "no" Animal.`fill[instance]`(*Animal) : void
    declare .plain_name = "hop" .member = "no" Animal.`hop[instance]`(self: *Animal) : void @[10:3]
    declare .plain_name = "run:" .member = "no" Animal.`run:[instance]`(self: *Animal, x: int) : void @[10:3]
    declare .plain_name = "run:" .member = "no" Other.`run:[instance]`(self: *Other, x: int) : void @[10:3]
    declare .plain_name = "take:" .member = "no" Animal.`take:(class Animal)[instance]`(self: *Animal, a: *Animal) : void @[10:3]
    declared class Animal.run:[instance]: formals Animal*, int
    declared class Animal.take:(class Animal)[instance]: formals Animal*, Animal*
    declared class Animal.hop[instance]: formals Animal*
    declared class Other.run:[instance]: formals Other*, int
    class Animal.paint[instance] calls class Animal.run:[instance] with Animal*, int
    class Animal.paint[instance] calls class Animal.take:(class Animal)[instance] with Animal*, Animal*
    class Bird.draw[instance] calls class Animal.take:(class Animal)[instance] with Bird*, Animal*
    class Bird.draw[instance] calls class Animal.fill[instance] with Bird*
    class Chick.spin[instance] calls class Animal.run:[instance] with Chick*, int
    class Chick.spin[instance] calls class Animal.hop[instance] with Chick*
    class Other.poke[instance] calls class Other.run:[instance] with Other*, int
    |}]


(* The limitation: a C++ method declared from a call on a subclass, [Base::set] called on a
   [Derived], keeps that subclass as its receiver, as before. TextualSil still gives each call its
   receiver's own class (TextualCppReceiverTest). *)
let%expect_test "a C++ method declared from a call on a subclass keeps the subclass receiver" =
  let cpp_class name =
    Typ.CppClass
      {name= QualifiedCppName.of_qual_string name; template_spec_info= NoTemplate; is_union= false}
  in
  let base = cpp_class "Base" and derived = cpp_class "Derived" in
  let tenv = Tenv.create () in
  Tenv.mk_struct tenv ~source_file:file base |> ignore ;
  Tenv.mk_struct tenv ~supers:[base] ~source_file:file derived |> ignore ;
  let set =
    Procname.ObjC_Cpp
      (Procname.ObjC_Cpp.make base "set" (CPPMethod (Some "_ZN4Base3setEv")) NoTemplate [])
  in
  let run =
    Procname.ObjC_Cpp
      (Procname.ObjC_Cpp.make derived "run" (CPPMethod (Some "_ZN7Derived3runEv")) NoTemplate [])
  in
  let cfg = Cfg.create () in
  let add pname ~is_defined instrs =
    let attrs =
      { (ProcAttributes.default file pname) with
        is_defined
      ; loc
      ; formals=
          [ ( Mangled.from_string "this"
            , ptr (if is_defined then derived else base)
            , Annot.Item.empty ) ]
      ; ret_type= StdTyp.void
      ; clang_method_kind= CPP_INSTANCE }
    in
    add_proc_with_attrs cfg attrs instrs |> ignore
  in
  add set ~is_defined:false [] ;
  let this = Ident.create_fresh Ident.knormal in
  add run ~is_defined:true
    [ Sil.Load
        {id= this; e= Exp.Lvar (Pvar.mk (Mangled.from_string "this") run); typ= ptr derived; loc}
    ; Sil.Call
        ( (Ident.create_fresh Ident.knormal, StdTyp.void)
        , Exp.Const (Cfun set)
        , [(Exp.Var this, ptr derived)]
        , loc
        , CallFlags.default ) ] ;
  let text = TextualOfSil.to_string ~lang:C ~filename:"f.sil" tenv cfg |> Option.value_exn in
  String.split_lines text
  |> List.filter ~f:(fun line -> String.is_prefix line ~prefix:"declare")
  |> List.iter ~f:print_endline ;
  [%expect
    {| declare .plain_name = "set" Base.`set(_ZN4Base3setEv)`(this: *Derived) : void @[10:3] |}]
