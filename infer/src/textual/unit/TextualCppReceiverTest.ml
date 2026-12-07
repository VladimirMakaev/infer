(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

(* A method defined in another file is declared from its first call, whose receiver may be a
   subclass of the method's class: [Base::set] called on a [Derived] is declared with a [*Derived]
   receiver. Read back, the call must name the procedure the other file defines, or the analyses do
   not find its summary. *)

open! IStd
module F = Format

let printf fmt = F.kasprintf print_string fmt

let to_sil name text =
  let sourcefile = Textual.SourceFile.create name in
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


let defined cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      if Procdesc.is_defined pdesc then Procdesc.get_proc_name pdesc :: acc else acc )


let callees cfg =
  Cfg.fold_sorted cfg ~init:[] ~f:(fun acc pdesc ->
      Procdesc.fold_instrs pdesc ~init:acc ~f:(fun acc _ (instr : Sil.instr) ->
          match instr with Call (_, Const (Cfun callee), _, _, _) -> callee :: acc | _ -> acc ) )


let types = {|
type Base = {x: int}

type Derived extends Base = {y: int}
|}

let base_file =
  {|
.source_language = "C"
|} ^ types
  ^ {|
define .plain_name = "set" Base.`set(15225873734797822595)`(this: *Base, v: int) : void {
  #entry:
      n0:*Base = load &this
      n1:int = load &v
      store n0.Base.x <- n1:int
      ret null
}

define .plain_name = "make" Base.`make(class Derived)(42)`(d: *Derived) : void {
  #entry:
      ret null
}

define .plain_name = "copy_to" Base.`copy_to(class Base)(9)`(this: *Base, out: *Base) : void {
  #entry:
      ret null
}

define .plain_name = "add" Base.`add(5)`(this: *Base, n: int) : void {
  #entry:
      ret null
}
|}


(* [Derived::run] calls [Base::set] on itself, the static [Base::make] with itself,
   [Base::copy_to] on a reference, as [r.copy_to(&b)] does with [Base& r], and [Base::add] on a
   reference to a subclass, as [d.add(1)] does with [Derived& d] *)
let derived_file =
  {|
.source_language = "C"
|} ^ types
  ^ {|
declare .plain_name = "set" Base.`set(15225873734797822595)`(*Derived, int) : void

declare .plain_name = "make" Base.`make(class Derived)(42)`(*Derived) : void

declare .plain_name = "copy_to" Base.`copy_to(class Base)(9)`(.lvalue_reference *Base, *Base) : void

declare .plain_name = "add" Base.`add(5)`(.lvalue_reference *Derived, int) : void

define .plain_name = "run" Derived.`run(7)`(this: *Derived) : void {
  #entry:
      n0:*Derived = load &this
      n1 = Base.`set(15225873734797822595)`(n0, 1)
      n2 = Base.`make(class Derived)(42)`(n0)
      n3 = Base.`copy_to(class Base)(9)`(n0, n0)
      n4 = Base.`add(5)`(n0, 1)
      ret null
}
|}


let%expect_test "a method called on a subclass in another file names the method defined there" =
  let defined = defined (to_sil "base.sil" base_file) in
  List.iter
    (callees (to_sil "derived.sil" derived_file))
    ~f:(fun callee ->
      printf "%a: %s@\n" Procname.pp_unique_id callee
        ( if List.mem defined callee ~equal:Procname.equal then "the procedure base.sil defines"
          else "NO procedure base.sil defines" ) ) ;
  [%expect
    {|
    class Base::add(5): the procedure base.sil defines
    class Base::copy_to(class Base)(9): the procedure base.sil defines
    class Base::make(class Derived)(42): the procedure base.sil defines
    class Base::set(15225873734797822595): the procedure base.sil defines
    |}]


(* A reference formal is no class parameter of a procname ([Procname.Parameter.of_typ] keeps the
   class of a plain pointer only): a procedure with one is read back with the same procname. *)
let%expect_test "a reference formal is no class parameter of the procname read back" =
  let holder =
    Typ.CppClass
      { name= QualifiedCppName.of_qual_string "Holder"
      ; template_spec_info= NoTemplate
      ; is_union= false }
  in
  let ptr kind = Typ.mk_ptr ~ptr_kind:kind (Typ.mk_struct holder) in
  let sourcefile = SourceFile.invalid __FILE__ in
  let cfg = Cfg.create () in
  let getter =
    Typ.CppClass
      { name= QualifiedCppName.of_qual_string "Getter"
      ; template_spec_info= NoTemplate
      ; is_union= false }
  in
  let add ?(cls = holder) name mangled ~parameters ~formals ~kind =
    let pname =
      Procname.ObjC_Cpp
        (Procname.ObjC_Cpp.make cls name (CPPMethod (Some mangled)) NoTemplate parameters)
    in
    let attrs =
      { (ProcAttributes.default sourcefile pname) with
        is_defined= true
      ; clang_method_kind= kind
      ; formals=
          List.map formals ~f:(fun (name, typ) -> (Mangled.from_string name, typ, Annot.Item.empty))
      ; ret_type= StdTyp.void }
    in
    let pdesc = Cfg.create_proc_desc cfg attrs in
    let start = Procdesc.create_node pdesc Location.dummy Start_node [] in
    let exit = Procdesc.create_node pdesc Location.dummy Exit_node [] in
    Procdesc.set_start_node pdesc start ;
    Procdesc.set_exit_node pdesc exit ;
    Procdesc.node_set_succs pdesc start ~normal:[exit] ~exn:[] ;
    pname
  in
  let originals =
    [ (* static Getter::get(Holder& h), as libc++'s std::__get_pair<0>::get(pair&) *)
      add ~cls:getter "get" "_ZN6Getter3getER6Holder" ~parameters:[None]
        ~formals:[("h", ptr Pk_lvalue_reference)]
        ~kind:CPP_CLASS
    ; (* Holder::swap(Holder&& other) *)
      add "swap" "_ZN6Holder4swapEOS_" ~parameters:[None]
        ~formals:[("this", ptr Pk_pointer); ("other", ptr Pk_rvalue_reference)]
        ~kind:CPP_INSTANCE
    ; (* control: Holder::copy(Holder* other) *)
      add "copy" "_ZN6Holder4copyEPS_" ~parameters:[Some holder]
        ~formals:[("this", ptr Pk_pointer); ("other", ptr Pk_pointer)]
        ~kind:CPP_INSTANCE ]
  in
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"holder.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  let back = defined (to_sil "holder.sil" text) in
  List.iter originals ~f:(fun pname ->
      printf "%a: %s@\n" Procname.pp_unique_id pname
        (if List.mem back pname ~equal:Procname.equal then "same procname" else "ANOTHER procname") ) ;
  [%expect
    {|
    class Getter::get(_ZN6Getter3getER6Holder): same procname
    class Holder::swap(_ZN6Holder4swapEOS_): same procname
    class Holder::copy(class Holder)(_ZN6Holder4copyEPS_): same procname
    |}]


(* A constructor or a destructor is never static: its first formal is [this], whatever its type,
   also when the frontend names the constructor as a method named after its class. A [va_list] is a
   [__va_list_tag[1]], and [va_list args;] calls [__va_list_tag::__va_list_tag] on [&args], a
   pointer to the array, which has no class. Declared from that call, the procedure is read back
   with the procname of the call. *)
let%expect_test "a constructor called on a receiver without a class names the procedure called" =
  let cpp_class name =
    Typ.CppClass
      {name= QualifiedCppName.of_qual_string name; template_spec_info= NoTemplate; is_union= false}
  in
  let va_list_tag = cpp_class "__va_list_tag" in
  let box = cpp_class "Box" in
  let util = cpp_class "Util" in
  let method_ cls name kind parameters =
    Procname.ObjC_Cpp (Procname.ObjC_Cpp.make cls name kind NoTemplate parameters)
  in
  let va_list = Typ.mk_ptr (Typ.mk_array ~length:(IntLit.of_int 1) (Typ.mk_struct va_list_tag)) in
  let void_ptr = Typ.mk_ptr StdTyp.void in
  let int_ptr = Typ.mk_ptr StdTyp.int in
  let box_ptr = Typ.mk_ptr (Typ.mk_struct box) in
  let calls =
    [ (* bad: the constructor of [va_list args;] *)
      (method_ va_list_tag "__va_list_tag" (CPPMethod None) [], [va_list])
    ; (* bad: a constructor and a destructor on a receiver given as a [void *] pointer *)
      (method_ box "Box" (CPPConstructor (Some "_ZN3BoxC2Ev")) [], [void_ptr])
    ; (method_ box "~Box" (CPPDestructor (Some "_ZN3BoxD1Ev")) [], [void_ptr])
    ; (* ok: the other constructor of [Box] on a [Box*], declared on its own *)
      (method_ box "Box" (CPPConstructor (Some "_ZN3BoxC1Ev")) [], [box_ptr])
    ; (* ok: the static [Util::fill(int* p)] takes its first formal as a parameter *)
      (method_ util "fill" (CPPMethod (Some "_ZN4Util4fillEPi")) [None], [int_ptr])
    ; (* ok: so does the static [Util::Util2(int* p)], named after another class *)
      (method_ util "Util2" (CPPMethod (Some "_ZN4Util5Util2EPi")) [None], [int_ptr]) ]
  in
  let sourcefile = SourceFile.invalid __FILE__ in
  let cfg = Cfg.create () in
  let caller = Procname.from_string_c_fun "run" in
  let pdesc =
    Cfg.create_proc_desc cfg
      { (ProcAttributes.default sourcefile caller) with
        is_defined= true
      ; formals= [(Mangled.from_string "p", void_ptr, Annot.Item.empty)]
      ; ret_type= StdTyp.void }
  in
  let p = Exp.Lvar (Pvar.mk (Mangled.from_string "p") caller) in
  let instrs =
    List.mapi calls ~f:(fun i (callee, arg_types) ->
        Sil.Call
          ( (Ident.create Ident.knormal i, StdTyp.void)
          , Const (Cfun callee)
          , List.map arg_types ~f:(fun typ -> (p, typ))
          , Location.dummy
          , CallFlags.default ) )
  in
  let node kind instrs = Procdesc.create_node pdesc Location.dummy kind instrs in
  let start = node Start_node [] in
  let body = node (Stmt_node MethodBody) instrs in
  let exit = node Exit_node [] in
  Procdesc.set_start_node pdesc start ;
  Procdesc.set_exit_node pdesc exit ;
  Procdesc.node_set_succs pdesc start ~normal:[body] ~exn:[] ;
  Procdesc.node_set_succs pdesc body ~normal:[exit] ~exn:[] ;
  let text =
    TextualOfSil.to_string ~lang:C ~filename:"va_list.sil" (Tenv.create ()) cfg |> Option.value_exn
  in
  let back = List.rev (callees (to_sil "va_list.sil" text)) in
  List.iter2_exn calls back ~f:(fun (callee, _) back ->
      if Procname.equal callee back then printf "%a: same procname@\n" Procname.pp_unique_id callee
      else
        printf "%a: ANOTHER procname, with %d parameters instead of %d@\n" Procname.pp_unique_id
          callee
          (List.length (Procname.get_parameters back))
          (List.length (Procname.get_parameters callee)) ) ;
  [%expect
    {|
    class __va_list_tag::__va_list_tag(): same procname
    class Box::Box{_ZN3BoxC2Ev}: same procname
    class Box::~Box(_ZN3BoxD1Ev): same procname
    class Box::Box{_ZN3BoxC1Ev}: same procname
    class Util::fill(_ZN4Util4fillEPi): same procname
    class Util::Util2(_ZN4Util5Util2EPi): same procname
    |}]
