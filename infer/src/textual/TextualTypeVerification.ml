(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging
open Textual

module TypeNameBridge = struct
  include TypeName

  (** the name of the Textual type of all types (do not ask what it the type of this type itself
      please...) *)
  let sil_type_of_types = of_string "TYPE"
end

let is_any_type_llvm lang typ =
  (Textual.Lang.is_c lang && Typ.equal typ Textual.Typ.any_type_llvm)
  || (Textual.Lang.is_swift lang && Typ.equal typ Textual.Typ.any_type_swift)


(* The CG geometry value types ([CGPoint], [CGSize], [CGRect], [CGVector]) and
   [UIEdgeInsets] are simple Swift/ObjC structs whose only fields are
   [CGFloat]s (2, 2, 4, 2, and 4 of them respectively). The Textual frontend
   currently does not always model the GEP/field-selection that turns a
   [*CGPoint] into a pointer to its first [CGFloat] field, so the verifier
   sees the raw struct pointer flowing into a [*float] slot (or vice versa).
   At the byte-layout level these are compatible — a [*CGPoint] points at the
   same address as the [*CGFloat] of its first member — so we tolerate them
   here for the same reason we tolerate plain [CGFloat]/[TSf]/[TSd]: the
   alternative is a noisy stream of false-positive verifier rejections that a
   proper frontend fix has not yet replaced. *)
let cg_geometry_struct_names = ["CGPoint"; "CGSize"; "CGRect"; "CGVector"; "UIEdgeInsets"]

let is_cg_geometry_name name =
  List.exists cg_geometry_struct_names ~f:(fun s -> String.is_substring name ~substring:s)


let is_float_swift lang typ =
  if Textual.Lang.is_swift lang then
    let cgfloat = "CGFloat" in
    let struct_name_is_float_like struct_name =
      match TypeName.swift_plain_name_of_type_name struct_name with
      | Some plain_name
        when String.equal plain_name cgfloat || String.equal plain_name "Double"
             || is_cg_geometry_name plain_name ->
          true
      | _ -> (
        match TypeName.swift_mangled_name_of_type_name struct_name with
        | Some mangled_name when String.is_substring mangled_name ~substring:cgfloat ->
            true
        | Some ("TSf" | "TSd") ->
            true
        | Some mangled_name when is_cg_geometry_name mangled_name ->
            true
        | _ ->
            false )
    in
    (* Accept both [Ptr (Struct ...)] and bare [Struct ...]: production failures
       appear at both pointer depths because [compat] peels pointers symmetrically
       on both sides before consulting this predicate. *)
    match typ with
    | Typ.Ptr (Struct struct_name, _) | Typ.Struct struct_name ->
        struct_name_is_float_like struct_name
    | _ ->
        false
  else false


(* integer kinds are compatible with each other, and so are float kinds, as in SIL *)

(** is it safe to assign a value of type [given] to a variable of type [assigned] *)
let as_int_or_float (t : Typ.t) : Typ.t =
  match t with IntKind _ -> Int | FloatKind _ -> Float | t -> t


(* in Java an array is an Object, a Cloneable and a Serializable, and nothing else *)
let is_java_array_supertype ({name} : TypeName.t) =
  match String.substr_replace_all name.value ~pattern:"::" ~with_:"." with
  | "java.lang.Object" | "java.lang.Cloneable" | "java.io.Serializable" ->
      true
  | _ ->
      false


(* the struct [objc_class] of the Objective-C builtin [Class], [objc_class*] (cType_to_sil_type.ml
   get_builtin_objc_type): exactly that name, not a specialization [objc_class<int>] of a C++
   template of that name *)
let is_objc_class ({name; args} : TypeName.t) =
  String.equal name.value "objc_class" && List.is_empty args


(* a pointer, at any depth, to [objc_class] *)
let rec points_to_objc_class (typ : Typ.t) =
  match typ with
  | Ptr (Struct name, _) ->
      is_objc_class name
  | Ptr (typ, _) | Qualified (typ, _) ->
      points_to_objc_class typ
  | _ ->
      false


let rec compat_unqualified lang ~assigned:(t1 : Typ.t) ~given:(t2 : Typ.t) =
  let compat = compat_unqualified in
  match (as_int_or_float t1, as_int_or_float t2) with
  | Int, Int ->
      true
  | (Int, typ | typ, Int) when is_any_type_llvm lang typ ->
      true
  | Float, Float ->
      true
  | (Float, typ | typ, Float) when is_any_type_llvm lang typ ->
      true
  | Void, _ ->
      true
  | _, Void ->
      true
  | Int, Ptr _ ->
      true
  | Int, Null when Textual.Lang.equal lang Java || Textual.Lang.is_c lang ->
      (* [null] is a pointer zero, compared with [__sil_eq] and [__sil_ne] like a pointer *)
      true
  | Float, Null when Textual.Lang.equal lang Java ->
      (* the entry of a Java exception handler stores [null] into the return variable whatever the
         procedure's result type, a [float] or a [double] too (jTransExn.ml create_entry_node) *)
      true
  | Ptr _, Int when Textual.Lang.is_c lang || Textual.Lang.is_swift lang ->
      true
  | Ptr (t1, _), Ptr (Array (t2, _), _)
    when Textual.Lang.is_c lang && compat lang ~assigned:t1 ~given:t2 ->
      (* array-to-pointer decay: in C, the address of an array [&a] with [a: T[]] is passed where
         a [T*] is expected, as in [g(a)], and so is that of an array of rows [a: T[3][5]] where a
         [T[3]*] is expected; any other pair of pointers is compared below *)
      true
  | Ptr (t1, _), Ptr (t2, _) ->
      if is_any_type_llvm lang t1 || is_any_type_llvm lang t2 then true
      else compat lang ~assigned:t1 ~given:t2
  | (Struct name, (Ptr _ as typ) | (Ptr _ as typ), Struct name)
    when Textual.Lang.is_c lang && is_objc_class name && points_to_objc_class typ ->
      (* the clang frontend gives a pointer to [Class] the type of [Class] itself, [objc_class*],
         but a pointer to a nullability-qualified [Class] all its levels ([Class _Nonnull*
         _Nullable] is [objc_class***]), so a [Class*] cell is loaded, stored and returned at
         another depth of pointers to [objc_class] than its own *)
      true
  | Ptr _, Null ->
      true
  | Null, Null when Textual.Lang.is_c lang ->
      (* a C null pointer constant passed as an extra argument of a variadic call, typed as given *)
      true
  | Struct name, Array _ when Textual.Lang.equal lang Java && is_java_array_supertype name ->
      true
  | Struct _, Struct _ ->
      true (* no subtyping check yet *)
  | Array (t1, _), Array (t2, _) ->
      (* lengths are not checked, as the element types of pointers to arrays are not *)
      compat lang ~assigned:t1 ~given:t2
  | (Fun _ as fun1), (Fun _ as fun2) ->
      compat_functions lang ~assigned:fun1 ~given:fun2
  | (Fun _ as fun1), Ptr ((Fun _ as fun2), _) when Textual.Lang.is_c lang ->
      (* In C a function and a pointer to it are called alike. A call through a function pointer
         is captured as [__call_c_function_ptr(f, ...)] whose first formal has the function type,
         while [f] is the loaded pointer. *)
      compat_functions lang ~assigned:fun1 ~given:fun2
  | (_, Ptr (Void, _) | Ptr (Void, _), _) when Textual.Lang.is_c lang || Textual.Lang.is_swift lang
    ->
      true
  (* Guard the [Float] vs [typ] case so it falls through to the [is_any_type_llvm]
     check below when [is_float_swift] says no. Without the guard, a value of
     type [Ptr (Struct __infer_swift_type<ptr_elt>)] (Swift's "any type"
     placeholder, one pointer level above what the [is_any_type_llvm] check at
     line ~93 already handles) flowing into a [Float] slot would be rejected,
     even though [ptr_elt] semantically subsumes any Swift type including
     [Float]. *)
  | (Float, typ | typ, Float) when is_float_swift lang typ ->
      true
  | Ptr (typ1, _), typ2 | typ1, Ptr (typ2, _) ->
      is_any_type_llvm lang typ1 || is_any_type_llvm lang typ2
  | _, _ ->
      false


(* two function types in C: a function type without a prototype ([(fun _ -> _)], such as the
   formal of a builtin that calls function values, or the type of [&f]) takes any; two prototypes
   must have compatible results, and as many parameters, each compatible, unless one of them has
   none: the clang frontend gives a block type declared without a prototype, [void (^)()], the
   prototype [(fun () -> void)], which C lets hold a block of any parameters. Elsewhere they are
   equal. *)
and compat_functions lang ~assigned:(fun1 : Typ.t) ~given:(fun2 : Typ.t) =
  match (fun1, fun2) with
  | Fun (Some p1), Fun (Some p2) when Textual.Lang.is_c lang ->
      ( List.is_empty p1.params_type || List.is_empty p2.params_type
      || Int.equal (List.length p1.params_type) (List.length p2.params_type)
         && List.for_all2_exn p1.params_type p2.params_type ~f:(fun assigned given ->
             compat_unqualified lang ~assigned:(Typ.strip_qualifiers assigned)
               ~given:(Typ.strip_qualifiers given) ) )
      && compat_unqualified lang
           ~assigned:(Typ.strip_qualifiers p1.return_type)
           ~given:(Typ.strip_qualifiers p2.return_type)
  | Fun _, Fun _ when Textual.Lang.is_c lang ->
      true
  | _ ->
      Typ.equal fun1 fun2


(* a value of a qualified type is assigned to a variable of the unqualified type and back, as in C *)
let compat lang ~assigned ~given =
  compat_unqualified lang ~assigned:(Typ.strip_qualifiers assigned)
    ~given:(Typ.strip_qualifiers given)


(** a C struct or array argument passed by value is captured as its address, with the aggregate as
    the argument type: [g(s)] with [s: S] is [g(&s)] where the formal is [S]. A struct or array copy
    is captured the same way: [store &x <- &y : S] *)
let aggregate_by_address lang ~assigned:(t1 : Typ.t) ~given:(t2 : Typ.t) =
  Textual.Lang.is_c lang
  &&
  match (t1, t2) with
  | (Struct _ | Array _), Ptr (t2, _) ->
      compat lang ~assigned:t1 ~given:t2
  | _ ->
      false


(** a C pointer cast applied to a pointer variable is captured as a load of the variable at the cast
    type: [(char* )pos] with [pos: list_node*] is [load &pos : *int<char>]. Converting one pointer
    type to another keeps its value, so a pointer cell may be read at any pointer type. *)
let load_pointer_as_pointer lang ~loaded:(t1 : Typ.t) ~given:(t2 : Typ.t) =
  Textual.Lang.is_c lang && match (t1, t2) with Ptr _, Ptr (Ptr _, _) -> true | _ -> false


(** the Java frontend declares the variable of a typed catch with the type of the procedure's result
    (jTransExn.ml), an [int] in [int f()], and reads the caught exception from it: [load &CatchVar]
    at the exception's type. So in Java a pointer may be loaded from a cell of a scalar type. *)
let load_pointer_from_scalar lang ~loaded:(t1 : Typ.t) ~given:(t2 : Typ.t) =
  Textual.Lang.equal lang Java
  &&
  match (t1, t2) with
  | Ptr _, Ptr ((Int | IntKind _ | Float | FloatKind _), _) ->
      true
  | _ ->
      false


(** javac reuses a local slot for values of different types, and the Java frontend declares the
    variable with one of them: [$bcvar3: *java::lang::Object] is assigned [-1]. So in Java a scalar
    may be stored into a cell of a reference type. *)
let store_scalar_into_reference lang ~address:(t1 : Typ.t) ~stored:(t2 : Typ.t) =
  Textual.Lang.equal lang Java
  &&
  match (t1, t2) with
  | Ptr (Ptr _, _), (Int | IntKind _ | Float | FloatKind _) ->
      true
  | _ ->
      false


(* a C++ reference, written as a pointer attribute: [.lvalue_reference *T] *)
let is_cpp_reference attributes =
  List.exists attributes ~f:(fun {Attr.name} ->
      String.equal name (Attr.name Attr.ptr_lvalue_reference)
      || String.equal name (Attr.name Attr.ptr_rvalue_reference) )


(** a C++ lambda's by-value init-capture of a class, [[self = shared_from_this()]], is a variable of
    the class in the enclosing procedure, and clang reads it at a reference to its class to capture
    it: [load &self : .lvalue_reference *T] with [self: T]. So in C++ a cell of a class, at a plain
    address, may be read at a reference to that same class. Through a reference to the class, a load
    is of the class, not of a reference to it. *)
let load_class_as_reference lang ~loaded:(t1 : Typ.t) ~given:(t2 : Typ.t) =
  Textual.Lang.is_c lang
  &&
  match (t1, t2) with
  | Ptr (Struct referenced, attributes), Ptr (Struct cell, cell_attributes)
    when is_cpp_reference attributes && not (is_cpp_reference cell_attributes) ->
      TypeName.equal referenced cell
  | _ ->
      false


let rec is_closure_class (typ : Typ.t) =
  match typ with
  | Struct {name= {value}} ->
      Procname.is_lambda_name value
  | Qualified (typ, _) ->
      is_closure_class typ
  | _ ->
      false


(** The clang frontend replaces a call that copies or moves a C++ closure, and a call that builds a
    [std::function] from one, by a load of the closure and a store of it, each typed with the type
    of the argument it replaces (CppLambdaCalls.swap_copy_ctor_lambda_calls). That is the type of
    the address, not of the value at it: [std::function<void()> f = lambda] is
    [n = load &tmp : lambda; store &f <- n : *std::function<void()>], and [f_(std::move(g))] in a
    constructor is [n = load g : *lambda; store &this->f_ <- n : *lambda], or
    [n = load g : *.constant lambda] when [g] is a const reference. So in C++ a closure, or a
    reference to one, is loaded from and stored to an address of the type the load or store is
    given. *)
let load_closure_at_address_type lang ~loaded:(t1 : Typ.t) ~given:(t2 : Typ.t) =
  Textual.Lang.is_c lang
  && (match t1 with Ptr (closure, _) -> is_closure_class closure | _ -> false)
  && compat lang ~assigned:t1 ~given:t2


let is_closure_value (typ : Typ.t) =
  match typ with Ptr (closure, _) -> is_closure_class closure | typ -> is_closure_class typ


let check_load_address lang typ given =
  compat lang ~assigned:(Typ.mk_ptr typ) ~given
  || load_pointer_as_pointer lang ~loaded:typ ~given
  || load_pointer_from_scalar lang ~loaded:typ ~given
  || load_class_as_reference lang ~loaded:typ ~given
  || load_closure_at_address_type lang ~loaded:typ ~given


(** clang gives a sizeof the type it measures as its own type, and SIL keeps that type where the
    sizeof is passed or stored: [malloc(sizeof(S))] passes an [S] and [n = sizeof(buf)] stores a
    [char[40]]. A declaration made from a call site copies it. So in C a [__sil_sizeof] value is
    accepted where a value of any type is expected. *)
let is_sizeof lang (exp : Exp.t) =
  Textual.Lang.is_c lang
  && match exp with Call {proc} -> ProcDecl.is_sizeof_builtin proc | _ -> false


let sizeof_value lang exp ~(given : Typ.t) =
  is_sizeof lang exp && match given with IntKind ULong -> true | _ -> false


let is_ptr typ = match typ with Typ.Ptr _ -> true | Typ.Void -> true | _ -> false

let is_ptr_struct lang typ =
  match typ with
  | Typ.Ptr (Struct _, _) | Typ.Void ->
      true
  | Typ.Ptr (Void, _) when Textual.Lang.is_c lang || Textual.Lang.is_swift lang ->
      true
  | Typ.Float when Textual.Lang.is_swift lang ->
      true
  | _ ->
      false


let is_int lang typ =
  match typ with
  | Typ.Int | Typ.IntKind _ ->
      true
  | Typ.Ptr _ when Textual.Lang.is_c lang || Textual.Lang.is_swift lang ->
      true
  | _ ->
      false


let sub_int lang = function ty -> compat lang ~assigned:Int ~given:ty

(** for type errors *)
type expected_kind =
  | Ptr
  | PtrArray
  | PtrStruct
  | Typ
  | IntLiteral
  | StrLiteral
  | SubTypeOf of Typ.t
  | SuperTypeOf of Typ.t

let pp_expected_kind fmt expected =
  match expected with
  | Ptr ->
      F.fprintf fmt "a pointer type"
  | PtrArray ->
      F.fprintf fmt "a pointer of array type"
  | PtrStruct ->
      F.fprintf fmt "a pointer of struct type"
  | Typ ->
      F.fprintf fmt "the type of all types"
  | SubTypeOf typ ->
      F.fprintf fmt "a subtype of %a" Typ.pp typ
  | SuperTypeOf typ ->
      F.fprintf fmt "a supertype of %a" Typ.pp typ
  | IntLiteral ->
      F.pp_print_string fmt "an integer literal"
  | StrLiteral ->
      F.pp_print_string fmt "a string literal"


type error =
  | TypeMismatch of {exp: Exp.t; typ: Typ.t; expected: expected_kind; loc: Location.t}
  | WrongNumberBuiltinArgs of
      { proc: QualifiedProcName.t
      ; expected: int
      ; at_least: bool (* is the number of expected arguments a lower bound *)
      ; given: int
      ; loc: Location.t }
  | IdentAssignedTwice of {id: Ident.t; typ1: Typ.t; typ2: Typ.t; loc1: Location.t; loc2: Location.t}
  | IdentReadBeforeWrite of {id: Ident.t; loc: Location.t}
  | BranchesWithDifferentTypes of {typ1: Typ.t; typ2: Typ.t; loc: Location.t}
  | VarTypeNotDeclared of {var: VarName.t; loc: Location.t}
  | MissingDeclaration of {procsig: ProcSig.t; loc: Location.t}
  | ArityMismatch of {length1: int; length2: int; loc: Location.t}

let error_loc = function
  | TypeMismatch {loc; _} ->
      loc
  | WrongNumberBuiltinArgs {loc; _} ->
      loc
  | IdentAssignedTwice {loc1; _} ->
      loc1
  | IdentReadBeforeWrite {loc; _} ->
      loc
  | BranchesWithDifferentTypes {loc} ->
      loc
  | VarTypeNotDeclared {loc; _} ->
      loc
  | MissingDeclaration {loc} ->
      loc
  | ArityMismatch {loc} ->
      loc


let pp_error fmt error =
  match error with
  | TypeMismatch {exp; typ; expected; _} ->
      F.fprintf fmt "expression %a has type %a, while %a was expected" Exp.pp exp Typ.pp typ
        pp_expected_kind expected
  | WrongNumberBuiltinArgs {proc; expected; at_least; given; _} ->
      F.fprintf fmt "builtin %a is called with %d arguments while it expects %s%d"
        QualifiedProcName.pp proc given
        (if at_least then "at least " else "")
        expected
  | IdentAssignedTwice {id; typ1; typ2; loc2; _} ->
      F.fprintf fmt
        "ident %a is assigned (with type %a), but it has already been assigned at %a (with type %a)"
        Ident.pp id Typ.pp typ1 Location.pp_line loc2 Typ.pp typ2
  | BranchesWithDifferentTypes {typ1; typ2; loc} ->
      F.fprintf fmt
        "branch at location %a is given the type %a, but the other branch is given a different \
         type %a"
        Location.pp loc Typ.pp typ1 Typ.pp typ2
  | IdentReadBeforeWrite {id; _} ->
      F.fprintf fmt "ident %a is read before being written" Ident.pp id
  | VarTypeNotDeclared {var; _} ->
      F.fprintf fmt "variable %a has not been declared" VarName.pp var
  | MissingDeclaration {procsig} ->
      let proc = ProcSig.to_qualified_procname procsig in
      F.fprintf fmt "procname %a %tshould be user-declared or a builtin" QualifiedProcName.pp proc
        (fun fmt ->
          ProcSig.arity procsig |> Option.iter ~f:(fun n -> F.fprintf fmt "with arity %d " n) )
  | ArityMismatch {length1; length2; loc} ->
      F.fprintf fmt "iter2 was run on lists of different lengths at %a: %d vs %d" Location.pp loc
        length1 length2


let rec loc_of_exp exp =
  match (exp : Exp.t) with
  | Apply {closure} ->
      loc_of_exp closure
  | Var _ ->
      None
  | Lvar varname ->
      Some (VarName.location varname)
  | Load {exp} | Field {exp} ->
      loc_of_exp exp
  | Index (exp, _) ->
      loc_of_exp exp
  | Const _ ->
      None
  | If {cond} ->
      loc_of_bexp cond
  | Call {proc} ->
      Some proc.name.loc
  | Closure {proc} ->
      Some proc.name.loc
  | Typ _ ->
      None


and loc_of_bexp bexp =
  match (bexp : BoolExp.t) with
  | Exp exp ->
      loc_of_exp exp
  | Not bexp ->
      loc_of_bexp bexp
  | And (bexp1, _) | Or (bexp1, _) ->
      loc_of_bexp bexp1


let mk_type_mismatch_error expected loc exp typ : error =
  let loc = loc_of_exp exp |> Option.value ~default:loc in
  TypeMismatch {exp; typ; expected; loc}


let mk_missing_declaration_error procsig : error =
  let proc = ProcSig.to_qualified_procname procsig in
  let name = QualifiedProcName.name proc in
  let {ProcName.loc} = name in
  MissingDeclaration {procsig; loc}


(** state + error monad *)
type state =
  { decls: TextualDecls.t  (** read only *)
  ; pdesc: ProcDesc.t  (** read only *)
  ; loc: Location.t  (** the current location of the instruction being type checked *)
  ; idents: (Typ.t * Location.t) Ident.Map.t
        (** the type of each ident seen so far, together with the location were the ident was
            assigned *)
  ; assigned_at_least_twice: (Typ.t * Location.t) list Ident.Map.t
        (** idents with at least two distinct assignments *)
  ; vars: Typ.t VarName.Map.t  (** the type of each variable seen so far *)
  ; nodes_from_label: Node.t NodeName.Map.t
  ; typechecked_nodes: Node.t NodeName.Map.t
        (** to keep track of nodes that have been typecked during the typechecking dfs, together
            with the updated node (with all type holes filled) *)
  ; dfs_stack: NodeName.t List.t
  ; errors: error list
        (** we accumulate as many type errors as possible instead of stopping at the first seen *)
  }

type 'a result = Value of 'a | Abort

type 'a monad = state -> 'a result * state

let abort : 'a monad = fun state -> (Abort, state)

let ret (a : 'a) : 'a monad = fun state -> (Value a, state)

let bind (x : 'a monad) (f : 'a -> 'b monad) : 'b monad =
 fun state -> match x state with Value a, state -> f a state | Abort, state -> (Abort, state)


let ( let* ) a f = bind a f

let map (x : 'a monad) (f : 'a -> 'b) : 'b monad =
  let* a = x in
  ret (f a)


let ( let+ ) a f = map a f

let catch ~(with_ : 'a) (x : 'a monad) : 'a monad =
 fun state -> match x state with Abort, state -> (Value with_, state) | res -> res


let option_value_map (o : 'a option) ~(none : 'b monad) ~(some : 'a -> 'b monad) : 'b monad =
 fun state -> Option.value_map o ~default:(none state) ~f:(fun a -> some a state)


let option_iter (o : 'a option) ~(f : 'a -> unit monad) : unit monad =
  option_value_map o ~none:(ret ()) ~some:f


(** state accessors *)

(** add an error and continue normally *)
let add_error e : unit monad = fun state -> (Value (), {state with errors= e :: state.errors})

let get_decls : TextualDecls.t monad = fun state -> (Value state.decls, state)

let get_location : Location.t monad = fun state -> (Value state.loc, state)

let set_location loc : unit monad = fun state -> (Value (), {state with loc})

let get_result_type : Typ.t monad = fun state -> (Value state.pdesc.procdecl.result_type.typ, state)

let get_lang : Lang.t monad = fun state -> (Value (TextualDecls.lang state.decls), state)

let rec fold (l : 'a list) ~(init : 'acc) ~(f : 'acc -> 'a -> 'acc monad) : 'acc monad =
 fun astate ->
  match l with
  | [] ->
      ret init astate
  | x :: xs ->
      bind (f init x) (fun init -> (fold [@tailcall]) xs ~init ~f) astate


let iter (l : 'a list) ~(f : 'a -> unit monad) : unit monad = fold l ~init:() ~f:(fun () a -> f a)

let mapM (l : 'a list) ~(f : 'a -> 'b monad) : 'b list monad =
  let+ rev_res =
    fold l ~init:[] ~f:(fun l a ->
        let+ b = f a in
        b :: l )
  in
  List.rev rev_res


let fold2 loc (l1 : 'a list) (l2 : 'b list) ~(init : 'acc monad)
    ~(f : 'acc -> 'a -> 'b -> 'acc monad) : 'acc monad =
  match
    List.fold2 l1 l2 ~init ~f:(fun monad a b ->
        let* acc = monad in
        f acc a b )
  with
  | Ok res ->
      res
  | Unequal_lengths ->
      let length1 = List.length l1 in
      let length2 = List.length l2 in
      let* () = add_error (ArityMismatch {length1; length2; loc}) in
      abort


let mapM2 loc (l1 : 'a list) (l2 : 'b list) ~(f : 'a -> 'b -> 'c monad) =
  let+ rev_res =
    fold2 loc l1 l2 ~init:(ret []) ~f:(fun l a b ->
        let+ c = f a b in
        c :: l )
  in
  List.rev rev_res


let typeof_ident id : (Typ.t * Location.t) monad =
 fun state ->
  let optional_typ_and_loc = Ident.Map.find_opt id state.idents in
  option_value_map optional_typ_and_loc state
    ~none:
      (let* loc = get_location in
       let* () = add_error (IdentReadBeforeWrite {id; loc}) in
       abort )
    ~some:ret


let typeof_var var : Typ.t monad =
 fun state ->
  let optional_typ = VarName.Map.find_opt var state.vars in
  option_value_map optional_typ state
    ~none:
      (let loc = VarName.location var in
       let* () = add_error (VarTypeNotDeclared {var; loc}) in
       abort )
    ~some:ret


let check_branches_same_typ loc typ1 typ2 : unit monad =
  if Typ.equal typ1 typ2 then ret () else add_error (BranchesWithDifferentTypes {loc; typ1; typ2})


let typeof_field field : Typ.t monad =
 fun state ->
  match TextualDecls.get_fielddecl state.decls field with
  | None when TypeName.equal field.enclosing_class TypeName.wildcard ->
      ret Typ.Void state
  | None ->
      (* such an error should have been caught in TextualVerification *)
      L.die InternalError "Textual type verification: field %a is unknown" pp_qualified_fieldname
        field
  | Some f ->
      ret f.typ state


let set_ident_type id typ : unit monad =
 fun ({assigned_at_least_twice} as state) ->
  (* a discarded load names no value *)
  if Ident.is_discarded id then (Value (), state)
  else
    let typ = Typ.strip_qualifiers typ in
    let otyp = Ident.Map.find_opt id state.idents in
    match otyp with
    | None ->
        (Value (), {state with idents= Ident.Map.add id (typ, state.loc) state.idents})
    | Some (typ0, loc0) ->
        let loc = state.loc in
        let assigned_at_least_twice =
          Ident.Map.update id
            (function None -> Some [(typ0, loc0); (typ, loc)] | Some l -> Some ((typ, loc) :: l))
            assigned_at_least_twice
        in
        (Abort, {state with assigned_at_least_twice})


(* the type an ident was given, if it was, without reporting it as read *)
let peek_ident_type id : Typ.t option monad =
 fun state -> (Value (Ident.Map.find_opt id state.idents |> Option.map ~f:fst), state)


let dfs_push (label : NodeName.t) : unit monad =
 fun state -> (Value (), {state with dfs_stack= label :: state.dfs_stack})


let dfs_pop : NodeName.t option monad =
 fun state ->
  match state.dfs_stack with
  | [] ->
      (Value None, state)
  | label :: stack ->
      ret (Some label) {state with dfs_stack= stack}


let mark_node_as_typechecked (node : Node.t) : unit monad =
 fun state ->
  ( Value ()
  , {state with typechecked_nodes= NodeName.Map.add node.label node state.typechecked_nodes} )


let has_node_been_typechecked (node : Node.t) : bool monad =
 fun state -> (Value (NodeName.Map.mem node.label state.typechecked_nodes), state)


let get_node (label : NodeName.t) : Node.t monad =
 (* should never fail because labels have been verified in TextualVerification *)
 fun state ->
  (Value (NodeName.Map.find label state.nodes_from_label), state)


let typeof_const lang (const : Const.t) : Typ.t =
  match const with
  | Int _ ->
      Int
  | Null ->
      Null
  | Str _ when Textual.Lang.is_c lang ->
      (* a C string literal is an array of [char]: it decays to a [char*] and is passed by address
         for a [char[]] formal *)
      Ptr (Array (IntKind Char, None), [])
  | Str _ ->
      Ptr (Struct TypeName.sil_string, [])
  | Float _ ->
      Float


let typeof_binop op args procsig =
  match (op : Binop.t) with
  | PlusPI | MinusPI -> (
    match args with
    | [(_, typ1); (_, _typ2)] ->
        ret (typ1, Some [typ1; Typ.Int], TextualDecls.NotVariadic, procsig, args)
    | _ ->
        abort )
  | _ ->
      ret (Typ.Int, Some [Typ.Int; Typ.Int], TextualDecls.NotVariadic, procsig, args)


let typeof_reserved_proc procsig typed_args =
  let proc = ProcSig.to_qualified_procname procsig in
  match ProcDecl.to_binop proc with
  | Some op ->
      typeof_binop op typed_args procsig
  | None ->
      if ProcDecl.to_unop proc |> Option.is_some then
        ret (Typ.Int, Some [Typ.Int], TextualDecls.NotVariadic, procsig, typed_args)
      else
        let* () = add_error (mk_missing_declaration_error procsig) in
        abort


let typeof_generics = Typ.mk_ptr (Typ.Struct TypeName.hack_generics)

let count_generics_args args : int monad =
  fold args ~init:0 ~f:(fun count exp ->
      match exp with
      | Exp.Var id ->
          let+ typ, _ = typeof_ident id in
          if Typ.equal typ typeof_generics then 1 + count else count
      | _ ->
          ret count )


(* The result type of a C arithmetic builtin ([__sil_plusa_int], [__sil_lt], [__sil_neg], ...) from
   its operator and the types of its arguments. In C these names are builtins, whose arguments are
   not checked: only the result gets a type here. Where the operator and arguments do not tell, as
   an addition without an integer kind on a pointer, the result stays [Void], as before. *)
let typeof_c_arithmetic proc arg_types =
  let arithmetic_of typs =
    let typs = List.map typs ~f:as_int_or_float in
    if List.exists typs ~f:(Typ.equal Float) then Typ.Float
    else if (not (List.is_empty typs)) && List.for_all typs ~f:(Typ.equal Int) then Typ.Int
    else Typ.Void
  in
  match ProcDecl.to_binop proc with
  | Some (PlusPI | MinusPI) ->
      List.hd arg_types
  | Some
      ( PlusA (Some _)
      | MinusA (Some _)
      | Mult (Some _)
      | MinusPP
      | DivI
      | Mod
      | Shiftlt
      | Shiftrt
      | Lt
      | Gt
      | Le
      | Ge
      | Eq
      | Ne
      | BAnd
      | BXor
      | BOr
      | LAnd
      | LOr ) ->
      Some Typ.Int
  | Some DivF ->
      Some Typ.Float
  | Some (PlusA None | MinusA None | Mult None) ->
      Some (arithmetic_of arg_types)
  | None -> (
    match ProcDecl.to_unop proc with
    | Some (BNot | LNot) ->
        Some Typ.Int
    | Some Neg ->
        Some (arithmetic_of arg_types)
    | None ->
        None )


(* In C an arithmetic value converts implicitly to the type it is stored, passed or returned as, and
   SIL writes no conversion: [*&f := i + 1] with [f: float], or [memcpy(a, b, -1)] against a formal
   that a first call typed with a sizeof. So a C arithmetic builtin is accepted wherever a value is
   stored, passed or returned, as it was when its result was typed void; its result type still counts
   where an integer is required, as an index. *)
let is_c_arithmetic_call lang (exp : Exp.t) =
  Textual.Lang.is_c lang
  &&
  match exp with
  | Call {proc} ->
      Option.is_some (ProcDecl.to_binop proc) || Option.is_some (ProcDecl.to_unop proc)
  | _ ->
      false


(* Typed [*String] before, a string literal was accepted where any pointer to a struct is expected,
   and SIL accepts it there. C++ overloads come back under one name, declared with the formals of one
   of them: [basic_string::assign(&s, "string")] is checked against [assign(const basic_string&)]. So
   in C a literal is still accepted where a pointer to a struct is expected. *)
let is_c_string_literal_for_struct lang ~(assigned : Typ.t) (exp : Exp.t) =
  Textual.Lang.is_c lang
  && (match exp with Const (Str _) -> true | _ -> false)
  && match assigned with Ptr (Struct _, _) -> true | _ -> false


(** C++ passes a class by value as a reference to a copy: the formal is a [.by_value] reference to
    the class, and a call passes the address of the copy. A value of the class itself, which a
    builtin returns or a conditional expression yields, is passed as it is:
    [l = __infer_initializer_list(&a); size(l)] with
    [size(l: .by_value .lvalue_reference *std::initializer_list<int>)]. SIL passes that value where
    the formal is the reference. *)
let class_value_for_by_value_formal lang ~(formal : Typ.annotated) ~(given : Typ.t) =
  Textual.Lang.is_c lang
  && List.exists formal.attributes ~f:Attr.is_by_value
  &&
  match (formal.typ, given) with
  | Ptr ((Struct _ as class_typ), _), Struct _ ->
      compat lang ~assigned:class_typ ~given
  | _ ->
      false


(* clang translates an empty initializer of an array, [static int a[] = {};], as the zero
   initialization of a primitive type (cTrans.ml initListExpr_trans_aux): the integer [0] stored at
   the array type, [store &a <- 0:int[0]]. Textual reads it back as that same store, so in C the
   literal [0] is accepted where an array is stored; any other value is not. *)
let is_c_zero_for_array lang ~(assigned : Typ.t) (exp : Exp.t) =
  Textual.Lang.is_c lang
  && (match exp with Const (Int z) -> Z.equal z Z.zero | _ -> false)
  && match assigned with Array _ -> true | _ -> false


let skip_type_verification lang proc =
  QualifiedProcName.contains_wildcard proc
  || QualifiedProcName.is_python_builtin proc
  || QualifiedProcName.is_llvm_builtin proc
  || QualifiedProcName.is_cross_lang proc
  || ProcDecl.is_builtin proc lang


(* Since procname can be both defined and declared in a file we should account for unknown formals in declarations. *)
let rec typeof_procname (procsig : ProcSig.t) args nb_generics state =
  let nb_args = List.length args in
  (* first attempt where the arity takes into account the generics args *)
  match TextualDecls.get_procdecl state.decls procsig nb_args with
  | Some (variadic_status, generics_status, procdecl) -> (
      let formals_types = procdecl.formals_types in
      match generics_status with
      | NotReified when nb_generics > 0 ->
          (* we found an implementation but we should not have used this arity *)
          let procsig = ProcSig.decr_arity procsig nb_generics in
          (* we expect the generics arguments to be the last ones *)
          let args = List.take args (nb_args - nb_generics) in
          (* second and last attempt where the arity does not take into account the generics args *)
          typeof_procname procsig args 0 state
      | _ ->
          ret (procdecl.result_type.typ, formals_types, variadic_status, procsig, args) state )
  | None
    when ProcSig.to_qualified_procname procsig
         |> skip_type_verification (TextualDecls.lang state.decls) ->
      let result_type =
        if Textual.Lang.is_c (TextualDecls.lang state.decls) then
          typeof_c_arithmetic (ProcSig.to_qualified_procname procsig) (List.map args ~f:snd)
          |> Option.value ~default:Typ.Void
        else Typ.Void
      in
      ret (result_type, None, TextualDecls.NotVariadic, procsig, args) state
  | None when nb_generics > 0 ->
      (* second and last attempt where the arity does not take into account the generics args *)
      let procsig = ProcSig.decr_arity procsig nb_generics in
      (* we expect the generics arguments to be the last ones *)
      let args = List.take args (nb_args - nb_generics) in
      typeof_procname procsig args 0 state
  | None ->
      (let+ result_type, formals_types, variadic_status, procsig, args =
         typeof_reserved_proc procsig args
       in
       ( result_type
       , Option.map formals_types ~f:(List.map ~f:Typ.mk_without_attributes)
       , variadic_status
       , procsig
       , args ) )
        state


(* In all the typecheck/typeof function below, when typechecking/type-computation succeeds
   we return a copy of the argument but with all type holes filled *)
let rec typecheck_exp exp ~check ~expected ~loc : Exp.t monad =
  catch
    (let* exp, typ = typeof_exp exp in
     if check typ then ret exp
     else
       let+ () = add_error (mk_type_mismatch_error expected loc exp typ) in
       exp )
    ~with_:exp


and get_typeof_array_content exp : (Exp.t * Typ.t) monad =
  let* lang = get_lang in
  let* exp, typ = typeof_exp exp in
  match (typ : Typ.t) with
  | Ptr (Array (content_typ, _), _) ->
      ret (exp, Typ.mk_ptr content_typ)
  | Ptr (content_typ, _) when Textual.Lang.is_c lang ->
      (* in C, [p[i]] indexes through any pointer value, as SIL [Lindex] does: the element has the
         pointee type, and a local SIL types as [void] (a clang vector) has [void] elements *)
      ret (exp, Typ.mk_ptr content_typ)
  | _ ->
      let* loc = get_location in
      let* () = add_error (mk_type_mismatch_error PtrArray loc exp typ) in
      abort


and get_typeof_ptr_content exp : (Exp.t * Typ.t) monad =
  let* exp, typ = typeof_exp exp in
  match (typ : Typ.t) with Ptr (typ, _) -> ret (exp, typ) | _ -> abort


(* the type of [exp] without its qualifiers, which do not change what it is compatible with *)
and typeof_exp (exp : Exp.t) : (Exp.t * Typ.t) monad =
  let+ exp, typ = typeof_qualified_exp exp in
  (exp, Typ.strip_qualifiers typ)


and typeof_qualified_exp (exp : Exp.t) : (Exp.t * Typ.t) monad =
  let* lang = get_lang in
  match exp with
  | Var id ->
      let+ typ, _ = typeof_ident id in
      (exp, typ)
  | Load {exp; typ} ->
      let* loc = get_location in
      option_value_map typ
        ~some:(fun typ ->
          let+ exp =
            typecheck_exp exp ~check:(check_load_address lang typ)
              ~expected:(SubTypeOf (Typ.mk_ptr typ))
              ~loc
          in
          (Exp.Load {exp; typ= Some typ}, typ) )
        ~none:
          (let+ exp, typ = get_typeof_ptr_content exp in
           (Exp.Load {exp; typ= Some typ}, typ) )
  | Lvar varname ->
      let+ typ = typeof_var varname in
      (exp, Typ.mk_ptr typ)
  | Field {exp; field} ->
      let* loc = get_location in
      let* exp =
        match exp with
        | Const (Int _ | Null) when Textual.Lang.is_c lang ->
            (* a constant address, as clang captures [((struct S* )0)->f] and the offsetof idiom
               [&((struct S* )0)->f], [0] or the null pointer constant: the field's struct is the
               pointee *)
            ret exp
        | _ ->
            typecheck_exp exp ~check:(is_ptr_struct lang) ~expected:PtrStruct ~loc
      in
      (* remark: we could check if field is declared in the type of exp, but this may be too
         strong for some weakly typed frontend langages *)
      let+ field_typ = typeof_field field in
      (Exp.Field {exp; field}, Typ.mk_ptr field_typ)
  | Index (exp1, exp2) ->
      let* loc = get_location in
      let* exp2 = typecheck_exp exp2 ~check:(is_int lang) ~expected:(SubTypeOf Int) ~loc in
      let+ exp1, typ = get_typeof_array_content exp1 in
      (Exp.Index (exp1, exp2), typ)
  | Const const ->
      ret (exp, typeof_const lang const)
  | If {cond; then_; else_} ->
      let* loc = get_location in
      let* cond = typecheck_bool_exp loc cond in
      let* then_, type_then = typeof_exp then_ in
      let* else_, type_else = typeof_exp else_ in
      let+ () = check_branches_same_typ loc type_then type_else in
      (Exp.If {cond; then_; else_}, type_then)
  | Call {proc; args}
    when ProcDecl.is_allocate_object_builtin proc
         || QualifiedProcName.equal ProcDecl.lazy_class_initialize_builtin proc
         || ProcDecl.is_get_lazy_class_builtin proc ->
      typeof_allocate_builtin proc args
  | Call {proc; args} when ProcDecl.is_allocate_array_builtin proc ->
      typeof_allocate_array_builtin lang proc args
  | Call {proc; args} when ProcDecl.is_cast_builtin proc ->
      typeof_cast_builtin proc args
  | Call {proc; args= [Const (Str _)]} when ProcDecl.is_cfun_builtin proc ->
      (* [__sil_cfun("f")] is the address of the C function [f], the SIL constant [Cfun f] *)
      ret (exp, Typ.mk_ptr (Typ.Fun None))
  | Call {proc; args= [Typ typ; Var _]} when ProcDecl.is_unassigned_builtin proc ->
      (* [__sil_unassigned(<T>, n)] is the value of an ident that nothing assigns: it has the type
         [T], and [n] is not read *)
      ret (exp, typ)
  | Call {proc; args} when ProcDecl.is_sizeof_builtin proc ->
      typeof_sizeof_builtin lang proc args
  | Call {proc; args} when ProcDecl.is_exn_builtin proc ->
      typeof_exn_builtin proc args
  | Call {proc; args} when ProcDecl.is_class_const_builtin proc ->
      typeof_class_const_builtin proc args
  | Call {proc; args} when ProcDecl.is_instanceof_builtin proc ->
      typeof_instanceof_builtin proc args
  | Call {proc; args} when ProcDecl.is_checkcast_builtin proc ->
      typeof_checkcast_builtin proc args
  | Call {proc} when ProcDecl.is_generics_constructor_builtin proc ->
      (* TODO(T177210383): fix the type declared by hackc in order to deal with
         this case as a regular call *)
      ret (exp, typeof_generics)
  | Call ({proc; args} as call)
    when Textual.QualifiedProcName.is_python_builtin proc
         || Textual.QualifiedProcName.is_llvm_builtin proc ->
      let* lang = get_lang in
      let* loc = get_location in
      let+ args =
        mapM args ~f:(fun exp ->
            let+ exp, _typ = typeof_exp exp in
            exp )
      in
      let return_type =
        if Textual.QualifiedProcName.is_llvm_init_tuple proc then
          Typ.(mk_ptr (Struct (Textual.TypeName.mk_swift_tuple_type_name [])))
        else TextualSil.default_return_type lang loc
      in
      (Exp.Call {call with args}, return_type)
  | Call ({proc; args} as call) ->
      let* lang = get_lang in
      let procsig = Exp.call_sig proc (List.length args) lang in
      let* nb_generics = count_generics_args args in
      let* typed_args = mapM args ~f:typeof_exp in
      let* result_type, formals_types, is_variadic, procsig, args =
        typeof_procname procsig typed_args nb_generics
      in
      let* loc = get_location in
      let+ args =
        match formals_types with
        | None ->
            mapM args ~f:(fun (exp, _) -> ret exp)
        | Some formals_types ->
            let* decls = get_decls in
            let formals_types =
              match (is_variadic : TextualDecls.variadic_status) with
              | NotVariadic ->
                  if TextualDecls.is_trait_method decls procsig then
                    List.drop_last_exn formals_types
                  else formals_types
              | Variadic variadic_typ ->
                  (* we may have too much arguments, and we then complete formal_args *)
                  let n = List.length formals_types - 1 in
                  List.take formals_types n
                  @ List.init
                      (List.length args - n)
                      ~f:(fun _ -> Typ.mk_without_attributes variadic_typ)
              | CVariadic ->
                  (* C varargs: an extra argument has the type it is given *)
                  let n = List.length formals_types in
                  let pos = TextualDecls.c_vararg_position decls procsig n in
                  let extras =
                    List.sub args ~pos ~len:(List.length args - n)
                    |> List.map ~f:(fun (_, typ) -> Typ.mk_without_attributes typ)
                  in
                  List.take formals_types pos @ extras @ List.drop formals_types pos
            in
            mapM2 loc args formals_types ~f:(fun (exp, _typ) (formal : Typ.annotated) ->
                let assigned = formal.typ in
                let+ exp =
                  typecheck_exp exp
                    ~check:(fun given ->
                      compat lang ~assigned ~given
                      || aggregate_by_address lang ~assigned ~given
                      || class_value_for_by_value_formal lang ~formal ~given
                      || is_c_arithmetic_call lang exp
                      || is_c_string_literal_for_struct lang ~assigned exp
                      || sizeof_value lang exp ~given )
                    ~expected:(SubTypeOf assigned) ~loc
                in
                exp )
      in
      (* a written type stays with its argument; the arguments a Hack call loses to its generics
         have none *)
      let arg_types =
        if Int.equal (List.length args) (List.length call.args) then call.arg_types else []
      in
      (Exp.Call {call with args; arg_types}, result_type)
  | Apply {closure; args} ->
      let* closure, _ = typeof_exp closure in
      let* args_and_types = mapM args ~f:typeof_exp in
      let args = List.map ~f:fst args_and_types in
      let* loc = get_location in
      let+ lang = get_lang in
      (Exp.Apply {closure; args}, TextualSil.default_return_type lang loc)
  | Closure {proc; captured; params; attributes} ->
      let* captured_and_types = mapM captured ~f:typeof_exp in
      let captured = List.map ~f:fst captured_and_types in
      let* loc = get_location in
      let+ lang = get_lang in
      (Exp.Closure {proc; captured; params; attributes}, TextualSil.default_return_type lang loc)
  | Typ _ ->
      ret (exp, Typ.Struct TypeNameBridge.sil_type_of_types)


and typeof_allocate_builtin (proc : QualifiedProcName.t) args =
  match args with
  | [Exp.Typ typ] ->
      ret
        (Exp.Call {proc; args; kind= Exp.NonVirtual; attributes= []; arg_types= []}, Typ.mk_ptr typ)
  | [exp] ->
      let* loc = get_location in
      let* _, typ = typeof_exp exp in
      let* () = add_error (mk_type_mismatch_error Typ loc exp typ) in
      abort
  | _ ->
      let* loc = get_location in
      let* () =
        add_error
          (WrongNumberBuiltinArgs {proc; expected= 1; given= List.length args; at_least= false; loc})
      in
      abort


and typeof_allocate_array_builtin lang (proc : QualifiedProcName.t) args =
  match args with
  | Exp.Typ typ :: dim :: dims ->
      let* loc = get_location in
      let+ args =
        mapM (dim :: dims) ~f:(fun exp ->
            typecheck_exp exp ~check:(is_int lang) ~expected:(SubTypeOf Int) ~loc )
      in
      (Exp.call_non_virtual proc (Exp.Typ typ :: args), Typ.mk_ptr typ)
  | exp1 :: exp2 :: _ ->
      let* loc = get_location in
      let* _, typ = typeof_exp exp1 in
      let* () = add_error (mk_type_mismatch_error Typ loc exp1 typ) in
      let* _ = typecheck_exp exp2 ~check:(is_int lang) ~expected:(SubTypeOf Int) ~loc in
      abort
  | _ ->
      let* loc = get_location in
      let* () =
        add_error
          (WrongNumberBuiltinArgs {proc; expected= 2; given= List.length args; at_least= true; loc})
      in
      abort


and typeof_cast_builtin (proc : QualifiedProcName.t) args =
  match args with
  | [Exp.Typ typ; exp] ->
      let+ exp, _old_typ = typeof_exp exp in
      (Exp.call_non_virtual proc [Exp.Typ typ; exp], typ)
  | [exp; _] ->
      let* loc = get_location in
      let* _, typ = typeof_exp exp in
      let* () = add_error (mk_type_mismatch_error Typ loc exp typ) in
      abort
  | _ ->
      let* loc = get_location in
      let* () =
        add_error
          (WrongNumberBuiltinArgs {proc; expected= 2; given= List.length args; at_least= false; loc})
      in
      abort


(* [__sil_sizeof(<T>[, nbytes[, dynamic_length]])] is the SIL [Sizeof] of a C type: [nbytes] is an
   integer, or [null] when only a dynamic length is given, and the dynamic length is an integer *)
and typeof_sizeof_builtin lang (proc : QualifiedProcName.t) args =
  let* loc = get_location in
  let mismatch expected exp =
    let* _, typ = typeof_exp exp in
    let* () = add_error (mk_type_mismatch_error expected loc exp typ) in
    abort
  in
  let+ args =
    match args with
    | [Exp.Typ _] | [Exp.Typ _; Exp.Const (Const.Int _)] ->
        ret args
    | [(Exp.Typ _ as typ); (Exp.Const (Const.Int _ | Const.Null) as nbytes); length] ->
        let+ length = typecheck_exp length ~check:(is_int lang) ~expected:(SubTypeOf Int) ~loc in
        [typ; nbytes; length]
    | [Exp.Typ _; nbytes] | [Exp.Typ _; nbytes; _] ->
        mismatch IntLiteral nbytes
    | [] | Exp.Typ _ :: _ ->
        let* () =
          add_error
            (WrongNumberBuiltinArgs {proc; expected= 1; given= List.length args; at_least= true; loc}
            )
        in
        abort
    | exp :: _ ->
        mismatch Typ exp
  in
  (Exp.call_non_virtual proc args, Typ.IntKind ULong)


and typeof_instanceof_builtin (proc : QualifiedProcName.t) args =
  match args with
  | [exp1; (Exp.Typ _ as exp2)] ->
      let+ exp1, _ = typeof_exp exp1 in
      (Exp.call_non_virtual proc [exp1; exp2], Typ.Int)
  (* hack to temporarily let instanceof take 2 or 3 arguments last should be int by the way *)
  | [exp1; (Exp.Typ _ as exp2); exp3] ->
      let* exp1, _ = typeof_exp exp1 in
      let+ exp3, _ = typeof_exp exp3 in
      (Exp.call_non_virtual proc [exp1; exp2; exp3], Typ.Int)
  | [_; exp] ->
      let* loc = get_location in
      let* _, typ = typeof_exp exp in
      let* () = add_error (mk_type_mismatch_error Typ loc exp typ) in
      abort
  | _ ->
      let* loc = get_location in
      let* () =
        add_error
          (WrongNumberBuiltinArgs {proc; expected= 2; given= List.length args; at_least= false; loc})
      in
      abort


(* [__sil_checkcast(e, <T>)] is [e] checked to be a [T]: its value has type [*T] *)
and typeof_checkcast_builtin (proc : QualifiedProcName.t) args =
  match args with
  | [exp1; (Exp.Typ typ as exp2)] ->
      let+ exp1, _ = typeof_exp exp1 in
      (Exp.call_non_virtual proc [exp1; exp2], Typ.mk_ptr typ)
  | [_; exp] ->
      let* loc = get_location in
      let* _, typ = typeof_exp exp in
      let* () = add_error (mk_type_mismatch_error Typ loc exp typ) in
      abort
  | _ ->
      let* loc = get_location in
      let* () =
        add_error
          (WrongNumberBuiltinArgs {proc; expected= 2; given= List.length args; at_least= false; loc})
      in
      abort


(* [__sil_exn(e)] is the exception [e] a Java [throw] stores into the return variable, whatever the
   type of that variable: it is typed [void], which is compatible with every type *)
and typeof_exn_builtin (proc : QualifiedProcName.t) args =
  match args with
  | [exp] ->
      let+ exp, _ = typeof_exp exp in
      (Exp.call_non_virtual proc [exp], Typ.Void)
  | _ ->
      let* loc = get_location in
      let* () =
        add_error
          (WrongNumberBuiltinArgs {proc; expected= 1; given= List.length args; at_least= false; loc})
      in
      abort


(* [__sil_class("C")] is the [java.lang.Class] object of the class [C], a SIL class constant *)
and typeof_class_const_builtin (proc : QualifiedProcName.t) args =
  match args with
  | [(Exp.Const (Str _) as name)] ->
      ret
        ( Exp.call_non_virtual proc [name]
        , Typ.mk_ptr (Typ.Struct (TypeName.of_string "java.lang.Class")) )
  | [exp] ->
      let* exp, typ = typeof_exp exp in
      let* loc = get_location in
      let* () = add_error (TypeMismatch {exp; typ; expected= StrLiteral; loc}) in
      abort
  | _ ->
      let* loc = get_location in
      let* () =
        add_error
          (WrongNumberBuiltinArgs {proc; expected= 1; given= List.length args; at_least= false; loc})
      in
      abort


and typecheck_bool_exp loc (bexp : BoolExp.t) : BoolExp.t monad =
  let* lang = get_lang in
  match bexp with
  | Exp exp ->
      let+ exp = typecheck_exp exp ~check:(sub_int lang) ~expected:(SubTypeOf Int) ~loc in
      BoolExp.Exp exp
  | Not bexp ->
      let+ bexp = typecheck_bool_exp loc bexp in
      BoolExp.Not bexp
  | And (bexp1, bexp2) ->
      let* bexp1 = typecheck_bool_exp loc bexp1 in
      let+ bexp2 = typecheck_bool_exp loc bexp2 in
      BoolExp.And (bexp1, bexp2)
  | Or (bexp1, bexp2) ->
      let* bexp1 = typecheck_bool_exp loc bexp1 in
      let+ bexp2 = typecheck_bool_exp loc bexp2 in
      BoolExp.Or (bexp1, bexp2)


let typecheck_instr (instr : Instr.t) : Instr.t monad =
  let* lang = get_lang in
  match instr with
  | Load {id; exp; typ; loc} ->
      let* () = set_location loc in
      option_value_map typ
        ~some:(fun typ ->
          let* exp =
            typecheck_exp exp ~check:(check_load_address lang typ)
              ~expected:(SubTypeOf (Typ.mk_ptr typ))
              ~loc
          in
          let+ () = set_ident_type id typ in
          Instr.Load {id; exp; typ= Some typ; loc} )
        ~none:
          (let* exp, typ = get_typeof_ptr_content exp in
           let+ () = set_ident_type id typ in
           Instr.Load {id; exp; typ= Some typ; loc} )
  | Store {exp1; typ; exp2; loc} ->
      let* () = set_location loc in
      option_value_map typ
        ~some:(fun qualified_typ ->
          let typ = Typ.strip_qualifiers qualified_typ in
          (* a closure stored at the type of its destination's address (load_closure_at_address_type) *)
          let* closure_store =
            match (exp2, typ) with
            | Var id, Ptr _ when Textual.Lang.is_c lang ->
                let+ stored = peek_ident_type id in
                Option.exists stored ~f:is_closure_value
            | _ ->
                ret false
          in
          let* exp2 =
            typecheck_exp exp2
              ~check:(fun given ->
                compat lang ~assigned:typ ~given
                || aggregate_by_address lang ~assigned:typ ~given
                || closure_store || is_c_arithmetic_call lang exp2
                || is_c_string_literal_for_struct lang ~assigned:typ exp2
                || is_c_zero_for_array lang ~assigned:typ exp2
                || sizeof_value lang exp2 ~given )
              ~expected:(SubTypeOf typ) ~loc
          in
          (* the cell holds the integer a sizeof evaluates to, not the type it measures *)
          let cell_typ = if is_sizeof lang exp2 then Typ.IntKind ULong else typ in
          let+ exp1 =
            typecheck_exp exp1
              ~check:(fun assigned ->
                compat lang ~assigned ~given:(Typ.mk_ptr cell_typ)
                || (closure_store && compat lang ~assigned ~given:typ)
                || store_scalar_into_reference lang ~address:assigned ~stored:cell_typ )
              ~expected:(SuperTypeOf (Typ.mk_ptr cell_typ))
              ~loc
          in
          Instr.Store {exp1; typ= Some qualified_typ; exp2; loc} )
        ~none:
          (let* exp2, typ = typeof_exp exp2 in
           let+ exp1 =
             typecheck_exp exp1
               ~check:(fun assigned -> compat lang ~assigned ~given:(Typ.mk_ptr typ))
               ~expected:(SuperTypeOf (Typ.mk_ptr typ))
               ~loc
           in
           Instr.Store {exp1; typ= Some typ; exp2; loc} )
  | Prune {exp; attributes; loc} ->
      let* () = set_location loc in
      let+ exp = typecheck_exp exp ~check:(sub_int lang) ~expected:(SubTypeOf Int) ~loc in
      Instr.Prune {exp; attributes; loc}
  | Let {id; exp; loc} ->
      let* () = set_location loc in
      let* exp, typ = typeof_exp exp in
      let+ () = option_iter id ~f:(fun id -> set_ident_type id typ) in
      Instr.Let {id; exp; loc}


let typecheck_node_call loc ({label; ssa_args} : Terminator.node_call) : Terminator.node_call monad
    =
  let* lang = get_lang in
  let* node = get_node label in
  let+ ssa_args =
    mapM2 loc ssa_args node.Node.ssa_parameters ~f:(fun exp (_, assigned) ->
        typecheck_exp exp
          ~check:(fun given -> compat lang ~assigned ~given)
          ~expected:(SubTypeOf assigned) ~loc )
  in
  {Terminator.label; ssa_args}


let rec typecheck_terminator loc (term : Terminator.t) : Terminator.t monad =
  let* lang = get_lang in
  let* () = set_location loc in
  match term with
  | If {bexp; then_; else_} ->
      let* bexp = typecheck_bool_exp loc bexp in
      let* then_ = typecheck_terminator loc then_ in
      let+ else_ = typecheck_terminator loc else_ in
      Terminator.If {bexp; then_; else_}
  | Ret exp ->
      let* result_typ = get_result_type in
      let+ exp =
        typecheck_exp exp
          ~check:(fun given ->
            compat lang ~assigned:result_typ ~given
            || is_c_arithmetic_call lang exp
            || is_c_string_literal_for_struct lang ~assigned:result_typ exp )
          ~expected:(SubTypeOf result_typ) ~loc
      in
      Terminator.Ret exp
  | Jump node_calls ->
      let+ node_calls = mapM node_calls ~f:(typecheck_node_call loc) in
      Terminator.Jump node_calls
  | Throw exp ->
      let+ exp = typecheck_exp exp ~check:is_ptr ~expected:Ptr ~loc in
      Terminator.Throw exp
  | Unreachable ->
      ret Terminator.Unreachable


let all_successors (node : Node.t) : NodeName.t list =
  let node_call_succ ({label} : Terminator.node_call) = label in
  let rec normal_succs (terminator : Terminator.t) =
    match terminator with
    | If {then_; else_} ->
        normal_succs then_ @ normal_succs else_
    | Ret _ | Throw _ | Unreachable ->
        []
    | Jump node_calls ->
        List.map ~f:node_call_succ node_calls
  in
  normal_succs node.last @ node.exn_succs


(* TODO: typecheck unreachable nodes too? *)

(** nodes are typechecked in dfs order to make sure every idents that are read in a node, have been
    assigned a type in a dfs predecessor *)
let rec typecheck_node (node : Node.t) : unit monad =
  let* already_typechecked = has_node_been_typechecked node in
  if already_typechecked then visit_next ()
  else
    let* lang = get_lang in
    let* () = iter node.ssa_parameters ~f:(fun (id, typ) -> set_ident_type id typ) in
    let* instrs =
      mapM node.instrs ~f:(fun instr ->
          (* For Swift: if typechecking can't infer a [typ] for a [Load]/[Store]
             that came in with [typ= None], fall back to [Some Void] so SIL
             emission doesn't later raise [TextualTransformError "to_sil should
             come after type inference"] and abandon the whole procedure.
             Other frontends already produce well-typed Load/Store, so leave
             their behaviour unchanged. *)
          let fallback : Instr.t =
            if not (Textual.Lang.is_swift lang) then instr
            else
              match (instr : Instr.t) with
              | Load {id; exp; typ= None; loc} ->
                  Instr.Load {id; exp; typ= Some Typ.Void; loc}
              | Store {exp1; typ= None; exp2; loc} ->
                  Instr.Store {exp1; typ= Some Typ.Void; exp2; loc}
              | _ ->
                  instr
          in
          catch (typecheck_instr instr) ~with_:fallback )
    in
    let* last = typecheck_terminator node.last_loc node.last in
    let node = {node with instrs; last} in
    let* () = mark_node_as_typechecked node in
    let* () = all_successors node |> iter ~f:dfs_push in
    visit_next ()


and visit_next () : unit monad =
  let* next = dfs_pop in
  match next with
  | None ->
      ret ()
  | Some next ->
      let* next_node = get_node next in
      typecheck_node next_node


let restore_ssa_transform pdesc assigned_at_least_twice =
  Ident.Map.map
    (function
      | [] ->
          L.die InternalError "assigned_at_least_twice map should never contain empty lists"
      | (typ0, _) :: l ->
          Textual.Typ.(
            if List.for_all l ~f:(fun (typ, _) -> equal typ0 typ) then typ0 else mk_ptr Void ) )
    assigned_at_least_twice
  |> TextualTransform.restore_ssa pdesc


let rec typecheck_procdesc ~restore_ssa_fuel decls globals_types (pdesc : ProcDesc.t) errors :
    ProcDesc.t * error list =
  let globals_types =
    (* in C and Java, [return] names the SIL return variable of the procedure, which is not
       declared *)
    match (TextualDecls.lang decls, pdesc.procdecl.result_type.typ) with
    | Lang.Java, result_typ ->
        (* a Java procedure stores the exception it throws into [return], also when it returns
           [void] *)
        VarName.Map.add (VarName.of_string "return") result_typ globals_types
    | _, Void ->
        globals_types
    | Lang.C, result_typ ->
        VarName.Map.add (VarName.of_string "return") result_typ globals_types
    | _ ->
        globals_types
  in
  let vars_with_params =
    match
      List.fold2 pdesc.params (ProcDesc.formals pdesc)
        ~f:(fun map vname {Typ.typ} -> VarName.Map.add vname typ map)
        ~init:globals_types
    with
    | Ok map ->
        map
    | Unequal_lengths ->
        L.die InternalError
          "Function %a should have the same number of parameter names and parameter types"
          ProcDecl.pp pdesc.procdecl
  in
  let vars_with_locals =
    List.fold pdesc.locals ~init:vars_with_params ~f:(fun map (vname, {Typ.typ}) ->
        VarName.Map.add vname typ map )
  in
  (* the variables a C++ lambda's [operator()] captures, named as in its body, and those its
     closures capture that it does not declare (an init-capture) *)
  let closure_attributes =
    let rec of_exp acc (e : Exp.t) =
      match e with
      | Closure {captured; attributes} ->
          List.fold captured ~init:(attributes @ acc) ~f:of_exp
      | Call {args} ->
          List.fold args ~init:acc ~f:of_exp
      | Load {exp} | Field {exp} ->
          of_exp acc exp
      | Index (e1, e2) ->
          of_exp (of_exp acc e1) e2
      | _ ->
          acc
    in
    List.fold pdesc.nodes ~init:[] ~f:(fun acc (node : Node.t) ->
        List.fold node.instrs ~init:acc ~f:(fun acc (instr : Instr.t) ->
            match instr with
            | Store {exp2} ->
                of_exp acc exp2
            | Let {exp} ->
                of_exp acc exp
            | _ ->
                acc ) )
  in
  (* The type of a [.captured] attribute is the type of the captured value. In the lambda's
     [operator()] that is the type of the variable it names. In the procedure that builds the
     closure, a variable it does not declare is an init-capture of its own, [[self = f()]]: clang
     captures a class by value at a reference to it ([.lvalue_reference *T], see
     [load_class_as_reference]), while the variable holds the class itself. *)
  let add_captured ~in_closure map attr =
    match Attr.get_captured attr with
    | Some (plain, mangled, by_ref, typ) -> (
        let name = VarName.of_string (if String.is_empty mangled then plain else mangled) in
        match TextualSil.parse_template_args typ with
        | Some [Type {typ; attributes}] when not (VarName.Map.mem name map) ->
            let typ =
              match typ with
              | Ptr ((Struct _ as pointee), ptr_attributes)
                when in_closure && (not by_ref) && is_cpp_reference (attributes @ ptr_attributes) ->
                  pointee
              | _ ->
                  typ
            in
            VarName.Map.add name typ map
        | _ ->
            map )
    | None ->
        map
  in
  let vars_with_locals =
    List.fold pdesc.procdecl.attributes ~init:vars_with_locals ~f:(add_captured ~in_closure:false)
  in
  let vars_with_locals =
    List.fold closure_attributes ~init:vars_with_locals ~f:(add_captured ~in_closure:true)
  in
  (* a C/C++ local named after its declaration ([x{crc}]) that the procedure reads without declaring
     it: a C++ lambda's body reads a constexpr local of its enclosing function without capturing it,
     and clang makes it a variable of [operator()] that is none of its locals. Its type is the type
     of its loads and stores. *)
  let vars_with_locals =
    if Lang.is_c (TextualDecls.lang decls) then
      let is_clang_local name =
        match String.lsplit2 (VarName.to_string name) ~on:'{' with
        | Some (plain, rest) ->
            (not (String.is_empty plain)) && String.is_suffix rest ~suffix:"}"
        | None ->
            false
      in
      List.fold pdesc.nodes ~init:vars_with_locals ~f:(fun map (node : Node.t) ->
          List.fold node.instrs ~init:map ~f:(fun map (instr : Instr.t) ->
              match instr with
              | (Load {exp= Lvar name; typ= Some typ} | Store {exp1= Lvar name; typ= Some typ; _})
                when is_clang_local name && not (VarName.Map.mem name map) ->
                  VarName.Map.add name typ map
              | _ ->
                  map ) )
    else vars_with_locals
  in
  let typecheck_nodes () =
    let init : state =
      { decls
      ; pdesc
      ; loc= Location.Unknown
      ; typechecked_nodes= NodeName.Map.empty
      ; nodes_from_label=
          List.fold pdesc.nodes ~init:NodeName.Map.empty ~f:(fun map (node : Node.t) ->
              NodeName.Map.add node.label node map )
      ; idents= Ident.Map.empty
      ; assigned_at_least_twice= Ident.Map.empty
      ; vars= vars_with_locals
      ; dfs_stack= [pdesc.start]
      ; errors }
    in
    let _, state = visit_next () init in
    (* C and Java keep the blocks that no path from the entry reaches, as their native frontends
       do. Each is type checked in turn, once; a block whose check finds an error is dropped as
       before, so code that verified still verifies *)
    let lang = TextualDecls.lang decls in
    if Textual.Lang.is_c lang || Textual.Lang.equal lang Java then
      List.fold pdesc.nodes ~init:state ~f:(fun (state : state) (node : Node.t) ->
          if NodeName.Map.mem node.label state.typechecked_nodes then state
          else
            let _, checked = visit_next () {state with dfs_stack= [node.label]} in
            if
              phys_equal checked.errors state.errors
              && phys_equal checked.assigned_at_least_twice state.assigned_at_least_twice
            then checked
            else state )
    else state
  in
  let {errors= new_errors; typechecked_nodes; assigned_at_least_twice} = typecheck_nodes () in
  if (not (Ident.Map.is_empty assigned_at_least_twice)) && restore_ssa_fuel > 0 then
    let pdesc = restore_ssa_transform pdesc assigned_at_least_twice in
    let restore_ssa_fuel = restore_ssa_fuel - 1 in
    typecheck_procdesc ~restore_ssa_fuel decls globals_types pdesc errors
  else
    let errors =
      Ident.Map.fold
        (fun id l errors ->
          match l with
          | (typ2, loc2) :: (typ1, loc1) :: _ ->
              IdentAssignedTwice {id; typ1; typ2; loc1; loc2} :: errors
          | _ ->
              errors )
        assigned_at_least_twice new_errors
    in
    let nodes =
      (* note: outside C and Java, this filter also removes nodes that are not reachable from the
         entry node *)
      List.filter_map pdesc.nodes ~f:(fun node ->
          NodeName.Map.find_opt node.Node.label typechecked_nodes )
    in
    let pdesc = {pdesc with nodes} in
    (pdesc, errors)


let run ~restore_ssa (module_ : Module.t) decls_env : (Module.t, error list * Module.t) Result.t =
  let globals_type =
    TextualDecls.fold_globals decls_env ~init:VarName.Map.empty ~f:(fun map varname global ->
        VarName.Map.add varname global.typ map )
  in
  let decls, errors =
    List.fold module_.decls ~init:([], []) ~f:(fun (decls, errors) (decl : Module.decl) ->
        match decl with
        | Global _ | Struct _ | Procdecl _ ->
            (decl :: decls, errors)
        | Proc pdesc ->
            let restore_ssa_fuel =
              if restore_ssa then 1 (* we don't want to recurse more than once *) else 0
            in
            let ({ProcDesc.procdecl= _} as pdesc), new_errors =
              typecheck_procdesc ~restore_ssa_fuel decls_env globals_type pdesc errors
            in
            let decls = Module.Proc pdesc :: decls in
            (decls, new_errors) )
  in
  let decls = List.rev decls in
  let module_ = {module_ with decls} in
  if List.is_empty errors then Ok module_ else Error (List.rev errors, module_)


type type_check_result =
  | Ok of Module.t
  | Decl_errors of TextualDecls.error list
  | Type_errors of error list

let type_check ~restore_ssa module_ =
  let decls_errors, decls_env = TextualDecls.make_decls module_ in
  if not (List.is_empty decls_errors) then Decl_errors decls_errors
  else
    match run ~restore_ssa module_ decls_env with
    | Ok module_ ->
        Ok module_
    | Error (errors, _) ->
        Type_errors errors
