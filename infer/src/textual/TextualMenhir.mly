/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
%{

    open! IStd
    open Textual

    let location_of_pos pos : Location.t =
      let line = pos.Lexing.pos_lnum in
      let col = pos.Lexing.pos_cnum - pos.Lexing.pos_bol in
      Location.known ~line ~col

    (* the attributes read before the expression of a [let]: a call's flags, or an annotated
       closure's own attributes *)
    let with_call_attributes pos attributes (exp : Exp.t) : Exp.t =
      match (attributes, exp) with
      | [], _ ->
          exp
      | _, Call call ->
          Call {call with attributes= attributes @ call.attributes}
      | _, Closure closure ->
          Closure {closure with attributes= attributes @ closure.attributes}
      | _ ->
          raise (SpecialSyntaxError (location_of_pos pos, "attributes before an expression that is not a call"))

    (* the arguments of a call and their written types: no types when none is written *)
    let split_call_args typed_args =
      let args, arg_types = List.unzip typed_args in
      if List.for_all arg_types ~f:Option.is_none then (args, []) else (args, arg_types)

    let call_virtual_with_types proc recv typed_args : Exp.t =
      let args, arg_types = split_call_args typed_args in
      match (Exp.call_virtual proc recv args, arg_types) with
      | Call call, _ :: _ ->
          Call {call with arg_types= None :: arg_types}
      | exp, _ ->
          exp
%}

%token AND
%token AMPERSAND
%token ARROW
%token ASSIGN
%token COLON
%token COMMA
%token DECLARE
%token DEFINE
%token DOT
%token ELLIPSIS
%token ELSE
%token EOF
%token EQ
%token EXTENDS
%token EQUALS
%token FALSE
%token FLOAT
%token FUN
%token FUNTYPE
%token GLOBAL
%token HANDLERS
%token IF
%token IF_AND_LPAREN
%token INT
%token JMP
%token LABRACKET
%token LBRACKET
%token LOAD
%token LOCALKEYWORD
%token LPAREN
%token LSBRACKET
%token NULL
%token NOT
%token OR
%token PRUNE
%token QUESTION
%token RABRACKET
%token RBRACKET
%token RET
%token RPAREN
%token RSBRACKET
%token SEMICOLON
%token STAR
%token STORE
%token THEN
%token THROW
%token TRUE
%token TYPE
%token UNREACHABLE
%token VOID
%token WILDCARD

%token <string> IDENT
%token <int> LOCAL
%token <Z.t> INTEGER
%token <float> FLOATINGPOINT
%token <string> LABEL
%token <string option * string> PROC_AND_LPAREN
%token <string> STRING_AND_LPAREN
%token <string> STRING

%right OR
%right AND
(* after [prune], an attribute is the prune's: the attributes of an annotated closure, the only
   expression that starts with [.], are not read there (see [prune_attributes]) *)
%nonassoc no_more_prune_attributes
%nonassoc DOT

%start <Textual.SourceFile.t -> Textual.Module.t> main
%start <Textual.TemplateArg.t list> template_args_eof
%type <TemplateArg.t> template_arg
%type <Attr.t> attribute
%type <Module.decl> declaration
%type <QualifiedProcName.t> qualified_pname_and_lparen
%type <QualifiedProcName.t> opt_qualified_pname_and_lparen
%type <QualifiedProcName.t> tname_dot_pname_and_lparen
%type <FieldName.t> fname
%type <NodeName.t> nname
%type <TypeName.t> tname
%type <TypeName.t> opt_tname_without_args
%type <VarName.t> vname
%type <Attr.t list> annots
%type <Attr.t> annot
%type <Typ.t> typ
%type <Typ.t> unannotated_typ
%type <Typ.annotated> annotated_typ
%type <Typ.t> base_typ
%type <TypeName.t option * FieldName.t * Typ.annotated> typed_field
%type <VarName.t * Typ.annotated> typed_var
%type <Instr.t> instruction
%type <Terminator.t> terminator
%type <Exp.t> expression
%type <BoolExp.t> bool_expression
%type <Const.t> const
%type <NodeName.t list> opt_handlers
%type <Node.t> block
%type <Terminator.node_call> node_call
%type <NodeName.t * (Ident.t * Typ.t) list * Attr.t list> label
%type <TypeName.t list> extends
%type <Ident.t * Typ.t> typed_ident
%type <Textual.Body.t> body
%%

basic_ident:
  | DECLARE { "declare" }
  | DEFINE { "define" }
  | EXTENDS { "extends" }
  | EQUALS { "equals" }
  | GLOBAL { "global" }
  | JMP { "jmp" }
  | LOCALKEYWORD { "local" }
  | PRUNE { "prune" }
  | RET { "ret" }
  | STORE { "store" }
  | THROW { "throw" }
  | TYPE { "type" }
  | UNREACHABLE { "unreachable" }

ident_except_load:
  | x=basic_ident { x }
  | x=IDENT { x }

ident:
  | LOAD { "load" }
  | x=ident_except_load { x }

main:
  | attrs=attribute* decls=declaration* EOF
    { (fun sourcefile -> { Module.attrs; decls; sourcefile }) }

(* the C++ template arguments of a procedure, [.template_args = "<int, 3>"], or the text of one
   argument of a C type name, both read back by TextualSil *)
template_args_eof:
  | LABRACKET args=separated_list(COMMA, template_arg) RABRACKET EOF
    { args }
  | arg=template_arg EOF
    { [arg] }

template_arg:
  | typ=annotated_typ
    { TemplateArg.Type typ }
  | i=INTEGER
    { TemplateArg.Int i }
  | NULL
    { TemplateArg.Null }
  | QUESTION
    { TemplateArg.Opaque }
  | typ=annotated_typ COLON value=STRING
    { TemplateArg.Structural (typ, value) }

name_and_lparen:
  | proc_ident=opt_qualified_pname_and_lparen
    { match (proc_ident : QualifiedProcName.t).enclosing_class with
      | Enclosing _ ->
         let loc = location_of_pos $startpos(proc_ident) in
         let string = Format.asprintf "%a" QualifiedProcName.pp proc_ident in
         raise (SpecialSyntaxError (loc, string))
      | _ -> (proc_ident : QualifiedProcName.t).name.value }

fname:
  | id=ident
    { { FieldName.value=id; loc=location_of_pos $startpos(id) } }

nname:
  | id=ident
    { { NodeName.value=id; loc=location_of_pos $startpos(id) } }

%inline
tname_with_args:
  | id=ident LABRACKET args = separated_nonempty_list(COMMA, template_arg) RABRACKET
    {
      (* an argument that is a type name stays one; a C++ template argument that is not keeps its
         text (TemplateArg.to_type_name) *)
      let loc = location_of_pos $startpos(id) in
      let name : BaseTypeName.t = { value=id; loc } in
      {TypeName.name; args= List.map args ~f:TemplateArg.to_type_name}
    }

(* a type name with arguments where a method or a field may follow it: not [load], which starts a
   load instruction *)
%inline
tname_with_args_except_load:
  | id=ident_except_load LABRACKET args = separated_nonempty_list(COMMA, template_arg) RABRACKET
    {
      let loc = location_of_pos $startpos(id) in
      let name : BaseTypeName.t = { value=id; loc } in
      {TypeName.name; args= List.map args ~f:TemplateArg.to_type_name}
    }

tname:
  | tname=tname_with_args { tname }
  | id=ident
    {
      let name = { BaseTypeName.value=id; loc=location_of_pos $startpos(id) } in
      {TypeName.name; args=[]}
    }

tname_or_void:
  | tname=tname
    { tname }
  | VOID
    {
      let name = { BaseTypeName.value="void"; loc=location_of_pos $startpos } in
      {TypeName.name; args=[]}
    }

(* the enclosing class of a field: one with arguments is written in the field rules themselves, so
   that the parser need not decide between a field and a method before reading what follows *)
opt_tname_without_args:
  | id=ident
    {
      let name = { BaseTypeName.value=id; loc=location_of_pos $startpos(id) } in
      {TypeName.name; args=[]}
    }
  | QUESTION
    {
      let name = { BaseTypeName.value="?"; loc=location_of_pos $startpos } in
      {TypeName.name; args=[]}
    }

vname:
  | id=ident
    { let loc=location_of_pos $startpos(id) in VarName.of_string ~loc id }

vname_except_load_keyword:
  | id=ident_except_load
    { let loc=location_of_pos $startpos(id) in VarName.of_string ~loc id }

opt_qualified_pname_and_lparen:
  | proc_ident=PROC_AND_LPAREN
    { let enclosing, id = proc_ident in
      let loc = location_of_pos $startpos(proc_ident) in
      let name : ProcName.t = { value=id; loc } in
      let enclosing_class =
        Option.value_map enclosing
                         ~default:QualifiedProcName.TopLevel
                         ~f:(fun value ->
                              let name = {BaseTypeName.value; loc} in
                              QualifiedProcName.Enclosing {name; args=[]})
      in
      ( {enclosing_class; name; metadata= None} : QualifiedProcName.t)
    }

qualified_pname_and_lparen:
  | proc_ident=opt_qualified_pname_and_lparen
    { match (proc_ident : QualifiedProcName.t).enclosing_class with
      | Enclosing {name={value="?"}} ->
         let loc = location_of_pos $startpos(proc_ident) in
         let string = Format.asprintf "%a" QualifiedProcName.pp proc_ident in
         raise (SpecialSyntaxError (loc, string))
      | _ -> proc_ident }
  | tname=tname_with_args_except_load DOT id=ident LPAREN
    { let loc = location_of_pos $startpos(id) in
      let name : ProcName.t = { value=id; loc } in
      let enclosing_class =  QualifiedProcName.Enclosing tname in
      ( {enclosing_class; name; metadata= None} : QualifiedProcName.t)
    }
  | proc=tname_dot_pname_and_lparen
    { proc }

(* the lexer reads [name(] as one token: a method of a class template specialization,
   [X<3>.`f(_ZN1XILi3EE1fEv)`(] *)
tname_dot_pname_and_lparen:
  | tname=tname_with_args_except_load DOT proc_ident=PROC_AND_LPAREN
    { match proc_ident with
      | None, id ->
          let loc = location_of_pos $startpos(proc_ident) in
          let name : ProcName.t = { value=id; loc } in
          let enclosing_class = QualifiedProcName.Enclosing tname in
          ( {enclosing_class; name; metadata= None} : QualifiedProcName.t)
      | Some _, _ ->
          let loc = location_of_pos $startpos(proc_ident) in
          raise (SpecialSyntaxError (loc, "a qualified method name after a class type name")) }

(* a module attribute, [.source_file = "f.c"], or with a list of values, [.macro_files = "a.h", "b.h"] *)
attribute:
  | DOT name=ident EQ values=separated_nonempty_list(COMMA, STRING)
    { {Attr.name=name; values; params= []; loc=location_of_pos $startpos} }

extends:
  | EXTENDS supers=separated_nonempty_list(COMMA,tname)
  { supers }

typedef:
  | union_list=separated_nonempty_list(COMMA,tname_or_void)
  { union_list }

declaration:
  | GLOBAL name=vname COLON annotated_typ=annotated_typ
    { let typ = annotated_typ.Typ.typ in
      let attributes = annotated_typ.Typ.attributes in
      let global : Global.t = {name; typ; attributes; init_exp= None} in
      Module.Global global }
  | TYPE typ_name=tname supers=extends? ioption(EQ) attributes=annots
         LBRACKET l=separated_list(SEMICOLON, typed_field) RBRACKET
    { let fields =
        List.map l ~f:(fun (declaring_class, name, annotated_typ) ->
                        let enclosing_class = Option.value declaring_class ~default:typ_name in
                        let qualified_name : qualified_fieldname = {name; enclosing_class} in
                        let typ = annotated_typ.Typ.typ in
                        let attributes = annotated_typ.Typ.attributes in
                        {FieldDecl.qualified_name; typ; attributes}) in
      let supers = Option.value supers ~default:[] in
      (* the closing brace's line holds the location annotation written after the type *)
      let loc = location_of_pos $endpos in
      Module.Struct {name= typ_name; supers; fields; attributes; loc} }
   | TYPE typ_name=tname EQUALS typ_definition=typedef alias_attributes=annots
    { let loc = location_of_pos $startpos(typ_name) in
      let kind_attribute  = {Attr.name="kind"; values=["typedef"]; params= []; loc} in
      let attributes =  kind_attribute :: alias_attributes in
    Module.Struct {name= typ_name; supers=typ_definition; fields=[]; attributes; loc= location_of_pos $endpos}}
  | DECLARE attributes=annots qualified_name=qualified_pname_and_lparen
            formals_types=declaration_types
            RPAREN COLON result_type=annotated_typ
    { let procdecl : ProcDecl.t =
        {qualified_name; formals_types; result_type; attributes} in
      Module.Procdecl procdecl
    }
  | DEFINE attributes=annots qualified_name=qualified_pname_and_lparen
           params = separated_list(COMMA, typed_var) RPAREN COLON result_type=annotated_typ
           body = body
    { let formals_types = List.map ~f:snd params in
      let procdecl : ProcDecl.t =
        {qualified_name; formals_types= Some formals_types; result_type; attributes} in
      let body = if ProcDecl.is_curry_invoke procdecl then Body.dummy procdecl.qualified_name.name.loc
        (* the current HackC translation of these function raises type errors but we don't  need
           this body anyway (we will use a model), so we drop it here. We could remove this patch
           if HackC changes its translation in the future. *)
        else body in
      let {locals; nodes} : Body.t = body in
      let fresh_ident = None in
      let start_node = List.hd_exn nodes in
      let params = List.map ~f:fst params in
      let exit_loc = location_of_pos $endpos in
      Module.Proc { procdecl; nodes; fresh_ident; start= start_node.Node.label; params; locals; exit_loc}
    }

declaration_types:
  | ELLIPSIS
    /* Declaration with an ellipsis is a special syntax to support declarations of external
       functions in Hack where the number and types of formals is unknown. */
    { None }
  | types = separated_list(COMMA, declaration_formal)
    { Some types }

(* a formal of a declaration: its type, or [name: typ] as a formal of a definition. The type with
   no attributes is a production of its own, so that a leading identifier is read as a name or a
   type by the token after it *)
declaration_formal:
  | annots=nonempty_list(annot) typ=unannotated_typ
    { {Typ.attributes=annots; typ} }
  | typ=unannotated_typ
    { {Typ.attributes=[]; typ} }
  | name=vname COLON annotated_typ=annotated_typ
    { let attributes = Attr.mk_formal_name (VarName.to_string name) :: annotated_typ.Typ.attributes in
      {annotated_typ with Typ.attributes} }

body:
 | LBRACKET lcls = locals nds=block+ RBRACKET
      { Body.{ locals= lcls; nodes= nds }  }

locals:
  | { [] }
  | LOCALKEYWORD locals=separated_nonempty_list(COMMA, typed_var)
    { locals }

base_typ:
  | INT
    { Typ.Int }
  | FLOAT
    { Typ.Float }
  | VOID
    { Typ.Void }
  | name=tname
    { Typ.Struct name }
  | INT LABRACKET kind=kind_name RABRACKET
    { match Typ.int_of_kind_name kind with
      | Some typ ->
          typ
      | None ->
          raise (SpecialSyntaxError (location_of_pos $startpos(kind), "unknown integer kind " ^ kind)) }
  | FLOAT LABRACKET kind=kind_name RABRACKET
    { match Typ.float_of_kind_name kind with
      | Some typ ->
          typ
      | None ->
          raise (SpecialSyntaxError (location_of_pos $startpos(kind), "unknown float kind " ^ kind)) }
  | typ=base_typ LSBRACKET RSBRACKET
    { Typ.Array (typ, None) }
  | typ=base_typ LSBRACKET length=INTEGER RSBRACKET
    { match Z.to_int length with
      | n when n >= 0 ->
          Typ.Array (typ, Some n)
      | _ | exception Z.Overflow ->
          raise (SpecialSyntaxError (location_of_pos $startpos(length), "invalid array length " ^ Z.to_string length)) }
  | LPAREN typ=typ RPAREN
    { typ }
  | LPAREN FUN params_type=separated_list(COMMA, typ) RPAREN ARROW return_type=typ RPAREN
    { Typ.Fun (Some {params_type; return_type}) }
  | FUNTYPE
    { Typ.Fun None}

(* an integer or float kind as C writes it: [unsigned char], [long long], [long double], ... *)
kind_name:
  | words=nonempty_list(kind_word)
    { String.concat ~sep:" " words }

kind_word:
  | x=IDENT { x }
  | INT { "int" }
  | FLOAT { "float" }

(* the attributes written before a type are those of that type: a pointer's own (its kind, its
   qualifiers), or the qualifiers of a type that is not a pointer, as in [*.volatile int] *)
typ:
  | attributes=annots typ=unannotated_typ
    { Typ.with_attrs attributes typ }

(* a type without the attributes written before it; after the star, the pointee's are read *)
unannotated_typ:
  | typ=base_typ
    { typ }
  | STAR typ=typ
    { Typ.Ptr (typ, []) }

%inline
annots:
  | l=annot*
    { l }

(* The attributes of a prune. Its condition can start with [.] only as an annotated closure, which
   is never a condition: reading another attribute is preferred to ending the list. *)
prune_attributes:
  | %prec no_more_prune_attributes
    { [] }
  | a=prune_attribute l=prune_attributes
    { a :: l }

(* The attributes of a call, the SIL call flags, before its callee: [n0 = .injected f(n1)]. An
   annotated closure also starts with [.]: its attributes are read here, then given back to it. *)
call_attributes:
  | %prec no_more_prune_attributes
    { [] }
  | a=annot l=call_attributes
    { a :: l }

(* [false] is a keyword, and the attribute of a prune on the else-branch of its condition *)
prune_attribute:
  | DOT FALSE
    { {Attr.name="false"; values=[]; params= []; loc=location_of_pos $startpos} }
  | a=annot
    { a }

annot:
  | DOT name=ident values=annot_value
    { let loc = location_of_pos $startpos(name) in
      {Attr.name=name; values; params= []; loc} }
  | DOT name=ident EQ class_name=STRING_AND_LPAREN params=separated_list(COMMA, annot_param) RPAREN
    { let loc = location_of_pos $startpos(name) in
      {Attr.name=name; values= [class_name]; params; loc} }

(* a parameter of an annotation, [.annot = "Name"(v, name = v)] *)
annot_param:
  | param_value=annot_param_value
    { {param_name= None; param_value} }
  | param_name=ident EQ param_value=annot_param_value
    { {param_name= Some param_name; param_value} }

annot_param_value:
  | str=STRING
    { AnnotStr str }
  | TRUE
    { AnnotBool true }
  | FALSE
    { AnnotBool false }
  | tname=tname DOT value=ident
    { AnnotEnum (tname, value) }
  | LABRACKET typ=typ RABRACKET
    { AnnotClass typ }
  | LBRACKET values=separated_list(COMMA, annot_param_value) RBRACKET
    { AnnotArray values }
  | class_name=STRING_AND_LPAREN params=separated_list(COMMA, annot_param) RPAREN
    { AnnotNested (class_name, params) }

%inline
annot_value:
  |
    { [] }
  | EQ l = separated_nonempty_list(COMMA, STRING)
    { l }


(* the attributes of a declaration, which also hold those of its own type *)
annotated_typ:
  | annots=annots typ=unannotated_typ
    { {Typ.attributes=annots; typ} }

typed_field:
  | name=fname COLON annotated_typ=annotated_typ
    { (None, name, annotated_typ) }
  (* a field inherited from the class [declaring_class] *)
  | declaring_class=tname DOT name=fname COLON annotated_typ=annotated_typ
    { (Some declaring_class, name, annotated_typ) }

typed_var:
  | name=vname COLON annotated_typ=annotated_typ
    { (name, annotated_typ) }

typed_ident:
  | id=LOCAL COLON typ=typ
    { (Ident.of_int id, typ) }

block:
  | lab=label instrs=instruction* last=terminator exn_succs=opt_handlers
    {
      let last_loc = location_of_pos $startpos(last) in
      let label_loc = location_of_pos $startpos(lab) in
      let label, ssa_parameters, attributes = lab in
      Node.{ label; ssa_parameters; exn_succs; last; instrs; last_loc; label_loc; attributes } }

(* a label, its SSA parameters, and the attributes of a node translated from SIL: [#b3 .join:] *)
label:
  | label=LABEL attributes=annot* COLON
    { let label : NodeName.t = { value=label; loc=location_of_pos $startpos(label)} in
      label, [], attributes }
  | label=LABEL LPAREN l=separated_nonempty_list(COMMA, typed_ident) RPAREN attributes=annot* COLON
    { let label : NodeName.t = { value=label; loc=location_of_pos $startpos(label)} in
      label, l, attributes }

const:
  | INTEGER
    { Const.Int $1 }
  | STRING
    { Const.Str $1 }
  | FLOATINGPOINT
    { Const.Float $1 }
  | TRUE
    { Const.Int Z.one }
  | FALSE
    { Const.Int Z.zero }
  | NULL
    { Const.Null }

instruction:
  | id=LOCAL COLON at=annotated_typ EQ LOAD exp=expression
    { let typ = Typ.with_attrs at.Typ.attributes at.Typ.typ in
      Instr.Load {id= Ident.of_int id; exp; typ=Some typ; loc=location_of_pos $startpos } }
  | id=LOCAL EQ LOAD exp=expression
    { Instr.Load {id= Ident.of_int id; exp; typ=None; loc=location_of_pos $startpos } }
  (* [_ = load e]: the value is discarded, the dereference only checks that [e] is not null *)
  | WILDCARD COLON at=annotated_typ EQ LOAD exp=expression
    { let typ = Typ.with_attrs at.Typ.attributes at.Typ.typ in
      Instr.Load {id= Ident.discarded; exp; typ=Some typ; loc=location_of_pos $startpos } }
  | WILDCARD EQ LOAD exp=expression
    { Instr.Load {id= Ident.discarded; exp; typ=None; loc=location_of_pos $startpos } }
  | STORE exp1=expression ASSIGN exp2=expression COLON at=annotated_typ
    { let typ = Typ.with_attrs at.Typ.attributes at.Typ.typ in
      Instr.Store {exp1; exp2; typ=Some typ; loc=location_of_pos $startpos } }
  | STORE exp1=expression ASSIGN exp2=expression
    { Instr.Store {exp1; exp2; typ=None; loc=location_of_pos $startpos } }
  | PRUNE attributes=prune_attributes exp=expression
    { Instr.Prune {exp; attributes; loc=location_of_pos $startpos} }
  | PRUNE attributes=prune_attributes NOT exp=expression
    { Instr.Prune {exp=Exp.not exp; attributes; loc=location_of_pos $startpos} }
  | id=LOCAL EQ attributes=call_attributes exp=expression
    { let exp = with_call_attributes $startpos(attributes) attributes exp in
      Instr.Let { id= Some (Ident.of_int id); exp; loc=location_of_pos $startpos } }
  | WILDCARD EQ attributes=call_attributes exp=expression
    { let exp = with_call_attributes $startpos(attributes) attributes exp in
      Instr.Let { id= None; exp; loc=location_of_pos $startpos } }

bool_expression:
  | exp=expression
    { BoolExp.Exp exp }
  | bexp1=bool_expression AND bexp2=bool_expression
    { BoolExp.And (bexp1, bexp2) }
  | bexp1=bool_expression OR bexp2=bool_expression
    { BoolExp.Or (bexp1, bexp2) }
  | LPAREN bexp=bool_expression RPAREN
    { bexp }

lparen_bool_expression:
  | bexp1=lparen_bool_expression AND bexp2=bool_expression
    { BoolExp.And (bexp1, bexp2) }
  | bexp1=lparen_bool_expression OR bexp2=bool_expression
    { BoolExp.Or (bexp1, bexp2) }
  | bexp=bool_expression RPAREN
    { bexp }

terminator:
  | IF bexp=bool_expression THEN then_=terminator ELSE else_=terminator
    { Terminator.If {bexp; then_; else_} }
  | IF_AND_LPAREN bexp=lparen_bool_expression THEN then_=terminator ELSE else_=terminator
    { Terminator.If {bexp; then_; else_} }
  | RET e=expression
    { Terminator.Ret e }
  | JMP l=separated_list(COMMA, node_call)
    { Terminator.Jump l }
  | UNREACHABLE
    { Terminator.Unreachable }
  | THROW e=expression
    { Terminator.Throw e }

node_call:
  | label=nname
    { Terminator.{label; ssa_args=[]} }
  | value=name_and_lparen ssa_args=separated_nonempty_list(COMMA, expression) RPAREN
    { let label : NodeName.t = { value; loc=location_of_pos $startpos(value) } in
      Terminator.{label; ssa_args} }

opt_handlers:
  | { [] }
  | HANDLERS l=separated_list(COMMA, nname)
    { l }

(* an argument of a call, with the type it has in the call when that is written *)
call_arg:
  | exp=expression
    { (exp, None) }
  | exp=expression COLON typ=typ
    { (exp, Some typ) }

expression:
  | id=LOCAL
    { Exp.Var (Ident.of_int id) }
  | LSBRACKET exp=expression COLON typ=typ RSBRACKET
    { Exp.Load {exp; typ=Some typ} }
  | LSBRACKET exp=expression RSBRACKET
    { Exp.Load {exp; typ=None} }
  | AMPERSAND name=vname
    { Exp.Lvar name }
  | vname=vname_except_load_keyword
    { Exp.Load {exp=Exp.Lvar vname; typ=None} }
  | exp=expression DOT enclosing_class=opt_tname_without_args DOT name=fname
    { let field : qualified_fieldname = {enclosing_class; name} in
      Exp.Field {exp; field} }
  | exp=expression DOT enclosing_class=tname_with_args_except_load DOT name=fname
    { let field : qualified_fieldname = {enclosing_class; name} in
      Exp.Field {exp; field} }
  | exp=expression ARROW enclosing_class=opt_tname_without_args DOT name=fname
    { let field : qualified_fieldname = {enclosing_class; name} in
      Exp.Load {exp=Exp.Field {exp; field}; typ=None} }
  | exp=expression ARROW enclosing_class=tname_with_args_except_load DOT name=fname
    { let field : qualified_fieldname = {enclosing_class; name} in
      Exp.Load {exp=Exp.Field {exp; field}; typ=None} }
  | e1=expression LSBRACKET e2=expression RSBRACKET
    { Exp.Index (e1, e2) }
  | c=const
    { Exp.Const c }
  | LPAREN IF cond=bool_expression THEN then_=expression ELSE else_=expression RPAREN
    { Exp.If {cond; then_; else_} }
  | proc=opt_qualified_pname_and_lparen args=separated_list(COMMA, call_arg) RPAREN
    { let args, arg_types = split_call_args args in
      Exp.Call {proc; args; kind= Exp.NonVirtual; attributes= []; arg_types} }
  | proc=tname_dot_pname_and_lparen args=separated_list(COMMA, call_arg) RPAREN
    { let args, arg_types = split_call_args args in
      Exp.Call {proc; args; kind= Exp.NonVirtual; attributes= []; arg_types} }
  | closure=expression LPAREN args=separated_list(COMMA, expression) RPAREN
    (* remark: the lexer will never generate the sequence IDENT LPAREN because PROC_AND_LPAREN
       is more prioritary. We will fix that using TextualTransform.FixClosureAppExpr later *)
    { Exp.Apply {closure; args} }
  | recv=expression DOT proc=opt_qualified_pname_and_lparen args=separated_list(COMMA, call_arg) RPAREN
    { call_virtual_with_types proc recv args }
  | recv=expression DOT proc=tname_dot_pname_and_lparen args=separated_list(COMMA, call_arg) RPAREN
    { call_virtual_with_types proc recv args }
  | attributes=annots FUN params=separated_list(COMMA, vname) RPAREN ARROW
     proc=opt_qualified_pname_and_lparen args=separated_list(COMMA, expression) RPAREN
    {
      let syntax_error () =
        let loc = location_of_pos $startpos(params) in
        let string = F.asprintf "call inside closure should end with %a"
                                (Pp.seq ~sep:"," VarName.pp) params in
        raise (SpecialSyntaxError (loc, string))
      in
      let nb_params = List.length params in
      let nb_args = List.length args in
      if nb_params > nb_args then syntax_error ()
      else
        let captured, params2 = List.split_n args (nb_args - nb_params) in
        let match_param (e: Exp.t) (x: VarName.t) =
          match e with
            | Exp.Load {exp=Lvar varname; typ=None} -> VarName.equal varname x
            | _ -> false
        in
        if List.for_all2_exn ~f:match_param params2 params then
          Exp.Closure {proc; captured; params; attributes}
        else syntax_error ()
     }
  | LABRACKET at=annotated_typ RABRACKET
    { Exp.Typ (Typ.with_attrs at.Typ.attributes at.Typ.typ) }
