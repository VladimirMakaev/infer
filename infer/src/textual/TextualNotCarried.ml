(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(* The members of the SIL types reachable from a procedure and the type environment that the Textual
   round trip does not carry, each with why. Every other member is printed by TextualOfSil and read
   back by TextualSil. TextualNotCarriedTest checks this list against the code: a SIL record field
   that the read side leaves to its default ([kept]) or the print side binds to [_] must be listed
   here, and a listed field must be one of those where its record is built or taken apart. *)

type cls =
  | Derived  (** recomputed exactly on read (the reason says from what) *)
  | Not_applicable
      (** set only by frontends that are not C, C++, Objective-C or Java captures, or only by the
          analyses *)
  | Missing
      (** set by a C/C++/ObjC/Java capture and dropped: pending the owner's field-coverage card *)

type t = {typ: string; member: string; cls: cls; reason: string; cite: string}

(** a value the read side leaves to its default, for a member listed below *)
let kept x = x

let all =
  [ { typ= "CSharpClassName.t"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/integration/CaptureSILJson.ml" }
  ; { typ= "CapturedVar.captured_info"
    ; member= "loc"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang (block captures)" }
  ; { typ= "CapturedVar.captured_info"
    ; member= "is_formal"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang (block captures)" }
  ; { typ= "CapturedVar.context_info"
    ; member= "is_checked_for_null"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang (block captures)" }
  ; { typ= "CapturedVar.context_info"
    ; member= "is_internal_pointer_of"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang (block captures)" }
  ; { typ= "ClangMethodKind.t"
    ; member= "CPP_INSTANCE"
    ; cls= Derived
    ; reason= "see ProcAttributes.t.clang_method_kind"
    ; cite= "TextualSil.ml@53309a915fd:2686" }
  ; { typ= "ClangMethodKind.t"
    ; member= "OBJC_INSTANCE"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/CMethodProperties.ml:23" }
  ; { typ= "ClangMethodKind.t"
    ; member= "CPP_CLASS"
    ; cls= Derived
    ; reason= "see ProcAttributes.t.clang_method_kind"
    ; cite= "TextualSil.ml@53309a915fd:2686" }
  ; { typ= "ClangMethodKind.t"
    ; member= "OBJC_CLASS"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/CMethodProperties.ml:24" }
  ; { typ= "ClangMethodKind.t"
    ; member= "BLOCK"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang (blocks)" }
  ; { typ= "ClangMethodKind.t"
    ; member= "C_FUNCTION"
    ; cls= Derived
    ; reason= "see ProcAttributes.t.clang_method_kind"
    ; cite= "TextualSil.ml@53309a915fd:2686" }
  ; { typ= "ErlangTypeName.t"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/erlang" }
  ; { typ= "ErlangTypeName.t.GenServerPid"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/erlang" }
  ; { typ= "Exp.lfield_obj_data"
    ; member= "is_implicit"
    ; cls= Derived
    ; reason=
        "the reader writes is_implicit=false; the clang frontend sets true for an implicit \
         this->field, which Textual does not mark (see MISSING list)"
    ; cite= "TextualSil.ml@53309a915fd:1293" }
  ; { typ= "Fieldname.captured_data"
    ; member= "capture_mode"
    ; cls= Not_applicable
    ; reason= "see Fieldname.t.captured_data"
    ; cite= "Fieldname.ml" }
  ; { typ= "Fieldname.captured_data"
    ; member= "is_function_pointer"
    ; cls= Not_applicable
    ; reason= "see Fieldname.t.captured_data"
    ; cite= "Fieldname.ml" }
  ; { typ= "Fieldname.t"
    ; member= "captured_data"
    ; cls= Not_applicable
    ; reason=
        "Swift/ObjC block captures (Fieldname.make ?captured_data ?is_weak) set by the llvm \
         frontend"
    ; cite= "TextualSil.ml@53309a915fd:369-374" }
  ; { typ= "Fieldname.t"
    ; member= "is_weak"
    ; cls= Not_applicable
    ; reason=
        "Swift/ObjC block captures (Fieldname.make ?captured_data ?is_weak) set by the llvm \
         frontend"
    ; cite= "TextualSil.ml@53309a915fd:369-374" }
  ; { typ= "HackClassName.t"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "hackc textual" }
  ; { typ= "Ident.Name.t"
    ; member= "Primed"
    ; cls= Derived
    ; reason= "an ident name follows from its kind (Ident.create)"
    ; cite= "Ident.ml" }
  ; { typ= "Ident.Name.t"
    ; member= "Normal"
    ; cls= Derived
    ; reason= "an ident name follows from its kind (Ident.create)"
    ; cite= "Ident.ml" }
  ; { typ= "Ident.Name.t"
    ; member= "Footprint"
    ; cls= Derived
    ; reason= "an ident name follows from its kind (Ident.create)"
    ; cite= "Ident.ml" }
  ; { typ= "Ident.Name.t"
    ; member= "Spec"
    ; cls= Derived
    ; reason= "an ident name follows from its kind (Ident.create)"
    ; cite= "Ident.ml" }
  ; { typ= "Ident.Name.t"
    ; member= "FromString"
    ; cls= Derived
    ; reason= "an ident name follows from its kind (Ident.create)"
    ; cite= "Ident.ml" }
  ; { typ= "Ident.kind"
    ; member= "KNone"
    ; cls= Derived
    ; reason=
        "the export renames every ident to a normal one; the reader creates knormal (kprimed for \
         its own temporaries)"
    ; cite= "TextualSil.ml@53309a915fd:573,2279" }
  ; { typ= "Ident.kind"
    ; member= "KFootprint"
    ; cls= Not_applicable
    ; reason= "footprint idents are made by the analyses (Exp.ml:73), not by captures"
    ; cite= "Exp.ml:73" }
  ; { typ= "Ident.kind"
    ; member= "KNormal"
    ; cls= Derived
    ; reason=
        "the export renames every ident to a normal one; the reader creates knormal (kprimed for \
         its own temporaries)"
    ; cite= "TextualSil.ml@53309a915fd:573,2279" }
  ; { typ= "Ident.kind"
    ; member= "KPrimed"
    ; cls= Derived
    ; reason=
        "the export renames every ident to a normal one; the reader creates knormal (kprimed for \
         its own temporaries)"
    ; cite= "TextualSil.ml@53309a915fd:573,2279" }
  ; { typ= "Ident.t"
    ; member= "name"
    ; cls= Derived
    ; reason=
        "idents are renumbered: Textual nN is read back as SilIdent.create knormal N; the name is \
         the kind's default"
    ; cite= "TextualSil.ml@53309a915fd:573" }
  ; { typ= "Instrs.not_reversed"
    ; member= "NotReversedIndex"
    ; cls= Derived
    ; reason= "phantom index of Instrs.t"
    ; cite= "Instrs.ml" }
  ; { typ= "Instrs.t"
    ; member= "NotReversed"
    ; cls= Derived
    ; reason= "the representation of a node's instruction list, rebuilt by Instrs.of_list"
    ; cite= "Instrs.ml" }
  ; { typ= "Instrs.t"
    ; member= "Reversed"
    ; cls= Derived
    ; reason= "the representation of a node's instruction list, rebuilt by Instrs.of_list"
    ; cite= "Instrs.ml" }
  ; { typ= "Instrs.t"
    ; member= "Empty"
    ; cls= Derived
    ; reason= "the representation of a node's instruction list, rebuilt by Instrs.of_list"
    ; cite= "Instrs.ml" }
  ; { typ= "Instrs.t"
    ; member= "Singleton"
    ; cls= Derived
    ; reason= "the representation of a node's instruction list, rebuilt by Instrs.of_list"
    ; cite= "Instrs.ml" }
  ; { typ= "IntLit.pointerness"
    ; member= "NotPointer"
    ; cls= Derived
    ; reason=
        "every literal but null is read back by IntLit.of_big_int / of_int, which builds NotPointer"
    ; cite= "TextualSil.ml@53309a915fd:599" }
  ; { typ= "IntLit.signedness"
    ; member= "Signed"
    ; cls= Derived
    ; reason=
        "an integer literal is read back with IntLit.of_big_int (signed); unsigned is the \
         literal's type"
    ; cite= "TextualSil.ml@53309a915fd:599" }
  ; { typ= "IntLit.signedness"
    ; member= "Unsigned"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by see IntLit.t.signedness" }
  ; { typ= "IntLit.t"
    ; member= "signedness"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang integer literals of unsigned type (IntLit unsigned)" }
  ; { typ= "JavaClassName.t"
    ; member= "package"
    ; cls= Derived
    ; reason=
        "printed inside the class name string (JavaClassName.to_string), re-split by \
         JavaClassName.from_string"
    ; cite= "JavaClassName.ml" }
  ; { typ= "ProcAttributes.block_as_arg_attributes"
    ; member= "passed_to"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by see block_as_arg_attributes" }
  ; { typ= "ProcAttributes.block_as_arg_attributes"
    ; member= "passed_as_noescape_block"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by see block_as_arg_attributes" }
  ; { typ= "ProcAttributes.block_as_arg_attributes"
    ; member= "in_outer_block"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by see block_as_arg_attributes" }
  ; { typ= "ProcAttributes.objc_accessor_type"
    ; member= "Objc_getter"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by see objc_accessor" }
  ; { typ= "ProcAttributes.objc_accessor_type"
    ; member= "Objc_setter"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by see objc_accessor" }
  ; { typ= "ProcAttributes.t"
    ; member= "changed"
    ; cls= Derived
    ; reason=
        "incremental-capture bookkeeping, recomputed when the procdesc is stored \
         (Procdesc.ml:995/1160), not source information"
    ; cite= "Procdesc.ml:995" }
  ; { typ= "ProcAttributes.t"
    ; member= "exceptions"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by java/jTrans.ml:467,495,524 (throws clause)" }
  ; { typ= "ProcAttributes.t"
    ; member= "unused_formals"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/cMethod_trans.ml:281" }
  ; { typ= "ProcAttributes.t"
    ; member= "is_abstract"
    ; cls= Not_applicable
    ; reason=
        "read from .abstract, written by Hack; the C/C++/ObjC/Java captures never set it (Java \
         abstractness is the class kind)"
    ; cite= "TextualSil.ml@53309a915fd:2660" }
  ; { typ= "ProcAttributes.t"
    ; member= "cpp_scalar_indexed_return"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/cMethod_trans.ml:304" }
  ; { typ= "ProcAttributes.t"
    ; member= "is_static_ctor"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/cMethod_trans.ml:310, CType_decl.ml:276" }
  ; { typ= "ProcAttributes.t"
    ; member= "is_native"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by java/jTrans.ml:497" }
  ; { typ= "ProcAttributes.t"
    ; member= "is_csharp_synchronized_method"
    ; cls= Not_applicable
    ; reason=
        "set by no OCaml frontend (C# goes through CaptureSILJson); never set for C/C++/ObjC/Java"
    ; cite= "ProcAttributes.ml:230" }
  ; { typ= "ProcAttributes.t"
    ; member= "is_async"
    ; cls= Not_applicable
    ; reason=
        "read from an attribute only the Hack/Python/Swift frontends write; never set by the \
         C/C++/ObjC/Java captures"
    ; cite= "TextualSil.ml@53309a915fd:2659" }
  ; { typ= "ProcAttributes.t"
    ; member= "is_closure_wrapper"
    ; cls= Not_applicable
    ; reason=
        "read from an attribute only the Hack/Python/Swift frontends write; never set by the \
         C/C++/ObjC/Java captures"
    ; cite= "TextualSil.ml@53309a915fd:2661" }
  ; { typ= "ProcAttributes.t"
    ; member= "swift_captures_self_weakly"
    ; cls= Not_applicable
    ; reason=
        "read from an attribute only the Hack/Python/Swift frontends write; never set by the \
         C/C++/ObjC/Java captures"
    ; cite= "TextualSil.ml@53309a915fd:2662" }
  ; { typ= "ProcAttributes.t"
    ; member= "is_hack_wrapper"
    ; cls= Not_applicable
    ; reason=
        "read from an attribute only the Hack/Python/Swift frontends write; never set by the \
         C/C++/ObjC/Java captures"
    ; cite= "TextualSil.ml@53309a915fd:2663" }
  ; { typ= "ProcAttributes.t"
    ; member= "block_as_arg_attributes"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/cMethodSignature.ml:79, CType_decl.ml:250" }
  ; { typ= "ProcAttributes.t"
    ; member= "is_objc_arc_on"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/Capture.ml:89, cMethod_trans.ml:317" }
  ; { typ= "ProcAttributes.t"
    ; member= "is_specialized"
    ; cls= Not_applicable
    ; reason=
        "set by the analysis-time specialization (backend/callbacks.ml:74), never by a capture"
    ; cite= "backend/callbacks.ml:74" }
  ; { typ= "ProcAttributes.t"
    ; member= "hack_variadic_position"
    ; cls= Not_applicable
    ; reason=
        "read from an attribute only the Hack/Python/Swift frontends write; never set by the \
         C/C++/ObjC/Java captures"
    ; cite= "TextualSil.ml@53309a915fd:2680" }
  ; { typ= "ProcAttributes.t"
    ; member= "python_args"
    ; cls= Not_applicable
    ; reason=
        "read from an attribute only the Hack/Python/Swift frontends write; never set by the \
         C/C++/ObjC/Java captures"
    ; cite= "TextualSil.ml@53309a915fd:2678" }
  ; { typ= "ProcAttributes.t"
    ; member= "sentinel_attr"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/cMethod_trans.ml:173,319" }
  ; { typ= "ProcAttributes.t"
    ; member= "clang_method_kind"
    ; cls= Derived
    ; reason=
        "recomputed from the procname kind and the this-formal (CPP_INSTANCE / CPP_CLASS / \
         C_FUNCTION); exact for C/C++, but OBJC_INSTANCE/OBJC_CLASS/BLOCK are never produced \
         (ObjC: see ClangMethodKind.t rows)"
    ; cite= "TextualSil.ml@53309a915fd:2686" }
  ; { typ= "ProcAttributes.t"
    ; member= "objc_accessor"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/cMethod_trans.ml:323 (CAddImplicitGettersSetters)" }
  ; { typ= "ProcAttributes.t"
    ; member= "is_ret_type_pod"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/cMethod_trans.ml:298, CType_decl.ml:253" }
  ; { typ= "ProcAttributes.t"
    ; member= "cpp_constructor_is_nothrow"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/CMethodProperties.ml:267, CType_decl.ml:291" }
  ; { typ= "Procdesc.Node.prune_node_kind"
    ; member= "PruneNodeKind_ExceptionHandler"
    ; cls= Not_applicable
    ; reason=
        "only the SIL-JSON import builds it (integration/CaptureSILJson.ml); the C/C++/ObjC/Java \
         captures do not"
    ; cite= "integration/CaptureSILJson.ml:618" }
  ; { typ= "Procdesc.Node.prune_node_kind"
    ; member= "PruneNodeKind_FalseBranch"
    ; cls= Derived
    ; reason=
        "recomputed on read from the prune's branch (C) or MethodBody (others); exact for the \
         clang/Java frontends, which only use these three"
    ; cite= "TextualSil.ml@53309a915fd:2352" }
  ; { typ= "Procdesc.Node.prune_node_kind"
    ; member= "PruneNodeKind_InBound"
    ; cls= Not_applicable
    ; reason=
        "only the SIL-JSON import builds it (integration/CaptureSILJson.ml); the C/C++/ObjC/Java \
         captures do not"
    ; cite= "integration/CaptureSILJson.ml:618" }
  ; { typ= "Procdesc.Node.prune_node_kind"
    ; member= "PruneNodeKind_IsInstance"
    ; cls= Not_applicable
    ; reason=
        "only the SIL-JSON import builds it (integration/CaptureSILJson.ml); the C/C++/ObjC/Java \
         captures do not"
    ; cite= "integration/CaptureSILJson.ml:618" }
  ; { typ= "Procdesc.Node.prune_node_kind"
    ; member= "PruneNodeKind_MethodBody"
    ; cls= Derived
    ; reason=
        "recomputed on read from the prune's branch (C) or MethodBody (others); exact for the \
         clang/Java frontends, which only use these three"
    ; cite= "TextualSil.ml@53309a915fd:2352" }
  ; { typ= "Procdesc.Node.prune_node_kind"
    ; member= "PruneNodeKind_NotNull"
    ; cls= Not_applicable
    ; reason=
        "only the SIL-JSON import builds it (integration/CaptureSILJson.ml); the C/C++/ObjC/Java \
         captures do not"
    ; cite= "integration/CaptureSILJson.ml:618" }
  ; { typ= "Procdesc.Node.prune_node_kind"
    ; member= "PruneNodeKind_TrueBranch"
    ; cls= Derived
    ; reason=
        "recomputed on read from the prune's branch (C) or MethodBody (others); exact for the \
         clang/Java frontends, which only use these three"
    ; cite= "TextualSil.ml@53309a915fd:2352" }
  ; { typ= "Procdesc.Node.t"
    ; member= "dist_exit"
    ; cls= Derived
    ; reason= "analysis cache computed on demand by Procdesc (distance to exit, WTO index)"
    ; cite= "Procdesc.ml" }
  ; { typ= "Procdesc.Node.t"
    ; member= "wto_index"
    ; cls= Derived
    ; reason= "analysis cache computed on demand by Procdesc (distance to exit, WTO index)"
    ; cite= "Procdesc.ml" }
  ; { typ= "Procdesc.Node.t"
    ; member= "pname"
    ; cls= Derived
    ; reason= "the node's procedure, given by create_node from the procdesc it is created in"
    ; cite= "Procdesc.ml create_node" }
  ; { typ= "Procdesc.Node.t"
    ; member= "code_block_exit"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/cTrans.ml:5121" }
  ; { typ= "Procdesc.t"
    ; member= "nodes_num"
    ; cls= Derived
    ; reason=
        "analysis cache, recomputed from the CFG by Procdesc (create_node counts nodes; \
         wto/loop_heads computed on demand)"
    ; cite= "Procdesc.ml" }
  ; { typ= "Procdesc.t"
    ; member= "loop_heads"
    ; cls= Derived
    ; reason=
        "analysis cache, recomputed from the CFG by Procdesc (create_node counts nodes; \
         wto/loop_heads computed on demand)"
    ; cite= "Procdesc.ml" }
  ; { typ= "Procdesc.t"
    ; member= "wto"
    ; cls= Derived
    ; reason=
        "analysis cache, recomputed from the CFG by Procdesc (create_node counts nodes; \
         wto/loop_heads computed on demand)"
    ; cite= "Procdesc.ml" }
  ; { typ= "Procname.CSharp.kind"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/integration/CaptureSILJson.ml" }
  ; { typ= "Procname.CSharp.t"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/integration/CaptureSILJson.ml" }
  ; { typ= "Procname.t"
    ; member= "Block"
    ; cls= Missing
    ; reason=
        "pending the owner's field-coverage card: printed but not read back; print side matches it \
         under a catch-all in TextualOfSil.ModuleBridge.declare_java_classes, \
         TextualOfSil.ModuleBridge.of_sil, TextualOfSil.ProcDeclBridge.c_unique_name"
    ; cite= "set by clang (ObjC blocks)" }
  ; { typ= "Procname.t"
    ; member= "CSharp"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures; print side matches it under a catch-all in \
         TextualOfSil.ModuleBridge.declare_java_classes, TextualOfSil.ModuleBridge.of_sil, \
         TextualOfSil.ProcDeclBridge.c_unique_name"
    ; cite= "Procname.ml" }
  ; { typ= "Procname.t"
    ; member= "Erlang"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures; print side matches it under a catch-all in \
         TextualOfSil.ModuleBridge.declare_java_classes, TextualOfSil.ModuleBridge.of_sil, \
         TextualOfSil.ProcDeclBridge.c_unique_name"
    ; cite= "Procname.ml" }
  ; { typ= "Pvar.pvar_kind"
    ; member= "Callee_var"
    ; cls= Not_applicable
    ; reason= "made by the analyses (biabduction/footprint), never by a capture"
    ; cite= "Pvar.ml" }
  ; { typ= "Pvar.pvar_kind"
    ; member= "Abduced_retvar"
    ; cls= Not_applicable
    ; reason= "made by the analyses (biabduction/footprint), never by a capture"
    ; cite= "Pvar.ml" }
  ; { typ= "Pvar.pvar_kind"
    ; member= "Abduced_ref_param"
    ; cls= Not_applicable
    ; reason= "made by the analyses (biabduction/footprint), never by a capture"
    ; cite= "Pvar.ml" }
  ; { typ= "Pvar.pvar_kind"
    ; member= "Seed_var"
    ; cls= Not_applicable
    ; reason= "made by the analyses (biabduction/footprint), never by a capture"
    ; cite= "Pvar.ml" }
  ; { typ= "Pvar.t"
    ; member= "pv_hash"
    ; cls= Derived
    ; reason= "hash of the name, recomputed by Pvar.mk / mk_global"
    ; cite= "Pvar.ml" }
  ; { typ= "Pvar.t"
    ; member= "pv_tmp_id"
    ; cls= Not_applicable
    ; reason=
        "only frontend temporaries created through Pvar.mk_tmp carry an id used by the clang/java \
         frontends while translating; not read after capture by analyses"
    ; cite= "Pvar.ml" }
  ; { typ= "Pvar.t"
    ; member= "pv_is_syntactic"
    ; cls= Derived
    ; reason= "true for every source variable Pvar.mk makes; false only for analysis-made pvars"
    ; cite= "Pvar.ml:264" }
  ; { typ= "PythonClassName.builtin_closure"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/python" }
  ; { typ= "PythonClassName.builtin_type"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/python" }
  ; { typ= "PythonClassName.t"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/python" }
  ; { typ= "PythonClassName.t.ClassCompanion"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/python" }
  ; { typ= "PythonClassName.t.ClassInstance"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/python" }
  ; { typ= "PythonClassName.t.ModuleAttribute"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/python" }
  ; { typ= "PythonProcname.builtin"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/python" }
  ; { typ= "PythonProcname.t"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/python" }
  ; { typ= "PythonProcname.t.Regular"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/python" }
  ; { typ= "SourceFile.t"
    ; member= "HashedBuckOut"
    ; cls= Derived
    ; reason=
        "printed as a path string (SourceFile.to_string), read back by SourceFile.create from the \
         path, which picks the constructor again; print side matches it under a catch-all in \
         TextualOfSil.ModuleBridge.of_sil"
    ; cite=
        "TextualOfSil.ml@53309a915fd ModuleBridge.of_sil; TextualSil.ml@53309a915fd \
         SourceFile.create" }
  ; { typ= "SourceFile.t"
    ; member= "Invalid"
    ; cls= Derived
    ; reason=
        "printed as a path string (SourceFile.to_string), read back by SourceFile.create from the \
         path, which picks the constructor again; print side matches it under a catch-all in \
         TextualOfSil.ModuleBridge.of_sil"
    ; cite=
        "TextualOfSil.ml@53309a915fd ModuleBridge.of_sil; TextualSil.ml@53309a915fd \
         SourceFile.create" }
  ; { typ= "SourceFile.t"
    ; member= "Absolute"
    ; cls= Derived
    ; reason=
        "printed as a path string (SourceFile.to_string), read back by SourceFile.create from the \
         path, which picks the constructor again; print side matches it under a catch-all in \
         TextualOfSil.ModuleBridge.of_sil"
    ; cite=
        "TextualOfSil.ml@53309a915fd ModuleBridge.of_sil; TextualSil.ml@53309a915fd \
         SourceFile.create" }
  ; { typ= "SourceFile.t"
    ; member= "RelativeProjectRoot"
    ; cls= Derived
    ; reason=
        "printed as a path string (SourceFile.to_string), read back by SourceFile.create from the \
         path, which picks the constructor again; print side matches it under a catch-all in \
         TextualOfSil.ModuleBridge.of_sil"
    ; cite=
        "TextualOfSil.ml@53309a915fd ModuleBridge.of_sil; TextualSil.ml@53309a915fd \
         SourceFile.create" }
  ; { typ= "SourceFile.t"
    ; member= "RelativeProjectRootAndWorkspace"
    ; cls= Derived
    ; reason=
        "printed as a path string (SourceFile.to_string), read back by SourceFile.create from the \
         path, which picks the constructor again; print side matches it under a catch-all in \
         TextualOfSil.ModuleBridge.of_sil"
    ; cite=
        "TextualOfSil.ml@53309a915fd ModuleBridge.of_sil; TextualSil.ml@53309a915fd \
         SourceFile.create" }
  ; { typ= "SourceFile.t.Invalid"
    ; member= "ml_source_file"
    ; cls= Derived
    ; reason= "as SourceFile.t: a path string re-parsed by SourceFile.create"
    ; cite= "SourceFile.ml" }
  ; { typ= "SourceFile.t.RelativeProjectRootAndWorkspace"
    ; member= "workspace_rel_root"
    ; cls= Derived
    ; reason= "as SourceFile.t: a path string re-parsed by SourceFile.create"
    ; cite= "SourceFile.ml" }
  ; { typ= "SourceFile.t.RelativeProjectRootAndWorkspace"
    ; member= "rel_path"
    ; cls= Derived
    ; reason= "as SourceFile.t: a path string re-parsed by SourceFile.create"
    ; cite= "SourceFile.ml" }
  ; { typ= "Struct.ClassInfo.t"
    ; member= "NoInfo"
    ; cls= Derived
    ; reason=
        "the reader writes NoInfo for a struct without class info; print side matches it under a \
         catch-all in TextualOfSil.StructBridge.of_hack_class_info"
    ; cite= "TextualSil.ml@53309a915fd:1118" }
  ; { typ= "Struct.ClassInfo.t.JavaClassInfo"
    ; member= "kind"
    ; cls= Missing
    ; reason=
        "pending the owner's field-coverage card: always read back as NormalClass; \
         Interface/AbstractClass dropped"
    ; cite= "TextualSil.ml@53309a915fd StructBridge.to_java_class_info" }
  ; { typ= "Struct.field"
    ; member= "objc_property_attributes"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/cField_decl.ml:90" }
  ; { typ= "Struct.hack_class_kind"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "hackc textual" }
  ; { typ= "Struct.java_class_kind"
    ; member= "Interface"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by java/jTransType.ml:212" }
  ; { typ= "Struct.java_class_kind"
    ; member= "AbstractClass"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by java/jTransType.ml" }
  ; { typ= "Struct.java_class_kind"
    ; member= "NormalClass"
    ; cls= Derived
    ; reason= "the reader always writes NormalClass (Interface/AbstractClass: MISSING)"
    ; cite= "TextualSil.ml@53309a915fd StructBridge.to_java_class_info" }
  ; { typ= "Struct.objc_property_attribute"
    ; member= "Copy"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by see Struct.field.objc_property_attributes" }
  ; { typ= "Struct.objc_property_attribute"
    ; member= "Strong"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by see Struct.field.objc_property_attributes" }
  ; { typ= "Struct.objc_property_attribute"
    ; member= "Weak"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by see Struct.field.objc_property_attributes" }
  ; { typ= "Struct.t"
    ; member= "statics"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card: printed but not read back"
    ; cite=
        "set by java/jTransType.ml:229,245 (Java static fields); clang/CType_decl.ml:947 (always \
         [])" }
  ; { typ= "Struct.t"
    ; member= "objc_protocols"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/cType_to_sil_type.ml:113" }
  ; { typ= "Struct.t"
    ; member= "exported_objc_methods"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang/objcInterface_decl.ml:82" }
  ; { typ= "Struct.tenv_method"
    ; member= "llvm_offset"
    ; cls= Not_applicable
    ; reason= "the vtable offset of the Swift/LLVM frontend"
    ; cite= "TextualSil.ml@53309a915fd:1002" }
  ; { typ= "Subtype.kind"
    ; member= "CAST"
    ; cls= Derived
    ; reason=
        "the Java cast/instanceof builtins carry the subtype kind; the reader rebuilds it with \
         Subtype.subtypes_cast / subtypes_instof / exact"
    ; cite= "TextualSil.ml@53309a915fd ExpBridge" }
  ; { typ= "Subtype.kind"
    ; member= "INSTOF"
    ; cls= Derived
    ; reason=
        "the Java cast/instanceof builtins carry the subtype kind; the reader rebuilds it with \
         Subtype.subtypes_cast / subtypes_instof / exact"
    ; cite= "TextualSil.ml@53309a915fd ExpBridge" }
  ; { typ= "Subtype.kind"
    ; member= "NORMAL"
    ; cls= Derived
    ; reason=
        "the Java cast/instanceof builtins carry the subtype kind; the reader rebuilds it with \
         Subtype.subtypes_cast / subtypes_instof / exact"
    ; cite= "TextualSil.ml@53309a915fd ExpBridge" }
  ; { typ= "Subtype.t'"
    ; member= "Exact"
    ; cls= Derived
    ; reason=
        "Sizeof subtype: the reader writes Subtype.exact; Subtypes is made by the Java frontend \
         for new arrays of a type"
    ; cite= "TextualSil.ml@53309a915fd:1333" }
  ; { typ= "Subtype.t'"
    ; member= "Subtypes"
    ; cls= Not_applicable
    ; reason=
        "set by the Java frontend (jTrans.ml:660 subtypes) for sizeof of object types; not \
         printed: see MISSING note"
    ; cite= "java/jTrans.ml:660" }
  ; { typ= "SwiftClassName.t"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/llvm (Swift)" }
  ; { typ= "SwiftProcname.builtin"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/llvm (Swift)" }
  ; { typ= "SwiftProcname.t.ClassMethod"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/llvm (Swift)" }
  ; { typ= "SwiftProcname.t.Function"
    ; member= "*"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "infer/src/llvm (Swift)" }
  ; { typ= "Typ.desc"
    ; member= "TVar"
    ; cls= Not_applicable
    ; reason=
        "type variables are made by the Hack frontend only; print side matches it under a \
         catch-all in TextualJavaName.suffix_of_parameters, \
         TextualOfSil.ModuleBridge.declare_c_structs_named_by_type, \
         TextualOfSil.ModuleBridge.declare_java_classes"
    ; cite= "Typ.ml" }
  ; { typ= "Typ.desc.Tarray"
    ; member= "stride"
    ; cls= Derived
    ; reason=
        "recomputed on read: a C array gets the stride of its element type (Textual has no layout \
         syntax)"
    ; cite= "TextualSil.ml@53309a915fd:512" }
  ; { typ= "Typ.name"
    ; member= "CSharpClass"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "Typ.ml" }
  ; { typ= "Typ.name"
    ; member= "ErlangType"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "Typ.ml" }
  ; { typ= "Typ.name"
    ; member= "ObjcClass"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card: printed but not read back"
    ; cite= "set by clang ObjC classes" }
  ; { typ= "Typ.name"
    ; member= "ObjcProtocol"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card: printed but not read back"
    ; cite= "set by clang ObjC protocols" }
  ; { typ= "Typ.name"
    ; member= "ObjcBlock"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card: printed but not read back"
    ; cite= "set by clang blocks" }
  ; { typ= "Typ.name"
    ; member= "CFunction"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card: printed but not read back"
    ; cite= "set by clang (C function names as types, Typ.Name.CFunction)" }
  ; { typ= "Typ.name"
    ; member= "SwiftClosure"
    ; cls= Not_applicable
    ; reason=
        "only the Python/Swift/Erlang/Hack/C# frontends build it; they are not C/C++/ObjC/Java \
         captures"
    ; cite= "Typ.ml" }
  ; { typ= "Typ.objc_block_sig"
    ; member= "class_name"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang blocks" }
  ; { typ= "Typ.objc_block_sig"
    ; member= "name"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang blocks" }
  ; { typ= "Typ.objc_block_sig"
    ; member= "mangled"
    ; cls= Missing
    ; reason= "pending the owner's field-coverage card"
    ; cite= "set by clang blocks" }
  ; { typ= "WeakTopologicalOrder.Partition.t"
    ; member= "Empty"
    ; cls= Derived
    ; reason= "the WTO is an analysis-time cache of Procdesc.t.wto"
    ; cite= "WeakTopologicalOrder.ml" }
  ; { typ= "WeakTopologicalOrder.Partition.t"
    ; member= "Node"
    ; cls= Derived
    ; reason= "the WTO is an analysis-time cache of Procdesc.t.wto"
    ; cite= "WeakTopologicalOrder.ml" }
  ; { typ= "WeakTopologicalOrder.Partition.t"
    ; member= "Component"
    ; cls= Derived
    ; reason= "the WTO is an analysis-time cache of Procdesc.t.wto"
    ; cite= "WeakTopologicalOrder.ml" }
  ; { typ= "WeakTopologicalOrder.Partition.t.Component"
    ; member= "head"
    ; cls= Derived
    ; reason= "part of the WTO cache"
    ; cite= "WeakTopologicalOrder.ml" }
  ; { typ= "WeakTopologicalOrder.Partition.t.Component"
    ; member= "rest"
    ; cls= Derived
    ; reason= "part of the WTO cache"
    ; cite= "WeakTopologicalOrder.ml" }
  ; { typ= "WeakTopologicalOrder.Partition.t.Component"
    ; member= "next"
    ; cls= Derived
    ; reason= "part of the WTO cache"
    ; cite= "WeakTopologicalOrder.ml" }
  ; { typ= "WeakTopologicalOrder.Partition.t.Node"
    ; member= "node"
    ; cls= Derived
    ; reason= "part of the WTO cache"
    ; cite= "WeakTopologicalOrder.ml" }
  ; { typ= "WeakTopologicalOrder.Partition.t.Node"
    ; member= "next"
    ; cls= Derived
    ; reason= "part of the WTO cache"
    ; cite= "WeakTopologicalOrder.ml" } ]


(** The SIL types a procedure and the type environment reach that IR keeps abstract and gives no
    record view of ([Procdesc.View] and [Procdesc.Node.View] are taken apart in TextualSilCoverage),
    each with why a member added to it cannot be dropped silently. *)
let abstract_types : (string * string) list =
  [ ( "Pvar.t"
    , "built only through Pvar.mk / Pvar.mk_global_exhaustive (every argument required) on read; \
       pv_hash and pv_is_syntactic are recomputed, pv_tmp_id is the frontends' own" )
  ; ( "Pvar.pvar_kind"
    , "a global's facts are the arguments of Pvar.mk_global_exhaustive; the other kinds are a \
       local (Pvar.mk) or made by the analyses" )
  ; ( "Typ.type_quals"
    , "built through Typ.mk_type_quals_exhaustive (every qualifier required) on read and read \
       through one accessor per qualifier on print" )
  ; ( "Procname.Java.t"
    , "built through Procname.make_java, whose arguments are all required, and printed through its \
       accessors" )
  ; ( "Mangled.t"
    , "a name: printed as its string (Mangled.to_string_full) and read back by Mangled.from_string"
    )
  ; ("SourceFile.t", "a path: printed as its string and read back by SourceFile.create")
  ; ( "Ident.t"
    , "printed as its stamp, nN, and read back as Ident.create knormal N: the export renumbers \
       idents" )
  ; ("Ident.kind", "see Ident.t: the export makes every ident a normal one")
  ; ("Ident.Name.t", "follows from the ident's kind")
  ; ( "IntLit.t"
    , "printed as the literal's value and read back by IntLit.of_big_int; its signedness is listed \
       Missing" )
  ; ("IntLit.signedness", "see IntLit.t")
  ; ("IntLit.pointerness", "the null pointer constant is written null and read back as IntLit.null")
  ; ( "Fieldname.t"
    , "a field's class and name are printed and read back by Fieldname.make; its other members are \
       Swift and Objective-C capture facts (Not_applicable)" )
  ; ("JavaClassName.t", "printed as the class name string and re-split by JavaClassName.from_string")
  ; ("Instrs.t", "the representation of a node's instruction list, rebuilt by Instrs.of_list")
  ; ("Instrs.not_reversed", "a phantom index of Instrs.t")
  ; ("Subtype.t'", "rebuilt on read from the Java builtin that carries it (Subtype.exact / ...)")
  ; ("Subtype.kind", "see Subtype.t'")
  ; ("Procname.CSharp.t", "C# only (Not_applicable)")
  ; ("CSharpClassName.t", "C# only (Not_applicable)")
  ; ("HackClassName.t", "Hack only (Not_applicable)")
  ; ("SwiftClassName.t", "Swift only (Not_applicable)") ]


(** IR and IBase functions with optional arguments that TextualSil applies, each with why the
    optional arguments cannot silently default a member it should carry. A constructor of a SIL
    record has an [_exhaustive] version with every argument required, or the reader builds the
    record itself. *)
let optional_argument_functions : (string * string) list =
  [ ( "Fieldname.make"
    , "its optional arguments are Swift and Objective-C capture facts (Not_applicable); a field's \
       class and name are required" )
  ; ("HackClassName.make", "Hack only (Not_applicable)")
  ; ("SwiftClassName.of_string", "Swift only (Not_applicable)")
  ; ( "Procdesc.create_node"
    , "[?id] gives a node the id it has in another capture; the reader numbers nodes as the export \
       does. A node's members are covered by Procdesc.Node.View" )
  ; ( "Procname.C.c"
    , "[?mangled] is given whenever the Textual name carries one; the template arguments are \
       required" )
  ; ( "Pvar.mk"
    , "[?is_syntactic] is true for every variable of the source, the only ones a module names \
       (Pvar.t.pv_is_syntactic is Derived)" )
  ; ( "Tenv.mk_struct"
    , "the reader passes a complete Struct.t literal as [~default], and the class info and source \
       file that are taken from their own arguments" )
  ; ( "Typ.mk"
    , "a Typ.t has two fields, its descriptor (required) and its qualifiers, which the reader \
       gives when a type has qualifier attributes (Typ.mk_type_quals_exhaustive)" )
  ; ( "Typ.mk_array"
    , "an array's length is printed and given back; its stride is recomputed (Typ.desc.Tarray \
       stride is Derived)" )
  ; ("Typ.mk_ptr", "the pointer kind is printed as attributes and given back whenever it is not [*]")
  ; ("SourceFile.create", "builds a path, not a SIL record: [?check_abs_path] is a check")
  ; ("SourceFile.to_string", "not a constructor")
  ; ("Utils.flatten_path", "not a constructor")
  ; ("Utils.with_file_out", "not a constructor") ]


let mem ~typ ~member =
  List.exists all ~f:(fun e ->
      String.equal e.typ typ && (String.equal e.member member || String.equal e.member "*") )
