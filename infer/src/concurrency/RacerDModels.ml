(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging
open ConcurrencyModels

module AnnotationAliases = struct
  let of_json = function
    | `List aliases ->
        List.map ~f:Yojson.Safe.Util.to_string aliases
    | _ ->
        L.(die UserError)
          "Couldn't parse thread-safety annotation aliases; expected list of strings"
end

let make_android_support_template suffix methods =
  let open MethodMatcher in
  [ {default with classname= "android.support.v4.util." ^ suffix; methods}
  ; {default with classname= "androidx.core.util." ^ suffix; methods} ]


let is_csharp_container_write =
  let open MethodMatcher in
  [ { default with
      classname= "System.Collections.Generic.List`1"
    ; methods=
        [ "Add"
        ; "AddRange"
        ; "Clear"
        ; "Insert"
        ; "InsertRange"
        ; "Remove"
        ; "RemoveAll"
        ; "RemoveAt"
        ; "RemoveRange"
        ; "set_Item" ] }
  ; { default with
      classname= "System.Collections.Generic.Dictionary`2"
    ; methods= ["Add"; "Clear"; "Remove"; "TryAdd"; "set_Item"] } ]
  |> of_records


let is_csharp_container_read =
  let open MethodMatcher in
  [ { default with
      classname= "System.Collections.Generic.List`1"
    ; methods=
        [ "BinarySearch"
        ; "Contains"
        ; "CopyTo"
        ; "Equals"
        ; "Exists"
        ; "Find"
        ; "FindAll"
        ; "FindIndex"
        ; "FindLast"
        ; "FindLastIndex"
        ; "GetEnumerator"
        ; "GetHashCode"
        ; "GetRange"
        ; "IndexOf"
        ; "LastIndexOf"
        ; "MemberwiseClone"
        ; "ToArray"
        ; "TrueForAll"
        ; "get_Item"
        ; "get_Count" ] }
  ; { default with
      classname= "System.Collections.Generic.Dictionary`2"
    ; methods=
        [ "ContainsKey"
        ; "ContainsValue"
        ; "Equals"
        ; "GetHashCode"
        ; "TryGetValue"
        ; "get_Item"
        ; "get_Count" ] } ]
  |> of_records


let is_java_container_write =
  let matcher =
    let open MethodMatcher in
    let array_methods =
      ["append"; "clear"; "delete"; "put"; "remove"; "removeAt"; "removeAtRange"; "setValueAt"]
    in
    (* https://developer.android.com/reference/androidx/core/util/Pools.SimplePool *)
    make_android_support_template "Pools$SimplePool" ["acquire"; "release"]
    (* https://developer.android.com/reference/android/support/v4/util/SimpleArrayMap *)
    @ make_android_support_template "SimpleArrayMap"
        ["clear"; "ensureCapacity"; "put"; "putAll"; "remove"; "removeAt"; "setValueAt"]
    (* https://developer.android.com/reference/android/support/v4/util/SparseArrayCompat *)
    @ make_android_support_template "SparseArrayCompat" array_methods
    @
    (* https://developer.android.com/reference/android/util/SparseArray *)
    [ {default with classname= "android.util.SparseArray"; methods= array_methods}
    ; (* https://docs.oracle.com/javase/8/docs/api/java/util/List.html
         Only methods not in parent interface [Collection] are listed *)
      {default with classname= "java.util.List"; methods= ["replaceAll"; "retainAll"; "set"; "sort"]}
    ; (* https://docs.oracle.com/javase/8/docs/api/java/util/Map.html *)
      { default with
        classname= "java.util.Map"
      ; methods=
          ["clear"; "merge"; "put"; "putAll"; "putIfAbsent"; "remove"; "replace"; "replaceAll"] }
    ; (* https://docs.oracle.com/javase/8/docs/api/java/util/Collection.html *)
      { default with
        classname= "java.util.Collection"
      ; methods= ["add"; "addAll"; "clear"; "remove"; "removeAll"; "removeIf"] }
    ; (* https://docs.oracle.com/javase/8/docs/api/javax/crypto/Mac.html *)
      {default with classname= "javax.crypto.Mac"; methods= ["update"; "init"; "doFinal"]} ]
    |> of_records
  in
  fun tenv (pn : Procname.t) ->
    match pn with
    | Java java_pn ->
        (not (Procname.Java.is_static java_pn)) && matcher tenv pn []
    | _ ->
        L.die InternalError "is_java_container_write called with a non-Java procname.@\n"


let is_java_container_read =
  let matcher =
    let open MethodMatcher in
    let array_methods =
      ["clone"; "get"; "indexOfKey"; "indexOfValue"; "keyAt"; "size"; "valueAt"]
    in
    (* https://developer.android.com/reference/android/support/v4/util/SimpleArrayMap *)
    make_android_support_template "SimpleArrayMap"
      [ "containsKey"
      ; "containsValue"
      ; "get"
      ; "hashCode"
      ; "indexOfKey"
      ; "isEmpty"
      ; "keyAt"
      ; "size"
      ; "valueAt" ]
    (* https://developer.android.com/reference/android/support/v4/util/SparseArrayCompat *)
    @ make_android_support_template "SparseArrayCompat" array_methods
    @
    (* https://developer.android.com/reference/android/util/SparseArray *)
    [ {default with classname= "android.util.SparseArray"; methods= array_methods}
    ; (* https://docs.oracle.com/javase/8/docs/api/java/util/List.html
         Only methods not in parent interface [Collection] are listed *)
      { default with
        classname= "java.util.List"
      ; methods= ["get"; "indexOf"; "isEmpty"; "lastIndexOf"; "listIterator"] }
    ; (* https://docs.oracle.com/javase/8/docs/api/java/util/Map.html *)
      { default with
        classname= "java.util.Map"
      ; methods=
          [ "compute"
          ; "computeIfAbsent"
          ; "computeIfPresent"
          ; "containsKey"
          ; "containsValue"
          ; "entrySet"
          ; "equals"
          ; "forEach"
          ; "get"
          ; "getOrDefault"
          ; "hashCode"
          ; "isEmpty"
          ; "keySet"
          ; "size"
          ; "values" ] }
    ; (* https://docs.oracle.com/javase/8/docs/api/java/util/Collection.html *)
      { default with
        classname= "java.util.Collection"
      ; methods=
          [ "contains"
          ; "containsAll"
          ; "equals"
          ; "get"
          ; "hashCode"
          ; "isEmpty"
          ; "iterator"
          ; "parallelStream"
          ; "size"
          ; "spliterator"
          ; "stream"
          ; "toArray" ] }
    ; (* https://docs.oracle.com/javase/8/docs/api/javax/crypto/Mac.html *)
      {default with classname= "javax.crypto.Mac"; methods= ["doFinal"]} ]
    |> of_records
  in
  fun tenv (pn : Procname.t) ->
    match pn with
    | Java java_pn ->
        (not (Procname.Java.is_static java_pn)) && matcher tenv pn []
    | _ ->
        L.die InternalError "is_java_container_read called with a non-Java procname.@\n"


(** Standard library classes whose member functions are modelled as accesses to the receiver. *)
let cpp_containers =
  [ "std::basic_string"
  ; "std::deque"
  ; "std::flat_map"
  ; "std::flat_multimap"
  ; "std::flat_multiset"
  ; "std::flat_set"
  ; "std::forward_list"
  ; "std::list"
  ; "std::map"
  ; "std::multimap"
  ; "std::multiset"
  ; "std::priority_queue"
  ; "std::queue"
  ; "std::set"
  ; "std::stack"
  ; "std::unordered_map"
  ; "std::unordered_multimap"
  ; "std::unordered_multiset"
  ; "std::unordered_set"
  ; "std::vector" ]


(** Non-const member functions of [cpp_containers] that do not modify the container. The C++
    standard library guarantees that calling them concurrently with each other or with const member
    functions is not a data race, as for the non-const [begin], [find] and [at]. Also includes the
    non-const accessors of [std::forward_list] and of the container adaptors. *)
let cpp_container_non_mutating_methods =
  [ "at"
  ; "back"
  ; "before_begin"
  ; "begin"
  ; "data"
  ; "end"
  ; "equal_range"
  ; "find"
  ; "front"
  ; "lower_bound"
  ; "rbegin"
  ; "rend"
  ; "top"
  ; "upper_bound" ]


type cpp_container_access = CppContainerRead | CppContainerWrite [@@deriving equal]

(** Const member functions and [cpp_container_non_mutating_methods] of [cpp_containers] read the
    container. Their other non-static member functions, except constructors and destructors, may
    modify it, so calling them concurrently with any other member function is a data race. The
    subscript operator of maps inserts missing keys, so it is a write. The subscript operator of any
    other class is assumed to be a read. *)
let get_cpp_container_access =
  let container_matcher = QualifiedCppName.Match.of_fuzzy_qual_names cpp_containers in
  let map_matcher =
    QualifiedCppName.Match.of_fuzzy_qual_names ["std::flat_map"; "std::map"; "std::unordered_map"]
  in
  let is_subscript_operator method_name = String.equal method_name "operator[]" in
  fun (pname : Procname.t) ->
    match pname with
    | ObjC_Cpp {kind= CPPMethod _; class_name; method_name}
      when QualifiedCppName.Match.match_qualifiers container_matcher (Typ.Name.qual_name class_name)
      ->
        (* drop the template arguments of member templates such as heterogeneous [find] *)
        let method_name =
          String.lsplit2 method_name ~on:'<' |> Option.value_map ~f:fst ~default:method_name
        in
        if is_subscript_operator method_name then
          if QualifiedCppName.Match.match_qualifiers map_matcher (Typ.Name.qual_name class_name)
          then Some CppContainerWrite
          else Some CppContainerRead
        else if List.mem ~equal:String.equal cpp_container_non_mutating_methods method_name then
          Some CppContainerRead
        else
          Attributes.load pname
          |> Option.bind ~f:(fun {ProcAttributes.clang_method_kind; is_cpp_const_member_fun} ->
              Option.some_if
                (ClangMethodKind.equal clang_method_kind CPP_INSTANCE)
                (if is_cpp_const_member_fun then CppContainerRead else CppContainerWrite) )
    | _ ->
        Option.some_if (is_subscript_operator (Procname.get_method pname)) CppContainerRead


let is_cpp_container_access access pname =
  Option.exists (get_cpp_container_access pname) ~f:(equal_cpp_container_access access)


let is_container_write tenv pn =
  match (pn : Procname.t) with
  | CSharp _ ->
      is_csharp_container_write tenv pn []
  | Java _ ->
      is_java_container_write tenv pn
  | ObjC_Cpp _ | C _ ->
      is_cpp_container_access CppContainerWrite pn
  | _ ->
      false


let is_container_read tenv pn =
  match (pn : Procname.t) with
  | CSharp _ ->
      is_csharp_container_read tenv pn []
  | Java _ ->
      is_java_container_read tenv pn
  | ObjC_Cpp _ | C _ | Rust _ ->
      is_cpp_container_access CppContainerRead pn
  | Erlang _ | Hack _ | Block _ | Python _ | Swift _ ->
      false


let has_return_annot predicate pn = Annotations.pname_has_return_annot pn predicate

let is_functional pname =
  let is_annotated_functional = has_return_annot Annotations.ia_is_functional in
  let is_modeled_functional = function
    | Procname.Java java_pname -> (
      match (Procname.Java.get_class_name java_pname, Procname.Java.get_method java_pname) with
      | "android.content.res.Resources", method_name ->
          (* all methods of Resources are considered @Functional except for the ones in this
             block list *)
          let non_functional_resource_methods =
            [ "getAssets"
            ; "getConfiguration"
            ; "getSystem"
            ; "newTheme"
            ; "openRawResource"
            ; "openRawResourceFd" ]
          in
          not (List.mem ~equal:String.equal non_functional_resource_methods method_name)
      | _ ->
          false )
    | _ ->
        false
  in
  is_annotated_functional pname || is_modeled_functional pname


let nsobject = Typ.Name.Objc.from_qual_name (QualifiedCppName.of_qual_string "NSObject")

let acquires_ownership pname tenv =
  let is_nsobject_init = function
    | Procname.ObjC_Cpp {kind= Procname.ObjC_Cpp.ObjCInstanceMethod; method_name= "init"; class_name}
      ->
        Typ.Name.equal class_name nsobject
    | _ ->
        false
  in
  let is_allocation pn =
    Procname.equal pn BuiltinDecl.__new
    || Procname.equal pn BuiltinDecl.__new_array
    || is_nsobject_init pn
  in
  (* identify library functions that maintain ownership invariants behind the scenes *)
  let is_owned_in_library = function
    | Procname.Java java_pname -> (
      match (Procname.Java.get_class_name java_pname, Procname.Java.get_method java_pname) with
      | "javax.inject.Provider", "get" ->
          (* in dependency injection, the library allocates fresh values behind the scenes *)
          true
      | ("java.lang.Class" | "java.lang.reflect.Constructor"), "newInstance" ->
          (* reflection can perform allocations *)
          true
      | "java.lang.Object", "clone" ->
          (* cloning is like allocation *)
          true
      | "java.lang.ThreadLocal", "get" ->
          (* ThreadLocal prevents sharing between threads behind the scenes *)
          true
      | ("android.app.Activity" | "android.view.View"), "findViewById" ->
          (* assume findViewById creates fresh View's (note: not always true) *)
          true
      | ( ( "android.support.v4.util.Pools$Pool"
          | "android.support.v4.util.Pools$SimplePool"
          | "android.support.v4.util.Pools$SynchronizedPool"
          | "androidx.core.util.Pools$Pool"
          | "androidx.core.util.Pools$SimplePool"
          | "androidx.core.util.Pools$SynchronizedPool" )
        , "acquire" ) ->
          (* a pool should own all of its objects *)
          true
      | _ ->
          false )
    | _ ->
        false
  in
  is_allocation pname || is_owned_in_library pname
  || PatternMatch.override_exists is_owned_in_library tenv pname


(* return true if the given procname boxes a primitive type into a reference type *)
let is_box = function
  | Procname.Java java_pname -> (
    match (Procname.Java.get_class_name java_pname, Procname.Java.get_method java_pname) with
    | ( ( "java.lang.Boolean"
        | "java.lang.Byte"
        | "java.lang.Char"
        | "java.lang.Double"
        | "java.lang.Float"
        | "java.lang.Integer"
        | "java.lang.Long"
        | "java.lang.Short" )
      , "valueOf" ) ->
        true
    | _ ->
        false )
  | _ ->
      false


(* Methods in @ThreadConfined classes and methods annotated with @ThreadConfined are assumed to all
   run on the same thread. For the moment we won't warn on accesses resulting from use of such
   methods at all. In future we should account for races between these methods and methods from
   completely different classes that don't necessarily run on the same thread as the confined
   object. *)
let is_thread_confined_method tenv pname =
  ConcurrencyModels.find_override_or_superclass_annotated Annotations.ia_is_thread_confined tenv
    pname
  |> Option.is_some


(* Framework entry points whose CONTRACT is that the framework calls them back on one thread, so
   they cannot run concurrently with themselves. Without this, any lock a callback takes promotes
   its own later accesses to AnyThread (RacerDDomain.update_for_lock_use, which fires on release
   too) and the callback is then reported as racing with itself on a field no other thread ever
   touches.

   This says exactly what @ThreadConfined says, read from an API contract instead of an
   annotation, and it carries the same caveat as @ThreadConfined: it states that a method does
   not race with ITSELF, not that two instances living on two different threads cannot share
   state. A method here still races with any OTHER method that is not confined, which is what
   keeps a confined callback reported against an unconfined public sibling.

   Each entry must be a guarantee of the API, not a convention observed at some call site: a
   framework we do not model keeps reporting, so a missing entry is conservative, while a wrong
   entry silences real races. *)
let is_confined_callback =
  let open MethodMatcher in
  [ (* A Handler is bound to one Looper when it is constructed and dispatches to it serially,
       whichever Looper that is. *)
    { default with
      search_superclasses= true
    ; classname= "android.os.Handler"
    ; methods= ["handleMessage"; "dispatchMessage"] }
  ; { default with
      search_superclasses= true
    ; classname= "android.os.Handler$Callback"
    ; methods= ["handleMessage"] }
    (* StateMachine owns an SmHandler on a single thread and runs every State callback there. *)
  ; { default with
      search_superclasses= true
    ; classname= "com.android.internal.util.State"
    ; methods= ["enter"; "exit"; "processMessage"] }
    (* WorkManager constructs a fresh Worker for each run and calls it once on that instance, so
       one instance's fields are never touched by two threads. @WorkerThread says the opposite of
       what it looks like: it names a background thread, not a shared one. *)
  ; {default with search_superclasses= true; classname= "androidx.work.Worker"; methods= ["doWork"]}
  ; { default with
      search_superclasses= true
    ; classname= "androidx.work.ListenableWorker"
    ; methods= ["startWork"] }
    (* ExoPlayer drives a Renderer only from the playback thread. *)
  ; { default with
      search_superclasses= true
    ; classname= "com.google.android.exoplayer2.Renderer"
    ; methods=
        [ "render"
        ; "onPositionReset"
        ; "onEnabled"
        ; "onDisabled"
        ; "onStarted"
        ; "onStopped"
        ; "setCurrentStreamFinal" ] } ]
  |> of_records


let is_confined_by_contract tenv pname = is_confined_callback tenv pname []

let threadsafe_annotations =
  Annotations.thread_safe :: AnnotationAliases.of_json Config.threadsafe_aliases


(* returns true if the annotation is @ThreadSafe, @ThreadSafe(enableChecks = true), or is defined
   as an alias of @ThreadSafe in a .inferconfig file. *)
let is_thread_safe item_annot =
  let f (annot : Annot.t) =
    List.exists ~f:(Annotations.annot_ends_with annot) threadsafe_annotations
    &&
    match annot.Annot.parameters with
    | [Annot.{name= Some "enableChecks"; value= Bool false}] ->
        false
    | _ ->
        true
  in
  List.exists ~f item_annot


(* returns true if the annotation is @ThreadSafe(enableChecks = false) *)
let is_assumed_thread_safe item_annot =
  let f annot =
    Annotations.annot_ends_with annot Annotations.thread_safe
    &&
    match annot.Annot.parameters with
    | [Annot.{name= Some "enableChecks"; value= Bool false}] ->
        true
    | _ ->
        false
  in
  List.exists ~f item_annot


let is_assumed_thread_safe tenv pname =
  ConcurrencyModels.find_override_or_superclass_annotated is_assumed_thread_safe tenv pname
  |> Option.is_some


(* return true if we should compute a summary for the procedure. if this returns false, we won't
         analyze the procedure or report any warnings on it *)
let should_analyze_proc =
  (* holds of procedure names which should not be analyzed in order to avoid known sources of
     inaccuracy *)
  let should_skip =
    let matcher =
      lazy
        (QualifiedCppName.Match.of_fuzzy_qual_names ~prefix:true
           [ "folly::AtomicStruct"
           ; "folly::fbstring_core"
           ; "folly::Future"
           ; "folly::futures"
           ; "folly::LockedPtr"
           ; "folly::Optional"
           ; "folly::Promise"
           ; "folly::ThreadLocal"
           ; "folly::detail::SingletonHolder"
           ; "std::atomic"
           ; (* libc++ and libstdc++ define most [std::atomic] members in [std::__atomic_base] *)
             "std::__atomic"
           ; "std::vector" ] )
    in
    function
    | Procname.ObjC_Cpp _ as pname ->
        QualifiedCppName.Match.match_qualifiers (Lazy.force matcher) (Procname.get_qualifiers pname)
    | Procname.Java java_pname ->
        Procname.Java.is_autogen_method java_pname
        || Typ.Name.Java.is_external (Procname.Java.get_class_type_name java_pname)
    | _ ->
        false
  in
  fun tenv pn ->
    (not (should_skip pn))
    && (not (FbThreadSafety.is_logging_method pn))
    && not (is_assumed_thread_safe tenv pn)


let get_guard_destructor_lock_count =
  let matcher = QualifiedCppName.Match.of_fuzzy_qual_names ["std::scoped_lock::~scoped_lock"] in
  fun pname ->
    if QualifiedCppName.Match.match_qualifiers matcher (Procname.get_qualifiers pname) then
      match Procname.get_class_type_name pname with
      | Some (Typ.CppClass {template_spec_info= Template {args}}) ->
          List.length args
      | _ ->
          1
    else 1


let get_current_class_and_threadsafe_superclasses tenv pname =
  get_current_class_and_annotated_superclasses is_thread_safe tenv pname


let is_thread_safe_method pname tenv =
  Config.racerd_always_report_java
  ||
  match find_override_or_superclass_annotated is_thread_safe tenv pname with
  | Some (DirectlyAnnotated | Override _) ->
      true
  | _ ->
      false


let is_marked_thread_safe pname tenv =
  ((* current class not marked [@NotThreadSafe] *)
   not
     (PatternMatch.Java.check_current_class_attributes Annotations.ia_is_not_thread_safe tenv pname) )
  && ConcurrencyModels.find_override_or_superclass_annotated is_thread_safe tenv pname
     |> Option.is_some


let is_safe_access (access : 'a MemoryAccess.t) prefix_exp tenv =
  match (access, HilExp.AccessExpression.get_typ prefix_exp tenv) with
  | ( MemoryAccess.FieldAccess fieldname
    , Some ({Typ.desc= Tstruct typename} | {desc= Tptr ({desc= Tstruct typename}, _)}) ) -> (
    match Tenv.lookup tenv typename with
    | Some struct_typ ->
        Annotations.struct_typ_has_annot struct_typ Annotations.ia_is_thread_confined
        || Annotations.field_has_annot fieldname struct_typ Annotations.ia_is_thread_confined
        || Annotations.field_has_annot fieldname struct_typ Annotations.ia_is_volatile
    | None ->
        false )
  | _ ->
      false


(* Deliberately NOT folded into [is_safe_access], which [should_flag_interface_call] also
   consults: a safe receiver there means one fewer unannotated-interface-call access, and the
   object a spill slot points at is the program's, not the coroutine's. *)
let is_continuation_state_access (access : 'a MemoryAccess.t) prefix_exp tenv =
  match (access, HilExp.AccessExpression.get_typ prefix_exp tenv) with
  | ( MemoryAccess.FieldAccess fieldname
    , Some ({Typ.desc= Tstruct typename} | {desc= Tptr ({desc= Tstruct typename}, _)}) ) ->
      PatternMatch.Java.is_kotlin_continuation_state tenv typename fieldname
  | _ ->
      false


(* A local [var] a Kotlin lambda captures is compiled into a [kotlin.jvm.internal.Ref$*] cell, and
   where that cell ends up depends on the lowering. For a plain lambda kotlinc 2.x puts the body in
   a method of the enclosing class and passes the cell as a parameter, so it is a formal and is
   conditionally owned. For a suspending lambda it generates a continuation class holding the cell
   in a field named after the source variable, so reading the variable becomes
   [this.$first.element] -- rooted at the receiver, which is shared state as far as RacerD is
   concerned. The same source then races or not depending on which lowering the compiler picked.

   The cell is a local variable rather than program state, so recognise it and analyse both
   lowerings the same way. Deliberately narrow: the base has to be a generated continuation, so
   this says "a captured local reached from the coroutine that captured it" and not "any Ref".
   Only the cell is confined -- an access made THROUGH a captured object is still an access to the
   program's own state, which is why this matches on the type of the prefix and not on the field
   name of the capture.

   The body of [flow.collect { }] is lowered to neither: kotlinc generates a collector class
   implementing [FlowCollector], holds the cell in a field of it named after the variable and reads
   it in [emit]. Such a field holds a local only when the method creating the collector keeps
   collector and cell to itself, the collector's own methods keep the cell, and every
   implementation of [Flow.collect] the program shows calls [emit] one at a time, which
   [KotlinFlowCollector] checks.

   Ordered so that the free tests come first. This runs on every field access the analysis sees,
   in every language, and both of the real tests cost a lookup: [is_kotlin_coroutine_continuation]
   walks the supers and [get_typ] walks the expression. Matching the receiver as a [JavaClass]
   first rules out every C/C++/ObjC access with a pattern match and no work at all, and [get_typ]
   is reached only for an access whose receiver really is a generated continuation. A collector
   is looked at only for a field named like a kotlinc capture ([$first]) of a class named like an
   anonymous one ([...$2]), both read off the access without a lookup. *)
module KotlinFlowCollector : sig
  val is_anonymous : Typ.Name.t -> bool
  (** the name of a Java class ends in [$N], as an anonymous class's does; allocates nothing. Only a
      cheap filter: nothing is concluded from names. *)

  val confines : Tenv.t -> Typ.Name.t -> Fieldname.t -> bool
  (** [confines tenv collector field] holds when [field] of the [FlowCollector] class [collector]
      holds a cell that is a local variable of the one method creating [collector]:

      - [collector] is a final class with Kotlin's class metadata, from the same Kotlin source file
        as that method, and its constructor is neither public nor protected;
      - every method of every class of the package is captured and, together, they allocate and
        construct [collector] exactly once: at that method, outside any loop, where the collector is
        passed to [Flow.collect] once as the collector and otherwise only copied between local
        variables;
      - the constructor argument that becomes [field] is a cell the method allocates, that fills no
        other argument, reaches no other call, is not read or written from the collector's creation
        on, and is replaced by no other value on a path to the creation;
      - the constructor stores that argument to [field] and does nothing else with it, and nothing
        else stores to [field];
      - in the collector's methods, a cell read from such a field is only read and written, copied
        between local variables and spilled to the state machine of a suspending method, and [this]
        is only used for its own fields, calls to the methods the class declares, [Object]'s
        constructor and that state machine;
      - every [collect(FlowCollector, Continuation)] that a [Flow] class outside kotlinx.coroutines
        declares, in the whole program, is abstract or is captured and passes its collector
        parameter only to [emit] and [Flow.collect], besides dereferencing it, copying it and
        spilling it to the state machine of the method: then each implementation a call to
        [Flow.collect] can reach calls [emit] one at a time, as kotlinx.coroutines documents for its
        own.

      Anything else -- a missing CFG, an uncaptured class in the package, a second construction, a
      store to a field, an array or a global, a return, any other call, more than [max_copies] local
      copies of one value, a creating method with more than [max_sites] collectors, a [Flow]
      implementation without a body or giving its collector to anything else -- leaves [field]
      unconfined. Computed once per class, from one scan of the package's methods that serves all of
      its collectors, after one scan of the program's [Flow] implementations per process. *)
end = struct
  let max_copies = 4

  type origin =
    | Allocated of Procdesc.Node.id * Ident.t  (** [id = __new(...)] in that node *)
    | Formal of Pvar.t  (** a formal of the procedure *)
    | Loaded of (Fieldname.t -> bool)  (** whatever is read from a field satisfying this *)
    | Resumed of Pvar.t * (Fieldname.t -> bool)
        (** a formal, and whatever is read back from the spill slots satisfying this *)

  (** a value of class [typename] tracked through one procedure *)
  type value = {origin: origin; typename: Typ.Name.t}

  let allocation (instr : Sil.instr) =
    match instr with
    | Call ((id, _), Const (Cfun callee), (Sizeof {typ= {desc= Tstruct typename}}, _) :: _, _, _)
      when Procname.equal callee BuiltinDecl.__new ->
        Some (id, typename)
    | _ ->
        None


  let allocations proc_desc ~f =
    Procdesc.fold_nodes proc_desc ~init:[] ~f:(fun acc node ->
        Instrs.fold (Procdesc.Node.get_instrs node) ~init:acc ~f:(fun acc instr ->
            match allocation instr with
            | Some (id, typename) when f typename ->
                (node, {origin= Allocated (Procdesc.Node.get_id node, id); typename}) :: acc
            | _ ->
                acc ) )


  let is_local pvar = not (Pvar.is_global pvar || Pvar.is_return pvar)

  let class_of callee ~f = Option.exists (Procname.get_class_type_name callee) ~f

  let is_constructor_of typename callee =
    Procname.is_constructor callee && class_of callee ~f:(Typ.Name.equal typename)


  let is_object_constructor callee =
    Procname.is_constructor callee
    && class_of callee ~f:(Typ.Name.equal StdTyp.Name.Java.java_lang_object)


  let continuation_impl =
    Typ.Name.Java.from_string "kotlin.coroutines.jvm.internal.ContinuationImpl"


  (** the state machine kotlinc generates for a suspending method of [owner], such as
      [owner$emit$1]: a [ContinuationImpl], unlike the [SuspendLambda] of a suspending lambda, which
      can be stored and run elsewhere *)
  let is_state_machine tenv ~owner typename =
    String.is_prefix (Typ.Name.name typename) ~prefix:(Typ.Name.name owner ^ "$")
    && Tenv.lookup tenv typename
       |> Option.exists ~f:(fun {Struct.supers} ->
           List.mem supers continuation_impl ~equal:Typ.Name.equal )


  let is_spill_slot tenv ~owner field =
    String.is_prefix (Fieldname.get_field_name field) ~prefix:"L$"
    && is_state_machine tenv ~owner (Fieldname.get_class_name field)


  (** fold [f] over the instructions of [node] with the identifiers holding [value] before each one,
      given the local variables [pvars] holding it; SIL identifiers do not outlive their node *)
  let fold_held value ~pvars node ~init ~f =
    let node_id = Procdesc.Node.get_id node in
    Instrs.fold (Procdesc.Node.get_instrs node) ~init:(Ident.Set.empty, init)
      ~f:(fun (held, acc) (instr : Sil.instr) ->
        let acc = f held acc instr in
        let held =
          match (instr, value.origin) with
          | Load {id; e= Lvar pvar}, _ when Pvar.Set.mem pvar pvars ->
              Ident.Set.add id held
          | Load {id; e= Lfield (_, field, _)}, (Loaded is_source | Resumed (_, is_source))
            when is_source field ->
              Ident.Set.add id held
          | Call ((id, _), Const (Cfun callee), (Var copied, _) :: _, _, _), _
            when Procname.equal callee BuiltinDecl.__cast && Ident.Set.mem copied held ->
              Ident.Set.add id held
          | Call ((id, _), _, _, _, _), Allocated (allocation_node, allocated)
            when Procdesc.Node.equal_id node_id allocation_node
                 && Ident.equal id allocated
                 && Option.is_some (allocation instr) ->
              Ident.Set.add id held
          | _ ->
              held
        in
        (held, acc) )
    |> snd


  (** the local variables [value] is stored to, or [None] beyond [max_copies] *)
  let local_copies proc_desc value =
    let rec grow pvars =
      if Pvar.Set.cardinal pvars > max_copies then None
      else
        let pvars' =
          Procdesc.fold_nodes proc_desc ~init:pvars ~f:(fun acc node ->
              fold_held value ~pvars node ~init:acc ~f:(fun held acc (instr : Sil.instr) ->
                  match instr with
                  | Store {e1= Lvar pvar; e2= Var id} when Ident.Set.mem id held && is_local pvar ->
                      Pvar.Set.add pvar acc
                  | _ ->
                      acc ) )
        in
        if Pvar.Set.equal pvars pvars' then Some pvars else grow pvars'
    in
    grow
      ( match value.origin with
      | Formal pvar | Resumed (pvar, _) ->
          Pvar.Set.singleton pvar
      | Allocated _ | Loaded _ ->
          Pvar.Set.empty )


  type role =
    | Collector  (** the collector, in the method creating it *)
    | Cell of (Typ.Name.t -> bool)
        (** a cell in a method creating collectors, which are the classes satisfying this *)
    | Argument of Typ.Name.t  (** a cell parameter of this collector's constructor *)
    | Receiver of {collector: Typ.Name.t; is_declared: Procname.t -> bool}
        (** [this], in a method of [collector], whose declared methods satisfy [is_declared] *)
    | FieldCell of Typ.Name.t
        (** a cell read from a field of this collector, in one of its methods *)
    | Emitter of Typ.Name.t
        (** the collector parameter of an implementation of [Flow.collect] in this class *)

  type use =
    | Unknown  (** anything not listed below *)
    | Constructed of Procname.t  (** the receiver of this constructor of its own class *)
    | Collected  (** the collector argument of [Flow.collect] *)
    | Emitted  (** the receiver of [FlowCollector.emit] *)
    | Captured of Typ.Name.t * int list
        (** these argument positions of the constructor of this collector class *)
    | Accessed of Procdesc.Node.t  (** a field of it read or written in this node *)
    | Overwritten of Procdesc.Node.t  (** another value stored to one of its variables here *)
    | Internal  (** [this] used on itself or given to the state machine of its method *)
    | Stored of Fieldname.t  (** stored to this field of the collector *)
    | Spilled of Fieldname.t  (** stored to this slot of the state machine of its method *)

  let uses_of_instr tenv ~role value ~pvars node held (instr : Sil.instr) =
    let mentions exp = Sequence.exists (Exp.free_vars exp) ~f:(fun id -> Ident.Set.mem id held) in
    match instr with
    | Load {e= Lvar _} | Metadata _ ->
        []
    | Load {e} ->
        if mentions e then [Accessed node] else []
    | Store {e1= Lvar pvar; e2= Var id} when Ident.Set.mem id held ->
        if is_local pvar then [] else [Unknown]
    | Store {e1= Lvar pvar; e2} ->
        if mentions e2 then [Unknown]
        else if Pvar.Set.mem pvar pvars then [Overwritten node]
        else []
    | Store {e1= Lfield ({exp= base; _}, field, _); e2= Var id}
      when Ident.Set.mem id held && not (mentions base) -> (
      match role with
      | Argument collector when Typ.Name.equal (Fieldname.get_class_name field) collector ->
          [Stored field]
      | (FieldCell owner | Emitter owner) when is_spill_slot tenv ~owner field ->
          [Spilled field]
      | _ ->
          [Unknown] )
    | Store {e1; e2} ->
        (if mentions e2 then [Unknown] else []) @ if mentions e1 then [Accessed node] else []
    | Prune (e, _, _, _) ->
        if mentions e then [Unknown] else []
    | Call (_, callee_exp, actuals, _, _) -> (
        let positions =
          List.filter_mapi actuals ~f:(fun i (actual, _) -> Option.some_if (mentions actual) i)
        in
        let passed_as_is =
          List.for_all actuals ~f:(fun (actual, _) ->
              match (actual : Exp.t) with Var _ -> true | _ -> not (mentions actual) )
        in
        match (callee_exp, positions, role) with
        | _, [], _ ->
            []
        | _ when not passed_as_is ->
            [Unknown]
        | Const (Cfun callee), [0], _
          when Procname.equal callee BuiltinDecl.__cast
               || PatternMatch.Java.is_kotlin_null_out_spilled_variable callee ->
            []
        | Const (Cfun callee), [0], (Collector | Cell _)
          when is_constructor_of value.typename callee ->
            [Constructed callee]
        | Const (Cfun callee), [1], (Collector | Emitter _)
          when PatternMatch.Java.is_kotlin_flow_collect callee ->
            [Collected]
        | Const (Cfun callee), [0], Emitter _
          when PatternMatch.Java.is_kotlin_flow_collector_emit callee ->
            [Emitted]
        | Const (Cfun callee), [0], Receiver {is_declared}
          when is_object_constructor callee || is_declared callee ->
            [Internal]
        | Const (Cfun callee), [1], Receiver {collector}
          when Procname.is_constructor callee
               && class_of callee ~f:(is_state_machine tenv ~owner:collector) ->
            [Internal]
        | Const (Cfun callee), _, Cell is_collector_class
          when Procname.is_constructor callee && not (List.mem positions 0 ~equal:Int.equal) -> (
          match Procname.get_class_type_name callee with
          | Some captor when is_collector_class captor ->
              [Captured (captor, positions)]
          | _ ->
              [Unknown] )
        | _ ->
            [Unknown] )


  (** every use of [value] in [proc_desc], or [None] beyond [max_copies] *)
  let uses tenv ~role proc_desc value =
    local_copies proc_desc value
    |> Option.map ~f:(fun pvars ->
        Procdesc.fold_nodes proc_desc ~init:[] ~f:(fun acc node ->
            fold_held value ~pvars node ~init:acc ~f:(fun held acc instr ->
                List.rev_append (uses_of_instr tenv ~role value ~pvars node held instr) acc ) ) )


  (** the nodes reached from [start] in one step or more along [next] *)
  let reachable ~next start =
    let rec visit seen = function
      | [] ->
          seen
      | node :: todo ->
          let fresh = List.filter (next node) ~f:(fun n -> not (Procdesc.NodeSet.mem n seen)) in
          visit (List.fold fresh ~init:seen ~f:(Fn.flip Procdesc.NodeSet.add)) (fresh @ todo)
    in
    visit Procdesc.NodeSet.empty [start]


  let successors node = Procdesc.Node.get_succs node @ Procdesc.Node.get_exn node

  let predecessors proc_desc =
    let preds = Procdesc.NodeHash.create 16 in
    Procdesc.iter_nodes
      (fun node ->
        List.iter (successors node) ~f:(fun succ ->
            Procdesc.NodeHash.find_opt preds succ
            |> Option.value ~default:[] |> List.cons node
            |> Procdesc.NodeHash.replace preds succ ) )
      proc_desc ;
    fun node -> Procdesc.NodeHash.find_opt preds node |> Option.value ~default:[]


  let count uses ~f = List.count uses ~f

  let translation_unit proc_desc = (Procdesc.get_attributes proc_desc).translation_unit

  let is_kotlin proc_desc =
    let file = translation_unit proc_desc in
    (not (SourceFile.is_invalid file)) && SourceFile.has_extension ~ext:".kt" file


  (** what the creating method proves: the constructor argument positions it fills with a cell of
      its own, and its source file *)
  type site = {cell_positions: int list; file: SourceFile.t}

  (** beyond this many collector allocations, or twice as many cells, in one method, nothing is
      proved for its collectors: each value costs a walk of the method *)
  let max_sites = 8

  (** each allocation in [proc_desc] of a class satisfying [is_collector_class], with what the
      method proves about it. The cells of the method are analysed once for all of them. *)
  let method_sites tenv ~is_collector_class proc_desc =
    let cell_allocations () =
      allocations proc_desc ~f:PatternMatch.Java.is_kotlin_captured_var_cell
    in
    match allocations proc_desc ~f:is_collector_class with
    | [] ->
        []
    | collectors
      when List.length collectors > max_sites || List.length (cell_allocations ()) > 2 * max_sites
      ->
        List.map collectors ~f:(fun (_, {typename}) -> (typename, None))
    | collectors ->
        let cells =
          cell_allocations ()
          |> List.map ~f:(fun (_, cell) ->
              uses tenv ~role:(Cell is_collector_class) proc_desc cell )
        in
        let predecessors = lazy (predecessors proc_desc) in
        let site (creation, ({typename= collector} as collector_value)) =
          let after = reachable ~next:successors creation in
          let before = lazy (reachable ~next:(Lazy.force predecessors) creation) in
          let cell_is_confined cell_uses =
            count cell_uses ~f:(function Constructed _ -> true | _ -> false) <= 1
            && List.for_all cell_uses ~f:(function
              | Constructed _ | Captured _ ->
                  true
              | Accessed node ->
                  not (Procdesc.Node.equal node creation || Procdesc.NodeSet.mem node after)
              | Overwritten node ->
                  not
                    ( Procdesc.Node.equal node creation
                    || Procdesc.NodeSet.mem node (Lazy.force before) )
              | Unknown | Collected | Emitted | Internal | Stored _ | Spilled _ ->
                  false )
          in
          (* the argument position each cell this collector captures fills: one per cell, and a
             cell this collector captures is captured by nothing else *)
          let rec cell_positions acc = function
            | [] ->
                Some acc
            | None :: _ ->
                None
            | Some cell_uses :: cells -> (
                let captures =
                  List.filter_map cell_uses ~f:(function
                    | Captured (captor, positions) ->
                        Some (captor, positions)
                    | _ ->
                        None )
                in
                if not (List.exists captures ~f:(fun (captor, _) -> Typ.Name.equal captor collector))
                then cell_positions acc cells
                else
                  match captures with
                  | [(_, [position])] when cell_is_confined cell_uses ->
                      cell_positions (position :: acc) cells
                  | _ ->
                      None )
          in
          let collector_is_kept collector_uses =
            Int.equal (count collector_uses ~f:(function Constructed _ -> true | _ -> false)) 1
            && Int.equal (count collector_uses ~f:(function Collected -> true | _ -> false)) 1
            && List.for_all collector_uses ~f:(function
              | Constructed _ | Collected | Overwritten _ ->
                  true
              | Unknown | Emitted | Captured _ | Accessed _ | Internal | Stored _ | Spilled _ ->
                  false )
          in
          let proved =
            if
              is_kotlin proc_desc
              && (not (Procdesc.NodeSet.mem creation after))
              && Option.exists
                   (uses tenv ~role:Collector proc_desc collector_value)
                   ~f:collector_is_kept
            then
              cell_positions [] cells
              |> Option.map ~f:(fun cell_positions ->
                  {cell_positions; file= translation_unit proc_desc} )
            else None
          in
          (collector, proved)
        in
        List.map collectors ~f:site


  let is_anonymous (typename : Typ.Name.t) =
    match typename with
    | JavaClass java_class_name ->
        let name = JavaClassName.classname java_class_name in
        let length = String.length name in
        let rec index i =
          i >= 0
          &&
          if Char.is_digit name.[i] then index (i - 1)
          else Char.equal name.[i] '$' && i < length - 1
        in
        index (length - 1)
    | _ ->
        false


  let kotlin_flow_collector = Typ.Name.Java.from_string "kotlinx.coroutines.flow.FlowCollector"

  (** a final class implementing [FlowCollector] directly and carrying the [kotlin.Metadata]
      annotation kotlinc puts on every class it compiles *)
  let is_candidate tenv typename =
    is_anonymous typename
    && Tenv.lookup tenv typename
       |> Option.exists ~f:(fun {Struct.supers; annots; dummy} ->
           (not dummy)
           && List.mem supers kotlin_flow_collector ~equal:Typ.Name.equal
           && Annot.Item.is_final annots
           && List.exists annots ~f:(fun {Annot.class_name} ->
               String.equal class_name "kotlin.Metadata" ) )


  module Cache = Concurrent.MakeCache (Typ.Name)

  let kotlin_flow = Typ.Name.Java.from_string "kotlinx.coroutines.flow.Flow"

  let is_kotlinx_coroutines (typename : Typ.Name.t) =
    match typename with
    | JavaClass java_class_name ->
        Option.exists (JavaClassName.package java_class_name) ~f:(fun package ->
            String.equal package "kotlinx.coroutines"
            || String.is_prefix package ~prefix:"kotlinx.coroutines." )
    | _ ->
        false


  (** in an implementation of [Flow.collect] of class [owner], the collector parameter is only
      dereferenced, receives [emit], is passed on to [Flow.collect], copied between local variables,
      spilled to the state machine of the method and read back from it: it gets each [emit] from
      this call of the method, one at a time *)
  let keeps_collector tenv ~owner proc_desc =
    match Procdesc.get_pvar_formals proc_desc with
    | [_this; (collector, _); _continuation] ->
        let rec kept slots round =
          let is_slot field = List.mem slots field ~equal:Fieldname.equal in
          let value = {origin= Resumed (collector, is_slot); typename= kotlin_flow_collector} in
          match uses tenv ~role:(Emitter owner) proc_desc value with
          | Some collector_uses
            when List.for_all collector_uses ~f:(function
                   | Emitted | Collected | Accessed _ | Overwritten _ | Spilled _ ->
                       true
                   | _ ->
                       false ) ->
              let spilled =
                List.filter_map collector_uses ~f:(function Spilled slot -> Some slot | _ -> None)
              in
              let slots' = List.dedup_and_sort (spilled @ slots) ~compare:Fieldname.compare in
              List.equal Fieldname.equal slots slots'
              || (round < max_copies && kept slots' (round + 1))
          | _ ->
              false
        in
        kept [] 0
    | _ ->
        false


  let is_interface ({class_info} : Struct.t) =
    match class_info with JavaClassInfo {kind= Interface} -> true | _ -> false


  (** every [collect(FlowCollector, Continuation)] a [Flow] class outside kotlinx.coroutines
      declares is abstract or captured and [keeps_collector]: whatever implementation of
      [Flow.collect] the program shows a call dispatches to calls [emit] one at a time.
      kotlinx.coroutines documents its own implementations as sequential. *)
  let compute_flow_collect_is_sequential tenv =
    (* collected first: [Tenv.fold] holds the tenv, which the checks below look up *)
    Tenv.fold tenv ~init:[] ~f:(fun owner ({Struct.methods} as struct_typ) acc ->
        if is_kotlinx_coroutines owner then acc
        else
          List.fold methods ~init:acc ~f:(fun acc {Struct.name= collect} ->
              if PatternMatch.Java.is_kotlin_flow_collect_override collect then
                (owner, struct_typ, collect) :: acc
              else acc ) )
    |> List.for_all ~f:(fun (owner, struct_typ, collect) ->
        (not (PatternMatch.is_subtype tenv owner kotlin_flow))
        ||
        match Procdesc.load collect with
        | Some proc_desc when (Procdesc.get_attributes proc_desc).is_defined ->
            keeps_collector tenv ~owner proc_desc
        | _ ->
            is_interface struct_typ
            || Attributes.load collect
               |> Option.exists ~f:(fun {ProcAttributes.is_abstract} -> is_abstract) )


  let flow_collect : bool Cache.t = Cache.create ~name:"racerd_kotlin_flow_collect"

  let flow_collect_is_sequential tenv =
    match Cache.lookup flow_collect kotlin_flow with
    | Some sequential ->
        sequential
    | None ->
        let sequential = compute_flow_collect_is_sequential tenv in
        Cache.add flow_collect kotlin_flow sequential ;
        sequential


  (** a package, as the cache key of its [package-info] class *)
  let package_key package =
    Typ.Name.Java.from_string
      (Option.value_map package ~default:"package-info" ~f:(fun package ->
           package ^ ".package-info" ) )


  (** in the methods of a package: how often a collector class is allocated, how often its
      constructor is called, and what each allocation proves *)
  type constructions = {allocated: int; constructed: int; sites: site option list}

  let no_constructions = {allocated= 0; constructed= 0; sites= []}

  (** [None] when a class of the package is not captured or a method has no CFG *)
  let packages : (Typ.Name.t * constructions) list option Cache.t =
    Cache.create ~name:"racerd_kotlin_flow_collector_packages"


  (** scan every method of every class of [package] once, for every construction of its collectors
  *)
  let index tenv package =
    let classes =
      Tenv.fold tenv ~init:[] ~f:(fun name struct_typ acc ->
          match (name : Typ.Name.t) with
          | JavaClass java_class_name
            when Option.equal String.equal (JavaClassName.package java_class_name) package ->
              struct_typ :: acc
          | _ ->
              acc )
    in
    let candidates = Typ.Name.Hash.create 8 in
    let is_collector_class typename =
      match Typ.Name.Hash.find_opt candidates typename with
      | Some candidate ->
          candidate
      | None ->
          let candidate = is_candidate tenv typename in
          Typ.Name.Hash.replace candidates typename candidate ;
          candidate
    in
    let found = Typ.Name.Hash.create 8 in
    let update collector ~f =
      Typ.Name.Hash.find_opt found collector
      |> Option.value ~default:no_constructions
      |> f
      |> Typ.Name.Hash.replace found collector
    in
    let scan proc_desc =
      Procdesc.iter_instrs
        (fun _ (instr : Sil.instr) ->
          match instr with
          | Call (_, Const (Cfun callee), _, _, _) when Procname.is_constructor callee -> (
            match Procname.get_class_type_name callee with
            | Some collector when is_collector_class collector ->
                update collector ~f:(fun c -> {c with constructed= c.constructed + 1})
            | _ ->
                () )
          | _ -> (
            match allocation instr with
            | Some (_, collector) when is_collector_class collector ->
                update collector ~f:(fun c -> {c with allocated= c.allocated + 1})
            | _ ->
                () ) )
        proc_desc ;
      method_sites tenv ~is_collector_class proc_desc
      |> List.iter ~f:(fun (collector, site) ->
          update collector ~f:(fun c -> {c with sites= site :: c.sites}) )
    in
    let complete =
      List.for_all classes ~f:(fun {Struct.dummy; methods} ->
          (not dummy)
          && List.for_all methods ~f:(fun {Struct.name} ->
              match Procdesc.load name with
              | None ->
                  false
              | Some proc_desc ->
                  scan proc_desc ;
                  true ) )
    in
    Option.some_if complete
      (Typ.Name.Hash.fold
         (fun collector constructions acc -> (collector, constructions) :: acc)
         found [] )


  let constructions_of tenv package collector =
    let table =
      match Cache.lookup packages (package_key package) with
      | Some table ->
          table
      | None ->
          let table = index tenv package in
          Cache.add packages (package_key package) table ;
          table
    in
    Option.bind table ~f:(fun table -> List.Assoc.find table collector ~equal:Typ.Name.equal)


  let methods_of tenv typename =
    Tenv.lookup tenv typename
    |> Option.bind ~f:(fun {Struct.methods} ->
        List.fold_until methods ~init:[]
          ~f:(fun acc {Struct.name} ->
            match (Procname.is_static name, Procdesc.load name) with
            | Some false, Some proc_desc ->
                Continue_or_stop.Continue (proc_desc :: acc)
            | _ ->
                Continue_or_stop.Stop None )
          ~finish:Option.some )


  (** the fields the constructor stores one of its cell parameters to, each with the parameter's
      position as an argument; a parameter used for anything else gives nothing *)
  let initialized_fields tenv ~collector constructor =
    match Procdesc.get_pvar_formals constructor with
    | [] ->
        []
    | _this :: params ->
        List.filter_mapi params ~f:(fun i (pvar, (typ : Typ.t)) ->
            match typ.desc with
            | Tptr ({desc= Tstruct cell}, _) when PatternMatch.Java.is_kotlin_captured_var_cell cell
              ->
                uses tenv ~role:(Argument collector) constructor
                  {origin= Formal pvar; typename= cell}
                |> Option.bind ~f:(fun param_uses ->
                    match
                      List.filter_map param_uses ~f:(function Stored f -> Some f | _ -> None)
                    with
                    | [field]
                      when List.for_all param_uses ~f:(function
                             | Stored _ | Overwritten _ ->
                                 true
                             | _ ->
                                 false ) ->
                        Some (field, i + 1)
                    | _ ->
                        None )
            | _ ->
                None )


  let stores_to methods field =
    List.sum
      (module Int)
      methods
      ~f:(fun proc_desc ->
        Procdesc.fold_instrs proc_desc ~init:0 ~f:(fun n _ (instr : Sil.instr) ->
            match instr with
            | Store {e1= Lfield (_, stored, _)} when Fieldname.equal stored field ->
                n + 1
            | _ ->
                n ) )


  (** in every method, [this] is used only on itself and the cells read from [fields] are only read,
      written, copied and spilled to the state machine of the method, and read back from the slots
      they were spilled to *)
  let methods_keep tenv ~collector methods fields =
    let uses_all ~role value_of =
      List.fold_until methods ~init:[]
        ~f:(fun acc proc_desc ->
          match Option.bind (value_of proc_desc) ~f:(uses tenv ~role proc_desc) with
          | Some method_uses ->
              Continue_or_stop.Continue (method_uses @ acc)
          | None ->
              Continue_or_stop.Stop None )
        ~finish:Option.some
    in
    let declared = List.map methods ~f:Procdesc.get_proc_name in
    let is_declared callee = List.mem declared callee ~equal:Procname.equal in
    let receiver proc_desc =
      List.hd (Procdesc.get_pvar_formals proc_desc)
      |> Option.map ~f:(fun (this, _) -> {origin= Formal this; typename= collector})
    in
    let rec cells_kept slots round =
      let is_source field =
        List.mem fields field ~equal:Fieldname.equal || List.mem slots field ~equal:Fieldname.equal
      in
      let cell _ = Some {origin= Loaded is_source; typename= collector} in
      match uses_all ~role:(FieldCell collector) cell with
      | Some cell_uses
        when List.for_all cell_uses ~f:(function
               | Accessed _ | Overwritten _ | Spilled _ ->
                   true
               | _ ->
                   false ) ->
          let spilled =
            List.filter_map cell_uses ~f:(function Spilled slot -> Some slot | _ -> None)
          in
          let slots' = List.dedup_and_sort (spilled @ slots) ~compare:Fieldname.compare in
          List.equal Fieldname.equal slots slots'
          || (round < max_copies && cells_kept slots' (round + 1))
      | _ ->
          false
    in
    Option.exists
      (uses_all ~role:(Receiver {collector; is_declared}) receiver)
      ~f:
        (List.for_all ~f:(function
          | Constructed _ | Internal | Accessed _ | Overwritten _ ->
              true
          | Unknown | Collected | Emitted | Captured _ | Stored _ | Spilled _ ->
              false ))
    && cells_kept [] 0


  let compute tenv (collector : Typ.Name.t) =
    match collector with
    | JavaClass java_class_name when is_candidate tenv collector && flow_collect_is_sequential tenv
      -> (
      match
        Option.bind
          (constructions_of tenv (JavaClassName.package java_class_name) collector)
          ~f:(function
            | {allocated= 1; constructed= 1; sites= [Some site]} ->
                Option.map (methods_of tenv collector) ~f:(fun methods -> (site, methods))
            | _ ->
                None )
      with
      | Some ({cell_positions; file}, methods)
        when List.for_all methods ~f:(fun proc_desc ->
                 SourceFile.equal (translation_unit proc_desc) file ) -> (
        match
          List.filter methods ~f:(fun proc_desc ->
              Procname.is_constructor (Procdesc.get_proc_name proc_desc) )
        with
        | [constructor]
          when match (Procdesc.get_attributes constructor).access with
               | Default | Private ->
                   true
               | Public | Protected ->
                   false ->
            let fields =
              initialized_fields tenv ~collector constructor
              |> List.filter_map ~f:(fun (field, position) ->
                  Option.some_if
                    ( List.mem cell_positions position ~equal:Int.equal
                    && Int.equal (stores_to methods field) 1 )
                    field )
            in
            if (not (List.is_empty fields)) && methods_keep tenv ~collector methods fields then
              Fieldname.Set.of_list fields
            else Fieldname.Set.empty
        | _ ->
            Fieldname.Set.empty )
      | _ ->
          Fieldname.Set.empty )
    | _ ->
        Fieldname.Set.empty


  let confined : Fieldname.Set.t Cache.t = Cache.create ~name:"racerd_kotlin_flow_collector"

  let confines tenv collector field =
    let fields =
      match Cache.lookup confined collector with
      | Some fields ->
          fields
      | None ->
          let fields = compute tenv collector in
          Cache.add confined collector fields ;
          fields
    in
    Fieldname.Set.mem field fields
end

let is_kotlin_captured_local_cell_access (access : 'a MemoryAccess.t) prefix_exp tenv =
  let prefix_is_captured_cell () =
    match HilExp.AccessExpression.get_typ prefix_exp tenv with
    | Some ({Typ.desc= Tstruct typename} | {desc= Tptr ({desc= Tstruct typename}, _)}) ->
        PatternMatch.Java.is_kotlin_captured_var_cell typename
    | _ ->
        false
  in
  (* [*(base->$first)]: a field of the base itself, named as kotlinc names a captured variable *)
  let captured_field () =
    match (prefix_exp : HilExp.AccessExpression.t) with
    | Dereference (FieldOffset ((Base _ | Dereference (Base _)), field))
    | FieldOffset ((Base _ | Dereference (Base _)), field) ->
        let name = Fieldname.get_field_name field in
        Option.some_if (String.length name > 1 && Char.equal name.[0] '$') field
    | _ ->
        None
  in
  match (access, snd (HilExp.AccessExpression.get_base prefix_exp)) with
  | ( MemoryAccess.FieldAccess _
    , ( {Typ.desc= Tstruct (JavaClass _ as base_typename)}
      | {desc= Tptr ({desc= Tstruct (JavaClass _ as base_typename)}, _)} ) ) -> (
      if PatternMatch.Java.is_kotlin_coroutine_continuation tenv base_typename then
        prefix_is_captured_cell ()
      else
        match captured_field () with
        | Some field ->
            KotlinFlowCollector.is_anonymous base_typename
            && KotlinFlowCollector.confines tenv base_typename field
        | None ->
            false )
  | _ ->
      false


let is_builder_class tname = String.is_suffix ~suffix:"$Builder" (Typ.Name.to_string tname)

let is_builder_method java_pname = is_builder_class (Procname.Java.get_class_type_name java_pname)

let should_flag_interface_call tenv exps call_flags pname =
  let thread_safe_or_thread_confined annot =
    Annotations.ia_is_thread_safe annot || Annotations.ia_is_thread_confined annot
  in
  (* is this function in library code from the JDK core libraries or Android? *)
  let is_java_library java_pname =
    Procname.Java.get_package java_pname
    |> Option.exists ~f:(fun package_name ->
        String.is_prefix ~prefix:"java." package_name
        || String.is_prefix ~prefix:"android." package_name
        || String.is_prefix ~prefix:"com.google." package_name )
  in
  let receiver_is_not_safe exps tenv =
    List.hd exps
    |> Option.bind ~f:(fun exp -> HilExp.get_access_exprs exp |> List.hd)
    |> Option.map ~f:HilExp.AccessExpression.truncate
    |> Option.exists ~f:(function
      | Some (receiver_prefix, receiver_access) ->
          not (is_safe_access receiver_access receiver_prefix tenv)
      | _ ->
          true )
  in
  let implements_threadsafe_interface java_pname tenv =
    (* generated classes implementing this interface are always threadsafe *)
    let tname = Procname.Java.get_class_type_name java_pname in
    PatternMatch.is_subtype_of_str tenv tname "android.os.IInterface"
    (* The Job API guarantees concurrent access to these library interfaces. Match their
       declarations, rather than arbitrary user extensions with additional operations.

       Mutex is here for the same reason and needs it twice over: a mutual-exclusion primitive
       that could not be called from two threads would be useless, and ConcurrencyModels now
       reads its lock/unlock as acquire and release. Without this, code that correctly guards
       its state with [withLock] still gets an unprotected-interface-call report at the
       [lock] call site -- RacerDProcAnalysis records that access before it consults the lock
       effect, and no lock is held at the instruction that takes one. *)
    || List.mem
         [ "kotlinx.coroutines.Job"
         ; "kotlinx.coroutines.CompletableJob"
         ; "kotlinx.coroutines.Deferred"
         ; "kotlinx.coroutines.CompletableDeferred"
         ; "kotlinx.coroutines.sync.Mutex" ]
         (Typ.Name.name tname) ~equal:String.equal
  in
  match pname with
  | Procname.Java java_pname ->
      call_flags.CallFlags.cf_interface
      && (not (is_java_library java_pname))
      && (not (is_builder_method java_pname))
      (* can't ask anyone to annotate interfaces in library code, and Builders should always be
         thread-safe (would be unreasonable to ask everyone to annotate them) *)
      && ConcurrencyModels.find_override_or_superclass_annotated thread_safe_or_thread_confined tenv
           pname
         |> Option.is_none
      && receiver_is_not_safe exps tenv
      && not (implements_threadsafe_interface java_pname tenv)
  | _ ->
      false


(** Set of standard classes/interfaces that guarantee thread-safe access. This list is heavily
    deduplicated using the inheritance relation as represented in Infer, that is, any class that
    implements/inherits the interfaces/classes below is considered to be thread-safe. For instance,
    all thread-safe maps implement [ConcurrentMap] and thus need not be explicitly represented. On
    the other hand, there is no equivalent interface for sets [ConcurrentSet], so all set-like
    classes have to be listed. Information is mostly drawn from
    https://docs.oracle.com/javase/8/docs/api/java/util/concurrent/package-summary.html *)
let synchronized_container_classes =
  [ "android.support.v4.util.Pools$SynchronizedPool"
  ; "androidx.core.util.Pools$SynchronizedPool"
  ; "java.util.concurrent.BlockingDeque"
  ; "java.util.concurrent.BlockingQueue"
  ; "java.util.concurrent.ConcurrentLinkedDeque"
  ; "java.util.concurrent.ConcurrentLinkedQueue"
  ; "java.util.concurrent.ConcurrentMap"
  ; "java.util.concurrent.ConcurrentSkipListSet"
  ; "java.util.concurrent.CopyOnWriteArrayList"
  ; "java.util.concurrent.CopyOnWriteArraySet"
  ; "java.util.Hashtable" ]


let is_converter_to_synchronized_container =
  let open MethodMatcher in
  [ (* any method in [java.util.Collections] that starts with [synchronized] is a wrapper that produces a thread-safe container *)
    {default with classname= "java.util.Collections"; method_prefix= true; methods= ["synchronized"]}
  ; {default with classname= "com.google.common.collect.Maps"; methods= ["newConcurrentMap"]}
  ; {default with classname= "com.google.common.collect.Sets"; methods= ["newConcurrentHashSet"]}
  ; { default with
      classname= "com.google.common.collect.Queues"
    ; methods= ["newConcurrentLinkedQueue"] } ]
  |> of_records


let is_synchronized_container_constructor =
  let open MethodMatcher in
  let default = {default with methods= [Procname.Java.constructor_method_name]} in
  List.map synchronized_container_classes ~f:(fun classname -> {default with classname})
  |> of_records


let is_synchronized_container callee_pname (access_exp : HilExp.AccessExpression.t) tenv =
  let is_threadsafe_collection pn tenv =
    match pn with
    | Procname.Java java_pname ->
        let typename = Procname.Java.get_class_type_name java_pname in
        let aux tn _ =
          List.mem synchronized_container_classes ~equal:String.equal (Typ.Name.name tn)
        in
        PatternMatch.supertype_exists tenv aux typename
    | _ ->
        false
  in
  let has_concurrent_queue_receiver =
    Procname.is_java callee_pname
    &&
    match HilExp.AccessExpression.get_typ access_exp tenv with
    | Some {Typ.desc= Tstruct typename | Tptr ({Typ.desc= Tstruct typename}, _)} ->
        String.equal (Typ.Name.name typename) "java.util.concurrent.ConcurrentLinkedQueue"
    | _ ->
        false
  in
  (* Inherited methods such as [AbstractQueue.clear] have a different declaring class. *)
  if is_threadsafe_collection callee_pname tenv || has_concurrent_queue_receiver then true
  else
    let is_annotated_synchronized base_typename container_field tenv =
      match Tenv.lookup tenv base_typename with
      | Some base_typ ->
          Annotations.field_has_annot container_field base_typ
            Annotations.ia_is_synchronized_collection
      | None ->
          false
    in
    let module AccessExpression = HilExp.AccessExpression in
    match
      AccessExpression.to_accesses access_exp
      |> snd
      |> List.rev_filter ~f:MemoryAccess.is_field_or_array_access
    with
    | FieldAccess base_field :: FieldAccess container_field :: _ when Procname.is_java callee_pname
      ->
        let base_typename = Fieldname.get_class_name base_field in
        is_annotated_synchronized base_typename container_field tenv
    | [FieldAccess container_field] -> (
      match (AccessExpression.get_base access_exp |> snd).desc with
      | Typ.Tstruct base_typename | Tptr ({Typ.desc= Tstruct base_typename}, _) ->
          is_annotated_synchronized base_typename container_field tenv
      | _ ->
          false )
    | _ ->
        false


let is_initializer tenv proc_name =
  Procname.is_constructor proc_name
  || FbThreadSafety.is_custom_init tenv proc_name
  || PatternMatch.override_exists
       (fun pname -> Annotations.pname_has_return_annot pname Annotations.ia_is_initializer)
       tenv proc_name


(* [release_capability(mu)] says the capability is held on entry and given up by the time the
   method returns, so like [requires_capability(mu)] it is a precondition that [mu] is held, which
   is how clang's own thread safety analysis reads it. The release itself is a call-site effect and
   is modelled separately. *)
let num_required_capabilities ~touches_locks proc_name =
  if Procname.is_clang proc_name then
    Attributes.load proc_name
    |> Option.value_map ~default:0 ~f:(fun {ProcAttributes.ret_annots; formals} ->
        let declared =
          List.sum
            (module Int)
            ret_annots
            ~f:(fun {Annot.class_name; parameters} ->
              if
                String.equal class_name Annotations.requires_capability
                || String.equal class_name Annotations.release_capability
              then List.length parameters
              else 0 )
        in
        (* A guard formal describes a caller-held lock only while the body leaves locks alone.
           Adding its count after an unlock would otherwise cancel the release and hide a race.
           Explicit capability contracts retain their existing semantics. *)
        let from_guards =
          if touches_locks then 0
          else
            let tenv = Exe_env.get_proc_tenv proc_name in
            List.count formals ~f:(fun (_, typ, _) ->
                match (typ : Typ.t).desc with
                | Tstruct typename
                | Tptr ({desc= Tstruct typename}, (Pk_lvalue_reference | Pk_rvalue_reference)) ->
                    ConcurrencyModels.is_guard_type tenv typename
                | _ ->
                    false )
        in
        declared + from_guards )
  else 0


let get_current_class_and_superclasses_satisfying_attr_check check tenv pname =
  match pname with
  | Procname.Java java_pname ->
      let current_class = Procname.Java.get_class_type_name java_pname in
      let satisfying_classes =
        PatternMatch.Java.find_superclasses_with_attributes check tenv current_class
      in
      Some (current_class, satisfying_classes)
  | _ ->
      None


module Litho = struct
  let component_annots = ["MountSpec"; "LayoutSpec"]

  let section_annots = ["DiffSectionSpec"; "GroupSectionSpec"]

  let spec_annots = List.append component_annots section_annots

  let get_class_annot pname tenv =
    let helper annot =
      let is_annotated ia = Annotations.ia_ends_with ia annot in
      match get_current_class_and_superclasses_satisfying_attr_check is_annotated tenv pname with
      | Some (current_class, (_ :: _ as classes)) ->
          if List.mem ~equal:Typ.Name.equal classes current_class then Some ("current ", annot)
          else Some ("a super", annot)
      | _ ->
          None
    in
    List.find_map ~f:helper spec_annots


  (* "ann" is typically a suffix of an annotation, so if ann is "LayoutSpec" the developer would have
     written "@LayoutSpec".  qualifier is " this " or "a super", the latter corresponding to
     superclass. *)
  let message (qualifier, ann) =
    let mes1 =
      if List.mem ~equal:String.equal component_annots ann then
        "Litho components are required to be thread safe because of multi-threaded layout."
      else if List.mem ~equal:String.equal section_annots ann then
        "Sections are required to be thread safe because changesets are calculated in the \
         background."
      else (*should not get here*)
        ""
    in
    (* This "round the houses" way of doing things, where developer writes annotation with @, we pass
       around annotation without @, then add it back here, is just because we use ia_ends_with and it
       is not worth adding stuff to annotations.ml to make the code here simpler *)
    Format.asprintf "@\n %s Reporting because %sclass is annotated %a" mes1 qualifier
      MarkupFormatter.pp_monospaced ("@" ^ ann)
end

let get_litho_explanation tenv pname =
  Litho.get_class_annot pname tenv |> Option.map ~f:Litho.message


let class_is_ignored_by_racerd class_name =
  IString.Set.mem (Typ.Name.name class_name) Config.racerd_ignore_classes


(* a procedure named by [--racerd-ignore-procedures]; matched like Pulse's skip list, against the
   qualified name or the unique identifier *)
let proc_name_is_ignored_by_racerd =
  let matches regex callee =
    Str.string_match regex (Procname.to_unique_id callee) 0
    || Str.string_match regex (Procname.to_string callee) 0
  in
  fun callee -> Option.exists Config.racerd_ignore_procedures ~f:(fun r -> matches r callee)


let proc_is_ignored_by_racerd callee =
  proc_name_is_ignored_by_racerd callee
  || Procname.get_class_type_name callee |> Option.exists ~f:class_is_ignored_by_racerd


let is_kotlin_coroutine_generated classname =
  Tenv.Global.load ()
  |> Option.bind ~f:(fun tenv -> Tenv.lookup tenv classname)
  |> Option.exists ~f:(fun (tstruct : Struct.t) ->
      List.mem tstruct.supers ~equal:Typ.Name.equal
        StdTyp.Name.Java.kotlin_coroutines_jvm_internal_restrictedsuspendlambda )
