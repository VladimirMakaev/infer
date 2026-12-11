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


(* kotlinc compiles a suspend function into a state machine that switches on the [label] of the
   method's own continuation: 0 starts the body, and k > 0 resumes it after the suspension point
   that stored [label = k] and then called a suspending function with the continuation. The code of
   arm k restores the spilled locals and joins the code that the call reaches directly when it
   returns without suspending. Following arm k from the entry, with none of the state the body had
   at the call, is only redundant when resuming there cannot see anything the direct path does not:

   - the call cannot suspend at all (see [never_suspends]), so arm k is never taken; or
   - the call is the coroutine mutex's [lock], which resumes its caller only once it holds the lock,
     as the direct path assumes, or a genuine suspension; either way the locks held at the call
     must all be retained across it, which the analysis checks (see [RacerDProcAnalysis]).

   Every arm must meet one of these, on a dispatch that is kotlinc's for the current method of a
   class kotlinc compiled: the prune, the store of its label and the call all use one variable
   holding the method's own continuation, the call's own result is tested against the suspension
   marker on a branch that returns it, and the arm only restores locals before joining code the
   call reaches directly. Otherwise no arm is returned and the method keeps its graph. The cheap
   tests come first: this runs once per procedure. *)

let kotlin_continuation_interface = Typ.Name.Java.from_string "kotlin.coroutines.Continuation"

let is_kotlin_compiled tenv cls =
  Tenv.lookup tenv cls
  |> Option.exists ~f:(fun struct_typ ->
      Annotations.struct_typ_has_annot struct_typ (fun item ->
          Annotations.ia_ends_with item "kotlin.Metadata" ) )


let is_continuation_type tenv (typ : Typ.t) =
  match typ.desc with
  | Tptr ({desc= Tstruct name}, _) ->
      Typ.Name.equal name kotlin_continuation_interface
      || PatternMatch.Java.is_kotlin_coroutine_continuation tenv name
  | _ ->
      false


let coroutine_mutex_class = "kotlinx.coroutines.sync.Mutex"

(* the slots a continuation spills values into across a suspension: [L$0], [I$1], [J$0], ... *)
let is_spill_slot field =
  let name = Fieldname.get_field_name field in
  String.length name > 2
  && String.contains "LIJFDZBCS" name.[0]
  && Char.equal name.[1] '$'
  && String.for_all (String.drop_prefix name 2) ~f:Char.is_digit


let is_coroutine_mutex_method ?names (callee : Procname.t) =
  match callee with
  | Java java_pname ->
      String.equal (Procname.Java.get_class_name java_pname) coroutine_mutex_class
      && Option.value_map names ~default:true ~f:(fun names ->
          List.mem names (Procname.Java.get_method java_pname) ~equal:String.equal )
  | _ ->
      false


let is_coroutine_mutex_lock = is_coroutine_mutex_method ~names:["lock"; "lock$default"]

let is_coroutine_mutex_acquire =
  is_coroutine_mutex_method ~names:["lock"; "lock$default"; "tryLock"; "tryLock$default"]


let is_coroutine_mutex_release = is_coroutine_mutex_method ~names:["unlock"; "unlock$default"]

let is_coroutine_mutex_call callee = is_coroutine_mutex_method callee

let is_coroutine_mutex_type (typ : Typ.t) =
  match typ.desc with
  | Tptr ({desc= Tstruct name}, _) ->
      String.equal (Typ.Name.name name) coroutine_mutex_class
  | _ ->
      false


(* Which coroutine mutex, as the field of the receiver holding it, each lock site of a procedure
   uses: a node calling [lock], [tryLock] or [unlock] on it, or testing the result of [tryLock] on
   it. A value is traced within its node, and a local back to its store along nodes with a single
   predecessor (the Java frontend's temporaries are reused for other values elsewhere); a local
   stored only mutex values (or their copies restored from a continuation's spill slots) is also
   known everywhere. *)
let coroutine_mutex_sites proc_desc =
  let receivers_and_values node =
    (* within [node]: identifiers loaded from [this], from a mutex field, from a local (by local),
       returned by a mutex acquisition (by receiver identifier), and spill-slot copies *)
    Instrs.fold (Procdesc.Node.get_instrs node) ~init:([], [], [], [], [], [])
      ~f:(fun ((this, fields, locals, results, spilled, stores) as acc) (instr : Sil.instr) ->
        match instr with
        | Load {id; e= Lvar pvar} when Pvar.is_this pvar ->
            (id :: this, fields, locals, results, spilled, stores)
        | Load {id; e= Lvar pvar} ->
            (this, fields, (id, pvar) :: locals, results, spilled, stores)
        | Load {id; e= Lfield ({exp= Var base}, field, _); typ}
          when List.mem this base ~equal:Ident.equal && is_coroutine_mutex_type typ ->
            (this, (id, field) :: fields, locals, results, spilled, stores)
        | Load {id; e= Lfield (_, field, _)} when is_spill_slot field ->
            (this, fields, locals, results, id :: spilled, stores)
        | Call ((ret, _), Const (Cfun pname), (Var arg, _) :: _, _, _)
          when Procname.equal pname BuiltinDecl.__cast && List.mem spilled arg ~equal:Ident.equal ->
            (this, fields, locals, results, ret :: spilled, stores)
        | Call ((ret, _), Const (Cfun callee), (Var receiver, _) :: _, _, _)
          when is_coroutine_mutex_acquire callee ->
            (this, fields, locals, (ret, receiver) :: results, spilled, stores)
        | Store {e1= Lvar pvar; e2= Var id} ->
            (this, fields, locals, results, spilled, (pvar, id) :: stores)
        | _ ->
            acc )
  in
  let facts =
    Procdesc.fold_nodes proc_desc ~init:[] ~f:(fun acc n -> (n, receivers_and_values n) :: acc)
  in
  let table = Procdesc.NodeHash.create (List.length facts) in
  List.iter facts ~f:(fun (node, f) -> Procdesc.NodeHash.replace table node f) ;
  let facts_of node =
    Procdesc.NodeHash.find_opt table node |> Option.value ~default:([], [], [], [], [], [])
  in
  (* the mutex an identifier of [node] is, with a bounded walk back for locals *)
  let rec value_of node id ~fuel =
    let _, fields, locals, results, _, _ = facts_of node in
    match List.Assoc.find fields id ~equal:Ident.equal with
    | Some field ->
        Some field
    | None -> (
      match List.Assoc.find results id ~equal:Ident.equal with
      | Some receiver ->
          value_of node receiver ~fuel
      | None ->
          Option.bind (List.Assoc.find locals id ~equal:Ident.equal) ~f:(fun pvar ->
              local_before node pvar ~fuel ) )
  and local_before node pvar ~fuel =
    if fuel <= 0 then None
    else
      match Procdesc.Node.get_preds node with
      | [pred] -> (
          let _, _, _, _, spilled, stores = facts_of pred in
          match List.Assoc.find stores pvar ~equal:Pvar.equal with
          | Some id when List.mem spilled id ~equal:Ident.equal ->
              None
          | Some id ->
              value_of pred id ~fuel:(fuel - 1)
          | None ->
              local_before pred pvar ~fuel:(fuel - 1) )
      | _ ->
          None
  in
  (* the locals stored only mutex values (of one field), or spill-slot copies of them *)
  let global_locals =
    let values_by_local =
      List.fold facts ~init:Pvar.Map.empty ~f:(fun map (node, (_, _, _, _, spilled, stores)) ->
          List.fold stores ~init:map ~f:(fun map (pvar, id) ->
              let value =
                if List.mem spilled id ~equal:Ident.equal then `Spilled
                else match value_of node id ~fuel:8 with Some f -> `Field f | None -> `Other
              in
              Pvar.Map.update pvar
                (function None -> Some [value] | Some values -> Some (value :: values))
                map ) )
    in
    Pvar.Map.filter_map
      (fun _ values ->
        if List.exists values ~f:(function `Other -> true | _ -> false) then None
        else
          match List.filter_map values ~f:(function `Field f -> Some f | _ -> None) with
          | f :: rest when List.for_all rest ~f:(Fieldname.equal f) ->
              Some f
          | _ ->
              None )
      values_by_local
  in
  let resolve node id =
    match value_of node id ~fuel:8 with
    | Some field ->
        Some field
    | None ->
        let _, _, locals, _, _, _ = facts_of node in
        Option.bind (List.Assoc.find locals id ~equal:Ident.equal) ~f:(fun pvar ->
            Pvar.Map.find_opt pvar global_locals )
  in
  (* the one mutex all of [found] are, if each is traced to one *)
  let only = function
    | Some field :: rest when List.for_all rest ~f:(Option.exists ~f:(Fieldname.equal field)) ->
        Some field
    | _ ->
        None
  in
  Procdesc.fold_nodes proc_desc ~init:[] ~f:(fun sites node ->
      (* every lock effect of a node gets the node's mutex, so a node calling methods of more than
         one mutex, or of one not traced, has none *)
      let calls = ref [] and tested = ref [] in
      Instrs.iter (Procdesc.Node.get_instrs node) ~f:(fun (instr : Sil.instr) ->
          match instr with
          | Call (_, Const (Cfun callee), args, _, _) when is_coroutine_mutex_method callee ->
              let mutex =
                match args with (Var receiver, _) :: _ -> resolve node receiver | _ -> None
              in
              calls := mutex :: !calls
          | Prune (exp, _, _, _) ->
              (* a test of the result of [tryLock], usually through a local: the analysis only
                 gives the site's mutex to a test of a [tryLock] choice *)
              Exp.free_vars exp
              |> Sequence.iter ~f:(fun id ->
                  Option.iter (resolve node id) ~f:(fun field -> tested := Some field :: !tested) )
          | _ ->
              () ) ;
      let site = if List.is_empty !calls then only !tested else only !calls in
      Option.value_map site ~default:sites ~f:(fun field ->
          (Procdesc.Node.get_id node, field) :: sites ) )


let calls_a_coroutine_mutex proc_desc =
  Procdesc.fold_instrs proc_desc ~init:false ~f:(fun found _ (instr : Sil.instr) ->
      found
      ||
      match instr with
      | Call (_, Const (Cfun callee), _, _, _) ->
          is_coroutine_mutex_method callee
      | _ ->
          false )


(* the mutex sites of a method of a class kotlinc compiled that calls a coroutine mutex, outside the
   state machines [kotlin_resumptions] handles: a reader under [tryLock], say *)
let coroutine_mutex_sites_of tenv proc_desc =
  match Procdesc.get_proc_name proc_desc with
  | Java java_pname
    when is_kotlin_compiled tenv (Procname.Java.get_class_type_name java_pname)
         && calls_a_coroutine_mutex proc_desc ->
      coroutine_mutex_sites proc_desc
  | _ ->
      []


module PinnedCache = Concurrent.MakeCache (Typ.Name)

let pinned_cache = PinnedCache.create ~name:"racerd pinned coroutine mutexes"

(* [Mutex()] in Kotlin: an unlocked mutex nobody else has yet *)
let is_new_unlocked_mutex (callee : Procname.t) (args : (Exp.t * Typ.t) list) =
  match callee with
  | Java java_pname
    when String.equal (Procname.Java.get_class_name java_pname) "kotlinx.coroutines.sync.MutexKt"
    -> (
    match (Procname.Java.get_method java_pname, args) with
    | "Mutex", [(Const (Cint locked), _)] ->
        IntLit.iszero locked
    | "Mutex$default", [_; (Const (Cint mask), _); _] ->
        (* the default of [locked], false, is taken *)
        Option.exists (IntLit.to_int mask) ~f:(fun mask -> Int.equal (mask land 1) 1)
    | _ ->
        false )
  | _ ->
      false


(* Whether the field [field] of a class kotlinc compiled can only be accessed by the code of its
   class: kotlinc makes the backing field of a property private, except for [@JvmField], [lateinit]
   and [const], and it keeps [@JvmField] in the class file. A [const] is static and a [lateinit] is
   a [var] of a reference type, so the field must be final (a [val]), or with [~primitive_var] of a
   primitive type. *)
let is_private_kotlin_field ?(primitive_var = false) tenv field =
  let cls = Fieldname.get_class_name field in
  is_kotlin_compiled tenv cls
  && Tenv.lookup tenv cls
     |> Option.exists ~f:(fun ({fields} : Struct.t) ->
         List.exists fields ~f:(fun ({name; typ; annot} : Struct.field) ->
             Fieldname.equal name field
             && ( Annot.Item.is_final annot
                || (primitive_var && match typ.desc with Tint _ | Tfloat _ -> true | _ -> false) )
             && not
                  (List.exists annot ~f:(fun ({class_name} : Annot.t) ->
                       String.equal class_name "kotlin.jvm.JvmField" ) ) ) )


(* Whether no code but the holder's can release the coroutine mutex [field] of class [cls] while it
   is held. The mutex must be exclusive to [cls]: a private field (see [is_private_kotlin_field])
   that only the constructors of [cls] assign, each a mutex it has just created that goes nowhere
   else. Its value then only ever reaches [Mutex] methods as their receiver (it is never passed,
   stored, or returned), and every procedure that unlocks it also locks it. The methods of [cls]
   are read, and those of the nested classes [cls] instantiates. That a procedure only unlocks the
   mutex where it holds it is checked when the accesses are reported, see
   [RacerDDomain.unheld_unlocks]. *)
let is_pinned_mutex tenv field =
  let cls = Fieldname.get_class_name field in
  let known = PinnedCache.lookup pinned_cache cls |> Option.value ~default:[] in
  match List.Assoc.find known field ~equal:Fieldname.equal with
  | Some pinned ->
      pinned
  | None when not (is_private_kotlin_field tenv field) ->
      PinnedCache.add pinned_cache cls ((field, false) :: known) ;
      false
  | None ->
      let assigned = ref false in
      let prefix = Typ.Name.name cls ^ "$" in
      let methods_of name =
        Tenv.lookup tenv name
        |> Option.value_map ~default:[] ~f:(fun ({methods} : Struct.t) ->
            List.map methods ~f:Struct.name_of_tenv_method )
      in
      (* whether [pname] keeps the field pinned, and the nested classes it instantiates *)
      let check pname =
        match Procdesc.load pname with
        | None ->
            (* a procedure whose code is not known could release it *)
            (false, [])
        | Some pdesc ->
            let initialises =
              Procname.is_constructor pname
              && Option.exists (Procname.get_class_type_name pname) ~f:(Typ.Name.equal cls)
            in
            let locals = ref [] and nested = ref [] in
            (* the locals stored a new mutex, and those also stored anything else *)
            let fresh_locals = ref [] and stale_locals = ref [] in
            let locks = ref false and unlocks = ref false and escapes = ref false in
            (* the first pass only learns which locals hold the mutex, or a new one in a
               constructor; the second decides *)
            let pass ~final =
              let values = ref [] and fresh = ref [] in
              let mem ids = function
                | Exp.Var id ->
                    List.mem !ids id ~equal:Ident.equal
                | _ ->
                    false
              in
              let is_value = mem values and is_fresh = mem fresh in
              let add pvars pvar =
                if not (List.mem !pvars pvar ~equal:Pvar.equal) then pvars := pvar :: !pvars
              in
              Procdesc.iter_instrs
                (fun _ (instr : Sil.instr) ->
                  match instr with
                  | Load {id; e= Lfield (_, field', _)} when Fieldname.equal field field' ->
                      values := id :: !values
                  | Load {id; e= Lvar pvar} when List.mem !locals pvar ~equal:Pvar.equal ->
                      values := id :: !values
                  | Load {id; e= Lvar pvar}
                    when List.mem !fresh_locals pvar ~equal:Pvar.equal
                         && not (List.mem !stale_locals pvar ~equal:Pvar.equal) ->
                      fresh := id :: !fresh
                  | Call ((ret, _), Const (Cfun callee), args, _, _)
                    when initialises && is_new_unlocked_mutex callee args ->
                      fresh := ret :: !fresh
                  | Store {e1= Lfield (_, field', _); e2} when Fieldname.equal field field' ->
                      (* the field may then hold another mutex than the one locked, or one that
                         others have *)
                      if final then
                        if initialises && is_fresh e2 then assigned := true else escapes := true
                  | Store {e1= Lvar pvar; e2} when not (Pvar.is_return pvar) ->
                      if is_value e2 then add locals pvar ;
                      if is_fresh e2 then add fresh_locals pvar else add stale_locals pvar
                  | Store {e1= Lfield (_, slot, _); e2} when is_value e2 && is_spill_slot slot ->
                      (* spilled into this procedure's own continuation across a suspension *)
                      ()
                  | Store {e2} when final && (is_value e2 || is_fresh e2) ->
                      escapes := true
                  | Call (_, Const (Cfun callee), (receiver, _) :: rest, _, _)
                    when final && is_coroutine_mutex_method callee ->
                      if is_value receiver then (
                        if is_coroutine_mutex_acquire callee then locks := true ;
                        if is_coroutine_mutex_release callee then unlocks := true ) ;
                      if List.exists rest ~f:(fun (arg, _) -> is_value arg || is_fresh arg) then
                        escapes := true
                  | Call (_, Const (Cfun callee), args, _, _) when final ->
                      if List.exists args ~f:(fun (arg, _) -> is_value arg || is_fresh arg) then
                        escapes := true ;
                      Option.iter (Procname.get_class_type_name callee) ~f:(fun name ->
                          if
                            Procname.is_constructor callee
                            && String.is_prefix (Typ.Name.name name) ~prefix
                          then nested := name :: !nested )
                  | _ ->
                      () )
                pdesc
            in
            pass ~final:false ;
            pass ~final:true ;
            ((not !escapes) && ((not !unlocks) || !locks), !nested)
      in
      let rec scan visited = function
        | [] ->
            true
        | name :: rest when List.mem visited name ~equal:Typ.Name.equal ->
            scan visited rest
        | name :: rest ->
            let ok, nested =
              List.fold (methods_of name) ~init:(true, []) ~f:(fun (ok, nested) pname ->
                  if ok then
                    let ok', nested' = check pname in
                    (ok', nested' @ nested)
                  else (ok, nested) )
            in
            ok && scan (name :: visited) (nested @ rest)
      in
      (* the class's own code must be known: without it nothing is verified *)
      let pinned = (not (List.is_empty (methods_of cls))) && scan [] [cls] && !assigned in
      PinnedCache.add pinned_cache cls ((field, pinned) :: known) ;
      pinned


let exclusive_cache = PinnedCache.create ~name:"racerd exclusive containers"

(* Whether the collection the field [field] of class [cls] holds belongs to one object of [cls]: a
   private field (see [is_private_kotlin_field]) that only the constructors of [cls] assign, each a
   [java.util] collection it has just allocated, and whose value is only ever the receiver of an
   instance method call (it is never stored elsewhere, passed, or returned). The methods of [cls]
   and of the nested classes [cls] instantiates are read. *)
let is_exclusive_container tenv field =
  let cls = Fieldname.get_class_name field in
  let known = PinnedCache.lookup exclusive_cache cls |> Option.value ~default:[] in
  match List.Assoc.find known field ~equal:Fieldname.equal with
  | Some exclusive ->
      exclusive
  | None when not (is_private_kotlin_field tenv field) ->
      PinnedCache.add exclusive_cache cls ((field, false) :: known) ;
      false
  | None ->
      let assigned = ref false in
      let prefix = Typ.Name.name cls ^ "$" in
      let methods_of name =
        Tenv.lookup tenv name
        |> Option.value_map ~default:[] ~f:(fun ({methods} : Struct.t) ->
            List.map methods ~f:Struct.name_of_tenv_method )
      in
      let is_new_collection (callee : Procname.t) (args : (Exp.t * Typ.t) list) =
        Procname.equal callee BuiltinDecl.__new
        &&
        match args with
        | [(Sizeof {typ= {desc= Tstruct name}}, _)] ->
            String.is_prefix (Typ.Name.name name) ~prefix:"java.util."
        | _ ->
            false
      in
      (* whether [pname] keeps the collection exclusive, and the nested classes it instantiates *)
      let check pname =
        match Procdesc.load pname with
        | None ->
            (false, [])
        | Some pdesc ->
            let initialises =
              Procname.is_constructor pname
              && Option.exists (Procname.get_class_type_name pname) ~f:(Typ.Name.equal cls)
            in
            let locals = ref [] and nested = ref [] and escapes = ref false in
            (* whether the last store to [pvar] in [node], if any, stores a collection the node
               has just allocated *)
            let last_store node pvar =
              let news = ref [] and last = ref None in
              Instrs.iter (Procdesc.Node.get_instrs node) ~f:(fun (instr : Sil.instr) ->
                  match instr with
                  | Call ((ret, _), Const (Cfun callee), args, _, _)
                    when initialises && is_new_collection callee args ->
                      news := ret :: !news
                  | Store {e1= Lvar pvar'; e2} when Pvar.equal pvar pvar' ->
                      last :=
                        Some
                          ( match e2 with
                          | Var id ->
                              List.mem !news id ~equal:Ident.equal
                          | _ ->
                              false )
                  | _ ->
                      () ) ;
              !last
            in
            (* a local read where no store to it precedes in the node holds a new collection if
               the last store to it along the single predecessors does *)
            let rec fresh_before node pvar ~fuel =
              fuel > 0
              &&
              match Procdesc.Node.get_preds node with
              | [pred] -> (
                match last_store pred pvar with
                | Some fresh ->
                    fresh
                | None ->
                    fresh_before pred pvar ~fuel:(fuel - 1) )
              | _ ->
                  false
            in
            let pass ~final =
              let values = ref [] and fresh = ref [] in
              let mem ids = function
                | Exp.Var id ->
                    List.mem !ids id ~equal:Ident.equal
                | _ ->
                    false
              in
              let is_value = mem values and is_fresh = mem fresh in
              let uses e = is_value e || is_fresh e in
              Procdesc.iter_nodes
                (fun node ->
                  (* the stores to locals so far in [node], latest first, and whether each stores a
                     new collection *)
                  let stored = ref [] in
                  Instrs.iter (Procdesc.Node.get_instrs node) ~f:(fun (instr : Sil.instr) ->
                      match instr with
                      | Load {id; e= Lfield (_, field', _)} when Fieldname.equal field field' ->
                          values := id :: !values
                      | Load {id; e= Lvar pvar} ->
                          if List.mem !locals pvar ~equal:Pvar.equal then values := id :: !values ;
                          let fresh_local =
                            initialises
                            &&
                            match List.Assoc.find !stored pvar ~equal:Pvar.equal with
                            | Some fresh ->
                                fresh
                            | None ->
                                fresh_before node pvar ~fuel:8
                          in
                          if fresh_local then fresh := id :: !fresh
                      | Call ((ret, _), Const (Cfun callee), args, _, _)
                        when initialises && is_new_collection callee args ->
                          fresh := ret :: !fresh
                      | Call ((ret, _), Const (Cfun callee), (arg, _) :: _, _, _)
                        when Procname.equal callee BuiltinDecl.__cast ->
                          (* the same object, e.g. a new [ArrayList] as the [List] of the field *)
                          if is_fresh arg then fresh := ret :: !fresh ;
                          if is_value arg then values := ret :: !values
                      | Store {e1= Lfield (_, field', _); e2} when Fieldname.equal field field' ->
                          if final then
                            if initialises && is_fresh e2 then assigned := true else escapes := true
                      | Store {e1= Lvar pvar; e2} when not (Pvar.is_return pvar) ->
                          if is_value e2 && not (List.mem !locals pvar ~equal:Pvar.equal) then
                            locals := pvar :: !locals ;
                          stored := (pvar, is_fresh e2) :: !stored
                      | Store {e2} when final && uses e2 ->
                          escapes := true
                      | Call (_, Const (Cfun callee), (receiver, _) :: rest, _, _) when final ->
                          let instance_call =
                            match callee with
                            | Java java_pname ->
                                not (Procname.Java.is_static java_pname)
                            | _ ->
                                false
                          in
                          if
                            (uses receiver && not instance_call)
                            || List.exists rest ~f:(fun (e, _) -> uses e)
                          then escapes := true ;
                          Option.iter (Procname.get_class_type_name callee) ~f:(fun name ->
                              if
                                Procname.is_constructor callee
                                && String.is_prefix (Typ.Name.name name) ~prefix
                              then nested := name :: !nested )
                      | _ ->
                          () ) )
                pdesc
            in
            pass ~final:false ;
            pass ~final:true ;
            (not !escapes, !nested)
      in
      let rec scan visited = function
        | [] ->
            true
        | name :: rest when List.mem visited name ~equal:Typ.Name.equal ->
            scan visited rest
        | name :: rest ->
            let ok, nested =
              List.fold (methods_of name) ~init:(true, []) ~f:(fun (ok, nested) pname ->
                  if ok then
                    let ok', nested' = check pname in
                    (ok', nested' @ nested)
                  else (ok, nested) )
            in
            ok && scan (name :: visited) (nested @ rest)
      in
      let exclusive = (not (List.is_empty (methods_of cls))) && scan [] [cls] && !assigned in
      PinnedCache.add exclusive_cache cls ((field, exclusive) :: known) ;
      exclusive


type resumption_arm = {prune: Procdesc.Node.id; suspension: Procdesc.Node.id; never_taken: bool}

type kotlin_resumptions =
  {arms: resumption_arm list; mutex_sites: (Procdesc.Node.id * Fieldname.t) list}

let no_resumptions = {arms= []; mutex_sites= []}

(* the continuation classes kotlinc generates for method [method_name] of [cls] *)
let own_continuation_prefix cls method_name = Typ.Name.name cls ^ "$" ^ method_name ^ "$"

let is_virtual_call ({cf_virtual; cf_interface} : CallFlags.t) = cf_virtual || cf_interface

(* A call to the suspend function [callee] cannot suspend when the continuation it is given reaches
   nothing that could resume it later: it only goes to builtins, into the callee's own continuation
   (whose completion it is), or to suspend functions that cannot suspend either, called directly.
   Then the callee never returns the suspension marker with a way back, and the caller is never
   resumed after it. *)
let rec never_suspends tenv ~fuel callee =
  fuel > 0
  &&
  match (callee, Procdesc.load callee) with
  | Procname.Java java_pname, Some pdesc -> (
    match List.last (Procdesc.get_formals pdesc) with
    | Some (_, typ, _) when is_continuation_type tenv typ ->
        let prefix =
          own_continuation_prefix
            (Procname.Java.get_class_type_name java_pname)
            (Procname.Java.get_method java_pname)
        in
        let is_own_constructor pname =
          Procname.is_constructor pname
          && Procname.get_class_type_name pname
             |> Option.exists ~f:(fun name -> String.is_prefix (Typ.Name.name name) ~prefix)
        in
        let mem ids id = List.mem ids id ~equal:Ident.equal in
        let holds ids (exp : Exp.t) = match exp with Var id -> mem ids id | _ -> false in
        let escapes =
          Procdesc.fold_instrs pdesc ~init:(Some [])
            ~f:(fun continuations _node (instr : Sil.instr) ->
              Option.bind continuations ~f:(fun ids ->
                  match instr with
                  | Load {id; typ} when is_continuation_type tenv typ ->
                      Some (id :: ids)
                  | Store {e1= Lvar _; e2} when holds ids e2 ->
                      Some ids
                  | Store {e2} when holds ids e2 ->
                      None
                  | Call ((ret, _), Const (Cfun pname), args, _, flags)
                    when List.exists args ~f:(fun (arg, _) -> holds ids arg) ->
                      if Procname.equal pname BuiltinDecl.__cast then Some (ret :: ids)
                      else if BuiltinDecl.is_declared pname || is_own_constructor pname then
                        Some ids
                      else if
                        (not (is_virtual_call flags)) && never_suspends tenv ~fuel:(fuel - 1) pname
                      then Some ids
                      else None
                  | Call (_, _, args, _, _) when List.exists args ~f:(fun (arg, _) -> holds ids arg)
                    ->
                      None
                  | _ ->
                      Some ids ) )
        in
        Option.is_some escapes
    | _ ->
        false )
  | _ ->
      false


let kotlin_resumptions tenv proc_desc =
  (* which variables hold this method's own continuation, if the method is a kotlinc state machine *)
  let holds_own_continuation =
    match Procdesc.get_proc_name proc_desc with
    | Java java_pname ->
        let cls = Procname.Java.get_class_type_name java_pname in
        let method_name = Procname.Java.get_method java_pname in
        let formals = Procdesc.get_formals proc_desc in
        let completes_a_continuation =
          match List.last formals with
          | Some (_, {Typ.desc= Tptr ({desc= Tstruct name}, _)}, _) ->
              Typ.Name.equal name kotlin_continuation_interface
          | _ ->
              false
        in
        if String.equal method_name "invokeSuspend" then
          (* kotlinc puts a state machine in [invokeSuspend] only for a suspend lambda; the
             continuation of a suspend function only calls the function back *)
          let is_suspend_lambda name _ =
            List.mem
              [ "kotlin.coroutines.jvm.internal.SuspendLambda"
              ; "kotlin.coroutines.jvm.internal.RestrictedSuspendLambda" ]
              (Typ.Name.name name) ~equal:String.equal
          in
          if Tenv.mem_supers tenv cls ~f:is_suspend_lambda && is_kotlin_compiled tenv cls then
            Some (fun pvar -> Pvar.is_this pvar)
          else None
        else if completes_a_continuation && is_kotlin_compiled tenv cls then
          (* the locals assigned only a new continuation of this method's own class, or the
             completion cast to that class *)
          let prefix = own_continuation_prefix cls method_name in
          let is_own_class (typ : Typ.t) =
            match typ.desc with
            | Tstruct name | Tptr ({desc= Tstruct name}, _) ->
                String.is_prefix (Typ.Name.name name) ~prefix
                && PatternMatch.Java.is_kotlin_coroutine_continuation tenv name
            | _ ->
                false
          in
          let completion =
            Option.map (List.last formals) ~f:(fun (name, _, _) ->
                Pvar.mk name (Procname.Java java_pname) )
          in
          let good, bad =
            Procdesc.fold_instrs proc_desc
              ~init:(([], []), ([], []))
              ~f:(fun ((owns, completions), (good, bad)) _node (instr : Sil.instr) ->
                match instr with
                | Call ((ret, _), Const (Cfun pname), [(Sizeof {typ}, _)], _, _)
                  when Procname.equal pname BuiltinDecl.__new && is_own_class typ ->
                    ((ret :: owns, completions), (good, bad))
                | Load {id; e= Lvar pvar} when Option.exists completion ~f:(Pvar.equal pvar) ->
                    ((owns, id :: completions), (good, bad))
                | Call ((ret, _), Const (Cfun pname), [(Var id, _); (Sizeof {typ}, _)], _, _)
                  when Procname.equal pname BuiltinDecl.__cast
                       && List.mem completions id ~equal:Ident.equal
                       && is_own_class typ ->
                    ((ret :: owns, completions), (good, bad))
                | Store {e1= Lvar pvar; e2= Var id} when List.mem owns id ~equal:Ident.equal ->
                    ((owns, completions), (pvar :: good, bad))
                | Store {e1= Lvar pvar} ->
                    ((owns, completions), (good, pvar :: bad))
                | _ ->
                    ((owns, completions), (good, bad)) )
            |> snd
          in
          let own = List.filter good ~f:(fun pvar -> not (List.mem bad pvar ~equal:Pvar.equal)) in
          if List.is_empty own then None else Some (fun pvar -> List.mem own pvar ~equal:Pvar.equal)
        else None
    | _ ->
        None
  in
  match holds_own_continuation with
  | None ->
      no_resumptions
  | Some _ when not (calls_a_coroutine_mutex proc_desc) ->
      (* no mutex site: the arms could not change a report, see [RacerDProcAnalysis.compute_post] *)
      no_resumptions
  | Some holds_own ->
      let cls, nested_prefix =
        match Procdesc.get_proc_name proc_desc with
        | Java java_pname ->
            let cls = Procname.Java.get_class_type_name java_pname in
            (Some cls, Typ.Name.name cls ^ "$")
        | _ ->
            (None, "")
      in
      let mutex_sites = coroutine_mutex_sites proc_desc in
      let is_label field = String.equal (Fieldname.get_field_name field) "label" in
      let resumed_label (exp : Exp.t) =
        match exp with Const (Cint k) when not (IntLit.iszero k) -> Some k | _ -> None
      in
      (* per node, in order: the arms, label stores and calls on the continuation, each call with
         its return identifier, whether it is given the receiver or a mutex, and the local its
         result is stored in *)
      let scan node =
        let loaded = ref [] and receivers = ref [] and mutexes = ref [] in
        let source id = List.Assoc.find !loaded id ~equal:Ident.equal in
        let label_of = ref [] in
        let arms = ref [] and stores = ref [] and calls = ref [] in
        let given id =
          List.mem !receivers id ~equal:Ident.equal || List.mem !mutexes id ~equal:Ident.equal
        in
        Instrs.iter (Procdesc.Node.get_instrs node) ~f:(fun (instr : Sil.instr) ->
            match instr with
            | Load {id; e= Lvar pvar} when holds_own pvar ->
                loaded := (id, pvar) :: !loaded ;
                if Pvar.is_this pvar then receivers := id :: !receivers
            | Load {id; e= Lvar pvar} when Pvar.is_this pvar ->
                receivers := id :: !receivers
            | Load {id; typ} when is_coroutine_mutex_type typ ->
                mutexes := id :: !mutexes
            | Load {id; e= Lfield ({exp= Var base}, field, _)} when is_label field ->
                Option.iter (source base) ~f:(fun pvar -> label_of := (id, pvar) :: !label_of)
            | Prune (BinOp (Eq, Var id, value), _, _, _) | Prune (BinOp (Eq, value, Var id), _, _, _)
              -> (
              match (List.Assoc.find !label_of id ~equal:Ident.equal, resumed_label value) with
              | Some pvar, Some k ->
                  arms := (k, pvar) :: !arms
              | _ ->
                  () )
            | Store {e1= Lfield ({exp= Var base}, field, _); e2= value} when is_label field -> (
              match (source base, resumed_label value) with
              | Some pvar, Some k ->
                  stores := (k, pvar, List.length !calls) :: !stores
              | _ ->
                  () )
            | Call ((ret, _), Const (Cfun callee), args, _, flags) ->
                let continuations, passes =
                  List.fold args ~init:([], false) ~f:(fun (continuations, passes) (arg, _) ->
                      match (arg : Exp.t) with
                      | Var id ->
                          ( Option.value_map (source id) ~default:continuations ~f:(fun pvar ->
                                pvar :: continuations )
                          , passes || given id )
                      | _ ->
                          (continuations, passes) )
                in
                calls := (callee, flags, continuations, ret, passes) :: !calls
            | _ ->
                () ) ;
        (List.rev !arms, List.rev !stores, List.rev !calls)
      in
      let scanned =
        Procdesc.fold_nodes proc_desc ~init:[] ~f:(fun acc node -> (node, scan node) :: acc)
      in
      let scan_of node =
        List.find_map scanned ~f:(fun (node', scanned) ->
            Option.some_if (Procdesc.Node.equal node node') scanned )
      in
      let fuel = 3 in
      (* the call that suspends after [label = k] on [pvar]: the first call after the store in its
         node, or the first call of its only successor, and it must take that continuation *)
      let suspension_call store_node pvar ~calls_before =
        let takes ((_, _, continuations, _, _) as call) =
          Option.some_if (List.mem continuations pvar ~equal:Pvar.equal) call
        in
        let _, _, calls = Option.value_exn (scan_of store_node) in
        match List.drop calls calls_before with
        | call :: _ ->
            Option.map (takes call) ~f:(fun call -> (call, store_node))
        | [] -> (
          match Procdesc.Node.get_succs store_node with
          | [next] -> (
            match scan_of next with
            | Some (_, _, call :: _) ->
                Option.map (takes call) ~f:(fun call -> (call, next))
            | _ ->
                None )
          | _ ->
              None )
      in
      let of_own_class callee =
        Procname.get_class_type_name callee
        |> Option.exists ~f:(fun name ->
            Option.exists cls ~f:(Typ.Name.equal name)
            || String.is_prefix (Typ.Name.name name) ~prefix:nested_prefix )
      in
      (* [Some never_taken] for a call an arm may resume after: the mutex's [lock]; a call that
         cannot suspend, whose arm is never taken; or a genuine suspension that is not given the
         receiver or a mutex outside the class. Whether the locks held at a genuine suspension are
         retained is checked on the analysis, see [RacerDProcAnalysis]. *)
      let classify (callee, flags, _, _, passes) =
        if is_coroutine_mutex_lock callee then Some false
        else if (not (is_virtual_call flags)) && never_suspends tenv ~fuel callee then Some true
        else if (not passes) || of_own_class callee then Some false
        else None
      in
      let succs_within node steps =
        let rec walk frontier visited steps =
          if steps <= 0 || List.is_empty frontier then visited
          else
            let visited = frontier @ visited in
            let next =
              List.concat_map frontier ~f:Procdesc.Node.get_succs
              |> List.filter ~f:(fun n -> not (List.mem visited n ~equal:Procdesc.Node.equal))
            in
            walk next visited (steps - 1)
        in
        walk (Procdesc.Node.get_succs node) [] steps
      in
      (* the local holding COROUTINE_SUSPENDED, read once at entry and assigned nothing else *)
      let suspended_marker =
        let is_marker_call (callee : Procname.t) =
          match callee with
          | Java java_pname ->
              String.equal
                (Procname.Java.get_class_name java_pname)
                "kotlin.coroutines.intrinsics.IntrinsicsKt"
              && String.equal (Procname.Java.get_method java_pname) "getCOROUTINE_SUSPENDED"
          | _ ->
              false
        in
        let _rets, markers, others =
          Procdesc.fold_instrs proc_desc ~init:([], [], [])
            ~f:(fun (rets, markers, others) _ (instr : Sil.instr) ->
              match instr with
              | Call ((ret, _), Const (Cfun callee), [], _, _) when is_marker_call callee ->
                  (ret :: rets, markers, others)
              | Store {e1= Lvar pvar; e2= Var id} when List.mem rets id ~equal:Ident.equal ->
                  (rets, pvar :: markers, others)
              | Store {e1= Lvar pvar} ->
                  (rets, markers, pvar :: others)
              | _ ->
                  (rets, markers, others) )
        in
        match List.dedup_and_sort markers ~compare:Pvar.compare with
        | [marker] when not (List.mem others marker ~equal:Pvar.equal) ->
            Some marker
        | _ ->
            None
      in
      let loads_of node pvar =
        Instrs.fold (Procdesc.Node.get_instrs node) ~init:[] ~f:(fun ids (instr : Sil.instr) ->
            match instr with
            | Load {id; e= Lvar pvar'} when Pvar.equal pvar pvar' ->
                id :: ids
            | _ ->
                ids )
      in
      (* B2: the call really is a suspension point. The local its result is stored in reaches, with
         no other store to it on the way, a test that holds only when it is the marker, and that
         test's straight-line branch returns the marker. *)
      let result_controls_return call_node ret =
        match suspended_marker with
        | None ->
            false
        | Some marker -> (
            let result_local =
              Instrs.find_map (Procdesc.Node.get_instrs call_node) ~f:(fun (instr : Sil.instr) ->
                  match instr with
                  | Store {e1= Lvar pvar; e2= Var id} when Ident.equal id ret ->
                      Some pvar
                  | _ ->
                      None )
            in
            match result_local with
            | None ->
                false
            | Some result ->
                let stores_result node =
                  Instrs.exists (Procdesc.Node.get_instrs node) ~f:(fun (instr : Sil.instr) ->
                      match instr with
                      | Store {e1= Lvar pvar} ->
                          Pvar.equal pvar result
                      | _ ->
                          false )
                in
                let tests_marker node =
                  let results = loads_of node result and markers = loads_of node marker in
                  let mentions ids (exp : Exp.t) =
                    match exp with Var id -> List.mem ids id ~equal:Ident.equal | _ -> false
                  in
                  let pair a b =
                    (mentions results a && mentions markers b)
                    || (mentions markers a && mentions results b)
                  in
                  Instrs.exists (Procdesc.Node.get_instrs node) ~f:(fun (instr : Sil.instr) ->
                      match instr with
                      | Prune (BinOp (Eq, a, b), _, _, _)
                      | Prune (UnOp (LNot, BinOp (Ne, a, b), _), _, _, _) ->
                          pair a b
                      | _ ->
                          false )
                in
                let returns_marker node =
                  let markers = loads_of node marker in
                  Instrs.exists (Procdesc.Node.get_instrs node) ~f:(fun (instr : Sil.instr) ->
                      match instr with
                      | Store {e1= Lvar pvar; e2= Var id} ->
                          Pvar.is_return pvar && List.mem markers id ~equal:Ident.equal
                      | _ ->
                          false )
                in
                let rec branch_returns node steps =
                  steps > 0
                  && ( returns_marker node
                     ||
                     match Procdesc.Node.get_succs node with
                     | [next] ->
                         branch_returns next (steps - 1)
                     | _ ->
                         false )
                in
                let rec search frontier visited steps =
                  steps > 0
                  && (not (List.is_empty frontier))
                  && ( List.exists frontier ~f:(fun node ->
                           (not (stores_result node)) && tests_marker node && branch_returns node 4 )
                     ||
                     let visited = frontier @ visited in
                     let next =
                       List.concat_map frontier ~f:(fun node ->
                           if stores_result node then [] else Procdesc.Node.get_succs node )
                       |> List.filter ~f:(fun n ->
                           not (List.mem visited n ~equal:Procdesc.Node.equal) )
                     in
                     search next visited (steps - 1) )
                in
                search (Procdesc.Node.get_succs call_node) [call_node] 6 )
      in
      (* exactly kotlinc's [Result] check, [kotlin.ResultKt.throwOnFailure] *)
      let is_throw_on_failure (callee : Procname.t) =
        match callee with
        | Java java_pname ->
            String.equal (Procname.Java.get_class_name java_pname) "kotlin.ResultKt"
            && String.equal (Procname.Java.get_method java_pname) "throwOnFailure"
            && Procname.Java.is_static java_pname
        | _ ->
            false
      in
      (* B2: the resumed code before the join only restores: loads, local stores, the result check
         and casts *)
      let rec restores_only node steps =
        steps > 0
        &&
        match Procdesc.Node.get_succs node with
        | [next] when List.length (Procdesc.Node.get_preds next) >= 2 ->
            true
        | [next] ->
            Instrs.for_all (Procdesc.Node.get_instrs next) ~f:(fun (instr : Sil.instr) ->
                match instr with
                | Load _ | Store {e1= Lvar _} | Metadata _ ->
                    true
                | Call (_, Const (Cfun pname), _, _, _) ->
                    is_throw_on_failure pname || Procname.equal pname BuiltinDecl.__cast
                | _ ->
                    false )
            && restores_only next (steps - 1)
        | _ :: _ :: _ as nexts ->
            List.for_all nexts ~f:(fun n -> List.length (Procdesc.Node.get_preds n) >= 2)
        | [] ->
            false
      in
      (* the node where arm [arm_node]'s straight-line code joins other code, if the call at
         [call_node] reaches it directly within a few steps *)
      let joins_direct_path arm_node call_node =
        let is_join node = List.length (Procdesc.Node.get_preds node) >= 2 in
        (* the joins the arm's straight-line code ends in: one join, or the branches of a test
           that both paths make right after it *)
        let rec joins node steps =
          if steps <= 0 then None
          else
            match Procdesc.Node.get_succs node with
            | [next] when is_join next ->
                Some [next]
            | [next] ->
                joins next (steps - 1)
            | _ :: _ :: _ as nexts when List.for_all nexts ~f:is_join ->
                Some nexts
            | _ ->
                None
        in
        let reachable = succs_within call_node 8 in
        Option.exists (joins arm_node 16)
          ~f:(List.for_all ~f:(fun target -> List.mem reachable target ~equal:Procdesc.Node.equal))
      in
      let arms =
        List.concat_map scanned ~f:(fun (node, (arms, _, _)) ->
            List.map arms ~f:(fun (k, pvar) -> (node, k, pvar)) )
      in
      let stores =
        List.concat_map scanned ~f:(fun (node, (_, stores, _)) ->
            List.map stores ~f:(fun (k, pvar, calls_before) -> (node, k, pvar, calls_before)) )
      in
      let arm_of (arm_node, k, pvar) =
        if not (Int.equal (List.count arms ~f:(fun (_, k', _) -> IntLit.eq k k')) 1) then None
        else
          match List.filter stores ~f:(fun (_, k', _, _) -> IntLit.eq k k') with
          | [(store_node, _, pvar', calls_before)] when Pvar.equal pvar pvar' ->
              suspension_call store_node pvar ~calls_before
              |> Option.bind ~f:(fun (((_, _, _, ret, _) as call), call_node) ->
                  Option.bind (classify call) ~f:(fun never_taken ->
                      if
                        joins_direct_path arm_node call_node
                        && result_controls_return call_node ret
                        && restores_only arm_node 16
                      then
                        Some
                          { prune= Procdesc.Node.get_id arm_node
                          ; suspension= Procdesc.Node.get_id call_node
                          ; never_taken }
                      else None ) )
          | _ ->
              None
      in
      let resolved = List.map arms ~f:arm_of in
      if (not (List.is_empty arms)) && List.for_all resolved ~f:Option.is_some then
        {arms= List.filter_map resolved ~f:Fn.id; mutex_sites}
      else no_resumptions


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

   Ordered so that the free tests come first. This runs on every field access the analysis sees,
   in every language, and both of the real tests cost a lookup: [is_kotlin_coroutine_continuation]
   walks the supers and [get_typ] walks the expression. Matching the receiver as a [JavaClass]
   first rules out every C/C++/ObjC access with a pattern match and no work at all, and [get_typ]
   is reached only for an access whose receiver really is a generated continuation. *)
let is_kotlin_captured_local_cell_access (access : 'a MemoryAccess.t) prefix_exp tenv =
  let prefix_is_captured_cell () =
    match HilExp.AccessExpression.get_typ prefix_exp tenv with
    | Some ({Typ.desc= Tstruct typename} | {desc= Tptr ({desc= Tstruct typename}, _)}) ->
        PatternMatch.Java.is_kotlin_captured_var_cell typename
    | _ ->
        false
  in
  match (access, snd (HilExp.AccessExpression.get_base prefix_exp)) with
  | ( MemoryAccess.FieldAccess _
    , ( {Typ.desc= Tstruct (JavaClass _ as base_typename)}
      | {desc= Tptr ({desc= Tstruct (JavaClass _ as base_typename)}, _)} ) ) ->
      PatternMatch.Java.is_kotlin_coroutine_continuation tenv base_typename
      && prefix_is_captured_cell ()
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
