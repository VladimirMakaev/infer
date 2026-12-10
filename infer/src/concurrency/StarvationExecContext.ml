(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** Where a procedure can run: nowhere yet, only in tasks of the single-thread executor held by a
    static field, or anywhere. *)
type context = Bottom | Serial of Fieldname.t | Anywhere

let join c1 c2 =
  match (c1, c2) with
  | Bottom, c | c, Bottom ->
      c
  | Serial f1, Serial f2 when Fieldname.equal f1 f2 ->
      c1
  | _, _ ->
      Anywhere


let equal_context c1 c2 =
  match (c1, c2) with
  | Bottom, Bottom | Anywhere, Anywhere ->
      true
  | Serial f1, Serial f2 ->
      Fieldname.equal f1 f2
  | _, _ ->
      false


(** {2 The captured program} *)

type index =
  { callers: (string, string list) Hashtbl.t  (** callee unique id -> unique ids of its callers *)
  ; names: (string, Procname.t) Hashtbl.t
        (** unique id -> name, for every callee and every method of a lambda class *) }

(* the Java frontend names the class it builds for a lambda [Outer$Lambda$_<n>_<m>] *)
let lambda_class_marker = "$Lambda$_"

(* Method names are stored verbatim in the marshalled callee lists, so a byte search finds a
   procedure that may call a serial executor factory without deserialising anything. Without one
   there is no serial executor to find and no index to build. *)
let calls_a_serial_factory db =
  let stmt =
    Sqlite3.prepare db
      "SELECT 1 FROM procedures WHERE cfg IS NOT NULL AND instr(callees, CAST('newSingleThread' AS \
       BLOB)) > 0 LIMIT 1"
  in
  SqliteUtils.result_option db ~log:"starvation: looking for serial executors" stmt
    ~read_row:(fun _ -> () )
  |> Option.is_some


let build_index () =
  let db = Database.get_database CaptureDatabase in
  if not (calls_a_serial_factory db) then None
  else
    let callers = Hashtbl.create (module String) in
    let names = Hashtbl.create (module String) in
    let stmt =
      Sqlite3.prepare db
        "SELECT proc_uid, proc_attributes, callees FROM procedures WHERE cfg IS NOT NULL"
    in
    SqliteUtils.result_fold_rows db ~log:"starvation: loading callers" stmt ~init:()
      ~f:(fun () stmt ->
        match Sqlite3.column stmt 0 with
        | Sqlite3.Data.TEXT caller ->
            (* the methods of a lambda class are never called directly, so they get their name here *)
            if String.is_substring caller ~substring:lambda_class_marker then
              Hashtbl.set names ~key:caller
                ~data:
                  ( Sqlite3.column stmt 1 |> ProcAttributes.SQLite.deserialize
                  |> ProcAttributes.get_proc_name ) ;
            Sqlite3.column stmt 2 |> Procname.SQLiteList.deserialize
            |> List.dedup_and_sort ~compare:Procname.compare
            |> List.iter ~f:(fun callee ->
                let uid = Procname.to_unique_id callee in
                if not (Hashtbl.mem names uid) then Hashtbl.set names ~key:uid ~data:callee ;
                Hashtbl.add_multi callers ~key:uid ~data:caller )
        | _ ->
            () ) ;
    Some {callers; names}


let index_key = DLS.new_key (fun () -> lazy (build_index ()))

let callers_of index uid = Hashtbl.find_multi index.callers uid

(** {2 Procedures} *)

let java_class_of = function
  | Procname.Java j ->
      Some (Procname.Java.get_class_type_name j)
  | _ ->
      None


(** the class of a lambda if [pname] is the method it implements *)
let lambda_method_class = function
  | Procname.Java j
    when (not (Procname.Java.is_static j))
         && (not (Procname.Java.is_constructor j))
         && String.is_substring
              (Typ.Name.name (Procname.Java.get_class_type_name j))
              ~substring:lambda_class_marker ->
      Some (Procname.Java.get_class_type_name j)
  | _ ->
      None


let is_lambda_constructor pname =
  Procname.is_constructor pname
  && java_class_of pname
     |> Option.exists ~f:(fun cls ->
         String.is_substring (Typ.Name.name cls) ~substring:lambda_class_marker )


let methods_of tenv cls =
  Tenv.lookup tenv cls
  |> Option.value_map ~default:[] ~f:(fun {Struct.methods} ->
      List.map methods ~f:Struct.name_of_tenv_method )


let is_private pname =
  Attributes.load pname
  |> Option.exists ~f:(fun attrs ->
      ProcAttributes.equal_access (ProcAttributes.get_access attrs) Private )


let is_defined pname = Procdesc.load pname |> Option.exists ~f:Procdesc.is_defined

(** [Runnable.run()] or [Callable.call()] exactly: these run the object they are called on, and no
    JDK default method stands in between; the method's name is returned *)
let jdk_invocation = function
  | Procname.Java j
    when (not (Procname.Java.is_static j)) && List.is_empty (Procname.Java.get_parameters j) -> (
    match (Typ.Name.name (Procname.Java.get_class_type_name j), Procname.Java.get_method j) with
    | "java.lang.Runnable", "run" ->
        Some "run"
    | "java.util.concurrent.Callable", "call" ->
        Some "call"
    | _ ->
        None )
  | _ ->
      None


let is_nullness_annotation {Annot.class_name} =
  List.exists ["Nullable"; "NonNull"; "Nonnull"; "NotNull"; "CheckForNull"] ~f:(fun suffix ->
      String.is_suffix class_name ~suffix )


(** Run by the JVM or a framework with no call in the program to show for it, even when the program
    calls it too: [main], class initializers, serialisation hooks, Android lifecycle methods, and
    any method an annotation may have registered to be called reflectively. *)
let is_implicit_entry tenv pname =
  match pname with
  | Procname.Java j ->
      Procname.Java.is_class_initializer j
      || (Procname.Java.is_static j && String.equal (Procname.Java.get_method j) "main")
      || List.mem
           ["readObject"; "readObjectNoData"; "writeObject"; "readResolve"; "writeReplace"]
           (Procname.Java.get_method j) ~equal:String.equal
      || ConcurrencyModels.is_android_lifecycle_method tenv pname
      || Attributes.load pname
         |> Option.exists ~f:(fun (attrs : ProcAttributes.t) ->
             List.exists attrs.ret_annots ~f:(fun annot -> not (is_nullness_annotation annot)) )
  | _ ->
      true


let same_method name arity = function
  | Procname.Java mj ->
      String.equal (Procname.Java.get_method mj) name
      && Int.equal (List.length (Procname.Java.get_parameters mj)) arity
  | _ ->
      false


let classes_key = DLS.new_key (fun () -> None)

(** Every class of the type environment with its methods. [Tenv.fold] holds the environment's lock
    for the whole walk, so nothing may look a type up from inside it: this only collects, and the
    subtype tests happen on the list. *)
let classes tenv =
  match DLS.get classes_key with
  | Some classes ->
      classes
  | None ->
      let classes =
        Tenv.fold tenv ~init:[] ~f:(fun name {Struct.methods} acc -> (name, methods) :: acc)
      in
      DLS.set classes_key (Some classes) ;
      classes


let proper_subtypes tenv cls =
  List.filter_map (classes tenv) ~f:(fun (other, methods) ->
      Option.some_if
        ((not (Typ.Name.equal other cls)) && PatternMatch.is_subtype tenv other cls)
        (other, methods) )


let dispatch_key = DLS.new_key (fun () -> Hashtbl.create (module String))

(** The other methods a call can name and still run [pname] by dynamic dispatch: those with its name
    and arity (overloads included, which only adds callers) in any supertype of its class or of any
    subclass that may inherit it, interfaces a subclass adds included. [None] when one of them has
    no body in the capture -- an abstract or library method, which code we cannot see may call
    through any implementation -- or a supertype on the way is unknown. *)
let dispatch_aliases tenv pname =
  match pname with
  | Procname.Java j
    when Procname.Java.is_static j || Procname.Java.is_constructor j || is_private pname ->
      Some []
  | Procname.Java j ->
      let cls = Procname.Java.get_class_type_name j in
      let name = Procname.Java.get_method j in
      let arity = List.length (Procname.Java.get_parameters j) in
      Hashtbl.find_or_add (DLS.get dispatch_key) (Procname.to_unique_id pname) ~default:(fun () ->
          let subtypes = cls :: List.map (proper_subtypes tenv cls) ~f:fst in
          List.fold_until subtypes ~init:[] ~finish:Option.some ~f:(fun aliases sub ->
              let aliases, complete =
                Tenv.fold_supers tenv sub ~init:(aliases, true)
                  ~f:(fun _super struct_opt (aliases, complete) ->
                    match struct_opt with
                    | None ->
                        (aliases, false)
                    | Some {Struct.methods} ->
                        List.fold methods ~init:(aliases, complete) ~f:(fun (aliases, complete) m ->
                            let m = Struct.name_of_tenv_method m in
                            if Procname.equal m pname || not (same_method name arity m) then
                              (aliases, complete)
                            else if is_defined m then (m :: aliases, complete)
                            else (aliases, false) ) )
              in
              if complete then Continue aliases else Stop None )
          |> Option.map ~f:(List.dedup_and_sort ~compare:Procname.compare) )
  | _ ->
      None


let overrider_key = DLS.new_key (fun () -> Hashtbl.create (module String))

(** may a call to [callee] reach another method through dynamic dispatch? *)
let may_be_overridden tenv callee =
  match callee with
  | Procname.Java j
    when Procname.Java.is_static j || Procname.Java.is_constructor j || is_private callee ->
      false
  | Procname.Java j ->
      let cls = Procname.Java.get_class_type_name j in
      let class_is_final =
        Tenv.lookup tenv cls |> Option.exists ~f:(fun {Struct.annots} -> Annot.Item.is_final annots)
      in
      (not class_is_final)
      &&
      let name = Procname.Java.get_method j in
      let arity = List.length (Procname.Java.get_parameters j) in
      Hashtbl.find_or_add (DLS.get overrider_key) (Procname.to_unique_id callee) ~default:(fun () ->
          List.exists (proper_subtypes tenv cls) ~f:(fun (_, methods) ->
              List.exists methods ~f:(fun m ->
                  same_method name arity (Struct.name_of_tenv_method m) ) ) )
  | _ ->
      true


(** {2 Values in a procedure body} *)

let is_local pvar = not (Pvar.is_global pvar || Pvar.is_return pvar)

let this_idents pdesc =
  Procdesc.fold_instrs pdesc ~init:Ident.Set.empty ~f:(fun acc _node (instr : Sil.instr) ->
      match instr with
      | Load {id; e= Lvar pvar} when Pvar.is_this pvar ->
          Ident.Set.add id acc
      | _ ->
          acc )


(** The idents and local variables that MAY hold a value defined by [seed], flow-insensitively:
    through copies into locals, loads from them and casts. *)
let tracked pdesc ~seed =
  let step (ids, pvars) =
    Procdesc.fold_instrs pdesc ~init:(ids, pvars) ~f:(fun (ids, pvars) _node (instr : Sil.instr) ->
        let ids = Option.value_map (seed instr) ~default:ids ~f:(fun id -> Ident.Set.add id ids) in
        match instr with
        | Load {id; e= Lvar pvar} when Pvar.Set.mem pvar pvars ->
            (Ident.Set.add id ids, pvars)
        | Store {e1= Lvar pvar; e2= Var id} when Ident.Set.mem id ids && is_local pvar ->
            (ids, Pvar.Set.add pvar pvars)
        | Call ((ret, _), Const (Cfun callee), (Var id, _) :: _, _, _)
          when Procname.equal callee BuiltinDecl.__cast && Ident.Set.mem id ids ->
            (Ident.Set.add ret ids, pvars)
        | _ ->
            (ids, pvars) )
  in
  let rec fix ((ids, pvars) as acc) =
    let ((ids', pvars') as acc') = step acc in
    if Ident.Set.equal ids ids' && Pvar.Set.equal pvars pvars' then acc else fix acc'
  in
  fst (fix (Ident.Set.empty, Pvar.Set.empty))


(** the instructions defining [id]: idents are assigned once, by a load or a call *)
let definitions pdesc id =
  Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _node (instr : Sil.instr) ->
      match instr with
      | Load {id= id'} when Ident.equal id id' ->
          instr :: acc
      | Call ((id', _), _, _, _, _) when Ident.equal id id' ->
          instr :: acc
      | _ ->
          acc )


(** every value stored into the local [pvar] in [pdesc], a superset of those reaching any load *)
let stores_into_local pdesc pvar =
  Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _node (instr : Sil.instr) ->
      match instr with
      | Store {e1= Lvar pvar'; e2} when Pvar.equal pvar pvar' ->
          e2 :: acc
      | _ ->
          acc )


let is_formal pdesc pvar =
  let pname = Procdesc.get_proc_name pdesc in
  List.exists (Procdesc.get_formals pdesc) ~f:(fun (name, _, _) ->
      Pvar.equal pvar (Pvar.mk name pname) )


(** [id] holds, on EVERY path, a value that [defines] accepts for its definition: each definition
    reaching it, through locals and casts, is one. A formal's value on entry is unknown, so a formal
    never qualifies, whatever is stored into it. *)
let rec on_every_path pdesc ~depth ~defines id =
  depth <= 6
  &&
  match definitions pdesc id with
  | [Sil.Call (_, Const (Cfun callee), (Var arg, _) :: _, _, _)]
    when Procname.equal callee BuiltinDecl.__cast ->
      on_every_path pdesc ~depth:(depth + 1) ~defines arg
  | [Sil.Load {e= Lvar pvar}] when is_local pvar -> (
      (not (is_formal pdesc pvar))
      &&
      match stores_into_local pdesc pvar with
      | [] ->
          false
      | stored ->
          List.for_all stored ~f:(function
            | Exp.Var id' ->
                on_every_path pdesc ~depth:(depth + 1) ~defines id'
            | _ ->
                false ) )
  | [instr] ->
      defines instr
  | _ ->
      false


(** the field [id] holds on every path, if it is read from one field only *)
let field_of_ident pdesc id =
  let field = ref None in
  let defines (instr : Sil.instr) =
    match instr with
    | Load {e= Lfield (_, f, _)} -> (
      match !field with
      | None ->
          field := Some f ;
          true
      | Some f' ->
          Fieldname.equal f f' )
    | _ ->
        false
  in
  if on_every_path pdesc ~depth:0 ~defines id then !field else None


(** {2 Serial executors} *)

(** every write of [field] in [pname] stores the result of a serial executor factory on every path,
    and there is one *)
let writes_only_serial tenv pname field =
  match Procdesc.load pname with
  | None ->
      false
  | Some pdesc ->
      let defines (instr : Sil.instr) =
        match instr with
        | Call (_, Const (Cfun callee), _, _, _) ->
            StarvationModels.is_serial_executor_factory tenv callee
        | _ ->
            false
      in
      let writes =
        Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _node (instr : Sil.instr) ->
            match instr with
            | Store {e1= Lfield (_, field', _); e2} when Fieldname.equal field field' ->
                e2 :: acc
            | _ ->
                acc )
      in
      (not (List.is_empty writes))
      && List.for_all writes ~f:(function
        | Exp.Var id ->
            on_every_path pdesc ~depth:0 ~defines id
        | _ ->
            false )


let serial_field_key = DLS.new_key (fun () -> Hashtbl.create (module String))

(** [field] is a static final field, so only its class initializer writes it, once, and the JVM
    refuses to change it afterwards, reflection included; and every path of that initializer stores
    a fresh single-thread executor into it. That is the only kind of field recognised: an instance
    field would need a proof that its owner is created once. *)
let is_serial_field tenv field =
  Hashtbl.find_or_add (DLS.get serial_field_key) (Fieldname.to_string field) ~default:(fun () ->
      let cls = Fieldname.get_class_name field in
      match Tenv.lookup tenv cls with
      | None ->
          false
      | Some {Struct.statics; methods} ->
          List.exists statics ~f:(fun ({name; annot} : Struct.field) ->
              Fieldname.equal name field && Annot.Item.is_final annot )
          && List.exists methods ~f:(fun m ->
              let pname = Struct.name_of_tenv_method m in
              ( match pname with
                | Procname.Java j ->
                    Procname.Java.is_class_initializer j
                | _ ->
                    false )
              && writes_only_serial tenv pname field ) )


(** the position of the task among the arguments of a call to a JDK executor, the receiver being
    argument 0: [execute], [submit] (whose second argument, if any, is a result, not a task) and the
    [schedule] family, called on the JDK interfaces themselves *)
let task_position = function
  | Procname.Java j when not (Procname.Java.is_static j) -> (
      let cls = Typ.Name.name (Procname.Java.get_class_type_name j) in
      if
        not
          (List.mem
             [ "java.util.concurrent.Executor"
             ; "java.util.concurrent.ExecutorService"
             ; "java.util.concurrent.ScheduledExecutorService" ]
             cls ~equal:String.equal )
      then None
      else
        match (Procname.Java.get_method j, List.length (Procname.Java.get_parameters j)) with
        | "execute", 1 | "submit", (1 | 2) | "schedule", 3 ->
            Some 1
        | ("scheduleAtFixedRate" | "scheduleWithFixedDelay"), 4 ->
            Some 1
        | _ ->
            None )
  | _ ->
      None


(** {2 Where a task runs} *)

(** a value of interest in a procedure *)
type source =
  | Formal of int  (** the procedure's [i]-th formal *)
  | Result_of of Procname.t  (** the result of calls to this procedure *)
  | This_field of Fieldname.t  (** [this.f], in a method of a lambda class *)

(** what can become of a task that a procedure receives or builds *)
type outcome =
  | On_serial of Fieldname.t  (** scheduled on the serial executor of this field *)
  | Invoked_in of Procname.t * string
      (** run by this procedure through [Runnable.run()] or [Callable.call()], whose name is given
      *)
  | Runs_anywhere  (** handed to code that may run it on any thread, or lost track of *)

let max_depth = 12

let outcomes_key = DLS.new_key (fun () -> Hashtbl.create (module String))

(* the result depends on the depth left, which is part of the key, so it does not depend on the
   order in which reports ask *)
let outcomes_cache_key pname source ~depth =
  let source_str =
    match source with
    | Formal i ->
        Printf.sprintf "formal %d" i
    | Result_of f ->
        "result " ^ Procname.to_unique_id f
    | This_field field ->
        "field " ^ Fieldname.to_string field
  in
  Printf.sprintf "%s / %s / %d" (Procname.to_unique_id pname) source_str depth


let seed_of pdesc source =
  match source with
  | Formal i -> (
    match List.nth (Procdesc.get_formals pdesc) i with
    | Some (name, _, _) ->
        let formal = Pvar.mk name (Procdesc.get_proc_name pdesc) in
        Some
          (function Sil.Load {id; e= Lvar pvar} when Pvar.equal pvar formal -> Some id | _ -> None)
    | None ->
        None )
  | Result_of f ->
      Some
        (function
        | Sil.Call ((ret, _), Const (Cfun callee), _, _, _) when Procname.equal callee f ->
            Some ret
        | _ ->
            None )
  | This_field field ->
      let this = this_idents pdesc in
      Some
        (function
        | Sil.Load {id; e= Lfield ({exp= Var base}, field', _)}
          when Fieldname.equal field field' && Ident.Set.mem base this ->
            Some id
        | _ ->
            None )


(** Where the task [source] of [pname] may run, following it through the procedures it is passed to
    and the lambdas it is captured by. *)
let rec outcomes tenv index ~depth pname source =
  if depth > max_depth then [Runs_anywhere]
  else
    let cache = DLS.get outcomes_key in
    let key = outcomes_cache_key pname source ~depth in
    match Hashtbl.find cache key with
    | Some outcomes ->
        outcomes
    | None ->
        let result =
          match Procdesc.load pname with
          | Some pdesc when Procdesc.is_defined pdesc -> (
            match seed_of pdesc source with
            | Some seed ->
                outcomes_in tenv index ~depth pdesc ~seed
            | None ->
                [Runs_anywhere] )
          | _ ->
              [Runs_anywhere]
        in
        Hashtbl.set cache ~key ~data:result ;
        result


and outcomes_in tenv index ~depth pdesc ~seed =
  let pname = Procdesc.get_proc_name pdesc in
  let ids = tracked pdesc ~seed in
  let is_tracked = function Exp.Var id -> Ident.Set.mem id ids | _ -> false in
  let this = lazy (this_idents pdesc) in
  Procdesc.fold_instrs pdesc ~init:[] ~f:(fun acc _node (instr : Sil.instr) ->
      match instr with
      | Store {e1= Lvar pvar; e2} when is_tracked e2 ->
          (* a copy into a local is followed by [tracked]; anything else leaves the procedure *)
          if is_local pvar then acc else Runs_anywhere :: acc
      | Store {e1= Lfield ({exp= Var base}, field, _); e2}
        when is_tracked e2 && is_lambda_constructor pname && Ident.Set.mem base (Lazy.force this) ->
          (* captured by the lambda being built: it runs wherever that lambda runs it *)
          outcomes_of_capture tenv index ~depth pname field @ acc
      | Store {e2} when is_tracked e2 ->
          Runs_anywhere :: acc
      | Call (_, Const (Cfun callee), args, _, flags) ->
          List.foldi args ~init:acc ~f:(fun i acc (arg, _) ->
              if (not (is_tracked arg)) || Procname.equal callee BuiltinDecl.__cast then acc
              else
                match (task_position callee, jdk_invocation callee) with
                | Some task, _ when Int.equal i task ->
                    let on_serial =
                      match args with
                      | (Var receiver, _) :: _ ->
                          field_of_ident pdesc receiver |> Option.filter ~f:(is_serial_field tenv)
                      | _ ->
                          None
                    in
                    Option.value_map on_serial ~default:Runs_anywhere ~f:(fun field ->
                        On_serial field )
                    :: acc
                | Some _, _ ->
                    (* the receiver, or a result handed back by the future: not followed *)
                    Runs_anywhere :: acc
                | None, Some invoked when Int.equal i 0 ->
                    Invoked_in (pname, invoked) :: acc
                | None, _ ->
                    if
                      (flags.CallFlags.cf_virtual || flags.CallFlags.cf_interface)
                      && may_be_overridden tenv callee
                    then Runs_anywhere :: acc
                    else outcomes tenv index ~depth:(depth + 1) callee (Formal i) @ acc )
      | _ ->
          acc )


and outcomes_of_capture tenv index ~depth ctor field =
  match java_class_of ctor with
  | None ->
      [Runs_anywhere]
  | Some cls -> (
    match List.filter (methods_of tenv cls) ~f:(fun m -> not (Procname.is_constructor m)) with
    | [] ->
        [Runs_anywhere]
    | methods ->
        List.concat_map methods ~f:(fun m ->
            outcomes tenv index ~depth:(depth + 1) m (This_field field) ) )


(** {2 The context of a procedure, from all its callers} *)

(** how a procedure's context is made: constants joined with the contexts of other procedures *)
type rule = {consts: context list; preds: string list}

let anywhere = {consts= [Anywhere]; preds= []}

let ordinary_rule tenv index uid pname =
  if is_implicit_entry tenv pname then anywhere
  else
    match dispatch_aliases tenv pname with
    | None ->
        anywhere
    | Some aliases -> (
      match
        callers_of index uid
        @ List.concat_map aliases ~f:(fun m -> callers_of index (Procname.to_unique_id m))
      with
      | [] ->
          (* nothing in the program calls it: an entry point *)
          anywhere
      | preds ->
          {consts= []; preds} )


(** A lambda's method runs where the lambda objects go: they are built only by calls to the lambda's
    factory, and followed from there. One that escapes may be run by anything, anywhere; one invoked
    through [Runnable.run()] or [Callable.call()] runs there only if that is the method it
    implements. *)
let lambda_rule tenv index uid pname cls =
  match List.find (methods_of tenv cls) ~f:Procname.is_constructor with
  | None ->
      anywhere
  | Some ctor -> (
      let implements = match pname with Procname.Java j -> Procname.Java.get_method j | _ -> "" in
      let built_at =
        callers_of index (Procname.to_unique_id ctor)
        |> List.concat_map ~f:(fun factory_uid ->
            match Hashtbl.find index.names factory_uid with
            | Some factory ->
                List.map (callers_of index factory_uid) ~f:(fun site -> (site, factory))
            | None ->
                [] )
      in
      let outcomes =
        List.concat_map built_at ~f:(fun (site, factory) ->
            match Procdesc.load_uid site with
            | Some pdesc -> (
              (* a lambda built and then not followed anywhere has been lost track of *)
              match
                outcomes tenv index ~depth:0 (Procdesc.get_proc_name pdesc) (Result_of factory)
              with
              | [] ->
                  [Runs_anywhere]
              | outcomes ->
                  outcomes )
            | None ->
                [Runs_anywhere] )
      in
      let consts, preds =
        List.fold outcomes
          ~init:([], callers_of index uid)
          ~f:(fun (consts, preds) -> function
            | On_serial field ->
                (Serial field :: consts, preds)
            | Invoked_in (m, invoked) when String.equal invoked implements ->
                (consts, Procname.to_unique_id m :: preds)
            | Invoked_in _ | Runs_anywhere ->
                (Anywhere :: consts, preds) )
      in
      match (consts, preds) with [], [] -> anywhere | consts, preds -> {consts; preds} )


let rule_of tenv index uid =
  match Hashtbl.find index.names uid with
  | None ->
      (* never called and not a lambda's method: an entry point *)
      anywhere
  | Some pname -> (
    match lambda_method_class pname with
    | Some cls ->
        lambda_rule tenv index uid pname cls
    | None ->
        ordinary_rule tenv index uid pname )


let max_nodes = 2000

let context_key = DLS.new_key (fun () -> Hashtbl.create (module String))

(** Solve the contexts of [start] and of every procedure it depends on, as the least fixpoint of
    their rules. A search past [max_nodes] procedures gives up: [start] runs anywhere. The search
    never stops early at a procedure solved before, so whether it gives up depends only on [start].
*)
let solve tenv index start =
  let memo = DLS.get context_key in
  let rules = Hashtbl.create (module String) in
  let queue = Queue.create () in
  Queue.enqueue queue start ;
  let exceeded = ref false in
  while (not (Queue.is_empty queue)) && not !exceeded do
    let uid = Queue.dequeue_exn queue in
    if not (Hashtbl.mem rules uid) then (
      if Hashtbl.length rules >= max_nodes then exceeded := true
      else
        let rule = rule_of tenv index uid in
        Hashtbl.set rules ~key:uid ~data:rule ;
        List.iter rule.preds ~f:(fun pred ->
            if not (Hashtbl.mem rules pred) then Queue.enqueue queue pred ) )
  done ;
  if !exceeded then Hashtbl.set memo ~key:start ~data:Anywhere
  else
    let values = Hashtbl.create (module String) in
    let value uid = Hashtbl.find values uid |> Option.value ~default:Bottom in
    let changed = ref true in
    while !changed do
      changed := false ;
      Hashtbl.iteri rules ~f:(fun ~key ~data:{consts; preds} ->
          let v =
            List.fold preds ~init:(List.fold consts ~init:Bottom ~f:join) ~f:(fun v pred ->
                join v (value pred) )
          in
          if not (equal_context v (value key)) then (
            changed := true ;
            Hashtbl.set values ~key ~data:v ) )
    done ;
    (* every procedure in [rules] has all it depends on in [rules] too, so its value is final and
       the same whichever start found it; one still at [Bottom] is only reached from cycles that
       nothing enters, so nothing is known *)
    Hashtbl.iter_keys rules ~f:(fun uid ->
        let v = match value uid with Bottom -> Anywhere | v -> v in
        Hashtbl.set memo ~key:uid ~data:v )


let context_of tenv index pname =
  let uid = Procname.to_unique_id pname in
  let memo = DLS.get context_key in
  match Hashtbl.find memo uid with
  | Some c ->
      c
  | None ->
      solve tenv index uid ;
      Hashtbl.find memo uid |> Option.value ~default:Anywhere


let same_serial_executor tenv p q =
  Procname.is_java p && Procname.is_java q
  &&
  match Lazy.force (DLS.get index_key) with
  | None ->
      false
  | Some index -> (
    match context_of tenv index p with
    | Serial field -> (
      match context_of tenv index q with
      | Serial field' ->
          Fieldname.equal field field'
      | _ ->
          false )
    | Bottom | Anywhere ->
        false )
