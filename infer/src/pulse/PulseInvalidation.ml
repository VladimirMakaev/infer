(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)
open! IStd
module F = Format

type std_vector_function =
  | Assign
  | Clear
  | Destructor
  | Emplace
  | EmplaceBack
  | Erase
  | Insert
  | PopBack
  | PushBack
  | Reserve
  | Resize
  | ShrinkToFit
[@@deriving compare, equal, yojson_of]

let pp_std_vector_function f = function
  | Assign ->
      F.fprintf f "std::vector::assign"
  | Clear ->
      F.fprintf f "std::vector::clear"
  | Destructor ->
      F.fprintf f "std::vector::~vector"
  | Emplace ->
      F.fprintf f "std::vector::emplace"
  | EmplaceBack ->
      F.fprintf f "std::vector::emplace_back"
  | Erase ->
      F.fprintf f "std::vector::erase"
  | Insert ->
      F.fprintf f "std::vector::insert"
  | PopBack ->
      F.fprintf f "std::vector::pop_back"
  | PushBack ->
      F.fprintf f "std::vector::push_back"
  | Reserve ->
      F.fprintf f "std::vector::reserve"
  | Resize ->
      F.fprintf f "std::vector::resize"
  | ShrinkToFit ->
      F.fprintf f "std::vector::shrink_to_fit"


type std_string_function =
  | Append
  | Assign
  | Clear
  | Erase
  | Insert
  | OperatorAssign
  | OperatorPlusAssign
  | PopBack
  | PushBack
  | Replace
  | Reserve
  | Resize
  | ShrinkToFit
[@@deriving compare, equal, yojson_of]

let all_std_string_functions : std_string_function list =
  [ Append
  ; Assign
  ; Clear
  ; Erase
  ; Insert
  ; OperatorAssign
  ; OperatorPlusAssign
  ; PopBack
  ; PushBack
  ; Replace
  ; Reserve
  ; Resize
  ; ShrinkToFit ]


let std_string_method_name = function
  | Append ->
      "append"
  | Assign ->
      "assign"
  | Clear ->
      "clear"
  | Erase ->
      "erase"
  | Insert ->
      "insert"
  | OperatorAssign ->
      "operator="
  | OperatorPlusAssign ->
      "operator+="
  | PopBack ->
      "pop_back"
  | PushBack ->
      "push_back"
  | Replace ->
      "replace"
  | Reserve ->
      "reserve"
  | Resize ->
      "resize"
  | ShrinkToFit ->
      "shrink_to_fit"


let pp_std_string_function f std_string_f =
  F.fprintf f "std::basic_string::%s" (std_string_method_name std_string_f)


type std_container =
  | Deque
  | List
  | Map
  | Multimap
  | Multiset
  | Set
  | UnorderedMap
  | UnorderedMultimap
  | UnorderedMultiset
  | UnorderedSet
[@@deriving compare, equal, yojson_of]

type std_container_function =
  | Clear
  | Destructor
  | Emplace
  | EmplaceBack
  | EmplaceFront
  | Erase
  | Insert
  | PopBack
  | PopFront
  | PushBack
  | PushFront
[@@deriving compare, equal, yojson_of]

let pp_std_container f = function
  | Deque ->
      F.fprintf f "std::deque"
  | List ->
      F.fprintf f "std::list"
  | Map ->
      F.fprintf f "std::map"
  | Multimap ->
      F.fprintf f "std::multimap"
  | Multiset ->
      F.fprintf f "std::multiset"
  | Set ->
      F.fprintf f "std::set"
  | UnorderedMap ->
      F.fprintf f "std::unordered_map"
  | UnorderedMultimap ->
      F.fprintf f "std::unordered_multimap"
  | UnorderedMultiset ->
      F.fprintf f "std::unordered_multiset"
  | UnorderedSet ->
      F.fprintf f "std::unordered_set"


let pp_std_container_function f = function
  | Clear ->
      F.fprintf f "clear"
  | Destructor ->
      F.fprintf f "~"
  | Emplace ->
      F.fprintf f "emplace"
  | EmplaceBack ->
      F.fprintf f "emplace_back"
  | EmplaceFront ->
      F.fprintf f "emplace_front"
  | Erase ->
      F.fprintf f "erase"
  | Insert ->
      F.fprintf f "insert"
  | PopBack ->
      F.fprintf f "pop_back"
  | PopFront ->
      F.fprintf f "pop_front"
  | PushBack ->
      F.fprintf f "push_back"
  | PushFront ->
      F.fprintf f "push_front"


type map_type = FollyF14Value | FollyF14Vector | FollyF14Fast
[@@deriving compare, equal, yojson_of]

type map_function =
  | Clear
  | Rehash
  | Reserve
  | OperatorEqual
  | Insert
  | InsertOrAssign
  | Emplace
  | TryEmplace
  | TryEmplaceToken
  | EmplaceHint
  | OperatorBracket
  | Destructor
[@@deriving compare, equal, yojson_of]

let pp_map_type f = function
  | FollyF14Value ->
      F.fprintf f "folly::F14ValueMap"
  | FollyF14Vector ->
      F.fprintf f "folly::F14VectorMap"
  | FollyF14Fast ->
      F.fprintf f "folly::F14FastMap"


let pp_map_function f = function
  | Destructor ->
      F.fprintf f "destructor"
  | Clear ->
      F.fprintf f "clear"
  | Rehash ->
      F.fprintf f "rehash"
  | Reserve ->
      F.fprintf f "reserve"
  | OperatorEqual ->
      F.fprintf f "operator="
  | Insert ->
      F.fprintf f "insert"
  | InsertOrAssign ->
      F.fprintf f "insert_or_assign"
  | Emplace ->
      F.fprintf f "emplace"
  | TryEmplace ->
      F.fprintf f "try_emplace"
  | TryEmplaceToken ->
      F.fprintf f "try_emplace_token"
  | EmplaceHint ->
      F.fprintf f "emplace_hint"
  | OperatorBracket ->
      F.fprintf f "operator[]"


(** the kind of view an out-of-bounds address was derived from; they report separately because the
    two are different types to a reader, while the explanation is the same *)
type viewed_sequence = Span | StringView [@@deriving compare, equal, yojson_of, variants]

type t =
  | CFree
  | ComparedToNullInThisProcedure of Location.t
  | ConstantDereference of IntLit.t
  | CppDelete
  | CppDeleteArray
  | EndIterator
  | FClose of Procname.t
  | GoneOutOfScope of Pvar.t * Typ.t
  | HandedOverToStream of Procname.t
  | OptionalEmpty
  | StdVector of std_vector_function
  | StdString of std_string_function
  | CppMap of map_type * map_function
  | StdContainer of std_container * std_container_function
  (* last so that giving it a payload does not renumber the constructors above it, which would
     change the serialised form of every invalidation already in use *)
  | OutOfBounds of viewed_sequence
  | CppDestructedInPlace
[@@deriving compare, equal, yojson_of, variants]

let is_same_type invalidation1 invalidation2 =
  Int.equal (Variants.to_rank invalidation1) (Variants.to_rank invalidation2)


let releases_resource = function
  (* the destructor body runs, so whatever the object owned is released, exactly as for [delete] *)
  | CFree | CppDelete | CppDeleteArray | CppDestructedInPlace | FClose _ | HandedOverToStream _ ->
      true
  | ComparedToNullInThisProcedure _
  | ConstantDereference _
  | EndIterator
  | GoneOutOfScope _
  | OptionalEmpty
  | OutOfBounds _
  | StdVector _
  | StdString _
  | StdContainer _
  | CppMap _ ->
      false


type must_be_valid_reason =
  | BlockCall
  | InsertionIntoCollectionKey
  | InsertionIntoCollectionValue
  | SelfOfNonPODReturnMethod of Typ.t
  | NullArgumentWhereNonNullExpected of PulseCallEvent.t * int option
  | FileDescriptorUse
  | FileDescriptorRelease
  | CppStorageOnly
      (** the access only needs the STORAGE to be there, not a live object in it: it is the new
          occupant's own initialisation, reached after a lifetime began here. Null and freed storage
          still fail it; an occupant destroyed in place does not, because leaving that behind is
          what placement new is for. *)
  | CppReferenceToStorage
      (** a reference is bound to the address, which needs the storage, as [CppStorageOnly] *)
  | CppReferenceToObject
      (** a reference is bound to the address through a conversion to a virtual base, which reads
          the object, so it needs a live one, as an ordinary access *)
[@@deriving compare, equal, yojson_of]

let is_reference_binding_reason = function
  | Some (CppReferenceToStorage | CppReferenceToObject) ->
      true
  | None
  | Some
      ( BlockCall
      | InsertionIntoCollectionKey
      | InsertionIntoCollectionValue
      | SelfOfNonPODReturnMethod _
      | NullArgumentWhereNonNullExpected _
      | FileDescriptorUse
      | FileDescriptorRelease
      | CppStorageOnly ) ->
      false


let is_file_descriptor_reason = function
  | FileDescriptorUse | FileDescriptorRelease ->
      true
  | BlockCall
  | CppStorageOnly
  | CppReferenceToStorage
  | CppReferenceToObject
  | InsertionIntoCollectionKey
  | InsertionIntoCollectionValue
  | SelfOfNonPODReturnMethod _
  | NullArgumentWhereNonNullExpected _ ->
      false


(* keep this exhaustive: a new reason has to say whether it tolerates anything, rather than
   inherit an answer *)
let is_relevant_for_every_invalidation = function
  | None
  | Some
      ( BlockCall
      | InsertionIntoCollectionKey
      | InsertionIntoCollectionValue
      | SelfOfNonPODReturnMethod _
      | NullArgumentWhereNonNullExpected _
      | CppReferenceToObject ) ->
      true
  | Some (FileDescriptorUse | FileDescriptorRelease | CppStorageOnly | CppReferenceToStorage) ->
      false


let is_relevant_for_reason must_be_valid_reason invalidation =
  match must_be_valid_reason with
  | Some ((FileDescriptorUse | FileDescriptorRelease) as reason) -> (
    match invalidation with
    | FClose _ ->
        true
    | HandedOverToStream _ ->
        equal_must_be_valid_reason reason FileDescriptorRelease
    | CFree
    | ComparedToNullInThisProcedure _
    | ConstantDereference _
    | CppDelete
    | CppDeleteArray
    | CppDestructedInPlace
    | EndIterator
    | GoneOutOfScope _
    | OptionalEmpty
    | OutOfBounds _
    | StdVector _
    | StdString _
    | StdContainer _
    | CppMap _ ->
        false )
  | Some (CppStorageOnly | CppReferenceToStorage) ->
      (* only an occupant destroyed in place is tolerated: the storage outlives it by definition.
         Everything else -- null, freed, deleted, out of scope -- means the storage itself is not
         there to build in, which is a real bug at the placement new. *)
      not (equal invalidation CppDestructedInPlace)
  | Some
      ( BlockCall
      | InsertionIntoCollectionKey
      | InsertionIntoCollectionValue
      | SelfOfNonPODReturnMethod _
      | NullArgumentWhereNonNullExpected _
      | CppReferenceToObject )
  | None ->
      true


let pp_must_be_valid_reason f = function
  | None ->
      F.fprintf f "None"
  | Some BlockCall ->
      F.fprintf f "Block"
  | Some InsertionIntoCollectionKey ->
      F.fprintf f "InsertionIntoCollectionKey"
  | Some InsertionIntoCollectionValue ->
      F.fprintf f "InsertionIntoCollectionValue"
  | Some (SelfOfNonPODReturnMethod _) ->
      F.fprintf f "SelfOfNonPODReturnMethod"
  | Some (NullArgumentWhereNonNullExpected _) ->
      F.fprintf f "NonNullExpected"
  | Some FileDescriptorUse ->
      F.fprintf f "FileDescriptorUse"
  | Some FileDescriptorRelease ->
      F.fprintf f "FileDescriptorRelease"
  | Some CppStorageOnly ->
      F.fprintf f "CppStorageOnly"
  | Some CppReferenceToStorage ->
      F.fprintf f "CppReferenceToStorage"
  | Some CppReferenceToObject ->
      F.fprintf f "CppReferenceToObject"


let issue_type_of_cause ~latent invalidation must_be_valid_reason =
  match invalidation with
  | CFree ->
      IssueType.use_after_free ~latent
  | ComparedToNullInThisProcedure _ ->
      IssueType.compared_to_null_and_dereferenced
  | ConstantDereference i when IntLit.iszero i -> (
    match must_be_valid_reason with
    | None
    | Some
        ( FileDescriptorUse
        | FileDescriptorRelease
        | CppStorageOnly
        | CppReferenceToStorage
        | CppReferenceToObject ) ->
        IssueType.nullptr_dereference ~latent
    | Some BlockCall ->
        IssueType.nil_block_call ~latent
    | Some InsertionIntoCollectionKey | Some InsertionIntoCollectionValue ->
        IssueType.nil_insertion_into_collection ~latent
    | Some (SelfOfNonPODReturnMethod _) ->
        IssueType.nil_messaging_to_non_pod ~latent
    | Some (NullArgumentWhereNonNullExpected _) ->
        IssueType.null_argument ~latent )
  | ConstantDereference _ ->
      IssueType.constant_address_dereference ~latent
  | CppDelete | CppDeleteArray ->
      IssueType.use_after_delete ~latent
  | EndIterator ->
      IssueType.vector_invalidation ~latent
  | FClose _ | HandedOverToStream _ ->
      (* TODO: this probably deserves its own issue type *)
      IssueType.use_after_free ~latent
  | GoneOutOfScope _ | CppDestructedInPlace ->
      IssueType.use_after_lifetime ~latent
  | OptionalEmpty ->
      IssueType.optional_empty_access ~latent
  | OutOfBounds Span ->
      IssueType.span_out_of_bounds ~latent
  | OutOfBounds StringView ->
      IssueType.string_view_out_of_bounds ~latent
  | StdVector _ | StdString _ | StdContainer _ ->
      IssueType.vector_invalidation ~latent
  | CppMap _ ->
      IssueType.pulse_reference_stability


let describe f cause =
  match cause with
  | CFree ->
      F.pp_print_string f "was invalidated by call to `free()`"
  | ComparedToNullInThisProcedure location ->
      F.fprintf f "was compared to null on %a" Location.pp location
  | ConstantDereference i when IntLit.iszero i ->
      F.pp_print_string f "is assigned to the null pointer"
  | ConstantDereference i ->
      F.fprintf f "is assigned to the constant %a" IntLit.pp i
  | CppDelete ->
      F.pp_print_string f "was invalidated by `delete`"
  | CppDeleteArray ->
      F.pp_print_string f "was invalidated by `delete[]`"
  | EndIterator ->
      F.pp_print_string f "is pointed to by the `end()` iterator"
  | FClose proc_name ->
      F.fprintf f "was invalidated by call to `%a`" Procname.describe proc_name
  | GoneOutOfScope (pvar, typ) ->
      let pp_var f pvar =
        if Pvar.is_cpp_temporary pvar then
          F.fprintf f "is the address of a C++ temporary of type `%a`" (Typ.pp_full Pp.text) typ
        else F.fprintf f "is the address of a stack variable `%a`" Pvar.pp_value pvar
      in
      F.fprintf f "%a whose lifetime has ended" pp_var pvar
  | CppDestructedInPlace ->
      F.pp_print_string f "was destroyed by an explicit destructor call"
  | HandedOverToStream proc_name ->
      F.fprintf f "was handed over to the stream returned by `%a`" Procname.describe proc_name
  | OptionalEmpty ->
      F.pp_print_string f "is assigned an empty value"
  | OutOfBounds _ ->
      F.pp_print_string f "lies outside the bounds of the view it was taken from"
  | StdVector std_vector_f ->
      F.fprintf f "was potentially invalidated by `%a`" pp_std_vector_function std_vector_f
  | StdString std_string_f ->
      F.fprintf f "was potentially invalidated by `%a`" pp_std_string_function std_string_f
  | CppMap (map_t, map_f) ->
      F.fprintf f "was potentially invalidated by `%a::%a`" pp_map_type map_t pp_map_function map_f
  | StdContainer (container, Destructor) ->
      F.fprintf f "was invalidated when the `%a` holding it was destroyed" pp_std_container
        container
  | StdContainer (container, container_f) ->
      F.fprintf f "was invalidated by `%a::%a`" pp_std_container container pp_std_container_function
        container_f


let suggest cause =
  match cause with
  | CppMap (_, OperatorBracket) ->
      Some
        "`operator[]` inserts when the key is not present, which can easily lead to unsafe code. \
         Use `.at` if the key is known to be in the map. If not, decomposing the expression, \
         performing another lookup, or using different map methods are common ways to fix and/or \
         improve the code."
  | _ ->
      None


let pp f invalidation =
  match invalidation with
  | CFree ->
      F.fprintf f "CFree(%a)" describe invalidation
  | ComparedToNullInThisProcedure location ->
      F.fprintf f "ComparedToNullInThisProcedure(%a)" Location.pp_file_pos location
  | ConstantDereference _ ->
      F.fprintf f "ConstantDereference(%a)" describe invalidation
  | CppDelete | CppDeleteArray ->
      F.fprintf f "CppDelete(%a)" describe invalidation
  | EndIterator | GoneOutOfScope _ | OptionalEmpty | OutOfBounds _ | CppDestructedInPlace ->
      describe f invalidation
  | FClose _ ->
      F.fprintf f "FClose(%a)" describe invalidation
  | HandedOverToStream _ ->
      F.fprintf f "HandedOverToStream(%a)" describe invalidation
  | StdVector _ ->
      F.fprintf f "StdVector(%a)" describe invalidation
  | StdString _ ->
      F.fprintf f "StdString(%a)" describe invalidation
  | CppMap _ ->
      F.fprintf f "CppMap(%a)" describe invalidation
  | StdContainer _ ->
      F.fprintf f "StdContainer(%a)" describe invalidation
