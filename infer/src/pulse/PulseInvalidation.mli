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

val pp_std_vector_function : F.formatter -> std_vector_function -> unit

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

val all_std_string_functions : std_string_function list

val std_string_method_name : std_string_function -> string
(** name of the [std::basic_string] member function, e.g. ["push_back"] *)

val pp_std_string_function : F.formatter -> std_string_function -> unit

(** [std::deque] and the node-based containers of the C++ standard library *)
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

val pp_map_type : F.formatter -> map_type -> unit

val pp_map_function : F.formatter -> map_function -> unit

type viewed_sequence = Span | StringView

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
      (** the file descriptor is now owned by a stream, e.g. after [fdopen], which will close it *)
  | OptionalEmpty
  | StdVector of std_vector_function
  | StdString of std_string_function
  | CppMap of map_type * map_function
  | StdContainer of std_container * std_container_function
  | OutOfBounds of viewed_sequence
      (** the address was derived from a view, such as a [std::span] or a [std::string_view], by
          leaving the bounds of the sequence that view covers *)
  | CppDestructedInPlace
      (** an explicit destructor call [p->~T()] ended the object's lifetime. Unlike [CppDelete] the
          storage is untouched and placement new may start a new lifetime in it, so
          [PulseAbductiveDomain.begin_cpp_lifetime] clears this. *)
[@@deriving compare, equal, yojson_of]

val pp : F.formatter -> t -> unit

val describe : F.formatter -> t -> unit

val suggest : t -> string option

val is_same_type : t -> t -> bool
(** whether both invalidations have are of the same variant case *)

val releases_resource : t -> bool
(** whether the invalidation gives the memory or file descriptor back to the system, which can then
    hand out the same value again *)

type must_be_valid_reason =
  | BlockCall
  | InsertionIntoCollectionKey
  | InsertionIntoCollectionValue
  | SelfOfNonPODReturnMethod of Typ.t
  | NullArgumentWhereNonNullExpected of PulseCallEvent.t * int option
  | FileDescriptorUse
      (** the value is used as an open file descriptor: only [FClose] makes it invalid, e.g. [0] is
          standard input, not a null pointer *)
  | FileDescriptorRelease
      (** the value is a file descriptor that gets closed or handed over to a stream: [FClose] and
          [HandedOverToStream] make it invalid *)
  | CppStorageOnly
      (** the access only needs the STORAGE to be there, not a live object in it: the new occupant's
          own initialisation, reached after a lifetime began here, or a byte-wise write through a
          [void *] such as [memcpy]'s destination. Null and freed storage still fail it; an occupant
          destroyed in place does not, because leaving that behind is what placement new, and
          overwriting the storage, are for. *)
  | CppReferenceToStorage
      (** a reference is bound to the address: as [CppStorageOnly], only the storage must be there.
          Kept apart from the other reasons so that the requirement can be left out where the
          binding may not run in the build, see [Pulse]. *)
  | CppReferenceToObject
      (** a reference is bound to the address through a conversion to a virtual base, which reads
          the object: as an ordinary access, it needs a live one. Kept apart as
          [CppReferenceToStorage] is. *)
[@@deriving compare, equal, yojson_of]

val is_reference_binding_reason : must_be_valid_reason option -> bool

val is_file_descriptor_reason : must_be_valid_reason -> bool

val is_relevant_for_every_invalidation : must_be_valid_reason option -> bool
(** whether [is_relevant_for_reason] holds of this reason for every invalidation: these are the
    strongest requirements, the ones an ordinary access makes, and the only ones that may replace a
    weaker requirement already recorded on an address *)

val is_relevant_for_reason : must_be_valid_reason option -> t -> bool
(** whether accessing a value invalidated with the given invalidation is an error when the value
    must be valid for the given reason *)

val pp_must_be_valid_reason : F.formatter -> must_be_valid_reason option -> unit

val issue_type_of_cause : latent:bool -> t -> must_be_valid_reason option -> IssueType.t
