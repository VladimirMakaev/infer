(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

(** C++ overload resolution over the captured signatures of the candidates, decided only when those
    signatures decide the viability of every candidate *)

(** A parameter of a candidate. [by_reference] is false for a parameter taken by value, which the
    frontend types as an lvalue reference when it is of class type. *)
type formal = {typ: Typ.t; by_reference: bool}

type 'a candidate =
  | Signature of {candidate: 'a; formals: formal list; variadic: bool}
      (** a candidate with its parameters, without the object under construction, and whether it
          ends with an ellipsis *)
  | Undecided of 'a
      (** a candidate whose viability its captured signature cannot decide: a function template
          specialization, whose template another argument list would specialize otherwise, or one
          without a captured signature *)
  | Deleted
      (** a deleted function, which a program that compiles never selects, so that the one it
          selects is the best of the others too *)

val select : 'a candidate Lazy.t list -> Typ.t list -> 'a option
(** [select candidates actuals] is the candidate that C++ overload resolution selects for arguments
    of types [actuals], when the viability of every candidate is decided and one candidate proven
    viable is better than all the other ones that may be viable; [None] otherwise. The candidates
    are forced in order, none after the first one found undecided.

    An argument of reference type is an lvalue (lvalue reference) or an xvalue (rvalue reference) of
    the referenced type; the value category of an argument of another type is not known.

    A candidate with fewer parameters than arguments is not viable, unless it ends with an ellipsis,
    which takes the other arguments by a conversion worse than any other. A candidate with more
    parameters is viable if default arguments complete them, which the IR does not record: it is
    never selected, and another candidate is selected only if it is better for the arguments, which
    are all C++ compares.

    Only the types whose identity the IR keeps decide anything by being equal: pointer, reference
    and known-length array types, [char], [signed char], [bool], the [long] and 128-bit integer
    types, the floating-point types, [const] and [volatile], and named classes with type template
    arguments, all made of such types. The IR gives [int] to every enumeration and to
    [std::nullptr_t], [void] to the types the frontend does not translate, one function type to
    those differing in their exception specification or ellipsis, one class to the specializations
    with the same value of differently typed template arguments, one closure type to the closures of
    every instantiation of a templated context, and so on: such types decide nothing.

    Viability is decided for:
    - a reference binding an object of its own type up to the top-level cv-qualifiers: when it has
      all the cv-qualifiers of the object, volatile included, and an lvalue reference binds an
      rvalue only if it refers to a const, non-volatile type, an rvalue reference no lvalue;
    - a reference to a pointer binding a temporary converted by a qualification conversion, as in
      both C++17 and C++20;
    - a pointer taken by value, by comparing the cv-qualifiers below the top at each level: each
      level of the parameter has those of the argument, and when they differ at a level, every level
      above it is const;
    - a class parameter taken by value from an object of that class, whatever its cv-qualifiers and
      value category, as an identity conversion;
    - an arithmetic parameter taken by value from the same arithmetic type;
    - a class, by value or by reference, initialized from another type, or a non-class type from a
      class: viable at best through a derived-to-base or a user-defined conversion, which is worse
      than any identity or qualification conversion; such a candidate, e.g. the copy constructor for
      an argument of another type, is never selected.

    Anything else, e.g. a conversion between arithmetic types or of a closure to a [std::function],
    leaves the viability undecided. *)
