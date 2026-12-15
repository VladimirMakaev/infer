/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdio>
#include <exception>
#include <memory>
#if __cplusplus >= 201703L
#include <optional>
#endif
#include <typeinfo>

// Where the frontend does not model how std::bad_typeid gets to a handler, typeid of a null pointer
// goes on as when nothing models typeid, so the reports are those of the path that does not throw.
namespace typeid_unmodelled {

struct Polymorphic {
  virtual ~Polymorphic() = default;
};

#if __cplusplus >= 201703L
// The handler falls through, so the call after the try is not in its scope.
int optional_value_after_try_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (...) {
  }
  return std::optional<int>{}.value();
}

// A call in the handler may raise an exception that a try around it catches, so the handler does
// not receive the exception and the call in it is not reached.
int FN_optional_value_in_handler_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (...) {
    return std::optional<int>{}.value();
  }
  return -1;
}
#endif // __cplusplus >= 201703L

struct Reset {
  int** target;
  ~Reset() { *target = nullptr; }
};

// Leaving the try body runs the destructor of the local first.
void destructor_runs_before_handler_bad() {
  Polymorphic* object = nullptr;
  int valid = 0;
  int* pointer = &valid;
  try {
    Reset reset{&pointer};
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
  }
  *pointer = 1;
}

// The same for a temporary of the throwing expression.
void temporary_destructor_runs_before_handler_bad() {
  Polymorphic* object = nullptr;
  int valid = 0;
  int* pointer = &valid;
  try {
    (void)typeid((Reset{&pointer}, *object));
  } catch (const std::bad_typeid&) {
  }
  *pointer = 1;
}

void rethrow_from_handler_bad() {
  Polymorphic* object = nullptr;
  try {
    try {
      (void)typeid(*object);
    } catch (const std::bad_typeid&) {
      throw;
    }
  } catch (const std::exception&) {
  }
  int* null_pointer = nullptr;
  *null_pointer = 1;
}

void throw_from_handler_bad() {
  Polymorphic* object = nullptr;
  try {
    try {
      (void)typeid(*object);
    } catch (const std::bad_typeid&) {
      throw 1;
    }
  } catch (int) {
  }
  int* null_pointer = nullptr;
  *null_pointer = 1;
}

// A handler that falls through joins the paths that do not throw: the five branches leave 32
// paths, and a state for the exception would take a disjunct from them.
void fallthrough_handler_keeps_disjunct_budget_bad(
    Polymorphic* object, int c0, int c1, int c2, int c3, int c4) {
  int x = 0;
  if (c0) {
    x += 1;
  }
  if (c1) {
    x += 2;
  }
  if (c2) {
    x += 4;
  }
  if (c3) {
    x += 8;
  }
  if (c4) {
    x += 16;
  }
  try {
    (void)typeid(*object);
  } catch (...) {
  }
  if (object != nullptr && x == 1) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// The handler of a constructor or destructor function-try-block rethrows when it ends.
struct ConstructorHandler {
  explicit ConstructorHandler(int*& out) try {
    Polymorphic* object = nullptr;
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
    out = nullptr;
  }
};

void constructor_handler_rethrows_ok() {
  int valid = 0;
  int* pointer = &valid;
  try {
    ConstructorHandler handler(pointer);
    *pointer = 1;
  } catch (const std::bad_typeid&) {
  }
}

struct DestructorHandler {
  int*& out;
  ~DestructorHandler() noexcept(false) try {
    Polymorphic* object = nullptr;
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
    out = nullptr;
  }
};

void destructor_handler_rethrows_ok() {
  int valid = 0;
  int* pointer = &valid;
  try {
    { DestructorHandler handler{pointer}; }
    *pointer = 1;
  } catch (const std::bad_typeid&) {
  }
}

struct Wrapper {
  int pad;
  Polymorphic field;
};

// The address of a field is not null.
void field_pointer_operand_ok() {
  Wrapper wrapper{};
  Polymorphic* object = &wrapper.field;
  try {
    (void)typeid(*object);
  } catch (...) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

struct File {
  FILE* stream;
  explicit File(const char* path) : stream(fopen(path, "r")) {}
  ~File() {
    if (stream != nullptr) {
      fclose(stream);
    }
  }
};

// Leaving the try body closes the file.
void file_closed_before_handler_ok() {
  Polymorphic* object = nullptr;
  try {
    File file("/tmp/file");
    (void)typeid(*object);
  } catch (...) {
    return;
  }
}

void owned_pointer_freed_before_handler_ok() {
  Polymorphic* object = nullptr;
  try {
    std::unique_ptr<int> owned(new int(1));
    (void)typeid(*object);
  } catch (...) {
    return;
  }
}

static void reset_target(int*** target) { **target = nullptr; }

static void reset_by_cleanup_function(int** out) {
  Polymorphic* object = nullptr;
  try {
    int** reset __attribute__((cleanup(reset_target))) = out;
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
    return;
  }
}

// Leaving the try body also calls the cleanup function of a local of scalar type.
void cleanup_function_runs_before_handler_bad() {
  int valid = 0;
  int* pointer = &valid;
  reset_by_cleanup_function(&pointer);
  *pointer = 1;
}

static int target_value;

static void set_target(int*** target) { **target = &target_value; }

static void set_by_cleanup_function(int** out) {
  Polymorphic* object = nullptr;
  try {
    int** set __attribute__((cleanup(set_target))) = out;
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
    return;
  }
}

void cleanup_function_sets_pointer_before_handler_ok() {
  int* pointer = nullptr;
  set_by_cleanup_function(&pointer);
  *pointer = 1;
}

int throw_int() { throw 1; }

// A call in the handler may throw to the handler of the try around it, after which the code goes
// on.
void call_in_handler_throws_to_outer_handler_bad() {
  Polymorphic* object = nullptr;
  try {
    try {
      (void)typeid(*object);
    } catch (const std::bad_typeid&) {
      (void)throw_int();
      return;
    }
  } catch (int) {
  }
  int* null_pointer = nullptr;
  *null_pointer = 1;
}

void unknown_may_throw();

struct MayThrowOnDestruction {
  ~MayThrowOnDestruction() noexcept(false) { unknown_may_throw(); }
};

// The return in the handler runs a destructor, which may throw to the handler of the try around it.
void destructor_at_handler_return_may_throw_bad() {
  Polymorphic* object = nullptr;
  try {
    MayThrowOnDestruction guard;
    try {
      (void)typeid(*object);
    } catch (const std::bad_typeid&) {
      return;
    }
  } catch (...) {
  }
  int* null_pointer = nullptr;
  *null_pointer = 1;
}

struct Allocated {
  explicit Allocated(const std::type_info* info) : info(info) {}
  const std::type_info* info;
};

// When the initialization of a new-expression throws, its storage is released on the way to the
// handler, which the frontend does not translate, so the handler does not receive the exception.
void FN_new_expression_initializer_throws_to_handler_bad() {
  Polymorphic* object = nullptr;
  try {
    Allocated* allocated = new Allocated(&typeid(*object));
    delete allocated;
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

static int placed_value;

struct PlacedSet {
  static void* operator new(std::size_t, int** out) { return out; }
  static void operator delete(void*, int** out) noexcept { *out = &placed_value; }
  explicit PlacedSet(int = ((void)typeid(*static_cast<Polymorphic*>(nullptr)), 0)) {}
};

// The same for a typeid in a default argument of the constructor: the matching placement operator
// delete runs on the way to the handler.
int placement_delete_sets_pointer_before_handler_ok() {
  int* pointer = nullptr;
  try {
    (void)new (&pointer) PlacedSet;
  } catch (const std::bad_typeid&) {
    return *pointer;
  }
  return 1;
}

struct PlacedReset {
  static void* operator new(std::size_t, int** out) { return out; }
  static void operator delete(void*, int** out) noexcept { *out = nullptr; }
  explicit PlacedReset(int = ((void)typeid(*static_cast<Polymorphic*>(nullptr)), 0)) {}
};

// The pointer ends up null either way: the placement operator delete resets it when the
// initialization throws, the code after the try otherwise.
static void reset_by_placement_delete(int** out) {
  try {
    (void)new (out) PlacedReset;
  } catch (const std::bad_typeid&) {
    return;
  }
  *out = nullptr;
}

void placement_delete_resets_pointer_before_handler_bad() {
  int valid = 0;
  int* pointer = &valid;
  reset_by_placement_delete(&pointer);
  *pointer = 1;
}

// The frontend does not bind the exception parameter, so a handler that names it does not receive
// the exception.
int exception_parameter_is_not_null_ok() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::bad_typeid& error) {
    if (&error == nullptr) {
      int* null_pointer = nullptr;
      return *null_pointer;
    }
    return 0;
  }
  return 1;
}

// A handler that takes the exception by value copies it into its parameter and destroys the copy
// when it ends, so it does not receive the exception either.
void FN_handler_taking_exception_by_value_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (std::bad_typeid) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

} // namespace typeid_unmodelled
