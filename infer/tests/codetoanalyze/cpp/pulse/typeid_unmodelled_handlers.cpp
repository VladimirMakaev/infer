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

// The handler receives the exception, and a call in it is not in the scope of that handler.
int optional_value_in_handler_bad() {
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

} // namespace typeid_unmodelled
