/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <map>
#include <string>

// A path that stops at a reported error still flows through the nodes after the error, including
// branches that no running path takes. Such a node must not erase the copies that the running
// paths track, unless its code, which no path ran, uses one of them. The null dereference is
// reported in every function that has one: _bad and _ok refer to the unnecessary copy.
namespace copy_after_error {

bool ready() { return true; } // known body: always true
void use(int x); // no body

struct Holder {
  std::map<int, std::string> table_;

  // the !ready() branch is taken by the stopped path only
  void copy_then_error_on_one_path_bad(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    table_ = fresh;
    if (b) {
      int* p = nullptr;
      *p = 1;
    }
    if (!ready()) {
      return;
    }
  }

  void copy_then_error_bad(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    table_ = fresh;
    if (b) {
      int* p = nullptr;
      *p = 1;
    }
  }

  // control: no error
  void copy_without_error_bad(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    table_ = fresh;
    if (b) {
      use(1);
    }
    if (!ready()) {
      return;
    }
  }

  // the source is read after the copy on a running path
  int copy_then_error_then_read_ok(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    table_ = fresh;
    if (b) {
      int* p = nullptr;
      *p = 1;
    }
    if (!ready()) {
      return 0;
    }
    return static_cast<int>(fresh.size());
  }

  // the source is read after the copy only after the error: had the error not happened, it would
  // have been read, so the copy cannot become a move
  int copy_then_error_then_read_after_it_ok(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    table_ = fresh;
    if (b) {
      int* p = nullptr;
      *p = 1;
      return static_cast<int>(fresh.size());
    }
    return 0;
  }
};

// the copy is modified only after the error
int copy_then_error_then_modified_after_it_ok(const std::string& text, bool b) {
  std::string copy = text;
  if (b) {
    int* p = nullptr;
    *p = 1;
    copy.append("!");
    use(static_cast<int>(copy.size()));
  }
  return static_cast<int>(copy.size());
}

// the copy is modified on the erroring path, before the error
int copy_modified_then_error_ok(const std::string& text, bool b) {
  std::string copy = text;
  if (b) {
    copy.append("!");
    use(static_cast<int>(copy.size()));
    int* p = nullptr;
    *p = 1;
  }
  return static_cast<int>(copy.size());
}

// control: the code after the error does not touch the copy
int copy_then_error_then_unrelated_code_bad(const std::string& text, bool b) {
  std::string copy = text;
  if (b) {
    int* p = nullptr;
    *p = 1;
    use(2);
  }
  return static_cast<int>(copy.size());
}

// The code after the error can also change a copy, its source or a parameter without naming it,
// through another cell that points to it. Each _with_error function has a _without_error twin:
// the same code with use(0) in place of the null dereference, which Pulse runs and so sees the
// change through the alias.

std::string make_text(); // no body
std::string* g_text;
void append_through_global() { g_text->append("!"); } // known body

int pointer_to_copy_with_error_ok(const std::string& text, bool b) {
  std::string copy = text;
  std::string* p = &copy;
  if (b) {
    int* n = nullptr;
    *n = 1;
    p->append("!");
  }
  return static_cast<int>(copy.size());
}

int pointer_to_copy_without_error_ok(const std::string& text, bool b) {
  std::string copy = text;
  std::string* p = &copy;
  if (b) {
    use(0);
    p->append("!");
  }
  return static_cast<int>(copy.size());
}

int reference_to_copy_with_error_ok(const std::string& text, bool b) {
  std::string copy = text;
  std::string& r = copy;
  if (b) {
    int* n = nullptr;
    *n = 1;
    r.append("!");
  }
  return static_cast<int>(copy.size());
}

int reference_to_copy_without_error_ok(const std::string& text, bool b) {
  std::string copy = text;
  std::string& r = copy;
  if (b) {
    use(0);
    r.append("!");
  }
  return static_cast<int>(copy.size());
}

// the source changes while the copy lives: the copy is a snapshot
int pointer_to_source_with_error_ok(bool b) {
  std::string text = make_text();
  std::string* p = &text;
  std::string copy = text;
  if (b) {
    int* n = nullptr;
    *n = 1;
    p->append("!");
  }
  return static_cast<int>(copy.size());
}

int pointer_to_source_without_error_ok(bool b) {
  std::string text = make_text();
  std::string* p = &text;
  std::string copy = text;
  if (b) {
    use(0);
    p->append("!");
  }
  return static_cast<int>(copy.size());
}

// a callee changes the copy through a global that points to it
int global_pointer_to_copy_with_error_ok(const std::string& text, bool b) {
  std::string copy = text;
  g_text = &copy;
  if (b) {
    int* n = nullptr;
    *n = 1;
    append_through_global();
  }
  g_text = nullptr;
  return static_cast<int>(copy.size());
}

int global_pointer_to_copy_without_error_ok(const std::string& text, bool b) {
  std::string copy = text;
  g_text = &copy;
  if (b) {
    use(0);
    append_through_global();
  }
  g_text = nullptr;
  return static_cast<int>(copy.size());
}

// a parameter passed by value is changed, so it cannot be a const reference
int pointer_to_parameter_with_error_ok(std::string param, bool b) {
  std::string* p = &param;
  if (b) {
    int* n = nullptr;
    *n = 1;
    p->append("!");
  }
  return static_cast<int>(param.size());
}

int pointer_to_parameter_without_error_ok(std::string param, bool b) {
  std::string* p = &param;
  if (b) {
    use(0);
    p->append("!");
  }
  return static_cast<int>(param.size());
}

// control: only another copy, of another source, has an alias; the first copy is reported as
// without the error
int pointer_to_other_copy_with_error_bad(const std::string& text,
                                         const std::string& text2,
                                         bool b) {
  std::string copy = text;
  std::string other = text2;
  std::string* p = &other;
  if (b) {
    int* n = nullptr;
    *n = 1;
    p->append("!");
  }
  return static_cast<int>(copy.size() + other.size());
}

int pointer_to_other_copy_without_error_bad(const std::string& text,
                                            const std::string& text2,
                                            bool b) {
  std::string copy = text;
  std::string other = text2;
  std::string* p = &other;
  if (b) {
    use(0);
    p->append("!");
  }
  return static_cast<int>(copy.size() + other.size());
}

struct Owner {
  std::string name_;
  std::map<int, std::string> table_;

  // the source is a field, changed by name after the error
  int field_source_changed_with_error_ok(bool b) {
    std::string copy = name_;
    if (b) {
      int* n = nullptr;
      *n = 1;
      name_.append("!");
    }
    return static_cast<int>(copy.size());
  }

  int field_source_changed_without_error_ok(bool b) {
    std::string copy = name_;
    if (b) {
      use(0);
      name_.append("!");
    }
    return static_cast<int>(copy.size());
  }

  // the source of a copy into a field is read two nodes after the error
  void source_read_later_with_error_ok(bool b, bool c) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    table_ = fresh;
    if (b) {
      int* n = nullptr;
      *n = 1;
      if (c) {
        use(1);
      }
      use(static_cast<int>(fresh.size()));
    }
  }

  void source_read_later_without_error_ok(bool b, bool c) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    table_ = fresh;
    if (b) {
      use(0);
      if (c) {
        use(1);
      }
      use(static_cast<int>(fresh.size()));
    }
  }

  // Reads of the source through a reference are not seen by the move rule, with or without an
  // error.
  void FP_source_read_through_reference_with_error_ok(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    std::map<int, std::string>& r = fresh;
    table_ = fresh;
    if (b) {
      int* n = nullptr;
      *n = 1;
      use(static_cast<int>(r.size()));
    }
  }

  void FP_source_read_through_reference_without_error_ok(bool b) {
    std::map<int, std::string> fresh;
    fresh[1] = "a";
    std::map<int, std::string>& r = fresh;
    table_ = fresh;
    if (b) {
      use(0);
      use(static_cast<int>(r.size()));
    }
  }
};

} // namespace copy_after_error
