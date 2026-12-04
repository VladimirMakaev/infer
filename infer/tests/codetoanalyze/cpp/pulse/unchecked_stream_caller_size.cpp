/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <cstdio>

// Known false negative. A stream that fopen may return as null is written and closed unchecked
// through a writer's methods. The fwrite model splits on a zero count inside the write callee, and
// a condition that comes from a callee keeps a path latent, so when the size is an ordinary value
// of the caller every path to the null dereference stays latent: the suite records it only as a
// latent issue, and no null dereference is reported, although the close dereferences the null
// stream whatever the size. The FN_ procedure gets its null dereference row when such a path is
// reported; the _bad controls, with a constant size and with a size the caller tests itself, are
// reported today, and the guarded _ok control stays silent.

namespace unchecked_stream_caller_size {

class Writer {
 public:
  Writer(const char* name, const char* mode) { open(name, mode); }
  virtual ~Writer() = default;
  virtual bool open(const char* name, const char* mode) {
    file_ = std::fopen(name, mode);
    return file_ != nullptr;
  }
  virtual bool write(const char* buf, std::size_t n) {
    std::fwrite(buf, 1, n, file_);
    return true;
  }
  bool close() {
    std::fclose(file_);
    return true;
  }
  bool isOpen() const { return file_ != nullptr; }

 protected:
  std::FILE* file_ = nullptr;
};

void FN_caller_size_untested_bad(const char* name, const char* buf, std::size_t n) {
  Writer w(name, "wb");
  w.write(buf, n);
  w.close();
}

void constant_size_bad(const char* name, const char* buf) {
  Writer w(name, "wb");
  w.write(buf, 16);
  w.close();
}

void caller_size_tested_bad(const char* name, const char* buf, std::size_t n) {
  if (n == 0) {
    return;
  }
  Writer w(name, "wb");
  w.write(buf, n);
  w.close();
}

void constant_size_checked_ok(const char* name, const char* buf) {
  Writer w(name, "wb");
  if (w.isOpen()) {
    w.write(buf, 16);
    w.close();
  }
}

} // namespace unchecked_stream_caller_size
