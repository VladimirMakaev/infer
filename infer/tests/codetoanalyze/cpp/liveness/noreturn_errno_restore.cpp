/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cerrno>
#include <cstring>

// Saving errno around a logging call that may change it, then restoring it, is
// a common idiom. When the logger cannot return, the restore is never reached.

namespace noreturn_errno_restore {

[[noreturn]] void fatal_log(const char* fmt, ...);
void warn_log(const char* fmt, ...);

#define LOG_WITH_ERRNO(LOG, FMT) \
  do {                           \
    int saved = errno;           \
    LOG(FMT, strerror(errno));   \
    errno = saved;               \
  } while (0)

// KNOWN LIMITATION: a store whose only reader follows a call that cannot return
// is reported, although the program never reaches that read and the store is
// the idiom's save half.
void FP_saved_errno_before_noreturn_ok(int fd) {
  if (fd < 0) {
    LOG_WITH_ERRNO(fatal_log, "bad descriptor: %s");
  }
}

// KNOWN LIMITATION: as above, with the idiom written out.
void FP_saved_errno_before_noreturn_inline_ok(int fd) {
  if (fd < 0) {
    int saved = errno;
    fatal_log("bad descriptor: %s", strerror(errno));
    errno = saved;
  }
}

// The logger returns, so the restore reads the saved value.
void saved_errno_before_returning_log_ok(int fd) {
  if (fd < 0) {
    LOG_WITH_ERRNO(warn_log, "bad descriptor: %s");
  }
}

// As above, with the idiom written out.
void saved_errno_before_returning_log_inline_ok(int fd) {
  if (fd < 0) {
    int saved = errno;
    warn_log("bad descriptor: %s", strerror(errno));
    errno = saved;
  }
}

// TRUE POSITIVE: overwritten before any read.
int dead_store_bad(int a) {
  int x = a + 1;
  x = a - 1;
  return x;
}

} // namespace noreturn_errno_restore
