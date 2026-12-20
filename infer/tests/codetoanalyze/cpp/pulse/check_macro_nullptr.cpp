/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Repro for T274312781: COMPARED_TO_NULL_AND_DEREFERENCED false positive after
// an android-base `CHECK(ptr != nullptr)`. `CHECK` aborts when the condition is
// false, so the pointer is provably non-null afterwards, yet Pulse keeps the
// null branch alive into the dereference and reports.
//
// This mirrors `system/libbase/include/android-base/logging.h` as Pulse sees it:
//
//   #define CHECK(x) \
//     LIKELY((x)) || \
//         ::android::base::LogMessage(__FILE__, __LINE__, FATAL, ...).stream() \
//             << "Check failed: " #x << " "
//
// On the failing branch a FATAL `LogMessage` temporary is constructed; its
// destructor aborts -- but only for FATAL severity and only through a
// function-pointer `Aborter()(msg)` indirection in a separate TU, a call Pulse
// cannot follow (modelled here by the declared-but-undefined `invoke_aborter`).
// So Pulse never learns the failing branch does not return.
//
// The fix models the `android::base::LogMessage` constructor: when the severity
// argument is FATAL the construction is treated as non-returning (`early_exit`),
// which prunes the failing branch before the dereference. Non-fatal severities
// (LOG(INFO) etc.) are left untouched.

namespace android {
namespace base {

enum LogSeverity { VERBOSE, DEBUG, INFO, WARNING, ERROR, FATAL_WITHOUT_ABORT, FATAL };

// Mirrors `Aborter()(msg)` in logging.cpp: the real abort is behind a function
// pointer set in another TU, so Pulse has no summary and assumes it may return.
void invoke_aborter(const char* msg);

struct LogStream {
  template <typename T>
  LogStream& operator<<(const T&) {
    return *this;
  }
  // Mirrors `std::ostream`'s contextual bool conversion, which the `||` chain in
  // the real `CHECK` relies on.
  explicit operator bool() const { return false; }
};

class LogMessage {
 public:
  LogMessage(const char* file, int line, LogSeverity severity, const char* tag,
             int error)
      : severity_(severity) {}

  // For FATAL severity this aborts, but only through the opaque `invoke_aborter`
  // indirection, so Pulse does not learn that the destructor never returns.
  ~LogMessage() {
    if (severity_ == FATAL) {
      invoke_aborter("Check failed");
    }
  }

  LogStream& stream() { return stream_; }

 private:
  LogSeverity severity_;
  LogStream stream_;
};

} // namespace base
} // namespace android

#define LIKELY(x) __builtin_expect(!!(x), 1)

#define CHECK(x)                                                          \
  LIKELY((x)) ||                                                          \
      ::android::base::LogMessage(__FILE__, __LINE__,                     \
                                 ::android::base::FATAL, "", -1)          \
          .stream()                                                       \
              << "Check failed: " #x << " "

// `CHECK` aborts when `p` is null, so `*p` is unreachable with a null `p`. The
// LogMessage FATAL-constructor model prunes that branch, so Pulse reports nothing.
void check_then_deref_ok(int* p) {
  CHECK(p != nullptr) << "p must not be null";
  *p = 42;
}

// Control: same shape but the abort is a visible, modeled abort, so Pulse prunes
// the null branch and reports nothing. Guards against a fix that over-suppresses.
void check_visible_abort_then_deref_ok(int* p) {
  if (!(p != nullptr)) {
    __builtin_abort();
  }
  *p = 42;
}

// True positive control: a bare comparison with no abort guard must still be
// reported, so the fix must not blanket-disable the check.
void compared_then_deref_bad(int* p) {
  if (p == nullptr) {
  }
  *p = 42;
}

// Non-fatal control: constructing a non-FATAL LogMessage must NOT be treated as
// no-return, so a genuine null deref after `LOG(INFO)`-style logging is still
// found.
void log_info_then_deref_bad(int* p) {
  if (p == nullptr) {
    ::android::base::LogMessage(__FILE__, __LINE__, ::android::base::INFO, "",
                               -1)
            .stream()
        << "p is null";
  }
  *p = 42;
}

// `LOG(severity)`, `PLOG(severity)` and `LOG_IF(severity, c)` as the same header
// defines them for compilers (not for `__clang_analyzer__`): the message is
// constructed only when the out-of-line `ShouldLog(severity, tag)` says so. The
// header tells static analyzers that FATAL messages are always logged; for a
// severity known to be FATAL, `ShouldLog` is modelled that way, so a FATAL log
// guard aborts like `CHECK`.

#include <cerrno>
#include <unordered_map>

namespace android {
namespace base {

// Defined in the logging library: no body in this translation unit.
bool ShouldLog(LogSeverity severity, const char* tag);

// Another overload with a body: analysed as written, never modelled.
bool ShouldLog(int level, const char* tag) { return level != 6; }

class ErrnoRestorer {
 public:
  ErrnoRestorer() : saved_errno_(errno) {}
  ~ErrnoRestorer() { errno = saved_errno_; }
  explicit operator bool() const { return true; }

 private:
  const int saved_errno_;
};

} // namespace base
} // namespace android

#define SEVERITY_LAMBDA(severity)               \
  ([&]() {                                      \
    using ::android::base::VERBOSE;             \
    using ::android::base::DEBUG;               \
    using ::android::base::INFO;                \
    using ::android::base::WARNING;             \
    using ::android::base::ERROR;               \
    using ::android::base::FATAL_WITHOUT_ABORT; \
    using ::android::base::FATAL;               \
    return (severity);                          \
  }())
#define UNLIKELY(exp) (__builtin_expect((exp) != 0, false))
#define WOULD_LOG(severity) \
  (UNLIKELY(::android::base::ShouldLog(SEVERITY_LAMBDA(severity), "")) || false)
#define LOGGING_PREAMBLE(severity) \
  (WOULD_LOG(severity) && (true) && ::android::base::ErrnoRestorer())
#define LOG(severity)                                                      \
  LOGGING_PREAMBLE(severity) &&                                            \
      ::android::base::LogMessage(__FILE__, __LINE__,                      \
                                  SEVERITY_LAMBDA(severity), "", -1)       \
          .stream()
#define PLOG(severity)                                                     \
  LOGGING_PREAMBLE(severity) &&                                            \
      ::android::base::LogMessage(__FILE__, __LINE__,                      \
                                  SEVERITY_LAMBDA(severity), "", errno)    \
          .stream()
#define LOG_IF(severity, cond) \
  if (UNLIKELY(cond) && WOULD_LOG(severity)) LOG(severity)

void log_fatal_then_erase_ok(std::unordered_map<int, int>& m, int k) {
  auto it = m.find(k);
  if (it == m.end()) {
    LOG(FATAL) << "unknown key " << k;
  }
  m.erase(it);
}

int plog_fatal_then_read_ok(std::unordered_map<int, int>& m, int k) {
  auto it = m.find(k);
  if (it == m.end()) {
    PLOG(FATAL) << "unknown key";
  }
  return it->second;
}

void log_if_fatal_then_erase_ok(std::unordered_map<int, int>& m, int k) {
  auto it = m.find(k);
  LOG_IF(FATAL, it == m.end()) << "unknown key " << k;
  m.erase(it);
}

// No body: the null below comes from a local, not from a parameter.
bool log_test_unknown_flag();

int log_fatal_then_deref_ok() {
  int x = 0;
  int* p = log_test_unknown_flag() ? &x : nullptr;
  if (p == nullptr) {
    LOG(FATAL) << "p is null";
  }
  return *p;
}

// Controls: these severities return, so the end() or null branch goes on.
void log_error_then_erase_bad(std::unordered_map<int, int>& m, int k) {
  auto it = m.find(k);
  if (it == m.end()) {
    LOG(ERROR) << "unknown key " << k;
  }
  m.erase(it);
}

void log_fatal_without_abort_then_erase_bad(std::unordered_map<int, int>& m,
                                            int k) {
  auto it = m.find(k);
  if (it == m.end()) {
    LOG(FATAL_WITHOUT_ABORT) << "unknown key " << k;
  }
  m.erase(it);
}

int log_info_macro_then_deref_bad() {
  int x = 0;
  int* p = log_test_unknown_flag() ? &x : nullptr;
  if (p == nullptr) {
    LOG(INFO) << "p is null";
  }
  return *p;
}

// No body: a severity only known at run time is not provably FATAL.
android::base::LogSeverity log_test_unknown_severity();

int log_runtime_severity_then_deref_bad() {
  int x = 0;
  int* p = log_test_unknown_flag() ? &x : nullptr;
  if (p == nullptr) {
    LOG(log_test_unknown_severity()) << "p is null";
  }
  return *p;
}

// The condition is false on the null path, so nothing is logged there.
int log_if_fatal_false_on_null_path_then_deref_bad() {
  int x = 0;
  int* p = log_test_unknown_flag() ? &x : nullptr;
  LOG_IF(FATAL, p != nullptr) << "p is set";
  return *p;
}

// The overload with a body returns false for level 6, so the null branch runs.
int overload_with_body_then_deref_bad() {
  if (!android::base::ShouldLog(6, "")) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// Results ignored, severities unknown: the calls must not multiply the paths, or
// the one path below that reaches the dereference is dropped at the default
// disjunct limit.
// No body; distinct arguments give independent results.
android::base::LogSeverity log_test_unknown_severity_at(int index);

#define LOG_TEST_SIX_IGNORED_QUERIES()                     \
  auto s0 = log_test_unknown_severity_at(0);               \
  auto s1 = log_test_unknown_severity_at(1);               \
  auto s2 = log_test_unknown_severity_at(2);               \
  auto s3 = log_test_unknown_severity_at(3);               \
  auto s4 = log_test_unknown_severity_at(4);               \
  auto s5 = log_test_unknown_severity_at(5);               \
  android::base::ShouldLog(s0, "");                        \
  android::base::ShouldLog(s1, "");                        \
  android::base::ShouldLog(s2, "");                        \
  android::base::ShouldLog(s3, "");                        \
  android::base::ShouldLog(s4, "");                        \
  android::base::ShouldLog(s5, "")

int ignored_runtime_severities_all_fatal_then_deref_bad() {
  LOG_TEST_SIX_IGNORED_QUERIES();
  using android::base::FATAL;
  if (s0 != FATAL || s1 != FATAL || s2 != FATAL || s3 != FATAL || s4 != FATAL ||
      s5 != FATAL) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int ignored_runtime_severities_first_fatal_then_deref_bad() {
  LOG_TEST_SIX_IGNORED_QUERIES();
  using android::base::FATAL;
  if (s0 != FATAL || s1 == FATAL || s2 == FATAL || s3 == FATAL || s4 == FATAL ||
      s5 == FATAL) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

// Known limitation, by design: the model adopts the header's contract that FATAL
// messages are always logged. A minimum priority above FATAL set at run time
// makes the real `ShouldLog` refuse, `LOG(FATAL)` then returns, and the
// dereference runs; that path is not analysed.
int FN_log_fatal_filtered_at_run_time_then_deref_bad() {
  LOG(FATAL) << "filtered at run time";
  int* p = nullptr;
  return *p;
}
