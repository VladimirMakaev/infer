/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <exception>

// A summary cut at the disjunct limit does not say what its callee does on the caller states it
// misses, so --pulse-force-continue treats the call as unknown there. That is wrong only when one
// exit of the summary covers the whole caller state and both say exactly when they happen.

namespace capped_summary {

enum Level { kFatal = 1, kError = 2, kWarning = 4, kInfo = 8, kDebug = 16, kTrace = 32 };

struct Message {
  int level;
  int sinks;
};

void sink(int value);

int coin();

int marker;

// 7 x 2 x 2 x 2 = 56 paths, more than the disjunct limit: the summary keeps 20 of them, and none
// of the kept ones is for kFatal
void dispatch(const Message& message) {
  int code;
  switch (message.level) {
    case kFatal:
      code = 10;
      break;
    case kError:
      code = 20;
      break;
    case kWarning:
      code = 30;
      break;
    case kInfo:
      code = 40;
      break;
    case kDebug:
      code = 50;
      break;
    case kTrace:
      code = 60;
      break;
    default:
      code = 70;
      break;
  }
  if (message.sinks & 1) {
    sink(code);
  }
  if (message.sinks & 2) {
    sink(code + 1);
  }
  if (message.sinks & 4) {
    sink(code + 2);
  }
  marker = 0;
}

// the same 56 paths, doing [ON_FATAL] on the kFatal ones
#define DISPATCH_AND(M, ON_FATAL) \
  int code;                       \
  switch ((M).level) {            \
    case kFatal:                  \
      code = 10;                  \
      ON_FATAL;                   \
      break;                      \
    case kError:                  \
      code = 20;                  \
      break;                      \
    case kWarning:                \
      code = 30;                  \
      break;                      \
    case kInfo:                   \
      code = 40;                  \
      break;                      \
    case kDebug:                  \
      code = 50;                  \
      break;                      \
    case kTrace:                  \
      code = 60;                  \
      break;                      \
    default:                      \
      code = 70;                  \
      break;                      \
  }                               \
  if ((M).sinks & 1) {            \
    sink(code);                   \
  }                               \
  if ((M).sinks & 2) {            \
    sink(code + 1);               \
  }                               \
  if ((M).sinks & 4) {            \
    sink(code + 2);               \
  }

// Exits before the capped call: they cover a fatal message.

void log_checked_first(const Message& message) {
  if (message.level == kFatal) {
    std::terminate();
  }
  dispatch(message);
}

int deref_after_fatal_log_checked_first_ok() {
  int* p = nullptr;
  Message message{kFatal, 7};
  log_checked_first(message);
  return *p;
}

int deref_after_error_log_checked_first_bad() {
  int* p = nullptr;
  Message message{kError, 7};
  log_checked_first(message);
  return *p;
}

void die() { std::terminate(); }

void log_checked_via_helper(const Message& message) {
  if (message.level == kFatal) {
    die();
  }
  dispatch(message);
}

int deref_after_fatal_log_checked_via_helper_ok() {
  int* p = nullptr;
  Message message{kFatal, 7};
  log_checked_via_helper(message);
  return *p;
}

// whether this exits depends on [coin()], which the summary cannot say
void exit_by_chance_first(const Message& message) {
  if (coin()) {
    std::terminate();
  }
  dispatch(message);
}

int deref_after_exit_by_chance_first_bad() {
  int* p = nullptr;
  Message message{kFatal, 7};
  exit_by_chance_first(message);
  return *p;
}

// the same, one call deeper
void exit_by_chance_when_fatal(const Message& message) {
  if (message.level == kFatal && coin()) {
    exit(1);
  }
  dispatch(message);
}

void exit_by_chance_when_fatal_wrapped(const Message& message) {
  exit_by_chance_when_fatal(message);
}

int deref_after_exit_by_chance_wrapped_bad() {
  int* p = nullptr;
  Message message{kError, 7};
  message.level = kFatal;
  exit_by_chance_when_fatal_wrapped(message);
  return *p;
}

int opaque_marker;

// not defined here: what it writes is not known
void opaque_clear();

// the exit depends on [opaque_clear] leaving [opaque_marker] alone
void log_ordinary_exit(const Message& message) {
  if (message.level == kFatal) {
    opaque_marker = 1;
    opaque_clear();
    if (opaque_marker == 1) {
      std::terminate();
    }
  } else {
    dispatch(message);
  }
}

int ordinary_exit_after_unknown_call_bad() {
  int* p = nullptr;
  Message message{kFatal, 7};
  log_ordinary_exit(message);
  return *p;
}

// defined in another file, which clears [opaque_marker]
void clear_elsewhere();

void log_exit_after_call_defined_elsewhere(const Message& message) {
  if (message.level == kFatal) {
    opaque_marker = 1;
    clear_elsewhere();
    if (opaque_marker == 1) {
      std::terminate();
    }
  } else {
    dispatch(message);
  }
}

int exit_after_call_defined_elsewhere_bad() {
  int* p = nullptr;
  Message message{kFatal, 7};
  log_exit_after_call_defined_elsewhere(message);
  return *p;
}

// what the caller knows of [marker] after [opaque_clear] is a guess
void exit_if_marked(const Message& message) {
  if (marker == 1) {
    std::terminate();
  }
  dispatch(message);
}

int exit_if_marked_after_unknown_call_bad() {
  int* p = nullptr;
  Message message{kFatal, 7};
  marker = 1;
  opaque_clear();
  exit_if_marked(message);
  return *p;
}

// a [throw] ends the path, but a caller may catch it
void throw_if_fatal(const Message& message) {
  if (message.level == kFatal) {
    throw 1;
  }
  dispatch(message);
}

int caught_throw_bad() {
  int* p = nullptr;
  Message message{kFatal, 7};
  try {
    throw_if_fatal(message);
  } catch (int) {
  }
  return *p;
}

// not defined here: a function declared [[noreturn]] may still throw
[[noreturn]] void fail();

void fail_if_fatal(const Message& message) {
  if (message.level == kFatal) {
    fail();
  }
  dispatch(message);
}

int caught_noreturn_bad() {
  int* p = nullptr;
  Message message{kFatal, 7};
  try {
    fail_if_fatal(message);
  } catch (...) {
  }
  return *p;
}

struct Reporter {
  virtual void fatal();
};

void Reporter::fatal() { std::terminate(); }

void fatal_via(const Message& message, Reporter& reporter) {
  if (message.level == kFatal) {
    reporter.fatal();
  }
  dispatch(message);
}

// another file overrides [Reporter::fatal] with a method that returns
int overridden_elsewhere_bad(Reporter& reporter) {
  int* p = nullptr;
  Message message{kFatal, 7};
  fatal_via(message, reporter);
  return *p;
}

Message* last_message;

// the write may change the level when [last_message] points to [message]
void exit_after_write(const Message& message) {
  last_message->level = kInfo;
  if (message.level == kFatal) {
    std::terminate();
  }
  dispatch(message);
}

// only the callers of this one know whether [last_message] points to [*message]
int exit_after_write_bad(Message* message) {
  int* p = nullptr;
  message->level = kFatal;
  exit_after_write(*message);
  return *p;
}

// Exits after the capped call: on a fatal message the summary says nothing about what the call did
// (it may write what the check reads, or throw), so it is treated as unknown.

void log(const Message& message) {
  dispatch(message);
  if (message.level == kFatal) {
    std::terminate();
  }
}

// FP: this exits, but the capped call is treated as unknown on a fatal message
int FP_deref_after_fatal_log_ok() {
  int* p = nullptr;
  Message message{kFatal, 7};
  log(message);
  return *p;
}

void fatal() {
  Message message{kFatal, 7};
  log(message);
}

// FP: as above, one call further
int FP_deref_after_fatal_ok() {
  int* p = nullptr;
  fatal();
  return *p;
}

void log_saved_level(const Message& message) {
  int level = message.level;
  dispatch(message);
  if (level == kFatal) {
    std::terminate();
  }
}

// FP: as above, with the level read before the call
int FP_deref_after_fatal_log_saved_level_ok() {
  int* p = nullptr;
  Message message{kFatal, 7};
  log_saved_level(message);
  return *p;
}

void forward(const Message& message) { dispatch(message); }

void log_forwarded(const Message& message) {
  forward(message);
  if (message.level == kFatal) {
    std::terminate();
  }
}

// FP: as above, with a call that is not capped but calls a capped one
int FP_deref_after_fatal_log_forwarded_ok() {
  int* p = nullptr;
  Message message{kFatal, 7};
  log_forwarded(message);
  return *p;
}

int deref_after_error_log_bad() {
  int* p = nullptr;
  Message message{kError, 7};
  log(message);
  return *p;
}

void exit_by_chance_after(const Message& message) {
  dispatch(message);
  if (message.level == kFatal && coin()) {
    std::terminate();
  }
}

int deref_after_exit_by_chance_after_bad() {
  int* p = nullptr;
  Message message{kFatal, 7};
  exit_by_chance_after(message);
  return *p;
}

// [dispatch] clears [marker], so this never exits
void exit_on_marker(const Message& message) {
  marker = 1;
  dispatch(message);
  if (marker == 1) {
    std::terminate();
  }
}

int deref_after_exit_on_marker_bad() {
  int* p = nullptr;
  Message message{kFatal, 7};
  exit_on_marker(message);
  return *p;
}

void exit_on_marker_when_fatal(const Message& message) {
  marker = 1;
  if (message.level == kFatal) {
    dispatch(message);
    if (marker == 1) {
      std::terminate();
    }
  } else {
    dispatch(message);
  }
}

int deref_after_exit_on_marker_when_fatal_bad() {
  int* p = nullptr;
  Message message{kFatal, 7};
  exit_on_marker_when_fatal(message);
  return *p;
}

// exits only when [p] and [q] differ
void exit_unless_aliased(const Message& message, int* p, int* q) {
  dispatch(message);
  *p = 1;
  *q = 0;
  if (*p == 1) {
    std::terminate();
  }
}

int deref_after_exit_unless_aliased_bad() {
  int value = 0;
  int* p = nullptr;
  Message message{kFatal, 7};
  exit_unless_aliased(message, &value, &value);
  return *p;
}

// the kFatal paths of these capped calls write what the check after them reads

struct MutableMessage {
  int level;
  int sinks;
  mutable int handled;
};

void dispatch_mutable(const MutableMessage& message) {
  DISPATCH_AND(message, message.handled = 1)
}

void log_mutable(const MutableMessage& message) {
  dispatch_mutable(message);
  if (!message.handled) {
    std::terminate();
  }
}

int mutable_field_written_bad() {
  int* p = nullptr;
  MutableMessage message{kFatal, 7, 0};
  log_mutable(message);
  return *p;
}

struct MutableLevel {
  mutable int level;
  int sinks;
};

void dispatch_mutable_level(const MutableLevel& message) {
  DISPATCH_AND(message, message.level = kError)
}

void log_mutable_level(const MutableLevel& message) {
  dispatch_mutable_level(message);
  if (message.level == kFatal) {
    std::terminate();
  }
}

int const_object_mutable_field_written_bad() {
  int* p = nullptr;
  const MutableLevel message{kFatal, 7};
  log_mutable_level(message);
  return *p;
}

void dispatch_const_cast(const Message& message) {
  DISPATCH_AND(message, const_cast<Message&>(message).level = kInfo)
}

void log_const_cast(const Message& message) {
  dispatch_const_cast(message);
  if (message.level == kFatal) {
    std::terminate();
  }
}

int const_cast_written_bad() {
  int* p = nullptr;
  Message message{kFatal, 7};
  log_const_cast(message);
  return *p;
}

Message* current_message;

void dispatch_via_global(const Message& message) {
  DISPATCH_AND(message, current_message->level = kError)
}

void log_via_global(const Message& message) {
  dispatch_via_global(message);
  if (message.level == kFatal) {
    std::terminate();
  }
}

// only this caller knows that [current_message] points to [message]
int global_alias_written_bad() {
  int* p = nullptr;
  Message message{kFatal, 7};
  current_message = &message;
  log_via_global(message);
  return *p;
}

void dispatch_via_checked_global(const Message& message) {
  DISPATCH_AND(message, if (current_message) { current_message->level = kInfo; })
}

void log_via_checked_global(const Message& message) {
  dispatch_via_checked_global(message);
  if (message.level == kFatal) {
    std::terminate();
  }
}

int checked_global_alias_written_bad() {
  int* p = nullptr;
  Message message{kFatal, 7};
  current_message = &message;
  log_via_checked_global(message);
  return *p;
}

struct ArmedMessage {
  int level;
  int sinks;
  int* armed;
};

void dispatch_armed(const ArmedMessage& message) {
  DISPATCH_AND(message, *message.armed = 0)
}

void log_armed(const ArmedMessage& message) {
  dispatch_armed(message);
  if (*message.armed) {
    std::terminate();
  }
}

int pointee_written_bad() {
  int* p = nullptr;
  int armed = 1;
  ArmedMessage message{kFatal, 7, &armed};
  log_armed(message);
  return *p;
}

struct Logger {
  mutable int fatal_seen;
  void dispatch(const Message& message) const { DISPATCH_AND(message, fatal_seen = 1) }
};

void log_member(const Logger& logger, const Message& message) {
  logger.dispatch(message);
  if (!logger.fatal_seen) {
    abort();
  }
}

int mutable_member_written_bad() {
  int* p = nullptr;
  Logger logger{0};
  Message message{kFatal, 7};
  log_member(logger, message);
  return *p;
}

// the kFatal paths of this capped call throw, and the handler returns
void dispatch_throws(const Message& message) {
  DISPATCH_AND(message, throw 0)
}

void log_caught_exception(const Message& message) {
  try {
    dispatch_throws(message);
  } catch (int) {
    return;
  }
  if (message.level == kFatal) {
    std::terminate();
  }
}

int caught_exception_bad() {
  int* p = nullptr;
  Message message{kFatal, 7};
  log_caught_exception(message);
  return *p;
}

} // namespace capped_summary
