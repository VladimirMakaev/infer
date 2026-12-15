/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Preloaded into infer by this test: makes one file change at the first realpath(3) of the path
// $INFER_TEST_TRIGGER. The change renames $INFER_TEST_REPLACEMENT over $INFER_TEST_CHANGE, or
// removes $INFER_TEST_CHANGE when there is no replacement. With $INFER_TEST_RESTORE, that file is
// renamed over $INFER_TEST_CHANGE once this one realpath has resolved the path, so only that
// realpath sees the change. The change creates the file $INFER_TEST_FIRED, which the test checks.

#define _GNU_SOURCE
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

static void fail(const char* what) {
  perror(what);
  _exit(90);
}

static int set(const char* value) { return value != NULL && value[0] != '\0'; }

static void rename_or_remove(const char* from, const char* to) {
  if ((set(from) ? rename(from, to) : unlink(to)) != 0) {
    fail("change_at_marker: changing the file");
  }
}

char* realpath(const char* path, char* resolved_path) {
  static char* (*next_realpath)(const char*, char*);
  static int changed;
  if (next_realpath == NULL) {
    next_realpath = (char* (*)(const char*, char*))dlsym(RTLD_NEXT, "realpath");
    if (next_realpath == NULL) {
      const char* error = dlerror();
      fprintf(stderr, "change_at_marker: no realpath to call: %s\n",
              error != NULL ? error : "not found");
      _exit(91);
    }
  }
  const char* trigger = getenv("INFER_TEST_TRIGGER");
  const char* change = getenv("INFER_TEST_CHANGE");
  const char* restore = NULL;
  if (!changed && set(trigger) && strcmp(path, trigger) == 0) {
    changed = 1;
    rename_or_remove(getenv("INFER_TEST_REPLACEMENT"), change);
    restore = getenv("INFER_TEST_RESTORE");
    const char* fired = getenv("INFER_TEST_FIRED");
    int fd = set(fired) ? open(fired, O_WRONLY | O_CREAT, 0644) : -1;
    if (fd < 0 || close(fd) != 0) {
      fail("change_at_marker: creating INFER_TEST_FIRED");
    }
  }
  // Pass a buffer of PATH_MAX bytes: then any version of realpath that dlsym finds behaves the
  // same (an older one rejects a null buffer). The caller frees it as it would the allocated one.
  char* buffer = resolved_path != NULL ? resolved_path : malloc(PATH_MAX);
  if (buffer == NULL) {
    return NULL;
  }
  char* result = next_realpath(path, buffer);
  int saved_errno = errno;
  if (set(restore)) {
    rename_or_remove(restore, change);
  }
  if (result == NULL && buffer != resolved_path) {
    free(buffer);
  }
  errno = saved_errno;
  return result;
}
