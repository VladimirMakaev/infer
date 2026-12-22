/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
// @infer-ignore-every PULSE_RESOURCE_LEAK
#include <cstdlib>
#include <fcntl.h>
#include <unistd.h>

struct Buffer {
  char* data;
};

// the descriptor leaks of this file are suppressed: the memory leak of the
// same path is still the one reported
void suppressed_fd_and_malloc_leaks_bad() {
  int fd = open("hi.txt", O_RDONLY);
  if (fd == -1) {
    return;
  }
  Buffer* b = (Buffer*)malloc(sizeof(Buffer));
  if (b == nullptr) {
    close(fd);
    return;
  }
  b->data = nullptr;
}
