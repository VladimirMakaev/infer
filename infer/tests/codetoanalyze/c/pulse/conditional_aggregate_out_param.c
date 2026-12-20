/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <stdbool.h>
#include <stdint.h>

typedef struct {
  uint16_t major, minor;
} Version;

typedef struct {
  const void* row;
} Gate;

typedef struct {
  Version message_version, bind_version;
  Gate gate;
} Request;

typedef struct {
  Version bind_version, message_version;
  Gate gate;
} Header;

// Both branches copy a whole initialised aggregate into the out-parameters.
static void request_gate(const void* raw,
                         bool owner_gated,
                         Version* out,
                         Gate* gate) {
  const Request* req = (const Request*)raw;
  *gate = owner_gated ? req->gate : (Gate){.row = 0};
  *out = owner_gated ? req->message_version : req->bind_version;
}

static void request_fieldwise(const void* raw, bool owner_gated, Version* out) {
  const Request* req = (const Request*)raw;
  const Version* src = owner_gated ? &req->message_version : &req->bind_version;
  out->major = src->major;
  out->minor = src->minor;
}

unsigned initialized_gate_ok(bool owner_gated) {
  Request req = {
      .message_version = {1, 2}, .bind_version = {3, 4}, .gate = {0}};
  Version version;
  Gate gate;
  request_gate(&req, owner_gated, &version, &gate);
  Header header;
  header.bind_version = version;
  header.message_version = version;
  header.gate = gate;
  return header.bind_version.major + header.message_version.minor;
}

unsigned missing_assignment_bad(bool owner_gated) {
  Request req = {
      .message_version = {1, 2}, .bind_version = {3, 4}, .gate = {0}};
  Version version;
  Gate gate = {0};
  if (owner_gated) {
    request_gate(&req, owner_gated, &version, &gate);
  }
  Header header;
  header.bind_version = version;
  header.message_version = version;
  header.gate = gate;
  return header.bind_version.major + header.message_version.minor;
}

unsigned direct_select_ok(bool owner_gated) {
  Request req = {
      .message_version = {1, 2}, .bind_version = {3, 4}, .gate = {0}};
  Version version = owner_gated ? req.message_version : req.bind_version;
  Gate gate = owner_gated ? req.gate : (Gate){.row = 0};
  Header header;
  header.bind_version = version;
  header.message_version = version;
  header.gate = gate;
  return header.bind_version.major + header.message_version.minor;
}

unsigned fieldwise_ok(bool owner_gated) {
  Request req = {
      .message_version = {1, 2}, .bind_version = {3, 4}, .gate = {0}};
  Version version;
  Gate gate = {0};
  request_fieldwise(&req, owner_gated, &version);
  Header header;
  header.bind_version = version;
  header.message_version = version;
  header.gate = gate;
  return header.bind_version.major + header.message_version.minor;
}
