/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// All the null values of a path share one address in Pulse. A pointer that a
// callee only learns to be null from a test in another function then gets its
// invalidation from any null constant of the path, eg a null log tag. The
// callee drops that error, since the source of the null is not on the access
// path, and it is latent there. A caller zero that ends up equal to the same
// null, eg a field of a value-initialised struct, is not the pointer either:
// the error must stay latent in the caller instead of being reported with the
// caller zero as its source.

namespace borrowed_null {

struct Payload {
  int code;
};

class Status {
 public:
  explicit Status(Payload* p = nullptr) : p_(p) {}
  Status(Status&& other) noexcept : p_(other.p_) { other.p_ = nullptr; }
  bool isOk() const { return p_ != nullptr && p_->code == 0; }
  int code() const { return p_->code; }

 private:
  Payload* p_;
};

void log_error(const char* tag, const char* msg);
Payload* opaque_payload();
int opaque_int();

struct Request {
  int color;
  int mode;
};

// returns its status by value from a call with no body
class Backend {
 public:
  virtual ~Backend() = default;
  virtual Status turnOff(int id) = 0;
  virtual Status set(int id, const Request& req) = 0;
};

class Service {
 public:
  bool flag_;
  int counter_;
  Backend* backend_;

  // a condition on a field of [this] in a callee keeps the errors below latent
  void touch() {
    if (flag_) {
      counter_++;
    }
  }

  int apply(const Request& req) {
    touch();
    Status status =
        req.color == 0 ? backend_->turnOff(1) : backend_->set(1, req);
    if (!status.isOk()) {
      log_error(nullptr, "failed");
      return status.code();
    }
    return 0;
  }
};

int value_init_caller_ok(Service* svc) {
  svc->flag_ = true;
  Request req{};
  return svc->apply(req);
}

int explicit_zero_caller_ok(Service* svc) {
  svc->flag_ = true;
  Request req;
  req.color = 0;
  req.mode = 1;
  return svc->apply(req);
}

int nonzero_caller_ok(Service* svc) {
  svc->flag_ = true;
  Request req;
  req.color = 5;
  req.mode = 1;
  return svc->apply(req);
}

int zero_by_test_caller_ok(Service* svc) {
  svc->flag_ = true;
  Request req;
  req.color = opaque_int();
  req.mode = 1;
  if (req.color == 0) {
    return svc->apply(req);
  }
  return 0;
}

int forward(Service* svc, const Request& req) { return svc->apply(req); }

// the error stays latent through each caller, not only the first one
int two_levels_ok(Service* svc) {
  svc->flag_ = true;
  Request req{};
  return forward(svc, req);
}

int in_procedure_ok(Backend* backend) {
  Request req;
  req.color = 0;
  req.mode = 1;
  Status status = backend->set(1, req);
  if (!status.isOk()) {
    log_error(nullptr, "failed");
    return status.code();
  }
  return 0;
}

// TRUE-POSITIVE CONTROLS: the dereferenced pointer is the caller's null, or
// the null is the callee's own. Each must keep reporting.

struct Holder {
  Payload* p;
};

bool has_payload(const Holder* h) { return h->p != nullptr; }

int read_holder(Service* svc, Holder* h) {
  svc->touch();
  if (!has_payload(h)) {
    log_error(nullptr, "no payload");
    return h->p->code;
  }
  return 0;
}

int caller_null_holder_bad(Service* svc) {
  svc->flag_ = true;
  Holder h;
  h.p = nullptr;
  return read_holder(svc, &h);
}

int wrap_and_read(Service* svc, Payload* p) {
  svc->touch();
  Status s(p);
  if (!s.isOk()) {
    log_error(nullptr, "failed");
    return s.code();
  }
  return 0;
}

int caller_null_pointer_bad(Service* svc) {
  svc->flag_ = true;
  return wrap_and_read(svc, nullptr);
}

int read_status(Service* svc, const Status& s) {
  svc->touch();
  if (!s.isOk()) {
    log_error(nullptr, "failed");
    return s.code();
  }
  return 0;
}

int null_status_param_bad(Service* svc) {
  svc->flag_ = true;
  Status s(nullptr);
  return read_status(svc, s);
}

bool is_null_ptr(const int* q) { return q == nullptr; }

// the address is computed from the caller's arguments
int computed_deref(Service* svc, int* base, int offset) {
  svc->touch();
  int* q = base + offset;
  if (is_null_ptr(q)) {
    log_error(nullptr, "null");
    return *q;
  }
  return 0;
}

int computed_address_from_null_param_bad(Service* svc) {
  svc->flag_ = true;
  return computed_deref(svc, nullptr, 0);
}

Payload* lookup(int key) {
  if (key == 0) {
    return nullptr;
  }
  return opaque_payload();
}

int deref_lookup(Service* svc, int key) {
  svc->touch();
  Payload* p = lookup(key);
  return p->code;
}

int callee_null_for_zero_key_bad(Service* svc) {
  svc->flag_ = true;
  return deref_lookup(svc, 0);
}

// the null is the callee's own, although the caller cannot supply the pointer
int own_null_deref(Service* svc, const Request& req) {
  svc->touch();
  Payload* p = req.color == 0 ? nullptr : opaque_payload();
  return p->code;
}

int callee_own_null_bad(Service* svc) {
  svc->flag_ = true;
  Request req{};
  return own_null_deref(svc, req);
}

int explicit_null_status_bad() {
  Status status(nullptr);
  return status.code();
}

// Known false positive: the same sharing happens for every constant, and only
// nulls are handled. The handle is compared to 16 in a callee and the unrelated
// 16 passed to the logger gives it its invalidation; the caller's 16 makes the
// error manifest.
class Handle {
 public:
  explicit Handle(Payload* p = nullptr) : p_(p) {}
  Handle(Handle&& other) noexcept : p_(other.p_) { other.p_ = nullptr; }
  bool isSentinel() const { return p_ == (Payload*)16; }
  int code() const { return p_->code; }

 private:
  Payload* p_;
};

void log_level(int level, const char* msg);

class HandleBackend {
 public:
  virtual ~HandleBackend() = default;
  virtual Handle turnOff(int id) = 0;
  virtual Handle set(int id, const Request& req) = 0;
};

int apply_sentinel(Service* svc, HandleBackend* backend, const Request& req) {
  svc->touch();
  Handle h = req.color == 16 ? backend->turnOff(1) : backend->set(1, req);
  if (h.isSentinel()) {
    log_level(16, "sentinel");
    return h.code();
  }
  return 0;
}

int FP_nonzero_constant_caller_ok(Service* svc, HandleBackend* backend) {
  svc->flag_ = true;
  Request req;
  req.color = 16;
  req.mode = 1;
  return apply_sentinel(svc, backend, req);
}

} // namespace borrowed_null
