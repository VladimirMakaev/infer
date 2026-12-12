/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A null dereferenced in a callee whose source is not on the access path is not reported there,
// because any value equal to 0 can stand for it. A caller must not report it either just because
// the stand-in is one of the caller's own null values.
namespace latent_constant_null {

struct Tool {
  int client();
};

void log_soft_failure();
void destroy(Tool* tool);

// never null by contract; the check only logs when it fails, so a path with a null target remains
struct Ref {
  Tool* target_;

  void invariant() const {
    if (target_ == nullptr) {
      log_soft_failure();
    }
  }

  Tool* release() {
    invariant();
    Tool* target = target_;
    target_ = nullptr;
    return target;
  }
};

Ref open_tool();

bool is_enabled(int flag) { return flag != 0; }

class Holder {
 public:
  // on the path where the soft check fails the new tool and the old [app_] are both null
  int lease_if(int flag) {
    if (!is_enabled(flag)) {
      return -1;
    }
    Ref ref = open_tool();
    Tool* tool = ref.release();
    if (app_ != nullptr) {
      destroy(app_);
    }
    app_ = tool;
    return app_->client();
  }

  int use_if(int flag) {
    if (!is_enabled(flag)) {
      return -1;
    }
    return app_->client();
  }

  int lease_released_twice_bad() {
    Ref ref = open_tool();
    destroy(ref.release());
    app_ = ref.release();
    return app_->client();
  }

 private:
  Tool* app_ = nullptr;
};

int fresh_holder_lease_if_ok() {
  Holder holder;
  return holder.lease_if(1);
}

int fresh_holder_use_if_bad() {
  Holder holder;
  return holder.use_if(1);
}

int fresh_holder_use_if_disabled_ok() {
  Holder holder;
  return holder.use_if(0);
}

bool is_zero(int n) { return n == 0; }

int deref_if_zero(int* p, int n) {
  if (is_zero(n)) {
    p = nullptr;
  }
  return *p;
}

int deref_if_zero_with_zero_bad() {
  int x = 0;
  return deref_if_zero(&x, 0);
}

int deref_if_zero_with_one_ok() {
  int x = 0;
  return deref_if_zero(&x, 1);
}

} // namespace latent_constant_null
