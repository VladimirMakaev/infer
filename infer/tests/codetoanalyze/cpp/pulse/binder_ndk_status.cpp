/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "binder_ndk.h"

namespace binder_ndk_status {

// Each test dereferences null only on the branch the models have to decide. An
// _Ok is a branch that cannot be taken once the status is modelled; a _Bad is
// one that genuinely can.

void ok_is_ok_ok() {
  ndk::ScopedAStatus s = ndk::ScopedAStatus::ok();
  if (!s.isOk()) {
    int* p = nullptr;
    *p = 1;
  }
}

// TRUE-POSITIVE CONTROL: a security failure really is not ok, so this branch is
// live and must keep reporting. Without it the silences above could equally be
// produced by a model that made every status unreachable.
void security_is_not_ok_bad() {
  ndk::ScopedAStatus s = ndk::ScopedAStatus::fromExceptionCode(EX_SECURITY);
  if (!s.isOk()) {
    int* p = nullptr;
    *p = 1;
  }
}

void security_exception_code_ok() {
  ndk::ScopedAStatus s = ndk::ScopedAStatus::fromExceptionCode(EX_SECURITY);
  if (s.getExceptionCode() != EX_SECURITY) {
    int* p = nullptr;
    *p = 1;
  }
}

// A SECOND TRUE-POSITIVE CONTROL, on the same accessor as the silence above: if
// the model stored the wrong code, or stored nothing, this would stop
// reporting. A silence-only fixture cannot tell "stored EX_SECURITY" from
// "stored anything at all".
void security_is_not_illegal_state_bad() {
  ndk::ScopedAStatus s = ndk::ScopedAStatus::fromExceptionCode(EX_SECURITY);
  if (s.getExceptionCode() != EX_ILLEGAL_STATE) {
    int* p = nullptr;
    *p = 1;
  }
}

void service_specific_code_ok() {
  ndk::ScopedAStatus s = ndk::ScopedAStatus::fromServiceSpecificError(7);
  if (s.getExceptionCode() != EX_SERVICE_SPECIFIC ||
      s.getServiceSpecificError() != 7) {
    int* p = nullptr;
    *p = 1;
  }
}

// The service-specific code is its own field: a status built from an exception
// code leaves it zero rather than copying the exception into it.
void exception_leaves_service_specific_zero_ok() {
  ndk::ScopedAStatus s = ndk::ScopedAStatus::fromExceptionCode(EX_SECURITY);
  if (s.getServiceSpecificError() != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void from_status_ok_is_ok_ok() {
  ndk::ScopedAStatus s = ndk::ScopedAStatus::fromStatus(STATUS_OK);
  if (!s.isOk()) {
    int* p = nullptr;
    *p = 1;
  }
}

void from_status_dead_object_ok() {
  ndk::ScopedAStatus s = ndk::ScopedAStatus::fromStatus(STATUS_DEAD_OBJECT);
  if (s.getExceptionCode() != EX_TRANSACTION_FAILED ||
      s.getStatus() != STATUS_DEAD_OBJECT) {
    int* p = nullptr;
    *p = 1;
  }
}

// A failed transport is not ok: the other side of from_status_ok_is_ok_ok.
void from_status_dead_object_is_not_ok_bad() {
  ndk::ScopedAStatus s = ndk::ScopedAStatus::fromStatus(STATUS_DEAD_OBJECT);
  if (!s.isOk()) {
    int* p = nullptr;
    *p = 1;
  }
}

// The move constructor is inline, so a moved status keeps its code once the
// factories are modelled.
void moved_status_keeps_code_ok() {
  ndk::ScopedAStatus a =
      ndk::ScopedAStatus::fromExceptionCode(EX_ILLEGAL_STATE);
  ndk::ScopedAStatus b = std::move(a);
  if (b.getExceptionCode() != EX_ILLEGAL_STATE) {
    int* p = nullptr;
    *p = 1;
  }
}

// A status this module did not build keeps unknown contents, so BOTH sides of a
// check on it stay feasible. These two are the guard against the models
// over-claiming: if they ever fall silent, the models are deciding statuses
// they know nothing about, which would hide real bugs rather than noise.
AStatus* opaque_status();

void unknown_status_may_be_not_ok_bad() {
  ndk::ScopedAStatus s(opaque_status());
  if (!s.isOk()) {
    int* p = nullptr;
    *p = 1;
  }
}

void unknown_status_may_be_ok_bad() {
  ndk::ScopedAStatus s(opaque_status());
  if (s.isOk()) {
    int* p = nullptr;
    *p = 1;
  }
}

// A status whose exception code is not a literal keeps it symbolically: the
// comparison against the same value is decided, the one against another is not.
void symbolic_exception_code_ok(binder_exception_t code) {
  ndk::ScopedAStatus s = ndk::ScopedAStatus::fromExceptionCode(code);
  if (s.getExceptionCode() != code) {
    int* p = nullptr;
    *p = 1;
  }
}

void symbolic_exception_code_may_differ_bad(binder_exception_t code) {
  ndk::ScopedAStatus s = ndk::ScopedAStatus::fromExceptionCode(code);
  if (s.getExceptionCode() != EX_SECURITY) {
    int* p = nullptr;
    *p = 1;
  }
}

// The status an interface call hands back is not null, so describing a failure
// does not pass null to the _Nonnull accessor. The zero colour matters: the
// status would otherwise be equal to it on its null branch, and be reported as
// a null constant.
binder_exception_t interface_failure_code_ok(aidl::example::ILight* light) {
  int off = 0;
  ndk::ScopedAStatus status = light->setColor(off);
  if (!status.isOk()) {
    return status.getExceptionCode();
  }
  return EX_NONE;
}

binder_exception_t implementation_failure_code_ok(
    aidl::example::LightService* service) {
  int off = 0;
  ndk::ScopedAStatus status = service->setColor(off);
  if (!status.isOk()) {
    return status.getExceptionCode();
  }
  return EX_NONE;
}

// TRUE-POSITIVE CONTROL: a status that is null really does pass null.
binder_exception_t null_status_failure_code_bad() {
  ndk::ScopedAStatus status(nullptr);
  if (!status.isOk()) {
    return status.getExceptionCode();
  }
  return EX_NONE;
}

// Whether the call succeeded stays unknown: both outcomes remain possible.
void interface_status_may_be_ok_bad(aidl::example::ILight* light) {
  ndk::ScopedAStatus status = light->setColor(1);
  if (status.isOk()) {
    int* p = nullptr;
    *p = 1;
  }
}

void interface_status_may_be_not_ok_bad(aidl::example::ILight* light) {
  ndk::ScopedAStatus status = light->setColor(1);
  if (!status.isOk()) {
    int* p = nullptr;
    *p = 1;
  }
}

// The call may still write its out-parameters.
void interface_out_parameter_written_bad(aidl::example::ILight* light) {
  int color = 0;
  ndk::ScopedAStatus status = light->getColor(&color);
  if (color != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// A method with a body is analysed as it is: this implementation hands back a
// null status. Constructing it calls the stub's constructor, so the file knows
// the stub class, while the stub's base template stays only a name.
class NullLight : public aidl::example::BnLight {
 public:
  ndk::ScopedAStatus setColor(int color) override {
    return ndk::ScopedAStatus();
  }
  ndk::ScopedAStatus getColor(int* _aidl_return) override {
    return ndk::ScopedAStatus::ok();
  }
};

binder_exception_t defined_method_null_status_bad() {
  NullLight light;
  ndk::ScopedAStatus status = light.setColor(1);
  if (!status.isOk()) {
    return status.getExceptionCode();
  }
  return EX_NONE;
}

// A class that is not an NDK interface keeps an unknown status.
class OpaqueService {
 public:
  virtual ndk::ScopedAStatus setColor(int color) = 0;
};

binder_exception_t non_interface_status_may_be_null_bad(OpaqueService* service) {
  int off = 0;
  ndk::ScopedAStatus status = service->setColor(off);
  if (!status.isOk()) {
    return status.getExceptionCode();
  }
  return EX_NONE;
}

} // namespace binder_ndk_status

// A generated NDK AIDL proxy method has no body in the client's translation unit, and the binder
// library never returns a null status from a call to it: a call to a body-less method of an
// ndk::ICInterface returning ScopedAStatus yields a fresh non-null status, so reading the
// exception code on the branch where isOk() is false does not pass null to the _Nonnull
// parameter. The _bad control, an explicitly null status, stays reported.

namespace binder_ndk_status {

struct LightState {
  int color;
  int mode;
};

class ILightsLike : public ndk::ICInterface {
 public:
  virtual ndk::ScopedAStatus setLight(int id, const LightState& state) = 0;
};

// The pruned status is not the 0 stored in state.color.
binder_exception_t aidl_call_exception_code_ok(ILightsLike* lights) {
  LightState state;
  state.color = 0;
  state.mode = 1;
  ndk::ScopedAStatus status = lights->setLight(1, state);
  if (!status.isOk()) {
    return status.getExceptionCode();
  }
  return EX_NONE;
}

binder_exception_t explicit_null_status_exception_code_bad() {
  ndk::ScopedAStatus status(nullptr);
  return status.getExceptionCode();
}

} // namespace binder_ndk_status
