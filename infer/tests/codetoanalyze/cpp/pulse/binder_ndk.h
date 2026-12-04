/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// The NDK binder API that binder_ndk_status.cpp uses, a generated AIDL
// interface with its stub, and an implementation defined in another file. They
// are in a header, not in that file, as in a real build: the frontend
// translates the methods a file calls from a header, and a base class that no
// translated code uses is only a name in the type environment.

#include <utility>

// The status object the NDK binder API hands out. The AStatus_* functions live
// in a shared library, so only these declarations are ever visible and every
// status a factory returns would otherwise be an unconstrained pointer, leaving
// both sides of a status check feasible.
extern "C" {
struct AStatus;
typedef struct AStatus AStatus;

enum {
  STATUS_OK = 0,
  STATUS_DEAD_OBJECT = -32,
};
typedef int binder_status_t;

enum {
  EX_NONE = 0,
  EX_SECURITY = -1,
  EX_ILLEGAL_STATE = -5,
  EX_SERVICE_SPECIFIC = -8,
  EX_TRANSACTION_FAILED = -129,
};
typedef int binder_exception_t;

AStatus* AStatus_newOk();
AStatus* AStatus_fromExceptionCode(binder_exception_t exception);
AStatus* AStatus_fromExceptionCodeWithMessage(binder_exception_t exception,
                                              const char* message);
AStatus* AStatus_fromServiceSpecificError(int serviceSpecific);
AStatus* AStatus_fromStatus(binder_status_t status);
bool AStatus_isOk(const AStatus* status);
binder_exception_t AStatus_getExceptionCode(const AStatus* _Nonnull status);
int AStatus_getServiceSpecificError(const AStatus* status);
binder_status_t AStatus_getStatus(const AStatus* status);
void AStatus_delete(AStatus* status);
}

// The owning wrapper callers actually use. Its bodies are inline in the real
// header too, so modelling the C functions is enough to make it precise. As
// there, the pointer it owns is declared in a base class template.
namespace ndk {
namespace impl {
template <typename T>
class ScopedAResource {
 public:
  explicit ScopedAResource(T a) : mT(a) {}
  T get() const { return mT; }

 protected:
  T mT;
};
} // namespace impl

class ScopedAStatus : public impl::ScopedAResource<AStatus*> {
 public:
  explicit ScopedAStatus(AStatus* a = nullptr) : ScopedAResource(a) {}
  ~ScopedAStatus() {
    if (mT != nullptr) AStatus_delete(mT);
  }
  ScopedAStatus(ScopedAStatus&& other) noexcept : ScopedAResource(other.mT) {
    other.mT = nullptr;
  }
  ScopedAStatus(const ScopedAStatus&) = delete;

  bool isOk() const { return get() != nullptr && AStatus_isOk(get()); }
  binder_exception_t getExceptionCode() const {
    return AStatus_getExceptionCode(get());
  }
  int getServiceSpecificError() const {
    return AStatus_getServiceSpecificError(get());
  }
  binder_status_t getStatus() const { return AStatus_getStatus(get()); }

  static ScopedAStatus ok() { return ScopedAStatus(AStatus_newOk()); }
  static ScopedAStatus fromExceptionCode(binder_exception_t exception) {
    return ScopedAStatus(AStatus_fromExceptionCode(exception));
  }
  static ScopedAStatus fromServiceSpecificError(int serviceSpecific) {
    return ScopedAStatus(AStatus_fromServiceSpecificError(serviceSpecific));
  }
  static ScopedAStatus fromStatus(binder_status_t status) {
    return ScopedAStatus(AStatus_fromStatus(status));
  }
};
} // namespace ndk

namespace ndk {
// The bases of every generated NDK AIDL interface and of the classes that
// implement one. BnCInterface overrides methods of ICInterface, so whatever
// INTERFACE it is given derives from ICInterface.
class ICInterface {
 public:
  virtual ~ICInterface() {}
  virtual bool isRemote() = 0;
};

template <typename INTERFACE>
class BnCInterface : public INTERFACE {
 public:
  bool isRemote() override { return false; }
};
} // namespace ndk

// A generated NDK AIDL interface: its methods are pure virtual and return the
// status by value. Every status they hand back is built by a factory, so it is
// never null.
namespace aidl {
namespace example {
class ILight : public ndk::ICInterface {
 public:
  virtual ndk::ScopedAStatus setColor(int color) = 0;
  virtual ndk::ScopedAStatus getColor(int* _aidl_return) = 0;
};

// The generated stub: its constructor and destructor are defined in the
// generated source file.
class BnLight : public ndk::BnCInterface<ILight> {
 public:
  BnLight();
  virtual ~BnLight();
};

// An implementation defined in another translation unit.
class LightService : public BnLight {
 public:
  ndk::ScopedAStatus setColor(int color) override;
  ndk::ScopedAStatus getColor(int* _aidl_return) override;
};
} // namespace example
} // namespace aidl
