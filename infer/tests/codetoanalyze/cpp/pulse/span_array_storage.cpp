/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>
#include <cstddef>
#include <cstdint>
#include <exception>

// A span over a control's data; a null pointer with no elements is valid.
namespace span_array_storage {

template <class T>
class Span {
 public:
  Span(T* ptr, std::size_t count) noexcept : data_(ptr), size_(count) {
    if (!(ptr || count == 0)) {
      std::terminate();
    }
  }
  T* data() const noexcept { return data_; }
  std::size_t size() const noexcept { return size_; }

 private:
  T* data_;
  std::size_t size_;
};

struct Layout {
  int element_size;
};

// only bind() makes a control dirty, and a bound control's span has 1 element
class Control {
 public:
  void bind(std::int32_t& data, const Layout& layout) noexcept {
    data_ = &data;
    layout_ = &layout;
    flags_ |= 1u;
  }
  bool is_dirty() const noexcept { return (flags_ & 1u) != 0; }
  std::size_t size() const noexcept { return layout_ == nullptr ? 0 : 1; }
  Span<std::int32_t> get_span(std::size_t index = 0) const noexcept {
    return Span<std::int32_t>(&data_[index], size() - index);
  }

 private:
  std::uint32_t flags_{0};
  std::int32_t* data_{nullptr};
  const Layout* layout_{nullptr};
};

template <std::size_t N>
struct UnionStorage {
  UnionStorage() noexcept : controls_() {}
  Control& operator[](std::size_t i) noexcept { return controls_[i]; }
  union {
    std::array<Control, N> controls_;
  };
};

// control 1 is bound to the component's own value for the component's lifetime
class Component {
 public:
  Component() noexcept { params_[1].bind(value_, layout_); }
  Component(const Component&) = delete;
  Component& operator=(const Component&) = delete;

  // manifest: the conditions on the unknown std::array element are dropped
  int FP_read_span_via_array_wrapper_ok() {
    if (params_[1].is_dirty()) {
      auto const src = params_[1].get_span().data();
      return src[0];
    }
    return 0;
  }

 private:
  std::int32_t value_{0};
  Layout layout_{4};
  UnionStorage<4> params_;
};

int read_unbound_control_bad() {
  Control control;
  auto const src = control.get_span().data();
  return src[0];
}

} // namespace span_array_storage
