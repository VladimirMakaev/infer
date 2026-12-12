/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>

// The null case of a `_Nullable` return can be found equal to a null the path already holds, here
// the empty owner a getter returned. The dereference must still be reported once, under the name
// of the call, on every path.
namespace nullable_return_merged_zero {

struct Buffer {
  int size;
};

struct Sink {
  std::shared_ptr<const Buffer> buffer_;
};

struct Node {
  virtual ~Node() = default;
  virtual Sink* _Nullable sink() = 0;
};

// no bodies
int pick(Sink* s, int n);
void take(Sink* _Nonnull s);

struct SinkAndSize {
  Sink* sink;
  int size;
};

class Holder {
 public:
  std::shared_ptr<const Buffer> buffer() const {
    if (auto* s = node_->sink()) {
      return s->buffer_;
    }
    return nullptr;
  }

  // one report, naming `this->node_.sink()`, also on the paths where `tmp` is empty
  void swap_buffers_bad() {
    auto tmp = buffer();
    node_->sink()->buffer_ = next_;
    next_ = std::const_pointer_cast<Buffer>(tmp);
  }

  void assign_buffer_bad() { node_->sink()->buffer_ = next_; }

  // one report, naming `this->node_.sink()`, for the null passed where non-null is expected
  void pass_sink_bad() {
    auto tmp = buffer();
    take(node_->sink());
    next_ = std::const_pointer_cast<Buffer>(tmp);
  }

  void swap_buffers_checked_ok() {
    auto tmp = buffer();
    if (auto* s = node_->sink()) {
      s->buffer_ = next_;
    }
    next_ = std::const_pointer_cast<Buffer>(tmp);
  }

  // a null of its own, dereferenced on its own line, keeps its own report
  int buffer_size_bad() {
    auto tmp = buffer();
    return tmp->size;
  }

  // the call's name is kept only while its result is in use: the getter's null dereferenced after
  // the check is not described as `this->node_.sink()`
  int buffer_size_after_checked_sink_bad() {
    auto tmp = buffer();
    if (node_->sink() == nullptr) {
      return buffer()->size;
    }
    return 0;
  }

  // only a read of the call's own result is described as `this->node_.sink()`: the getter's null
  // dereferenced in the same statement keeps its own description
  int buffer_size_next_to_sink_bad() { return pick(node_->sink(), buffer()->size); }

  int buffer_size_with_sink_in_aggregate_bad() {
    SinkAndSize both{node_->sink(), buffer()->size};
    return both.size;
  }

 private:
  std::shared_ptr<Node> node_;
  std::shared_ptr<Buffer> next_;
};

} // namespace nullable_return_merged_zero
