/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <optional>
#include <string>
#include <tuple>
#include <utility>
#include <vector>

// Copies of classes whose members are references and scalars.
//
// Constructing such an object, by copy or by move, binds each reference member to
// the same referent: the move copies an address and steals nothing, and suggesting
// std::move cannot make the copy cheaper. Such a class is rarely trivially
// copyable, so the other cheap-copy tests miss it: the implicit copy assignment of
// a class with a reference member is deleted, and an assignable iterator or view
// therefore writes its own. A copy assignment cannot rebind a reference and may
// assign through it, and an optional's converting constructor may read through it,
// so both are still reported.
//
// The controls hold a reference too, next to a member that does own something.

namespace reference_member_copy {

template <typename T>
struct Slots {
  T items[16];
};

// An index-based iterator: a reference to the storage and a position, in a base
// class the way a forward iterator shares one with its reverse twin.
template <typename T>
class SlotIteratorBase {
 public:
  SlotIteratorBase(const SlotIteratorBase&) = default;
  SlotIteratorBase& operator=(const SlotIteratorBase& rhs) {
    index_ = rhs.index_;
    return *this;
  }
  SlotIteratorBase(SlotIteratorBase&&) = default;
  ~SlotIteratorBase() = default;

  T& operator*() const { return slots_.items[index_]; }

 protected:
  SlotIteratorBase(Slots<T>& slots, unsigned index)
      : slots_(slots), index_(index) {}

  Slots<T>& slots_;
  unsigned index_;
};

template <typename T>
class SlotIterator : public SlotIteratorBase<T> {
 public:
  SlotIterator(Slots<T>& slots, unsigned index)
      : SlotIteratorBase<T>(slots, index) {}

  SlotIterator& operator++() {
    ++this->index_;
    return *this;
  }
};

template <typename T>
class SlotList {
 public:
  using iterator = SlotIterator<T>;

  iterator begin() { return iterator(slots_, 0); }
  void erase(iterator it);

 private:
  Slots<T> slots_;
};

// The by-value iterator is handed to a callee that takes it by value, as its last
// use. Infer suggested std::move, which copies the same two members.
void erase_next_ok(SlotList<int>& list, SlotIterator<int> it) {
  ++it;
  list.erase(it);
}

void erase_first_ok(SlotList<int>& list) {
  SlotIterator<int> it = list.begin();
  list.erase(it);
}

class CopiedIteratorToField_Ok {
  SlotIterator<int> it_;

 public:
  explicit CopiedIteratorToField_Ok(SlotIterator<int> it) : it_(it) {}
};

// A class whose fields are classes holding a reference owns nothing either.
struct SlotRange {
  SlotIterator<int> first;
  SlotIterator<int> last;
};

void consume_range(SlotRange range);

void forward_range_ok(SlotList<int>& list) {
  SlotRange range{list.begin(), list.begin()};
  consume_range(range);
}

// An expensive container copied into an intermediate: the control every iterator
// case above is measured against.
std::vector<int> make_values();
void consume_values(std::vector<int> values);

void forward_container_bad() {
  std::vector<int> values = make_values();
  consume_values(values);
}

// The same iterator carrying an owned buffer: the copy duplicates the buffer,
// which a move would steal.
class BufferedIterator {
 public:
  BufferedIterator(Slots<int>& slots, unsigned index)
      : slots_(slots), index_(index) {}
  BufferedIterator(const BufferedIterator&) = default;
  BufferedIterator& operator=(const BufferedIterator& rhs) {
    index_ = rhs.index_;
    buffer_ = rhs.buffer_;
    return *this;
  }
  BufferedIterator(BufferedIterator&&) = default;

 private:
  Slots<int>& slots_;
  unsigned index_;
  std::vector<int> buffer_;
};

BufferedIterator make_buffered(Slots<int>& slots);
void consume_buffered(BufferedIterator it);

void forward_buffered_bad(Slots<int>& slots) {
  BufferedIterator it = make_buffered(slots);
  consume_buffered(it);
}

// A raw pointer, unlike a reference, can own what it points to: here the copy
// allocates and the move takes the allocation over.
class CloningIterator {
 public:
  CloningIterator(Slots<int>& slots, int* scratch)
      : slots_(slots), scratch_(scratch) {}
  CloningIterator(const CloningIterator& other)
      : slots_(other.slots_), scratch_(new int(*other.scratch_)) {}
  CloningIterator(CloningIterator&& other)
      : slots_(other.slots_), scratch_(other.scratch_) {
    other.scratch_ = nullptr;
  }
  CloningIterator& operator=(const CloningIterator& other);
  ~CloningIterator() { delete scratch_; }

 private:
  Slots<int>& slots_;
  int* scratch_;
};

CloningIterator make_cloning(Slots<int>& slots);
void consume_cloning(CloningIterator it);

void forward_cloning_bad(Slots<int>& slots) {
  CloningIterator it = make_cloning(slots);
  consume_cloning(it);
}

// A copy assignment cannot rebind a reference: this proxy assigns through it, so
// the copy assignment copies the string and the move assignment moves it.
class StringSlot {
 public:
  explicit StringSlot(std::string& s) : s_(s) {}
  StringSlot(const StringSlot&) = default;
  StringSlot(StringSlot&&) = default;
  StringSlot& operator=(const StringSlot& other) {
    s_ = other.s_;
    return *this;
  }
  StringSlot& operator=(StringSlot&& other) {
    s_ = std::move(other.s_);
    return *this;
  }

 private:
  std::string& s_;
};

void assign_through_reference_bad(std::string& a, std::string& b) {
  StringSlot target(a);
  StringSlot source(b);
  target = source;
}

class AssignedThroughReferenceField_Bad {
  StringSlot slot_;

 public:
  AssignedThroughReferenceField_Bad(std::string& s, StringSlot other) : slot_(s) {
    slot_ = other;
  }
};

// The iterator's copy assignment copies only the index, so a move could not do
// better either. Telling it from the proxy above needs the body of operator=.
void FP_assign_iterator_ok(SlotList<int>& list) {
  SlotIterator<int> source = list.begin();
  SlotIterator<int> target = list.begin();
  target = source;
}

#if __cplusplus >= 201703L
// An optional's converting constructor reads through the reference: building the
// owning tuple from a tuple of an rvalue reference copies the vector, where
// std::move(refs) would move it.
void take_optional_values(std::optional<std::tuple<std::vector<int>>> values);

void forward_tuple_of_reference_to_optional_bad(std::vector<int>& v) {
  auto refs = std::forward_as_tuple(std::move(v));
  take_optional_values(refs);
}

// Constructed from the iterator itself, the optional only binds the reference, but
// optional constructions keep the check because of the conversion above.
void FP_optional_of_iterator_ok(SlotList<int>& list) {
  SlotIterator<int> it = list.begin();
  std::optional<SlotIterator<int>> pos(it);
}
#endif

} // namespace reference_member_copy
