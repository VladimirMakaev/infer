/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Declares std::unordered_map the way libstdc++ does, so that only the models
// give it a meaning. Do not include C++ standard headers.
namespace std {

template <typename _T1, typename _T2>
struct pair {
  _T1 first;
  _T2 second;
};

namespace __detail {

template <typename _Value, bool _Cache_hash_code>
struct _Node_iterator_base {
  friend bool operator==(const _Node_iterator_base& __x,
                         const _Node_iterator_base& __y);
  friend bool operator!=(const _Node_iterator_base& __x,
                         const _Node_iterator_base& __y);
  void* _M_cur;
};

template <typename _Value, bool __constant_iterators, bool __cache>
struct _Node_iterator : _Node_iterator_base<_Value, __cache> {
  _Node_iterator& operator++();
  _Value& operator*() const;
  _Value* operator->() const;
};

} // namespace __detail

template <typename _Key, typename _Tp>
struct unordered_map {
  typedef __detail::_Node_iterator<pair<const _Key, _Tp>, false, false>
      iterator;
  unordered_map();
  ~unordered_map();
  iterator begin();
  iterator end();
  iterator find(const _Key& __x);
  template <typename... _Args>
  pair<iterator, bool> emplace(_Args&&... __args);
  _Tp& operator[](const _Key& __k);
  _Tp& operator[](_Key&& __k);
  _Tp& at(const _Key& __k);
  void* _M_h;
};

} // namespace std

// A reference returns its payload only while its proxy is ready. The callers
// check a reference, store a copy of it in a map and look the copy up again.
namespace map_stored_value {

struct Payload {
  int size;
};

struct Proxy {
  bool ready;
  Payload* data;
};

struct Ref {
  Proxy* proxy;
  Payload* get() const { return proxy && proxy->ready ? proxy->data : nullptr; }
};

// FP: at() returns an element unrelated to the copy just emplaced under the
// same key, so the null branch of the getter is reported on it
int FP_at_after_checked_emplace_ok() {
  Payload data{42};
  Proxy proxy{true, &data};
  Ref ref{&proxy};
  std::unordered_map<int, Ref> map;
  if (ref.get() == nullptr) {
    return 0;
  }
  map.emplace(1, ref);
  return map.at(1).get()->size;
}

// FP: the same through find() and the end() check
int FP_find_after_checked_emplace_ok() {
  Payload data{42};
  Proxy proxy{true, &data};
  Ref ref{&proxy};
  std::unordered_map<int, Ref> map;
  if (ref.get() == nullptr) {
    return 0;
  }
  map.emplace(1, ref);
  auto it = map.find(1);
  if (it == map.end()) {
    return 0;
  }
  return it->second.get()->size;
}

// FP: no second lookup: the iterator emplace() returns does not name the copy
// either, because the insertion does not store it as the mapped value
int FP_emplace_result_after_check_ok() {
  Payload data{42};
  Proxy proxy{true, &data};
  Ref ref{&proxy};
  std::unordered_map<int, Ref> map;
  if (ref.get() == nullptr) {
    return 0;
  }
  auto inserted = map.emplace(1, ref);
  return inserted.first->second.get()->size;
}

// FP: no insertion model: the copy is stored through the reference the first
// operator[] returns, and the second operator[] returns another element
int FP_index_after_checked_store_ok() {
  Payload data{42};
  Proxy proxy{true, &data};
  Ref ref{&proxy};
  std::unordered_map<int, Ref> map;
  if (ref.get() == nullptr) {
    return 0;
  }
  map[1] = ref;
  return map[1].get()->size;
}

// the insertion and the lookup are in two methods
struct Stream {
  std::unordered_map<int, Ref> entries;

  void add(int id, Ref ref) {
    if (ref.get() != nullptr) {
      entries.emplace(id, ref);
    }
  }

  int start(int id) {
    auto it = entries.find(id);
    if (it == entries.end()) {
      return 0;
    }
    return it->second.get()->size;
  }
};

// FP: the same across the two methods
int FP_stream_ready_ok() {
  Payload data{42};
  Proxy proxy{true, &data};
  Stream stream;
  stream.add(1, Ref{&proxy});
  return stream.start(1);
}

// the stored copy shares the proxy, so clearing the readiness after the
// insertion makes the getter return null
int stream_readiness_cleared_bad() {
  Payload data{42};
  Proxy proxy{true, &data};
  Stream stream;
  stream.add(1, Ref{&proxy});
  proxy.ready = false;
  return stream.start(1);
}

int readiness_cleared_bad() {
  Payload data{42};
  Proxy proxy{true, &data};
  Ref ref{&proxy};
  std::unordered_map<int, Ref> map;
  if (ref.get() == nullptr) {
    return 0;
  }
  map.emplace(1, ref);
  proxy.ready = false;
  return map.at(1).get()->size;
}

// the stored copy has no proxy
int stored_null_ref_bad() {
  std::unordered_map<int, Ref> map;
  map.emplace(1, Ref{nullptr});
  return map.at(1).get()->size;
}

// operator[] of another key inserts a value-initialized reference
int index_other_key_bad() {
  Payload data{42};
  Proxy proxy{true, &data};
  Ref ref{&proxy};
  std::unordered_map<int, Ref> map;
  map[1] = ref;
  return map[2].get()->size;
}

int direct_null_bad() {
  Ref ref{nullptr};
  return ref.get()->size;
}

// the check is made through the reference one lookup returned
int checked_reference_ok(std::unordered_map<int, Ref>& map) {
  const Ref& stored = map.at(1);
  if (stored.get() == nullptr) {
    return 0;
  }
  return stored.get()->size;
}

// the copy is stored and read back through the reference one lookup returned
int store_through_reference_ok(Proxy* proxy) {
  std::unordered_map<int, Ref> map;
  Ref ref{proxy};
  Ref& slot = map[1];
  if (ref.get() == nullptr) {
    return 0;
  }
  slot = ref;
  return slot.get()->size;
}

int checked_without_map_ok(Proxy* proxy) {
  Ref ref{proxy};
  if (ref.get() == nullptr) {
    return 0;
  }
  return ref.get()->size;
}

} // namespace map_stored_value
