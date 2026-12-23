/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Declares std::unordered_map and std::unordered_multimap the way libstdc++
// does, so that only the models give them a meaning. Do not include C++
// standard headers.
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
  typedef pair<const _Key, _Tp> value_type;
  typedef __detail::_Node_iterator<value_type, false, false> iterator;
  unordered_map();
  ~unordered_map();
  template <typename... _Args>
  pair<iterator, bool> emplace(_Args&&... __args);
  template <typename... _Args>
  pair<iterator, bool> try_emplace(const _Key& __k, _Args&&... __args);
  pair<iterator, bool> insert(const value_type& __x);
  template <typename _Obj>
  pair<iterator, bool> insert_or_assign(const _Key& __k, _Obj&& __obj);
  void* _M_h;
};

template <typename _Key, typename _Tp>
struct unordered_multimap {
  typedef pair<const _Key, _Tp> value_type;
  typedef __detail::_Node_iterator<value_type, false, false> iterator;
  unordered_multimap();
  ~unordered_multimap();
  template <typename... _Args>
  iterator emplace(_Args&&... __args);
  void* _M_h;
};

} // namespace std

// A reference returns its payload only while its proxy is ready. The callers
// insert a copy of a reference into a map and use the copy through the
// iterator the insertion returns.
namespace map_emplace_result {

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

// the map is empty, so the iterator names the copy just inserted
int emplace_result_after_check_ok() {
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

int try_emplace_result_ok() {
  Payload data{42};
  Proxy proxy{true, &data};
  Ref ref{&proxy};
  std::unordered_map<int, Ref> map;
  auto inserted = map.try_emplace(1, ref);
  return inserted.first->second.get()->size;
}

int insert_result_ok() {
  Payload data{42};
  Proxy proxy{true, &data};
  std::unordered_map<int, Ref>::value_type entry{1, Ref{&proxy}};
  std::unordered_map<int, Ref> map;
  auto inserted = map.insert(entry);
  return inserted.first->second.get()->size;
}

// the map may hold the key already, and then emplace() returns false
int emplace_result_checked_inserted_ok(std::unordered_map<int, Ref>& map) {
  Payload data{42};
  Proxy proxy{true, &data};
  Ref ref{&proxy};
  auto inserted = map.emplace(1, ref);
  if (!inserted.second) {
    return 0;
  }
  return inserted.first->second.get()->size;
}

// emplace() does not overwrite the element it finds, so the value passed says
// nothing about it
int emplace_found_keeps_old_value_latent(std::unordered_map<int, Ref>& map) {
  auto inserted = map.emplace(1, Ref{nullptr});
  if (inserted.second) {
    return 0;
  }
  return inserted.first->second.get()->size;
}

// insert_or_assign() stores the value either way
int insert_or_assign_result_ok(std::unordered_map<int, Ref>& map) {
  Payload data{42};
  Proxy proxy{true, &data};
  Ref ref{&proxy};
  auto assigned = map.insert_or_assign(1, ref);
  return assigned.first->second.get()->size;
}

int insert_or_assign_null_bad(std::unordered_map<int, Ref>& map) {
  auto assigned = map.insert_or_assign(1, Ref{nullptr});
  return assigned.first->second.get()->size;
}

// a multimap always inserts
int multimap_emplace_result_ok(std::unordered_multimap<int, Ref>& map) {
  Payload data{42};
  Proxy proxy{true, &data};
  Ref ref{&proxy};
  auto it = map.emplace(1, ref);
  return it->second.get()->size;
}

// the copy has fields of its own: changing the original afterwards does not
// change the copy, and changing the copy does not change the original
int emplace_result_source_reset_ok() {
  Payload data{42};
  Proxy proxy{true, &data};
  Ref ref{&proxy};
  std::unordered_map<int, Ref> map;
  auto inserted = map.emplace(1, ref);
  ref.proxy = nullptr;
  return inserted.first->second.get()->size;
}

int emplace_result_copy_reset_ok() {
  Payload data{42};
  Proxy proxy{true, &data};
  Ref ref{&proxy};
  std::unordered_map<int, Ref> map;
  auto inserted = map.emplace(1, ref);
  inserted.first->second.proxy = nullptr;
  return ref.get()->size;
}

// the copy has no proxy
int emplace_result_null_ref_bad() {
  std::unordered_map<int, Ref> map;
  auto inserted = map.emplace(1, Ref{nullptr});
  return inserted.first->second.get()->size;
}

// the copy shares the proxy, so clearing the readiness after the insertion
// makes the getter return null
int emplace_result_readiness_cleared_bad() {
  Payload data{42};
  Proxy proxy{true, &data};
  Ref ref{&proxy};
  std::unordered_map<int, Ref> map;
  auto inserted = map.emplace(1, ref);
  proxy.ready = false;
  return inserted.first->second.get()->size;
}

int emplace_result_pointer_ok() {
  int value = 42;
  std::unordered_map<int, int*> map;
  auto inserted = map.emplace(1, &value);
  return *inserted.first->second;
}

int emplace_result_null_pointer_bad() {
  int* pointer = nullptr;
  std::unordered_map<int, int*> map;
  auto inserted = map.emplace(1, pointer);
  return *inserted.first->second;
}

// FP: keys are not tracked, so the map may hold key 2 already, with any value
int FP_emplace_result_second_key_ok() {
  Payload data{42};
  Proxy proxy{true, &data};
  Ref ref{&proxy};
  std::unordered_map<int, Ref> map;
  map.emplace(1, ref);
  auto inserted = map.emplace(2, ref);
  return inserted.first->second.get()->size;
}

// a reference whose copy constructor is user-written
struct Handle {
  Proxy* proxy;
  explicit Handle(Proxy* proxy) : proxy(proxy) {}
  Handle(const Handle& other) : proxy(other.proxy) {}
  Payload* get() const { return proxy && proxy->ready ? proxy->data : nullptr; }
};

// FP: the model does not run the copy constructor, so the copy is unknown
int FP_emplace_result_user_copy_ok() {
  Payload data{42};
  Proxy proxy{true, &data};
  Handle handle{&proxy};
  std::unordered_map<int, Handle> map;
  auto inserted = map.emplace(1, handle);
  return inserted.first->second.get()->size;
}

} // namespace map_emplace_result
