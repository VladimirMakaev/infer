/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <map>
#include <string>
#include <vector>

namespace copy_into_field_from_borrowed {

struct Session {
  std::string id;
  int count;
};

struct Record {
  std::string id;
};

// The copied string belongs to an element of the caller's container, reached
// through a local reference, pointer, iterator or range-for element. Moving it
// into the field may change the caller's string, yet the copy is reported with
// move advice.
Record FP_from_reference_to_element_ok(std::vector<Session>& sessions) {
  if (sessions.empty()) {
    return Record{};
  }
  Session& s = sessions.front();
  return Record{s.id};
}

Record FP_from_pointer_to_element_ok(std::vector<Session>& sessions) {
  if (sessions.empty()) {
    return Record{};
  }
  Session* s = &sessions.front();
  return Record{s->id};
}

Record FP_from_iterator_ok(std::map<int, Session>& sessions) {
  auto it = sessions.find(1);
  if (it == sessions.end()) {
    return Record{};
  }
  return Record{it->second.id};
}

void FP_from_range_for_element_ok(std::vector<Session>& sessions,
                                  std::vector<Record>& records) {
  for (auto& s : sessions) {
    records.push_back(Record{s.id});
  }
}

// the same copy from a (non-const) reference parameter is not reported
Record from_reference_parameter_ok(Session& s) { return Record{s.id}; }

// a local that owns the string and is not used again can be moved from
Record from_owned_local_bad(int count) {
  Session s{"session", count};
  return Record{s.id};
}

} // namespace copy_into_field_from_borrowed
