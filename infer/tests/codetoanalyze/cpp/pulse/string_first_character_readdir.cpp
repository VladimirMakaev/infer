/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A reduced report: a branch on the first character of one string argument
// hid the null dereference of an unchecked opendir() result. Declares what it
// needs from <dirent.h> and <string> instead of including them.
typedef struct __dirstream DIR;
struct dirent;
extern "C" DIR* opendir(const char* name);
extern "C" struct dirent* readdir(DIR* dirp) __attribute__((nonnull(1)));
extern "C" int closedir(DIR* dirp);

namespace std {
template <class C>
struct char_traits {};
template <class C>
struct allocator {};
template <class C, class T = char_traits<C>, class A = allocator<C>>
class basic_string {
 public:
  C* p_;
  unsigned long n_;
  const C* c_str() const { return p_; }
  unsigned long size() const { return n_; }
  const C& operator[](unsigned long i) const { return p_[i]; }
};
typedef basic_string<char> string;
} // namespace std

namespace string_first_character_readdir {

int first_char_branch_then_readdir_bad(const std::string& folder,
                                       const std::string& ext) {
  if (ext[0] != '.') {
  }
  DIR* dir = opendir(folder.c_str());
  int n = 0;
  while (readdir(dir) != nullptr) {
    n++;
  }
  closedir(dir);
  return n;
}

int no_branch_then_readdir_bad(const std::string& folder) {
  DIR* dir = opendir(folder.c_str());
  int n = 0;
  while (readdir(dir) != nullptr) {
    n++;
  }
  closedir(dir);
  return n;
}

int size_branch_then_readdir_bad(const std::string& folder,
                                 const std::string& ext) {
  if (ext.size() != 3) {
  }
  DIR* dir = opendir(folder.c_str());
  int n = 0;
  while (readdir(dir) != nullptr) {
    n++;
  }
  closedir(dir);
  return n;
}

int first_char_branch_then_checked_readdir_ok(const std::string& folder,
                                              const std::string& ext) {
  if (ext[0] != '.') {
  }
  DIR* dir = opendir(folder.c_str());
  if (dir == nullptr) {
    return -1;
  }
  int n = 0;
  while (readdir(dir) != nullptr) {
    n++;
  }
  closedir(dir);
  return n;
}

} // namespace string_first_character_readdir
