#include <string>

/* the size of a string is a value no static type reaches, and 2 * size = n does not make it an
   integer: it is written rational (section 12.4) */
int size_twice(const std::string& s, int n) {
  if (2 * s.size() == n) {
    return 1;
  }
  return 0;
}
