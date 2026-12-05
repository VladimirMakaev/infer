/* a lambda: its closure class has no C++ name (section 5.3) */
int apply_twice(int x) {
  auto twice = [](int y) { return 2 * y; };
  return twice(x);
}
