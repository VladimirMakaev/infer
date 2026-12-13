/* a compile-time recursion: the summary of each level keeps the counter that callers see, not the
   intermediate values of the levels below */
struct Counter {
  int count;
};

template <int I>
void count_set(const int (&fields)[3], Counter* counter) {
  if (fields[I] != 0) {
    counter->count += 1;
  }
  if constexpr (I + 1 < 3) {
    count_set<I + 1>(fields, counter);
  }
}

void count_all(const int (&fields)[3], Counter* counter) { count_set<0>(fields, counter); }
