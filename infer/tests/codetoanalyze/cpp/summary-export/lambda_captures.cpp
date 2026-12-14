struct Point {
  int x;
  int y;
};

/* names the closure's type in an exported signature, so that its record is in types */
template <class F>
int closure_size(const F& f) {
  return static_cast<int>(sizeof(f));
}

class Accumulator {
 public:
  /* the closure's captures (section 5.3), in member order: this (by reference), base and p by
     copy, step by reference, and the init-capture scaled */
  int add(int step) {
    int base = 1;
    Point p{2, 3};
    auto f = [this, base, &step, p, scaled = step * 2]() {
      return count_ + base + step + p.x + scaled;
    };
    return f() + closure_size(f);
  }

 private:
  int count_ = 0;
};

/* aliases name the types they alias, and an array is captured with its length */
using Scalar = int;
typedef int AlsoScalar;

int alias_and_array() {
  Scalar s = 1;
  AlsoScalar t = 2;
  int arr[2] = {3, 4};
  auto f = [s, t, arr] { return s + t + arr[1]; };
  return f() + closure_size(f);
}
