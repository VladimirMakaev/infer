/* names a closure's type in an exported signature, so that its record is in types */
template <class F>
int layout_size(const F& f) {
  return static_cast<int>(sizeof(f));
}

/* one lambda, two closure types under one record id (section 5.3): x is an int in one and a
   pointer in the other, so the record is opaque */
template <class T>
auto make_holder(T x) {
  return [x] { return sizeof(x); };
}

int holder_of_int() {
  auto f = make_holder(1);
  return layout_size(f) + static_cast<int>(f());
}

int holder_of_pointer() {
  auto f = make_holder(static_cast<int*>(nullptr));
  return layout_size(f) + static_cast<int>(f());
}

/* two closure types under one record id that capture the same: still opaque, as is every lambda
   in a template instantiated more than once */
template <class T>
int fixed_capture(T t) {
  int k = 3;
  auto f = [k] { return k; };
  return f() + layout_size(f) + static_cast<int>(sizeof(t));
}

int fixed_capture_of_int() { return fixed_capture(1); }

int fixed_capture_of_double() { return fixed_capture(2.0); }

/* a generic lambda: opaque, called at two types or not */
int generic_calls(int w0) {
  int w = w0;
  int i = 2;
  auto f = [&w, i](auto x) { return w + i + x; };
  return static_cast<int>(f(1) + f(2.0)) + layout_size(f);
}

/* a pack capture: three captures named args, so the record is opaque */
template <class... A>
int pack_capture(A... args) {
  auto f = [args...] { return sizeof...(args); };
  return static_cast<int>(f()) + layout_size(f);
}

int pack_of_three() { return pack_capture(static_cast<short>(1), 2L, 3.0); }
