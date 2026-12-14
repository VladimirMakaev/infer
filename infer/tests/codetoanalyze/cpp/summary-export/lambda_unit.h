/* included by two units that define the macros differently. A lambda in a header is opaque
   (section 5.3): each lambda in a static function below has a closure type of its own in each
   unit under one record id, q an int or a pointer, the capture named left or right, a plain or a
   generic call operator, an array of one or two elements */
static auto make_local(CAPTURE_TYPE q) {
  return [q] { return sizeof(q); };
}

static auto make_named() {
  int VALUE = 3;
  return [VALUE] { return VALUE; };
}

static auto make_mixed() {
  CAPTURE_TYPE value{};
  return [value] PARAMS { return sizeof(value); };
}

static auto make_array() {
  int value[BOUND]{};
  return [value] { return sizeof(value); };
}

/* an inline function has one closure type in every unit, yet the export cannot tell it from the
   static ones above: also opaque */
inline auto make_counter(int start) {
  return [start] { return start + 1; };
}

template <class F>
static int local_size(const F& f) {
  return static_cast<int>(sizeof(f));
}
