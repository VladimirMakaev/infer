#define CAPTURE_TYPE int
#define VALUE left
#define PARAMS ()
#define BOUND 1
#include "lambda_unit.h"

int local_of_int(CAPTURE_TYPE x) {
  auto f = make_local(x);
  return local_size(f) + static_cast<int>(f());
}

int others_of_a() {
  return local_size(make_named()) + local_size(make_mixed()) + local_size(make_array()) +
         local_size(make_counter(1));
}
