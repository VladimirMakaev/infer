#define CAPTURE_TYPE int*
#define VALUE right
#define PARAMS (auto)
#define BOUND 2
#include "lambda_unit.h"

int local_of_pointer(CAPTURE_TYPE x) {
  auto f = make_local(x);
  return local_size(f) + static_cast<int>(f());
}

int others_of_b() {
  return local_size(make_named()) + local_size(make_mixed()) + local_size(make_array()) +
         local_size(make_counter(2));
}
