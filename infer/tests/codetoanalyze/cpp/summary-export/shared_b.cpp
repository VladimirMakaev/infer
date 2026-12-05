#include "shared.h"

class Counter {
 public:
  int value;
};

int peek(Counter* c) { return c->value; }
