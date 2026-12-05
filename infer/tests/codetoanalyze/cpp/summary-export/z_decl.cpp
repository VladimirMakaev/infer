#include "shared.h"

/* a unit that only declares Counter and sorts after the unit defining it (section 5.3) */
int backward(Counter* c) { return c == nullptr; }
