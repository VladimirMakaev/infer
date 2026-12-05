/* a throw: Pulse ends the execution there, so the export has an exit disjunct for non-digits */
int digit(char c) {
  if (c < '0' || c > '9') throw 1;
  return c - '0';
}
