/* overloads whose parameter types the frontend records alike (section 5.3): their formals are the
   same in the export, so only id and loc tell them apart (section 5.2) */
int read_tag(char32_t& c) { return c == U'x' ? 41 : 0; }

int read_tag(unsigned int& c) { return c == 1u ? 51 : 0; }

struct Tally {
  int n;
  Tally(char32_t& c);
  Tally(unsigned int& c);
};

Tally::Tally(char32_t& c) : n(c == U'x' ? 41 : 0) {}

Tally::Tally(unsigned int& c) : n(c == 1u ? 51 : 0) {}
