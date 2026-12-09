struct Item {
  int n;
};

/* two overloads of a getter Pulse cannot resolve, called with the same value: the nullness of
   their results must stay unrelated in the export, and the world epoch they share is internal to
   it, not a global root */
struct Choice {
  virtual Item* pick(int number) = 0;
  virtual Item* pick(long number) = 0;
};

bool overload_pair(Choice* source) { return source->pick(0) && !source->pick(0L); }
