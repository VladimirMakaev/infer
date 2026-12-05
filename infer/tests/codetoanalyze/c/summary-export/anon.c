/* a record with an anonymous member: the record is opaque, and a path through the anonymous
   member cannot be written, so the procedure that reads it is left out (sections 5.3 and 6.1) */
struct event {
  int kind;
  union {
    int code;
    float ratio;
  };
};

int event_code(struct event* e) { return e->code; }

int event_kind(struct event* e) { return e->kind; }
