#include <cstddef>

int g_calls; /* a global the method writes */

class Ring {
 public:
  explicit Ring(int capacity) : data_(new int[capacity]), capacity_(capacity), head_(0) {}
  ~Ring() { delete[] data_; }

  /* reads this->data_[head_ % capacity_] */
  int peek() const {
    g_calls++;
    if (capacity_ <= 0) return -1;
    return data_[head_ % capacity_];
  }

  void push(int v) {
    data_[head_] = v;
    head_ = head_ + 1;
  }

 private:
  int* data_;
  int capacity_;
  int head_;
};

int use_ring(Ring* r) { return r->peek(); }
