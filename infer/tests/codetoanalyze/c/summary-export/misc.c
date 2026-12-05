#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>

extern int unknown_lookup(int key); /* no body: a skipped call */
int g_limit = 16;

struct node {
  int kind;
  union {
    int i;
    float f;
  } u;
  struct node* next;
  int (*cb)(int);
};

int sum2(const struct node* n) {
  int k = unknown_lookup(n->kind);
  if (k > g_limit) return -1;
  return n->u.i + n->next->u.i;
}

int call_cb(struct node* n, int x) { return n->cb(x); }

int nonlinear(int a, int b) {
  int* p = NULL;
  if (a * b == 12 && a > 3) return *p;
  return 0;
}

int idx(const int* arr, unsigned i) {
  if (i < 4) return arr[i];
  return arr[(i & 3) + 1];
}

/* an allocation-size obligation: Inferbo's policy bounds n */
int* make_buf(int n) { return (int*)malloc(n * sizeof(int)); }

/* a negative index: the lower bound of the access fails for every length */
int back(const int* arr, int i) {
  if (i < 0) return arr[i];
  return 0;
}

/* two allocations on one line: the allocation-size check acts at the targeted one only */
int* two_allocs(int n, int m) { int* a = (int*)malloc(n); int* b = (int*)malloc(m * sizeof(int)); return a ? a : b; }
