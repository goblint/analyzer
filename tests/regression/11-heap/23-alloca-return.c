// PARAM: --set ana.malloc.unique_address_count 2
// The blocks from alloca are gone when the function returns, so repeated calls do not make them non-unique.
#include <alloca.h>
#include <stdlib.h>
#include <goblint.h>

int once(int n) {
  int *p = alloca(sizeof(int));
  *p = 0;
  *p = n;
  __goblint_check(*p == n);
  return 0;
}

int nested(int n) {
  int *p = alloca(sizeof(int));
  *p = n;
  if (n > 0) {
    nested(n - 1);
    nested(n - 1);
    int *q = alloca(sizeof(int));
    *q = 5;
    __goblint_check(*q == 5); // the blocks of the inner calls are gone
  }
  return 0;
}

int recursive(int n, int *outer) {
  int *p = alloca(sizeof(int));
  *p = n;
  if (n == 2) {
    recursive(0, p);
    recursive(1, p); // the block of the caller still exists after the first call
  }
  else
    __goblint_check(*outer == 2);
  return 0;
}

int *heap(void) {
  int *p = malloc(sizeof(int));
  *p = 0;
  return p;
}

int main(void) {
  for (int i = 0; i < 3; i++)
    once(5);
  nested(2);
  recursive(2, NULL);

  // blocks from malloc still exist
  int *a = heap();
  int *b = heap();
  int *c = heap();
  int *d = heap();
  *c = 1;
  *d = 2;
  __goblint_check(*c == 1); // TODO
  return 0;
}
