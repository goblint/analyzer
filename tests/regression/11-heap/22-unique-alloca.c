// PARAM: --set ana.malloc.unique_address_count 1
// Every execution of alloca allocates another block, until the function returns.
#include <alloca.h>
#include <goblint.h>

int recursive(int n, int *outer) {
  int *p = alloca(sizeof(int));
  *p = n;
  if (n == 0) {
    __goblint_check(outer != p); // TODO
    return 0;
  }
  recursive(n - 1, p);
  __goblint_check(*p == n); // TODO
  return 0;
}

int main(void) {
  int *first = alloca(sizeof(int));
  *first = 1;
  __goblint_check(*first == 1);

  recursive(3, first);

  // called repeatedly from the same node, so only the first block is unique
  int *blocks[2];
  for (int i = 0; i < 2; i++) {
    int *p = alloca(sizeof(int));
    *p = i;
    blocks[i] = p;
  }
  __goblint_check(*blocks[0] == 0); // TODO
  return 0;
}
