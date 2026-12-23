#include <stdlib.h>
#include <goblint.h>

int main(void) {
  void *buf;
  int ret = posix_memalign(&buf, 64, sizeof(int));
  __goblint_check(ret == 0); // allocations do not fail by default
  int *p = buf;
  *p = 1;
  __goblint_check(*p == 1); // buf is the allocated block, not an unknown pointer
  int x = 2;
  int *q = &x;
  ret = posix_memalign((void **) &q, 64, sizeof(int));
  *q = 3;
  __goblint_check(x == 2); // q no longer points to x
  return 0;
}
