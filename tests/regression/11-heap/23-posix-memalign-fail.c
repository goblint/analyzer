// PARAM: --enable sem.malloc.fail
#include <stdlib.h>
#include <goblint.h>

int main(void) {
  int x = 2;
  int *q = &x;
  int ret = posix_memalign((void **) &q, 64, sizeof(int));
  __goblint_check(ret == 0); // UNKNOWN!
  *q = 3; // on failure, q is unmodified or the null pointer
  __goblint_check(x == 2); // UNKNOWN!
  return 0;
}
