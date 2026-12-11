// SKIP PARAM: --set ana.activated[+] sparseOctagons --set sem.int.signed_overflow assume_none
#include <goblint.h>
extern int nondet(void);

// Adapted from 24-octagon/02-octagon_interprocedural.c: parameter
// binding, projection of locals and return assignment preserve differences.
static int f(int a, int b) {
  __goblint_check(a - b == 0);
  return b + 1;
}
int main(void) {
  int x = nondet(), y = x;
  int z = f(x, y);
  __goblint_check(x == y);
  __goblint_check(z - x == 1);
}
