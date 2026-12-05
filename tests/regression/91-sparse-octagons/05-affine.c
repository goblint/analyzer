// SKIP PARAM: --set ana.activated[+] sparseOctagons --set sem.int.signed_overflow assume_none
#include <goblint.h>
extern int nondet(void);

// Project a non-octagonal assignment onto (result, x). Bounding the RHS
// just by an interval loses both inequalities because x is unbounded.
int main(void) {
  int x = nondet(), y = nondet();
  if (y < 3 || y > 7) return 0;
  int z = x + y;
  __goblint_check(z - x >= 3);
  __goblint_check(z - x <= 7);
  __goblint_check(z - x == 5); // UNKNOWN
}
