// SKIP PARAM: --set ana.activated[+] sparseOctagons
#include <goblint.h>
extern unsigned nondet(void);

// A mathematical integer assignment is invalid across unsigned wraparound.
// In particular, x==UINT_MAX is a counterexample to strict monotonicity.
int main(void) {
  unsigned x = nondet();
  unsigned y = x + 1U;
  __goblint_check(y > x); // UNKNOWN
  if (x == ~0U) {
    __goblint_check(y == 0U); // UNKNOWN: overflow fallback forgets y.
  }
}
