// SKIP PARAM: --set ana.activated[+] sparseOctagons --set sem.int.signed_overflow assume_none
#include <goblint.h>
extern int nondet(void);

// Neither branch stores a binary bound; their join must recover x-y=0.
int main(void) {
  int x, y;
  if (nondet()) { x = 1; y = 1; }
  else { x = 4; y = 4; }
  __goblint_check(x == y);
  x = nondet();
  __goblint_check(x == y); // UNKNOWN: overwriting x kills the relation.
}
