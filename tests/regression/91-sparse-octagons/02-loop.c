// SKIP PARAM: --set ana.activated[+] sparseOctagons --set sem.int.signed_overflow assume_none
#include <goblint.h>
extern int nondet(void);

// Miné's counting loop, adapted from 36-apron/01-octagon_simple.c.
// The exit guard gives n<=x; the inductive relational bound gives x<=n.
int main(void) {
  int x = 0, n = nondet();
  if (n < 0) n = 0;
  while (x < n) ++x;
  __goblint_check(x == n);
}
