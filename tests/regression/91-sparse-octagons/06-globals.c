// SKIP PARAM: --set ana.activated[+] sparseOctagons --set ana.path_sens[+] threadflag --set sem.int.signed_overflow assume_none
#include <goblint.h>
extern int nondet(void);
int g, h;

// From 36-apron/25-combine-global.c: the call reverses the order of the
// globals. Combining must not meet the new relation with the stale one.
static void reverse(void) {
  if (nondet()) { g = 5; h = 3; }
  else { g = 6; h = 4; }
}
int main(void) {
  if (nondet()) { g = 3; h = 5; }
  else { g = 4; h = 6; }
  __goblint_check(h - g == 2);
  reverse();
  __goblint_check(g - h == 2);
  __goblint_check(h > g); // FAIL
}
