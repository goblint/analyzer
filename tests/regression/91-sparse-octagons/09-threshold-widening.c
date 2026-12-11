// SKIP PARAM: --set ana.activated[+] sparseOctagons --enable ana.apron.threshold_widening --enable ana.sv-comp.functions
#include <goblint.h>
extern int __VERIFIER_nondet_int(void);

int main(void) {
  int x = 0;
  while (__VERIFIER_nondet_int()) {
    if (x < 100)
      ++x;
  }
  __goblint_check(x <= 100); // UNKNOWN: sparse octagons could retain 100 as a widening threshold in a future extension.
}
