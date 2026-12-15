// SKIP PARAM: --set ana.activated[+] sparseOctagons --enable ana.sv-comp.functions
#include <goblint.h>
extern unsigned __VERIFIER_nondet_uint(void);

int main(void) {
  unsigned x = __VERIFIER_nondet_uint(), y = __VERIFIER_nondet_uint();
  unsigned w = __VERIFIER_nondet_uint();
  if (y < 1 || y > 2 || w < 1 || w > 2) return 0;
  if (x <= 10) {
    unsigned z = (x*y + 1)*w;
    __goblint_check(z > x);
    __goblint_check(z - x <= 32);
    x = (x*y + 1)*w;
    __goblint_check(x >= w);
  } else {
    // The widening cast is after the product: x*y can wrap to zero.
    unsigned long long z = (unsigned long long)(x*y) + 1;
    __goblint_check(z > x); // UNKNOWN
  }
  return 0;
}
