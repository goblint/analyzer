// SKIP PARAM: --set ana.activated[+] sparseOctagons --set sem.int.signed_overflow assume_none --enable ana.sv-comp.functions
#include <goblint.h>
extern int __VERIFIER_nondet_int(void);

int main(void) {
  int x = __VERIFIER_nondet_int(), y = __VERIFIER_nondet_int();
  int z = __VERIFIER_nondet_int(), w = __VERIFIER_nondet_int();
  if (z >= 3 && x + y + z <= 10)
    __goblint_check(x + y <= 7);
  if (z >= 3 && !(x + y + z >= 10))
    __goblint_check(x + y <= 6);
  if (z == 3 && x + y + z == 10)
    __goblint_check(x + y == 7);
  if (z >= 1 && -2*x + 2*y + 3*z <= 0)
    __goblint_check(-x + y <= -2);
  if (x >= 1 && 3*x - 2*y + 1 <= 0)
    __goblint_check(x - y <= -1);
  if (z - w >= 3 && x + y + z - w <= 10)
    __goblint_check(x + y <= 7);
  return 0;
}
