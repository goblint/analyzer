// SKIP PARAM: --set ana.activated[+] sparseOctagons --enable ana.sv-comp.functions
#include <goblint.h>
extern long long __VERIFIER_nondet_longlong(void);
extern int __VERIFIER_nondet_int(void);

int main(void) {
  long long x = __VERIFIER_nondet_longlong();
  long long y = __VERIFIER_nondet_longlong();
  if (x > y) return 0;
  while (__VERIFIER_nondet_int())
    __goblint_check(x <= y);

  y = x;
  while (__VERIFIER_nondet_int())
    __goblint_check(x == y);
  return 0;
}
