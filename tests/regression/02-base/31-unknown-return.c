//PARAM: --enable ana.sv-comp.functions
#include <goblint.h>
#include <stddef.h>
#include <time.h>

extern int __VERIFIER_nondet_int(void);

int main(void) {
  char dst[16] = "abcd";

  // Unknown return value assigned to a definite lvalue.
  size_t x = 42;
  __goblint_check(x == 42); // SUCCESS

  x = __builtin_object_size(dst, 1); // NOWARN
  __goblint_check(x == 42); // UNKNOWN

  // Unknown return value assigned through an ambiguous pointer.
  size_t a = 1, b = 2;
  size_t *p = __VERIFIER_nondet_int() ? &a : &b;

  *p = __builtin_object_size(dst, 1); // NOWARN

  __goblint_check(a == 1); // UNKNOWN
  __goblint_check(b == 2); // UNKNOWN

  // Argument invalidation should remain unchanged.
  time_t c = 3;
  __goblint_check(c == 3); // SUCCESS

  time(&c); // WARN

  __goblint_check(c == 3); // UNKNOWN

  return 0;
}