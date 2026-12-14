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

  x = __builtin_object_size(dst, 1); // NOWARN (no info message about invalidation)
  __goblint_check(x == 42); // UNKNOWN (__builtin_object_size is currently imprecise)

  // Unknown return value assigned through an ambiguous pointer.
  size_t a = 1, b = 2;
  size_t *p = __VERIFIER_nondet_int() ? &a : &b;

  *p = __builtin_object_size(dst, 1); // NOWARN (no info message about invalidation)

  __goblint_check(a == 1); // UNKNOWN! (although __builtin_object_size is currently imprecise, only one of the two is written)
  __goblint_check(b == 2); // UNKNOWN! (although __builtin_object_size is currently imprecise, only one of the two is written)

  // Argument invalidation should remain unchanged.
  time_t c = 3;
  __goblint_check(c == 3); // SUCCESS

  time(&c); // WARN (info message about invalidation)

  __goblint_check(c == 3); // UNKNOWN!

  return 0;
}