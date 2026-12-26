// SKIP PARAM: --set ana.activated[+] apron --set ana.path_sens[+] base --set ana.activated[+] abortUnless
// abortUnless is needed such that there is another analysis making EvalInt queries where the crash happens.
// Reduced with creduce from sv-benchmarks/c/nla-digbench-scaling/egcd-ll_valuebound5.c
#include <goblint.h>

long c;
int main(void) {
  int d;
  long a, b;
  while (1) {
    if (!b)
      __goblint_assert(a == c); // UNKNOWN! (initially: a != 0, b == 0, c == 0)
    __goblint_assert(b * d); // TODO NOCRASH UNKNOWN! (initially: b == 0)
    b = a;
    c = 1;
  }
  return 0;
}
