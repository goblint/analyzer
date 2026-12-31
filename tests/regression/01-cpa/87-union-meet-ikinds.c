// Two int fields written on different paths leave the union's field unknown, with an int value. Refining a field of
// another integer kind then met integers of different kinds and crashed.
#include <goblint.h>

union P { char *s; int b; int n; };
union L { long l; int b; int n; };

int main() {
  union P p;
  union L l;
  int r;
  if (r) {
    p.b = 1;
    l.b = 1;
  } else {
    p.n = 0;
    l.n = 0;
  }
  if (p.s) {
    __goblint_check(1); // reachable
  }
  if (l.l) {
    __goblint_check(1); // reachable
  }
  if (l.l == 0) {
    __goblint_check(1); // reachable
  }
  return 0;
}
