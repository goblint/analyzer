// PARAM: --set sem.null-pointer.arithmetic assume_none
#include <goblint.h>
#include <stddef.h>

struct s { int a; int b; };

int g;

int main() {
  int r, n; // rand
  int a[10];
  int *p = r ? a : NULL;
  int *q = p + n; // only NULL + 0 is defined, so NULL + n is NULL
  __goblint_check(q != &g);
  __goblint_check(q == NULL); // UNKNOWN!

  struct s x;
  struct s *sp = r ? &x : NULL;
  int *f = &sp->b; // so is &NULL->b
  __goblint_check(f != &g);
  __goblint_check(f == NULL); // UNKNOWN!

  int *z = NULL;
  __goblint_check(z + 0 == NULL);
  __goblint_check(z + n == NULL);
  return 0;
}
