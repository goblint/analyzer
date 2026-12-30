// PARAM: --set sem.null-pointer.arithmetic assume_top
#include <goblint.h>
#include <stddef.h>

struct s { int a; int b; };

int g;

int main() {
  int r, n; // rand
  int a[10];
  int *p = r ? a : NULL;
  int *q = p + n; // NULL + n is any pointer unless n is 0
  __goblint_check(q != &g); // UNKNOWN!

  struct s x;
  struct s *sp = r ? &x : NULL;
  int *f = &sp->b; // so is &NULL->b
  __goblint_check(f != &g); // UNKNOWN!

  int *z = NULL;
  __goblint_check(z + 0 == NULL);
  return 0;
}
