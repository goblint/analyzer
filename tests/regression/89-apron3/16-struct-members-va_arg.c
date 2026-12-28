// SKIP PARAM: --set ana.activated[+] apron --set sem.int.signed_overflow assume_none
#include <goblint.h>
#include <stdarg.h>
struct p { int x; int y; };
int f(int n, ...) {
  va_list ap; struct p s; int z;
  va_start(ap, n);
  s.x = n; s.y = n; z = n;
  s.x = va_arg(ap, int);
  __goblint_check(s.x == n); //UNKNOWN!
  z = va_arg(ap, int);
  __goblint_check(z == n); //UNKNOWN!
  s = va_arg(ap, struct p);
  __goblint_check(s.y == n); //UNKNOWN!
  va_end(ap); return 0;
}
int main() { int n; struct p q; q.x = 1; q.y = 2; f(n, 4, 5, q); return 0; }
