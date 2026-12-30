// PARAM: --disable sem.asm.ignore --set ana.activated[+] var_eq
#include <goblint.h>

int unknown();

int main() {
  int x = unknown();
  int y = x;
  __goblint_check(x == y);
  __asm__("" : "=r" (y));
  __goblint_check(x == y); // UNKNOWN!

  int a = unknown();
  int b = a;
  int *p = &a;
  __asm__("" : : "r" (p) : "memory");
  __goblint_check(a == b); // UNKNOWN!

  int c = unknown();
  int d = c;
  __asm__("" : : "r" (&c));
  __goblint_check(c == d);
  return 0;
}
