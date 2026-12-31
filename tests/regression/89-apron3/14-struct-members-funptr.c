// SKIP PARAM: --set ana.activated[+] apron --set sem.int.signed_overflow assume_none
// Calls via incompatible function pointers must not preserve old values.
#include <goblint.h>
struct a { int x; int y; };
struct b { int p; int q; };

struct b return_b(void) { struct b r; r.p = 5; r.q = 6; return r; }
float return_float(void) { return 5.0f; }

int main() {
  int n;
  struct a s;
  s.x = n;
  s.y = n;
  struct a (*f)(void) = (struct a (*)(void))return_b;
  s = f();
  __goblint_check(s.x == n); //UNKNOWN!

  int i = n;
  int (*g)(void) = (int (*)(void))return_float;
  i = g();
  __goblint_check(i == n); //UNKNOWN!
  return 0;
}
