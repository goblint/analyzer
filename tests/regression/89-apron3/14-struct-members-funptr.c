// SKIP PARAM: --set ana.activated[+] apron --set sem.int.signed_overflow assume_none
#include <goblint.h>
struct a { int x; int y; };
struct b { int p; int q; };
struct b fb(void) { struct b r; r.p = 5; r.q = 6; return r; }
int main() {
  int n; struct a s;
  s.x = n; s.y = n;
  // incompatible function type
  struct a (*f)(void) = (struct a (*)(void))fb;
  s = f();
  __goblint_check(s.x == n); //UNKNOWN!
  return 0;
}
