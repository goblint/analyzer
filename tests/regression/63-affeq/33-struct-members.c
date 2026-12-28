// SKIP PARAM: --set ana.activated[+] affeq --set sem.int.signed_overflow assume_none
// Affine equalities between more than two struct members.
#include <goblint.h>
struct vec { int x; int y; };
struct state { struct vec pos; struct vec vel; int sum; };

int main() {
  int a, b, c, i;
  struct state s, t;
  s.pos.x = a;
  s.pos.y = b;
  s.vel.x = 2;
  s.vel.y = 3;
  s.sum = 2 * s.pos.x + 3 * s.pos.y + c;
  __goblint_check(s.sum - 2 * a - 3 * b == c);

  // relation is preserved by copying
  t = s;
  s.sum = 0;
  __goblint_check(t.sum == 2 * t.pos.x + 3 * t.pos.y + c);

  // loop invariant between members
  s = t;
  for (i = 0; i < 100; i++) {
    s.pos.x += 3;
    s.pos.y -= 2;
    __goblint_check(s.sum == 2 * s.pos.x + 3 * s.pos.y + c);
  }
  __goblint_check(3 * (s.pos.y - b) == -2 * (s.pos.x - a));

  // nested struct assignment only affects its members
  s.pos = t.vel;
  __goblint_check(s.pos.x == 2);
  __goblint_check(s.sum == 2 * a + 3 * b + c);
  __goblint_check(s.sum == 2 * s.pos.x + 3 * s.pos.y + c); //UNKNOWN!
  return 0;
}
