// SKIP PARAM: --set ana.activated[+] lin2vareq --set sem.int.signed_overflow assume_none
#include <goblint.h>

struct inner { int a; int b; };
struct pair { int x; int y; struct inner in; };

struct pair shift(struct pair p, int d) {
  __goblint_check(p.y == p.x + 1);
  p.x = p.x + d;
  p.y = p.y + d;
  return p;
}

// same variable name and type as in main, must not be confused
int other(int n) {
  struct pair s;
  s.x = n;
  s.y = n + 7;
  __goblint_check(s.y == s.x + 7);
  return s.y;
}

int main() {
  int n, r, i;
  struct pair s, t;
  if (n < -1000 || n > 1000)
    return 0;

  // members and scalars
  s.x = n;
  s.y = s.x + 1;
  s.in.a = n + 2;
  s.in.b = s.in.a + 3;
  __goblint_check(s.y == n + 1);
  __goblint_check(s.in.b == s.x + 5);

  // struct assignment, also of nested struct
  t = s;
  __goblint_check(t.x == s.x);
  __goblint_check(t.in.b == s.y + 4);
  s.x = 0;
  __goblint_check(t.x == n);
  s.in = t.in;
  __goblint_check(s.in.a == n + 2);

  // other function with equally named local
  r = other(n);
  __goblint_check(r == n + 7); //TODO
  __goblint_check(s.y == n + 1);

  // pass and return by value
  s = shift(t, 10);
  __goblint_check(t.y == t.x + 1);
  __goblint_check(s.y == s.x + 1);
  __goblint_check(s.x == t.x + 10); //TODO
  __goblint_check(s.in.a == t.in.a); //TODO

  return 0;
}
