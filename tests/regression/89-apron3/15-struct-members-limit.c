// SKIP PARAM: --set ana.activated[+] apron --set sem.int.signed_overflow assume_none --set ana.relation.struct-members-limit 2
#include <goblint.h>

struct inner { int a; int b; };
struct small { int x; int y; };
struct large { int x; struct inner in; };

struct large id(struct large p) { return p; }

int main() {
  int n;
  struct small s;
  struct large l, k;
  struct inner i;
  s.x = n;
  s.y = n;
  __goblint_check(s.x == s.y);

  l.x = n;
  l.in.a = n;
  l.in.b = n;
  __goblint_check(l.x == n); //UNKNOWN

  // copying from/to struct above limit
  i.a = n;
  i.b = n;
  __goblint_check(i.a == n);
  l.in.a = 0;
  i = l.in;
  __goblint_check(i.a == n); //UNKNOWN!
  k = id(l);
  __goblint_check(k.in.a == n); //UNKNOWN!
  return 0;
}
