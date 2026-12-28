// SKIP PARAM: --set ana.activated[+] apron --set sem.int.signed_overflow assume_none --disable ana.relation.struct-members
#include <goblint.h>
struct pair { int x; int y; };

struct pair id(struct pair p) { return p; }

int main() {
  int n, m;
  struct pair s, t;
  s.x = n;
  s.y = n;
  m = n;
  __goblint_check(s.x == s.y); //UNKNOWN
  t = id(s);
  __goblint_check(t.x == n); //UNKNOWN
  __goblint_check(m == n);
  return 0;
}
