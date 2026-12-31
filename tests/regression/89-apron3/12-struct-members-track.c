// SKIP PARAM: --set ana.activated[+] apron --set sem.int.signed_overflow assume_none --enable annotation.goblint_relation_track
#include <goblint.h>

struct pair { int x; int y; };
struct attr_pair { int x __attribute__((goblint_relation_track)); int y; };

int main() {
  int n __attribute__((goblint_relation_track));
  struct pair tracked __attribute__((goblint_relation_track));
  struct pair untracked;
  struct attr_pair partial;

  tracked.x = n;
  tracked.y = n;
  untracked.x = n;
  partial.x = n;
  partial.y = n;
  __goblint_check(tracked.x == n);
  __goblint_check(tracked.y == n);
  __goblint_check(untracked.x == n); //UNKNOWN
  __goblint_check(partial.x == n);
  __goblint_check(partial.y == n); //UNKNOWN
  return 0;
}
