// SKIP PARAM: --set ana.activated[+] lin2vareq --set sem.int.signed_overflow assume_none
// Two-variable equalities with coefficients between struct members.
#include <goblint.h>
struct array { int len; int size; };
struct range { int lower; int upper; };

struct range shift(struct range r) {
  __goblint_check(r.upper == r.lower + 5);
  r.lower = r.lower + 1;
  r.upper = r.upper + 1;
  return r;
}

int main() {
  int n, i;
  struct array a, b;
  a.len = n;
  a.size = 4 * a.len + 8;
  __goblint_check(a.size == 4 * n + 8);

  b = a;
  a.len = 0;
  __goblint_check(b.size == 4 * b.len + 8);
  __goblint_check(a.size == 4 * a.len + 8); //UNKNOWN!

  for (i = 0; i < 10; i++) {
    b.len++;
    b.size += 4;
  }
  __goblint_check(b.size == 4 * b.len + 8); //TODO (also not proven for separate variables)

  struct range r;
  r.lower = n;
  r.upper = r.lower + 5;
  for (i = 0; i < 10; i++) {
    r.lower++;
    r.upper++;
  }
  __goblint_check(r.upper == r.lower + 5);

  r = shift(r);
  __goblint_check(r.upper == r.lower + 5);
  return 0;
}
