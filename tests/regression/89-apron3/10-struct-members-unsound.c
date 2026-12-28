// SKIP PARAM: --set ana.activated[+] apron --set sem.int.signed_overflow assume_none
#include <goblint.h>
#include <stdlib.h>

struct pair { int x; int y; };
struct bits { unsigned int small : 3; int x; };
union both { int i; unsigned char c; };
struct with_union { union both u; int x; };

struct pair global;

struct pair unknown_pair(void);

struct pair rec(struct pair p, int n) {
  struct pair q;
  q.x = p.x;
  q.y = n;
  if (n > 0) {
    p.x = n;
    p = rec(p, n - 1);
  }
  __goblint_check(q.x == p.x); //UNKNOWN!
  __goblint_check(q.y == n);
  return q;
}

int main() {
  int n, m;
  if (n < 0 || n > 1000)
    return 0;

  // address of member is taken
  struct pair s;
  int *p = &s.x;
  s.x = n;
  *p = n + 1;
  __goblint_check(s.x == n); //UNKNOWN!

  // address of other member is taken, but pointer to entire struct may be reconstructed
  struct pair t;
  t.y = n;
  struct pair *q = (struct pair *)&t.x;
  q->y = n + 1;
  __goblint_check(t.y == n); //UNKNOWN!

  // assignment to bit-field truncates
  struct bits b;
  b.small = n;
  b.x = n;
  __goblint_check(b.small == n); //UNKNOWN!
  __goblint_check(b.x == n);

  // union members overlap
  struct with_union w;
  w.u.i = n;
  w.x = n;
  w.u.c = 5;
  __goblint_check(w.u.i == n); //UNKNOWN!
  __goblint_check(w.x == n);

  // unknown struct is assigned
  struct pair k;
  k.x = n;
  k.y = n;
  k = unknown_pair();
  __goblint_check(k.x == n); //UNKNOWN!
  k.x = n;
  k.y = n;
  k = global;
  __goblint_check(k.x == n); //UNKNOWN!
  k = *(struct pair *)malloc(sizeof(struct pair));
  __goblint_check(k.y == n); //UNKNOWN!

  // weird assignment depending on itself
  struct pair arr[2];
  arr[0].x = 0; arr[0].y = 0; arr[1].x = 0; arr[1].y = 1;
  struct pair idx;
  idx.x = 1;
  idx.y = 0;
  idx = arr[idx.x];
  __goblint_check(idx.y == 0); //UNKNOWN!

  // branch join
  struct pair j;
  j.x = n;
  j.y = n;
  if (m)
    j.x = n + 1;
  __goblint_check(j.x == j.y); //UNKNOWN!
  __goblint_check(j.y == n);

  s = rec(s, 3);
  return 0;
}
