// PARAM: --disable sem.asm.ignore
#include <goblint.h>

// Like Concurrency Kit's ck_pr_fas_uint: exchanges *target and v.
static unsigned int fas(unsigned int *target, unsigned int v) {
  __asm__ __volatile__("xchgl %0, %1" : "+m" (*target), "+q" (v) : : "memory");
  return v;
}

unsigned int lock;
int g;

int main() {
  // Like ck_spinlock_fas_lock: the read-write outputs get unknown values, so the loop can end.
  while (fas(&lock, 1) == 1)
    ;
  __goblint_check(1); // reachable
  __goblint_check(lock == 1); // UNKNOWN!

  int z = 5;
  __asm__("movl $1, %0" : "=r" (z));
  __goblint_check(z == 5); // UNKNOWN!

  g = 5;
  __asm__("movl $1, %0" : "=m" (g));
  __goblint_check(g == 5); // UNKNOWN!

  int a[2] = {5, 5};
  __asm__("" : "=m" (a));
  __goblint_check(a[0] == 5); // UNKNOWN!

  // With a "memory" clobber, the memory reachable from the inputs may be written.
  int x = 5;
  int *p = &x;
  __asm__("" : : "r" (p) : "memory");
  __goblint_check(x == 5); // UNKNOWN!

  // Without it, only the outputs are written.
  int y = 5;
  int w = 5;
  __asm__("" : "=r" (w) : "r" (&y));
  __goblint_check(y == 5);
  __goblint_check(w == 5); // UNKNOWN!
  return 0;
}
