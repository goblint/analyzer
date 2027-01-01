// PARAM: --set ana.context.gas_value 1 --set ana.context.gas_scope function --enable ana.context.gas_thread_full
// With a gas of 1 per function, a thread would start without context, so both threads of w would share one start
// state, in which p may point to s1 or s2. With full gas, each thread has its own context.
#include <pthread.h>
#include <goblint.h>

struct pair { int x; int y; };
struct pair s1 = {1, 1};
struct pair s2 = {2, 2};

void *w(void *arg) {
  struct pair *p = arg;
  __goblint_check(p->x == p->y);
  return NULL;
}

int main() {
  pthread_t t1, t2;
  pthread_create(&t1, NULL, w, &s1);
  pthread_create(&t2, NULL, w, &s2);
  return 0;
}
