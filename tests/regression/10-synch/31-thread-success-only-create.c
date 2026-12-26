// PARAM: --disable sem.thread.fail
#include <pthread.h>
#include <goblint.h>

struct callbacks { void *(*f)(void *); };

void *t_fun(void *arg) {
  return NULL;
}

struct callbacks cbs = { &t_fun };

// Goblint spawns the function pointers passed to an undefined function as threads.
extern int register_callbacks(struct callbacks *c);

int main() {
  pthread_t id;
  int r = pthread_create(&id, NULL, t_fun, NULL);
  __goblint_check(r == 0); // creations succeed without sem.thread.fail

  int s = register_callbacks(&cbs);
  __goblint_check(s == 0); // UNKNOWN!: other calls that spawn threads do not return zero
  if (s == 0)
    return 1;
  __goblint_check(1); // reachable
  return 0;
}
