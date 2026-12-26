// PARAM: --set ana.malloc.unique_address_count 1
// Unlocking an unknown element of an array of locks in a unique heap variable, whose type is void, while an element of it is locked, used to crash.
#include <pthread.h>
#include <stdlib.h>
#include <goblint.h>

struct h { pthread_mutex_t m; int x; };
struct h *t;

void *f(void *arg) {
  return NULL;
}

int main() {
  pthread_t id;
  t = malloc(sizeof(struct h) * 4);
  for (int j = 0; j < 4; j++)
    pthread_mutex_init(&t[j].m, NULL);
  pthread_create(&id, NULL, f, NULL);
  int i = rand() % 4;
  pthread_mutex_lock(&t[0].m);
  pthread_mutex_unlock(&t[i].m);
  __goblint_check(1); // reachable
  return 0;
}
