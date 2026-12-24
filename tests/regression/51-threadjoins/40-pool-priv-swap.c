// PARAM: --set ana.path_sens[+] threadflag --set ana.base.privatization mutex-meet-tid --set ana.activated[+] threadJoinsPool
#include <pthread.h>
#include <stdlib.h>
#include <goblint.h>

int g;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *writer(void *arg) {
  pthread_mutex_lock(&mutex);
  g = 1;
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *other(void *arg) {
  return NULL;
}

int main(void) {
  pthread_t x, y, t;
  pthread_create(&x, NULL, writer, NULL);
  pthread_create(&y, NULL, other, NULL);
  if (rand()) {
    t = x;
    x = y;
    y = t;
  }
  // Both threads are unique, but either join may be the one of writer.
  pthread_join(x, NULL);
  pthread_join(y, NULL);

  pthread_mutex_lock(&mutex);
  __goblint_check(g == 0); // UNKNOWN!
  pthread_mutex_unlock(&mutex);
  return 0;
}
