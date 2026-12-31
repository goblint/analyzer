// PARAM: --set ana.path_sens[+] threadflag --set ana.base.privatization mutex-meet-tid --set ana.activated[+] threadJoins
// Both joined paths are single-threaded again, but only one of them created another thread since writing g.
#include <pthread.h>
#include <stdlib.h>
#include <goblint.h>

int g;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *noop(void *arg) {
  return NULL;
}

void *writer(void *arg) {
  pthread_mutex_lock(&mutex);
  g = 1;
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  pthread_t id;
  pthread_create(&id, NULL, noop, NULL);
  pthread_join(id, NULL); // single-threaded again

  pthread_mutex_lock(&mutex);
  g = 3;
  pthread_mutex_unlock(&mutex);

  if (rand()) {
    pthread_create(&id, NULL, writer, NULL);
    pthread_join(id, NULL); // single-threaded again
    __goblint_check(g == 3); // UNKNOWN!
  }

  pthread_mutex_lock(&mutex);
  __goblint_check(g == 3); // UNKNOWN!
  pthread_mutex_unlock(&mutex);
  __goblint_check(g == 3); // UNKNOWN!
  return 0;
}
