// PARAM: --set ana.path_sens[+] threadflag --set ana.base.privatization mutex-meet-tid --set ana.activated[+] threadJoins
// Globals may be written without their mutex when single-threaded again. This must be visible after locking the mutex later.
#include <pthread.h>
#include <goblint.h>

int g;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *noop(void *arg) {
  return NULL;
}

void *writer(void *arg) {
  pthread_mutex_lock(&mutex);
  g = 2;
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  pthread_t id;
  pthread_create(&id, NULL, noop, NULL);
  pthread_join(id, NULL); // single-threaded again
  g = 4;

  pthread_create(&id, NULL, noop, NULL);
  pthread_mutex_lock(&mutex);
  __goblint_check(g == 4); // writer not created yet
  pthread_mutex_unlock(&mutex);

  pthread_create(&id, NULL, writer, NULL);
  pthread_mutex_lock(&mutex);
  __goblint_check(g == 0); // FAIL
  __goblint_check(g == 4); // UNKNOWN!
  pthread_mutex_unlock(&mutex);
  return 0;
}
