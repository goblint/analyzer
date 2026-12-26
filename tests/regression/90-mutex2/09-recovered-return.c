// PARAM: --set ana.path_sens[+] threadflag --set ana.base.privatization mutex-meet-tid --set ana.activated[+] threadJoins
// The program is single-threaded again after joining all threads, but the state from there may be joined with a multi-threaded one.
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
  g = 2;
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void maybe_create(void) {
  pthread_t writer_id;
  if (rand())
    return; // joined with the other path only at the end of the function
  pthread_create(&writer_id, NULL, writer, NULL);
}

int main(void) {
  pthread_t noop_id;
  pthread_create(&noop_id, NULL, noop, NULL);
  pthread_join(noop_id, NULL);

  pthread_mutex_lock(&mutex);
  g = 3;
  pthread_mutex_unlock(&mutex);
  __goblint_check(g == 3); // single-threaded again

  maybe_create();

  pthread_mutex_lock(&mutex);
  __goblint_check(g == 3); // UNKNOWN! (writer may have run)
  __goblint_check(g == 2); // UNKNOWN!
  pthread_mutex_unlock(&mutex);
  return 0;
}
