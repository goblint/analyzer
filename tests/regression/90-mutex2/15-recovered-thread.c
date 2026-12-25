// PARAM: --set ana.path_sens[+] threadflag --set ana.base.privatization mutex-meet-tid --set ana.activated[+] thread
// Without threadJoins, writes of joined threads must not be read again when single-threaded again.
#include <pthread.h>
#include <goblint.h>

int g;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *writer(void *arg) {
  pthread_mutex_lock(&mutex);
  g = 1;
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  pthread_t id;
  pthread_create(&id, NULL, writer, NULL);
  pthread_join(id, NULL); // single-threaded again
  __goblint_check(g == 1);

  g = 3;
  __goblint_check(g == 3);

  pthread_mutex_lock(&mutex);
  __goblint_check(g == 3);
  g = 4;
  pthread_mutex_unlock(&mutex);
  __goblint_check(g == 4);

  pthread_create(&id, NULL, writer, NULL);
  __goblint_check(g == 0); // FAIL
  __goblint_check(g == 4); // UNKNOWN!
  return 0;
}
