// PARAM: --set ana.path_sens[+] threadflag --set ana.base.privatization mutex-meet-tid --set ana.activated[+] threadJoins --disable ana.relation.priv.not-started --disable ana.relation.priv.must-joined
// Options for relational privatization do not affect base.
#include <pthread.h>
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
  pthread_t noop_id, writer_id;
  pthread_create(&noop_id, NULL, noop, NULL);

  pthread_mutex_lock(&mutex);
  g = 5;
  pthread_mutex_unlock(&mutex);
  pthread_mutex_lock(&mutex);
  __goblint_check(g == 5); // writer not started
  pthread_mutex_unlock(&mutex);

  pthread_create(&writer_id, NULL, writer, NULL);
  pthread_join(writer_id, NULL);

  pthread_mutex_lock(&mutex);
  g = 6;
  pthread_mutex_unlock(&mutex);
  pthread_mutex_lock(&mutex);
  __goblint_check(g == 6); // writer joined
  pthread_mutex_unlock(&mutex);
  return 0;
}
