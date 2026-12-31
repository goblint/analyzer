// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Another thread overwrites a handle in a block passed to it.
#include <pthread.h>
#include <stdlib.h>

int data;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *overwrite(void *arg) {
  pthread_t *ids = arg;
  pthread_mutex_lock(&mutex);
  if (ids)
    ids[0] = ids[1];
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *noop(void *arg) {
  return NULL;
}

void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  pthread_t *ids = malloc(2 * sizeof(pthread_t));
  pthread_create(&ids[1], NULL, noop, NULL);
  pthread_create(&ids[0], NULL, worker, NULL);
  pthread_t id;
  pthread_create(&id, NULL, overwrite, ids);
  pthread_mutex_lock(&mutex);
  pthread_mutex_unlock(&mutex);
  pthread_join(ids[0], NULL); // may join noop instead
  data = 2; // RACE!
  return 0;
}
