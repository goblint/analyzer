// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// An unknown function overwrites a handle in a block whose address it gets as an integer.
#include <pthread.h>
#include <stdlib.h>

int data;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

extern void overwrite(unsigned long ids); // ((pthread_t *) ids)[0] = ((pthread_t *) ids)[1]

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
  overwrite((unsigned long) ids);
  pthread_join(ids[0], NULL); // may join noop instead
  data = 2; // RACE!
  return 0;
}
