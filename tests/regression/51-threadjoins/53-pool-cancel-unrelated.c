// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval
#include <pthread.h>

int data;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *noop(void *arg) {
  return NULL;
}

int main(void) {
  pthread_t id, other;
  pthread_create(&id, NULL, worker, NULL);
  pthread_create(&other, NULL, noop, NULL);
  // Does not affect that worker is joined.
  pthread_cancel(other);
  pthread_join(other, NULL);
  pthread_join(id, NULL);

  data = 2; // NORACE
  return 0;
}
