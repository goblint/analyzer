// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval
#include <pthread.h>

int data;
pthread_mutex_t data_mutex = PTHREAD_MUTEX_INITIALIZER;

int *index_ptr;
pthread_mutex_t index_mutex = PTHREAD_MUTEX_INITIALIZER;

void *worker(void *arg) {
  pthread_mutex_lock(&data_mutex);
  data = 1; // RACE!
  pthread_mutex_unlock(&data_mutex);
  return NULL;
}

void *noop(void *arg) {
  return NULL;
}

void *helper(void *arg) {
  pthread_mutex_lock(&index_mutex);
  *index_ptr = 1;
  pthread_mutex_unlock(&index_mutex);
  return NULL;
}

int main(void) {
  pthread_t ids[2], h;
  int i;
  index_ptr = &i;

  i = 1;
  pthread_create(&ids[i], NULL, noop, NULL);
  pthread_create(&h, NULL, helper, NULL);

  pthread_mutex_lock(&index_mutex);
  i = 0;
  pthread_create(&ids[i], NULL, worker, NULL);
  pthread_mutex_unlock(&index_mutex);
  // helper may change i here
  pthread_mutex_lock(&index_mutex);
  pthread_join(ids[i], NULL); // may join noop instead of worker
  pthread_mutex_unlock(&index_mutex);

  data = 2; // RACE!
  return 0;
}
