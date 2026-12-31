// PARAM: --enable ana.int.interval --set ana.activated[+] threadJoinsPool
#include <pthread.h>

#define N 8

int data;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  pthread_t ids[N];
  int i;
  int status;

  for (i = 0; i < N; i++)
    pthread_create(&ids[i], NULL, worker, NULL);

  status = 0;
  for (i = N - 1; i >= 0; i--) {
    pthread_join(ids[i], NULL);
    // Reinitializing a local must not discard progress through the pool.
    status = 0;
  }

  data = 1; // NORACE
  return status;
}
