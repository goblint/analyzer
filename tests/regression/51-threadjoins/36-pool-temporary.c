// PARAM: --set ana.base.arrays.domain partitioned --enable ana.int.interval --set ana.activated[+] threadJoinsPool
#include <pthread.h>

#define N 10

int data;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  pthread_t idtmp, id[N];
  void *result = NULL;

  // The complete pool from #1180, without the extra creation.
  for (int i = 0; i < N; i++) {
    pthread_create(&idtmp, NULL, worker, NULL);
    id[i] = idtmp;
  }

  for (int i = 0; i < N; i++) {
    idtmp = id[i];
    pthread_join(idtmp, &result);
    id[i] = idtmp;
  }

  data = 2; // NORACE
  return 0;
}
