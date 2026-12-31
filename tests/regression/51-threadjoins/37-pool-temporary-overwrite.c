// PARAM: --set ana.base.arrays.domain partitioned --enable ana.int.interval --set ana.activated[+] threadJoinsPool
#include <pthread.h>

#define N 10

int data, extra_data;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *extra(void *arg) {
  extra_data = 1; // RACE!
  return NULL;
}

void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  pthread_t idtmp, id[N];
  void *result = NULL;

  // In #1180 the first copy into id[0] overwrites this handle.
  pthread_create(&id[0], NULL, extra, NULL);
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
  extra_data = 2; // RACE!
  return 0;
}
