// PARAM: --enable ana.int.interval --set ana.activated[+] threadJoinsPool
#include <pthread.h>

#define N 10

int data;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  pthread_t id[N], tmp;

  for (int i = 0; i < N; i++)
    pthread_create(&id[i], NULL, worker, NULL);

  for (int i = 0; i < N; i++) {
    tmp = id[i];
    // The next copy overwrites an unjoined handle in the temporary.
    if (i != 3)
      pthread_join(tmp, NULL);
  }

  data = 2; // RACE!
  return 0;
}
