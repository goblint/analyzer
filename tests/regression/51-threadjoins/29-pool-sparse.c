// PARAM: --enable ana.int.interval --set ana.activated[+] threadJoinsPool
#include <pthread.h>

#define N 4

int data;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  pthread_t ids[N];

  pthread_create(&ids[0], NULL, worker, NULL);
  // A non-adjacent write reaches a segment that has no outstanding joins yet.
  pthread_create(&ids[3], NULL, worker, NULL);
  pthread_join(ids[0], NULL);
  data = 1; // RACE!
  return 0;
}
