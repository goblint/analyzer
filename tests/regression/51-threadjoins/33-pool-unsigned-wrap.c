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

  unsigned i = 0;
  pthread_create(&ids[i], NULL, worker, NULL);
  // Wrapping to UINT_MAX must not discard the live handle at index zero.
  i--;
  data = 1; // RACE!
  return 0;
}
