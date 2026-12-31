// PARAM: --enable ana.int.interval --set ana.activated[+] threadJoinsPool
#include <pthread.h>
#include <stdlib.h>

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

  int i;
  if (rand()) {
    i = 0;
    pthread_create(&ids[i], NULL, worker, NULL);
    pthread_join(ids[i], NULL);
  }
  else {
    i = 3;
  }
  // Only the other path had a partition at zero. This path can write below i.
  if (i == 3) {
    pthread_create(&ids[1], NULL, worker, NULL);
    data = 1; // RACE!
  }
  return 0;
}
