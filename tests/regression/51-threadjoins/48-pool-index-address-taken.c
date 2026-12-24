// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval
#include <pthread.h>

int data;
pthread_mutex_t data_mutex = PTHREAD_MUTEX_INITIALIZER;

void *worker(void *arg) {
  pthread_mutex_lock(&data_mutex);
  data = 1; // NORACE
  pthread_mutex_unlock(&data_mutex);
  return NULL;
}

int main(void) {
  pthread_t ids[4];
  int i;
  int *p = &i;

  // Taking the address of the index is harmless as long as it does not escape.
  for (i = 0; i < 4; i++)
    pthread_create(&ids[i], NULL, worker, NULL);
  for (i = 0; i < 4; i++)
    pthread_join(ids[i], NULL);

  data = 2; // NORACE
  return 0;
}
