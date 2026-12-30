// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// The length may be overwritten through a pointer which is unknown to base.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

int data;
void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void run(int argc, char **argv, int n) {
  int *pointer = argc > 1 ? *(int **) argv : &n;
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  int all = n;
  *pointer = 1; // n may no longer be the length
  for (int i = 0; i < all; i++)
    pthread_create(&ids[i], NULL, worker, NULL);
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  data = 2; // RACE!
}

int main(int argc, char **argv) {
  int n;
  if (n > 0 && n < 100)
    run(argc, argv, n);
  return 0;
}
