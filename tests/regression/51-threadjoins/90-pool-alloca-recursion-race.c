// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// The recursive call allocates a shorter block at the same node, whose length must not be used for the longer one.
#include <pthread.h>
#include <alloca.h>

int data;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void run(int n, int recurse) {
  pthread_t *ids = alloca(n * sizeof(pthread_t));
  if (recurse) {
    run(2, 0);
    for (int i = 0; i < n; i++)
      pthread_create(&ids[i], NULL, worker, NULL);
    for (int i = 0; i < 2; i++)
      pthread_join(ids[i], NULL);
    data = 2; // RACE!
  }
}

int main(void) {
  run(10, 1);
  return 0;
}
