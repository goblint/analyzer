// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Locking a mutex in a calloc-ed block makes mutexEvents split with an expression that Cilfacade.typeOf fails for.
#include <pthread.h>
#include <stdlib.h>

struct shared {
  int data;
  pthread_mutex_t mutex;
};

int data;

void *worker(void *arg) {
  struct shared *shared = arg;
  pthread_mutex_lock(&shared->mutex);
  shared->data++;
  data++; // NORACE
  pthread_mutex_unlock(&shared->mutex);
  return NULL;
}

int main(void) {
  int n = 5;
  int top;
  if (top > 0 && top < 100)
    n = top;
  struct shared *shared = calloc(sizeof(struct shared), 1);
  pthread_mutex_init(&shared->mutex, NULL);
  pthread_t ids[n];

  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, worker, shared);

  pthread_mutex_lock(&shared->mutex);
  shared->data++;
  pthread_mutex_unlock(&shared->mutex);

  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);

  return data; // NORACE
}
