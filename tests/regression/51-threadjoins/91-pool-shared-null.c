// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// The pointer through which the threads write may be null according to base. This does not make it point to the handles.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

struct pool {
  int pending;
  int counts[4];
};

struct worker {
  struct pool *pool;
  pthread_t id;
};

int null_data;
void *null_worker(void *arg) {
  struct worker *self = arg;
  struct pool *pool = self->pool; // zero according to calloc or the pool
  pthread_mutex_lock(&mutex);
  pool->pending--;
  *(pool->counts + 1) = 1;
  null_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void null(int n) {
  struct pool *pool = calloc(1, sizeof(struct pool));
  struct worker *workers = calloc(n, sizeof(struct worker));
  for (int i = 0; i < n; i++)
    workers[i].pool = pool;
  for (int i = 0; i < n; i++)
    pthread_create(&workers[i].id, NULL, null_worker, &workers[i]);
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);
  null_data = 2; // NORACE
}

int main(void) {
  int n;
  if (n > 0 && n < 100)
    null(n);
  return 0;
}
