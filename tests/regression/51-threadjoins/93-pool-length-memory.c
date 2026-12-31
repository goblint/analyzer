// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// The number of threads is in memory, which other threads may only read.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

// as kt_forpool in klib
struct pool {
  int size;
  int pending;
  pthread_t *ids;
  struct worker *workers;
};

struct worker {
  struct pool *pool;
  int index;
};

int field_data;
void *field_worker(void *arg) {
  struct worker *self = arg;
  struct pool *pool = self->pool;
  pthread_mutex_lock(&mutex);
  pool->pending--;
  field_data = pool->size; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

struct pool *field_create(int n) {
  struct pool *pool = calloc(1, sizeof(struct pool));
  pool->size = pool->pending = n;
  pool->ids = calloc(pool->size, sizeof(pthread_t));
  pool->workers = calloc(pool->size, sizeof(struct worker));
  for (int i = 0; i < pool->size; i++)
    pool->workers[i].pool = pool;
  for (int i = 0; i < pool->size; i++)
    pthread_create(&pool->ids[i], NULL, field_worker, &pool->workers[i]);
  return pool;
}

void field_join(struct pool *pool) {
  for (int i = 0; i < pool->size; i++)
    pthread_join(pool->ids[i], NULL);
}

void field(int n) {
  struct pool *pool = field_create(n);
  field_join(pool);
  field_data = 2; // NORACE
}

int global_size;

int global_data;
void *global_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  global_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void global(int n) {
  global_size = n;
  pthread_t *ids = malloc(global_size * sizeof(pthread_t));
  for (int i = 0; i < global_size; i++)
    pthread_create(&ids[i], NULL, global_worker, NULL);
  for (int i = global_size - 1; i >= 0; i--)
    pthread_join(ids[i], NULL);
  global_data = 2; // NORACE
}

int copied_data;
void *copied_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  copied_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void copied(int n) {
  struct pool pool;
  pool.ids = malloc(n * sizeof(pthread_t));
  pool.size = n; // the length is copied to the field
  for (int i = 0; i < n; i++)
    pthread_create(&pool.ids[i], NULL, copied_worker, NULL);
  n = 0;
  pool.pending = 0;
  for (int i = 0; i < pool.size; i++)
    pthread_join(pool.ids[i], NULL);
  copied_data = 2; // NORACE
}

int main(void) {
  int n;
  if (n > 0 && n < 100) {
    field(n);
    global(n);
    copied(n);
  }
  return 0;
}
