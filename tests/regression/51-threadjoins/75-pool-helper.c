// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Pools are created and joined by helper functions.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void join_all(pthread_t *ids, int count) {
  for (int i = 0; i < count; i++)
    pthread_join(ids[i], NULL);
}

int heap_data;
void *heap_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  heap_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void heap_create(pthread_t *ids, int count) {
  for (int i = 0; i < count; i++)
    pthread_create(&ids[i], NULL, heap_worker, NULL);
}

void heap(int n) {
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  heap_create(ids, n);
  join_all(ids, n);
  heap_data = 2; // NORACE
}

int fixed_data;
void *fixed_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  fixed_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void fixed_create(pthread_t *ids, int count) {
  for (int i = 0; i < count; i++)
    pthread_create(&ids[i], NULL, fixed_worker, NULL);
}

void fixed(void) {
  pthread_t ids[4];
  fixed_create(ids, 4);
  join_all(ids, 4);
  fixed_data = 2; // NORACE
}

int variable_data;
void *variable_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  variable_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void variable(int n) {
  pthread_t ids[n];
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, variable_worker, NULL);
  join_all(ids, n);
  variable_data = 2; // NORACE
}

int returned_data;
void *returned_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  returned_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

pthread_t *returned_create(int count) {
  pthread_t *ids = malloc(count * sizeof(pthread_t));
  for (int i = 0; i < count; i++)
    pthread_create(&ids[i], NULL, returned_worker, NULL);
  return ids;
}

void returned(int n) {
  pthread_t *ids = returned_create(n); // allocated for count elements, which is n
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  returned_data = 2; // NORACE
}

int value_data;
void *value_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  value_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void value_join(pthread_t id) {
  pthread_join(id, NULL);
}

void value(int n) {
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, value_worker, NULL);
  for (int i = 0; i < n; i++)
    value_join(ids[i]);
  value_data = 2; // NORACE
}

int embedded_data;
void *embedded_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  embedded_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

struct pool {
  int size;
  pthread_t ids[4];
};

void embedded_create(struct pool *pool) {
  pool->size = 4;
  for (int i = 0; i < 4; i++)
    pthread_create(&pool->ids[i], NULL, embedded_worker, NULL);
}

void embedded_join(struct pool *pool) {
  for (int i = 0; i < 4; i++)
    pthread_join(pool->ids[i], NULL);
}

void embedded(void) {
  struct pool pool;
  embedded_create(&pool);
  embedded_join(&pool);
  embedded_data = 2; // NORACE
}

int main(void) {
  int n = rand() % 100 + 2;
  heap(n);
  fixed();
  variable(n);
  returned(n);
  value(n);
  embedded();
  return 0;
}
