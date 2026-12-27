// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1 --enable sem.malloc.fail
// All threads in an allocated block are joined.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

int forward_data;
void *forward_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  forward_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void forward(int n) {
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, forward_worker, NULL);
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  free(ids);
  forward_data = 2; // NORACE
}

int reverse_data;
void *reverse_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  reverse_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void reverse(int n) {
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, reverse_worker, NULL);
  for (int i = n - 1; i >= 0; i--)
    pthread_join(ids[i], NULL);
  reverse_data = 2; // NORACE
}

int alias_data;
void *alias_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  alias_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void alias(int n) {
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, alias_worker, NULL);
  pthread_t *copy = ids;
  for (int i = 0; i < n; i++)
    pthread_join(copy[i], NULL);
  alias_data = 2; // NORACE
}

int constant_data;
void *constant_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  constant_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void constant(int n) {
  pthread_t *ids = malloc(4 * sizeof(pthread_t));
  for (int i = 0; i < 4; i++)
    pthread_create(&ids[i], NULL, constant_worker, NULL);
  for (int i = 0; i < 4; i++)
    pthread_join(ids[i], NULL);
  constant_data = 2; // NORACE
}

int member_data;
void *member_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  member_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void member(int n) {
  struct { pthread_t *ids; } pool;
  pool.ids = malloc(n * sizeof(*pool.ids));
  for (int i = 0; i < n; i++)
    pthread_create(&pool.ids[i], NULL, member_worker, NULL);
  for (int i = 0; i < n; i++)
    pthread_join(pool.ids[i], NULL);
  member_data = 2; // NORACE
}

int single_data;
void *single_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  single_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void single(int n) {
  pthread_t *id = malloc(sizeof(pthread_t));
  pthread_create(id, NULL, single_worker, NULL);
  pthread_join(*id, NULL);
  single_data = 2; // NORACE
}

int main(void) {
  int n = rand() - 10; // the allocation fails if this is negative
  forward(n);
  reverse(n);
  alias(n);
  constant(n);
  member(n);
  single(n);
  return 0;
}
