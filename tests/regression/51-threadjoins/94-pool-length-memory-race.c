// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// The number of threads is in memory and changes before joining the threads.
#include <pthread.h>
#include <stdlib.h>
#include <string.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

struct pool {
  int size;
  pthread_t *ids;
};

int own_data;
void *own_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  own_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void own(int n) {
  struct pool *pool = calloc(2, sizeof(struct pool));
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  pool->size = n;
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, own_worker, NULL);
  pool->size = 2;
  for (int i = 0; i < pool->size; i++)
    pthread_join(ids[i], NULL);
  own_data = 2; // RACE!
}

int alias_data;
void *alias_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  alias_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void alias(int n) {
  struct pool *pool = calloc(2, sizeof(struct pool));
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  pool->size = n;
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, alias_worker, NULL);
  int *size = &pool->size;
  *size = 2;
  for (int i = 0; i < pool->size; i++)
    pthread_join(ids[i], NULL);
  alias_data = 2; // RACE!
}

int library_data;
void *library_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  library_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void library(int n) {
  struct pool *pool = calloc(2, sizeof(struct pool));
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  pool->size = n;
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, library_worker, NULL);
  memset(pool, 0, sizeof(struct pool));
  for (int i = 0; i < pool->size; i++)
    pthread_join(ids[i], NULL);
  library_data = 2; // RACE!
}

int unknown_data;
void *unknown_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  unknown_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

struct pool *global_pool;
extern void unknown_function(void);

void unknown(int n) {
  struct pool *pool = calloc(2, sizeof(struct pool));
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  pool->size = n;
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, unknown_worker, NULL);
  global_pool = pool;
  unknown_function();
  for (int i = 0; i < pool->size; i++)
    pthread_join(ids[i], NULL);
  unknown_data = 2; // RACE!
}

int thread_data;
void *thread_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  thread_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *thread_changer(void *arg) {
  struct pool *pool = arg;
  pool->size = 2;
  return NULL;
}

void thread(int n) {
  struct pool *pool = calloc(2, sizeof(struct pool));
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  pool->size = n;
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, thread_worker, NULL);
  pthread_t changer;
  pthread_create(&changer, NULL, thread_changer, pool);
  pthread_join(changer, NULL);
  for (int i = 0; i < pool->size; i++)
    pthread_join(ids[i], NULL);
  thread_data = 2; // RACE!
}

int other_data;
void *other_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  other_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void other(int n) {
  struct pool *pool = calloc(2, sizeof(struct pool));
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  pool->size = n;
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, other_worker, NULL);
  pool = pool + 1;
  for (int i = 0; i < pool->size; i++)
    pthread_join(ids[i], NULL);
  other_data = 2; // RACE!
}

int truncated_data;
void *truncated_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  truncated_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void truncated(int n) {
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  unsigned char size = n; // may be less than n
  unsigned char *copy = malloc(sizeof(unsigned char));
  *copy = size;
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, truncated_worker, NULL);
  for (int i = 0; i < *copy; i++)
    pthread_join(ids[i], NULL);
  truncated_data = 2; // RACE!
}

int main(void) {
  int n;
  if (n > 0 && n < 1000) {
    unknown(n);
    own(n);
    alias(n);
    library(n);
    thread(n);
    other(n);
    truncated(n);
  }
  return 0;
}
