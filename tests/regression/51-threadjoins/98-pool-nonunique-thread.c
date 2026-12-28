// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Each thread of a pool allocates, creates and joins its own pool, as the workers of kt_pipeline from klib do with kt_for.
#include <pthread.h>
#include <alloca.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

#define POOL(ids, n, f) \
  for (int i = 0; i < n; i++) \
    pthread_create(&ids[i], NULL, f, NULL); \
  for (int i = 0; i < n; i++) \
    pthread_join(ids[i], NULL);

int alloca_data;
void *alloca_inner(void *arg) {
  pthread_mutex_lock(&mutex);
  alloca_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void run_inner(int n) {
  pthread_t *ids = alloca(n * sizeof(pthread_t));
  POOL(ids, n, alloca_inner)
}

void *alloca_outer(void *arg) {
  run_inner(4);
  pthread_exit(NULL);
}

int malloc_data;
void *malloc_inner(void *arg) {
  pthread_mutex_lock(&mutex);
  malloc_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *malloc_outer(void *arg) {
  int n = 4;
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  POOL(ids, n, malloc_inner)
  free(ids);
  return NULL;
}

int main(void) {
  int n;
  if (n > 0 && n < 100) {
    pthread_t *ids = alloca(n * sizeof(pthread_t));
    POOL(ids, n, alloca_outer)
    alloca_data = 2; // NORACE
    pthread_t *ids2 = alloca(n * sizeof(pthread_t));
    POOL(ids2, n, malloc_outer)
    malloc_data = 2; // NORACE
  }
  return 0;
}
