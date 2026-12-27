// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Thread handles are stored in structs together with other data.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

struct worker {
  int number;
  pthread_t id;
};

int heap_data;
void *heap_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  heap_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void heap(int n) {
  struct worker *workers = malloc(n * sizeof(struct worker));
  for (int i = 0; i < n; i++) {
    workers[i].number = i; // does not change any handle
    pthread_create(&workers[i].id, NULL, heap_worker, NULL);
  }
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);
  heap_data = 2; // NORACE
}

int fixed_data;
void *fixed_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  fixed_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void fixed(void) {
  struct worker workers[4];
  for (int i = 0; i < 4; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, fixed_worker, NULL);
  }
  int sum = 0;
  for (int i = 0; i < 4; i++) {
    pthread_join(workers[i].id, NULL);
    sum += workers[i].number;
  }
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
  struct worker workers[n];
  for (int i = 0; i < n; i++)
    pthread_create(&workers[i].id, NULL, variable_worker, NULL);
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);
  variable_data = 2; // NORACE
}

int single_data;
void *single_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  single_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void single(void) {
  struct worker worker;
  worker.number = 0;
  pthread_create(&worker.id, NULL, single_worker, NULL);
  worker.number = 1;
  pthread_join(worker.id, NULL);
  single_data = 2; // NORACE
}

int array_data;
void *array_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  array_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void array(void) {
  struct { int size; pthread_t ids[4]; } pool; // array in a struct
  pool.size = 4;
  for (int i = 0; i < 4; i++)
    pthread_create(&pool.ids[i], NULL, array_worker, NULL);
  for (int i = 0; i < 4; i++)
    pthread_join(pool.ids[i], NULL);
  array_data = 2; // NORACE
}

int pair_data;
void *pair_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  pair_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void pair(int n) {
  struct { pthread_t first; pthread_t second; } *pairs = malloc(n * sizeof(*pairs));
  for (int i = 0; i < n; i++) {
    pthread_create(&pairs[i].first, NULL, pair_worker, NULL);
    pthread_create(&pairs[i].second, NULL, pair_worker, NULL);
  }
  for (int i = 0; i < n; i++)
    pthread_join(pairs[i].first, NULL);
  for (int i = 0; i < n; i++)
    pthread_join(pairs[i].second, NULL);
  pair_data = 2; // NORACE
}

int main(void) {
  int n = rand() % 100 + 2;
  heap(n);
  fixed();
  variable(n);
  single();
  array();
  pair(n);
  return 0;
}
