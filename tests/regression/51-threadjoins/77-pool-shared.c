// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Other threads can access the memory which contains the thread handles, but do not change them.
#include <pthread.h>
#include <stdlib.h>
#include <string.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

struct worker {
  int number;
  int result;
  char name[8];
  pthread_t id;
};

struct pool {
  pthread_mutex_t mutex;
  int stop;
  pthread_t *ids;
};

int heap_data;
void *heap_worker(void *arg) {
  struct worker *self = arg;
  self->result = self->number;
  pthread_mutex_lock(&mutex);
  heap_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void heap(int n) {
  struct worker *workers = malloc(n * sizeof(struct worker));
  for (int i = 0; i < n; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, heap_worker, &workers[i]);
  }
  int sum = 0;
  for (int i = 0; i < n; i++) {
    pthread_join(workers[i].id, NULL);
    sum += workers[i].result;
  }
  heap_data = 2; // NORACE
}

int fixed_data;
void *fixed_worker(void *arg) {
  struct worker *self = arg;
  self->result = self->number;
  pthread_mutex_lock(&mutex);
  fixed_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void fixed(void) {
  struct worker workers[4];
  for (int i = 0; i < 4; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, fixed_worker, &workers[i]);
  }
  for (int i = 0; i < 4; i++)
    pthread_join(workers[i].id, NULL);
  fixed_data = 2; // NORACE
}

int variable_data;
void *variable_worker(void *arg) {
  struct worker *self = arg;
  strcpy(self->name, "worker"); // library function which only changes the name
  pthread_mutex_lock(&mutex);
  variable_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void variable(int n) {
  struct worker workers[n];
  for (int i = 0; i < n; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, variable_worker, &workers[i]);
  }
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);
  variable_data = 2; // NORACE
}

int stopped_data;
void *stopped_worker(void *arg) {
  struct pool *pool = arg;
  pthread_mutex_lock(&pool->mutex);
  while (!pool->stop) {
    pthread_mutex_unlock(&pool->mutex);
    pthread_mutex_lock(&pool->mutex);
  }
  pthread_mutex_unlock(&pool->mutex);
  pthread_mutex_lock(&mutex);
  stopped_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void stopped(int n) {
  struct pool *pool = malloc(sizeof(struct pool));
  pthread_mutex_init(&pool->mutex, NULL);
  pool->stop = 0;
  pool->ids = malloc(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&pool->ids[i], NULL, stopped_worker, pool);
  pthread_mutex_lock(&pool->mutex);
  pool->stop = 1;
  pthread_mutex_unlock(&pool->mutex);
  for (int i = 0; i < n; i++)
    pthread_join(pool->ids[i], NULL);
  stopped_data = 2; // NORACE
}

int global_data;
void *global_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  global_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

pthread_t global_ids[4];

void global_start(void) {
  for (int i = 0; i < 4; i++)
    pthread_create(&global_ids[i], NULL, global_worker, NULL);
}

void global_stop(void) {
  for (int i = 0; i < 4; i++)
    pthread_join(global_ids[i], NULL);
}

void global(void) {
  global_start();
  global_stop();
  global_data = 2; // NORACE
}

int pointer_data;
void *pointer_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  pointer_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

pthread_t *pointer_ids;

void pointer(int n) {
  pointer_ids = malloc(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&pointer_ids[i], NULL, pointer_worker, NULL);
  for (int i = 0; i < n; i++)
    pthread_join(pointer_ids[i], NULL);
  pointer_data = 2; // NORACE
}

int integer_data;
void *integer_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  integer_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void integer(int n) {
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, integer_worker, (void *) (long) i); // does not make any memory accessible
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  integer_data = 2; // NORACE
}

int main(void) {
  int n = rand() % 100 + 2;
  heap(n);
  fixed();
  variable(n);
  stopped(n);
  global();
  pointer(n);
  integer(n);
  return 0;
}
