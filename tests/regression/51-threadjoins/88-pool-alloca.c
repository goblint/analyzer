// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// The thread handles are allocated on the stack, as in kt_for from klib.
#include <pthread.h>
#include <alloca.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

struct task {
  int n;
};

struct worker {
  struct task *task;
  int index;
};

int data;
void *worker(void *arg) {
  struct worker *worker = arg;
  pthread_mutex_lock(&mutex);
  data = worker->index + worker->task->n; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void run(int n) {
  struct task task;
  task.n = n;
  struct worker *workers = alloca(n * sizeof(struct worker));
  pthread_t *ids = alloca(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++) {
    workers[i].task = &task;
    workers[i].index = i;
  }
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, worker, &workers[i]);
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  data = 2; // NORACE
}

int single_data;
void *single_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  single_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void single(void) {
  pthread_t *id = __builtin_alloca(sizeof(pthread_t));
  pthread_create(id, NULL, single_worker, NULL);
  pthread_join(*id, NULL);
  single_data = 2; // NORACE
}

int main(void) {
  int n;
  if (n > 0 && n < 100)
    run(n);
  single();
  return 0;
}
