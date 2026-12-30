// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Writes through unknown pointers only affect what is stored at that time. Reduced from kt_pipeline and kt_for of klib.
#include <pthread.h>
#include <alloca.h>
#include <string.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
char **lines;

struct task {
  void *data;
};

struct worker {
  struct task *task;
};

int data;
void *inner(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void run(int n, void *arg) {
  struct task task;
  task.data = arg; // unknown, but cannot be the address of ids, which is only in local variables
  struct worker *workers = alloca(n * sizeof(struct worker));
  pthread_t *ids = alloca(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    workers[i].task = &task;
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, inner, &workers[i]);
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
}

void *outer(void *arg) {
  int steps;
  while (steps--) {
    char **unknown = *(char ***) lines;
    unknown[0] = strdup("line");
    run(4, unknown);
  }
  return NULL;
}

int main(int argc, char **argv) {
  lines = argv;
  int n;
  if (n > 0 && n < 100) {
    pthread_t ids[n];
    for (int i = 0; i < n; i++)
      pthread_create(&ids[i], NULL, outer, NULL);
    for (int i = 0; i < n; i++)
      pthread_join(ids[i], NULL);
    data = 2; // NORACE
  }
  return 0;
}
