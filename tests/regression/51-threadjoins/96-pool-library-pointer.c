// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Library functions which return pointers get pointers from memory unknown to base, as in klib.
#include <pthread.h>
#include <alloca.h>
#include <stdio.h>
#include <string.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

int data;
void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int single_data;
void *single_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  single_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void single(char **argv) {
  pthread_t id;
  pthread_create(&id, NULL, single_worker, NULL);
  char *end = strchr(argv[2], 0); // also while the handle is tracked
  pthread_join(id, NULL);
  single_data = 2; // NORACE
}

int main(int argc, char **argv) {
  FILE *file = fopen(argv[1], "r");
  int n;
  if (n > 0 && n < 100) {
    pthread_t *ids = alloca(n * sizeof(pthread_t));
    for (int i = 0; i < n; i++)
      pthread_create(&ids[i], NULL, worker, NULL);
    for (int i = 0; i < n; i++)
      pthread_join(ids[i], NULL);
  }
  data = 2; // NORACE
  single(argv);
  return 0;
}
