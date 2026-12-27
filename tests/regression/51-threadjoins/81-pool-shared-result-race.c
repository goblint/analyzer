// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Threads change their own handles through pointers which base does not know.
#include <pthread.h>
#include <stdlib.h>
#include <string.h>
#include <stddef.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

struct worker {
  int number;
  int result;
  char name[8];
  pthread_t id;
};

pthread_t extra;

void *other(void *arg) {
  return NULL;
}

int result_data;
void *result_worker(void *arg) {
  struct worker *self = arg;
  char *end = strchr(self->name, 0); // base does not know what this points to
  ((struct worker *) (end - offsetof(struct worker, name)))->id = extra;
  pthread_mutex_lock(&mutex);
  result_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void result(int n) {
  struct worker *workers = malloc(n * sizeof(struct worker));
  pthread_create(&extra, NULL, other, NULL);
  for (int i = 0; i < n; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, result_worker, &workers[i]);
  }
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);
  result_data = 2; // RACE!
}

int main(void) {
  int n = rand() % 100 + 2;
  result(n);
  return 0;
}
