// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Another thread changes a handle through a pointer which base does not know.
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

int found_data;
void *found_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  found_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *found_name;

void *found_changer(void *arg) {
  struct worker *worker = (struct worker *) ((char *) found_name - offsetof(struct worker, name));
  worker->id = extra;
  return NULL;
}

void found(void) {
  struct worker worker;
  strcpy(worker.name, "worker");
  found_name = strchr(worker.name, 'w'); // base does not know what this points to
  pthread_create(&extra, NULL, other, NULL);
  pthread_create(&worker.id, NULL, found_worker, NULL);
  pthread_t changer;
  pthread_create(&changer, NULL, found_changer, NULL);
  pthread_join(changer, NULL);
  pthread_join(worker.id, NULL);
  found_data = 2; // RACE!
}

int main(void) {
  found();
  return 0;
}
