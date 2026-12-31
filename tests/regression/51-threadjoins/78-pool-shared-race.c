// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Another thread changes a handle, so some thread may not be joined.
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

int own_data;
void *own_worker(void *arg) {
  struct worker *self = arg;
  pthread_t id;
  pthread_create(&id, NULL, other, NULL);
  self->id = id; // overwrites its own handle
  pthread_mutex_lock(&mutex);
  own_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void own(int n) {
  struct worker *workers = malloc(n * sizeof(struct worker));
  for (int i = 0; i < n; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, own_worker, &workers[i]);
  }
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);
  own_data = 2; // RACE!
}

int neighbour_data;
void *neighbour_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  neighbour_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *neighbour_changer(void *arg) {
  struct worker *worker = arg;
  worker->id = extra;
  return NULL;
}

void neighbour(void) {
  struct worker workers[4];
  pthread_create(&extra, NULL, other, NULL);
  for (int i = 0; i < 4; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, neighbour_worker, &workers[i]);
  }
  pthread_t changer;
  pthread_create(&changer, NULL, neighbour_changer, &workers[1]);
  pthread_join(changer, NULL);
  for (int i = 0; i < 4; i++)
    pthread_join(workers[i].id, NULL);
  neighbour_data = 2; // RACE!
}

int container_data;
void *container_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  container_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *container_changer(void *arg) {
  struct worker *worker = (struct worker *) ((char *) arg - offsetof(struct worker, name));
  worker->id = extra;
  return NULL;
}

void container(int n) {
  struct worker *workers = malloc(n * sizeof(struct worker));
  pthread_create(&extra, NULL, other, NULL);
  for (int i = 0; i < n; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, container_worker, &workers[i]);
  }
  pthread_t changer;
  pthread_create(&changer, NULL, container_changer, workers[1].name);
  pthread_join(changer, NULL);
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);
  container_data = 2; // RACE!
}

int copy_data;
void *copy_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  copy_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *copy_changer(void *arg) {
  struct worker worker = { .id = extra };
  memcpy(arg, &worker, sizeof(worker));
  return NULL;
}

void copy(int n) {
  struct worker *workers = malloc(n * sizeof(struct worker));
  pthread_create(&extra, NULL, other, NULL);
  for (int i = 0; i < n; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, copy_worker, &workers[i]);
  }
  pthread_t changer;
  pthread_create(&changer, NULL, copy_changer, &workers[1]);
  pthread_join(changer, NULL);
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);
  copy_data = 2; // RACE!
}

int created_data;
void *created_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  created_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *created_changer(void *arg) {
  struct worker *worker = arg;
  pthread_create(&worker->id, NULL, other, NULL);
  return NULL;
}

void created(int n) {
  struct worker *workers = malloc(n * sizeof(struct worker));
  for (int i = 0; i < n; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, created_worker, &workers[i]);
  }
  pthread_t changer;
  pthread_create(&changer, NULL, created_changer, &workers[1]);
  pthread_join(changer, NULL);
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);
  created_data = 2; // RACE!
}

int global_data;
void *global_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  global_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

pthread_t global_ids[4];

void *global_changer(void *arg) {
  global_ids[1] = extra;
  return NULL;
}

void global(void) {
  pthread_create(&extra, NULL, other, NULL);
  for (int i = 0; i < 4; i++)
    pthread_create(&global_ids[i], NULL, global_worker, NULL);
  pthread_t changer;
  pthread_create(&changer, NULL, global_changer, NULL);
  pthread_join(changer, NULL);
  for (int i = 0; i < 4; i++)
    pthread_join(global_ids[i], NULL);
  global_data = 2; // RACE!
}

int published_data;
void *published_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  published_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

struct worker published_dummy;
struct worker *published_pointer = &published_dummy; // base would consider NULL->id to be unknown

void *published_changer(void *arg) {
  published_pointer->id = extra;
  return NULL;
}

void published(int n) {
  struct worker *workers = malloc(n * sizeof(struct worker));
  pthread_create(&extra, NULL, other, NULL);
  for (int i = 0; i < n; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, published_worker, &workers[i]);
  }
  published_pointer = &workers[1];
  pthread_t changer;
  pthread_create(&changer, NULL, published_changer, NULL);
  pthread_join(changer, NULL);
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);
  published_data = 2; // RACE!
}

int escaped_data;
void *escaped_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  escaped_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

pthread_t *escaped_id;

void *escaped_changer(void *arg) {
  *escaped_id = extra;
  return NULL;
}

void escaped(void) {
  pthread_t id;
  pthread_create(&extra, NULL, other, NULL);
  pthread_create(&id, NULL, escaped_worker, NULL);
  escaped_id = &id; // only accessible to other threads from here on
  pthread_t changer;
  pthread_create(&changer, NULL, escaped_changer, NULL);
  pthread_join(changer, NULL);
  pthread_join(id, NULL);
  escaped_data = 2; // RACE!
}

int returned_data;
void *returned_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  returned_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

struct worker returned_dummy;
struct worker *returned_workers = &returned_dummy;

void *returned_changer(void *arg) {
  returned_workers->id = extra;
  return NULL;
}

struct worker *returned_start(int n) {
  struct worker *workers = malloc(n * sizeof(struct worker));
  for (int i = 0; i < n; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, returned_worker, NULL);
  }
  return workers;
}

void returned(int n) {
  pthread_create(&extra, NULL, other, NULL);
  returned_workers = returned_start(n);
  struct worker *workers = returned_workers;
  pthread_t changer;
  pthread_create(&changer, NULL, returned_changer, NULL);
  pthread_join(changer, NULL);
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);
  returned_data = 2; // RACE!
}

int instances_data;
void *instances_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  instances_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *instances_owner(void *arg) {
  pthread_t *first = arg;
  pthread_t id;
  if (first)
    *first = extra; // changes [id] of the first instance
  else {
    pthread_create(&id, NULL, instances_worker, NULL);
    pthread_t second;
    pthread_create(&second, NULL, instances_owner, &id);
    pthread_join(second, NULL);
    pthread_join(id, NULL);
  }
  return NULL;
}

void instances(void) {
  pthread_create(&extra, NULL, other, NULL);
  pthread_t owner;
  pthread_create(&owner, NULL, instances_owner, NULL);
  pthread_join(owner, NULL);
  instances_data = 2; // RACE!
}

int main(void) {
  int n = rand() % 100 + 2;
  own(n);
  neighbour();
  container(n);
  copy(n);
  created(n);
  global();
  published(n);
  escaped();
  returned(n);
  instances();
  return 0;
}
