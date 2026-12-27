// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Some thread whose handle is stored in a struct may not be joined.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

struct worker {
  int number;
  pthread_t id;
};

void *other(void *arg) {
  return NULL;
}

int one_field_data;
void *one_field_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  one_field_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void one_field(int n) {
  struct { pthread_t first; pthread_t second; } *pairs = malloc(n * sizeof(*pairs));
  for (int i = 0; i < n; i++) {
    pthread_create(&pairs[i].first, NULL, one_field_worker, NULL);
    pthread_create(&pairs[i].second, NULL, one_field_worker, NULL);
  }
  for (int i = 0; i < n; i++)
    pthread_join(pairs[i].first, NULL);
  one_field_data = 2; // RACE!
}

int copied_data;
void *copied_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  copied_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void copied(void) {
  struct worker workers[3];
  struct worker extra;
  pthread_create(&extra.id, NULL, other, NULL);
  for (int i = 0; i < 3; i++)
    pthread_create(&workers[i].id, NULL, copied_worker, NULL);
  workers[1] = extra; // overwrites the handle
  for (int i = 0; i < 3; i++)
    pthread_join(workers[i].id, NULL);
  copied_data = 2; // RACE!
}

int overlapping_data;
void *overlapping_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  overlapping_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void overlapping(void) {
  union {
    struct { pthread_t id; } first;
    struct { pthread_t id; } second;
  } handle;
  pthread_create(&handle.first.id, NULL, overlapping_worker, NULL);
  pthread_create(&handle.second.id, NULL, overlapping_worker, NULL); // same location
  pthread_join(handle.first.id, NULL);
  overlapping_data = 2; // RACE!
}

int view_data;
void *view_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  view_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void view(int n) {
  struct view { pthread_t first; pthread_t second; };
  struct worker *workers = malloc(n * sizeof(struct worker));
  pthread_t extra;
  pthread_create(&extra, NULL, other, NULL);
  for (int i = 0; i < n; i++)
    pthread_create(&workers[i].id, NULL, view_worker, NULL);
  ((struct view *)workers)->second = extra; // overwrites workers[0].id
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);
  view_data = 2; // RACE!
}

int bytes_data;
void *bytes_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  bytes_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void bytes(void) {
  struct worker workers[20];
  pthread_t extra;
  pthread_create(&extra, NULL, other, NULL);
  for (int i = 0; i < 20; i++)
    pthread_create(&workers[i].id, NULL, bytes_worker, NULL);
  struct worker *second = (struct worker *)((char *)workers + sizeof(struct worker)); // workers[1], not workers[sizeof(struct worker)]
  pthread_create(&second->id, NULL, bytes_worker, NULL);
  for (int i = 0; i < 20; i++)
    pthread_join(workers[i].id, NULL);
  bytes_data = 2; // RACE!
}

int main(void) {
  int n = rand() % 100 + 2;
  one_field(n);
  copied();
  overlapping();
  view(n);
  bytes();
  return 0;
}
