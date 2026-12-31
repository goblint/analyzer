// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Some thread in an allocated block may not be joined.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

int skip_last_data;
void *skip_last_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  skip_last_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void skip_last(int n) {
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, skip_last_worker, NULL);
  for (int i = 0; i < n - 1; i++)
    pthread_join(ids[i], NULL);
  skip_last_data = 2; // RACE!
}

int overwritten_data;
void *overwritten_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  overwritten_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void overwritten(int n) {
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, overwritten_worker, NULL);
  pthread_create(ids, NULL, overwritten_worker, NULL); // overwrites ids[0]
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  overwritten_data = 2; // RACE!
}

int changed_data;
void *changed_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  changed_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void changed(int n) {
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, changed_worker, NULL);
  n = 1; // no longer the number of elements
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  changed_data = 2; // RACE!
}

int offset_data;
void *offset_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  offset_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void offset(int n) {
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, offset_worker, NULL);
  pthread_t *rest = ids + 1;
  pthread_create(rest, NULL, offset_worker, NULL); // overwrites ids[1]
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  offset_data = 2; // RACE!
}

int multiple_data;
void *multiple_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  multiple_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void multiple(int n) {
  pthread_t *ids[2];
  for (int i = 0; i < 2; i++) {
    ids[i] = malloc(sizeof(pthread_t)); // one abstract block for several concrete ones
    pthread_create(ids[i], NULL, multiple_worker, NULL);
  }
  pthread_join(*ids[1], NULL);
  multiple_data = 2; // RACE!
}

int main(void) {
  int n = rand() % 100 + 2;
  skip_last(n);
  overwritten(n);
  changed(n);
  offset(n);
  multiple(n);
  return 0;
}
