// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval
// Some thread in a variable-length array may not be joined.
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
  pthread_t ids[n];
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, skip_last_worker, NULL);
  for (int i = 0; i < n - 1; i++)
    pthread_join(ids[i], NULL);
  skip_last_data = 2; // RACE!
}

int skip_first_data;
void *skip_first_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  skip_first_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void skip_first(int n) {
  pthread_t ids[n];
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, skip_first_worker, NULL);
  for (int i = n - 1; i > 0; i--)
    pthread_join(ids[i], NULL);
  skip_first_data = 2; // RACE!
}

int other_bound_data;
void *other_bound_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  other_bound_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void other_bound(int n, int k) {
  pthread_t ids[n];
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, other_bound_worker, NULL);
  for (int i = 0; i < k; i++)
    pthread_join(ids[i], NULL);
  other_bound_data = 2; // RACE!
}

int changed_data;
void *changed_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  changed_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void changed(int n) {
  pthread_t ids[n];
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, changed_worker, NULL);
  n = 1; // no longer the length of ids
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  changed_data = 2; // RACE!
}

int changed_pointer_data;
void *changed_pointer_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  changed_pointer_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void changed_pointer(int n) {
  int *p = &n;
  pthread_t ids[n];
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, changed_pointer_worker, NULL);
  *p = 1; // no longer the length of ids
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  changed_pointer_data = 2; // RACE!
}

int narrowed_data;
void *narrowed_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  narrowed_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void narrowed(size_t n) {
  pthread_t ids[n];
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, narrowed_worker, NULL);
  for (int i = 0; i < (signed char) n; i++)
    pthread_join(ids[i], NULL);
  narrowed_data = 2; // RACE!
}

int redeclared_data;
void *redeclared_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  redeclared_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void redeclared(void) {
  for (int k = 0;; k++) {
    int n = rand() % 100 + 1;
    pthread_t ids[n]; // handles of the previous iteration are lost
    if (k == 1)
      break;
    for (int i = 0; i < n; i++)
      pthread_create(&ids[i], NULL, redeclared_worker, NULL);
  }
  redeclared_data = 2; // RACE!
}

int main(void) {
  int n = rand() % 1000 + 1;
  skip_last(n);
  skip_first(n);
  other_bound(n, rand() % n + 1);
  changed(n);
  changed_pointer(n);
  narrowed(n);
  redeclared();
  return 0;
}
