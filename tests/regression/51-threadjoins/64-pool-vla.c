// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval
// All threads in a variable-length array are joined.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

int forward_data;
void *forward_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  forward_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void forward(int n) {
  pthread_t ids[n];
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, forward_worker, NULL);
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  forward_data = 2; // NORACE
}

int reverse_data;
void *reverse_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  reverse_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void reverse(int n) {
  pthread_t ids[n];
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, reverse_worker, NULL);
  for (int i = n - 1; i >= 0; i--)
    pthread_join(ids[i], NULL);
  reverse_data = 2; // NORACE
}

int both_reverse_data;
void *both_reverse_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  both_reverse_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void both_reverse(int n) {
  pthread_t ids[n];
  for (int i = n - 1; i >= 0; i--)
    pthread_create(&ids[i], NULL, both_reverse_worker, NULL);
  for (int i = n - 1; i >= 0; i--)
    pthread_join(ids[i], NULL);
  both_reverse_data = 2; // NORACE
}

int size_data;
void *size_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  size_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void size(size_t n) {
  pthread_t ids[n];
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, size_worker, NULL);
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  size_data = 2; // NORACE
}

int expression_data;
void *expression_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  expression_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void expression(int n) {
  pthread_t ids[n + 1];
  for (int i = 0; i < n + 1; i++)
    pthread_create(&ids[i], NULL, expression_worker, NULL);
  for (int i = 0; i < n + 1; i++)
    pthread_join(ids[i], NULL);
  expression_data = 2; // NORACE
}

int redeclared_data;
void *redeclared_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  redeclared_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void redeclared(void) {
  for (int k = 0; k < 3; k++) {
    int n = rand() % 100 + 1;
    pthread_t ids[n];
    for (int i = 0; i < n; i++)
      pthread_create(&ids[i], NULL, redeclared_worker, NULL);
    for (int i = 0; i < n; i++)
      pthread_join(ids[i], NULL);
  }
  redeclared_data = 2; // NORACE
}

int main(void) {
  int n = rand() % 100 + 1;
  forward(n);
  reverse(n);
  both_reverse(n);
  size(n);
  expression(n);
  redeclared();
  return 0;
}
