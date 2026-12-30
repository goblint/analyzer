#include <pthread.h>
#include <stddef.h>

int counter;
pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;

void increment(void) {
  counter++; // without m
}

void *worker(void *arg) {
  void (*f)(void *) = (void (*)(void *))increment;
  f(NULL); // one argument too many: Goblint ignores the call
  pthread_mutex_lock(&m);
  counter++;
  pthread_mutex_unlock(&m);
  return NULL;
}

int main() {
  pthread_t t1, t2;
  pthread_create(&t1, NULL, worker, NULL);
  pthread_create(&t2, NULL, worker, NULL);
  return 0;
}
