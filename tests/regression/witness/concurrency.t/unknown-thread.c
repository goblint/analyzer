#include <pthread.h>
#include <stddef.h>

int counter;
pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;

void *rogue(void *arg) {
  counter++; // without m
  return NULL;
}

void *worker(void *arg) {
  pthread_mutex_lock(&m);
  counter++;
  pthread_mutex_unlock(&m);
  return NULL;
}

int main() {
  pthread_t t1, t2, t3;
  long x = (long)&rogue;
  pthread_create(&t1, NULL, worker, NULL);
  pthread_create(&t2, NULL, worker, NULL);
  pthread_create(&t3, NULL, (void *(*)(void *))x, NULL); // Goblint does not know the function
  return 0;
}
