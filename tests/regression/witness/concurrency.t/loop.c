#include <pthread.h>
#include <stdlib.h>

#define CHECK(call) do { if ((call) != 0) abort(); } while (0)

static pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;
static int data; // initialized without the lock right before the loop

static void *worker(void *arg) {
  pthread_mutex_lock(&m);
  data++;
  pthread_mutex_unlock(&m);
  return arg;
}

int main(void) {
  pthread_t t;
  data = 0;
  while (1) {
    CHECK(pthread_create(&t, NULL, worker, NULL));
    pthread_mutex_lock(&m);
    data++;
    pthread_mutex_unlock(&m);
  }
}
