#include <pthread.h>
#include <stdlib.h>

#define CHECK(call) do { if ((call) != 0) abort(); } while (0)

static pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;
static int counter;
static int late;

static void *worker(void *arg) {
  pthread_mutex_lock(&m);
  counter++;
  late++;
  pthread_mutex_unlock(&m);
  return NULL;
}

int main(void) {
  pthread_t a, b;
  counter = 1; // single-threaded before the epoch
  CHECK(pthread_create(&a, NULL, worker, NULL));
  CHECK(pthread_create(&b, NULL, worker, NULL));
  CHECK(pthread_join(a, NULL));
  CHECK(pthread_join(b, NULL)); late = 0; // single-threaded again, but still in the epoch
  counter = 0; // single-threaded after the epoch
  return late + counter;
}
