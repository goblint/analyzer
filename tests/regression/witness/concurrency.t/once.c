#include <pthread.h>
#include <stdlib.h>

#define CHECK(call) do { if ((call) != 0) abort(); } while (0)

static pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;
static pthread_once_t once = PTHREAD_ONCE_INIT;
static int config; // initialized without the lock by init

static void init(void) {
  config = 1;
}

static void *worker(void *arg) {
  pthread_mutex_lock(&m);
  config++;
  pthread_mutex_unlock(&m);
  return arg;
}

int main(void) {
  pthread_t t;
  init();
  pthread_once(&once, init); // calls init again
  CHECK(pthread_create(&t, NULL, worker, NULL));
  pthread_mutex_lock(&m);
  config++;
  pthread_mutex_unlock(&m);
  return 0;
}
