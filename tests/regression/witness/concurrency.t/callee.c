#include <pthread.h>
#include <stdlib.h>

#define CHECK(call) do { if ((call) != 0) abort(); } while (0)

static pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;
static int counter; // initialized without the lock in run, which main calls once
static int total; // read without the lock by main after run returns

static void *worker(void *arg) {
  pthread_mutex_lock(&m);
  counter++;
  total++;
  pthread_mutex_unlock(&m);
  return arg;
}

static void run(void) {
  pthread_t t;
  counter = 0;
  CHECK(pthread_create(&t, NULL, worker, NULL));
  pthread_mutex_lock(&m);
  counter++;
  pthread_mutex_unlock(&m);
  CHECK(pthread_join(t, NULL));
}

int main(void) {
  run();
  return total;
}
