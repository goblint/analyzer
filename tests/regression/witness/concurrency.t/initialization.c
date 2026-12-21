#include <pthread.h>
#include <stdlib.h>

#define CHECK(call) do { if ((call) != 0) abort(); } while (0)

static pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;
static int table[4]; // filled without the lock before the thread is created
static int config; // initialized without the lock in a helper function
static int racy; // also written without the lock while the worker runs

static void setup(void) {
  config = 1;
}

static void *worker(void *arg) {
  int i = rand() % 4;
  pthread_mutex_lock(&m);
  table[i]++;
  config++;
  racy++;
  pthread_mutex_unlock(&m);
  return arg;
}

int main(void) {
  pthread_t t;
  for (int i = 0; i < 4; i++)
    table[i] = i;
  setup();
  racy = 0;
  CHECK(pthread_create(&t, NULL, worker, NULL));
  racy = 1;
  pthread_mutex_lock(&m);
  table[0] = config;
  pthread_mutex_unlock(&m);
  return 0; // without joining the worker
}
