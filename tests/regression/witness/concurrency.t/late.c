#include <pthread.h>
#include <stdlib.h>

#define CHECK(call) do { if ((call) != 0) abort(); } while (0)

static pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;
static int ready; // initialized without the lock after an unrelated thread is created
static int ticks; // only accessed by the unrelated thread

static void *unrelated(void *arg) {
  ticks++;
  return arg;
}

static void *worker(void *arg) {
  pthread_mutex_lock(&m);
  ready++;
  pthread_mutex_unlock(&m);
  return arg;
}

int main(void) {
  pthread_t u, w;
  CHECK(pthread_create(&u, NULL, unrelated, NULL));
  ready = 0;
  CHECK(pthread_create(&w, NULL, worker, NULL));
  pthread_mutex_lock(&m);
  ready++;
  pthread_mutex_unlock(&m);
  return 0;
}
