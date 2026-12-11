#include <pthread.h>

static pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;
static int counter;
static int config;
static int unprotected;

static void *worker(void *arg) {
  int c = config;
  pthread_mutex_lock(&m);
  counter += c;
  pthread_mutex_unlock(&m);
  unprotected = 1; // no not_mhp: unordered with main's write
  return NULL;
}

int main(void) {
  pthread_t t;
  config = 1; // ordered with the worker's read by thread creation
  pthread_create(&t, NULL, worker, NULL);
  pthread_mutex_lock(&m);
  counter++; // ordered with the worker's update by mutual exclusion only
  pthread_mutex_unlock(&m);
  unprotected = 2;
  return 0;
}
