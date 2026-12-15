// SKIP PARAM: --set ana.activated[+] sparseOctagons --set ana.path_sens[+] threadflag
#include <goblint.h>
#include <pthread.h>
pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
int shared = 42;

// Adapted from 36-apron/17-traces-rpb-litmus.c. A snapshot of a
// mutex-protected variable stays local, but a second read after reacquiring
// the mutex can observe the worker's write.
static void *worker(void *arg) {
  pthread_mutex_lock(&lock);
  shared = 42;
  pthread_mutex_unlock(&lock);
  return 0;
}
int main(void) {
  pthread_t id;
  pthread_create(&id, 0, worker, 0);
  pthread_mutex_lock(&lock);
  shared = 17;
  int snapshot = shared;
  pthread_mutex_unlock(&lock);
  pthread_mutex_lock(&lock);
  __goblint_check(snapshot == 17);
  __goblint_check(shared == snapshot); // UNKNOWN
  pthread_mutex_unlock(&lock);
  pthread_join(id, 0);
}
