// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval
#include <pthread.h>

int data;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

// If cancelled before pthread_join, worker is left running.
void *parent(void *arg) {
  pthread_t child;
  pthread_create(&child, NULL, worker, NULL);
  pthread_join(child, NULL);
  return NULL;
}

int main(void) {
  pthread_t id, copy;
  pthread_create(&id, NULL, parent, NULL);
  copy = id;
  id = copy; // id owns the obligation, copy is a stale alias
  pthread_cancel(copy);
  pthread_join(id, NULL);

  data = 2; // RACE!
  return 0;
}
