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

void *parent(void *arg) {
  pthread_t child;
  pthread_create(&child, NULL, worker, NULL);
  pthread_cancel(pthread_self());
  pthread_join(child, NULL); // is a cancellation point, so worker is left running
  return NULL;
}

int main(void) {
  pthread_t id;
  pthread_create(&id, NULL, parent, NULL);
  pthread_join(id, NULL);

  data = 2; // RACE!
  return 0;
}
