// PARAM: --set ana.activated[+] threadJoinsPool --set otherfun[+] worker
#include <pthread.h>

int data;
pthread_mutex_t parent_mutex = PTHREAD_MUTEX_INITIALIZER;
pthread_mutex_t child_mutex = PTHREAD_MUTEX_INITIALIZER;

void *child_fun(void *arg) {
  pthread_mutex_lock(&child_mutex);
  data = 1; // RACE!
  pthread_mutex_unlock(&child_mutex);
  return NULL;
}

void worker(void) {
  pthread_t child;
  pthread_create(&child, NULL, child_fun, NULL);
  // A concurrent invocation of worker may still have a running child.
  pthread_join(child, NULL);
  pthread_mutex_lock(&parent_mutex);
  data = 1; // RACE!
  pthread_mutex_unlock(&parent_mutex);
}

int main(void) { return 0; }
