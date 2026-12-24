// PARAM: --set ana.activated[+] threadJoins
#include <pthread.h>
#include <unistd.h>
#include <goblint.h>

int g;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *thread(void *arg) {
  while (1) {
    pthread_mutex_lock(&mutex);
    g = 1;
    pthread_mutex_unlock(&mutex);
    sleep(1); // cancellation point
  }
  return NULL;
}

int main(void) {
  pthread_t id;
  pthread_create(&id, NULL, thread, NULL);
  pthread_cancel(id);
  pthread_join(id, NULL);

  pthread_mutex_lock(&mutex);
  __goblint_check(1); // reachable
  pthread_mutex_unlock(&mutex);
  return 0;
}
