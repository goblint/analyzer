// PARAM: --set ana.path_sens[+] threadflag --set ana.base.privatization mutex-meet-tid --set ana.activated[+] threadJoins
#include <pthread.h>
#include <unistd.h>
#include <goblint.h>

int g;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *thread(void *arg) {
  pthread_mutex_lock(&mutex);
  g = 1;
  pthread_mutex_unlock(&mutex);
  sleep(1); // cancellation point
  pthread_mutex_lock(&mutex);
  g = 2;
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  pthread_t id;
  pthread_create(&id, NULL, thread, NULL);
  pthread_cancel(id);
  pthread_join(id, NULL);

  pthread_mutex_lock(&mutex);
  __goblint_check(g == 1); // UNKNOWN!
  __goblint_check(g == 2); // UNKNOWN!
  pthread_mutex_unlock(&mutex);
  return 0;
}
