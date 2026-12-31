// SKIP PARAM: --set ana.path_sens[+] threadflag --set ana.activated[+] apron --set ana.activated[+] threadJoins --set ana.relation.privatization mutex-meet-tid
#include <pthread.h>
#include <unistd.h>
#include <goblint.h>

int g;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *thread(void *arg) {
  sleep(1); // cancellation point
  pthread_mutex_lock(&mutex);
  g = 1;
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  pthread_t id;
  pthread_create(&id, NULL, thread, NULL);
  pthread_cancel(id);
  pthread_join(id, NULL);

  pthread_mutex_lock(&mutex);
  __goblint_check(g == 0); // UNKNOWN!
  __goblint_check(g == 1); // UNKNOWN!
  pthread_mutex_unlock(&mutex);
  return 0;
}
