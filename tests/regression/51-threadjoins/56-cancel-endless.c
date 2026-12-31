// PARAM: --set ana.path_sens[+] threadflag --set ana.activated[+] threadJoins --set ana.base.privatization mutex-meet-tid
// Same program as 63-cancel-endless-thread, but with threadJoins instead of thread.
#include <pthread.h>
#include <unistd.h>
#include <goblint.h>

int g;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *thread(void *arg) {
  sleep(1); // cancellation point, so g = 1 need not happen
  pthread_mutex_lock(&mutex);
  g = 1;
  pthread_mutex_unlock(&mutex);
  while (1)
    sleep(1); // cancellation point
  return NULL;
}

int main(void) {
  pthread_t id;
  pthread_create(&id, NULL, thread, NULL);
  pthread_cancel(id);
  pthread_join(id, NULL); // thread never returns, so nothing is known from its return

  pthread_mutex_lock(&mutex);
  __goblint_check(g == 0); // UNKNOWN!
  __goblint_check(g == 1); // UNKNOWN!
  pthread_mutex_unlock(&mutex);
  return 0;
}
