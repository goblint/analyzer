// PARAM: --set ana.path_sens[+] threadflag --set ana.base.privatization mutex-meet-tid --set ana.activated[+] threadJoins
// Creating a thread when single-threaded again must not remove locals from the state.
#include <pthread.h>
#include <stdlib.h>
#include <goblint.h>

void *noop(void *arg) {
  return NULL;
}

int main(void) {
  pthread_t id;
  int x = 5;
  int y = 5;
  pthread_create(&id, NULL, noop, NULL);
  pthread_join(id, NULL); // single-threaded again

  if (rand()) {
    x = 6;
    pthread_create(&id, NULL, noop, NULL);
    __goblint_check(x == 6);
    __goblint_check(y == 5);
  }
  else
    pthread_create(&id, NULL, noop, NULL);

  __goblint_check(x == 5); // UNKNOWN!
  __goblint_check(y == 5);
  return 0;
}
