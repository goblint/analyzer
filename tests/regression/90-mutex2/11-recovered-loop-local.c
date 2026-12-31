// PARAM: --set ana.path_sens[+] threadflag --set ana.base.privatization mutex-meet-tid --set ana.activated[+] threadJoins --enable ana.int.interval
// Fixpoint was not reached due to the loop counter being removed from the state.
#include <pthread.h>
#include <goblint.h>

void *noop(void *arg) {
  return NULL;
}

int main(void) {
  pthread_t id;
  pthread_create(&id, NULL, noop, NULL);
  pthread_join(id, NULL); // single-threaded again

  unsigned char i;
  for (i = 0; i < 1; i++)
    pthread_create(&id, NULL, noop, NULL);

  __goblint_check(i == 1);
  return 0;
}
