// SKIP PARAM: --set ana.path_sens[+] threadflag --set ana.activated[+] apron --set ana.relation.privatization mutex-meet-tid --enable ana.int.interval --set ana.activated[+] threadJoins --set ana.activated[+] threadJoinsPool
#include <pthread.h>
#include <goblint.h>

#define N 4

int g;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  g = 1;
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  pthread_t ids[N];
  int i;

  for (i = 0; i < N; i++)
    pthread_create(&ids[i], NULL, worker, NULL);
  // Each join is ambiguous between the unique and the non-unique thread ID.
  for (i = 0; i < N; i++)
    pthread_join(ids[i], NULL);

  pthread_mutex_lock(&mutex);
  __goblint_check(g == 0); // UNKNOWN!
  __goblint_check(g == 1); // TODO (the loops are not known to be executed)
  pthread_mutex_unlock(&mutex);
  return 0;
}
