// SKIP PARAM: --set ana.path_sens[+] threadflag --set ana.activated[+] apron --set ana.relation.privatization mutex-meet-tid --enable ana.int.interval --set ana.activated[+] threadJoinsPool --set ana.malloc.unique_address_count 1
// The writes of threads joined through a partly unknown handle may not be lost.
#include <pthread.h>
#include <stdlib.h>
#include <goblint.h>

struct worker {
  int number;
  pthread_t id;
};

int g;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *thread(void *arg) {
  pthread_mutex_lock(&mutex);
  g = 1;
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  int n = rand() % 100 + 2;
  struct worker *workers = calloc(n, sizeof(struct worker));

  for (int i = 0; i < n; i++)
    pthread_create(&workers[i].id, NULL, thread, NULL);
  // Base does not know all threads whose handles may be stored here, because of the initial zeros.
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);

  pthread_mutex_lock(&mutex);
  __goblint_check(g == 0); // UNKNOWN!
  __goblint_check(g == 1); // TODO (the loops are not known to be executed)
  pthread_mutex_unlock(&mutex);
  return 0;
}
