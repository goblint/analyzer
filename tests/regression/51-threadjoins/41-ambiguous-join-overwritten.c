// PARAM: --set ana.path_sens[+] threadflag --set ana.base.privatization mutex-meet-tid --set ana.activated[+] threadJoins
#include <pthread.h>
#include <stdlib.h>
#include <goblint.h>

int g;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *writer(void *arg) {
  pthread_mutex_lock(&mutex);
  g = 1;
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *other(void *arg) {
  return NULL;
}

int main(void) {
  pthread_t x, y, h;
  int r = rand();
  pthread_create(&x, NULL, writer, NULL);
  pthread_create(&y, NULL, other, NULL);
  if (r)
    h = x;
  else
    h = y;

  pthread_join(x, NULL);
  pthread_mutex_lock(&mutex);
  g = 5;
  pthread_mutex_unlock(&mutex);

  if (!r) {
    // Must not reintroduce the overwritten value of writer, which cannot be joined again.
    pthread_join(h, NULL);
    pthread_mutex_lock(&mutex);
    __goblint_check(g == 5);
    pthread_mutex_unlock(&mutex);
  }
  return 0;
}
