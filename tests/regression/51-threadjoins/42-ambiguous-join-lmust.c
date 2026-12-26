// PARAM: --set ana.path_sens[+] threadflag --set ana.base.privatization mutex-meet-tid --set ana.activated[+] threadJoins
#include <pthread.h>
#include <stdlib.h>
#include <goblint.h>

int g, h;
pthread_mutex_t mutex_g = PTHREAD_MUTEX_INITIALIZER;
pthread_mutex_t mutex_h = PTHREAD_MUTEX_INITIALIZER;

void *both(void *arg) {
  pthread_mutex_lock(&mutex_g);
  g = 1;
  pthread_mutex_unlock(&mutex_g);
  pthread_mutex_lock(&mutex_h);
  h = 1;
  pthread_mutex_unlock(&mutex_h);
  return NULL;
}

void *only_g(void *arg) {
  pthread_mutex_lock(&mutex_g);
  g = 2;
  pthread_mutex_unlock(&mutex_g);
  return NULL;
}

int main(void) {
  pthread_t x, y, id;
  pthread_create(&x, NULL, both, NULL);
  pthread_create(&y, NULL, only_g, NULL);
  if (rand())
    id = x;
  else
    id = y;
  pthread_join(id, NULL);

  pthread_mutex_lock(&mutex_g);
  __goblint_check(g != 0); // both possibly joined threads have written g
  pthread_mutex_unlock(&mutex_g);
  pthread_mutex_lock(&mutex_h);
  __goblint_check(h != 0); // UNKNOWN! (only one of them has written h)
  pthread_mutex_unlock(&mutex_h);
  return 0;
}
