// PARAM: --set ana.path_sens[+] threadflag --set ana.base.privatization mutex-meet-tid --set ana.activated[+] threadJoins
#include <pthread.h>
#include <goblint.h>

int g;
pthread_t handle, copy;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *noop(void *arg) {
  return NULL;
}

void *writer(void *arg) {
  pthread_mutex_lock(&mutex);
  g = 1;
  pthread_mutex_unlock(&mutex);
  return NULL;
}

// Does not know which of the threads created by main are started, so copy may contain both.
void *copier(void *arg) {
  pthread_mutex_lock(&mutex);
  copy = handle;
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  pthread_t x, y, c, h;
  pthread_create(&x, NULL, noop, NULL);
  pthread_mutex_lock(&mutex);
  g = 0;
  handle = x;
  pthread_mutex_unlock(&mutex);

  pthread_create(&c, NULL, copier, NULL);
  pthread_join(c, NULL);

  pthread_mutex_lock(&mutex);
  h = copy;
  pthread_mutex_unlock(&mutex);
  // Must not account for the write of writer, which is not started yet.
  pthread_join(h, NULL);
  pthread_mutex_lock(&mutex);
  __goblint_check(g == 0);
  pthread_mutex_unlock(&mutex);

  pthread_create(&y, NULL, writer, NULL);
  pthread_mutex_lock(&mutex);
  __goblint_check(g == 0); // UNKNOWN!
  handle = y;
  pthread_mutex_unlock(&mutex);
  pthread_join(y, NULL);
  return 0;
}
