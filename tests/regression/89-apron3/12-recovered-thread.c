// SKIP PARAM: --set ana.path_sens[+] threadflag --set ana.activated[+] apron --set ana.relation.privatization mutex-meet-tid --set ana.activated[+] thread --set ana.activated[-] threadJoins
// Like 90-mutex2/15-recovered-thread, but relational.
// Without threadJoins, writes of joined threads must not be read again when single-threaded again.
#include <pthread.h>
#include <goblint.h>

int g, h;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *writer(void *arg) {
  int x; // rand
  pthread_mutex_lock(&mutex);
  g = x;
  h = x;
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  int y; // rand
  pthread_t id;
  pthread_create(&id, NULL, writer, NULL);
  pthread_join(id, NULL); // single-threaded again

  pthread_mutex_lock(&mutex);
  __goblint_check(g == h);
  if (y < 1000) {
    g = y;
    h = y + 1;
  }
  else {
    g = 0;
    h = 1;
  }
  pthread_mutex_unlock(&mutex);

  pthread_mutex_lock(&mutex);
  __goblint_check(h == g + 1); // writes of joined thread are overwritten
  pthread_mutex_unlock(&mutex);

  pthread_create(&id, NULL, writer, NULL);
  pthread_mutex_lock(&mutex);
  __goblint_check(h == g + 1); // UNKNOWN!
  pthread_mutex_unlock(&mutex);
  return 0;
}
