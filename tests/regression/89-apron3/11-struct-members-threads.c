// SKIP PARAM: --set ana.activated[+] apron --set sem.int.signed_overflow assume_none --set ana.relation.privatization mutex-meet-tid-cluster12 --set ana.path_sens[+] threadflag
#include <goblint.h>
#include <pthread.h>

struct pair { int x; int y; };

int g, h; // h == g + 1 protected by m
pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;

void *t_fun(void *arg) {
  struct pair p;
  int v;
  p.x = v;
  p.y = p.x + 1;
  pthread_mutex_lock(&m);
  g = p.x;
  h = p.y;
  pthread_mutex_unlock(&m);
  __goblint_check(p.y == p.x + 1);
  return NULL;
}

int main() {
  pthread_t id;
  struct pair p;
  g = 0;
  h = 1;
  pthread_create(&id, NULL, t_fun, NULL);

  pthread_mutex_lock(&m);
  p.x = g;
  p.y = h;
  pthread_mutex_unlock(&m);
  __goblint_check(p.y == p.x + 1);

  pthread_mutex_lock(&m);
  __goblint_check(p.x == g); //UNKNOWN!
  __goblint_check(h == g + 1);
  pthread_mutex_unlock(&m);
  return 0;
}
