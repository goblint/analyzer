// PARAM: --set ana.context.gas_value 0 --set ana.activated[+] threadJoins
// Without gas, common has no context, so it joins the threads of main and w. A call does not change the current
// thread: main's thread ID was taken from common's exit state, so t became non-unique and the join did not count.
#include <pthread.h>
#include <goblint.h>

int g;

void common() {}

void *w(void *arg) {
  common();
  return NULL;
}

void *t(void *arg) {
  g = 1; // NORACE
  return NULL;
}

int main() {
  pthread_t a, b;
  pthread_create(&a, NULL, w, NULL);
  common();
  pthread_create(&b, NULL, t, NULL);
  pthread_join(b, NULL);
  g = 2; // NORACE
  return 0;
}
