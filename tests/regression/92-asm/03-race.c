// PARAM: --disable sem.asm.ignore
#include <pthread.h>

int g, h, k, l, n;
pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;

void *t_fun(void *arg) {
  __asm__("movl $1, %0" : "=m" (g)); // RACE!
  int r;
  __asm__("movl %1, %0" : "=r" (r) : "m" (h)); // RACE!
  __asm__("" : : "r" (&k) : "memory"); // RACE!
  __asm__("" : : "r" (&n)); // NORACE
  pthread_mutex_lock(&m);
  __asm__("incl %0" : "+m" (l)); // NORACE
  pthread_mutex_unlock(&m);
  return NULL;
}

int main() {
  pthread_t id;
  pthread_create(&id, NULL, t_fun, NULL);
  g = 2; // RACE!
  h = 2; // RACE!
  k = 2; // RACE!
  n = 2; // NORACE
  pthread_mutex_lock(&m);
  l = 2; // NORACE
  pthread_mutex_unlock(&m);
  return 0;
}
