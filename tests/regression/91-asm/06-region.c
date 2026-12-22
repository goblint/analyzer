// PARAM: --disable sem.asm.ignore --set ana.activated[+] region
#include <pthread.h>
#include <stdlib.h>

struct s {
  struct s *next;
  int datum;
} *A;

void *t_fun(void *arg) {
  struct s *p = malloc(sizeof(struct s));
  __asm__("movq %1, %0" : "=r" (p) : "m" (A)); // p = A, so p is no longer fresh
  p->datum = 1; // RACE!
  return NULL;
}

int main() {
  A = malloc(sizeof(struct s));
  pthread_t t1;
  pthread_create(&t1, NULL, t_fun, NULL);
  A->datum = 2; // RACE!
  return 0;
}
