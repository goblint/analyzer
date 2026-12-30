// PARAM: --disable sem.asm.ignore
#include <pthread.h>

int *gp;

// Both threads run f. The asm sets gp = &x, so x escapes and its accesses are no longer thread-local.
void f() {
  int x = 0; // RACE!
  __asm__("movq %1, %0" : "=m" (gp) : "r" (&x)); // RACE!
  x = 2; // RACE!
}

void g() {
  int y = 0;
  int *p = &y;
  __asm__("" : "+r" (p)); // y does not escape
  y = 2; // NORACE
}

void *t_fun(void *arg) {
  f();
  g();
  return NULL;
}

int main() {
  pthread_t id;
  pthread_create(&id, NULL, t_fun, NULL);
  f();
  g();
  return 0;
}
