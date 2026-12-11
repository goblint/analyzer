#include <pthread.h>

void spin(void) {
  while (1) {}
}

void (*fp)(void) = spin;

void *t_fun(void *arg) {
  fp = spin; // RACE!
  return NULL;
}

int main(void) {
  pthread_t id;
  pthread_create(&id, NULL, t_fun, NULL);
  fp(); // RACE!
  return 0;
}
