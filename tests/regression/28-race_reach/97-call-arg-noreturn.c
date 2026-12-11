#include <pthread.h>

int g;

void spin(int x) {
  while (1) {}
}

void *t_fun(void *arg) {
  g = 1; // RACE!
  return NULL;
}

int main(void) {
  pthread_t id;
  pthread_create(&id, NULL, t_fun, NULL);
  int *p = &g;
  spin(*p); // RACE!
  return 0;
}
