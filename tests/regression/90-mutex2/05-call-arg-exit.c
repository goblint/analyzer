#include <pthread.h>
#include <stdlib.h>

int g;

void die(int code) {
  exit(code);
}

void *t_fun(void *arg) {
  g = 1; // RACE!
  return NULL;
}

int main(void) {
  pthread_t id;
  pthread_create(&id, NULL, t_fun, NULL);
  die(g); // RACE!
  return 0;
}
