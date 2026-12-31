// PARAM: --enable sem.unknown_function.address-taken
#include <pthread.h>
#include <stddef.h>

int g;

void *rogue(void *arg) {
  g++; // RACE!
  return NULL;
}

int main() {
  pthread_t t;
  long x = (long)&rogue;
  pthread_create(&t, NULL, (void *(*)(void *))x, NULL); // Goblint does not know the function, which is rogue
  g++; // RACE!
  return 0;
}
