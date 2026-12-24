// PARAM: --set ana.activated[+] threadJoins
#include <pthread.h>

int data;

void *worker(void *arg) {
  data = 1; // NORACE
  return NULL;
}

int main(void) {
  pthread_t id;
  pthread_create(&id, NULL, worker, NULL);
  pthread_cancel(id);
  pthread_join(id, NULL); // has terminated, even though it was cancelled

  data = 2; // NORACE
  return 0;
}
