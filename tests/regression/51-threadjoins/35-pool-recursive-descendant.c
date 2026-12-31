// PARAM: --set ana.activated[+] threadJoinsPool --disable ana.thread.include-node
#include <pthread.h>

int data;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
int spawn, touch;

void *worker(void *arg) {
  if (arg == &spawn) {
    pthread_t child;
    pthread_create(&child, NULL, worker, &touch);
  }
  if (arg == &touch) {
    pthread_mutex_lock(&mutex);
    data = 1; // RACE!
    pthread_mutex_unlock(&mutex);
  }
  return NULL;
}

int main(void) {
  pthread_t first, second;
  pthread_create(&first, NULL, worker, &spawn);
  pthread_create(&second, NULL, worker, NULL);
  // Both direct children finish. The first leaves its own child running,
  // with the same abstract ID as the second direct child.
  pthread_join(first, NULL);
  pthread_join(second, NULL);
  data = 2; // RACE!
  return 0;
}
