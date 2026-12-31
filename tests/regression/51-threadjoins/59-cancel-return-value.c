#include <pthread.h>
#include <unistd.h>
#include <goblint.h>

void *thread(void *arg) {
  sleep(1); // cancellation point
  return NULL;
}

int main(void) {
  pthread_t id;
  void *result;
  pthread_create(&id, NULL, thread, NULL);
  pthread_cancel(id);
  pthread_join(id, &result);
  __goblint_check(result == NULL); // UNKNOWN! (may be PTHREAD_CANCELED)
  return 0;
}
