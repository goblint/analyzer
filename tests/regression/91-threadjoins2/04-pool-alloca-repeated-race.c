// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Repeated allocations by alloca which exist at the same time, or whose threads are not joined.
#include <pthread.h>
#include <alloca.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

#define WORKER(name, data) \
  int data; \
  void *name(void *arg) { \
    pthread_mutex_lock(&mutex); \
    data = 1; \
    pthread_mutex_unlock(&mutex); \
    return NULL; \
  }

WORKER(loop_worker, loop_data)
WORKER(call_worker, call_data)

void loop(int n) {
  pthread_t *ids;
  for (int k = 0; k < 2; k++) {
    ids = alloca(n * sizeof(pthread_t));
    for (int i = 0; i < n; i++)
      pthread_create(&ids[i], NULL, loop_worker, NULL);
  }
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  loop_data = 2; // RACE!
}

void call(int n, int join) {
  pthread_t *ids = alloca(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, call_worker, NULL);
  if (join) {
    for (int i = 0; i < n; i++)
      pthread_join(ids[i], NULL);
  }
}

int main(void) {
  int n;
  if (n > 0 && n < 100) {
    loop(n);
    call(n, 0);
    call(n, 1);
    call_data = 2; // RACE!
  }
  return 0;
}
