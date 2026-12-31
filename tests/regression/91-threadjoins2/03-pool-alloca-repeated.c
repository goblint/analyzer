// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// A function which allocates handles by alloca is called repeatedly. Its blocks are gone when it returns.
#include <pthread.h>
#include <alloca.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

int data;
void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void run(int n) {
  pthread_t *ids = alloca(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, worker, NULL);
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  data = 2; // NORACE
}

int main(void) {
  int n, repeat;
  while (repeat--)
    if (n > 0 && n < 100)
      run(n);
  return 0;
}
