// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Not all threads whose handles are allocated on the stack are joined.
#include <pthread.h>
#include <alloca.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

int partial_data;
void *partial_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  partial_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void partial(int n) {
  pthread_t *ids = alloca(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, partial_worker, NULL);
  for (int i = 1; i < n; i++)
    pthread_join(ids[i], NULL);
  partial_data = 2; // RACE!
}

int returned_data;
void *returned_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  returned_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void returned_create(void) {
  pthread_t *id = alloca(sizeof(pthread_t));
  pthread_create(id, NULL, returned_worker, NULL);
}

void returned(void) {
  returned_create(); // handle is lost
  returned_data = 2; // RACE!
}

int recursive_data;
void *recursive_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  recursive_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void recursive(int n) {
  // different blocks from the same call
  pthread_t *id = alloca(sizeof(pthread_t));
  pthread_create(id, NULL, recursive_worker, NULL);
  if (n > 0)
    recursive(n - 1);
  else {
    pthread_join(*id, NULL);
    recursive_data = 2; // RACE!
  }
}

int loop_data;
void *loop_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  loop_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void loop(void) {
  pthread_t *id;
  for (int i = 0; i < 3; i++) {
    id = alloca(sizeof(pthread_t));
    pthread_create(id, NULL, loop_worker, NULL);
  }
  pthread_join(*id, NULL);
  loop_data = 2; // RACE!
}

int main(void) {
  int n;
  if (n > 0 && n < 100)
    partial(n);
  returned();
  recursive(3);
  loop();
  return 0;
}
