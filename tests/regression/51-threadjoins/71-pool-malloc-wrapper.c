// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 2 --set ana.malloc.wrappers[+] allocate --set ana.malloc.wrappers[+] allocate_two
// Blocks allocated in a wrapper function are distinguished by the call of the wrapper and the number of allocations there.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

pthread_t *allocate(void) {
  pthread_t *ids = malloc(4 * sizeof(pthread_t));
  return ids;
}

int joined_data;
void *joined_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  joined_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void joined(void) {
  pthread_t *first = allocate();
  pthread_t *second = allocate();
  for (int i = 0; i < 4; i++)
    pthread_create(&first[i], NULL, joined_worker, NULL);
  for (int i = 0; i < 4; i++)
    pthread_create(&second[i], NULL, joined_worker, NULL);
  for (int i = 0; i < 4; i++)
    pthread_join(first[i], NULL);
  for (int i = 0; i < 4; i++)
    pthread_join(second[i], NULL);
  joined_data = 2; // NORACE
}

int half_data;
void *half_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  half_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void half(void) {
  pthread_t *first = allocate();
  pthread_t *second = allocate();
  for (int i = 0; i < 4; i++)
    pthread_create(&first[i], NULL, half_worker, NULL);
  for (int i = 0; i < 4; i++)
    pthread_create(&second[i], NULL, half_worker, NULL);
  for (int i = 0; i < 4; i++)
    pthread_join(second[i], NULL);
  half_data = 2; // RACE!
}

int same_call_data;
void *same_call_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  same_call_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void allocate_two(void) {
  pthread_t *first = malloc(4 * sizeof(pthread_t));
  pthread_t *second = malloc(4 * sizeof(pthread_t));
  for (int i = 0; i < 4; i++)
    pthread_create(&first[i], NULL, same_call_worker, NULL);
  for (int i = 0; i < 4; i++)
    pthread_create(&second[i], NULL, same_call_worker, NULL);
  for (int i = 0; i < 4; i++)
    pthread_join(second[i], NULL);
  same_call_data = 2; // RACE!
}

int main(void) {
  joined();
  half();
  allocate_two();
  return 0;
}
