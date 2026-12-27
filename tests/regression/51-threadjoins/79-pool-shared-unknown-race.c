// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// An unknown function called by another thread may change the handles.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

int unknown_data;
void *unknown_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  unknown_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

extern void unknown_function(void); // may change all globals
pthread_t unknown_ids[4];

void *unknown_changer(void *arg) {
  unknown_function();
  return NULL;
}

void unknown(void) {
  for (int i = 0; i < 4; i++)
    pthread_create(&unknown_ids[i], NULL, unknown_worker, NULL);
  pthread_t changer;
  pthread_create(&changer, NULL, unknown_changer, NULL);
  pthread_join(changer, NULL);
  for (int i = 0; i < 4; i++)
    pthread_join(unknown_ids[i], NULL);
  unknown_data = 2; // RACE!
}

int main(void) {
  unknown();
  return 0;
}
