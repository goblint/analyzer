// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// The pointer through which another thread writes is null or unknown, and may point to the handles.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

struct element {
  int number;
  pthread_t id;
};

int unknown_data;
void *unknown_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  unknown_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

struct element elements[4];
extern struct element *find_element(void);

void *unknown_changer(void *arg) {
  struct element *element = rand() ? find_element() : NULL;
  if (element)
    element->id = pthread_self();
  return NULL;
}

int main(void) {
  for (int i = 0; i < 4; i++)
    pthread_create(&elements[i].id, NULL, unknown_worker, NULL);
  pthread_t changer;
  pthread_create(&changer, NULL, unknown_changer, NULL);
  pthread_join(changer, NULL);
  for (int i = 0; i < 4; i++)
    pthread_join(elements[i].id, NULL);
  unknown_data = 2; // RACE!
  return 0;
}
