// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Another thread gets the address of a handle as an integer.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

pthread_t extra;

void *other(void *arg) {
  return NULL;
}

int integer_data;
void *integer_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  integer_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *integer_changer(void *arg) {
  pthread_t *id = arg;
  *id = extra;
  return NULL;
}

void integer(void) {
  pthread_t id;
  long address = (long) &id; // base does not know what this points to
  pthread_create(&extra, NULL, other, NULL);
  pthread_create(&id, NULL, integer_worker, NULL);
  pthread_t changer;
  pthread_create(&changer, NULL, integer_changer, (void *) address);
  pthread_join(changer, NULL);
  pthread_join(id, NULL);
  integer_data = 2; // RACE!
}

int main(void) {
  integer();
  return 0;
}
