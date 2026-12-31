// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// The result of the library function may point to a handle.
#include <pthread.h>
#include <stdlib.h>
#include <string.h>

pthread_t extra;
void *other(void *arg) {
  return NULL;
}

int direct_data;
void *direct_worker(void *arg) {
  direct_data = 1; // RACE!
  return NULL;
}

void direct(int argc, char **argv) {
  pthread_t id;
  char *arg;
  if (argc > 1)
    arg = argv[1];
  else
    arg = (char *) &id;
  char *result = strchr(arg, 0);
  pthread_create(&id, NULL, direct_worker, NULL);
  *(pthread_t *) result = extra;
  pthread_join(id, NULL);
  direct_data = 2; // RACE!
}

int lost_data;
void *lost_worker(void *arg) {
  lost_data = 1; // RACE!
  return NULL;
}

union lost {
  long number;
  char *pointer;
};

void lost(int argc) {
  pthread_t id;
  union lost lost; // base does not know that this may be the address of id
  if (argc > 1)
    lost.number = argc;
  else
    lost.pointer = (char *) &id;
  char *result = strchr(lost.pointer, 0);
  pthread_create(&id, NULL, lost_worker, NULL);
  *(pthread_t *) result = extra;
  pthread_join(id, NULL);
  lost_data = 2; // RACE!
}

int shared_data;
void *shared_worker(void *arg) {
  shared_data = 1; // RACE!
  return NULL;
}

char *shared_result;
void *shared_changer(void *arg) {
  *(pthread_t *) shared_result = extra;
  return NULL;
}

void shared(int argc, char **argv) {
  pthread_t *id = malloc(sizeof(pthread_t));
  char *arg;
  if (argc > 1)
    arg = argv[1];
  else
    arg = (char *) id;
  pthread_create(id, NULL, shared_worker, NULL);
  shared_result = strchr(arg, 0);
  pthread_t changer;
  pthread_create(&changer, NULL, shared_changer, NULL);
  pthread_join(changer, NULL);
  pthread_join(*id, NULL);
  shared_data = 2; // RACE!
}

int main(int argc, char **argv) {
  pthread_create(&extra, NULL, other, NULL);
  direct(argc, argv);
  lost(argc);
  shared(argc, argv);
  return 0;
}
