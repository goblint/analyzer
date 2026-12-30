// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Handles may be overwritten through pointers which are unknown to base.
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>

pthread_t extra;
extern void **unknown(void);

void *other(void *arg) {
  return NULL;
}

int written_data;
void *written_worker(void *arg) {
  written_data = 1; // RACE!
  return NULL;
}

void written(int argc, char **argv) {
  pthread_t id;
  pthread_t *pointer = argc > 1 ? *(pthread_t **) argv : &id;
  pthread_create(&id, NULL, written_worker, NULL);
  *pointer = extra;
  pthread_join(id, NULL);
  written_data = 2; // RACE!
}

int length_data;
void *length_worker(void *arg) {
  length_data = 1; // RACE!
  return NULL;
}

void length(int argc, char **argv, int n) {
  int *pointer = argc > 1 ? *(int **) argv : &n;
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, length_worker, NULL);
  *pointer = 1;
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  length_data = 2; // RACE!
}

int leaked_data;
void *leaked_worker(void *arg) {
  leaked_data = 1; // RACE!
  return NULL;
}

void leaked(void) {
  pthread_t id;
  *unknown() = &id;
  pthread_create(&id, NULL, leaked_worker, NULL);
  unknown(); // may overwrite id
  pthread_join(id, NULL);
  leaked_data = 2; // RACE!
}

int stored_data;
void *stored_worker(void *arg) {
  stored_data = 1; // RACE!
  return NULL;
}

struct stored {
  void *other;
  pthread_t *pointer;
};

pthread_t *global;
void *changer(void *arg) {
  *global = extra;
  return NULL;
}

void stored(void) {
  pthread_t *id = malloc(sizeof(pthread_t));
  struct stored stored;
  ((void **) &stored)[1] = id; // base does not know that this is stored.pointer
  global = stored.pointer;
  pthread_create(id, NULL, stored_worker, NULL);
  pthread_t thread;
  pthread_create(&thread, NULL, changer, NULL);
  pthread_join(thread, NULL);
  pthread_join(*id, NULL);
  stored_data = 2; // RACE!
}

int buffer_data;
void *buffer_worker(void *arg) {
  buffer_data = 1; // RACE!
  return NULL;
}

void buffer(void) {
  pthread_t id;
  setvbuf(stdout, (char *) &id, _IOFBF, sizeof(id));
  pthread_create(&id, NULL, buffer_worker, NULL);
  fputs("text", stdout);
  pthread_join(id, NULL);
  buffer_data = 2; // RACE!
}

int main(int argc, char **argv) {
  pthread_create(&extra, NULL, other, NULL);
  written(argc, argv);
  int n;
  if (n > 0 && n < 100)
    length(argc, argv, n);
  leaked();
  stored();
  buffer();
  return 0;
}
