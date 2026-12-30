// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Streams and freed pointers are unknown to base, but do not lead to handles.
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

int data;
void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(int argc, char **argv) {
  pthread_t ids[10];
  char buf[16];
  FILE *file = fopen(argv[1], "r");
  fgets(buf, 16, file);
  fputs(buf, stdout);
  for (int i = 0; i < 10; i++)
    pthread_create(&ids[i], NULL, worker, NULL);
  fprintf(stderr, "created");
  free(argv[2]);
  for (int i = 0; i < 10; i++)
    pthread_join(ids[i], NULL);
  fclose(file);
  data = 2; // NORACE
  return 0;
}
