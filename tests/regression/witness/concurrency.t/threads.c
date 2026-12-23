#include <pthread.h>
#include <stdatomic.h>
#include <stdlib.h>

#define CHECK(call) do { if ((call) != 0) abort(); } while (0)

static _Atomic int counter;
static int data;
static int results[2];

static void *producer(void *arg) {
  data = 42;
  atomic_fetch_add(&counter, 1);
  return arg;
}

static void *reader(void *arg) {
  int *slot = arg;
  *slot = atomic_load(&counter);
  return NULL;
}

int main(void) {
  pthread_t p, r[2];
  CHECK(pthread_create(&p, NULL, producer, NULL));
  CHECK(pthread_join(p, NULL)); // no point here: the macro expands to several statements
  int value = data;
  for (int i = 0; i < 2; i++)
    pthread_create(&r[i], NULL, reader, &results[i]); // a class: all the readers created here
  for (int i = 0; i < 2; i++)
    pthread_join(r[i], NULL);
  return value != 42;
}
