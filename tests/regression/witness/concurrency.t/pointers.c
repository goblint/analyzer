#include <pthread.h>
#include <stdlib.h>

#define CHECK(call) do { if ((call) != 0) abort(); } while (0)

extern int *lookup(void); // undefined: the result is an unknown pointer

static pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;
static int counter; // static and address never taken: no pointer can reach it
static int table[2], *first; // main stores the address of table in the global first

static void *worker(void *arg) {
  pthread_mutex_lock(&m);
  counter++;
  table[0]++;
  pthread_mutex_unlock(&m);
  *lookup() = 1; // may write table, but not counter
  return arg;
}

int main(void) {
  pthread_t t;
  first = table;
  CHECK(pthread_create(&t, NULL, worker, NULL));
  CHECK(pthread_join(t, NULL)); *lookup() = 0; // single-threaded in the epoch: may write table, but not counter
  counter = 0; // single-threaded after the epoch
  return *first;
}
