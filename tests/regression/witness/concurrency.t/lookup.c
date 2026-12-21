#include <pthread.h>

extern int *lookup(void); // undefined: may return alias
static pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;
static int table[2];
int *alias = table; // the address of table is taken

static void *worker(void *arg) {
  pthread_mutex_lock(&m);
  table[0]++;
  pthread_mutex_unlock(&m);
  *lookup() = 1; // no lock held
  return arg;
}

int main(void) {
  pthread_t t;
  pthread_create(&t, NULL, worker, NULL);
  pthread_mutex_lock(&m);
  table[0]++;
  pthread_mutex_unlock(&m);
  pthread_join(t, NULL);
  return 0;
}
