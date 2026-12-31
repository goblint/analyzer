// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval
#include <pthread.h>

int data;
pthread_mutex_t data_mutex = PTHREAD_MUTEX_INITIALIZER;

struct s {
  int *p;
};
extern void unknown(struct s s); // may do *s.p = 1

void *worker(void *arg) {
  pthread_mutex_lock(&data_mutex);
  data = 1; // RACE!
  pthread_mutex_unlock(&data_mutex);
  return NULL;
}

void *noop(void *arg) {
  return NULL;
}

int main(void) {
  pthread_t ids[2];
  int i;
  struct s s;
  s.p = &i;

  i = 1;
  pthread_create(&ids[i], NULL, noop, NULL);
  i = 0;
  pthread_create(&ids[i], NULL, worker, NULL);
  unknown(s);
  pthread_join(ids[i], NULL); // may join noop instead of worker

  data = 2; // RACE!
  return 0;
}
