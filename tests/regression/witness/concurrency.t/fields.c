#include <pthread.h>
#include <stdlib.h>
#include <string.h>

#define CHECK(call) do { if ((call) != 0) abort(); } while (0)

struct pos { int x; int y; };

static struct state {
  int config; // read without lock
  int data; // always accessed with lock m
  int start; // initialized without lock before the threads are created, then accessed with lock m
  struct pos pos; // both fields always accessed with lock m
  struct pos mixed; // x always accessed with lock m, y not
  int items[4]; // always accessed with lock m, at unknown indices
  unsigned flag : 1; // always accessed with lock m, but a bit-field
  int late; // accessed with lock m, but also without lock single-threaded after the last join, in the epoch
  int by_pointer; // also accessed without lock through a pointer to it
  pthread_mutex_t m;
} s = { .m = PTHREAD_MUTEX_INITIALIZER };

static struct { int a; int b; } copied; // a and b always accessed with lock s.m, but also copied as a whole without lock

static union { int i; char c[4]; } overlay; // i accessed with lock s.m, c not

static pthread_mutex_t locks[2] = { PTHREAD_MUTEX_INITIALIZER, PTHREAD_MUTEX_INITIALIZER };
static int element; // always accessed with lock locks[1]

static void *worker(void *arg) {
  int *p = &s.by_pointer;
  int i = rand() % 4;
  pthread_mutex_lock(&s.m);
  s.data++;
  s.start++;
  s.pos.x++;
  s.pos.y++;
  s.mixed.x++;
  s.items[i]++;
  s.flag = 1;
  s.late++;
  s.by_pointer++;
  copied.a++;
  copied.b++;
  overlay.i++;
  pthread_mutex_unlock(&s.m);
  s.mixed.y = s.config;
  (*p)++;
  overlay.c[1] = 0;
  pthread_mutex_lock(&locks[1]);
  element++;
  pthread_mutex_unlock(&locks[1]);
  return arg;
}

int main(void) {
  pthread_t a, b;
  s.start = 1;
  CHECK(pthread_create(&a, NULL, worker, NULL));
  CHECK(pthread_create(&b, NULL, worker, NULL));
  __typeof__(copied) copy = copied;
  CHECK(pthread_join(a, NULL));
  CHECK(pthread_join(b, NULL)); s.late = 0;
  return copy.a;
}
