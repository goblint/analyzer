#include <pthread.h>
#include <stdlib.h>
#include <string.h>

#define CHECK(call) do { if ((call) != 0) abort(); } while (0)

extern int *lookup(void); // undefined: the result is an unknown pointer
extern void publish(int *p); // undefined: may keep its argument

struct stats { int packets; int bytes; };

static pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;
static struct stats tx; // address only passed to count, which keeps it in locals
static char name[8]; // address only passed to library functions that do not keep it
static int published; // address passed to publish, which may keep it
static int returned; // address returned by get
static int stored, *saved; // address stored in the global saved
static float level; // address cast to another pointer type, which Goblint does not track for floats

static void count(struct stats *s, int n) {
  struct stats *t = s;
  t->packets++;
  t->bytes += n;
}

static int *get(void) { return &returned; }

static void *worker(void *arg) {
  pthread_mutex_lock(&m);
  count(&tx, 10);
  if (strcmp(name, "main") == 0) strcpy(name, "worker");
  published++;
  (*get())++;
  stored++;
  pthread_mutex_unlock(&m);
  *lookup() = 1; // may write published, returned and stored, but neither tx nor name
  unsigned char *bytes = (unsigned char *) &level; // inspecting a float's bytes is well-defined
  bytes[0] = 0; // without the lock
  return arg;
}

int main(void) {
  pthread_t t;
  saved = &stored;
  CHECK(pthread_create(&t, NULL, worker, NULL));
  pthread_mutex_lock(&m);
  publish(&published);
  count(&tx, 20);
  memcpy(name, "main", 5);
  level += 1.0f;
  pthread_mutex_unlock(&m);
  CHECK(pthread_join(t, NULL));
  return 0;
}
