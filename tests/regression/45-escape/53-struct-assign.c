#include <pthread.h>
#include <goblint.h>

struct s {
  int *p;
};
struct s global;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *thread(void *arg) {
  pthread_mutex_lock(&mutex);
  if (global.p)
    *global.p = 1;
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  pthread_t id;
  int i = 0;
  struct s s;
  s.p = &i;

  pthread_create(&id, NULL, thread, NULL);
  pthread_mutex_lock(&mutex);
  global = s; // i escapes via struct assignment
  pthread_mutex_unlock(&mutex);

  pthread_mutex_lock(&mutex);
  __goblint_check(i == 0); // UNKNOWN! (thread may have changed i)
  pthread_mutex_unlock(&mutex);
  return 0;
}
