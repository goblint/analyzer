#include <pthread.h>
#include <stdlib.h>

static pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;
static int config;
static int total;
static int seen;

static void *grandchild(void *arg) {
  pthread_mutex_lock(&m);
  seen++;
  pthread_mutex_unlock(&m);
  return NULL;
}

static void *helper(void *arg) {
  pthread_t g;
  int c = config;
  pthread_create(&g, NULL, grandchild, NULL); // by each helper: a class below a class
  pthread_mutex_lock(&m);
  total += c;
  pthread_mutex_unlock(&m);
  pthread_join(g, NULL);
  return NULL;
}

static void *boss(void *arg) {
  pthread_t h[3];
  for (int i = 0; i < 3; i++)
    pthread_create(&h[i], NULL, helper, NULL); // a class with a singleton parent
  for (int i = 0; i < 3; i++)
    pthread_join(h[i], NULL);
  return NULL;
}

int main(void) {
  pthread_t b;
  config = 1;
  pthread_create(&b, NULL, boss, NULL);
  pthread_join(b, NULL);
  return total;
}
