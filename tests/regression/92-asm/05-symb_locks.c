// PARAM: --disable sem.asm.ignore --set ana.activated[+] var_eq --set ana.activated[+] symb_locks
#include <pthread.h>

struct cache_entry {
  int refs;
  pthread_mutex_t refs_mutex;
} cache[10];

void *t_fun(void *arg) {
  for (int i = 0; i < 10; i++) {
    int j = i;
    pthread_mutex_lock(&cache[j].refs_mutex);
    __asm__("" : "+r" (j)); // j may now be another index
    cache[j].refs++; // RACE!
    pthread_mutex_unlock(&cache[i].refs_mutex);
  }
  return NULL;
}

int main() {
  for (int i = 0; i < 10; i++)
    pthread_mutex_init(&cache[i].refs_mutex, NULL);

  pthread_t t1;
  pthread_create(&t1, NULL, t_fun, NULL);
  for (int i = 0; i < 10; i++) {
    pthread_mutex_lock(&cache[i].refs_mutex);
    cache[i].refs++; // RACE!
    pthread_mutex_unlock(&cache[i].refs_mutex);
  }
  return 0;
}
