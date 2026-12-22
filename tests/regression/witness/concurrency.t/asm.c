#include <pthread.h>

pthread_mutex_t m = PTHREAD_MUTEX_INITIALIZER;
unsigned int spin; // the word of a spinlock implemented in assembly
int data;

// Exchanges *target and v, like Concurrency Kit's ck_pr_fas_uint.
static unsigned int fas(unsigned int *target, unsigned int v) {
  __asm__ __volatile__("xchgl %0, %1" : "+m" (*target), "+q" (v) : : "memory");
  return v;
}

void *worker(void *arg) {
  while (fas(&spin, 1) == 1) // takes the spinlock
    ;
  data = 1;
  spin = 0;
  return NULL;
}

int main() {
  pthread_t t;
  pthread_create(&t, NULL, worker, NULL);
  pthread_mutex_lock(&m);
  data = 2;
  pthread_mutex_unlock(&m);
  pthread_join(t, NULL);
  return 0;
}
