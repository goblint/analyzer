// NOMAC PARAM: --set ana.activated[+] "'var_eq'"  --set ana.activated[+] "'symb_locks'"
// A callee that unlocks the caller's per-element lock releases it.
#include <pthread.h>
#include <stdlib.h>

struct bucket { pthread_spinlock_t lock; int list; int now; };
struct bucket *table;

void release(struct bucket *b) {
  pthread_spin_unlock(&b->lock);
}

void *worker(void *arg) {
  struct bucket *b = table + rand() % 16;
  pthread_spin_lock(&b->lock);
  b->list++; // RACE!
  release(b);
  b->list++; // RACE!
  return NULL;
}

int main() {
  table = malloc(16 * sizeof(struct bucket));
  for (int i = 0; i < 16; i++)
    pthread_spin_init(&table[i].lock, 0);
  pthread_t t[2];
  for (int i = 0; i < 2; i++)
    pthread_create(&t[i], NULL, worker, NULL);
  return 0;
}
