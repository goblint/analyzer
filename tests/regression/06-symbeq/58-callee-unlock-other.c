// NOMAC PARAM: --set ana.activated[+] "'var_eq'"  --set ana.activated[+] "'symb_locks'"
// A callee that unlocks another lock does not release the caller's per-element lock, whose expression uses the
// caller's local, which the callee cannot change.
#include <pthread.h>
#include <stdlib.h>

struct bucket { pthread_spinlock_t lock; int list; int now; };
struct tree { pthread_spinlock_t lock; int size; };
struct bucket *table;
struct tree tree;

void update(struct tree *t) {
  pthread_spin_lock(&t->lock);
  t->size++; // NORACE
  pthread_spin_unlock(&t->lock);
}

void *worker(void *arg) {
  struct bucket *b = table + rand() % 16;
  pthread_spin_lock(&b->lock);
  b->list++; // NORACE
  update(&tree);
  b->now++; // NORACE
  pthread_spin_unlock(&b->lock);
  return NULL;
}

int main() {
  table = malloc(16 * sizeof(struct bucket));
  for (int i = 0; i < 16; i++)
    pthread_spin_init(&table[i].lock, 0);
  pthread_spin_init(&tree.lock, 0);
  pthread_t t[2];
  for (int i = 0; i < 2; i++)
    pthread_create(&t[i], NULL, worker, NULL);
  return 0;
}
