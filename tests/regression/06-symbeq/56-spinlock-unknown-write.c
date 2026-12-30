// NOMAC PARAM: --set ana.activated[+] "'var_eq'"  --set ana.activated[+] "'symb_locks'"
// Writing an integer through an unknown pointer does not change the address of a per-element lock, even if the lock
// is an integer, as pthread_spinlock_t is.
#include <pthread.h>
#include <stdlib.h>

struct entry { struct entry *next; int count; };
struct bucket { pthread_spinlock_t lock; struct entry *list; };
struct bucket *table;
extern struct entry *lookup(void);

void *worker(void *arg) {
  struct bucket *b = table + rand() % 16;
  pthread_spin_lock(&b->lock);
  struct entry *e = lookup(); // unknown
  if (e != NULL)
    e->count = 0;
  b->list = NULL; // NORACE
  pthread_spin_unlock(&b->lock);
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
