// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Base does not know all threads whose handles are stored in the pool, e.g. because of its initial value.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

struct worker {
  int number;
  int result;
  char name[8];
  pthread_t id;
};

extern void unknown_function(void); // may change all globals

int zeroed_data;
void *zeroed_worker(void *arg) {
  struct worker *self = arg;
  self->result = self->number;
  pthread_mutex_lock(&mutex);
  zeroed_data = 1; // TODO NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void zeroed(int n) {
  struct worker *workers = calloc(n, sizeof(struct worker));
  for (int i = 0; i < n; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, zeroed_worker, &workers[i]);
  }
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);
  zeroed_data = 2; // TODO NORACE
}

int initial_data;
void *initial_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  initial_data = 1; // TODO NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

pthread_t initial_ids[4];

void initial(void) {
  for (int i = 0; i < 4; i++)
    pthread_create(&initial_ids[i], NULL, initial_worker, NULL);
  for (int i = 0; i < 4; i++)
    pthread_join(initial_ids[i], NULL);
  initial_data = 2; // TODO NORACE
}

int nested_data;
void *nested_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  nested_data = 1; // TODO NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

struct tree {
  pthread_t parent;
  pthread_t child;
};

void *nested_parent(void *arg) {
  struct tree *tree = arg;
  pthread_create(&tree->child, NULL, nested_worker, NULL);
  pthread_join(tree->child, NULL);
  return NULL;
}

void nested(void) {
  struct tree tree;
  pthread_create(&tree.parent, NULL, nested_parent, &tree);
  pthread_join(tree.parent, NULL);
  nested_data = 2; // TODO NORACE
}

int main(void) {
  int n = rand() % 100 + 2;
  unknown_function();
  zeroed(n);
  initial();
  nested();
  return 0;
}
