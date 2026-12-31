// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Some thread may not be joined, and base does not know all threads whose handles are stored in the pool.
#include <pthread.h>
#include <stdlib.h>
#include <string.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

struct worker {
  int number;
  int result;
  char name[8];
  pthread_t id;
};

int skipped_data;
void *skipped_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  skipped_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void skipped(int n) {
  struct worker *workers = calloc(n, sizeof(struct worker));
  for (int i = 0; i < n; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, skipped_worker, &workers[i]);
  }
  for (int i = 1; i < n; i++)
    pthread_join(workers[i].id, NULL);
  skipped_data = 2; // RACE!
}

int zeroed_data;
void *zeroed_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  zeroed_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void zeroed(int n) {
  struct worker *workers = calloc(n, sizeof(struct worker));
  for (int i = 0; i < n; i++) {
    workers[i].number = i;
    pthread_create(&workers[i].id, NULL, zeroed_worker, &workers[i]);
  }
  memset(&workers[1], 0, sizeof(struct worker)); // overwrites the handle
  for (int i = 0; i < n; i++)
    pthread_join(workers[i].id, NULL);
  zeroed_data = 2; // RACE!
}

int nested_data;
void *nested_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  nested_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

struct tree {
  pthread_t parent;
  pthread_t child;
};

void *nested_parent(void *arg) {
  struct tree *tree = arg;
  pthread_create(&tree->child, NULL, nested_worker, NULL); // not joined
  return NULL;
}

void nested(void) {
  struct tree tree;
  pthread_create(&tree.parent, NULL, nested_parent, &tree);
  pthread_join(tree.parent, NULL);
  nested_data = 2; // RACE!
}

int main(void) {
  int n = rand() % 100 + 2;
  skipped(n);
  zeroed(n);
  nested();
  return 0;
}
