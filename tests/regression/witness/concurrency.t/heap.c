#include <pthread.h>
#include <stdlib.h>

#define CHECK(call) do { if ((call) != 0) abort(); } while (0)

struct pool {
  pthread_mutex_t m;
  int count; // protected by m of the pool
  int size; // read without the lock
};

struct node {
  struct node *next;
  int value;
};

static pthread_mutex_t list_lock = PTHREAD_MUTEX_INITIALIZER;
static struct node *head; // protected by list_lock, as are the values of all nodes
static int *flag; // an allocation of an int: no struct, but its size is known

static void *worker(void *arg) {
  struct pool *pool = arg;
  pthread_mutex_lock(&pool->m);
  pool->count++;
  pthread_mutex_unlock(&pool->m);
  for (int i = 0; i < pool->size; i++) {
    struct node *node = malloc(sizeof(struct node)); // many generations
    if (node == NULL)
      abort();
    pthread_mutex_lock(&list_lock);
    node->value = i;
    node->next = head;
    head = node;
    pthread_mutex_unlock(&list_lock);
  }
  *flag = 1; // racy
  return NULL;
}

int main(void) {
  struct pool *pool = malloc(sizeof(struct pool)); // one generation
  if (pool == NULL)
    abort();
  pthread_mutex_init(&pool->m, NULL);
  pool->count = 0;
  pool->size = 4;
  flag = malloc(sizeof(int));
  if (flag == NULL)
    abort();
  pthread_t a, b;
  CHECK(pthread_create(&a, NULL, worker, pool));
  CHECK(pthread_create(&b, NULL, worker, pool));
  pthread_mutex_lock(&pool->m);
  pool->count++;
  pthread_mutex_unlock(&pool->m);
  CHECK(pthread_join(a, NULL));
  CHECK(pthread_join(b, NULL));
  free(pool);
  return 0;
}
