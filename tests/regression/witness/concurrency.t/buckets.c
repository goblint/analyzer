#include <pthread.h>
#include <stdlib.h>

struct bucket {
  pthread_mutex_t m;
  int count; // protected by m of the same bucket
  int hits; // written without a lock
};

static struct bucket global_buckets[8];
static struct bucket *heap_buckets;
static int n;

static void *worker(void *arg) {
  int key = (int)(long)arg;
  struct bucket *b = &global_buckets[key % 8];
  pthread_mutex_lock(&b->m);
  b->count++;
  pthread_mutex_unlock(&b->m);
  b->hits++;
  struct bucket *h = &heap_buckets[key % n];
  pthread_mutex_lock(&h->m);
  h->count++;
  pthread_mutex_unlock(&h->m);
  return NULL;
}

int main(int argc, char **argv) {
  n = argc;
  heap_buckets = malloc(sizeof(struct bucket) * n); // of unknown size
  if (heap_buckets == NULL)
    return 1;
  for (int i = 0; i < n; i++)
    pthread_mutex_init(&heap_buckets[i].m, NULL);
  for (int i = 0; i < 8; i++)
    pthread_mutex_init(&global_buckets[i].m, NULL);
  pthread_t t1, t2;
  pthread_create(&t1, NULL, worker, (void *)1);
  pthread_create(&t2, NULL, worker, (void *)2);
  pthread_join(t1, NULL);
  pthread_join(t2, NULL);
  return 0;
}
