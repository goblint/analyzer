#include <pthread.h>
#include <stdlib.h>

struct account {
  pthread_mutex_t m;
  int balance; // protected by m of the same account
  int history[4]; // protected by it, too
  int bonus; // written under m of another account
};

#define N 4

static struct account *accounts[N];

static void *worker(void *arg) {
  struct account *a = arg;
  pthread_mutex_lock(&a->m);
  a->balance++;
  a->history[a->balance % 4] = a->balance;
  accounts[0]->bonus++;
  pthread_mutex_unlock(&a->m);
  return NULL;
}

int main(void) {
  pthread_t threads[N];
  for (int i = 0; i < N; i++) {
    struct account *a = malloc(sizeof(struct account)); // many generations
    pthread_mutex_init(&a->m, NULL);
    a->balance = 0;
    a->bonus = 0;
    accounts[i] = a;
  }
  for (int i = 0; i < N; i++)
    pthread_create(&threads[i], NULL, worker, accounts[i]);
  for (int i = 0; i < N; i++)
    pthread_join(threads[i], NULL);
  return 0;
}
