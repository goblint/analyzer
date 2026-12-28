// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Threads with the same abstract ID can access each other's handles, or do not join all of their threads.
#include <pthread.h>
#include <alloca.h>
#include <stdlib.h>
#include <string.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;
pthread_t extra;
void *other(void *arg) {
  return NULL;
}

#define POOL(f) \
  for (int i = 0; i < n; i++) \
    pthread_create(&ids[i], NULL, f, NULL); \
  for (int i = 0; i < n; i++) \
    pthread_join(ids[i], NULL);

int partial_data;
void *partial_inner(void *arg) {
  partial_data = 1; // RACE!
  return NULL;
}

// Not all threads are joined.
void *partial_outer(void *arg) {
  int n = 4;
  pthread_t *ids = alloca(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, partial_inner, NULL);
  for (int i = 0; i < 2; i++)
    pthread_join(ids[i], NULL);
  return NULL;
}

int global_data;
void *global_inner(void *arg) {
  global_data = 1; // RACE!
  return NULL;
}

pthread_t *global_global;

// Shares its block through a global.
void *global_outer(void *arg) {
  int r;
  pthread_t *id = malloc(sizeof(pthread_t));
  if (r) {
    pthread_mutex_lock(&mutex);
    global_global = id;
    pthread_mutex_unlock(&mutex);
  }
  else {
    *id = extra;
    pthread_mutex_lock(&mutex);
    if (global_global)
      pthread_create(global_global, NULL, global_inner, NULL); // may be the block of another thread
    pthread_mutex_unlock(&mutex);
    pthread_join(*id, NULL);
  }
  return NULL;
}

int copy_data;
void *copy_inner(void *arg) {
  copy_data = 1; // RACE!
  return NULL;
}

pthread_t *copy_global;

// Shares its block through a library function.
void *copy_outer(void *arg) {
  int r;
  pthread_t *id = malloc(sizeof(pthread_t));
  if (r) {
    pthread_mutex_lock(&mutex);
    memcpy(&copy_global, &id, sizeof(id));
    pthread_mutex_unlock(&mutex);
  }
  else {
    *id = extra;
    pthread_mutex_lock(&mutex);
    if (copy_global)
      pthread_create(copy_global, NULL, copy_inner, NULL); // may be the block of another thread
    pthread_mutex_unlock(&mutex);
    pthread_join(*id, NULL);
  }
  return NULL;
}

int untracked_data;
void *untracked_inner(void *arg) {
  untracked_data = 1; // RACE!
  return NULL;
}

pthread_t *untracked_global;

void *untracked_malloc(int r) {
  if (r)
    return malloc(64);
  return malloc(sizeof(pthread_t));
}

// The block may be allocated by a call from which its type is not known.
void *untracked_outer(void *arg) {
  int r;
  pthread_t *id = untracked_malloc(r);
  if (r) {
    pthread_mutex_lock(&mutex);
    untracked_global = id;
    pthread_mutex_unlock(&mutex);
  }
  else {
    *id = extra;
    pthread_mutex_lock(&mutex);
    if (untracked_global)
      pthread_create(untracked_global, NULL, untracked_inner, NULL); // may be the block of another thread
    pthread_mutex_unlock(&mutex);
    pthread_join(*id, NULL);
  }
  return NULL;
}

int returned_data;
void *returned_inner(void *arg) {
  returned_data = 1; // RACE!
  return NULL;
}

pthread_t *returned_global;

// Its block is shared by the thread which joins it.
void *returned_outer(void *arg) {
  int r;
  pthread_t *id = malloc(sizeof(pthread_t));
  *id = extra;
  if (r)
    pthread_exit(id);
  pthread_mutex_lock(&mutex);
  if (returned_global)
    pthread_create(returned_global, NULL, returned_inner, NULL); // may be the block of another thread
  pthread_mutex_unlock(&mutex);
  pthread_join(*id, NULL);
  return NULL;
}

int main(void) {
  int n;
  pthread_create(&extra, NULL, other, NULL);
  pthread_join(extra, NULL); // otherwise, all of the following would be reported because of this thread
  if (n > 0 && n < 100) {
    pthread_t ids[n];
    POOL(partial_outer)
    partial_data = 2; // RACE!
    POOL(global_outer)
    global_data = 2; // RACE!
    POOL(copy_outer)
    copy_data = 2; // RACE!
    POOL(untracked_outer)
    untracked_data = 2; // RACE!
    for (int i = 0; i < n; i++)
      pthread_create(&ids[i], NULL, returned_outer, NULL);
    for (int i = 0; i < n; i++) {
      void *result = NULL;
      pthread_join(ids[i], &result);
      pthread_mutex_lock(&mutex);
      returned_global = result;
      pthread_mutex_unlock(&mutex);
    }
    returned_data = 2; // RACE!
  }
  return 0;
}
