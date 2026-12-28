// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// Some thread in a pool may not be joined by a helper function.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void join_all(pthread_t *ids, int count) {
  for (int i = 0; i < count; i++)
    pthread_join(ids[i], NULL);
}

void *other(void *arg) {
  return NULL;
}

int changed_parameter_data;
void *changed_parameter_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  changed_parameter_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void changed_parameter_join(pthread_t *ids, int count) {
  count--; // no longer the number of elements
  for (int i = 0; i < count; i++)
    pthread_join(ids[i], NULL);
}

void changed_parameter(int n) {
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, changed_parameter_worker, NULL);
  changed_parameter_join(ids, n);
  changed_parameter_data = 2; // RACE!
}

int overwritten_data;
void *overwritten_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  overwritten_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void overwritten_create(pthread_t *id) {
  pthread_create(id, NULL, overwritten_worker, NULL);
}

void overwritten(void) {
  pthread_t ids[4];
  for (int i = 0; i < 4; i++)
    pthread_create(&ids[i], NULL, overwritten_worker, NULL);
  overwritten_create(ids + 1);
  join_all(ids, 4);
  overwritten_data = 2; // RACE!
}

int partial_data;
void *partial_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  partial_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void partial_join(pthread_t *ids, int count) {
  for (int j = 2; j < count; j++)
    pthread_join(ids[j], NULL);
}

void partial(void) {
  pthread_t ids[4];
  for (int i = 0; i < 4; i++)
    pthread_create(&ids[i], NULL, partial_worker, NULL);
  int i = 0;
  pthread_join(ids[i], NULL);
  partial_join(ids, 4); // ids[1] is not joined
  partial_data = 2; // RACE!
}

int larger_data;
void *larger_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  larger_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

pthread_t *larger_allocate(int count) {
  count++;
  pthread_t *ids = malloc(count * sizeof(pthread_t));
  for (int i = 0; i < count; i++)
    pthread_create(&ids[i], NULL, larger_worker, NULL);
  return ids;
}

void larger(int n) {
  pthread_t *ids = larger_allocate(n); // n + 1 elements
  for (int i = 0; i < n; i++)
    pthread_join(ids[i], NULL);
  larger_data = 2; // RACE!
}

int changed_argument_data;
void *changed_argument_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  changed_argument_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

pthread_t *changed_argument_allocate(int count, int *size) {
  pthread_t *ids = malloc(count * sizeof(pthread_t));
  for (int i = 0; i < count; i++)
    pthread_create(&ids[i], NULL, changed_argument_worker, NULL);
  *size = count - 1;
  return ids;
}

void changed_argument(int n) {
  int size = n;
  pthread_t *ids = changed_argument_allocate(size, &size); // size is no longer the number of elements
  for (int i = 0; i < size; i++)
    pthread_join(ids[i], NULL);
  changed_argument_data = 2; // RACE!
}

int recursive_data;
void *recursive_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  recursive_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void recursive(pthread_t *outer, int depth) {
  pthread_t ids[2];
  for (int i = 0; i < 2; i++)
    pthread_create(&ids[i], NULL, recursive_worker, NULL);
  if (depth > 0)
    recursive(ids, depth - 1);
  else
    join_all(outer, 2); // another instance of ids
  if (depth == 0)
    recursive_data = 2; // RACE!
}

int swapped_data;
void *swapped_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  swapped_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void swapped_join(pthread_t *ids, int count, int other_count, int swap) {
  if (swap) {
    swapped_join(ids, other_count, count, 0); // count is another variable with the same name
    return;
  }
  for (int i = 0; i < count; i++)
    pthread_join(ids[i], NULL);
}

void swapped(int n) {
  int size = n + 3;
  pthread_t *ids = malloc(size * sizeof(pthread_t));
  for (int i = 0; i < size; i++)
    pthread_create(&ids[i], NULL, swapped_worker, NULL);
  swapped_join(ids, size, n, 1);
  swapped_data = 2; // RACE!
}

int shifted_data;
void *shifted_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  shifted_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void shifted(int n) {
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, shifted_worker, NULL);
  join_all(ids + 1, n - 1); // ids[0] is not joined
  shifted_data = 2; // RACE!
}

int returned_data;
void *returned_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  returned_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

pthread_t *returned_create(int count, int depth) {
  pthread_t *ids;
  if (depth > 0) {
    ids = returned_create(count + 1, depth - 1); // allocated for count + 1 elements
    for (int i = 0; i < count; i++)
      pthread_join(ids[i], NULL);
  }
  else {
    ids = malloc(count * sizeof(pthread_t));
    for (int i = 0; i < count; i++)
      pthread_create(&ids[i], NULL, returned_worker, NULL);
  }
  return ids;
}

void returned(int n) {
  returned_create(n, 1);
  returned_data = 2; // RACE!
}

int stored_data;
void *stored_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  stored_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

pthread_t *stored_ids;
pthread_t stored_extra;
void *stored_overwrite(void *arg) {
  stored_ids[0] = stored_extra;
  return NULL;
}

void stored_save(pthread_t *ids) {
  stored_ids = ids;
}

void stored(int n) {
  pthread_t *ids = malloc(n * sizeof(pthread_t));
  pthread_t overwriter;
  pthread_create(&stored_extra, NULL, other, NULL);
  stored_save(ids);
  for (int i = 0; i < n; i++)
    pthread_create(&ids[i], NULL, stored_worker, NULL);
  pthread_create(&overwriter, NULL, stored_overwrite, NULL);
  pthread_join(overwriter, NULL);
  join_all(ids, n);
  stored_data = 2; // RACE!
}

int main(void) {
  int n = rand() % 100 + 2;
  changed_parameter(n);
  overwritten();
  partial();
  larger(n);
  changed_argument(n);
  recursive(NULL, 1);
  swapped(n);
  shifted(n);
  returned(n);
  stored(n);
  return 0;
}
