// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval
// pthread_join only writes the result itself, not what its old value points to.
#include <pthread.h>
#include <stdlib.h>

pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

int uninitialized_data;
void *uninitialized_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  uninitialized_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void uninitialized(void) {
  pthread_t ids[4];
  void *result; // may point anywhere before the first join
  for (int i = 0; i < 4; i++)
    pthread_create(&ids[i], NULL, uninitialized_worker, NULL);
  for (int i = 0; i < 4; i++)
    pthread_join(ids[i], &result);
  uninitialized_data = 2; // NORACE
}

int pointing_data;
void *pointing_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  pointing_data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void pointing(void) {
  pthread_t ids[4];
  void *result = ids; // the handles are not changed through this
  for (int i = 0; i < 4; i++)
    pthread_create(&ids[i], NULL, pointing_worker, NULL);
  for (int i = 0; i < 4; i++)
    pthread_join(ids[i], &result);
  pointing_data = 2; // NORACE
}

int handle_data;
void *handle_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  handle_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *finished_worker(void *arg) {
  return arg;
}

void handle(void) {
  pthread_t ids[2];
  pthread_t finished, other;
  pthread_create(&other, NULL, finished_worker, NULL);
  pthread_create(&finished, NULL, finished_worker, (void *)other);
  for (int i = 0; i < 2; i++)
    pthread_create(&ids[i], NULL, handle_worker, NULL);
  pthread_join(finished, (void **)&ids[0]); // overwrites the handle with that of other
  for (int i = 0; i < 2; i++)
    pthread_join(ids[i], NULL);
  handle_data = 2; // RACE!
}

int index_data;
void *index_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  index_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *one(void *arg) {
  return (void *)1;
}

void index_variable(void) {
  pthread_t ids[3];
  pthread_t finished;
  long i;
  pthread_create(&finished, NULL, one, NULL);
  for (i = 0; i < 3; i++)
    pthread_create(&ids[i], NULL, index_worker, NULL);
  i = 0;
  pthread_join(ids[i], NULL);
  pthread_join(finished, (void **)&i); // changes i to 1
  i++;
  for (; i < 3; i++) // skips ids[1]
    pthread_join(ids[i], NULL);
  index_data = 2; // RACE!
}

int main(void) {
  uninitialized();
  pointing();
  handle();
  index_variable();
  return 0;
}
