// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval
// The type of the thread handles is a typedef of pthread_t.
#include <pthread.h>

typedef pthread_t thread_id;
typedef thread_id worker_id;

int data;
int extra_data;
pthread_mutex_t mutex = PTHREAD_MUTEX_INITIALIZER;

void *worker(void *arg) {
  pthread_mutex_lock(&mutex);
  data = 1; // NORACE
  pthread_mutex_unlock(&mutex);
  return NULL;
}

void *extra_worker(void *arg) {
  pthread_mutex_lock(&mutex);
  extra_data = 1; // RACE!
  pthread_mutex_unlock(&mutex);
  return NULL;
}

int main(void) {
  worker_id ids[4];
  thread_id extra;

  for (int i = 0; i < 4; i++)
    pthread_create(&ids[i], NULL, worker, NULL);
  for (int i = 0; i < 4; i++)
    pthread_join(ids[i], NULL);
  data = 2; // NORACE

  pthread_create(&extra, NULL, extra_worker, NULL);
  pthread_create(&extra, NULL, extra_worker, NULL); // overwrites the handle
  pthread_join(extra, NULL);
  extra_data = 2; // RACE!
  return 0;
}
