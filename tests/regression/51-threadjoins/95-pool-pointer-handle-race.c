// PARAM: --set ana.activated[+] threadJoinsPool --enable ana.int.interval --set ana.malloc.unique_address_count 1
// On some platforms (e.g. macOS), pthread_t is a pointer instead of an integer.
// The declarations are here instead of including pthread.h, such that this is tested on all platforms.
typedef struct opaque_pthread *pthread_t;
int pthread_create(pthread_t *thread, const void *attr, void *(*start_routine)(void *), void *arg);
int pthread_join(pthread_t thread, void **retval);

pthread_t extra;

void *other(void *arg) {
  return 0;
}

int joined_data;
void *joined_worker(void *arg) {
  joined_data = 1; // NORACE
  return 0;
}

pthread_t joined_id;

void joined(void) {
  pthread_create(&joined_id, 0, joined_worker, 0);
  pthread_join(joined_id, 0);
  joined_data = 2; // NORACE
}

int escaped_data;
void *escaped_worker(void *arg) {
  escaped_data = 1; // RACE!
  return 0;
}

pthread_t *escaped_id;

void *escaped_changer(void *arg) {
  *escaped_id = extra;
  return 0;
}

void escaped(void) {
  pthread_t id;
  pthread_create(&extra, 0, other, 0);
  pthread_create(&id, 0, escaped_worker, 0);
  escaped_id = &id;
  pthread_t changer;
  pthread_create(&changer, 0, escaped_changer, 0);
  pthread_join(changer, 0);
  pthread_join(id, 0); // may join extra instead
  escaped_data = 2; // RACE!
}

int global_data;
void *global_worker(void *arg) {
  global_data = 1; // RACE!
  return 0;
}

pthread_t global_id;

void *global_changer(void *arg) {
  global_id = extra;
  return 0;
}

void global(void) {
  pthread_create(&extra, 0, other, 0);
  pthread_create(&global_id, 0, global_worker, 0);
  pthread_t changer;
  pthread_create(&changer, 0, global_changer, 0);
  pthread_join(changer, 0);
  pthread_join(global_id, 0); // may join extra instead
  global_data = 2; // RACE!
}

int main(void) {
  joined();
  escaped();
  global();
  return 0;
}
