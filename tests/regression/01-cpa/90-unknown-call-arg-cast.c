// PARAM: --enable sem.unknown_function.address-taken
// An unknown function may be shrink, which takes a uint32_t where the call passes a uint64_t.
#include <stdint.h>
#include <stdlib.h>
#include <goblint.h>

typedef void *alloc_cb(void *t, uint64_t seed, void *env);

static void *shrink(void *inst, uint32_t tactic, void *env) {
  if (tactic == 0U) // no ikind mismatch
    return inst;
  __goblint_check(tactic != 0U);
  return NULL;
}

void *(*keep)(void *, uint32_t, void *) = &shrink; // shrink's address is taken

extern alloc_cb *get_alloc(void);

int main(void) {
  alloc_cb *a = get_alloc();
  uint64_t seed = rand();
  seed = seed * 1000003;
  a(NULL, seed, NULL);
  return 0;
}
