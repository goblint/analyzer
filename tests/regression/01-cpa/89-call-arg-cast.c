// Through a function pointer of another type, CIL converts arguments to the pointer's parameter types, and the callee
// reads them as its own parameter types.
#include <stdint.h>
#include <goblint.h>

typedef int wide_cb(uint64_t x);
typedef void int_cb(int x);

static int narrow(uint32_t x) {
  __goblint_check(x == 5); // 2^32 + 5 truncated to 32 bits
  return x == 0U; // no ikind mismatch
}

static void wider(long x) {
  __goblint_check(x == -1);
}

int main(void) {
  wide_cb *f = (wide_cb *)&narrow;
  f(4294967301UL);
  int_cb *g = (int_cb *)&wider;
  g(-1);
  return 0;
}
