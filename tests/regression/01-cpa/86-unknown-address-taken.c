// PARAM: --enable sem.unknown_function.address-taken --disable sem.unknown_function.invalidate.globals
#include <goblint.h>

int g, h, other_g, never_g;

void set(int *p) {
  g = 1;
}

void other(void) {
  other_g = 1;
}

void never(int *p) {
  never_g = 1;
}

int main() {
  long x = (long)&set; // set's address is taken
  void (*o)(void) = other; // other's address is taken
  void (*f)(int *) = (void (*)(int *))x;
  f(&h); // WARN (Goblint does not know the function)
  __goblint_check(g == 0); // UNKNOWN! (set)
  __goblint_check(h == 0); // UNKNOWN! (a library function, which may write h)
  __goblint_check(other_g == 0); // other takes no argument
  __goblint_check(never_g == 0); // never's address is not taken
  if (g == 2) {
    never(&h);
    o();
  }
  return 0;
}
