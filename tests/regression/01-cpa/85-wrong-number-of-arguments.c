#include <goblint.h>

int g;

void set(int v) {
  g = v;
}

void add(int a, int b) {
  g = a + b;
}

int main() {
  void (*f)(int, int) = (void (*)(int, int))set;
  f(1, 2); // WARN (one argument too many, which set ignores)
  __goblint_check(g == 1);

  void (*h)(int) = (void (*)(int))add;
  h(1); // WARN (one argument too few, so b is unknown)
  __goblint_check(g == 1); // UNKNOWN!
  return 0;
}
