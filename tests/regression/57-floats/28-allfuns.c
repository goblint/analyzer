// PARAM: --enable allfuns
#include <goblint.h>
#include <math.h>
#include <stdlib.h>

void f(double x, double y, int n) {
  __goblint_check(cos(x) == 1.0); // UNKNOWN!
  __goblint_check(fmax(x, y) == 0.0); // UNKNOWN!
  __goblint_check(abs(n) == 0); // UNKNOWN!
}

int main(void) {
  return 0;
}
