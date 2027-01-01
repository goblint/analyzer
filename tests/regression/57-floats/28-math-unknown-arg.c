// PARAM: --enable allfuns --enable ana.float.interval --enable ana.float.evaluate_math_functions
// f is analyzed without a caller, so the values of its parameters are unknown. Math functions crashed on them.
#include <math.h>
#include <goblint.h>

double f(double x, double y) {
  double c = cos(x);
  __goblint_check(1); // reachable
  double m = fmax(x, y);
  __goblint_check(1); // reachable
  if (isnan(x)) {
    __goblint_check(1); // reachable
  }
  if (isless(x, y)) {
    __goblint_check(1); // reachable
  }
  return c + m;
}

int main() {
  return 0;
}
