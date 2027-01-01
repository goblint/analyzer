// PARAM: --enable allfuns --enable ana.float.interval
#include <goblint.h>
#include <math.h>

struct sample {
  _Float16 x;
  double y;
};

void f(_Float16 x, struct sample s) {
  __goblint_check(cos(x) > 0.0); // UNKNOWN!
  __goblint_check(fmax(s.x, s.y) > 0.0); // UNKNOWN!
}

int main(void) {
  return 0;
}
