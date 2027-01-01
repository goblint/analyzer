// PARAM: --enable ana.int.interval
// A shift by an unbounded amount computed 1 << its maximum, which exhausted the memory (fzy).
#include <goblint.h>

int main() {
  unsigned int step = 0;
  unsigned int x;
  while (!(x % (unsigned int)(2 << step))) {
    step++;
  }
  __goblint_check(1); // reachable

  int y = 1 << (step % 4);
  __goblint_check(y >= 1);
  __goblint_check(y <= 8);

  unsigned int z = 16U >> (step % 4);
  __goblint_check(z <= 16);
  return 0;
}
