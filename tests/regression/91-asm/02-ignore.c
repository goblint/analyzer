// By default, inline assembly is ignored (unsoundly).
#include <goblint.h>

int main() {
  int z = 5;
  __asm__("movl $1, %0" : "=r" (z));
  __goblint_check(z == 5); // unsound: the asm sets z to 1
  return 0;
}
