// Builtin versions of abort, exit, etc. do not return and do not invalidate globals.
// https://github.com/goblint/analyzer/issues/2443
#include <goblint.h>

int g = 1;

int main(int argc, char **argv) {
  switch (argc) {
    case 1:
      __builtin_abort();
      __goblint_check(0); // NOWARN (unreachable)
      g = 2;
      break;
    case 2:
      __builtin_exit(0);
      __goblint_check(0); // NOWARN (unreachable)
      g = 2;
      break;
    case 3:
      __builtin__exit(0);
      __goblint_check(0); // NOWARN (unreachable)
      g = 2;
      break;
    case 4:
      __builtin__Exit(0);
      __goblint_check(0); // NOWARN (unreachable)
      g = 2;
      break;
    case 5:
      __builtin_trap();
      __goblint_check(0); // NOWARN (unreachable)
      g = 2;
      break;
    default:
      break;
  }

  __goblint_check(g == 1);
  return 0;
}
