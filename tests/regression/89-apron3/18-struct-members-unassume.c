// SKIP PARAM: --set ana.activated[+] apron --set ana.apron.domain polyhedra --set ana.activated[+] unassume --set witness.yaml.unassume 18-struct-members-unassume.yml
#include <goblint.h>
// Using polyhedra instead of octagon, because the former has no narrowing and really needs the witness.
struct counter { int i; int unused; };

int main() {
  struct counter s;
  s.i = 0;
  while (s.i < 100)
    s.i++;
  __goblint_check(s.i == 100);
  return 0;
}
