// SKIP PARAM: --enable ana.int.def_exc --set sem.int.signed_overflow "assume_none"
// Reduced with creduce from sv-benchmarks/c/recursified_nla-digbench/recursified_ps6.c
#include <goblint.h>

void a(int *b) {
    int *d = b;
    __goblint_assume(6 - *d * *d * *d); // TODO NOCRASH
    *d = *d + 1;
    a(d);
}

int c = 1290;

int main(void) {
    a(&c);
    return 0;
}
