//PARAM: --enable ana.sv-comp.functions --enable ana.int.interval --enable ana.base.arrays.nullbytes
#include <goblint.h>
#include <string.h>

extern int __VERIFIER_nondet_int(void);

int main(void) {
    char dst[16] = "abcd";
    char src[8] = "xyz";

    if (__VERIFIER_nondet_int())
        src[1] = '\0';

    strcat(dst, src);

    return 0;
}