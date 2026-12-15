//PARAM: --enable ana.sv-comp.functions --enable ana.int.interval --enable ana.base.arrays.nullbytes
#include <goblint.h>
#include <string.h>

extern int __VERIFIER_nondet_int(void);

int main(void) {
    char dst[16] = "abcd";
    char src[8] = "xyz";

    if (__VERIFIER_nondet_int())
        src[1] = '\0';

    strcat(dst, src); // NOWARN

    // Implicitly zero-initialized trailing bytes are not tracked precisely,
    // so no definite null byte is known after the imprecise concatenation.
    size_t len = strlen(dst); // TODO NOWARN

    __goblint_check(len >= 5); // SUCCESS
    __goblint_check(len != 5); // UNKNOWN
    __goblint_check(len <= 7); // UNKNOWN
    __goblint_check(len == 6); // UNKNOWN

    return 0;
}