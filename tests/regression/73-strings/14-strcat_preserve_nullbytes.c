//PARAM: --enable ana.sv-comp.functions --enable ana.int.interval --enable ana.base.arrays.nullbytes
#include <goblint.h>
#include <string.h>

extern int __VERIFIER_nondet_int(void);

int main(void) {
    char dst[16] = "abcd";
    char src[8] = "xyz";

    if (__VERIFIER_nondet_int())
        src[1] = '\0';

    dst[8] = '\0';

    __goblint_check(dst[8] == '\0'); // SUCCESS

    strcat(dst, src); // TODO NOWARN due to fortified calls on macOS

    __goblint_check(dst[8] == '\0'); // SUCCESS

    size_t len = strlen(dst); // NOWARN

    __goblint_check(len >= 5); // SUCCESS
    __goblint_check(len <= 8); // SUCCESS

    return 0;
}