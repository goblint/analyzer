//PARAM: --enable ana.sv-comp.functions --enable ana.int.interval --enable ana.base.arrays.nullbytes
#include <goblint.h>
#include <string.h>

extern int __VERIFIER_nondet_int(void);

int main(void) {
    char src[8] = "xyz";

    if (__VERIFIER_nondet_int())
        src[1] = '\0';

    // Source length is 1 or 3; the destination has sufficient space.
    char dst[16] = "abcd";
    strcat(dst, src); // TODO NOWARN due to fortified calls on macOS

    // Appends exactly one character and a terminator, fitting in 6 bytes.
    // Using the original source length incorrectly allows length 3.
    char bounded_dst[6] = "abcd";
    strncat(bounded_dst, src, 1); // TODO NOWARN due to fortified calls on macOS

    return 0;
}