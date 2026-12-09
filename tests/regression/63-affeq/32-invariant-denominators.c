// SKIP PARAM: --set ana.activated[+] affeq --enable ana.sv-comp.functions --set sem.int.signed_overflow assume_none
// CRAM: check the exported equality from a row with fractional entries.

extern int __VERIFIER_nondet_int(void);

int main(void) {
  int x = __VERIFIER_nondet_int();
  int y = __VERIFIER_nondet_int();
  int z = 6 * x + 3 * y + 1;
  return 0;
}
