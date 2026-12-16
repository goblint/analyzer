// Reduced from SV-Benchmarks array-tiling/mbpr5.c.
// Keep the first loop's bounds and omit the array updates.
extern int __VERIFIER_nondet_int(void);

int CELLCOUNT;

int main(void) {
  CELLCOUNT = __VERIFIER_nondet_int();
  if (CELLCOUNT > 1) {
    if (CELLCOUNT % 5 != 0)
      return 1;

    for (int i = 1; i <= CELLCOUNT / 5; i++) {
    }
  }
  return 0;
}
