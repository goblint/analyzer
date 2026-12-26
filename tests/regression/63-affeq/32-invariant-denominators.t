The normalized row is x + y/2 - z/6 + 1/6 = 0.

  $ check_witness () {
  >   goblint --set ana.activated[+] affeq "$1" ana.affeq.sparse --enable ana.sv-comp.functions --set sem.int.signed_overflow assume_none --disable ana.base.invariant.enabled --disable ana.relation.invariant.one-var --enable witness.yaml.enabled 32-invariant-denominators.c > /dev/null &&
  >   yamlWitnessStrip < witness.yml | grep 'value:'
  > }
  $ check_witness --enable
        value: (3LL * (long long )y + 6LL * (long long )x) + 1LL == (long long )z
  $ check_witness --disable
        value: (3LL * (long long )y + 6LL * (long long )x) + 1LL == (long long )z
