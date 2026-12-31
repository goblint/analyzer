Invariants on struct members are expressed using the original struct variable:

  $ goblint --set ana.activated[+] apron --set sem.int.signed_overflow assume_none --enable witness.yaml.enabled --set witness.yaml.invariant-types '["loop_invariant"]' 13-struct-members-witness.c
  [Info][Deadcode] Logical lines of code (LLoC) summary:
    live: 9
    dead: 0
    total lines: 9
  [Info][Witness] witness generation summary:
    location invariants: 0
    loop invariants: 16
    flow-insensitive invariants: 0
    loop transition invariants: 0
    total generation entries: 1

  $ yamlWitnessStrip < witness.yml | grep value:
        value: (long long )n + 1LL >= (long long )s.in.a
        value: (long long )n >= (long long )s.x
        value: (long long )s.in.a + (long long )n >= 1LL
        value: (long long )s.in.a + 99LL >= (long long )n
        value: (long long )s.in.a == (long long )s.x + 1LL
        value: (long long )s.x + (long long )n >= 0LL
        value: (long long )s.x + (long long )s.in.a >= 1LL
        value: (long long )s.x + 100LL >= (long long )n
        value: 0 <= n
        value: 0 <= s.x
        value: 1 <= s.in.a
        value: 200LL >= (long long )s.x + (long long )n
        value: 201LL >= (long long )s.in.a + (long long )n
        value: 201LL >= (long long )s.x + (long long )s.in.a
        value: s.in.a <= 127
        value: s.x <= 127

  $ goblint --set ana.activated[+] apron --set sem.int.signed_overflow assume_none --set witness.yaml.validate witness.yml 13-struct-members-witness.c
  [Info][Deadcode] Logical lines of code (LLoC) summary:
    live: 9
    dead: 0
    total lines: 9
  [Success][Witness] invariant confirmed: 0 <= n (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: 0 <= s.x (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: 1 <= s.in.a (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: s.in.a <= 127 (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: s.x <= 127 (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: 200LL >= (long long )s.x + (long long )n (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: 201LL >= (long long )s.in.a + (long long )n (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: 201LL >= (long long )s.x + (long long )s.in.a (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: (long long )n + 1LL >= (long long )s.in.a (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: (long long )s.in.a + 99LL >= (long long )n (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: (long long )s.in.a + (long long )n >= 1LL (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: (long long )s.x + 100LL >= (long long )n (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: (long long )s.x + (long long )n >= 0LL (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: (long long )s.x + (long long )s.in.a >= 1LL (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: (long long )n >= (long long )s.x (13-struct-members-witness.c:12:3)
  [Success][Witness] invariant confirmed: (long long )s.in.a == (long long )s.x + 1LL (13-struct-members-witness.c:12:3)
  [Info][Witness] witness validation summary:
    confirmed: 16
    unconfirmed: 0
    refuted: 0
    error: 0
    unchecked: 0
    unsupported: 0
    disabled: 0
    total validation entries: 16
