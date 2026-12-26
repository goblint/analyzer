  $ goblint --enable ana.sv-comp.functions 31-unknown-return.c
  [Success][Assert] Assertion "x == 42UL" will succeed (31-unknown-return.c:13:3-13:27)
  [Warning][Assert] Assertion "x == 42UL" is unknown. (31-unknown-return.c:16:3-16:27)
  [Warning][Assert] Assertion "a == 1UL" is unknown. (31-unknown-return.c:24:3-24:26)
  [Warning][Assert] Assertion "b == 2UL" is unknown. (31-unknown-return.c:25:3-25:26)
  [Success][Assert] Assertion "c == 3L" will succeed (31-unknown-return.c:29:3-29:26)
  [Info][Imprecise] Invalidating expressions: & c (31-unknown-return.c:31:3-31:11)
  [Warning][Assert] Assertion "c == 3L" is unknown. (31-unknown-return.c:33:3-33:26)
  [Info][Deadcode] Logical lines of code (LLoC) summary:
    live: 17
    dead: 0
    total lines: 17
