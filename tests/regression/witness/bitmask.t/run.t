The combined bounds subsume the sign mask on CELLCOUNT and the three leading zero bits of i.

  $ goblint --enable ana.sv-comp.functions --set exp.architecture 32bit --enable ana.int.interval --enable ana.int.bitfield --set ana.int.refinement fixpoint --enable witness.yaml.enabled --set witness.yaml.invariant-types '["loop_invariant"]' bitmask.c
  [Info][Deadcode] Logical lines of code (LLoC) summary:
    live: 8
    dead: 0
    total lines: 8
  [Info][Witness] witness generation summary:
    location invariants: 0
    loop invariants: 4
    flow-insensitive invariants: 0
    loop transition invariants: 0
    total generation entries: 1

  $ yamlWitnessStrip < witness.yml
  - entry_type: invariant_set
    content:
    - invariant:
        type: loop_invariant
        location:
          file_name: bitmask.c
          line: 13
          column: 5
          function: main
        value: 1 <= i
        format: c_expression
    - invariant:
        type: loop_invariant
        location:
          file_name: bitmask.c
          line: 13
          column: 5
          function: main
        value: 5 <= CELLCOUNT
        format: c_expression
    - invariant:
        type: loop_invariant
        location:
          file_name: bitmask.c
          line: 13
          column: 5
          function: main
        value: CELLCOUNT <= 2147483645
        format: c_expression
    - invariant:
        type: loop_invariant
        location:
          file_name: bitmask.c
          line: 13
          column: 5
          function: main
        value: i <= 429496730
        format: c_expression
