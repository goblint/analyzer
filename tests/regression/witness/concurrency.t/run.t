  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency concurrency.c
  [Info][Deadcode] Logical lines of code (LLoC) summary:
    live: 12
    dead: 0
    total lines: 12
  [Info][Witness] witness generation summary:
    location invariants: 0
    loop invariants: 0
    flow-insensitive invariants: 0
    loop transition invariants: 0
    total generation entries: 1
  [Info][Race] Memory locations race summary:
    safe: 1
    vulnerable: 0
    unsafe: 0
    total memory locations: 1

  $ sed -n '/  content:/,$p' witness.yml
    content:
      extension_version: "0.2"
      compilation:
        target: x86_64-linux-gnu
        flags: []
      threads:
        main:
          kind: main
          entry: main
      points: {}
      objects:
        object_shared:
          kind: global
          name: shared
          site:
            offset: 79
            text: static int shared;
          instances: one
          bytes: 4
        lock_object_lock:
          kind: global
          name: lock
          site:
            offset: 22
            text: static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
          instances: one
          bytes: 40
      regions:
        region_shared:
          object: object_shared
          offset: 0
          length:
      locks:
        lock_lock:
          object: lock_object_lock
          kind: mutex
      epochs:
        whole:
          kind: whole
      facts:
      - id: protects_1
        predicate: protects
        during: whole
        lock: lock_lock
        region: region_shared
