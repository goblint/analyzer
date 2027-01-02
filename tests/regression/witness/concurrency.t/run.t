  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency concurrency.c
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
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
      extension_version: "0.3"
      compilation:
        target: x86_64-linux-gnu
        flags: []
      threads:
        main:
          kind: main
          entry: main
        main_worker_15_3:
          kind: spawn
          entry: worker
          parent: main
          site:
            offset: 260
            text: pthread_create(&thread, 0, worker, 0)
          instance: 0
      points:
        main_at_17_3:
          thread: main
          side: before
          location:
            file_name: concurrency.c
            line: 17
            column: 3
            function: main
        main_at_18_3:
          thread: main
          side: before
          location:
            file_name: concurrency.c
            line: 18
            column: 3
            function: main
        main_worker_15_3_at_7_3:
          thread: main_worker_15_3
          side: before
          location:
            file_name: concurrency.c
            line: 7
            column: 3
            function: worker
        main_worker_15_3_at_8_3:
          thread: main_worker_15_3
          side: before
          location:
            file_name: concurrency.c
            line: 8
            column: 3
            function: worker
      objects:
        lock_object_lock:
          kind: global
          name: lock
          site:
            offset: 22
            text: static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
          instances: one
          bytes: 40
        object_shared:
          kind: global
          name: shared
          site:
            offset: 79
            text: static int shared;
          instances: one
          bytes: 4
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
      - id: accesses_1
        predicate: accesses
        during: whole
        thread: main_worker_15_3
        region: region_shared
        kinds:
        - read
        - write
      - id: must_joined_1
        predicate: must_joined
        during: whole
        at: main_at_17_3
        thread: main_worker_15_3
      - id: not_mhp_1
        predicate: not_mhp
        during: whole
        left: main_worker_15_3_at_7_3
        right: main_at_17_3
      - id: not_mhp_2
        predicate: not_mhp
        during: whole
        left: main_worker_15_3_at_8_3
        right: main_at_18_3

Thread selectors, points, joins and accesses. The join inside the CHECK macro gets no point, because
the macro expands to several statements on its line: the first point after it is used instead.
The readers created in the loop are a class (instance all), whose facts hold for all of them: it cannot be
joined. Accesses to the _Atomic counter are atomic.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path threads.yml threads.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.

  $ sed -n '/  content:/,$p' threads.yml
    content:
      extension_version: "0.3"
      compilation:
        target: x86_64-linux-gnu
        flags: []
      threads:
        main:
          kind: main
          entry: main
        main_producer_25_13:
          kind: spawn
          entry: producer
          parent: main
          site:
            offset: 445
            text: pthread_create(&p, NULL, producer, NULL)
          instance: 0
        main_reader_29_5_all:
          kind: spawn
          entry: reader
          parent: main
          site:
            offset: 632
            text: pthread_create(&r[i], NULL, reader, &results[i])
          instance: all
      points:
        main_at_27_3:
          thread: main
          side: before
          location:
            file_name: threads.c
            line: 27
            column: 3
            function: main
        main_producer_25_13_at_12_3:
          thread: main_producer_25_13
          side: before
          location:
            file_name: threads.c
            line: 12
            column: 3
            function: producer
        main_reader_29_5_all_at_18_3:
          thread: main_reader_29_5_all
          side: before
          location:
            file_name: threads.c
            line: 18
            column: 3
            function: reader
      objects:
        object_counter:
          kind: global
          name: counter
          site:
            offset: 129
            text: static _Atomic int counter;
          instances: one
          bytes: 4
        object_data:
          kind: global
          name: data
          site:
            offset: 157
            text: static int data;
          instances: one
          bytes: 4
        object_results:
          kind: global
          name: results
          site:
            offset: 174
            text: static int results[2];
          instances: one
          bytes: 8
      regions:
        region_counter:
          object: object_counter
          offset: 0
          length:
        region_data:
          object: object_data
          offset: 0
          length:
        region_results:
          object: object_results
          offset: 0
          length:
      locks: {}
      epochs:
        whole:
          kind: whole
      facts:
      - id: accesses_1
        predicate: accesses
        during: whole
        thread: main_producer_25_13
        region: region_counter
        kinds:
        - atomic_read
        - atomic_write
      - id: accesses_2
        predicate: accesses
        during: whole
        thread: main_producer_25_13
        region: region_data
        kinds:
        - write
      - id: accesses_3
        predicate: accesses
        during: whole
        thread: main_reader_29_5_all
        region: region_counter
        kinds:
        - atomic_read
      - id: accesses_4
        predicate: accesses
        during: whole
        thread: main_reader_29_5_all
        region: region_results
        kinds:
        - write
      - id: must_joined_1
        predicate: must_joined
        during: whole
        at: main_at_27_3
        thread: main_producer_25_13
      - id: must_joined_2
        predicate: must_joined
        during: whole
        at: main_reader_29_5_all_at_18_3
        thread: main_producer_25_13
      - id: not_mhp_1
        predicate: not_mhp
        during: whole
        left: main_producer_25_13_at_12_3
        right: main_reader_29_5_all_at_18_3
      - id: not_mhp_2
        predicate: not_mhp
        during: whole
        left: main_producer_25_13_at_12_3
        right: main_at_27_3

not_mhp between conflicting accesses: ordered by thread creation (config), by mutual exclusion alone (counter,
as main never joins the worker), but not for the racing unprotected writes.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path locks.yml locks.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ sed -n '/    facts:/,$p' locks.yml
      facts:
      - id: protects_1
        predicate: protects
        during: whole
        lock: lock_m
        region: region_counter
      - id: accesses_1
        predicate: accesses
        during: whole
        thread: main_worker_20_3
        region: region_config
        kinds:
        - read
      - id: accesses_2
        predicate: accesses
        during: whole
        thread: main_worker_20_3
        region: region_counter
        kinds:
        - read
        - write
      - id: accesses_3
        predicate: accesses
        during: whole
        thread: main_worker_20_3
        region: region_unprotected
        kinds:
        - write
      - id: not_mhp_1
        predicate: not_mhp
        during: whole
        left: main_worker_20_3_at_9_3
        right: main_at_19_3
      - id: not_mhp_2
        predicate: not_mhp
        during: whole
        left: main_worker_20_3_at_11_3
        right: main_at_22_3

A spinlock is exported as a mutex, as it is only ever held exclusively.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path spinlock.yml spinlock.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ sed -n '/    locks:/,/    epochs:/{/    epochs:/!p};/predicate: protects/,/region:/p' spinlock.yml
      locks:
        lock_s:
          object: lock_object_s
          kind: mutex
        predicate: protects
        during: whole
        lock: lock_s
        region: region_counter

The multi-threaded phase of main is an interval epoch from before the line of its thread creations to before the
first line after the joins, where main is single-threaded again. Markers on macro lines denote the boundary before
the macro expansion. Goblint's weak protection ignores main's single-threaded accesses, so counter is protected
in the epoch, but late is not: main writes it single-threaded after the last join, before the epoch's exit. Instead,
late is protected in an epoch whose exit is before the line of the last join, so main's write is after it, while the
worker joined there may still run in it.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path epoch.yml epoch.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ sed -n '/main_at_2[15]_3:$/,/function:/p;/    epochs:/,/- id: accesses_1/{/- id: accesses_1/!p}' epoch.yml
        main_at_21_3:
          thread: main
          side: before
          location:
            file_name: epoch.c
            line: 21
            column: 3
            function: main
        main_at_25_3:
          thread: main
          side: before
          location:
            file_name: epoch.c
            line: 25
            column: 3
            function: main
      epochs:
        whole:
          kind: whole
        shared:
          kind: interval
          thread: main
          entry: main_at_21_3
          exit: main_at_25_3
          bindings: []
        initialized_21_3_until_24_3:
          kind: interval
          thread: main
          entry: main_at_21_3
          exit: main_at_24_3
          bindings: []
      facts:
      - id: protects_1
        predicate: protects
        during: shared
        lock: lock_m
        region: region_counter
      - id: protects_2
        predicate: protects
        during: initialized_21_3_until_24_3
        lock: lock_m
        region: region_late

An access through an unknown pointer can only reach globals whose address escapes, here table, whose address main
stores in a global. The worker's unknown write therefore only suppresses its accesses fact for table, not for counter,
and main's unknown write in the epoch does not prevent claiming counter in the epoch either.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path pointers.yml pointers.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ sed -n '/    epochs:/,/- id: must_joined_1/{/- id: must_joined_1/!p}' pointers.yml
      epochs:
        whole:
          kind: whole
        shared:
          kind: interval
          thread: main
          entry: main_at_24_3
          exit: main_at_26_3
          bindings: []
      facts:
      - id: protects_1
        predicate: protects
        during: shared
        lock: lock_m
        region: region_counter
      - id: accesses_1
        predicate: accesses
        during: whole
        thread: main_worker_24_13
        region: region_counter
        kinds:
        - read
        - write

If the globals have external linkage, the source file defining lookup may take the address of counter, too, so the same
holds for counter as for table: no fact is claimed for it.

  $ sed 's/^static int/int/' pointers.c > external.c
  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path external.yml external.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ grep -A4 'predicate: \(protects\|accesses\)' external.yml
  [1]

Likewise if the unknown pointer is not returned by a function, but stored in an object of another source file.

  $ sed 's/^extern int \*lookup(void);/extern int *elsewhere;/; s/lookup()/elsewhere/' external.c > external-object.c
  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path external-object.yml external-object.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ grep -A4 'predicate: \(protects\|accesses\)' external-object.yml
  [1]

But if the file uses nothing from other source files except libraries known to Goblint, no one else can take the address
of counter, despite its external linkage. Main calls the now defined lookup in its multi-threaded phase, so there is no
shared epoch, but, like late above, counter is protected in an epoch that ends before main writes it.

  $ sed 's/^extern int \*lookup(void);/static int *lookup(void) { return (int *) (long) rand(); }/' external.c > complete.c
  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path complete.yml complete.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ grep -A6 'predicate: \(protects\|accesses\)' complete.yml
        predicate: protects
        during: initialized_24_3_until_26_3
        lock: lock_m
        region: region_counter
      - id: accesses_1
        predicate: accesses
        during: whole
        thread: main_worker_24_13
        region: region_counter
        kinds:
        - read
        - write

With witness.yaml.concurrency.whole-program, the file is assumed to be the whole program, so lookup is from a library,
which cannot take the address of counter either. The facts are the same as for pointers.c.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --enable witness.yaml.concurrency.whole-program --set witness.yaml.path whole-program.yml external.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  [Warning] The concurrency witness exporter implicitly disables sem.unknown_function.invalidate.globals with witness.yaml.concurrency.whole-program: a library function cannot refer to the program's globals by name.
  [Warning] The concurrency witness exporter implicitly enables sem.unknown_function.address-taken with witness.yaml.concurrency.whole-program: an unknown function is a library function or one of the program's whose address is taken and whose type allows the call.
  $ sed -n '/    epochs:/,/- id: must_joined_1/{/- id: must_joined_1/!p}' whole-program.yml
      epochs:
        whole:
          kind: whole
        shared:
          kind: interval
          thread: main
          entry: main_at_24_3
          exit: main_at_26_3
          bindings: []
      facts:
      - id: protects_1
        predicate: protects
        during: shared
        lock: lock_m
        region: region_counter
      - id: accesses_1
        predicate: accesses
        during: whole
        thread: main_worker_24_13
        region: region_counter
        kinds:
        - read
        - write

An address that is taken does not escape if it is only kept in local variables, whose values Goblint tracks, and only
passed to the file's functions or to library functions that do not keep it. Here, this holds for tx and name, so the
worker's unknown write cannot reach them, but not for the address of published, which main passes to the undefined
publish, nor for those of returned and stored, which get returns and main stores in a global. Nor does it hold for
the address of the float level, which the worker casts to a pointer to unsigned char to write one of its bytes
without the lock: Goblint does not track such casts, which turn the write into an access through an unknown pointer,
so the address of a float always escapes. Only tx and name are protected.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path contained.yml contained.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ grep -A4 'predicate: protects' contained.yml
        predicate: protects
        during: whole
        lock: lock_m
        region: region_tx
      - id: protects_2
        predicate: protects
        during: whole
        lock: lock_m
        region: region_name
      - id: accesses_1

Locks can be struct fields or array elements, and they can protect fields of a struct instead of a whole global.
The exported regions are the largest parts of which all accesses, including those before the first thread is created,
hold the lock: data, pos (both its fields), mixed.x but not mixed.y, the array items as a whole, and element.
In the epoch, also start is protected, which main initializes without the lock before, but not late, which main
writes without the lock in it; late is protected in an epoch that ends before. Main copies copied without the lock
while the workers run, so it is only protected in an epoch that ends before the copy. Nothing is claimed for config and
by_pointer, which are accessed without the lock, the bit-field flag, and overlay, whose other union member is.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path fields.yml fields.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ sed -n '/^ *regions:/,/^ *epochs:/p' fields.yml | grep -v '^ *epochs:'
      regions:
        region_copied:
          object: object_copied
          offset: 0
          length:
        region_element:
          object: object_element
          offset: 0
          length:
        region_overlay:
          object: object_overlay
          offset: 0
          length:
        region_s:
          object: object_s
          offset: 0
          length:
        region_s.data:
          object: object_s
          offset: 4
          length: 4
        region_s.items:
          object: object_s
          offset: 28
          length: 16
        region_s.late:
          object: object_s
          offset: 48
          length: 4
        region_s.mixed.x:
          object: object_s
          offset: 20
          length: 4
        region_s.pos:
          object: object_s
          offset: 12
          length: 8
        region_s.start:
          object: object_s
          offset: 8
          length: 4
      locks:
        lock_locks.1:
          object: lock_object_locks
          offset: 40
          kind: mutex
        lock_s.m:
          object: object_s
          offset: 56
          kind: mutex
  $ grep -A3 'predicate: protects' fields.yml
        predicate: protects
        during: whole
        lock: lock_s.m
        region: region_s.data
  --
        predicate: protects
        during: whole
        lock: lock_s.m
        region: region_s.pos
  --
        predicate: protects
        during: whole
        lock: lock_s.m
        region: region_s.mixed.x
  --
        predicate: protects
        during: whole
        lock: lock_s.m
        region: region_s.items
  --
        predicate: protects
        during: whole
        lock: lock_locks.1
        region: region_element
  --
        predicate: protects
        during: shared
        lock: lock_s.m
        region: region_s.start
  --
        predicate: protects
        during: initialized_58_3_until_60_3
        lock: lock_s.m
        region: region_copied
  --
        predicate: protects
        during: initialized_58_3_until_62_3
        lock: lock_s.m
        region: region_s.late

If main initializes a region without the lock, before it starts the threads, but never joins them, there is no shared
epoch. Instead, the fact is scoped to an interval epoch of main without an exit, which lasts until the end of the
execution: from an entry point after which main accesses the region only with the lock. Main's accesses before it, also
in the helper setup, happen before it and are not in the epoch. Of the valid epochs, the one with the most points at
which other threads may run is chosen, and of these the smallest one. Thus, epochs that only differ by main's
single-threaded code are the same: table and config share the epoch from right before the thread creation. Main also
writes racy without the lock while the worker runs, so its epoch only starts after that write: the remaining accesses
hold the lock.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path initialization.yml initialization.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ sed -n '/main_at_3[13]_3:$/,/function:/p;/    epochs:/,/- id: accesses_1/{/- id: accesses_1/!p}' initialization.yml
        main_at_31_3:
          thread: main
          side: before
          location:
            file_name: initialization.c
            line: 31
            column: 3
            function: main
        main_at_33_3:
          thread: main
          side: before
          location:
            file_name: initialization.c
            line: 33
            column: 3
            function: main
      epochs:
        whole:
          kind: whole
        initialized_31_3:
          kind: interval
          thread: main
          entry: main_at_31_3
          bindings: []
        initialized_33_3:
          kind: interval
          thread: main
          entry: main_at_33_3
          bindings: []
      facts:
      - id: protects_1
        predicate: protects
        during: initialized_31_3
        lock: lock_m
        region: region_table
      - id: protects_2
        predicate: protects
        during: initialized_31_3
        lock: lock_m
        region: region_config
      - id: protects_3
        predicate: protects
        during: initialized_33_3
        lock: lock_m
        region: region_racy

The initialization can also happen after other threads have been started, as long as these do not access the region.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path late.yml late.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ sed -n '/    epochs:/,/- id: accesses_1/{/- id: accesses_1/!p}' late.yml
      epochs:
        whole:
          kind: whole
        initialized_26_3:
          kind: interval
          thread: main
          entry: main_at_26_3
          bindings: []
      facts:
      - id: protects_1
        predicate: protects
        during: initialized_26_3
        lock: lock_m
        region: region_ready

The entry and exit points can also be in a function that main calls once, at most once per call, such as run, which
initializes counter and then creates and joins the worker. Main reads total without the lock after run returns, so
its epoch needs an exit, and the one with the most points at which the worker may run is around the call of run.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path callee.yml callee.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ sed -n '/main_at_21_3:$/,/function:/p;/    epochs:/,/- id: accesses_1/{/- id: accesses_1/!p}' callee.yml
        main_at_21_3:
          thread: main
          side: before
          location:
            file_name: callee.c
            line: 21
            column: 3
            function: run
      epochs:
        whole:
          kind: whole
        initialized_29_3_until_30_3:
          kind: interval
          thread: main
          entry: main_at_29_3
          exit: main_at_30_3
          bindings: []
        initialized_21_3:
          kind: interval
          thread: main
          entry: main_at_21_3
          bindings: []
      facts:
      - id: protects_1
        predicate: protects
        during: initialized_29_3_until_30_3
        lock: lock_m
        region: region_total
      - id: protects_2
        predicate: protects
        during: initialized_21_3
        lock: lock_m
        region: region_counter

pthread_once calls its init routine in the same thread, so main's accesses in init happen both at the direct call and
at the pthread_once call, and the epoch starts after the latter.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path once.yml once.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ sed -n '/    epochs:/,/- id: accesses_1/{/- id: accesses_1/!p}' once.yml
      epochs:
        whole:
          kind: whole
        initialized_25_3:
          kind: interval
          thread: main
          entry: main_at_25_3
          bindings: []
      facts:
      - id: protects_1
        predicate: protects
        during: initialized_25_3
        lock: lock_m
        region: region_config

The entry point must be visited at most once. Here, all statements after the initialization are in the loop, so the
epoch starts at the point after the initialization, i.e., after the completion of its statement.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path loop.yml loop.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ grep -A4 'predicate: protects' loop.yml
        predicate: protects
        during: initialized_after_18_3
        lock: lock_m
        region: region_data
      - id: accesses_1

Allocations are objects, too, one for each allocating call. With ana.malloc.unique_address_count set to 1, the pool
has one generation, as main allocates it once, so its lock is a single concrete lock, which protects its count. The
nodes have many generations, which the global list_lock protects. Like heap memory in general, allocations may be the
target of unknown pointers.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set ana.malloc.unique_address_count 1 --set witness.yaml.path heap.yml heap.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ sed -n '/^ *objects:/,/^ *epochs:/p' heap.yml | grep -v '^ *epochs:'
      objects:
        lock_object_list_lock:
          kind: global
          name: list_lock
          site:
            offset: 277
            text: static pthread_mutex_t list_lock = PTHREAD_MUTEX_INITIALIZER;
          instances: one
          bytes: 40
        object_alloc_27_17:
          kind: allocation
          name: alloc_27_17
          site:
            offset: 711
            text: malloc(sizeof(struct node))
          instances: many
          bytes: 16
        object_alloc_41_15:
          kind: allocation
          name: alloc_41_15
          site:
            offset: 1014
            text: malloc(sizeof(struct pool))
          instances: one
          bytes: 48
        object_flag:
          kind: global
          name: flag
          site:
            offset: 423
            text: 'static int *flag; // an allocation of an int: no struct, but its
              size is known'
          instances: one
          bytes: 8
        object_head:
          kind: global
          name: head
          site:
            offset: 339
            text: static struct node *head; // protected by list_lock, as are the values
              of all nodes
          instances: one
          bytes: 8
      regions:
        region_alloc_27_17:
          object: object_alloc_27_17
          offset: 0
          length:
        region_alloc_41_15.count:
          object: object_alloc_41_15
          offset: 40
          length: 4
        region_flag:
          object: object_flag
          offset: 0
          length:
        region_head:
          object: object_head
          offset: 0
          length:
      locks:
        lock_alloc_41_15.m:
          object: object_alloc_41_15
          offset: 0
          kind: mutex
        lock_list_lock:
          object: lock_object_list_lock
          kind: mutex
  $ grep -A4 'predicate: protects' heap.yml
        predicate: protects
        during: whole
        lock: lock_list_lock
        region: region_head
      - id: protects_2
        predicate: protects
        during: whole
        lock: lock_list_lock
        region: region_alloc_27_17
      - id: protects_3
        predicate: protects
        during: shared
        lock: lock_alloc_41_15.m
        region: region_alloc_41_15.count
      - id: accesses_1

The exporter leaves the option at its default, 0, as unique heap variables can make the analysis much slower. Then the
pool has many generations, and its lock is a per-instance lock, which needs symb_locks (see below): here, its count is
not protected.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path heap-default.yml heap.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ grep -A4 'predicate: protects' heap-default.yml | grep 'region:'
        region: region_head
        region: region_alloc_27_17

With symb_locks, a lock in the same instance of a struct as an accessed field is held, too. In an allocation of many
generations, it is a per-instance lock: the mutex of each account protects the history of the same account, and its
balance after main has initialized all of them. A for loop is entered before its initialization, not again from its
body. The bonus of the first account is written under the lock of another, which protects nothing. Fields of null
pointers, such as those of the accounts that the workers could get, are not memory that unknown pointers may point to.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set 'ana.activated[+]' var_eq --set 'ana.activated[+]' symb_locks --set witness.yaml.path instance.yml instance.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ sed -n '/^ *locks:/,/^ *bindings:/p' instance.yml
      locks:
        lock_alloc_28_20.m:
          object: object_alloc_28_20
          offset: 0
          kind: mutex
      epochs:
        whole:
          kind: whole
        initialized_34_3:
          kind: interval
          thread: main
          entry: main_at_34_3
          bindings: []
  $ grep -A4 'predicate: protects' instance.yml
        predicate: protects
        during: whole
        lock: lock_alloc_28_20.m
        region: region_alloc_28_20.history
      - id: protects_2
        predicate: protects
        during: initialized_34_3
        lock: lock_alloc_28_20.m
        region: region_alloc_28_20.balance
      - id: accesses_1

In an array of structs, a lock in the same element as an accessed field is a per-element lock: the mutex of each bucket
protects the count of the same bucket, in the global array and in the allocation, whose accesses name elements of the
bucket struct, so it is an array of buckets of unknown length. The hits are written without a lock.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set 'ana.activated[+]' var_eq --set 'ana.activated[+]' symb_locks --set witness.yaml.path buckets.yml buckets.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ sed -n '/^ *regions:/,/^ *epochs:/p' buckets.yml
      regions:
        region_alloc_30_3.-.count:
          object: object_alloc_30_3
          offset: 40
          length: 4
          stride: 48
          count:
        region_global_buckets:
          object: object_global_buckets
          offset: 0
          length:
        region_global_buckets.-.count:
          object: object_global_buckets
          offset: 40
          length: 4
          stride: 48
          count: 8
        region_heap_buckets:
          object: object_heap_buckets
          offset: 0
          length:
        region_n:
          object: object_n
          offset: 0
          length:
      locks:
        lock_alloc_30_3.-.m:
          object: object_alloc_30_3
          offset: 0
          stride: 48
          count:
          kind: mutex
        lock_global_buckets.-.m:
          object: object_global_buckets
          offset: 0
          stride: 48
          count: 8
          kind: mutex
      epochs:
  $ grep -A4 'predicate: protects' buckets.yml
        predicate: protects
        during: whole
        lock: lock_global_buckets.-.m
        region: region_global_buckets.-.count
      - id: protects_2
        predicate: protects
        during: whole
        lock: lock_alloc_30_3.-.m
        region: region_alloc_30_3.-.count
      - id: accesses_1

Facts for whole objects consider accesses through unknown pointers, too: the worker's unlocked write through the result
of lookup may write table, so table is not protected by m.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path lookup.yml lookup.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ grep -A4 'predicate: protects' lookup.yml
  [1]

Inline assembly is not ignored. The worker takes a spinlock whose word is exchanged in assembly. If Goblint ignored the
assembly, fas would return the 1 it got, the worker would spin forever, and its unlocked write to data would be dead,
so m would wrongly protect data. Instead, the outputs of the assembly get unknown values and are accessed: the worker
reads and writes spin, and m protects nothing.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path asm.yml asm.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ grep -A6 'predicate: \(protects\|accesses\)' asm.yml
        predicate: accesses
        during: whole
        thread: main_worker_23_3
        region: region_data
        kinds:
        - write
      - id: accesses_2
        predicate: accesses
        during: whole
        thread: main_worker_23_3
        region: region_spin
        kinds:
        - read
        - write

A call of a defined function with the wrong number of arguments is analyzed, with the arguments that the function
declares. The worker calls increment, which takes no argument, through a pointer to a function that takes one, and
increment writes counter without m. So m does not protect counter, and the witness only has the workers' accesses.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path wrong-arguments.yml wrong-arguments.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  $ grep -A3 'predicate: \(protects\|accesses\)' wrong-arguments.yml
        predicate: accesses
        during: whole
        thread: main_worker_22_3
        region: region_counter
  --
        predicate: accesses
        during: whole
        thread: main_worker_23_3
        region: region_counter

A call that Goblint ignores blocks all facts. In each program, a worker writes counter without m in a function that
Goblint does not analyze, so m would wrongly protect counter. The worker calls increment through a pointer cast from
an integer, so Goblint does not know the function it calls:

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path unknown-call.yml unknown-call.c | grep 'concurrency facts'
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  [Warning][Witness] no concurrency facts exported: the analysis ignored a call of an unknown function, or of a library function with the wrong number of arguments (withheld: 1 protects, 2 accesses, 1 thread facts)
  $ sed -n '/    facts:/,$p' unknown-call.yml
      facts: []

A thread's start routine is a pointer cast from an integer, so Goblint does not know the function the thread runs:

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path unknown-thread.yml unknown-thread.c | grep 'concurrency facts'
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  [Warning][Witness] no concurrency facts exported: the analysis ignored a call of an unknown function, or of a library function with the wrong number of arguments (withheld: 1 protects, 2 accesses, 1 thread facts)
  $ sed -n '/    facts:/,$p' unknown-thread.yml
      facts: []

In the whole program, an unknown function is a library function, or a function of the program whose address it takes,
as it does for increment, and whose type allows the call. So Goblint calls both kinds, and m does not protect counter:

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --enable witness.yaml.concurrency.whole-program --set witness.yaml.path unknown-call-whole.yml unknown-call.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  [Warning] The concurrency witness exporter implicitly disables sem.unknown_function.invalidate.globals with witness.yaml.concurrency.whole-program: a library function cannot refer to the program's globals by name.
  [Warning] The concurrency witness exporter implicitly enables sem.unknown_function.address-taken with witness.yaml.concurrency.whole-program: an unknown function is a library function or one of the program's whose address is taken and whose type allows the call.
  $ grep -A3 'predicate: \(protects\|accesses\)' unknown-call-whole.yml
        predicate: accesses
        during: whole
        thread: main_worker_23_3
        region: region_counter
  --
        predicate: accesses
        during: whole
        thread: main_worker_24_3
        region: region_counter

Likewise, a thread whose start routine is unknown runs a library function, rogue, or worker, which all take a pointer. Its selector cannot name
its entry function at the site, so the witness does not export it, but its accesses count: m does not protect counter.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --enable witness.yaml.concurrency.whole-program --set witness.yaml.path unknown-thread-whole.yml unknown-thread.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  [Warning] The concurrency witness exporter implicitly disables sem.unknown_function.invalidate.globals with witness.yaml.concurrency.whole-program: a library function cannot refer to the program's globals by name.
  [Warning] The concurrency witness exporter implicitly enables sem.unknown_function.address-taken with witness.yaml.concurrency.whole-program: an unknown function is a library function or one of the program's whose address is taken and whose type allows the call.
  $ grep 'entry:' unknown-thread-whole.yml
          entry: main
          entry: worker
          entry: worker
  $ grep -A3 'predicate: \(protects\|accesses\)' unknown-thread-whole.yml
        predicate: accesses
        during: whole
        thread: main_worker_22_3
        region: region_counter
  --
        predicate: accesses
        during: whole
        thread: main_worker_23_3
        region: region_counter

Goblint assumes by default that a function without a definition may write every global, so the worker's call of
lib_init loses the function in the global table, and Goblint ignores the call through it:

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path table.yml table.c | grep 'unknown functions\|concurrency facts'
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  [Warning][Imprecise][Call] Function pointer *(handlers[0]) may contain unknown functions. (table.c:17:3-17:16)
  [Warning][Imprecise][Call] Function pointer *(handlers[0]) may contain unknown functions.
  [Warning][Witness] no concurrency facts exported: the analysis ignored a call of an unknown function, or of a library function with the wrong number of arguments (withheld: 0 protects, 0 accesses, 1 thread facts)

In the whole program, lib_init belongs to a library, which cannot refer to the table by name. So Goblint keeps the
table and calls increment only, which writes counter without m:

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --enable witness.yaml.concurrency.whole-program --set witness.yaml.path table-whole.yml table.c | grep 'unknown functions\|concurrency facts'
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.
  [Warning] The concurrency witness exporter implicitly disables sem.unknown_function.invalidate.globals with witness.yaml.concurrency.whole-program: a library function cannot refer to the program's globals by name.
  [Warning] The concurrency witness exporter implicitly enables sem.unknown_function.address-taken with witness.yaml.concurrency.whole-program: an unknown function is a library function or one of the program's whose address is taken and whose type allows the call.
  [1]
  $ grep -A3 'predicate: \(protects\|accesses\)' table-whole.yml | grep 'region:' | sort | uniq -c
        2       region: region_counter
        2       region: region_handlers

Threads created in a loop by a thread created once are a class with a singleton parent. The threads that the threads
of a class create are a class below it, here all grandchildren of all helpers.

  $ goblint --enable witness.yaml.enabled --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency --set witness.yaml.path classes.yml classes.c > /dev/null
  [Warning] The concurrency witness exporter implicitly activates threadJoins analysis.
  [Warning] The concurrency witness exporter implicitly activates thread analysis.
  [Warning] The concurrency witness exporter implicitly disables sem.thread.fail: its facts are about successful pthread calls.
  [Warning] The concurrency witness exporter implicitly disables sem.asm.ignore: its facts must also hold for inline assembly.

  $ sed -n '/^ *threads:/,/^ *points:/p' classes.yml | grep -v '^ *points:'
      threads:
        main:
          kind: main
          entry: main
        main_boss_39_3:
          kind: spawn
          entry: boss
          parent: main
          site:
            offset: 821
            text: pthread_create(&b, NULL, boss, NULL)
          instance: 0
        main_boss_39_3_helper_30_5_all:
          kind: spawn
          entry: helper
          parent: main_boss_39_3
          site:
            offset: 617
            text: pthread_create(&h[i], NULL, helper, NULL)
          instance: all
        main_boss_39_3_helper_30_5_all_grandchild_19_3_all:
          kind: spawn
          entry: grandchild
          parent: main_boss_39_3_helper_30_5_all
          site:
            offset: 338
            text: pthread_create(&g, NULL, grandchild, NULL)
          instance: all

  $ sed -n '/- id: accesses_1/,/- id: not_mhp_1/{/- id: not_mhp_1/!p}' classes.yml
      - id: accesses_1
        predicate: accesses
        during: whole
        thread: main_boss_39_3_helper_30_5_all
        region: region_config
        kinds:
        - read
      - id: accesses_2
        predicate: accesses
        during: whole
        thread: main_boss_39_3_helper_30_5_all
        region: region_total
        kinds:
        - read
        - write
      - id: accesses_3
        predicate: accesses
        during: whole
        thread: main_boss_39_3_helper_30_5_all_grandchild_19_3_all
        region: region_seen
        kinds:
        - read
        - write
      - id: must_joined_1
        predicate: must_joined
        during: whole
        at: main_at_41_3
        thread: main_boss_39_3
