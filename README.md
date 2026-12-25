# Goblint

## C-to-Rust concurrency witness extension

Goblint can export the proposed `x_c2rust_concurrency` extension alongside its
normal SV-COMP YAML 2.1 invariant entries:

```sh
./goblint --enable witness.yaml.enabled \
  --set 'witness.yaml.entry-types[*]' x_c2rust_concurrency program.c
```

The exporter emits whole-execution facts, and `protects` also for parts of main's
execution; omission means unknown:

- `protects` for the largest regions of global objects and allocations, whole objects or
  fields of structs, such that a concrete or per-instance mutex, possibly a struct field or array element, is held
  at all accesses that may reach them, including those before the first thread is created
  and those through unknown pointers, an rwlock at least in read mode for reads. Arrays and unions are not split, and bit-fields are
  not exported. A pointer to a field is assumed to only be used for accessing that field,
  as in the race analysis;
- otherwise, `protects` scoped to the `shared` interval epoch of main, if that holds for
  the accesses in it: from before the line on which main starts its threads to before the
  first line after the joins where it is single-threaded again. These are all accesses in
  multi-threaded mode and main's accesses in single-threaded mode inside the epoch. A
  marker's visits are the feasible CFG edges entering its line from elsewhere, other than
  those entering it again from within, e.g., from a `for` loop's body to its increment, so
  markers also work on lines with macros such as `CHECK(pthread_create(...))`. The epoch is only
  emitted if these markers alternate on all paths of main (thus not for spawns or joins in
  loops);
- otherwise, `protects` scoped to an interval epoch of main that excludes main's accesses
  without the mutex, e.g., its initialization of the region, which other threads always
  access with the mutex. It starts at a marker after which main accesses the region only
  with the mutex until its exit, if it has one; without one, it lasts until the end of
  the execution. A marker is before a line or after a line of instructions that only
  leads to a loop head, in main or in a function that main calls once (at call sites of
  which each path takes at most one; static or in the whole program, not used as a value,
  no `setjmp`). Markers are not in loops, and the exit is in the function of the entry,
  following it on all paths. Main's accesses are those in single-threaded mode or at
  nodes that only main reaches; one in a callee happens at all calls that may lead to it,
  including through function pointers, and one at a node on the feasible edges entering
  it that may make it. Of the valid epochs in which another thread may run, the one with
  the most nodes at which one may run is chosen, and of these the smallest one, so the
  entry is usually right before the first thread creation. Each distinct epoch is
  emitted once;
- `accesses` upper bounds of access kinds per spawned thread and global object,
  distinguishing atomic accesses by library flag or `_Atomic` lvalue type;
- `must_joined` at the first point where a thread is must-joined (inherited joins included);
- `not_mhp` between points of different threads that Goblint orders, either by
  thread creation and joins (MHP) or by a common concrete lock that both threads
  must hold exclusively there. It is emitted for pairs of points whose statements
  access a common global, at least one of them writing it, and between a joined
  thread's first point and the `must_joined` point.

An access through an unknown pointer may reach a global only if its address escapes, or if
it has external linkage and the file uses functions or objects that are neither defined in
it nor known to Goblint as library ones: their source file may name it. An address does not
escape if pointers derived from it are only kept in local variables and parameters whose
address is not taken, and only dereferenced, compared, or passed to the file's functions or
to library functions that neither keep nor return them. Everything else lets it escape, e.g.,
storing it, returning it, casting it to an integer or to a pointer to a float, or passing it
to unknown code or through a function pointer. With
`--enable witness.yaml.concurrency.whole-program`, the file is assumed to be the whole
program, so everything it does not define comes from libraries, which cannot name its
globals. Calls of another source file's functions that access a global by name are not
accesses for Goblint, so without this option such functions must not access globals.

Allocations are objects, one per allocating call (`malloc`, `calloc`, `realloc`,
`posix_memalign`, or a wrapper of them). Their type is the struct whose fields the accesses
and locks name, otherwise bytes of the allocated size; without either, they are not exported.
An allocation has one generation if a unique thread calls it at most once, as Goblint's
unique heap variable tells with `ana.malloc.unique_address_count` set to 1, and then its
locks are concrete. The exporter leaves the option at its default, 0, as it can make the
analysis much slower; then all allocations have many generations. In those, a lock in the
same instance of a struct as the accessed field, as in `pthread_mutex_lock(&a->m);
a->balance++;`, is a per-instance lock: it only protects regions of its own allocation, in
each generation the lock of that generation. Such locks come from the `symb_locks` analysis
(with `var_eq`), at offsets of fields, also for accesses to arrays in them; trylocks do not
count, and writes need a mutex or an rwlock held for writing. Like other heap memory,
allocations may be the target of unknown pointers, but a field of a null pointer is no
object's memory, nor is a stream's `FILE` object or the memory it reaches, such as that of
`stderr`, which belongs to the library (C11 7.21.3), unless the program gives a stream its own
memory or functions (`setvbuf`, `setbuf`, `fmemopen`, `fopencookie`, and the like).

Thread selectors are only exported for history-based thread IDs from main whose
creations are direct `pthread_create` calls naming the entry function, each at a
different site. A unique ID is the first creation at its site by its unique parent,
`instance: 0`. If that parent may create there again, e.g., in a loop, Goblint gives the
later threads a non-unique ID (a class), and both IDs are exported together as
`instance: "all"`, so their facts hold for all of them (`accesses` and `not_mhp`, not
`must_joined`). The threads that the threads of a class create are a class below it,
whose facts hold for all IDs that may denote them: Goblint's non-unique IDs are a prefix
of creations followed by a set of further creations in any order. Points are only exported at a line's first statement, and only if
all statements on that line start there: CIL columns after macro expansions do
not match the source. The exporter implicitly activates the `threadJoins` and
`thread` analyses, and disables `sem.thread.fail`: like the extension's profile,
it assumes that `pthread_create` and `pthread_join` succeed (return zero). It also
disables `sem.asm.ignore`, under which Goblint ignores inline assembly, so that, e.g.,
a spinlock implemented in assembly does not make the code after it dead. Instead, the
output operands of inline assembly get unknown values and are written, its input operands
are read, and with a `"memory"` clobber, the memory reachable from its inputs may be read
and written. Assembly that accesses memory in any other way is not supported. Existing
witness output is unchanged unless the extension entry type is requested.
Use `entry-types[+]` instead to append it to ordinary invariant entries.
[![GitHub release status](https://img.shields.io/github/v/release/goblint/analyzer)](https://github.com/goblint/analyzer/releases)
[![opam package status](https://badgen.net/opam/v/goblint)](https://opam.ocaml.org/packages/goblint)
[![Zenodo DOI](https://zenodo.org/badge/2066905.svg)](https://zenodo.org/badge/latestdoi/2066905)

[![locked workflow status](https://github.com/goblint/analyzer/actions/workflows/locked.yml/badge.svg)](https://github.com/goblint/analyzer/actions/workflows/locked.yml)
[![unlocked workflow status](https://github.com/goblint/analyzer/actions/workflows/unlocked.yml/badge.svg)](https://github.com/goblint/analyzer/actions/workflows/unlocked.yml)
[![Coverage Status](https://coveralls.io/repos/github/goblint/analyzer/badge.svg?branch=master)](https://coveralls.io/github/goblint/analyzer?branch=master)
[![docker workflow status](https://github.com/goblint/analyzer/actions/workflows/docker.yml/badge.svg)](https://github.com/goblint/analyzer/actions/workflows/docker.yml)
[![Documentation Status](https://readthedocs.org/projects/goblint/badge/?version=latest)](https://goblint.readthedocs.io/en/latest/?badge=latest)
[![project chat](https://img.shields.io/badge/zulip-join_chat-brightgreen.svg)](https://goblint.zulipchat.com)

Documentation can be browsed on [Read the Docs](https://goblint.readthedocs.io/en/latest/) or [GitHub](./docs/).

## Installing
Both for using an up-to-date version of Goblint or developing it, the best way is to install from source by cloning this repository.
For benchmarking Goblint, please follow the [Benchmarking guide on Read the Docs](https://goblint.readthedocs.io/en/latest/user-guide/benchmarking/).

### Linux
1. Install [opam](https://opam.ocaml.org/doc/Install.html) 2.2 or newer.
2. Make sure the following are installed: `git`, `patch`, `m4`, `autoconf`, `libgmp-dev`, `libmpfr-dev` and `pkg-config`.
3. Run `make setup` to install OCaml and dependencies via opam.
4. Run `make` to build Goblint itself.
5. Run `make install` to install Goblint into the opam switch for usage via switch's `PATH`.
6. _Optional:_ See [`scripts/bash-completion.sh`](./scripts/bash-completion.sh) for setting up bash completion for Goblint arguments.

### MacOS
1. Install GCC with `brew install gcc grep` (first run `xcode-select --install` if you don't want to build it from source). Goblint requires GCC while macOS's default `cpp` is Clang, which will not work.
2. ONLY for M1 (ARM64) processor: homebrew changed its install location from `/usr/local/` to `/opt/homebrew/`. For packages to find their dependecies execute `sudo ln -s /opt/homebrew/{include,lib} /usr/local/`.
3. Continue using Linux instructions (the formulae in brew for `patch`, `libgmp-dev`, `libmpfr-dev` are `gpatch`, `gmp`, `mpfr`, respectively).

### Windows
1. Install [WSL2](https://docs.microsoft.com/en-us/windows/wsl/install-win10). Goblint is not compatible with WSL1.
2. Continue using Linux instructions in WSL.

### Other
* **[opam](https://opam.ocaml.org/packages/goblint/)**. Install [opam](https://opam.ocaml.org/doc/Install.html) and run `opam install goblint`.
* **[devcontainer](./.devcontainer/).** Select "Reopen in Container" in VS Code and continue with `make` using Linux instructions in devcontainer.
* **[Docker (GitHub Container Registry)](https://github.com/goblint/analyzer/pkgs/container/analyzer)**. Run `docker pull ghcr.io/goblint/analyzer:latest` (or `:nightly`).
* **Docker (repository).** Clone and run `docker build -t goblint .`.
* **Vagrant.** Clone and run `vagrant up && vagrant ssh`.


## Running
To confirm that building worked, you can try running Goblint as follows:
```
./goblint tests/regression/04-mutex/01-simple_rc.c
```
To confirm that installation into the opam switch worked, you can try running Goblint as follows:
```
goblint tests/regression/04-mutex/01-simple_rc.c
```
To confirm that the Docker container worked, you can try running Goblint as follows:
```
docker run -it --rm -v $(pwd):/data goblint /data/tests/regression/04-mutex/01-simple_rc.c
```
If pulled from GitHub Container Registry, use the container name `ghcr.io/goblint/analyzer:latest` (or `:nightly`) instead.

For further information, see [documentation](https://goblint.readthedocs.io/en/latest/user-guide/running/).

## Acknowledgements

Work on Goblint was supported in part by Deutsche Forschungsgemeinschaft (DFG) (47140942/1480 [PUMA](https://gepris.dfg.de/gepris/projekt/4714094), 378803395/2428 [ConVeY](http://convey.in.tum.de)), ARTEMIS Joint Undertaking (269335 MBAT), ITEA3 project 14014 ASSUME, the Shota Rustaveli National Science Foundation of Georgia [FR-21-7973](https://viam.science.tsu.ge/new/index.php?lang=eng&page=projects&subpage=111), the Estonian Research Council ([IUT2-1](https://www.etis.ee/Portal/Projects/Display/561b7b1d-d1dd-43a2-90e5-0661de823823?lang=ENG), [PSG61](https://www.etis.ee/Portal/Projects/Display/743243bb-15c2-47b3-9c10-e7d86a9a276d?lang=ENG)), and the Estonian Centre of Excellence in IT (EXCITE), funded by the European Regional Development Fund.

We also thank [Zulip](https://zulip.com) for providing free Zulip Cloud Standard hosting for the Goblint project. Zulip is an open-source modern team chat app designed to keep both live and asynchronous conversations organized.
