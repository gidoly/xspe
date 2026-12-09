# ctil

## Index

* [Memory](#memory)
* [Workers](#workers)
* [The input digest](#the-input-digest)
* [The run cache](#the-run-cache)
* [Engines](#engines)
* [Usage](#usage)
* [Lowering](#lowering)
  * [Integers: exact, or trap](#integers-exact-or-trap)
  * [Floats](#floats)
  * [Partial evaluation](#partial-evaluation)
  * [Data and control](#data-and-control)
  * [Weak sections](#weak-sections)
  * [Weak waits](#weak-waits)
  * [Calls once for each page](#calls-once-for-each-page)
  * [Independent loops](#independent-loops)
  * [The C prefix](#the-c-prefix)
  * [Resolutes](#resolutes)

ctil (Clisp TranspILer) is the build-time tool that turns the description
into C99. It is C99 itself (`tools/ctil/src`).

| File | Role |
|---|---|
| `lisp.h` | Object model (conses, symbols, 512-bit integers, floats, strings, vectors, structs, hash tables, streams) and the GC interface |
| `ival.c` | Exact 512-bit integer arithmetic for transpile-time constants |
| `obj.c` | Cells, symbols, lists, errors, and the mark-and-sweep garbage collector |
| `reader.c` | The standard CL reader: `#+`/`#-` (feature `:ctil`), radix integers, backquote, `#n=` and `#n#` (no circular object), `#.` (evaluated as read; refused under `*read-eval*` nil) |
| `print.c` | `prin1` / `princ`, with `*print-circle*` labels and `*print-readably*` (an error for an object that does not read back) |
| `worker.c` | Worker processes for a long search (below) |
| `digest.c` | The digest of what an evaluation read, for the search cache (below) |
| `runcache.c` | A whole run kept in a cache outside the tree, `--cache` (below) |
| `engine.c`, `engine.h` | The engines: ctil's own parts written in the static subset, lowered into ctil and run as C (below) |
| `paths.c` | Where the build's tree has the prelude and the symbols' file |
| `eval.c` | The evaluator: special operators, non-local exits, lambda lists, multiple values |
| `builtin.c` | Built-in functions: numbers, lists, strings, hash tables, structs, `format`, streams |
| `lower.c` | Lowering of the static subset to C99 |
| `../lisp/prelude.lisp` | The standard CL macros and functions written in Lisp (`setf`, `loop`, `defstruct`, ...) |
| `../resolute/` | C99 implementations of the host interfaces, per platform |

## Memory

Every Lisp object is a cell of a mark-and-sweep heap. The roots are the
symbol table, registered static variables, and a conservative scan of the C
stack and registers. Strings, vectors, struct slots and hash arrays are
malloc'd and freed with their cell. The small integers -256..1023 are shared.
The evaluator caches macro expansions per form, and the cache is cleared at
each collection.

The conses an evaluation needs only while it runs (a call's argument list,
the bindings of a lambda list, LET and MULTIPLE-VALUE-BIND, the entries of
BLOCK and TAGBODY) are not heap cells: they come from the evaluator's stack
and go back when their form returns or is left by a non-local exit. What
could keep one past that copies it to the heap first: a closure (its
environment), a &rest list, LIST and VALUES. A collection that finds one held
by a heap object or a root stops ctil with an internal error.

* `CTIL_GC_STATS=1` prints each collection.
* `CTIL_GC_STRESS=N` collects every N allocations (to test the GC).

## Workers

The evaluator keeps its state in globals with no locks, so a long search
runs on more cores in copies of ctil, not in threads (`worker.c`).
`worker-map` (`src/core/worker.lisp`) forks the workers after the setup.
The items wait in one pipe that every worker reads, so a worker that ends
an item early takes the next. A worker prints each item's result when the
item ends, with `*print-circle*` labels (`#1=`, `#1#`) for what the result
holds more than once, so the result that ctil reads back has the same
sharing; two items' results share nothing, whichever worker took them. A
result must read back (`*print-readably*`): a hash table, a struct or a
function in it is the item's error. ctil puts the results in item order,
writes what each item printed in that order, and adds the counts of
`*worker-counts*`. A worker that fails stops the others, and ctil stops
with the item and the worker's error. A function that leaves the map in a
worker (a `throw` or a `return-from` to a place outside it) is such an
error. When ctil itself ends (killed, a timeout, a crash), the system ends
each worker with it at once, in the middle of its item (Linux's
`PR_SET_PDEATHSIG`, FreeBSD's `PROC_PDEATHSIG_CTL`), so none is left at work;
elsewhere (macOS) each worker stops at the item under way and says so on
stderr.

* `CTIL_WORKERS=N` (1 to 256) gives the count. Not set, it is 1: the search
  runs in ctil alone. Where there is no `fork` or Win32 worker spawning
  (MS-DOS), the count is always 1. It is 1 in a worker too: a map inside a
  map runs in the worker that meets it. The build's searches take
  `XSPE_CTIL_WORKERS`; a test takes the variable from the environment of
  ctest.
* The plans are the same with any count only when a search gives an item
  the same result whatever items it did before it (`isel_workers`).
* A worker repeats the work that a cache of the search shares between
  items (the prices of the plans, the lane tiles), so the time does not
  fall as 1/N.
* A worker is a copy of ctil, and the memory that it fills is its own: about
  0.3 GiB for an SPU or PPU worker, 1.2 GiB for an AArch32 worker.

## The input digest

A search's result follows from what ctil read before it, and from ctil
itself. `digest.c` notes each input in order: the bytes of each file loaded,
the path and the bytes of each file opened for reading, the path of a probed
file and whether it is there, each environment value the Lisp reads. Not the
path of a file loaded: the same bytes from another file are the same input.

* `(%input-digest NAME)` is SHA-256 of ctil's own binary (`/proc/self/exe`,
  else the path it was started by: an error when it can read neither), the
  notes so far and NAME, as 64 hex digits. Two evaluations that read the
  same things before they ask give the same digest.
* The binary counts without the paths of the prelude and of the symbols'
  file, the only bytes in it that say where it was built (`paths.c` holds
  them in a field of a fixed length, and their bytes are inputs as loads). So
  two trees built from the same sources with the same compiler and flags are
  the same ctil, and a cache serves both; `eval_digest` checks it with
  `ctil_moved`, the same ctil with those files elsewhere. Debug information
  holds paths too: a build with it (`RelWithDebInfo`, `Debug`) shares with
  the trees of its own folders alone.
* `(%cache-read PATH)` gives the file PATH as a string, NIL when there is
  none, and `(%cache-write PATH STRING)` writes it through a temporary file
  renamed over PATH, so that a reader gets the whole file or none. Neither
  is an input: a search that ran and one that a cache gave back leave the
  same notes for what comes after.
* `CTIL_WORKERS` is not an input: the plans are the same with any count
  (`isel_workers`).

PAIR-SEARCH keeps a pair's plans under that digest in the build's search
cache ([isel.md](isel.md#the-search-cache)); `eval_digest` tests the notes.

## The run cache

`--cache DIR` keeps whole runs in the folder DIR, as ccache keeps
compilations (`runcache.c`). What a run gives (what it prints on both
streams, and the file `--emit` writes) follows from ctil itself, the mode and
its options, the files it was started with, and whatever the Lisp reads
besides: an environment value, a file that it opens, loads or probes.

* The first four are known before anything is evaluated, and their digest is
  the run's key: ctil as the input digest has it, `--eval` or `--emit`, the
  resolutes and the prefix, and of each file its bytes and its name after the
  last `/` (the emitted C says `name:line` where a check may fail). The
  folders of the files are no input. The key also holds the environment
  values ctil's own C reads, `CTIL_GC_STATS` and `CTIL_GC_STRESS`.
* `DIR/<key>.inputs` lists, for each run kept under the key, what that run
  read besides (a line for each: its kind, how it read, its name) and the
  name of its result. `DIR/<result>.run` is a result: the emitted file, then
  stdout, then stderr.
* A run whose key has a kept run that read besides what reads the same now
  takes that result: it writes the file, prints both streams, says on stderr
  `ctil: the run cache had this run: <file>`, and evaluates nothing. Any other
  run goes on as without `--cache`, its streams copied on their way out, and
  is kept when it ends well (`ctil: this run is kept in the run cache:
  <file>`).
* Not kept, each said on stderr with why: a run whose Lisp opened a file for
  writing (a run taken from the cache would not write it), one that read
  something two ways, one whose files changed while it ran. A run that fails
  is not kept, and says nothing more than its error.
* A run that names a folder of its files in what it gives (a warning's
  `path:line`) is kept for the runs started with the same paths alone:
  another tree runs its own and is kept beside it.
* What a run reads that is in neither, and why it cannot change the bytes:
  * `CTIL_WORKERS`: the plans are the same with any count (`isel_workers`),
    and what the workers read is noted as what ctil reads.
  * The clock (`get-internal-real-time`): it bounds a plan search, and a
    search past its limit ends the run with an error, which is never kept;
    and it times the proofs under `KIT_PROVE_TIMES`, an environment value the
    Lisp reads, so one in the run's list.
  * What `%cache-read` reads: a kept search is the search's own result
    (`isel_searchcache`). A run that is taken writes nothing to the search
    cache.
  * The folders of the files it was started with, unless the run names one
    in what it gives (below).
  * The process: its id names temporary files only; objects are indices
    into containers, never addresses, and STOKE's chains start from fixed
    seeds.
  * The host's CPU reaches ctil as a file (`gen/hostcpu.lisp`), and ctil
    compiled for it is another binary: both in the key.
* The folder of the search cache is in the list of a run that searches
  (`XSPE_SEARCH_CACHE`, an environment value the Lisp reads): trees that
  share the run cache share the search cache too, or the runs that search
  are kept apart.
* The Vulkan device of STOKE's chains (`XSPE_STOKE_GPU`) is in the list of a
  run that asks it anything, by what the device says of itself.
* Two runs with the same inputs give the same bytes. A result that differs
  from the one kept under its name (the file, or stdout) stops ctil with
  both named: the second is left in `DIR/<result>.differs`.
* `--cache-max MIB` is the most DIR's files may take (0, the default: no
  limit). Past it, a run that keeps a result removes the files taken or kept
  longest ago, and what a run that died left a day ago or more
  (`*.tmp`). Nothing else is removed: delete the folder to empty it.
* The copy of the streams is a process of its own (or threads of its own on
  Windows): where there is neither (MS-DOS) `--cache` is refused.

The build passes `XSPE_CTIL_CACHE` and `XSPE_CTIL_CACHE_MAX`
(`cmake/ctilcache.cmake`) to the runs that cost the most: the machine's C
(`kit.c`) and the plans and tables of `cmake/isplans.cmake`.

* empty (the default): the environment variable `XSPE_CTIL_CACHE` at
  configure time when it is set, else `<build>/ctil-cache`, so each tree
  keeps its own: a branch switched back, a change taken back;
* an absolute path: a folder that trees share. A new tree of sources that
  another tree built takes its runs and runs no ctil step;
* `OFF`: nothing kept, every run runs. Any other value stops the configure,
  named.

`XSPE_CTIL_CACHE_MAX` (1024) is the folder's limit in MiB. `eval_runcache`
tests the cache against runs without one, and `kit_runcache` emits the
build's `kit.c` again without it and compares the bytes.

The C that ctil emits is compiled through ccache when it is installed
(`XSPE_CCACHE`, `cmake/ccache.cmake`: empty for that, `ON` to require it,
`OFF` for none; a `CMAKE_C_COMPILER_LAUNCHER` that is set stays). ccache's
base directory is the build tree, and `kit.c`'s compile names no path outside
it (the resolutes' headers by the link `<build>/resolute`), so a tree whose
`kit.c` and headers hold the bytes another tree compiled takes its
`kit.c.o`. `XSPE_CCACHE_DIR` is ccache's folder for the build: empty for
`CCACHE_DIR` of the environment at the first configure, else ccache's own;
or an absolute path. `build_ccache` tests the launcher on two trees.

## Engines

An engine is a part of ctil written in the description's static subset
([lisp.md](lisp.md#the-static-subset)) instead of C: the Lisp is the one
definition, ctil lowers it into itself, and the evaluator runs that C in
place of the Lisp. The e-graph's store (`src/isel/egcore.lisp`, which
`src/isel/egraph.lisp` uses) is the first.

* An engine's entries are `(define-engine-entry engine name c-name
  lambda-list body...)` (`src/core/host.lisp`): a `define-entry` of their
  own list, `*ctil-engines*`, so a kit that loads the file lowers none of
  it. Every argument has a declared integer type, of 64 bits at most, and so
  has the result.
* The file ends with `#+ctil (%engine 'name)`. That names the file as the
  engine's, and from there on the evaluator runs the entries as the C this
  ctil was built with, when the file is byte for byte the one the C was
  lowered from (its SHA-256 is in the C). Another file of that name (an
  experiment's copy) runs as Lisp, and ctil says so on stderr. A ctil built
  without the engine runs the Lisp and says nothing: that is the first
  stage, below. ECL runs the Lisp.
* `ctil --emit OUT.c --engine NAME --prefix P FILES...` lowers the entries
  of engine NAME instead of the kit's, with no resolute (`-R` adds some), and
  writes after them `P_trap` and a table of the entries for the evaluator
  (`engine.h`: each entry's symbol, its arguments' and result's types, and
  a call through one signature).
* A call whose argument is not an integer of the entry's type is an error
  that names the value and the type. A trap of the lowered code (an index
  out of its array, an integer that does not fit) is an error of the call
  that ran it: the engine's state is then of no use until it starts again.
* `(%natives nil)` turns the engines off with the other natives: the Lisp
  runs, on the Lisp's own copy of the engine's globals. `isel_egnative` runs
  the same random e-graphs both ways and compares every answer.

ctil is built in three stages (`tools/ctil/CMakeLists.txt`), as a compiler
that compiles itself: `ctil1` has no engine and lowers them into `ctil2`;
`ctil2` lowers them again into `ctil`, the one every other step runs. Today
the lowering itself uses no engine, so both stages give the same C
(`ctil_stages_egcore` compares them); once it does, the third stage is the
one built with the engines' own speed. The build lists each engine with its
C prefix and the files it is lowered from (`ctil_engines`,
`ctil_engine_prefix_<name>`, `ctil_engine_lisp_<name>`).

## Usage

```
ctil --read FILE...                print every form read
ctil --eval [--cache DIR [--cache-max MIB]] [-P PRELUDE] FILE...
                                   evaluate files after the prelude
ctil --emit OUT.c [--cache DIR [--cache-max MIB]] [-P PRELUDE] [-R unix,...]
     [--prefix NAME] [--engine ENGINE] FILE...
                                   evaluate, then lower every function
                                   reachable from the entries to C99;
                                   NAME (default kit) is the C prefix;
                                   ENGINE: the entries of that engine
                                   instead, with its table (Engines)
```

## Lowering

Every function reachable from the `define-entry` entries is lowered to C99,
specialised for the types of its arguments. ctil finds the entries and the host
interfaces (`*ctil-entries*`, `*ctil-hosts*`, `src/core/host.lisp`) in the
package `CORE` (or `CL-USER`).

### Integers: exact, or trap

* Each integer expression has an exact type `(unsigned-byte N)` or
  `(signed-byte N)`.
* Up to 64 bits a value is a C integer. From 65 to 128 bits (either sign) it
  is a `kit_u128` (`<prefix>_u128`), two's complement for signed types. That covers v128
  registers, `(+ u64 u64)`, 64x64 products and soft-float mantissas. From
  129 to 256 bits it is a `kit_u256` (two 128-bit halves): ymm registers,
  128x128 products, the signed 128-bit values of a 64-bit division. The
  helpers of the two wide classes are twins (`add128`, `add256`, ...).
* Under `(ldb (byte N P) ...)`, `(logand MASK ...)`, `wrap` and
  `(the (unsigned-byte N) ...)`, the operands of `+ - * logand logior logxor
  lognot ash` are computed modulo 2^N, in 64, 128 or 256 bits.
* An exact result whose inferred width exceeds its operands' class (128
  bits, or 256 when an operand is 256-bit) is computed with checked
  operations of that class: `(+ u128 u128)` stays checked 128-bit
  arithmetic, and `(wrap 256 (* a b))` is how a 256-bit product of
  narrower values is asked for. A join of values of at most 128 bits stays
  within 128. Narrowing a value into a smaller variable, slot or parameter
  is checked too. Checks trap only on a real overflow, where a safe CL
  signals an error; `CTIL_UNCHECKED` removes them.
* `(the (signed-byte N) x)` and `(the (unsigned-byte N) x)` are trusted, as
  SBCL trusts them at safety 0. This is how `sext` stays cheap.
* Shifts by a run-time count whose type is small (a 5-bit field, say) get
  a bounded result width. `ldb`/`dpb` accept run-time positions and sizes,
  checked to stay within 64, 128 or 256 bits.
* A rotate, `(logior (ash v s) (ash v (- s K)))` modulo at most 2^K (CORE's
  `rotl` and `rotr`), is one `kit_rotl` or `kit_rotl128` when K is at most
  64 or is 128, `v` an unsigned variable of at most K bits and `s` an
  unsigned variable no greater than K: no sign test on either count.
* Constants up to 256 bits have a run-time value (`kit_mk256`); a constant
  expression whose steps are wider is folded. CORE's `sext` of more than
  128 bits complements the complement's field instead of subtracting
  2^n, a constant of n + 1 bits.

### Floats

* `single-float`/`double-float` values are C `float`/`double`.
* CORE's IEEE primitives (`fadd`, `fmul`, ... on bit patterns,
  [float.md](float.md)) are recognized by name before they expand: in round
  to nearest even (a constant `:rne`) on `:f32`/`:f64`, the arithmetic, the
  f32/f64 conversions, `int-to-f` and the quiet comparisons lower to the
  host's C float operations (`ctilrt.h`), everything else to their exact
  reference in Lisp. Generated C is compiled with `-ffp-contract=off` (and
  `ctilrt.h` says `#pragma STDC FP_CONTRACT OFF`), and requires
  `FLT_EVAL_METHOD` 0.

### Partial evaluation

* Constant arguments specialise the callee (at most 8 specialisations per
  function). Variables bound to constants and never assigned are
  propagated. Arithmetic on constants is folded. A test known at compile
  time lowers only its live branch.
* Closures remember the package they were defined in, and macros in their
  bodies expand with `*package*` bound to it, as if compiled with their file.

### Data and control

* Struct and array values are pointers to their storage. Struct and array
  slots are embedded, so they cannot be replaced at run time. A struct with
  `:include` embeds its parent as the first member `base`.
* Globals (`defvar`/`defparameter`) become C data initialised from their
  compile-time values (trailing zeros left implicit). A global of 65536
  leaves or more whose nonzero leaves come to at most 4096 stores has no
  initialiser: it is zero storage, and a constructor stores those leaves,
  a run of 64 or more equal ones in an array as one loop. A table filled
  with one value is a loop, not one initialiser per element.
* A global's type is its declaim, or else its value's: an integer 64 bits
  (signed when negative), a float, a boolean, a struct, or a simple-vector
  of structs of one name or of integers (64 bits). A declaimed
  `(simple-vector N)` takes the element type from the value too. A struct
  element is stored in the array: a vector that holds one struct twice is
  refused (`tests/lower/gvec.lisp`, `tests/reject/svtwice.lisp`).
* The types of `let` variables and `block` results grow to a fixpoint. A
  variable that keeps growing is widened to 64 (or 128) bits and frozen.
  Expansions are memoised per form, so each pass sees the same forms.
* `(%slot-offset 'type 'slot)` lowers to `offsetof()` of the slot in the C
  struct, `(%entry-address 'name)` to the address of an entry's C function
  (entry prototypes come before every function); the evaluator gives 0. Use
  them through `slot-offset` and `entry-address` (`src/core/native.lisp`).
* A keyword is a value at run time: a number (`uint32_t`, from 1 in the
  order the lowering meets them) in variables, parameters, struct slots and
  globals of type `keyword`. `eq`, `eql` and `case` compare them; a
  constant keyword argument specialises its callee as an integer does, so
  its tests fold. A keyword is never nil: a value that is a keyword or nil
  has no run-time type, and comparing it is refused
  (`tests/lower/keyword.lisp`, `tests/reject/kwnil.lisp`).
* `&optional`/`&key` are resolved at the call site. A function whose value
  is always `nil` becomes `void`.
* `flet` and `labels` lift each local function to a function of its own:
  its first parameters are the variables of the function around it that
  its body may read, then its own; the forms call it through a local macro
  with those values, bound where the `flet` starts. A `labels` function
  calls its siblings the same way. Refused: a captured variable assigned in
  a local function or in the forms (the lifted function has a copy), and
  `#'f` of a local function (`tests/lower/flet.lisp`,
  `tests/reject/flet*.lisp`).
* Multiple values: `(values a b ...)` of two or more is a C struct whose
  members are the values (an integer in its 64-bit class), defined once
  per list of member types. They pass through the tail of the form that
  gives them (`progn`, `if`, `let`, `block` and `return-from`, a macro's
  expansion) and out of a function; `multiple-value-bind` and `nth-value`
  take them, and anywhere else the first is taken. Under
  `multiple-value-bind`, `floor` and `truncate` of two integers give the
  quotient and the remainder. Values whose types do not join are refused
  (`tests/lower/mvalues.lisp`, `tests/reject/mvmix.lisp`).
* Not yet: closures as values, special bindings,
  `catch`/`throw`/`unwind-protect`.

### Weak sections

ctil knows the description's host locks (`deflock`, `src/core/lock.lisp`). A
lock is `:strong` (always taken: the stripes of the 128-byte lines, the guest
hardware's own atomicity) or `:weakenable` (the machine lock of `src/sched`).
A build with the `weak-locks` switch (docs/design.md, "Build switches": on in
hle, off in mle and lle) runs `(weak-section (LOCK) form else)` as FORM
without the lock; any other build lowers ELSE and FORM is not in the program.

* A function is written once. What it does before a `(strongly (LOCK) ...)`
  is its uncontended path; reaching a `strongly` without the lock takes it
  (the lock's `:upgrade` function), and it stays taken to the section's end.
* Before lowering FORM, ctil walks every function it reaches, every branch
  taken, and refuses the program when code outside a `strongly` calls a host
  function that `lock-free-hosts` does not list (the lock's own take,
  release and waits among them), refers to a global that no `weak-globals`
  declares (`:frozen`: changes only while no weak section runs; `:own`: an
  array by thread), or assigns a `:frozen` one. The error names the chain of
  calls and the global or host function (`tests/reject/weak*.lisp`).
* The check is lexical: code after an `if` one of whose branches is a
  `strongly` counts as outside it.
* Not checked, the author's to keep: that an `:own` element is the running
  thread's, that a `:frozen` array is not stored into through `setf`, that
  guest memory is changed by compare-and-swap or in fields a compare-and-swap
  made the thread's own, and that a `strongly` body checks again under the
  lock what was read before it.

### Weak waits

ctil knows the description's waits (`defwait`, `src/core/wait.lisp`): each is
`:strong` (lowered as written: the clock read where the form is, the full
wait) or `:weak` (the HLE's: it may start before the work before it and end
late). In a body, the first `(wait-for (W) usec)` of a weak wait has its
clock read moved to the head of the body when the forms before it read no
clock, wait for nothing and call no host function but those
`lock-free-hosts` lists (W's clock excepted), going into the functions they
call, every branch taken: the wait then overlaps that work. Anything else
lowers as written (`tests/lower/wait.lisp`). How a wait spends its time
(the OS's sleep, a spin on the time-stamp counter with PAUSE or MWAITX, or a
sleep then a spin) is `wait-plan`'s choice, priced from the host's cost
model.

### Calls once for each page

`(define-paged fn arg bits)` (`src/core/host.lisp`) declares that FN keeps
the low BITS bits of its argument ARG (from 0) in its result, that the other
bits depend only on the other bits of that argument (its page), on FN's
other arguments and on memory, and that a call may be skipped when the same
call of the page was made and no memory changed since. An SMMU's
translation is such a function (`tmc-translate`, `src/dev/tegra/mc.lisp`).
A `dotimes` that stores nothing then computes FN once for each page:

- the loop stores nothing when it, and each function it calls, makes no
  `setq` of a global, no store into a slot or an element, no byte copy, and
  calls no host function but those `storeless-hosts` lists (the reads of
  memory, the presenter's upload buffer); the paged functions' own effects
  do not count (the declaration says that they may be skipped). The loop
  must also leave only by its end (no `return-from` or `go` out of it), and
  have no result form;
- such a loop opens FN's scope for its time (`%paged-scope`; a loop in a
  loop keeps the outer one's). A new scope starts a new generation;
- each call of FN (in the loop or in a function it calls) looks in a table
  of 1024 entries of its specialisation, by the page's low bits: an entry of
  this generation with the same page and the same other arguments gives the
  result, its page's bits and the argument's offset. Out of a scope, FN is
  called each time.

The table's size is fixed at 1024 entries until a case needs another size
(the maintainer chose this). Measured on the Switch's lle boot to frame
1900 (fbsd-srv, two runs each, the same picture): 132.8 and 133.1 s of user
time with the scope, 130.3 and 132.1 s without; no gain is measured on this
run, where the translation is a small part. The mechanism stays: the
description says what the hardware does (a translation for each fetch),
and ctil derives the cheap form.

ECL calls FN each time: the values are the same (`tests/lower/paged.lisp`;
`lower_paged_c` checks the C). The scope and the tables are each thread's
own (`__thread`): another thread, which may store, is not in the scope.

### Independent loops

```lisp
(dotimes (tile ntiles)
  (declare (independent))     ; no iteration reads what another writes; the body leaves only by its end
  (draw-tile tile))
```

`(declare (independent))` (`src/core/par.lisp`) is a fact of the algorithm, not a plan: the
tiles of a picture, the pixels of a row. The evaluator and ECL run the loop as the `DOTIMES`
it is. ctil's planner (`lw_independent`, `lower.c`) maps it onto the host:

| Plan | When | C |
|---|---|---|
| lanes | a leaf body: no loop, no call of a Lisp or host function (arithmetic, arrays, slots, floats) | one loop under `CTIL_LANES` (`ctilrt.h`): clang's `vectorize(assume_safety)`, GCC's `ivdep`. The C compiler vectorises it at the width of the build's `-march` (AVX2: 8 lanes of 32 bits, SSE2 and NEON: 4) |
| workers | the outermost other one | the body becomes a C function of (context, i), the context a struct of the outer variables the body names, copied by value; `CTIL_PAR_FOR` runs the iterations on the resolute's workers |
| serial | a non-leaf one lexically inside another | the ordinary loop |

* The loop variable is as wide as the count (as the prelude's `(%below n)`), so that ctil
  proves the indices and narrowings it can. A check that ctil cannot remove (an index, a
  narrowing: [Integers: exact, or trap](#integers-exact-or-trap)) keeps a lanes loop scalar;
  `-Rpass-missed=loop-vectorize` names it. Bound the values with their types (a per-worker
  row of 2^k elements indexed by `(+ (* 2^k (par-worker)) i)`), and the loop vectorises.
* `(par-worker)` is the number of the worker that runs the iteration, 0 to
  `+par-workers-max+` - 1 (32): the index of the state each worker keeps of its own. Two
  iterations on one worker run one after the other. It is 0 outside a loop.
* The unix resolute's pool (`host_par_for`, `unix.c`): `<PREFIX>_PAR_WORKERS` threads with the
  caller (default: the online CPUs, at most 32), made at the first loop; the iterations are
  taken one at a time from a shared counter, so a long one does not hold the others. One loop
  runs at a time; a loop met inside a worker runs there, serially. A resolute without a pool
  (dos) gets a C loop.
* Refused, with the form: a body that assigns an outer variable (a worker would change a copy;
  lanes would carry it), and a body that leaves the loop (`RETURN-FROM`, `GO`).
* `CTIL_INDEPENDENT=serial|workers|lanes` (default `all`) limits the plans: to measure a plan
  against the ordinary loop.

Tests: `lower_indep`, `lower_indep_c`, `reject_indepset`, `reject_indepexit`.

### The C prefix

Every name the generated C shares with the resolutes starts with
`<prefix>_` (`--prefix`; the CMake setting `XSPE_PREFIX`; default `kit`):
the helpers and types of `resolute/common/ctilrt.h` (`kit_u128`,
`kit_add128`, `kit_trap`), the host functions (`kit_host_mem_read32`) and the
entries (`(define-entry main "main" ...)` is `kit_main`). The generated file
starts with `#define CTIL_PREFIX kit` and `#define CTIL_ENV_PREFIX "KIT_"`;
the resolutes spell the shared names `CTIL_N(name)` and their environment
variables `CTIL_ENV("FS_ROOT")` (`KIT_FS_ROOT`). A resolute compiled on its
own takes the same `-DCTIL_PREFIX=... -DCTIL_ENV_PREFIX=...` (or the
defaults). Names private to the generated file (`f_core__wrap_3`, `g_...`,
`s_...`) are static or struct tags and carry no prefix.

### Resolutes

A resolute is a directory `tools/ctil/resolute/<name>/` with `<name>.h`,
which declares (or defines inline) every host function it provides as
`CTIL_N(host_<name>)` (a leading `host-` is dropped), and C files with the
rest. The generated C includes `ctilrt.h` and each selected resolute's
header. `unix` provides the console, the guest memory (4 GiB mapped at
start-up), the trap handler and `main`, which calls the entry `kit_main`,
plus, in their own sections, the host interfaces of the machines'
firmware and loaders (`src/sys/ps3/lv2`, `src/sys/ps3/loader`). Nothing
else in ctil or its resolutes knows a machine.

The resolutes, each described in the comment at the top of its header:

| Resolute | What it implements |
|---|---|
| `common` | `ctilrt.h`, the support code of every C file ctil generates; not selected by name |
| `unix` | the host interfaces on POSIX (FreeBSD, Linux): the console, guest memory, the trap handler, `main`, the media decoders and the host network |
| `win32` | the same interfaces on Windows |
| `dos` | the same interfaces on MS-DOS, under the loader `XSPE.COM` (`tools/dosload`), with guest memory as one window |
| `vulkan` | Vulkan commands as host interfaces, the presenter's device layer and the driver table |
| `nogpu` | the vulkan resolute's interfaces with no GPU: a binary that runs only with `--no-gpu` (`XSPE_WITH_VULKAN=OFF`) |
| `metal` | Metal 4 commands and the presenter's device layer |
| `dx12` | Direct3D 12 commands and the presenter's device layer |
| `sdl3` | SDL 3's audio out, its event queue drained for the input back end (hidsdl.c), the icon |
| `window` | the abstract window state (docs/window.md) and its back end, XSPE_WINDOW_HOST's: included by the platform resolutes, not given to `-R` |
| `screen` | a picture in memory shown on the platform: the output of a build whose GPU host has no window of its own |
| `voodoo` | a 3dfx Voodoo's functions (`src/isa/voodoo/host.lisp`) on a unix build; the dos resolute has its own |
| `adreno` | the system calls an Adreno's kernel driver takes (`src/isa/adreno/kmd.lisp`) |
| `hsa` | an AMD GPU through ROCm's HSA runtime (`src/isa/rdna/host.lisp`) |
| `d3dkmt` | shared Windows `gdi32.dll` `D3DKMT*` WDDM thunks, adapter queries, and escape transport (`src/hostisa/d3dkmt/wddm.lisp`) |
| `d3dkmt_nv` | NVIDIA Windows D3DKMT escapes and RM channels on top of `d3dkmt` (`src/hostisa/d3dkmt/nv.lisp`) |
| `pica` | a PICA200 through the 3DS's GSP (`src/isa/pica/host.lisp`); on unix every call answers that there is none |
