<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/timer/sample` — Sample Timer Device

Instructional template showing how to model a reusable timer, counter, or RTC under `src/dev/timer/`.

## Modeling rules

- **Layout & package:** Declare `:dev.timer.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Deterministic virtual time:** Derive from `:dev` ([src/dev/dev/dev.lisp](../../dev/dev.lisp)) and advance counters solely from virtual guest cycles/ticks (`sample-timer-tick`), never reading host clocks or calling OS sleep functions.
- **No `machine.cmake` or host specifics:** Scheduling and pacing belong in `src/lib/sched.lisp` and `src/run/`.
