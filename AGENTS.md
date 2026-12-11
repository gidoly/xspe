<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Agents

Read [CLAUDE.md](CLAUDE.md) before you start work in this repository. All project rules, machine design limits,
build steps, test rules and pull request conventions live in `CLAUDE.md` and in `.claude/skills/`.

When you port `nx` and `ounce` behavior from older commits of ScarletNX (`xspe-port-scarletnx`), follow the
batch rule in `CLAUDE.md`:

- Mark each ported part `UNVERIFIED` until a run tests it.
- Port related items in large batches, then run the build and tests once per batch.
- Keep host GPU and CPU details in `src/present/`, `src/isel/` and `src/hostisa/`, not in `src/sys/`.
