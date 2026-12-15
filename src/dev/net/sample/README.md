<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/net/sample` — Sample Network Device

Instructional template showing how to model a reusable NIC, wireless, or Bluetooth controller under `src/dev/net/`.

## Modeling rules

- **Layout & package:** Declare `:dev.net.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Abstract network state:** Derive from `:dev` ([src/dev/dev/dev.lisp](../../dev/dev.lisp)) and route packet/socket traffic through [src/lib/net.lisp](../../../lib/net.lisp) (`net-open`, `net-send`, `net-recv`, `net-close`; see [docs/vnet.md](../../../../docs/vnet.md)) instead of calling host socket APIs.
- **No `machine.cmake` or host specifics:** Network mode selection (`--net off|loop|lan|host`) belongs to `src/run/`.
