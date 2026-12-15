<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/input/sample` — Sample Input Device

Instructional template showing how to model a reusable HID, keyboard, mouse, or controller block under `src/dev/input/`.

## Modeling rules

- **Layout & package:** Declare `:dev.input.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Abstract HID input interface:** Read player slots, buttons, axes, and HID key usages through [src/lib/hid.lisp](../../../lib/hid.lisp) (`host-hid-sample`, `host-hid-axis`, `host-hid-key`, `defhid-pad`; see [docs/hid.md](../../../../docs/hid.md)).
- **Zero host input specifics:** Never reference SDL3, evdev, X11, RawInput, or `hostisa.*`. The build-time HID solver maps host backends onto the abstract state.
