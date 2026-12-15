<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/usb/sample` — Sample USB Host Controller

Instructional template showing how to model a reusable USB host controller under `src/dev/usb/`.

## Modeling rules

- **Layout & package:** Declare `:dev.usb.sample` in `package.lisp` and list files in `files.cmake` ([src/dev/README.md](../../README.md)).
- **Shared USB core:** Derive from `:dev` ([src/dev/dev/dev.lisp](../../dev/dev.lisp)), and for real OHCI/EHCI/xHCI controllers inherit `:dev.usb.core` ([src/dev/usb/core/package.lisp](../core/package.lisp)) for standard USB descriptors, SETUP packet fields, and DMA/port helpers.
- **No `machine.cmake` or host specifics:** Never call libusb or host USB stack APIs from `src/dev/`.
