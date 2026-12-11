<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/horizon/ipc: Horizon's IPC

Package `SYS.HORIZON.IPC`, inside the kernel's area
(src/sys/horizon/kernel/files.cmake loads it before the SVC dispatch). A
request in a client's message buffer is parsed as the kernel parses its
HIPC part and as the system's service framework (sf) parses its CMIF part.
The object that its session or domain names serves it, and the reply goes
over the request. The behaviour is ScarletNX's (`src/nx/hle/kernel/ipc.c`,
[SCARLETNX]); the wire format is
Switchbrew's "IPC Marshalling" ([SWITCHBREW]).

| File | What |
|---|---|
| `package.lisp` | `SYS.HORIZON.IPC` |
| `object.lisp` | the results of sf; service objects, domains, sessions on the kernel's handle table (kind `handle-session`), freed when their handle closes; a number for each object that its service keeps (`*obj-data*`); the names of the services that sm has no service for (`ipc-not-served-record`: the first 8, and a count of the asks for others past them; the run's summary lists them: `not-served-say`), and the hooks `services-reset` and `obj-freed` that the service area defines again |
| `hipc.lisp` | the request's state; the HIPC headers and descriptors with the kernel's refusals; the reply written over the request |
| `cmif.lisp` | the CMIF headers and domain messages with sf's refusals; the control requests; the request served (`ipc-request`) |
| `iface.lisp` | the declarations' macros (`defipc-interface`, `defipc-type`, `defipc-command`, "Declarations" below) and the functions they make of the command bodies |
| `ifaces.lisp` | the interfaces that the services answer (`defipc-interface`, in the order that numbers them) and the types of their commands (`defipc-type`); first taken from ScarletNX's `.swipc` files ([SCARLETNX]) |
| `dispatch.lisp` | each interface's dispatch and the services by name, made from the table and the bodies of the service area (src/sys/horizon/service, loaded before it); the SVCs ConnectToNamedPort and SendSyncRequest |

The table is made at transpile time from the declarations. Each command has its counts,
its raw sizes and each argument's place, as the SDK's service framework
lays them out. A command that has no body is answered as a
stub (success, its outputs 0); one that is not a `:stub` is also counted
(`*ipc-todo*`) and said once. A command that no interface declares gets
the interface's fallback: `stub_ok` (success, the message zeroed, counted
in `*ipc-unknown*`, said once). A service that the kit does not have gets
a stand-in from sm, which answers each command as `stub_ok` does.

## Declarations

The interfaces and commands are declared in Lisp too, as top-level forms that
an outside tool can collect without Lisp (`tools/ipclist/ipclist.py`; the
test `horizon_ipclist` compares what it collects with ctil's table). Each
form's identifying data are literal atoms right after its name, then a
keyword plist; no part of a declaration is computed:

```lisp
(defipc-interface "NAME" :services ("svc:" ...) :fallback "stub_ok" :prefix "p")
(defipc-alias "svc:" "NAME")                       ; another service name of NAME
(defipc-type "NAME" TYPE)                          ; TYPE or (struct (FIELD TYPE) ...)
(defipc-command "INTERFACE" ID "Name"
  :args ((VAR TYPE) ...)                           ; the raw inputs, in order; a pid or aruid among them
  :buffers ((VAR ATTR [ELEMENT [FIXED-SIZE]]) ...) ; ATTR: nn::sf::cmif BufferAttribute
  :handles ((VAR copy) ...)  :objects ((VAR "INTERFACE") ...)
  :outs ((VAR TYPE) ...)
  :out-handles ((VAR copy|move) ...)  :out-objects ((VAR "INTERFACE") ...)
  [:stub t] [:unsorted t] [:unserved t] [:nosig t]
  [:firmware "..."] [:layout "..."] [:note "..."]  ; facts, not read by the kit
  BODY...)
```

A TYPE is `u8` to `u64`, `i8` to `i64` (`s8` to `s64`), `b8`, `bool`,
`f32`, `f64`, `pid`, `aruid`, `(bytes N [ALIGN])`, `(array TYPE N)` or a
`defipc-type`'s name. `defipc-command` lays the command out as
ScarletNX's tools/swipc does for a `.swipc` file (iface.lisp) and adds it to
its interface; one with a body defines its function, PREFIX-LISP-NAME, the
prefix its interface's `:prefix`. A
command with no body is a `:stub` (success, zeros), or `:unserved`: a
declaration that no service has chosen an answer for (dispatch.lisp: the
request checked, success, zeros, a stand-in object or an event for each
object or handle out, counted and said once; in an interface whose fallback
is a function of its service, that function). `:nosig` (with `:unserved`):
the arguments are not known: no check, success, no data; it cannot have a
body. src/sys/horizon/service/stubs holds the
declarations imported from [ALLIPC] and [SWGHIDRA], which are not tracked.

Limits: 128 service objects, 64 sessions, 64 domains of 128 objects (UNVERIFIED).

Not done yet: the binary's use of the kernel.
One difference from the console, as in ScarletNX: sf closes the session
when it refuses a request's headers; the kit answers the result and keeps
the session.

Tests (tests/sys/horizon): `horizon_ipc` writes CMIF and TIPC messages
into guest memory and prints the replies of sm, set and set:sys, the
kernel's refusals and sf's, the control requests and a domain.
`horizon_ipc_run` runs `ipc.s` (an NRO that `mkfix.cmake` makes, no game
content): its main thread opens sm through svcConnectToNamedPort and sends
requests to sm and set with svcSendSyncRequest. Both have golden files.
