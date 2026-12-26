;;;; package.lisp - the SYS.VITA package: the PlayStation Vita machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The PS Vita (src/sys/vita/README.md): its memory map (params.lisp), the
;;;; NID table of its system's functions (nidtab.lisp, generated at build
;;;; time), the loader of its SELF and SCE ELF modules (loader/), the CPU's
;;;; run loop with the hooks the HLE fills (cpu.lisp), the display
;;;; (display.lisp). The HLE (hle/, an area of its own) is in this package
;;;; too, as the Orbis HLE is in OS.ORBIS; nothing outside hle/ depends on it.

(defpackage :sys.vita
  (:use :cl :core :lib :isa.a32 :isa.gxm)
  (:export
    ;; the memory map and the clock (params.lisp)
    #:+thunk-base+ #:+kdata-base+ #:+module-base+ #:+eboot-base+ #:+user-base+ #:+user-end+ #:+cdram-base+
    #:+cdram-end+ #:+cpu-hz+ #:+insns-per-usec+
    ;; the NID table (nidtab.lisp, nidname.lisp)
    #:vnid-say-name #:vnid-known-p
    ;; the loader (loader/)
    #:vita-load-game #:vnet-reset #:vpk-p #:vpk-install #:*game-fs* #:image-top #:*mod-count* #:*exp-count* #:*imp-count* #:*link-lle* #:*link-hle* #:*link-unknown*
    #:*var-lle* #:*var-hle* #:*var-unknown* #:*load-hash*
    ;; the CPU (cpu.lisp)
    #:*cpu* #:*cpu-insns* #:*cpu-stopped* #:*cpu-faulted* #:*exit-code* #:cpu-run #:vita-start #:+cpu-go+ #:+cpu-stop+
    #:say-trail #:hle-tick #:hle-say-summary #:*hle-todo-calls* #:*hle-unknown-calls*
    ;; the display (display.lisp)
    ;; the GPU (gpu.lisp)
    #:gpu-tick #:gpu-say-status #:*gpu-done-at* #:*gpu-fences-written*
    #:vita-gxm-thread-start #:vita-gxm-sync #:vita-gxm-reset-state #:*vita-gxm-apart* #:*vita-gxm-thread*
    #:display-tick #:*dsp-vblanks* #:*dsp-flips* #:*dsp-shown* #:*dsp-next-vblank* #:*dsp-hash*))
