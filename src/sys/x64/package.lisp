;;;; package.lisp - the SYS.X64 package: an x86-64 guest run by the interpreter, as machines share it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine whose CPU is x86-64 and whose system is HLE (the Xbox Series
;;;; X|S, src/sys/xsx, and Windows, src/sys/win32) runs its guest with this area: one x86 state, the
;;;; run loop, the HLE thunks' range, calls into guest code in the
;;;; machine's calling convention, the PE32+ loader (pe.lisp). The machine's build-time parameters
;;;; (XSPE_X64_PARAMS, its params.lisp) come right after this file: the
;;;; thunks' range and the guest's ABI. The Orbis family (src/os/orbis)
;;;; has the same pieces of its own still (src/sys/x64/README.md: the
;;;; plan to move it here).

(defpackage :sys.x64
  (:use :cl :core :lib :isa.x86)
  (:export
    ;; the machine's parameters (params.lisp)
    #:+thunk-base+ #:+thunk-size+ #:*x64-abi* #:*api-sets* #:+image-base+ #:+image-end+ #:+kdata-base+ #:+stage-limit+
    #:+max-modules+ #:+hle-max+
    ;; the CPU (cpu.lisp)
    #:*cpu* #:*cpu-insns* #:*cpu-stopped* #:*exit-code* #:*cpu-nested* #:*cpu-rip-set* #:gpr #:xmm
    #:cpu-push #:cpu-pop #:cpu-run #:cpu-clear #:guest-call #:say-trail #:say-stop #:thunk-call #:cpu-fault
    #:+cpu-go+ #:+cpu-returned+ #:+cpu-stop+ #:+return-thunk+ #:x64-arg-reg #:x64-reg-of-place #:+x64-home+
    #:+exit-thunk+
    ;; the PE32+ loader (pe.lisp)
    #:*hle-todo-calls* #:*hle-unknown-calls* #:*link-hle* #:*link-module* #:*link-unknown* #:*mod-base*
    #:*mod-count* #:*mod-entry* #:*mod-exc* #:*mod-exc-size* #:*mod-flags* #:*mod-key* #:*mod-name*
    #:*mod-namelen* #:*mod-next* #:*mod-opt* #:*mod-size* #:*mod-tls-callbacks* #:*mod-tls-end*
    #:*mod-tls-index* #:*mod-tls-start* #:*mod-tls-zero* #:*tls-count* #:*unk-calls* #:*unk-count* #:*unk-dll*
    #:*unk-key* #:*unk-name* #:*unk-ordinal* #:+dir-delay+ #:+dir-exception+ #:+dir-export+ #:+dir-import+
    #:+dir-reloc+ #:+dir-tls+ #:+fnv-basis+ #:+fnv-prime+ #:+pe-opt-dirs+ #:+unk-max+ #:align-up #:bind-import
    #:bind-table #:bytes-same-p #:coff-header #:dir-rva #:dir-size #:dll-hash #:dll-key-of #:do-imports #:export-find
    #:fnv-of #:fnv-step #:hle-boot #:hle-call #:hle-dll-p #:hle-name #:hle-resolve #:hle-bound #:export-forward #:hle-loaded #:hle-slice #:*link-api-sets* #:*link-api-sets-lacking* #:import-key-of #:load-deps
    #:lower-byte #:lower-prefix-p #:module-of-key #:name-hash #:opt-dir #:ordinal-hash #:ordinal-key-of
    #:pe-check #:pe-delay #:pe-export #:pe-import #:pe-keep #:pe-link #:pe-load #:pe-map #:pe-name
    #:pe-relocate #:pe-reset #:pe-section #:pe-tls #:pe64-opt #:unknown-thunk
    #:unknown-call #:tls-block #:module-attach #:*tls-next*))
