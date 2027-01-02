;;;; package.lisp - the SYS.WIIU package: tri-core Espresso, Latte MMIO, Cafe OS HLE and RPX/ELF loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.wiiu
  (:use :cl :core :lib :isa.ppc :os.cafe)
  (:export
    ;; machine state and clock (sched.lisp, loop.lisp)
    #:*core0* #:*core1* #:*core2* #:*core-id* #:cur-cpu
    #:*now* #:*insns* #:*frames* #:*cpi* #:*frame-limit* #:*insn-limit*
    #:*wiiu-stop* #:*exit-code* #:+cpu-hz+ #:+tb-ratio+ #:+frame-cycles+
    #:wiiu-select-core #:wiiu-clock-usec #:wiiu-reset #:wiiu-run
    ;; memory map (bus.lisp)
    #:+code-base+ #:+code-size+ #:+mem0-base+ #:+mem0-size+
    #:+mem1-base+ #:+mem1-size+ #:+mem2-base+ #:+mem2-size+
    #:wiiu-read8 #:wiiu-read16 #:wiiu-read32 #:wiiu-write8 #:wiiu-write16 #:wiiu-write32
    #:wiiu-peek32 #:*wiiu-unmapped*
    ;; Latte / Hollywood MMIO & display (latte.lisp)
    #:*tv-fb-addr* #:*tv-fb-w* #:*tv-fb-h* #:*tv-fb-stride* #:*tv-fb-fmt* #:*tv-enabled*
    #:*drc-fb-addr* #:*drc-fb-w* #:*drc-fb-h* #:*drc-enabled*
    #:*gx2-swap-count* #:*gx2-flip-count* #:*vbl-count* #:*vpad-hold*
    #:*vpad-lx* #:*vpad-ly* #:*vpad-rx* #:*vpad-ry*
    #:latte-read32 #:latte-write32 #:hollywood-read32 #:hollywood-write32
    ;; picture & GPU hooks (present.lisp, gpu.lisp)
    #:wiiu-size #:tv-pixel #:drc-pixel #:wiiu-dual-size #:wiiu-dual-pixel
    #:wiiu-frame-hash #:wiiu-show #:wiiu-gpu-reset #:wiiu-gpu-show #:wiiu-gpu-summary
    #:wiiu-frame #:*hash-every*
    ;; loader (wud.lisp, loader.lisp)
    #:*wiiu-entry* #:*wiiu-image-kind* #:*wiiu-imports-bound*
    #:*wiiu-sda-base* #:*wiiu-sda2-base* #:*wiiu-tramps*
    #:*wiiu-wud-active* #:*wiiu-wud-is-wux* #:*wiiu-wud-sector-size*
    #:*wiiu-wud-uncomp-size* #:*wiiu-wud-flags* #:*wiiu-wud-sector-count*
    #:*wiiu-wud-part-count* #:*wiiu-wud-gm-base* #:*wiiu-wud-si-base*
    #:*wiiu-wud-fst-entries* #:*wiiu-wud-have-common-key* #:*wiiu-wud-have-disc-key*
    #:*wiiu-wud-have-title-key*
    #:wiiu-wud-reset #:wiiu-wud-clear-keys #:wiiu-wud-unmount
    #:wiiu-wud-load-keys-text #:wiiu-wud-load-keys-file
    #:wiiu-wud-decrypt-title-key-from-tik
    #:wiiu-wud-mount-bytes #:wiiu-wud-mount-file
    #:wiiu-wud-read-logical #:wiiu-wud-find-file #:wiiu-wud-find-rpx
    #:wiiu-wud-file-size #:wiiu-wud-read-file #:wiiu-wud-load-rpx
    #:wiiu-load-bytes #:wiiu-load-file #:wiiu-boot))
