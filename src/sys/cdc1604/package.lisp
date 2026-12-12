;;;; package.lisp - the SYS.CDC1604 package: CDC 1604 core storage, 6 buffered channels, console typewriter & paper tape.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.cdc1604
  (:use :cl :core :lib :isa.cdc48)
  (:export
    ;; CPU, storage and run state (io.lisp, loop.lisp)
    #:*cpu* #:*insns* #:*slices* #:*loaded* #:*insn-limit* #:*slice-limit* #:*c1604-stop*
    #:c1604-word #:c1604-set-word #:c1604-power-on #:c1604-step #:c1604-run
    ;; equipment, channels and console/paper-tape buffers (io.lisp)
    #:*selected-equip* #:*tty-host-echo* #:*tty-out* #:*tty-out-len*
    #:*pt-in-buf* #:*pt-in-pos* #:*pt-in-len* #:*pt-out-buf* #:*pt-out-len*
    #:*chan-active* #:*chan-done* #:*chan-int-mask*
    #:c1604-bcd-to-ascii #:c1604-tty-reset #:c1604-pt-load-bytes #:c1604-tick-channels
    ;; loader (loader.lisp)
    #:c1604-load-octal-bytes))
