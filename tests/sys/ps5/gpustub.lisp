;; the OS.ORBIS and SYS.PS5 packages without the Orbis loader, CPU and HLE: what the Orbis display
;; (src/os/orbis/display.lisp, loaded next) and the PS5's display and GPU files (src/sys/ps5/display.lisp,
;; gpu.lisp) take from them, for tests that drive the GPU directly (as tests/sys/ps4/stub.lisp for the PS4).

(defpackage :os.orbis
  (:use :cl :core :lib)
  (:export
    #:+kdata-base+ #:*cpu-insns*
    #:display-register #:display-flip #:display-show #:display-tick #:display-queue-flip #:display-vblank-due
    #:+display-labels+ #:+display-buffers+ #:+dsp-refresh-insns+ #:*dsp-flips* #:*dsp-shown* #:*dsp-current*
    #:*dsp-vblanks* #:*dsp-flip-arg* #:*dsp-next-vblank* #:*dsp-q-count* #:*dsp-rate* #:*dsp-address*
    #:*dsp-format* #:*dsp-tiling* #:*dsp-width* #:*dsp-height* #:*dsp-pitch*))

(in-package :os.orbis)

(defconstant +kdata-base+ #x10400000)
(declaim (type u64 *cpu-insns*))
(defparameter *cpu-insns* 0)

(defpackage :sys.ps5
  (:use :cl :core :lib :os.orbis :isa.pm4)
  (:export #:gpu-submit #:gpu-take-irq #:*gpu-submits* #:*gpu-flips*
           #:*gpu-draws* #:*gpu-skips* #:*gpu-dispatches* #:*gpu-dispatch-skips*
           #:*gpu-last-vs-bytes* #:*gpu-last-fs-bytes* #:*gpu-last-cs-bytes*))
