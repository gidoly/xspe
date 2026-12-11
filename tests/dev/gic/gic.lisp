;;;; gic.lisp - tests of the GICv2 distributor and CPU interfaces (src/dev/gic), as Exosphère and a kernel drive them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No CPU: a GIC made, its registers reached with the accessing CPU and the
;;;; security of the access, its lines driven, its outputs read. The
;;;; sequences: [AMS] libexosphere gic_api.cpp (InitializeCommon,
;;;; InitializeCoreUnique: GICC_CTLR 1D9h, PMR 80h, BPR 7). The expected
;;;; values follow from [GICV2]'s rules as src/dev/gic/gic.lisp states them
;;;; (the priority views, IAR's special ids, EOImode), worked out here by
;;;; hand, not read back from the model.

(in-package :dev.gic)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)

(defun exo-init (g c)
  "Exosphère's InitializeCommon (on CPU 0) and InitializeCoreUnique for CPU C, secure"
  (dotimes (i 6) (gic-dist-write g c 0 (+ #x84 (* 4 i)) +all+ +all+))
  (loop for id from 32 below 224 by 4 do (gic-dist-write g c 0 (+ #x400 id) #x80808080 +all+))
  (gic-dist-write g c 0 0 1 +all+)
  (gic-dist-write g c 0 #x80 +all+ +all+)
  (loop for id from 0 below 32 by 4 do (gic-dist-write g c 0 (+ #x400 id) #x80808080 +all+))
  (gic-cpu-write g c 0 0 #x1D9 +all+)
  (gic-cpu-write g c 0 4 #x80 +all+)
  (gic-cpu-write g c 0 8 7 +all+))

(defun set-bit (g c ns base id)
  (gic-dist-write g c ns (+ base (* 4 (floor id 32))) (ash 1 (mod id 32)) +all+))

(defun byte-write (g c ns base id v)
  (gic-dist-write g c ns (+ base (logand id (lognot 3))) (ash v (* 8 (mod id 4))) (ash #xFF (* 8 (mod id 4)))))

(defun test-identification ()
  (let ((g (make-gic)))
    (gic-reset g)
    (check "TYPER: 224 ids, 4 CPUs, security extensions" (logand (gic-dist-read g 0 0 4) #x4FF) #x466)
    (check "ITARGETSR0-7 read the reading CPU" (gic-dist-read g 2 0 #x81C) #x04040404)))

(defun test-exosphere-fiq ()
  "Exosphère's secure monitor interrupt: SPI 64 group 0, priority 0, to CPU 0, level-sensitive"
  (let ((g (make-gic)))
    (gic-reset g)
    (exo-init g 0)
    (gic-dist-write g 0 0 (+ #x80 8) 0 +all+)             ; IGROUPR2: SPIs 64-95 to group 0
    (byte-write g 0 0 #x400 64 0)
    (byte-write g 0 0 #x800 64 1)
    (set-bit g 0 0 #x100 64)
    (check "no line: no FIQ" (list (gic-fiq g 0) (gic-irq g 0)) '(0 0))
    (gic-spi g 64 1)
    (check "line high: FIQ on CPU 0 (group 0, FIQEn), not IRQ, not CPU 1" (list (gic-fiq g 0) (gic-irq g 0) (gic-fiq g 1)) '(1 0 0))
    (check "HPPIR secure: 64" (gic-cpu-read g 0 0 #x18) 64)
    (check "IAR secure: 64" (gic-cpu-read g 0 0 #xC) 64)
    (check "taken: FIQ falls (active), RPR 0" (list (gic-fiq g 0) (gic-cpu-read g 0 0 #x14)) '(0 0))
    (check "IAR again: spurious" (gic-cpu-read g 0 0 #xC) 1023)
    (gic-cpu-write g 0 0 #x10 64 +all+)
    (check "EOI with the line still high: pending again, FIQ" (gic-fiq g 0) 1)
    (gic-cpu-read g 0 0 #xC)
    (gic-spi g 64 0)
    (gic-cpu-write g 0 0 #x10 64 +all+)
    (check "EOI with the line low: nothing, RPR idle FFh" (list (gic-fiq g 0) (gic-cpu-read g 0 0 #x14)) '(0 #xFF))))

(defun test-nonsecure ()
  "a kernel's group 1 interrupt seen non-secure, beside a group 0 one it must not see"
  (let ((g (make-gic)))
    (gic-reset g)
    (exo-init g 0)                                         ; every interrupt group 1, PMR 80h, group 0 on
    (gic-dist-write g 0 0 (+ #x80 8) (logxor +all+ (ash 1 1)) +all+) ; SPI 65 to group 0
    (gic-dist-write g 0 1 0 1 +all+)
    (check "GICD_CTLR: non-secure view bit 0 is the group 1 enable; secure sees both"
           (list (gic-dist-read g 0 1 0) (gic-dist-read g 0 0 0)) '(1 3))
    (gic-cpu-write g 0 1 4 #xF0 +all+)
    (check "PMR non-secure F0h: kept as F8h, read as F0h" (list (gic-cpu-read g 0 0 4) (gic-cpu-read g 0 1 4)) '(#xF8 #xF0))
    (byte-write g 0 1 #x400 64 #xA0)
    (check "a group 1 priority A0h written non-secure: D0h, read A0h"
           (list (ldb (byte 8 0) (gic-dist-read g 0 0 #x440)) (ldb (byte 8 0) (gic-dist-read g 0 1 #x440))) '(#xD0 #xA0))
    (byte-write g 0 1 #x400 65 #x10)
    (check "a group 0 priority: non-secure writes ignored, reads 0"
           (list (ldb (byte 8 8) (gic-dist-read g 0 0 #x440)) (ldb (byte 8 8) (gic-dist-read g 0 1 #x440))) '(#x80 0))
    (byte-write g 0 1 #x800 64 1)
    (set-bit g 0 1 #x100 64)
    (set-bit g 0 1 #x100 65)
    (check "ISENABLER2: the non-secure write enabled only group 1's 64"
           (list (gic-dist-read g 0 0 #x108) (gic-dist-read g 0 1 #x108)) '(1 1))
    (check "IGROUPR reads 0 non-secure" (gic-dist-read g 0 1 #x88) 0)
    (gic-cpu-write g 0 1 0 1 +all+)
    (check "GICC_CTLR non-secure bit 0 sets the secure EnableGrp1 (bit 1)" (logand (gic-cpu-read g 0 0 0) 3) 3)
    (gic-spi g 64 1)
    (check "group 1 at D0h under PMR F8h: IRQ" (list (gic-irq g 0) (gic-fiq g 0)) '(1 0))
    (check "IAR secure without AckCtl: 1022" (gic-cpu-read g 0 0 #xC) 1022)
    (check "IAR non-secure: 64" (gic-cpu-read g 0 1 #xC) 64)
    (check "taken: IRQ falls" (gic-irq g 0) 0)))

(defun test-sgi ()
  (let ((g (make-gic)))
    (gic-reset g)
    (dotimes (c 4) (exo-init g c))
    (gic-dist-write g 2 0 #x80 0 +all+)                    ; CPU 2's SGIs and PPIs group 0
    (gic-dist-write g 2 0 #x100 +all+ +all+)
    (gic-cpu-write g 2 0 4 #xF8 +all+)                     ; under the mask: 80h < F8h
    (gic-dist-write g 1 0 #xF00 (logior (ash 4 16) 5) +all+)
    (check "SGI 5 from CPU 1 to the list {2}: FIQ on CPU 2 only" (list (gic-fiq g 2) (gic-fiq g 1) (gic-irq g 2)) '(1 0 0))
    (check "SPENDSGIR1 at CPU 2: SGI 5's sources {1}" (ldb (byte 8 8) (gic-dist-read g 2 0 #xF24)) 2)
    (check "IAR: 5 with source CPU 1 at 12:10" (gic-cpu-read g 2 0 #xC) #x405)
    (gic-dist-write g 1 0 #xF00 (logior (ash 4 16) 5 (ash 1 15)) +all+)
    (check "NSATT 1 to a group 0 SGI: not sent" (ldb (byte 8 8) (gic-dist-read g 2 0 #xF24)) 0)
    (gic-dist-write g 3 0 #xF00 (logior (ash 2 24) 6) +all+)
    (check "NSATT 0 to a group 1 SGI: not sent" (ldb (byte 8 16) (gic-dist-read g 3 0 #xF24)) 0)
    (gic-dist-write g 3 0 #xF00 (logior (ash 2 24) (ash 1 15) 6) +all+)
    (check "filter self, NSATT 1: SGI 6 at CPU 3 (group 1 there)" (ldb (byte 8 16) (gic-dist-read g 3 0 #xF24)) #x08)))

(defun test-edge-and-preemption ()
  (let ((g (make-gic)))
    (gic-reset g)
    (gic-dist-write g 0 0 0 1 +all+)
    (gic-cpu-write g 0 0 0 #x9 +all+)                      ; EnableGrp0, FIQEn
    (gic-cpu-write g 0 0 4 #xF8 +all+)
    (gic-cpu-write g 0 0 8 0 +all+)
    (check "BPR at least 2" (gic-cpu-read g 0 0 8) 2)
    (dolist (id '(40 41 42)) (byte-write g 0 0 #x800 id 1) (set-bit g 0 0 #x100 id))
    (byte-write g 0 0 #x400 40 #x40)
    (byte-write g 0 0 #x400 41 #x20)
    (byte-write g 0 0 #x400 42 #x48)
    (gic-dist-write g 0 0 #xC08 (ash 2 (* 2 (- 40 32))) +all+)   ; SPI 40 edge-triggered
    (gic-spi g 40 1) (gic-spi g 40 0)
    (check "an edge latched: pending with the line low" (logand (gic-dist-read g 0 0 #x204) (ash 1 8)) (ash 1 8))
    (check "IAR: 40" (gic-cpu-read g 0 0 #xC) 40)
    (check "acknowledged: no longer pending" (logand (gic-dist-read g 0 0 #x204) (ash 1 8)) 0)
    (gic-spi g 42 1)
    (check "48h does not preempt 40h (group priorities F8h-masked: 48h > 40h)" (gic-fiq g 0) 0)
    (gic-spi g 41 1)
    (check "20h preempts 40h" (list (gic-fiq g 0) (gic-cpu-read g 0 0 #xC)) '(1 41))
    (gic-cpu-write g 0 0 #x10 41 +all+)
    (gic-spi g 41 0)
    (check "after 41's EOI the running priority is 40h again: 42 still waits" (list (gic-fiq g 0) (gic-cpu-read g 0 0 #x14)) '(0 #x40))
    (gic-cpu-write g 0 0 0 (logior #x9 (ash 1 9)) +all+)  ; EOImodeS
    (gic-cpu-write g 0 0 #x10 40 +all+)
    (check "EOI in EOImode: priority dropped, 40 still active" (logand (gic-dist-read g 0 0 #x304) (ash 1 8)) (ash 1 8))
    (check "42 now signalled" (gic-fiq g 0) 1)
    (gic-cpu-write g 0 0 #x1000 40 +all+)
    (check "DIR deactivates 40" (logand (gic-dist-read g 0 0 #x304) (ash 1 8)) 0)
    (gic-cpu-write g 0 0 4 #x48 +all+)
    (check "PMR 48h masks 42 (48h is not under it)" (gic-fiq g 0) 0)))

(test-identification)
(test-exosphere-fiq)
(test-nonsecure)
(test-sgi)
(test-edge-and-preemption)
(format t "dev_gic: all passed~%")
