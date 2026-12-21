;;;; hw_ipc_resets.lisp - Wii LLE Slice 20 tests: Hollywood HW_RESETS, SRNPROT/AIPPROT, and IPC IRQ doorbell.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live Wii titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))

(gc-reset)
(dol-boot)

;; 1. HW_RESETS (0D000194h): default FFFFFFFFh, RW retention, hw-reset restore
(let ((d (r32 #x0D000194)))
  (w32 #x0D000194 #x0000A55A)
  (let ((w (r32 #x0D000194)))
    (hw-reset)
    (format t "hw-resets: def ~8,'0X wr ~8,'0X rst ~8,'0X~%"
            d w (r32 #x0D000194))))

;; 2. HW_SRNPROT (0D000060h) and HW_AIPPROT (0D000070h): default, RW retention, hw-reset restore
(let ((s0 (r32 #x0D000060))
      (a0 (r32 #x0D000070)))
  (w32 #x0D000060 #x12345678)
  (w32 #x0D000070 #x00000001)
  (let ((s1 (r32 #x0D000060))
        (a1 (r32 #x0D000070)))
    (hw-reset)
    (format t "hw-prot: srn ~8,'0X/~8,'0X/~8,'0X aip ~8,'0X/~8,'0X/~8,'0X~%"
            s0 s1 (r32 #x0D000060)
            a0 a1 (r32 #x0D000070))))

;; 3. HW_IPC_PPCCTRL doorbell (IY2|X1) -> HW_PPCIRQFLAG (+hw-irq-ipc+) -> PI_INTCSR (+int-acr+) -> W1C clear
(w32 #x0C003000 #xFFFFFFFF)
(w32 #x0D000034 +hw-irq-ipc+)
(w32 #x10004000 0)                       ; invalid cmd -> +ipc-einval+, no device side effects
(w32 #x10004004 #xFFFFFFFF)
(w32 #x0D000000 #x10004000)
(w32 #x0D000004 #x20)                    ; enable IY2 (bit 5)
(let ((f0 (r32 #x0D000030))
      (p0 (r32 #x0C003000))
      (c0 (r32 #x0D000004)))
  (w32 #x0D000004 #x21)                  ; X1 | IY2
  (let ((f1 (r32 #x0D000030))
        (p1 (r32 #x0C003000))
        (c1 (r32 #x0D000004)))
    (w32 #x0D000004 #x26)                ; W1C clear Y2/Y1, keep IY2
    (w32 #x0D000030 +hw-irq-ipc+)        ; W1C clear HW_PPCIRQFLAG
    (format t "hw-ipc-irq: pre ~X/~X/~X fire ~X/~X/~X post ~X/~X/~X~%"
            c0 f0 p0 c1 f1 p1
            (r32 #x0D000004) (r32 #x0D000030) (r32 #x0C003000))))

(format t "hw-ipc-resets-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
