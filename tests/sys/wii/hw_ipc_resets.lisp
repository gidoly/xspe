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

;; 4. IOS IPC 3-word reply header (+0=8, +4=res, +8=orig-cmd), HW_PPCIRQFLAG W1C re-assert while Y1&IY1 set,
;;    and PI_INTSR W1C preserving +int-acr+ while HW_PPCIRQFLAG & HW_PPCIRQMASK /= 0
(let ((path "/dev/es"))
  (dotimes (i (length path))
    (gc-write8 (+ #x10004100 i) (char-code (char path i))))
  (gc-write8 (+ #x10004100 (length path)) 0))
(w32 #x10004000 1)                         ; cmd = IOS_OPEN
(w32 #x10004004 #xFFFFFFFF)
(w32 #x10004008 0)
(w32 #x1000400C #x10004100)
(w32 #x10004010 0)
(w32 #x0D000000 #x10004000)
(w32 #x0D000004 #x11)                      ; X1 | IY1
(let ((r0 (r32 #x10004000))
      (r4 (r32 #x10004004))
      (r8 (r32 #x10004008)))
  ;; W1C HW_PPCIRQFLAG while Y1 & IY1 are still set must re-assert +hw-irq-ipc+
  (w32 #x0D000030 +hw-irq-ipc+)
  (let ((f-hold (r32 #x0D000030))
        (a-hold (ldb (byte 1 14) (r32 #x0C003000))))
    ;; W1C PI_INTSR while HW_PPCIRQFLAG & HW_PPCIRQMASK /= 0 must preserve +int-acr+
    (w32 #x0C003000 #xFFFFFFFF)
    (let ((a-pi (ldb (byte 1 14) (r32 #x0C003000))))
      ;; Ack Y1/Y2, then clear HW_PPCIRQFLAG -> both +hw-irq-ipc+ and +int-acr+ drop
      (w32 #x0D000004 #x16)
      (w32 #x0D000030 +hw-irq-ipc+)
      (let ((f-clr (r32 #x0D000030))
            (a-clr (ldb (byte 1 14) (r32 #x0C003000))))
        ;; Close fd and verify 3-word reply (+0=8, +4=0, +8=2)
        (w32 #x10004000 2)                 ; cmd = IOS_CLOSE
        (w32 #x10004004 #xFFFFFFFF)
        (w32 #x10004008 r4)
        (w32 #x0D000000 #x10004000)
        (w32 #x0D000004 #x11)
        (let ((c0 (r32 #x10004000))
              (c4 (r32 #x10004004))
              (c8 (r32 #x10004008)))
          (w32 #x0D000004 #x16)
          (w32 #x0D000030 +hw-irq-ipc+)
          (format t "hw-ipc-reply: open=~D/~D/~D hold=~8,'0X/~D pi=~D clr=~8,'0X/~D close=~D/~D/~D~%"
                  r0 r4 r8 f-hold a-hold a-pi f-clr a-clr c0 c4 c8))))))

(format t "hw-ipc-resets-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
