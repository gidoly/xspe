;;;; sem.lisp - evaluated semantic unit tests for Texas Instruments TMS9900.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tms9900)

(defparameter *fails* 0)

(defun chk (name got want)
  (when (/= got want)
    (setq *fails* (+ *fails* 1))
    (format t "FAIL ~A: got ~4,'0X want ~4,'0X~%" name got want)))

(defun load-bytes (addr bytes)
  (let ((a addr))
    (dolist (b bytes)
      (tms9900-write8 a b)
      (setq a (+ a 1)))))

(defun setup-cpu (wp pc prog)
  (dotimes (i #x2000) (mem-write 8 i 0))
  (dotimes (i 512) (setf (aref *tms9900-cru-bits* i) 0))
  (tms9900-write16 0 wp)
  (tms9900-write16 2 pc)
  (load-bytes pc prog)
  (let ((cpu (make-tms9900)))
    (tms9900-reset cpu)
    cpu))

(defun run-tests ()
  ;; 1. Workspace registers in RAM, ALU, byte ops, auto-increment, shifts
  (let* ((prog (tms9900-assemble
                 '((li 1 #x1234)
                   (li 2 #x0056)
                   (a 2 1)             ; R1 = 128Ah
                   (mov 1 (:sym #x0400))
                   (swpb 1)            ; R1 = 8A12h
                   (movb 1 (:sym #x0402)) ; high byte 8Ah -> [0402h] (odd parity = 1: 3 bits)
                   (li 3 #x0410)
                   (li 4 #x0003)
                   (li 5 #xA55A)
                   loop
                   (mov 5 (:inc 3))    ; *R3+ = A55Ah
                   (dec 4)
                   (jne loop)
                   ;; Shifts: SLA, SRL, SRA, SRC, plus R0 dynamic count
                   (li 6 #x8001)
                   (sra 6 2)           ; E000h
                   (li 7 #x1234)
                   (src 7 4)           ; 4123h
                   (li 0 #x0004)
                   (sla 7 0)           ; shift by R0=4 -> 1230h
                   (idle))
                 #x0100))
         (cpu (setup-cpu #x0200 #x0100 prog)))
    (tms9900-run cpu 64)
    (chk "wp" (tms9900-wp cpu) #x0200)
    (chk "ram-r1" (tms9900-read16 #x0202) #x8A12)
    (chk "sym-word" (tms9900-read16 #x0400) #x128A)
    (chk "sym-byte" (tms9900-read8 #x0402) #x8A)
    (chk "auto-inc-0" (tms9900-read16 #x0410) #xA55A)
    (chk "auto-inc-2" (tms9900-read16 #x0414) #xA55A)
    (chk "auto-inc-r3" (tms9900-reg-read cpu 3) #x0416)
    (chk "sra" (tms9900-reg-read cpu 6) #xE000)
    (chk "sla-r0" (tms9900-reg-read cpu 7) #x1230)
    (chk "exc1" (tms9900-exc cpu) 0))

  ;; 2. MPY and DIV (normal + overflow)
  (let* ((prog (tms9900-assemble
                 '((li 1 #x0123)
                   (li 2 #x0456)
                   (mpy 1 2)           ; R2:R3 = 0123h * 0456h = 0004EDC2h
                   (li 4 #x0100)
                   (div 4 2)           ; 0004EDC2h / 0100h -> R2=04EDh, R3=00C2h
                   ;; Overflow case: divisor <= high word
                   (li 5 #x0010)
                   (li 6 #x0000)
                   (li 7 #x0010)
                   (div 7 5)           ; OV=1, R5 unchanged
                   (stst 8)
                   (idle))
                 #x0100))
         (cpu (setup-cpu #x0200 #x0100 prog)))
    (tms9900-run cpu 32)
    (chk "div-q" (tms9900-reg-read cpu 2) #x04ED)
    (chk "div-r" (tms9900-reg-read cpu 3) #x00C2)
    (chk "div-ov" (if (/= (logand (tms9900-reg-read cpu 8) +st-ov+) 0) 1 0) 1)
    (chk "div-ov-r5" (tms9900-reg-read cpu 5) #x0010))

  ;; 3. BL, BLWP/RTWP, XOP, X (execute), and CRU SBO/SBZ/TB/LDCR/STCR
  (let* ((prog (tms9900-assemble
                 '((li 12 #x0020)      ; CRU base bit = 10h
                   (sbo 2)             ; bit 12h = 1
                   (tb 2)              ; EQ = 1
                   (jne fail)
                   (sbz 2)             ; bit 12h = 0
                   (tb 2)              ; EQ = 0
                   (jeq fail)
                   ;; Multi-bit CRU: LDCR 8 bits (A5h) then STCR back into R4 high byte
                   (li 3 #xA500)
                   (ldcr 3 8)
                   (clr 4)
                   (stcr 4 8)
                   ;; BLWP context switch to vec at 0180h (WP=0240h, PC=sub_blwp)
                   (li 1 #x1111)
                   (blwp (:sym #x0180))
                   ;; XOP 1 (vector at 0044h: WP=0280h, PC=sub_xop)
                   (xop (:sym #x0500) 1)
                   ;; X (execute instruction stored in R5: INC R1 = 0581h)
                   (li 5 #x0581)
                   (x 5)               ; R1 becomes 1112h
                   (idle)
                   fail
                   (li 1 #xDEAD)
                   (idle))
                 #x0100))
         (sub-blwp (tms9900-assemble
                     '((li 0 #xCAFE)
                       (mov 0 (:sym #x0420))
                       (rtwp))
                     #x0190))
         (sub-xop (tms9900-assemble
                    '((mov 11 (:sym #x0422)) ; R11 holds EA = 0500h
                      (stst 0)
                      (mov 0 (:sym #x0424))  ; X bit must be set
                      (rtwp))
                    #x01B0))
         (cpu (setup-cpu #x0200 #x0100 prog)))
    ;; Install BLWP vector at 0180h and XOP 1 vector at 0044h
    (tms9900-write16 #x0180 #x0240)
    (tms9900-write16 #x0182 #x0190)
    (tms9900-write16 #x0044 #x0280)
    (tms9900-write16 #x0046 #x01B0)
    (load-bytes #x0190 sub-blwp)
    (load-bytes #x01B0 sub-xop)
    (tms9900-run cpu 64)
    (chk "cru-stcr" (tms9900-reg-read cpu 4) #xA500)
    (chk "blwp-mark" (tms9900-read16 #x0420) #xCAFE)
    (chk "xop-ea" (tms9900-read16 #x0422) #x0500)
    (chk "xop-xbit" (if (/= (logand (tms9900-read16 #x0424) +st-x+) 0) 1 0) 1)
    (chk "x-inc" (tms9900-reg-read cpu 1) #x1112)
    (chk "wp-restored" (tms9900-wp cpu) #x0200))

  ;; 4. Priority Hardware Interrupt (Level 1 at vector 0004h)
  (let* ((prog (tms9900-assemble
                 '((limi 2)            ; enable levels 0..2
                   (idle)
                   (li 1 #x7777)
                   (idle))
                 #x0100))
         (isr (tms9900-assemble
                '((inc (:sym #x0430))
                  (rtwp))
                #x0140))
         (cpu (setup-cpu #x0200 #x0100 prog)))
    (tms9900-write16 #x0004 #x02C0)    ; IRQ1 WP
    (tms9900-write16 #x0006 #x0140)    ; IRQ1 PC
    (load-bytes #x0140 isr)
    (tms9900-run cpu 4)                ; runs LIMI 2 then IDLE
    (chk "idle-set" (tms9900-idle cpu) 1)
    (tms9900-irq cpu 1)
    (tms9900-step cpu)                 ; services IRQ1 -> wakes up
    (tms9900-run cpu 16)               ; runs ISR + RTWP + LI R1,7777h + IDLE
    (chk "irq-cnt" (tms9900-read16 #x0430) 1)
    (chk "after-irq" (tms9900-reg-read cpu 1) #x7777))

  ;; 5. core:definsn decoder sanity (IDLE=#x0340, RTWP=#x0380, illegal=#x0000)
  (chk "dec-idle" (if (>= (tms9900-decode #x0340) 0) 1 0) 1)
  (chk "dec-rtwp" (if (>= (tms9900-decode #x0380) 0) 1 0) 1)
  (chk "dec-diff" (if (/= (tms9900-decode #x0340) (tms9900-decode #x0380)) 1 0) 1)
  (chk "dec-ill" (if (= (tms9900-decode #x0000) -1) 1 0) 1)

  (format t "tms9900_sem: ~D failures~%" *fails*)
  (when (> *fails* 0) (error "tms9900_sem failed")))

(run-tests)
