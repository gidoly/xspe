;;;; sem.lisp - evaluated semantic unit tests for Signetics 2650.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.s2650)

(defparameter *fails* 0)
(defparameter *io-last-port* 0)
(defparameter *io-last-val* 0)
(defparameter *flag-pin* 0)
(defparameter *sense-pin* 0)

(defun s2650-io-read8 (port)
  (declare (type u32 port))
  (logand (+ port #x40) #xFF))

(defun s2650-io-write8 (port v)
  (declare (type u32 port) (type u8 v))
  (setq *io-last-port* port *io-last-val* v)
  nil)

(defun s2650-sense-read () *sense-pin*)
(defun s2650-flag-write (bit) (declare (type u8 bit)) (setq *flag-pin* bit) nil)

(defun chk (name got want)
  (when (/= got want)
    (setq *fails* (+ *fails* 1))
    (format t "FAIL ~A: got ~4,'0X want ~4,'0X~%" name got want)))

(defun load-bytes (addr bytes)
  (let ((a addr))
    (dolist (b bytes)
      (s2650-write8 a b)
      (setq a (+ a 1)))))

(defun setup-cpu (prog &optional (origin 0))
  (dotimes (i #x4000) (mem-write 8 i 0))
  (load-bytes origin prog)
  (let ((cpu (make-s2650)))
    (s2650-reset cpu)
    (setf (s2650-pc cpu) origin)
    cpu))

(defun run-tests ()
  ;; 1. Banked registers (RS), ALU, WC carry, DAR, signed vs unsigned COM, rotates
  (let* ((prog (s2650-assemble
                 '((lodi 1 #x11)
                   (ppsl #x10)         ; RS=1 (bank 1)
                   (lodi 1 #x22)
                   (cpsl #x10)         ; RS=0 (bank 0)
                   ;; Bank 0 R1 is still 11h; add 25h in BCD: 19h + 28h -> 41h + 66h = A7h?
                   ;; Test 2650 DAR: 2650 BCD addition adds 66h first, then DAR subtracts 60h/06h
                   (lodi 0 #x19)
                   (addi 0 #x66)       ; 7Fh
                   (addi 0 #x28)       ; A7h, C=0, IDC=1 -> DAR adds A0h = 47h!
                   (dar 0)
                   (stra 0 #x0200)
                   ;; With-carry (WC) 16-bit add: 00FF + 0002 = 0101
                   (cpsl #x09)         ; WC=0, C=0
                   (lodi 2 #xFF)
                   (addi 2 #x02)       ; R2 = 01h, C=1
                   (ppsl #x08)         ; WC=1
                   (lodi 3 #x00)
                   (addi 3 #x00)       ; R3 = 00h + 00h + C(1) = 01h
                   (cpsl #x08)
                   ;; Rotate left (8-bit, WC=0) & right (9-bit, WC=1)
                   (lodi 0 #x85)
                   (rrl 0)             ; 0Bh, C=1
                   (stra 0 #x0201)
                   (ppsl #x08)         ; WC=1, C=1
                   (rrr 0)             ; 85h, C=1
                   (stra 0 #x0202)
                   ;; COM signed vs unsigned: 80h vs 01h
                   (cpsl #x02)         ; COM=0 (signed): 80h (-128) < 01h -> CC=2
                   (lodi 0 #x80)
                   (comi 0 #x01)
                   (spsl)
                   (stra 0 #x0203)
                   (ppsl #x02)         ; COM=1 (unsigned): 80h > 01h -> CC=1
                   (lodi 0 #x80)
                   (comi 0 #x01)
                   (spsl)
                   (stra 0 #x0204)
                   (halt))
                 0))
         (cpu (setup-cpu prog 0)))
    (s2650-run cpu 64)
    (chk "bank0-r1" (s2650-reg-read cpu 1) #x11)
    (chk "bcd-dar" (s2650-read8 #x0200) #x47)
    (chk "wc-lo" (s2650-reg-read cpu 2) #x01)
    (chk "wc-hi" (s2650-reg-read cpu 3) #x01)
    (chk "rrl8" (s2650-read8 #x0201) #x0B)
    (chk "rrr9" (s2650-read8 #x0202) #x85)
    (chk "com-sgn" (ash (s2650-read8 #x0203) -6) 2)
    (chk "com-uns" (ash (s2650-read8 #x0204) -6) 1)
    (chk "exc1" (s2650-exc cpu) 0))

  ;; 2. Auto-increment indexed absolute, BDRR loop, BSTR/RETC, BXA, I/O & IRQ
  (let* ((prog (s2650-assemble
                 '(;; Fill 4 bytes at 0301h..0304h via STRA,1 auto-inc (idx=1)
                   (lodi 1 #x00)
                   (lodi 2 #x04)
                   (lodi 0 #x5A)
                   fill
                   (stra 1 #x0300 1)   ; R1++, [0300h + R1] = R0 (5Ah)
                   (bdrr 2 fill)
                   ;; Call subroutine via BSTR,3 (unconditional)
                   (bstr 3 sub1)
                   ;; Extended I/O & Flag/Sense
                   (lodi 0 #x33)
                   (wrte 0 #x05)
                   (rede 3 #x05)       ; returns 05h + 40h = 45h
                   (ppsu #x40)         ; F=1
                   ;; Enable interrupts (clear II) and wait in HALT
                   (cpsu #x20)
                   (halt)
                   (lodi 2 #x99)
                   (halt)
                   sub1
                   (lodi 0 #xEE)
                   (stra 0 #x0310)
                   (retc 3))
                 #x0000))
         (isr (s2650-assemble
                '((lodi 0 #x77)
                  (stra 0 #x0311)
                  (rete 3))
                #x0038))
         (cpu (setup-cpu prog 0)))
    (load-bytes #x0038 isr)
    (setq *sense-pin* 1 *flag-pin* 0)
    (s2650-run cpu 64)
    (chk "fill1" (s2650-read8 #x0301) #x5A)
    (chk "fill4" (s2650-read8 #x0304) #x5A)
    (chk "sub-mark" (s2650-read8 #x0310) #xEE)
    (chk "io-port" *io-last-port* #x05)
    (chk "io-val" *io-last-val* #x33)
    (chk "io-rd" (s2650-reg-read cpu 3) #x45)
    (chk "flag-pin" *flag-pin* 1)
    (chk "halted" (s2650-halt cpu) 1)
    ;; Trigger IRQ vector 38h (zero-page relative, positive 7-bit offset)
    (s2650-raise-irq cpu #x38)
    (s2650-step cpu)
    (s2650-run cpu 16)
    (chk "irq-mark" (s2650-read8 #x0311) #x77)
    (chk "post-irq" (s2650-reg-read cpu 2) #x99))

  ;; 3. core:definsn decoder sanity (LODI,0=#x04, HALT=#x40, illegal=#x90)
  (chk "dec-lodi" (if (>= (s2650-decode #x04) 0) 1 0) 1)
  (chk "dec-halt" (if (>= (s2650-decode #x40) 0) 1 0) 1)
  (chk "dec-diff" (if (/= (s2650-decode #x04) (s2650-decode #x40)) 1 0) 1)
  (chk "dec-ill" (if (= (s2650-decode #x90) -1) 1 0) 1)

  (format t "s2650_sem: ~D failures~%" *fails*)
  (when (> *fails* 0) (error "s2650_sem failed")))

(run-tests)
