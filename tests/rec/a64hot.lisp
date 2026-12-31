;;;; a64hot.lisp - A64 recompiler hot-path differential parity tests:
;;;;   1. Polymorphic RET / BLR / BR indirect calls & jump tables (L1 IBTC + probe)
;;;;   2. LDP / STP and 128-bit Q vector loads/stores (aligned, unaligned, page-crossing)
;;;;   3. Self-modifying code (IC IVAU) and range os-code-gone coherence with IBTC
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +hot-org+  #x8000000 "code base")
  (defconstant +hot-data+ #x9000000 "data base (aligned to 4 KiB page boundary)")
  (defconstant +hot-rounds+ 120 "rounds for the polymorphic indirect-branch loop"))
(defconstant +hot-none+ #xFFFFFFFFFFFFFFFF "no stop address")

;;; ---- Program 1: Polymorphic BLR (6 targets) + shared helper RET (6 sites) + 4-way BR jump table ----

(defmacro define-poly-words ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))
         (rel (from to bits) (ldb (byte bits 0) (- to from))))
    ;; Layout (word indices from +hot-org+):
    ;;  0..2:   x19 = rounds, x27 = blr table (+hot-data+), x26 = br table (+hot-data+ + 0x2000)
    ;;  3..4:   loop: ldr x1, [x27], #8; blr x1          (call target i via BLR)
    ;;  5..6:   ldr x2, [x26], #8; br x2                 (4-way jump table via BR)
    ;;  7..8:   case 0: add x5, x5, #1; b join
    ;;  9..10:  case 1: add x6, x6, #2; b join
    ;; 11..12:  case 2: add x7, x7, #3; b join
    ;; 13..14:  case 3: add x8, x8, #4; b join
    ;; 15..17:  join: sub x19, x19, #1; cbnz x19, loop; brk #0
    ;; 18..20:  helper: add x4, x4, #1; ret              (called from 6 distinct sites -> polymorphic RET!)
    ;; 21..44:  6 BLR targets, each saves x30 in x20, adds distinct constant to x10, calls helper (BL),
    ;;          restores x30 from x20, returns (RET) — 4 words each (6 * 4 = 24 words, 21..44)
    (let* ((helper 18)
           (targets
             (loop for k from 0 below 6
                   for base = (+ 21 (* k 4))
                   append (list (w 'isa.a64::add-addsub-imm-64 :rd 20 :rn 30 :imm12 0 :sh 0)
                                (w 'isa.a64::add-addsub-imm-64 :rd 10 :rn 10 :imm12 (+ k 1) :sh 0)
                                (w 'isa.a64::bl :imm26 (rel (+ base 2) helper 26))
                                (w 'isa.a64::ret :rn 20))))
           (words
             (append
               (list (w 'isa.a64::movz-64 :rd 19 :imm16 +hot-rounds+ :hw 0)                     ; 0
                     (w 'isa.a64::movz-64 :rd 27 :imm16 (ldb (byte 16 0) +hot-data+) :hw 0)     ; 1
                     (w 'isa.a64::movk-64 :rd 27 :imm16 (ldb (byte 16 16) +hot-data+) :hw 1)    ; 2
                     (w 'isa.a64::ldr-64-post :rt 1 :rn 27 :imm9 8)                             ; 3  loop
                     (w 'isa.a64::blr :rn 1)                                                    ; 4
                     (w 'isa.a64::ldr-64-post :rt 2 :rn 26 :imm9 8)                             ; 5
                     (w 'isa.a64::br :rn 2)                                                     ; 6
                     (w 'isa.a64::add-addsub-imm-64 :rd 5 :rn 5 :imm12 1 :sh 0)                 ; 7  case 0
                     (w 'isa.a64::b-uncond :imm26 (rel 8 15 26))                                ; 8
                     (w 'isa.a64::add-addsub-imm-64 :rd 6 :rn 6 :imm12 2 :sh 0)                 ; 9  case 1
                     (w 'isa.a64::b-uncond :imm26 (rel 10 15 26))                               ; 10
                     (w 'isa.a64::add-addsub-imm-64 :rd 7 :rn 7 :imm12 3 :sh 0)                 ; 11 case 2
                     (w 'isa.a64::b-uncond :imm26 (rel 12 15 26))                               ; 12
                     (w 'isa.a64::add-addsub-imm-64 :rd 8 :rn 8 :imm12 4 :sh 0)                 ; 13 case 3
                     (w 'isa.a64::b-uncond :imm26 (rel 14 15 26))                               ; 14
                     (w 'isa.a64::sub-addsub-imm-64 :rd 19 :rn 19 :imm12 1 :sh 0)               ; 15 join
                     (w 'isa.a64::cbnz-64 :rt 19 :imm19 (rel 16 3 19))                          ; 16
                     (w 'isa.a64::brk :imm16 0)                                                 ; 17 end
                     (w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 1 :sh 0)                 ; 18 helper
                     (w 'isa.a64::ret :rn 30)                                                   ; 19
                     (w 'isa.a64::brk :imm16 9))                                                ; 20 pad
               targets)))
      `(progn
         (defconstant +poly-nwords+ ,(length words))
         (defconstant +poly-target0-off+ ,(* 4 21))
         (defconstant +poly-target0-alt+ ,(w 'isa.a64::add-addsub-imm-64 :rd 10 :rn 10 :imm12 101 :sh 0)
           "patched instruction for target 0: x10 += 101 instead of 1")
         (declaim (type (simple-array u32 (,(length words))) *poly-words*))
         (defparameter *poly-words*
           (make-array ,(length words) :element-type '(unsigned-byte 32) :initial-contents ',words))))))

(define-poly-words)

;;; ---- Program 2: LDP/STP and 128-bit Q loads/stores (aligned, unaligned, page-crossing) ----

(defmacro define-mem-words ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields)))
    ;; X20 = aligned base (+hot-data+ + 0x100)
    ;; X21 = unaligned base (+hot-data+ + 0x203)
    ;; X22 = page-crossing base (+hot-data+ + 0xFF8, straddles 4 KiB boundary +hot-data+ + 0x1000)
    ;; X23 = page-crossing unaligned base (+hot-data+ + 0x1FF5, straddles +hot-data+ + 0x2000)
    (let ((words
            (list
              ;; 1. Aligned STP/LDP (offset, pre-index, post-index)
              (w 'isa.a64::stp-64-off :rt 1 :rt2 2 :rn 20 :imm7 0)
              (w 'isa.a64::stp-64-pre :rt 3 :rt2 4 :rn 20 :imm7 2)
              (w 'isa.a64::ldp-64-post :rt 5 :rt2 6 :rn 20 :imm7 2)
              (w 'isa.a64::ldp-64-off :rt 7 :rt2 8 :rn 20 :imm7 (ldb (byte 7 0) -4))
              ;; 2. Aligned 128-bit Q single & pair loads/stores
              (w 'isa.a64::str-v-q-uimm :size 0 :rt 0 :rn 20 :imm12 4)
              (w 'isa.a64::ldr-v-q-uimm :size 0 :rt 10 :rn 20 :imm12 4)
              (w 'isa.a64::stp-fpsimd-simdfp-offset :opc 2 :rt 1 :rt2 2 :rn 20 :imm7 6)
              (w 'isa.a64::ldp-fpsimd-simdfp-offset :opc 2 :rt 11 :rt2 12 :rn 20 :imm7 6)
              ;; 3. Unaligned within-page STP/LDP and 128-bit Q loads/stores
              (w 'isa.a64::stp-64-off :rt 1 :rt2 2 :rn 21 :imm7 0)
              (w 'isa.a64::ldp-64-off :rt 13 :rt2 14 :rn 21 :imm7 0)
              (w 'isa.a64::str-v-q-unscaled :size 0 :rt 3 :rn 21 :imm9 16)
              (w 'isa.a64::ldr-v-q-unscaled :size 0 :rt 13 :rn 21 :imm9 16)
              ;; 4. Page-crossing 128-bit Q and STP/LDP (straddling 4 KiB page boundaries)
              (w 'isa.a64::stp-64-off :rt 3 :rt2 4 :rn 22 :imm7 0)
              (w 'isa.a64::ldp-64-off :rt 15 :rt2 16 :rn 22 :imm7 0)
              (w 'isa.a64::str-v-q-unscaled :size 0 :rt 4 :rn 22 :imm9 0)
              (w 'isa.a64::ldr-v-q-unscaled :size 0 :rt 14 :rn 22 :imm9 0)
              (w 'isa.a64::stp-fpsimd-simdfp-offset :opc 2 :rt 5 :rt2 6 :rn 23 :imm7 0)
              (w 'isa.a64::ldp-fpsimd-simdfp-offset :opc 2 :rt 15 :rt2 16 :rn 23 :imm7 0)
              (w 'isa.a64::str-v-q-unscaled :size 0 :rt 7 :rn 23 :imm9 0)
              (w 'isa.a64::ldr-v-q-unscaled :size 0 :rt 17 :rn 23 :imm9 0)
              (w 'isa.a64::brk :imm16 0))))
      `(progn
         (defconstant +mem-nwords+ ,(length words))
         (declaim (type (simple-array u32 (,(length words))) *mem-words*))
         (defparameter *mem-words*
           (make-array ,(length words) :element-type '(unsigned-byte 32) :initial-contents ',words))))))

(define-mem-words)

;;; ---- Program 3: Self-loop fast back-edge (ALU, budget truncation, memory) ----

(defmacro define-zr-sext-words ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields)))
    (let ((words
            (list (w 'isa.a64::orr-log-shift-32 :rd 1 :rn 31 :rm 31 :shift 0 :imm6 0)
                  (w 'isa.a64::orr-log-shift-64 :rd 2 :rn 31 :rm 31 :shift 0 :imm6 0)
                  (w 'isa.a64::subs-addsub-imm-64 :rd 31 :rn 3 :imm12 5 :sh 0)
                  (w 'isa.a64::csinc-32 :rd 4 :rn 31 :rm 31 :cond 1)
                  (w 'isa.a64::csinc-32 :rd 5 :rn 31 :rm 31 :cond 0)
                  (w 'isa.a64::csinc-64 :rd 6 :rn 31 :rm 31 :cond 1)
                  (w 'isa.a64::csinc-64 :rd 7 :rn 31 :rm 31 :cond 0)
                  (w 'isa.a64::add-addsub-ext-64 :rd 8 :rn 10 :rm 11 :option 4 :imm3 0)
                  (w 'isa.a64::add-addsub-ext-64 :rd 9 :rn 10 :rm 11 :option 4 :imm3 4)
                  (w 'isa.a64::add-addsub-ext-64 :rd 12 :rn 10 :rm 11 :option 5 :imm3 2)
                  (w 'isa.a64::add-addsub-ext-64 :rd 13 :rn 10 :rm 11 :option 5 :imm3 4)
                  (w 'isa.a64::add-addsub-ext-64 :rd 14 :rn 10 :rm 11 :option 6 :imm3 0)
                  (w 'isa.a64::add-addsub-ext-64 :rd 15 :rn 10 :rm 11 :option 6 :imm3 2)
                  (w 'isa.a64::add-addsub-ext-64 :rd 16 :rn 10 :rm 11 :option 6 :imm3 4)
                  (w 'isa.a64::add-addsub-ext-64 :rd 17 :rn 10 :rm 11 :option 7 :imm3 3)
                  (w 'isa.a64::subs-addsub-ext-64 :rd 18 :rn 10 :rm 11 :option 6 :imm3 2)
                  (w 'isa.a64::subs-addsub-ext-64 :rd 19 :rn 10 :rm 11 :option 4 :imm3 4)
                  (w 'isa.a64::subs-addsub-ext-64 :rd 20 :rn 10 :rm 11 :option 5 :imm3 1)
                  (w 'isa.a64::subs-addsub-ext-64 :rd 21 :rn 10 :rm 11 :option 7 :imm3 4)
                  (w 'isa.a64::brk :imm16 0))))
      `(progn
         (defconstant +zr-sext-nwords+ ,(length words))
         (declaim (type (simple-array u32 (,(length words))) *zr-sext-words*))
         (defparameter *zr-sext-words*
           (make-array ,(length words) :element-type '(unsigned-byte 32) :initial-contents ',words))))))
(define-zr-sext-words)

(defmacro define-selfloop-words ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))
         (rel (from to bits) (ldb (byte bits 0) (- to from))))
    (let ((alu
            (list
              (w 'isa.a64::add-addsub-imm-64 :rd 3 :rn 1 :imm12 7 :sh 0)           ; 0  loop: x3 = x1 + 7
              (w 'isa.a64::eor-log-shift-64 :rd 4 :rn 3 :rm 2 :shift 0 :imm6 1)    ; 1  x4 = x3 ^ (x2 << 1)
              (w 'isa.a64::add-addsub-shift-64 :rd 1 :rn 1 :rm 4 :shift 0 :imm6 0) ; 2  x1 += x4
              (w 'isa.a64::add-addsub-imm-64 :rd 2 :rn 2 :imm12 3 :sh 0)           ; 3  x2 += 3
              (w 'isa.a64::sub-addsub-imm-64 :rd 0 :rn 0 :imm12 1 :sh 0)           ; 4  x0 -= 1
              (w 'isa.a64::cbnz-64 :rt 0 :imm19 (rel 5 0 19))                      ; 5  cbnz x0, loop
              (w 'isa.a64::brk :imm16 0)))                                         ; 6  end
          (mem
            (list
              (w 'isa.a64::ldr-64-post :rt 3 :rn 1 :imm9 8)                        ; 0  loop: ldr x3, [x1], #8
              (w 'isa.a64::add-addsub-shift-64 :rd 2 :rn 2 :rm 3 :shift 0 :imm6 0) ; 1  x2 += x3
              (w 'isa.a64::sub-addsub-imm-64 :rd 0 :rn 0 :imm12 1 :sh 0)           ; 2  x0 -= 1
              (w 'isa.a64::cbnz-64 :rt 0 :imm19 (rel 3 0 19))                      ; 3  cbnz x0, loop
              (w 'isa.a64::brk :imm16 0)))                                         ; 4  end
          (uncond
            (list
              (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 3 :sh 0)           ; 0  loop: x1 += 3
              (w 'isa.a64::b-uncond :imm26 (rel 1 0 26))))                         ; 1  b loop (ntargets=1)
          (vec
            (list
              (w 'isa.a64::add-advsimd-single-simd :q 1 :size 2 :rm 1 :rn 0 :rd 0) ; 0  loop: add v0.4s, v0.4s, v1.4s
              (w 'isa.a64::eor-advsimd :q 1 :rm 0 :rn 2 :rd 2)                     ; 1  eor v2.16b, v2.16b, v0.16b
              (w 'isa.a64::sub-addsub-imm-64 :rd 0 :rn 0 :imm12 1 :sh 0)           ; 2  x0 -= 1
              (w 'isa.a64::cbnz-64 :rt 0 :imm19 (rel 3 0 19))                      ; 3  cbnz x0, loop
              (w 'isa.a64::brk :imm16 0)))                                         ; 4  end
          (fp
            (list
              (w 'isa.a64::fadd-float :ftype 1 :rm 1 :rn 0 :rd 0)                  ; 0  loop: fadd d0, d0, d1 (seeded FP)
              (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 1 :sh 0)           ; 1  x1 += 1
              (w 'isa.a64::sub-addsub-imm-64 :rd 0 :rn 0 :imm12 1 :sh 0)           ; 2  x0 -= 1
              (w 'isa.a64::cbnz-64 :rt 0 :imm19 (rel 3 0 19))                      ; 3  cbnz x0, loop
              (w 'isa.a64::brk :imm16 0))))                                        ; 4  end
      `(progn
         (defconstant +sl-alu-nwords+ ,(length alu))
         (declaim (type (simple-array u32 (,(length alu))) *sl-alu-words*))
         (defparameter *sl-alu-words*
           (make-array ,(length alu) :element-type '(unsigned-byte 32) :initial-contents ',alu))
         (defconstant +sl-mem-nwords+ ,(length mem))
         (declaim (type (simple-array u32 (,(length mem))) *sl-mem-words*))
         (defparameter *sl-mem-words*
           (make-array ,(length mem) :element-type '(unsigned-byte 32) :initial-contents ',mem))
         (defconstant +sl-uncond-nwords+ ,(length uncond))
         (declaim (type (simple-array u32 (,(length uncond))) *sl-uncond-words*))
         (defparameter *sl-uncond-words*
           (make-array ,(length uncond) :element-type '(unsigned-byte 32) :initial-contents ',uncond))
         (defconstant +sl-vec-nwords+ ,(length vec))
         (declaim (type (simple-array u32 (,(length vec))) *sl-vec-words*))
         (defparameter *sl-vec-words*
           (make-array ,(length vec) :element-type '(unsigned-byte 32) :initial-contents ',vec))
         (defconstant +sl-fp-nwords+ ,(length fp))
         (declaim (type (simple-array u32 (,(length fp))) *sl-fp-words*))
         (defparameter *sl-fp-words*
           (make-array ,(length fp) :element-type '(unsigned-byte 32) :initial-contents ',fp))))))

(define-selfloop-words)

;;; ---- Helpers -----------------------------------------------------------------------------

(declaim (type isa.a64::a64 *ha* *hb*))
(defvar *ha* (isa.a64::make-a64))
(defvar *hb* (isa.a64::make-a64))

(defun hot-zero-cpu (cpu pc)
  (declare (type isa.a64::a64 cpu) (type u64 pc))
  (dotimes (i 32)
    (setf (aref (isa.a64::a64-x cpu) i) 0
          (aref (isa.a64::a64-v cpu) i) 0))
  (setf (isa.a64::a64-nzcv cpu) 0
        (isa.a64::a64-fpcr cpu) 0
        (isa.a64::a64-fpsr cpu) 0
        (isa.a64::a64-pc cpu) pc
        (isa.a64::a64-npc cpu) pc
        (isa.a64::a64-exc cpu) 0
        (isa.a64::a64-excl-on cpu) 0
        (isa.a64::a64-code-gone cpu) 0)
  nil)

(defun hot-same-p (a b)
  (declare (type isa.a64::a64 a b))
  (let ((ok t))
    (dotimes (i 32)
      (unless (= (aref (isa.a64::a64-x a) i) (aref (isa.a64::a64-x b) i))
        (setq ok nil)
        (host-write-string " x") (host-write-dec i) (host-write-string " ")
        (host-write-hex (aref (isa.a64::a64-x a) i) 16) (host-write-string "/")
        (host-write-hex (aref (isa.a64::a64-x b) i) 16))
      (unless (= (aref (isa.a64::a64-v a) i) (aref (isa.a64::a64-v b) i))
        (setq ok nil)
        (host-write-string " v") (host-write-dec i) (host-write-string " DIFF")))
    (and ok
         (= (isa.a64::a64-nzcv a) (isa.a64::a64-nzcv b))
         (= (isa.a64::a64-pc a) (isa.a64::a64-pc b))
         (= (isa.a64::a64-exc a) (isa.a64::a64-exc b)))))

(defun poly-load (t0-word)
  (declare (type u32 t0-word))
  (dotimes (i +poly-nwords+)
    (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *poly-words* i)))
  (host-wmem-write32 (+ +hot-org+ +poly-target0-off+ 4) t0-word)
  nil)

(defun poly-init (cpu)
  (declare (type isa.a64::a64 cpu))
  (hot-zero-cpu cpu +hot-org+)
  (setf (aref (isa.a64::a64-x cpu) 26) (+ +hot-data+ #x2000))
  (dotimes (r +hot-rounds+)
    (let ((tgt (+ +hot-org+ +poly-target0-off+ (* 16 (mod (+ (* 5 r) (floor r 6)) 6))))
          (cse (+ +hot-org+ (* 4 (+ 7 (* 2 (mod (+ (* 3 r) (floor r 4)) 4)))))))
      (declare (type u64 tgt cse))
      (host-wmem-write64 (+ +hot-data+ (* 8 r)) tgt)
      (host-wmem-write64 (+ +hot-data+ #x2000 (* 8 r)) cse)))
  nil)

(declaim (type u64 *hot-entered* *hot-linked* *hot-probed*))
(defparameter *hot-entered* 0)
(defparameter *hot-linked* 0)
(defparameter *hot-probed* 0)

(defun hot-counts-mark ()
  (setq *hot-entered* (rec-entered) *hot-linked* (rec-linked) *hot-probed* (rec-probed))
  nil)

(defun hot-counts-say ()
  (host-write-string ", entered ") (host-write-udec (- (rec-entered) *hot-entered*))
  (host-write-string ", linked ") (host-write-udec (- (rec-linked) *hot-linked*))
  (host-write-string ", probed ") (host-write-udec (- (rec-probed) *hot-probed*))
  nil)

(defun run-poly (label budget)
  (declare (type u32 budget))
  (let ((na 0) (nb 0))
    (declare (type u32 na nb))
    (poly-init *ha*)
    (setq na (a64-run *ha* +hot-none+ 200000))
    (poly-init *hb*)
    (hot-counts-mark)
    (loop
      (when (or (/= (isa.a64::a64-exc *hb*) 0) (>= nb 200000)) (return))
      (setq nb (+ nb (rec-run *hb* +hot-none+ budget))))
    (host-write-string label)
    (host-write-string ": ") (host-write-dec na) (host-write-string " run, x4 ")
    (host-write-udec (aref (isa.a64::a64-x *ha*) 4))
    (host-write-string ", x10 ") (host-write-udec (aref (isa.a64::a64-x *ha*) 10))
    (hot-counts-say)
    (host-write-string (if (and (= na nb) (hot-same-p *ha* *hb*)) " same" " DIFFER"))
    (host-newline)))

(defun run-unaligned-br ()
  "BR to (case0 + 2) while case0 is hot in *rec-ibtc*: must miss IBTC and fault at case0 + 2"
  (let ((bad-target (+ +hot-org+ (* 4 7) 2))
        (na 0) (nb 0))
    (declare (type u64 bad-target) (type u32 na nb))
    (poly-init *ha*)
    (host-wmem-write64 (+ +hot-data+ #x2000) bad-target)
    (setq na (a64-run *ha* +hot-none+ 1000))
    (poly-init *hb*)
    (host-wmem-write64 (+ +hot-data+ #x2000) bad-target)
    (setq nb (rec-run *hb* +hot-none+ 1000))
    (host-write-string "unaligned br: ")
    (host-write-dec na) (host-write-string " run, exc ")
    (host-write-dec (isa.a64::a64-exc *ha*))
    (host-write-string ", x5 ") (host-write-udec (aref (isa.a64::a64-x *ha*) 5))
    (host-write-string (if (and (= na nb) (= (isa.a64::a64-pc *hb*) bad-target)
                                (/= (isa.a64::a64-exc *hb*) 0)
                                (hot-same-p *ha* *hb*))
                           " same" " DIFFER"))
    (host-newline)))

(defun mem-init (cpu)
  (declare (type isa.a64::a64 cpu))
  (hot-zero-cpu cpu +hot-org+)
  ;; Clear 3 pages of scratch data
  (dotimes (i 1536)
    (host-wmem-write64 (+ +hot-data+ (* 8 i)) 0))
  (setf (aref (isa.a64::a64-x cpu) 1) #x0123456789ABCDEF
        (aref (isa.a64::a64-x cpu) 2) #xFEDCBA9876543210
        (aref (isa.a64::a64-x cpu) 3) #x1122334455667788
        (aref (isa.a64::a64-x cpu) 4) #x99AABBCCDDEEFF00
        (aref (isa.a64::a64-x cpu) 20) (+ +hot-data+ #x100)
        (aref (isa.a64::a64-x cpu) 21) (+ +hot-data+ #x203)
        (aref (isa.a64::a64-x cpu) 22) (+ +hot-data+ #xFF8)
        (aref (isa.a64::a64-x cpu) 23) (+ +hot-data+ #x1FF5))
  (dotimes (k 8)
    (let ((lo (wrap 64 (+ #x1020304050607080 (* k #x0101010101010101))))
          (hi (wrap 64 (+ #xA0B0C0D0E0F00102 (* k #x0203040506070809)))))
      (setf (aref (isa.a64::a64-v cpu) k) (logior lo (ash hi 64)))))
  nil)

(defun run-mem (label budget)
  (declare (type u32 budget))
  (let ((na 0) (nb 0))
    (declare (type u32 na nb))
    (dotimes (i +mem-nwords+)
      (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *mem-words* i)))
    (mem-init *ha*)
    (setq na (a64-run *ha* +hot-none+ 1000))
    (let ((snap-a (host-wmem-read64 (+ +hot-data+ #xFF8)))
          (snap-b (host-wmem-read64 (+ +hot-data+ #x1000)))
          (snap-c (host-wmem-read64 (+ +hot-data+ #x1FF8)))
          (snap-d (host-wmem-read64 (+ +hot-data+ #x2000))))
      (mem-init *hb*)
      (loop
        (when (or (/= (isa.a64::a64-exc *hb*) 0) (>= nb 1000)) (return))
        (setq nb (+ nb (rec-run *hb* +hot-none+ budget))))
      (let ((mem-ok (and (= snap-a (host-wmem-read64 (+ +hot-data+ #xFF8)))
                         (= snap-b (host-wmem-read64 (+ +hot-data+ #x1000)))
                         (= snap-c (host-wmem-read64 (+ +hot-data+ #x1FF8)))
                         (= snap-d (host-wmem-read64 (+ +hot-data+ #x2000))))))
        (host-write-string label)
        (host-write-string ": ") (host-write-dec na) (host-write-string " run")
        (host-write-string (if (and (= na nb) mem-ok (hot-same-p *ha* *hb*)) " same" " DIFFER"))
        (host-newline)))))

(defmacro define-wf-words ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields)))
    `(progn
       ;; Write-first hot X8 + read-first hot X9 (both aliased; 2x ADD-imm + 1x ADD-reg + BRK):
       ;; X8 is written before read so its entry load is elided (1 entry load vs 2 in *rf-words*).
       (declaim (type (simple-array u32 (4)) *wf-words* *rf-words* *rmw-words*))
       (defparameter *wf-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::sub-addsub-shift-64 :rd 8 :rn 9 :rm 9 :shift 0 :imm6 0)
                                               ,(w 'isa.a64::add-addsub-shift-64 :rd 9 :rn 8 :rm 9 :shift 0 :imm6 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 8 :rn 8 :imm12 2 :sh 0)
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; Read-first hot X8 + read-first hot X9 (identical opcodes and dirty set):
       ;; both X8 and X9 are read before written so both entry loads are emitted.
       (defparameter *rf-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::sub-addsub-shift-64 :rd 8 :rn 9 :rm 8 :shift 0 :imm6 0)
                                               ,(w 'isa.a64::add-addsub-shift-64 :rd 9 :rn 8 :rm 9 :shift 0 :imm6 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 8 :rn 8 :imm12 2 :sh 0)
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; Partial/RMW hot X8 (MOVK preserves other 48 bits): must classify as read-first (1)
       (defparameter *rmw-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::movk-64 :rd 8 :imm16 #x1234 :hw 1)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 8 :rn 8 :imm12 1 :sh 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 8 :rn 8 :imm12 2 :sh 0)
                                               ,(w 'isa.a64::brk :imm16 0)))))))

(define-wf-words)

(defun check-wf-case (words expect-first)
  "translate and run WORDS against a64-run, checking *rec-gpr-first*[8] == EXPECT-FIRST and parity -> block bytes"
  (declare (type (simple-array u32 (4)) words) (type u8 expect-first))
  (rec-reset)
  (dotimes (i 4) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref words i)))
  (hot-zero-cpu *ha* +hot-org+)
  (setf (aref (isa.a64::a64-x *ha*) 8) #x1122334455667788
        (aref (isa.a64::a64-x *ha*) 9) #x0000000000000064)
  (let ((na (a64-run *ha* +hot-none+ 100)))
    (declare (type u32 na))
    (hot-zero-cpu *hb* +hot-org+)
    (setf (aref (isa.a64::a64-x *hb*) 8) #x1122334455667788
          (aref (isa.a64::a64-x *hb*) 9) #x0000000000000064)
    (let* ((nb (rec-run *hb* +hot-none+ 100))
           (first8 (aref *rec-gpr-first* 8))
           (alias8 (aref *rec-alias* 8))
           (bytes *rec-pos*))
      (declare (type u32 nb bytes) (type u8 first8 alias8))
      (when (or (/= na nb) (not (hot-same-p *ha* *hb*))
                (= alias8 +no-reg+) (/= first8 expect-first))
        (host-write-string "FAIL gpr-write-first: first=") (host-write-udec first8)
        (host-write-string " expect=") (host-write-udec expect-first)
        (host-write-string " alias=") (host-write-udec alias8)
        (host-write-string " same=") (host-write-udec (if (hot-same-p *ha* *hb*) 1 0))
        (host-newline)
        (return-from check-wf-case 0))
      bytes)))

(defun run-gpr-write-first ()
  "verify GPR write-first entry-load elision (code size shrink + RMW/read-first soundness) -> T on pass"
  (let ((bwf (check-wf-case *wf-words* 2))
        (brf (check-wf-case *rf-words* 1))
        (brmw (check-wf-case *rmw-words* 1)))
    (declare (type u32 bwf brf brmw))
    (when (or (= bwf 0) (= brf 0) (= brmw 0) (>= bwf brf))
      (host-write-string "FAIL gpr-write-first bytes: wf=") (host-write-udec bwf)
      (host-write-string " rf=") (host-write-udec brf)
      (host-write-string " rmw=") (host-write-udec brmw)
      (host-newline)
      (return-from run-gpr-write-first nil))
    t))

;;; ---- Program 3: Declarative discovery + pre-translation (0 runtime compiles + parity + budget cap) ----

(defconstant +pt-org+ #x8010000 "pre-translation test code region")
(defconstant +pt-end+ #x8010080 "pre-translation test code region end")

(defmacro define-pretrans-words ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))
         (rel (from to bits) (ldb (byte bits 0) (ash (- to from) -2))))
    ;; Layout in [+pt-org+, +pt-end+) (32 words = 128 bytes):
    ;;  0..1   (#x00): f-entry  (seed):   ADD X0, X0, #1; BL f-callee
    ;;  8..9   (#x20): f-callee (BL):     ADD X0, X0, #10; BRK #0
    ;;  16..17 (#x40): f-rtti   (RTTI):   ADD X0, X0, #100; BRK #0
    ;;  24..27 (#x60): f-prolog (DEFABI): STP X29, X30, [SP, #-32]!; ADD X0, X0, #7; LDP X29, X30, [SP], #32; BRK #0
    (let ((arr (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)))
      (setf (aref arr 0)  (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 0 :imm12 1 :sh 0)
            (aref arr 1)  (w 'isa.a64::bl :imm26 (rel 4 #x20 26))
            (aref arr 8)  (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 0 :imm12 10 :sh 0)
            (aref arr 9)  (w 'isa.a64::brk :imm16 0)
            (aref arr 16) (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 0 :imm12 100 :sh 0)
            (aref arr 17) (w 'isa.a64::brk :imm16 0)
            (aref arr 24) (w 'isa.a64::stp-64-pre :rt 29 :rt2 30 :rn 31 :imm7 (ldb (byte 7 0) -4))
            (aref arr 25) (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 0 :imm12 7 :sh 0)
            (aref arr 26) (w 'isa.a64::ldp-64-post :rt 29 :rt2 30 :rn 31 :imm7 4)
            (aref arr 27) (w 'isa.a64::brk :imm16 0))
      `(progn
         (defconstant +pt-nwords+ 32)
         (declaim (type (simple-array u32 (32)) *pt-words*))
         (defparameter *pt-words* ,(make-array 32 :element-type '(unsigned-byte 32)
                                                  :initial-contents (coerce arr 'list)))))))

(define-pretrans-words)

(defun pt-run-one (entry)
  "Run ENTRY in both interpreter and JIT; fail loudly if JIT differs or compiles any new block."
  (declare (type u64 entry))
  (let ((b0 *rec-blocks*) (na 0) (nb 0))
    (declare (type u64 b0) (type u32 na nb))
    (hot-zero-cpu *ha* entry)
    (setf (aref (isa.a64::a64-x *ha*) 0) 5
          (aref (isa.a64::a64-x *ha*) 31) (+ +hot-data+ #x4000))
    (setq na (a64-run *ha* +hot-none+ 100))
    (hot-zero-cpu *hb* entry)
    (setf (aref (isa.a64::a64-x *hb*) 0) 5
          (aref (isa.a64::a64-x *hb*) 31) (+ +hot-data+ #x4000))
    (setq nb (rec-run *hb* +hot-none+ 100))
    (unless (and (= na nb) (hot-same-p *ha* *hb*))
      (host-write-string "pretrans DIFFER at ") (host-write-hex entry 8) (host-newline))
    (unless (= *rec-blocks* b0)
      (host-write-string "pretrans MISSED (compiled ") (host-write-udec (- *rec-blocks* b0))
      (host-write-string ") at ") (host-write-hex entry 8) (host-newline))))

(defun run-pretrans ()
  (dotimes (i +pt-nwords+)
    (host-wmem-write32 (+ +pt-org+ (* 4 i)) (aref *pt-words* i)))
  ;; Full pre-translation of seed + BL + RTTI + DEFABI prologue (pure scalar C99 API; disable disk cache so
  ;; repeated runs deterministically exercise cold discovery of BRK-terminated test stubs)
  (setq *rec-aot-cache-enabled* 0)
  (rec-reset)
  (rec-a64-disc-begin)
  (rec-a64-disc-seed +pt-org+ +pt-org+ +pt-end+)
  (rec-a64-disc-rtti-seed (+ +pt-org+ #x40) +pt-org+ +pt-end+)
  (let ((n (rec-a64-disc-pretranslate +pt-org+ +pt-end+ 64)))
    (declare (type u32 n))
    (unless (= n 4)
      (host-write-string "pretrans count=") (host-write-udec n) (host-write-string " want 4") (host-newline)))
  ;; All 3 entrypoints must execute with 0 runtime compiles and bit-exact parity!
  (pt-run-one +pt-org+)
  (pt-run-one (+ +pt-org+ #x40))
  (pt-run-one (+ +pt-org+ #x60))
  ;; Budget cap test: max-budget=1 must stop at 1 block
  (rec-reset)
  (rec-a64-disc-begin)
  (rec-a64-disc-seed +pt-org+ +pt-org+ +pt-end+)
  (rec-a64-disc-rtti-seed (+ +pt-org+ #x40) +pt-org+ +pt-end+)
  (let ((nb (rec-a64-disc-pretranslate +pt-org+ +pt-end+ 1)))
    (declare (type u32 nb))
    (unless (= nb 1)
      (host-write-string "pretrans budget=1 got ") (host-write-udec nb) (host-newline)))
  ;; Whole-CFG multi-block pre-translation + eager forward pre-linking:
  ;;  #x00 (entry):       CBNZ X1, #x14          (cond-br -> taken #x14, fall-through #x04)
  ;;  #x04 (fall-thru):   ADD X0, X0, #3; B #x24 (branch -> #x24)
  ;;  #x0C (pad/brk):     BRK #0; BRK #0
  ;;  #x14 (taken):       ADD X0, X0, #1; BL #x30 (call -> #x30, fall-through #x1C)
  ;;  #x1C (post-BL):     ADD X0, X0, #2; B #x24  (branch -> #x24)
  ;;  #x24 (join):        ADD X0, X0, #4; BRK #0
  ;;  #x30 (callee loop): ADD X0, X0, #5; SUB X1, X1, #1; CBNZ X1, #x30; RET
  (let* ((base (+ +pt-org+ #x100))
         (end  (+ base #x48)))
    (declare (type u64 base end))
    (dotimes (i 18) (host-wmem-write32 (+ base (* 4 i)) 0))
    (host-wmem-write32 (+ base #x00) #xB50000A1) ; CBNZ X1, +20 (#x14)
    (host-wmem-write32 (+ base #x04) #x91000C00) ; ADD X0, X0, #3
    (host-wmem-write32 (+ base #x08) #x14000007) ; B +28 (#x24)
    (host-wmem-write32 (+ base #x0C) #xD4200000) ; BRK #0
    (host-wmem-write32 (+ base #x10) #xD4200000) ; BRK #0
    (host-wmem-write32 (+ base #x14) #x91000400) ; ADD X0, X0, #1
    (host-wmem-write32 (+ base #x18) #x94000006) ; BL +24 (#x30)
    (host-wmem-write32 (+ base #x1C) #x91000800) ; ADD X0, X0, #2
    (host-wmem-write32 (+ base #x20) #x14000001) ; B +4 (#x24)
    (host-wmem-write32 (+ base #x24) #x91001000) ; ADD X0, X0, #4
    (host-wmem-write32 (+ base #x28) #xD4200000) ; BRK #0
    (host-wmem-write32 (+ base #x30) #x91001400) ; ADD X0, X0, #5
    (host-wmem-write32 (+ base #x34) #xD1000421) ; SUB X1, X1, #1
    (host-wmem-write32 (+ base #x38) #xB5FFFFC1) ; CBNZ X1, -8 (#x30)
    (host-wmem-write32 (+ base #x3C) #xD65F03C0) ; RET
    ;; Cold whole-CFG discovery + prelink check (cache disabled for repeat-run determinism)
    (rec-reset)
    (let ((r0 *rec-prelink-resolved*))
      (declare (type u64 r0))
      (rec-a64-disc-begin)
      (rec-a64-disc-seed base base end)
      (let ((n (rec-a64-disc-pretranslate base end 64))
            (nb (rec-a64-disc-nblocks)))
        (declare (type u32 n nb))
        (when (or (< nb 6) (/= n nb))
          (host-write-string "FAIL pretrans-cfg n=") (host-write-udec n)
          (host-write-string " nb=") (host-write-udec nb) (host-newline))
        (when (<= *rec-prelink-resolved* r0)
          (host-write-string "FAIL pretrans-cfg no upfront prelinks resolved") (host-newline))))
    ;; Execute BOTH not-taken (X1=0) and taken+loop (X1=3) paths with 0 runtime compiles & bit-exact parity!
    (dotimes (path 2)
      (let ((b0 *rec-blocks*) (na 0) (nb 0) (x1 (if (= path 0) 0 3)))
        (declare (type u64 b0) (type u32 na nb x1))
        (hot-zero-cpu *ha* base)
        (setf (aref (isa.a64::a64-x *ha*) 0) 10
              (aref (isa.a64::a64-x *ha*) 1) x1
              (aref (isa.a64::a64-x *ha*) 31) (+ +hot-data+ #x4000))
        (setq na (a64-run *ha* +hot-none+ 200))
        (hot-zero-cpu *hb* base)
        (setf (aref (isa.a64::a64-x *hb*) 0) 10
              (aref (isa.a64::a64-x *hb*) 1) x1
              (aref (isa.a64::a64-x *hb*) 31) (+ +hot-data+ #x4000))
        (setq nb (rec-run *hb* +hot-none+ 200))
        (unless (and (= na nb) (hot-same-p *ha* *hb*))
          (host-write-string "FAIL pretrans-cfg DIFFER path=") (host-write-udec path) (host-newline))
        (unless (= *rec-blocks* b0)
          (host-write-string "FAIL pretrans-cfg MISSED path=") (host-write-udec path)
          (host-write-string " compiled=") (host-write-udec (- *rec-blocks* b0)) (host-newline))))
    ;; Persistent on-disk AOT blobcache round-trip test (cold save -> rec-reset -> warm load skipping CFG discovery!)
    (setq *rec-aot-cache-enabled* 1)
    (let ((cells-cold *rec-cells*))
      (declare (type u32 cells-cold))
      ;; Prime on-disk cache (saves on cold miss, or hits if already warm from a prior run)
      (rec-reset)
      (rec-a64-disc-begin)
      (rec-a64-disc-seed base base end)
      (rec-a64-disc-pretranslate base end 64)
      (let ((saved0 *rec-aot-cache-saved*)
            (loaded0 *rec-aot-cache-loaded*))
        (declare (type u64 saved0 loaded0))
        ;; 1. Warm load after rec-reset (simulating fresh process launch with cleared code cache & fresh link cells)
        (rec-reset)
        (let ((r1 *rec-prelink-resolved*))
          (declare (type u64 r1))
          (rec-a64-disc-begin)
          (rec-a64-disc-seed base base end)
          (let ((n (rec-a64-disc-pretranslate base end 64))
                (nb-warm (rec-a64-disc-nblocks)))
            (declare (type u32 n nb-warm))
            ;; a block that writes a host address, probes the table, interprets an instruction or runs on past a jump is
            ;; not stored, and a warm start leaves it to be compiled when it is reached: how many are, is the golden's
            (host-write-string "aot-cache warm: ") (host-write-udec n) (host-write-string " blocks stored, ")
            (host-write-udec *rec-cells*) (host-write-string " of ") (host-write-udec cells-cold)
            (host-write-string " cells") (host-newline)
            ;; If blobcache is writable in this environment, warm run MUST load >0 blocks from disk
            ;; AND skip full CFG discovery (nblocks remains at initial seed count 1)!
            (when (and (> saved0 0) (<= *rec-aot-cache-loaded* loaded0))
              (host-write-string "FAIL aot-cache warm loaded=0 despite saved=") (host-write-udec saved0) (host-newline))
            (when (and (> *rec-aot-cache-loaded* loaded0) (/= nb-warm 1))
              (host-write-string "FAIL aot-cache warm ran CFG discovery nb=") (host-write-udec nb-warm) (host-newline))
            ;; 2-way cached blocks MUST allocate a 2-cell pair (never overlap Way-1 onto next cell!)
            (when (> *rec-cells* cells-cold)
              (host-write-string "FAIL aot-cache warm took more cells than the cold run") (host-newline))
            (when (<= *rec-prelink-resolved* r1)
              (host-write-string "FAIL aot-cache warm no upfront prelinks") (host-newline))))
        ;; Execute BOTH paths on restored blocks: bit-exact parity; the blocks that were not stored are compiled here
        (dotimes (path 2)
          (let ((b0 *rec-blocks*) (na 0) (nb 0) (x1 (if (= path 0) 0 3)))
            (declare (type u64 b0) (type u32 na nb x1))
            (hot-zero-cpu *ha* base)
            (setf (aref (isa.a64::a64-x *ha*) 0) 10
                  (aref (isa.a64::a64-x *ha*) 1) x1
                  (aref (isa.a64::a64-x *ha*) 31) (+ +hot-data+ #x4000))
            (setq na (a64-run *ha* +hot-none+ 200))
            (hot-zero-cpu *hb* base)
            (setf (aref (isa.a64::a64-x *hb*) 0) 10
                  (aref (isa.a64::a64-x *hb*) 1) x1
                  (aref (isa.a64::a64-x *hb*) 31) (+ +hot-data+ #x4000))
            (setq nb (rec-run *hb* +hot-none+ 200))
            (unless (and (= na nb) (hot-same-p *ha* *hb*))
              (host-write-string "FAIL aot-cache warm DIFFER path=") (host-write-udec path) (host-newline))
            (let ((comp (- *rec-blocks* b0)))
              (declare (type u64 comp))
              (host-write-string "aot-cache warm path ") (host-write-udec path) (host-write-string ": ")
              (host-write-udec comp) (host-write-string " compiled when reached") (host-newline)))))
      ;; 1b. Pure-native CFG + verified fast content-ID (skips BOTH CFG discovery AND .text re-hash, 0 runtime compiles!)
      (let* ((base2 (+ +pt-org+ #x180))
             (end2  (+ base2 #x28))
             (stop2 (+ base2 #x40))
             (cid0 #x1122334455667788)
             (cid1 #x2233445566778899)
             (cid2 #x33445566778899AA)
             (cid3 #x445566778899AABB))
        (declare (type u64 base2 end2 stop2 cid0 cid1 cid2 cid3))
        (dotimes (i 10) (host-wmem-write32 (+ base2 (* 4 i)) 0))
        (host-wmem-write32 (+ base2 #x00) #xB5000081) ; CBNZ X1, +16 (#x10)
        (host-wmem-write32 (+ base2 #x04) #x91002C00) ; ADD X0, X0, #11
        (host-wmem-write32 (+ base2 #x08) #x14000005) ; B +20 (#x1C)
        (host-wmem-write32 (+ base2 #x0C) #xD503201F) ; NOP (unexecuted padding)
        (host-wmem-write32 (+ base2 #x10) #x91005800) ; ADD X0, X0, #22
        (host-wmem-write32 (+ base2 #x14) #x91001400) ; ADD X0, X0, #5
        (host-wmem-write32 (+ base2 #x18) #x14000001) ; B +4 (#x1C)
        (host-wmem-write32 (+ base2 #x1C) #x91000C00) ; ADD X0, X0, #3
        (host-wmem-write32 (+ base2 #x20) #xD65F03C0) ; RET (returns to stop2)
        ;; Cold prime with fast content-ID
        (rec-reset)
        (rec-a64-disc-begin)
        (rec-a64-disc-seed base2 base2 end2)
        (rec-a64-disc-set-content-id cid0 cid1 cid2 cid3)
        (rec-a64-disc-pretranslate base2 end2 64)
        (let ((lcid0 *rec-aot-cache-loaded*)
              (scid0 *rec-aot-cache-saved*))
          (declare (type u64 lcid0 scid0))
          ;; Mutate unexecuted padding word: warm load with SAME content-ID MUST still hit (proving .text re-hash skipped!)
          (host-wmem-write32 (+ base2 #x0C) #x91000400)
          (rec-reset)
          (rec-a64-disc-begin)
          (rec-a64-disc-seed base2 base2 end2)
          (rec-a64-disc-set-content-id cid0 cid1 cid2 cid3)
          (let ((n (rec-a64-disc-pretranslate base2 end2 64))
                (nb-cid (rec-a64-disc-nblocks)))
            (declare (type u32 n nb-cid))
            (host-write-string "aot-cid warm: ") (host-write-udec n) (host-write-string " blocks stored") (host-newline)
            (when (and (> scid0 0) (<= *rec-aot-cache-loaded* lcid0))
              (host-write-string "FAIL aot-cid warm missed (re-hashed .text?)") (host-newline))
            (when (and (> *rec-aot-cache-loaded* lcid0) (/= nb-cid 1))
              (host-write-string "FAIL aot-cid warm ran CFG nb=") (host-write-udec nb-cid) (host-newline)))
          ;; Restore padding word and execute both paths: 0 runtime compiles + bit-exact parity!
          (host-wmem-write32 (+ base2 #x0C) #xD503201F)
          (dotimes (path 2)
            (let ((b0 *rec-blocks*) (na 0) (nb 0) (x1 (if (= path 0) 0 1)))
              (declare (type u64 b0) (type u32 na nb x1))
              (hot-zero-cpu *ha* base2)
              (setf (aref (isa.a64::a64-x *ha*) 0) 10
                    (aref (isa.a64::a64-x *ha*) 1) x1
                    (aref (isa.a64::a64-x *ha*) 30) stop2
                    (aref (isa.a64::a64-x *ha*) 31) (+ +hot-data+ #x4000))
              (setq na (a64-run *ha* stop2 200))
              (hot-zero-cpu *hb* base2)
              (setf (aref (isa.a64::a64-x *hb*) 0) 10
                    (aref (isa.a64::a64-x *hb*) 1) x1
                    (aref (isa.a64::a64-x *hb*) 30) stop2
                    (aref (isa.a64::a64-x *hb*) 31) (+ +hot-data+ #x4000))
              (setq nb (rec-run *hb* stop2 200))
              (unless (and (= na nb) (hot-same-p *ha* *hb*))
                (host-write-string "FAIL aot-cid DIFFER path=") (host-write-udec path) (host-newline))
              (host-write-string "aot-cid warm path ") (host-write-udec path) (host-write-string ": ")
              (host-write-udec (- *rec-blocks* b0)) (host-write-string " compiled when reached") (host-newline)))
          ;; Read-only invalidation checks (kit-override = real kit disables saving so negative probes stay deterministic)
          (let ((lcid1 *rec-aot-cache-loaded*))
            (declare (type u64 lcid1))
            (setq *rec-aot-cache-kit-override* (rec-aot-disk-kit))
            ;; (a) Different content-ID must miss
            (rec-reset)
            (rec-a64-disc-begin)
            (rec-a64-disc-seed base2 base2 end2)
            (rec-a64-disc-set-content-id cid0 cid1 cid2 (logxor cid3 1))
            (rec-a64-disc-pretranslate base2 end2 64)
            (when (> *rec-aot-cache-loaded* lcid1)
              (host-write-string "FAIL aot-cid diff-id hit") (host-newline))
            ;; (b) Raw .text hash mode (no content-ID) must not collide with content-ID key
            (rec-reset)
            (rec-a64-disc-begin)
            (rec-a64-disc-seed base2 base2 end2)
            (rec-a64-disc-pretranslate base2 end2 64)
            (when (> *rec-aot-cache-loaded* lcid1)
              (host-write-string "FAIL aot-cid domain-sep hit") (host-newline))
            ;; (c) Different initial seed list with same content-ID must miss
            (rec-reset)
            (rec-a64-disc-begin)
            (rec-a64-disc-seed base2 base2 end2)
            (rec-a64-disc-seed (+ base2 #x10) base2 end2)
            (rec-a64-disc-set-content-id cid0 cid1 cid2 cid3)
            (rec-a64-disc-pretranslate base2 end2 64)
            (when (> *rec-aot-cache-loaded* lcid1)
              (host-write-string "FAIL aot-cid diff-seed hit") (host-newline))
            (setq *rec-aot-cache-kit-override* 0))))
      ;; 1c. Different kit digest with identical .text MUST miss (never load stale machine code across kit rebuilds)
      (let ((lkit *rec-aot-cache-loaded*))
        (declare (type u64 lkit))
        (rec-reset)
        (setq *rec-aot-cache-kit-override* (logxor (rec-aot-disk-kit) #x1111111111111111))
        (rec-a64-disc-begin)
        (rec-a64-disc-seed base base end)
        (rec-a64-disc-pretranslate base end 64)
        (setq *rec-aot-cache-kit-override* 0)
        (when (> *rec-aot-cache-loaded* lkit)
          (host-write-string "FAIL aot-cache different-kit hit") (host-newline)))
      ;; 2. 1-word .text tamper test: change ADD X0, X0, #4 (#x91001000) -> ADD X0, X0, #9 (#x91002400)
      ;;    Must cleanly miss the old cache key, recompile new code, and match interpreter bit-exact!
      (host-wmem-write32 (+ base #x24) #x91002400)
      (rec-reset)
      (rec-a64-disc-begin)
      (rec-a64-disc-seed base base end)
      (rec-a64-disc-pretranslate base end 64)
      (hot-zero-cpu *ha* base)
      (setf (aref (isa.a64::a64-x *ha*) 0) 10
            (aref (isa.a64::a64-x *ha*) 1) 3
            (aref (isa.a64::a64-x *ha*) 31) (+ +hot-data+ #x4000))
      (a64-run *ha* +hot-none+ 200)
      (hot-zero-cpu *hb* base)
      (setf (aref (isa.a64::a64-x *hb*) 0) 10
            (aref (isa.a64::a64-x *hb*) 1) 3
            (aref (isa.a64::a64-x *hb*) 31) (+ +hot-data+ #x4000))
      (rec-run *hb* +hot-none+ 200)
      (unless (hot-same-p *ha* *hb*)
        (host-write-string "FAIL aot-cache tamper DIFFER") (host-newline))
      ;; 3. Truncated / corrupt blob buffer rejection test
      (rec-reset)
      (rec-aot-put-u32 0 #xDEADBEEF)
      (unless (= (rec-aot-cache-load-buf 64 4 64 0) 0)
        (host-write-string "FAIL aot-cache bad magic accepted") (host-newline))
      (rec-aot-put-u32 0 +rec-aot-blob-magic+)
      (rec-aot-put-u32 4 +rec-aot-blob-ver+)
      (rec-aot-put-u32 8 1)
      (rec-aot-put-u32 12 (the u32 (rec-fm-active-p)))
      (unless (= (rec-aot-cache-load-buf 24 4 64 0) 0)
        (host-write-string "FAIL aot-cache truncated header accepted") (host-newline))
      ;; Corrupt cell-imm < rec-word-bytes (would underflow (- imm-pos w) without guard)
      (rec-aot-put-u64 16 base)
      (rec-aot-put-u32 24 1)
      (rec-aot-put-u32 28 0)
      (rec-aot-put-u32 32 16)
      (rec-aot-put-u64 36 1)
      (rec-aot-put-u32 44 1) ; invalid cell-imm = 1 < 8
      (rec-aot-put-u32 48 +code-full+)
      (rec-aot-put-u32 52 0)
      (rec-aot-put-u32 56 +code-full+)
      (rec-aot-put-u64 60 0)
      (rec-aot-put-u64 68 0)
      (rec-aot-put-u32 76 1)
      (unless (= (rec-aot-cache-load-buf 96 4 64 0) 0)
        (host-write-string "FAIL aot-cache underflow cell-imm accepted") (host-newline))
      ;; Corrupt need-cell=1 with cell-imm=0 (would underflow (- 0 imm64-bytes) without guard)
      (rec-aot-put-u32 44 0)
      (unless (= (rec-aot-cache-load-buf 96 4 64 0) 0)
        (host-write-string "FAIL aot-cache zero cell-imm with need-cell=1 accepted") (host-newline))
      ;; Crafted djmp in [#xFFFFFFFB..#xFFFFFFFE] (would wrap (+ djmp 5) without (>= djmp clen))
      (rec-aot-put-u32 44 16)
      (rec-aot-put-u32 48 #xFFFFFFFD)
      (unless (= (rec-aot-cache-load-buf 96 4 64 0) 0)
        (host-write-string "FAIL aot-cache wrap djmp accepted") (host-newline))))
  ;; Forward-skip diamond region differential test (all-taken, all-not-taken, alternating 50/50,
  ;; tight budget truncation, SMC os-code-gone inside Arm & Join, exact na == nb & *rec-regions* > 0):
  (let* ((base (+ +pt-org+ #x200)))
    (declare (type u64 base))
    (host-wmem-write32 (+ base #x00) #x92400022) ; AND X2, X1, #1
    (host-wmem-write32 (+ base #x04) #xB5000082) ; CBNZ X2, +16 (#x14)
    (host-wmem-write32 (+ base #x08) #x91002800) ; ADD X0, X0, #10
    (host-wmem-write32 (+ base #x0C) #x91000463) ; ADD X3, X3, #1
    (host-wmem-write32 (+ base #x10) #xCA030000) ; EOR X0, X0, X3
    (host-wmem-write32 (+ base #x14) #x91000400) ; ADD X0, X0, #1
    (host-wmem-write32 (+ base #x18) #xD1000421) ; SUB X1, X1, #1
    (host-wmem-write32 (+ base #x1C) #xB5FFFF21) ; CBNZ X1, -28 (#x00)
    (host-wmem-write32 (+ base #x20) #xD4200000) ; BRK #0
    (rec-reset)
    (let ((r0 *rec-regions*))
      (declare (type u64 r0))
      (dotimes (case-i 4)
        (let ((x1 (case case-i (0 20) (1 1) (2 2) (t 6)))
              (bud (if (= case-i 3) 3 500))
              (na 0) (nb 0))
          (declare (type u32 x1 bud na nb))
          (hot-zero-cpu *ha* base)
          (setf (aref (isa.a64::a64-x *ha*) 0) 7
                (aref (isa.a64::a64-x *ha*) 1) x1
                (aref (isa.a64::a64-x *ha*) 3) 5)
          (setq na (a64-run *ha* +hot-none+ 500))
          (hot-zero-cpu *hb* base)
          (setf (aref (isa.a64::a64-x *hb*) 0) 7
                (aref (isa.a64::a64-x *hb*) 1) x1
                (aref (isa.a64::a64-x *hb*) 3) 5)
          (loop
            (when (or (/= (isa.a64::a64-exc *hb*) 0) (>= nb 500)) (return))
            (setq nb (+ nb (rec-run *hb* +hot-none+ bud))))
          (unless (and (= na nb) (hot-same-p *ha* *hb*))
            (host-write-string "FAIL diamond DIFFER case=") (host-write-udec case-i)
            (host-write-string " na=") (host-write-udec na) (host-write-string " nb=") (host-write-udec nb)
            (host-newline))))
      (when (<= *rec-regions* r0)
        (host-write-string "FAIL diamond *rec-regions* did not increment") (host-newline)))
    ;; SMC os-code-gone inside Arm (#x08) and inside Join (#x14) must invalidate the diamond block!
    (host-wmem-write32 (+ base #x08) #x91005000) ; Arm[0]: ADD X0, X0, #20
    (os.horizon.kernel::os-code-gone (+ base #x08) 4)
    (when (/= *rec-stale* 0) (rec-drop-stale))
    (host-wmem-write32 (+ base #x14) #x91000C00) ; Join[0]: ADD X0, X0, #3
    (os.horizon.kernel::os-code-gone (+ base #x14) 4)
    (when (/= *rec-stale* 0) (rec-drop-stale))
    (let ((na 0) (nb 0))
      (declare (type u32 na nb))
      (hot-zero-cpu *ha* base)
      (setf (aref (isa.a64::a64-x *ha*) 0) 7 (aref (isa.a64::a64-x *ha*) 1) 10 (aref (isa.a64::a64-x *ha*) 3) 5)
      (setq na (a64-run *ha* +hot-none+ 500))
      (hot-zero-cpu *hb* base)
      (setf (aref (isa.a64::a64-x *hb*) 0) 7 (aref (isa.a64::a64-x *hb*) 1) 10 (aref (isa.a64::a64-x *hb*) 3) 5)
      (setq nb (rec-run *hb* +hot-none+ 500))
      (unless (and (= na nb) (hot-same-p *ha* *hb*))
        (host-write-string "FAIL diamond SMC DIFFER") (host-newline)))
    ;; Early-exit in Join without fault map (page-crossing LDR X4, [X5] bailing out to interpreter):
    ;; Both taken (skip Arm -> retire Head only before bail) and fall-through (Head+Arm before bail)
    ;; MUST report exact retired count na == nb and bit-exact state!
    (let* ((ebase (+ +pt-org+ #x300))
           (r0 *rec-regions*))
      (declare (type u64 ebase r0))
      (host-wmem-write32 (+ ebase #x00) #x92400022) ; AND X2, X1, #1
      (host-wmem-write32 (+ ebase #x04) #xB5000082) ; CBNZ X2, +16 (#x14)
      (host-wmem-write32 (+ ebase #x08) #x91002800) ; ADD X0, X0, #10 (Arm[0])
      (host-wmem-write32 (+ ebase #x0C) #x91000463) ; ADD X3, X3, #1  (Arm[1])
      (host-wmem-write32 (+ ebase #x10) #xCA030000) ; EOR X0, X0, X3  (Arm[2])
      (host-wmem-write32 (+ ebase #x14) #xF94000A4) ; LDR X4, [X5]    (Join[0]: page-crossing bail!)
      (host-wmem-write32 (+ ebase #x18) #x91000400) ; ADD X0, X0, #1  (Join[1])
      (host-wmem-write32 (+ ebase #x1C) #x14000001) ; B +4 (#x20)     (Join[2]: ends Join natively)
      (host-wmem-write32 (+ ebase #x20) #xD4200000) ; BRK #0
      (host-wmem-write64 (+ +hot-data+ #xFF8) #x0123456789ABCDEF)
      (host-wmem-write64 (+ +hot-data+ #x1000) #xFEDCBA9876543210)
      (rec-reset)
      (dotimes (taken 2)
        (let ((na 0) (nb 0))
          (declare (type u32 na nb))
          (hot-zero-cpu *ha* ebase)
          (setf (aref (isa.a64::a64-x *ha*) 0) 7
                (aref (isa.a64::a64-x *ha*) 1) taken
                (aref (isa.a64::a64-x *ha*) 3) 5
                (aref (isa.a64::a64-x *ha*) 5) (+ +hot-data+ #xFFD))
          (setq na (a64-run *ha* +hot-none+ 20))
          (hot-zero-cpu *hb* ebase)
          (setf (aref (isa.a64::a64-x *hb*) 0) 7
                (aref (isa.a64::a64-x *hb*) 1) taken
                (aref (isa.a64::a64-x *hb*) 3) 5
                (aref (isa.a64::a64-x *hb*) 5) (+ +hot-data+ #xFFD))
          (loop
            (when (or (/= (isa.a64::a64-exc *hb*) 0) (>= nb 20)) (return))
            (setq nb (+ nb (rec-run *hb* +hot-none+ 20))))
          (unless (and (= na nb) (hot-same-p *ha* *hb*))
            (host-write-string "FAIL diamond early-exit DIFFER taken=") (host-write-udec taken)
            (host-write-string " na=") (host-write-udec na) (host-write-string " nb=") (host-write-udec nb)
            (host-newline))))
      (when (<= *rec-regions* r0)
        (host-write-string "FAIL diamond early-exit *rec-regions* did not increment") (host-newline))))
  nil)

(defmacro define-feat-idiom-words ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields)))
    `(progn
       ;; Pure-ALU self-loop (4 insns, no store): Pass-1 *rec-blk-feats* must gate out idiom matching (0 probes)
       (declaim (type (simple-array u32 (5)) *alu-loop-words* *id-copy-words* *id-st-before-ld-words* *id-preinc-fill-words*)
                (type (simple-array u32 (4)) *id-fill-words* *id-w32-fill-words*))
       (defparameter *alu-loop-words*
         (make-array 5 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::add-addsub-shift-64 :rd 0 :rn 0 :rm 1 :shift 0 :imm6 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 7 :sh 0)
                                               ,(w 'isa.a64::sub-addsub-imm-64 :rd 2 :rn 2 :imm12 1 :sh 0)
                                               ,(w 'isa.a64::cbnz-64 :rt 2 :imm19 (ldb (byte 19 2) -12))
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; A64 self-loop memcpy (4 insns + brk): must pass *rec-blk-feats* gate and emit vector idiom fast-path
       (defparameter *id-copy-words*
         (make-array 5 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::ldrb-post :rt 3 :rn 1 :imm9 1)
                                               ,(w 'isa.a64::strb-post :rt 3 :rn 0 :imm9 1)
                                               ,(w 'isa.a64::sub-addsub-imm-64 :rd 2 :rn 2 :imm12 1 :sh 0)
                                               ,(w 'isa.a64::cbnz-64 :rt 2 :imm19 (ldb (byte 19 2) -12))
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; A64 self-loop memset (3 insns + brk): must pass *rec-blk-feats* gate and emit vector idiom fast-path
       (defparameter *id-fill-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::strb-post :rt 1 :rn 0 :imm9 1)
                                               ,(w 'isa.a64::sub-addsub-imm-64 :rd 2 :rn 2 :imm12 1 :sh 0)
                                               ,(w 'isa.a64::cbnz-64 :rt 2 :imm19 (ldb (byte 19 2) -8))
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; Regression 1: 32-bit W2 counter loop with non-zero upper 32 bits in X2 -> must NOT match as 64-bit idiom
       (defparameter *id-w32-fill-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::strb-post :rt 1 :rn 0 :imm9 1)
                                               ,(w 'isa.a64::sub-addsub-imm-32 :rd 2 :rn 2 :imm12 1 :sh 0)
                                               ,(w 'isa.a64::cbnz-32 :rt 2 :imm19 (ldb (byte 19 2) -8))
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; Regression 2: store-before-load (NOT memcpy) -> must NOT match as copy idiom
       (defparameter *id-st-before-ld-words*
         (make-array 5 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::strb-post :rt 3 :rn 0 :imm9 1)
                                               ,(w 'isa.a64::ldrb-post :rt 3 :rn 1 :imm9 1)
                                               ,(w 'isa.a64::sub-addsub-imm-64 :rd 2 :rn 2 :imm12 1 :sh 0)
                                               ,(w 'isa.a64::cbnz-64 :rt 2 :imm19 (ldb (byte 19 2) -12))
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; Regression 3: separate pre-inc (ADD X0, X0, #1 BEFORE STRB W1, [X0]) -> must write [dst+1..dst+cnt]
       (defparameter *id-preinc-fill-words*
         (make-array 5 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 0 :imm12 1 :sh 0)
                                               ,(w 'isa.a64::strb-uimm :rt 1 :rn 0 :imm12 0)
                                               ,(w 'isa.a64::sub-addsub-imm-64 :rd 2 :rn 2 :imm12 1 :sh 0)
                                               ,(w 'isa.a64::cbnz-64 :rt 2 :imm19 (ldb (byte 19 2) -12))
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; Feature-bit probe: ADRP (+rec-feat-pc-const+) + LDR (+rec-feat-load+) + ADDS (+rec-feat-flag-write+) + BRK
       (declaim (type (simple-array u32 (4)) *feat-probe-words*))
       (defparameter *feat-probe-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 8 :immlo 0 :immhi 0)
                                               ,(w 'isa.a64::ldr-64-uimm :rt 9 :rn 8 :imm12 0)
                                               ,(w 'isa.a64::adds-addsub-imm-64 :rd 10 :rn 9 :imm12 1 :sh 0)
                                               ,(w 'isa.a64::brk :imm16 0)))))))

(define-feat-idiom-words)

(defun run-blk-feat-and-idiom ()
  "verify O(1) Pass-1 *rec-blk-feats* idiom gating on pure-ALU self-loop and guarded A64 copy/fill fast-path"
  ;; 1. Pure-ALU self-loop: 0 idiom probes, bit-exact parity
  (rec-reset)
  (dotimes (i 5) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *alu-loop-words* i)))
  (let ((p0 *rec-idiom-probes*) (ib0 *rec-idiom-blocks*) (na 0) (nb 0))
    (declare (type u64 p0 ib0) (type u32 na nb))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (aref (isa.a64::a64-x *ha*) 0) 13
          (aref (isa.a64::a64-x *ha*) 1) 29
          (aref (isa.a64::a64-x *ha*) 2) 40)
    (setq na (a64-run *ha* +hot-none+ 1000))
    (hot-zero-cpu *hb* +hot-org+)
    (setf (aref (isa.a64::a64-x *hb*) 0) 13
          (aref (isa.a64::a64-x *hb*) 1) 29
          (aref (isa.a64::a64-x *hb*) 2) 40)
    (setq nb (rec-run *hb* +hot-none+ 1000))
    (when (or (/= na nb) (not (hot-same-p *ha* *hb*))
              (/= (- *rec-idiom-probes* p0) 0)
              (/= (- *rec-idiom-blocks* ib0) 0))
      (host-write-string "FAIL alu-loop gating: probes=") (host-write-udec (- *rec-idiom-probes* p0))
      (host-write-string " blocks=") (host-write-udec (- *rec-idiom-blocks* ib0))
      (host-newline)
      (return-from run-blk-feat-and-idiom nil)))
  ;; 2. A64 self-loop memcpy (cnt=97, full + small budget): triggers idiom fast-path & bit-exact parity
  (let ((src (+ +hot-data+ #x400)) (dst (+ +hot-data+ #x600)) (cnt 97))
    (declare (type u64 src dst) (type u32 cnt))
    (rec-reset)
    (dotimes (i 5) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *id-copy-words* i)))
    (dotimes (j 128)
      (host-wmem-write8 (+ src j) (logand (+ (* j 17) 5) #xFF))
      (host-wmem-write8 (+ dst j) #xAA))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (aref (isa.a64::a64-x *ha*) 0) dst
          (aref (isa.a64::a64-x *ha*) 1) src
          (aref (isa.a64::a64-x *ha*) 2) cnt)
    (let ((na (a64-run *ha* +hot-none+ 10000))
          (ref-ok t)
          (ib0 *rec-idiom-blocks*))
      (declare (type u32 na) (type u64 ib0))
      (dotimes (j 128)
        (host-wmem-write8 (+ dst j) #xAA))
      (hot-zero-cpu *hb* +hot-org+)
      (setf (aref (isa.a64::a64-x *hb*) 0) dst
            (aref (isa.a64::a64-x *hb*) 1) src
            (aref (isa.a64::a64-x *hb*) 2) cnt)
      (let ((nb (rec-run *hb* +hot-none+ 10000)))
        (declare (type u32 nb))
        (dotimes (j 128)
          (let ((want (if (< j cnt) (logand (+ (* j 17) 5) #xFF) #xAA)))
            (unless (= (host-wmem-read8 (+ dst j)) want) (setq ref-ok nil))))
        (when (or (/= na nb) (not ref-ok) (not (hot-same-p *ha* *hb*))
                  (= (- *rec-idiom-blocks* ib0) 0))
          (host-write-string "FAIL a64 copy idiom: blocks=") (host-write-udec (- *rec-idiom-blocks* ib0))
          (host-write-string " same=") (host-write-udec (if (and ref-ok (hot-same-p *ha* *hb*)) 1 0))
          (host-newline)
          (return-from run-blk-feat-and-idiom nil)))))
  ;; 3. A64 self-loop memset (cnt=83): triggers idiom fast-path & bit-exact parity
  (let ((dst (+ +hot-data+ #x800)) (cnt 83))
    (declare (type u64 dst) (type u32 cnt))
    (rec-reset)
    (dotimes (i 4) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *id-fill-words* i)))
    (dotimes (j 128) (host-wmem-write8 (+ dst j) #x55))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (aref (isa.a64::a64-x *ha*) 0) dst
          (aref (isa.a64::a64-x *ha*) 1) #x3C
          (aref (isa.a64::a64-x *ha*) 2) cnt)
    (let ((na (a64-run *ha* +hot-none+ 10000))
          (ref-ok t)
          (ib0 *rec-idiom-blocks*))
      (declare (type u32 na) (type u64 ib0))
      (dotimes (j 128) (host-wmem-write8 (+ dst j) #x55))
      (hot-zero-cpu *hb* +hot-org+)
      (setf (aref (isa.a64::a64-x *hb*) 0) dst
            (aref (isa.a64::a64-x *hb*) 1) #x3C
            (aref (isa.a64::a64-x *hb*) 2) cnt)
      (let ((nb (rec-run *hb* +hot-none+ 10000)))
        (declare (type u32 nb))
        (dotimes (j 128)
          (let ((want (if (< j cnt) #x3C #x55)))
            (unless (= (host-wmem-read8 (+ dst j)) want) (setq ref-ok nil))))
        (when (or (/= na nb) (not ref-ok) (not (hot-same-p *ha* *hb*))
                  (= (- *rec-idiom-blocks* ib0) 0))
          (host-write-string "FAIL a64 fill idiom: blocks=") (host-write-udec (- *rec-idiom-blocks* ib0))
          (host-write-string " same=") (host-write-udec (if (and ref-ok (hot-same-p *ha* *hb*)) 1 0))
          (host-newline)
          (return-from run-blk-feat-and-idiom nil)))))
  ;; 4. Regression 1: 32-bit W2 loop with X2 = #x100000020 (W2 = 32) must NOT emit 64-bit idiom or corrupt past 32B
  (let ((dst (+ +hot-data+ #xA00)))
    (declare (type u64 dst))
    (rec-reset)
    (dotimes (i 4) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *id-w32-fill-words* i)))
    (dotimes (j 128) (host-wmem-write8 (+ dst j) #x77))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (aref (isa.a64::a64-x *ha*) 0) dst
          (aref (isa.a64::a64-x *ha*) 1) #x42
          (aref (isa.a64::a64-x *ha*) 2) #x100000020)
    (let ((na (a64-run *ha* +hot-none+ 10000))
          (ref-ok t)
          (ib0 *rec-idiom-blocks*))
      (declare (type u32 na) (type u64 ib0))
      (dotimes (j 128) (host-wmem-write8 (+ dst j) #x77))
      (hot-zero-cpu *hb* +hot-org+)
      (setf (aref (isa.a64::a64-x *hb*) 0) dst
            (aref (isa.a64::a64-x *hb*) 1) #x42
            (aref (isa.a64::a64-x *hb*) 2) #x100000020)
      (let ((nb (rec-run *hb* +hot-none+ 10000)))
        (declare (type u32 nb))
        (dotimes (j 128)
          (let ((want (if (< j 32) #x42 #x77)))
            (unless (= (host-wmem-read8 (+ dst j)) want) (setq ref-ok nil))))
        (when (or (/= na nb) (not ref-ok) (not (hot-same-p *ha* *hb*))
                  (/= (- *rec-idiom-blocks* ib0) 0))
          (host-write-string "FAIL a64 w32 fill regression: blocks=") (host-write-udec (- *rec-idiom-blocks* ib0))
          (host-write-string " same=") (host-write-udec (if (and ref-ok (hot-same-p *ha* *hb*)) 1 0))
          (host-newline)
          (return-from run-blk-feat-and-idiom nil)))))
  ;; 5. Regression 2: store-before-load must NOT match as memcpy
  (let ((src (+ +hot-data+ #xC00)) (dst (+ +hot-data+ #xE00)) (cnt 40))
    (declare (type u64 src dst) (type u32 cnt))
    (rec-reset)
    (dotimes (i 5) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *id-st-before-ld-words* i)))
    (dotimes (j 64)
      (host-wmem-write8 (+ src j) (logand (+ (* j 3) 1) #xFF))
      (host-wmem-write8 (+ dst j) #x99))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (aref (isa.a64::a64-x *ha*) 0) dst
          (aref (isa.a64::a64-x *ha*) 1) src
          (aref (isa.a64::a64-x *ha*) 2) cnt
          (aref (isa.a64::a64-x *ha*) 3) #xEE)
    (let ((na (a64-run *ha* +hot-none+ 10000))
          (ib0 *rec-idiom-blocks*)
          (b0 (host-wmem-read8 dst))
          (b1 (host-wmem-read8 (+ dst 1))))
      (declare (type u32 na) (type u64 ib0) (type u8 b0 b1))
      (dotimes (j 64) (host-wmem-write8 (+ dst j) #x99))
      (hot-zero-cpu *hb* +hot-org+)
      (setf (aref (isa.a64::a64-x *hb*) 0) dst
            (aref (isa.a64::a64-x *hb*) 1) src
            (aref (isa.a64::a64-x *hb*) 2) cnt
            (aref (isa.a64::a64-x *hb*) 3) #xEE)
      (let ((nb (rec-run *hb* +hot-none+ 10000)))
        (declare (type u32 nb))
        (when (or (/= na nb) (not (hot-same-p *ha* *hb*))
                  (/= (host-wmem-read8 dst) b0) (/= (host-wmem-read8 (+ dst 1)) b1)
                  (/= (- *rec-idiom-blocks* ib0) 0))
          (host-write-string "FAIL a64 st-before-ld regression: blocks=") (host-write-udec (- *rec-idiom-blocks* ib0))
          (host-newline)
          (return-from run-blk-feat-and-idiom nil)))))
  ;; 6. Regression 3: separate pre-inc fill (ADD X0, X0, #1 before STRB W1, [X0]) -> [dst] untouched, [dst+1..dst+cnt] filled
  (let ((dst (+ +hot-data+ #x1000)) (cnt 48))
    (declare (type u64 dst) (type u32 cnt))
    (rec-reset)
    (dotimes (i 5) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *id-preinc-fill-words* i)))
    (dotimes (j 64) (host-wmem-write8 (+ dst j) #x66))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (aref (isa.a64::a64-x *ha*) 0) dst
          (aref (isa.a64::a64-x *ha*) 1) #x5A
          (aref (isa.a64::a64-x *ha*) 2) cnt)
    (let ((na (a64-run *ha* +hot-none+ 10000))
          (ref-ok t)
          (ib0 *rec-idiom-blocks*))
      (declare (type u32 na) (type u64 ib0))
      (dotimes (j 64) (host-wmem-write8 (+ dst j) #x66))
      (hot-zero-cpu *hb* +hot-org+)
      (setf (aref (isa.a64::a64-x *hb*) 0) dst
            (aref (isa.a64::a64-x *hb*) 1) #x5A
            (aref (isa.a64::a64-x *hb*) 2) cnt)
      (let ((nb (rec-run *hb* +hot-none+ 10000)))
        (declare (type u32 nb))
        (dotimes (j 64)
          (let ((want (if (and (>= j 1) (<= j cnt)) #x5A #x66)))
            (unless (= (host-wmem-read8 (+ dst j)) want) (setq ref-ok nil))))
        (when (or (/= na nb) (not ref-ok) (not (hot-same-p *ha* *hb*))
                  (= (- *rec-idiom-blocks* ib0) 0))
          (host-write-string "FAIL a64 preinc fill regression: blocks=") (host-write-udec (- *rec-idiom-blocks* ib0))
          (host-newline)
          (return-from run-blk-feat-and-idiom nil)))))
  ;; 7. Verify +rec-feat-load+, +rec-feat-flag-write+, and +rec-feat-pc-const+ are actually set in Pass 1
  (rec-reset)
  (dotimes (i 4) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *feat-probe-words* i)))
  (hot-zero-cpu *hb* +hot-org+)
  (rec-run *hb* +hot-none+ 100)
  (let ((want (logior +rec-feat-load+ +rec-feat-flag-write+ +rec-feat-pc-const+)))
    (declare (type u32 want))
    (unless (= (logand *rec-blk-feats* want) want)
      (host-write-string "FAIL blk-feats live bits: got=") (host-write-udec *rec-blk-feats*)
      (host-write-string " want-mask=") (host-write-udec want)
      (host-newline)
      (return-from run-blk-feat-and-idiom nil)))
  t)

;;; ---- Program 4: Direct-jmp known-PC BL/B chaining + unlink/relink on os-code-gone ----

(defmacro define-dlink-words ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))
         (rel (from to bits) (ldb (byte bits 0) (- to from))))
    (let ((words
            (list (w 'isa.a64::movz-64 :rd 19 :imm16 80 :hw 0)               ; 0: x19 = 80
                  (w 'isa.a64::movz-64 :rd 10 :imm16 0 :hw 0)                ; 1: x10 = 0
                  (w 'isa.a64::bl :imm26 (rel 2 6 26))                       ; 2: loop: bl callee
                  (w 'isa.a64::sub-addsub-imm-64 :rd 19 :rn 19 :imm12 1 :sh 0) ; 3: sub x19, x19, #1
                  (w 'isa.a64::cbnz-64 :rt 19 :imm19 (rel 4 2 19))           ; 4: cbnz x19, loop
                  (w 'isa.a64::brk :imm16 0)                                 ; 5: brk #0
                  (w 'isa.a64::add-addsub-imm-64 :rd 10 :rn 10 :imm12 3 :sh 0) ; 6: callee: add x10, x10, #3
                  (w 'isa.a64::ret :rn 30)))                                 ; 7: ret
          (alt (w 'isa.a64::add-addsub-imm-64 :rd 10 :rn 10 :imm12 7 :sh 0)))
      `(progn
         (defconstant +dlink-nwords+ ,(length words))
         (defconstant +dlink-callee-alt+ ,alt)
         (declaim (type (simple-array u32 (,(length words))) *dlink-words*))
         (defparameter *dlink-words*
           (make-array ,(length words) :element-type '(unsigned-byte 32)
                       :initial-contents ',words))))))

(define-dlink-words)

(defun dlink-load (callee-word)
  (declare (type u32 callee-word))
  (dotimes (i +dlink-nwords+)
    (host-wmem-write32 (+ +hot-org+ (* 4 i)) (if (= i 6) callee-word (aref *dlink-words* i))))
  nil)

(defun run-dlink (label budget)
  (declare (type u32 budget))
  (let ((na 0) (nb 0) (over 0) (e0 (host-rec-count +rec-count-entered+)))
    (declare (type u32 na nb over) (type u64 e0))
    (hot-zero-cpu *ha* +hot-org+)
    (setq na (a64-run *ha* +hot-none+ 10000))
    (hot-zero-cpu *hb* +hot-org+)
    (loop
      (when (or (/= (isa.a64::a64-exc *hb*) 0) (>= nb 10000)) (return))
      (let ((step (rec-run *hb* +hot-none+ budget)))
        (declare (type u32 step))
        (when (> step budget) (setq over (+ over 1)))
        (setq nb (+ nb step))))
    (host-write-string label)
    (host-write-string ": ") (host-write-dec na)
    (host-write-string " run, x10 ") (host-write-udec (aref (isa.a64::a64-x *hb*) 10))
    (host-write-string ", entered ") (host-write-udec (- (host-rec-count +rec-count-entered+) e0))
    (host-write-string (if (and (= na nb) (= over 0) (hot-same-p *ha* *hb*)) " same" " DIFFER"))
    (host-newline)))

(defun dlink-load-6 ()
  "replace the 2-insn callee at +24 with a 6-insn callee (5x add x10, #1 + ret) for tight-budget 2->6 test"
  (let ((add1 (aref *dlink-words* 6))
        (retw (aref *dlink-words* 7)))
    (declare (type u32 add1 retw))
    (dotimes (i 5)
      (host-wmem-write32 (+ +hot-org+ 24 (* 4 i)) add1))
    (host-wmem-write32 (+ +hot-org+ 44) retw))
  nil)

(defmacro define-cfold-words ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields)))
    `(progn
       ;; 1. ADRP X8, +0x1000; ADD X9, X8, #0x123; ADD X11, X8, X8; BRK #0 -> folds ADD X9 into immediate MOV
       ;; 1b. Same 4 insns with ADD X9, X16, #0x123 (X16 not const/aliased, disp32 offset) -> must load X16 + add, larger code!
       (declaim (type (simple-array u32 (4)) *cf-pair-words* *cf-nofold-words* *cf-break-words*
                                             *cf-self-words* *cf-spchain-words*)
                (type (simple-array u32 (3)) *cf-zreg-words* *cf-w32-words*))
       (defparameter *cf-pair-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 8 :immlo 1 :immhi 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 9 :rn 8 :imm12 #x123 :sh 0)
                                               ,(w 'isa.a64::add-addsub-shift-64 :rd 11 :rn 8 :rm 8 :shift 0 :imm6 0)
                                               ,(w 'isa.a64::brk :imm16 0))))
       (defparameter *cf-nofold-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 8 :immlo 1 :immhi 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 9 :rn 16 :imm12 #x123 :sh 0)
                                               ,(w 'isa.a64::add-addsub-shift-64 :rd 11 :rn 8 :rm 8 :shift 0 :imm6 0)
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; 2. ADRP X8, +0x1000; ADD X8, X8, X10; ADD X9, X8, #0x123; BRK #0 -> intervening write invalidates fold!
       (defparameter *cf-break-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 8 :immlo 1 :immhi 0)
                                               ,(w 'isa.a64::add-addsub-shift-64 :rd 8 :rn 8 :rm 10 :shift 0 :imm6 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 9 :rn 8 :imm12 #x123 :sh 0)
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; 3. ADRP X31, +0x1000 (XZR discard); ADD X9, SP(31), #0x123; BRK #0 -> must NOT fold X31/SP!
       (defparameter *cf-zreg-words*
         (make-array 3 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 31 :immlo 1 :immhi 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 9 :rn 31 :imm12 #x123 :sh 0)
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; 4. Negative ADRP X8, -0x20000 (nonzero upper 32 bits) + narrow ADD W9, W8, #0x123 -> must NOT fold!
       (defparameter *cf-w32-words*
         (make-array 3 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 8 :immlo 0 :immhi #x7FFF8)
                                               ,(w 'isa.a64::add-addsub-imm-32 :rd 9 :rn 8 :imm12 #x123 :sh 0)
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; 5. Chained self-updating ADD X8, X8, #0x123; ADD X8, X8, #0 -> 2 chained folds, bit-exact!
       (defparameter *cf-self-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 8 :immlo 1 :immhi 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 8 :rn 8 :imm12 #x123 :sh 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 8 :rn 8 :imm12 0 :sh 0)
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; 6. Chained ADD SP, X8, #0x10; ADD X9, SP, #0x20 -> 2 chained folds through real SP, bit-exact!
       (defparameter *cf-spchain-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 8 :immlo 1 :immhi 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 31 :rn 8 :imm12 #x10 :sh 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 9 :rn 31 :imm12 #x20 :sh 0)
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; 7. Interleaved 2-register constant-base ADRP/ADD/LDR + selective invalidation:
       ;;    ADRP X8, +0x1000; ADRP X11, +0x2000; ADD X9, X8, #0x123 (fold 1);
       ;;    LDR X12, [X11, #0] (invalidates only X12); ADD X13, X11, #0x456 (fold 2);
       ;;    ADD X8, X8, X12 (invalidates only X8); ADD X14, X8, #0x10 (no fold);
       ;;    ADD X15, X11, #0x20 (fold 3); BRK #0
       (defparameter *cf-interleaved-words*
         (make-array 9 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 8 :immlo 1 :immhi 0)
                                               ,(w 'isa.a64::adrp :rd 11 :immlo 2 :immhi 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 9 :rn 8 :imm12 #x123 :sh 0)
                                               ,(w 'isa.a64::ldr-64-uimm :rt 12 :rn 11 :imm12 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 13 :rn 11 :imm12 #x456 :sh 0)
                                               ,(w 'isa.a64::add-addsub-shift-64 :rd 8 :rn 8 :rm 12 :shift 0 :imm6 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 14 :rn 8 :imm12 #x10 :sh 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 15 :rn 11 :imm12 #x20 :sh 0)
                                               ,(w 'isa.a64::brk :imm16 0)))))))

(define-cfold-words)

(defun run-pc-const-fold ()
  "verify 2-insn ADRP+ADD constant-base fold (fires + bit-exact parity), invalidation, and X31/SP safety"
  ;; 1. ADRP X8 + ADD X9, X8, #0x123 -> must fold (>= 1 fold), emit smaller code than non-folded, and match a64-run
  (let ((b-fold 0) (b-nofold 0))
    (declare (type u32 b-fold b-nofold))
    (rec-reset)
    (dotimes (i 4) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *cf-pair-words* i)))
    (let ((f0 *rec-const-folds*) (na 0) (nb 0))
      (declare (type u64 f0) (type u32 na nb))
      (hot-zero-cpu *ha* +hot-org+)
      (setf (aref (isa.a64::a64-x *ha*) 10) #x5500)
      (setq na (a64-run *ha* +hot-none+ 100))
      (hot-zero-cpu *hb* +hot-org+)
      (setf (aref (isa.a64::a64-x *hb*) 10) #x5500)
      (setq nb (rec-run *hb* +hot-none+ 100) b-fold *rec-pos*)
      (when (or (/= na nb) (not (hot-same-p *ha* *hb*))
                (= (- *rec-const-folds* f0) 0))
        (host-write-string "FAIL pc-const-fold pair: folds=") (host-write-udec (- *rec-const-folds* f0))
        (host-write-string " same=") (host-write-udec (if (hot-same-p *ha* *hb*) 1 0))
        (host-newline)
        (return-from run-pc-const-fold nil)))
    (rec-reset)
    (dotimes (i 4) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *cf-nofold-words* i)))
    (let ((f0 *rec-const-folds*) (na 0) (nb 0))
      (declare (type u64 f0) (type u32 na nb))
      (hot-zero-cpu *ha* +hot-org+)
      (setf (aref (isa.a64::a64-x *ha*) 16) #x5500)
      (setq na (a64-run *ha* +hot-none+ 100))
      (hot-zero-cpu *hb* +hot-org+)
      (setf (aref (isa.a64::a64-x *hb*) 16) #x5500)
      (setq nb (rec-run *hb* +hot-none+ 100) b-nofold *rec-pos*)
      (when (or (/= na nb) (not (hot-same-p *ha* *hb*))
                (/= (- *rec-const-folds* f0) 0)
                (>= b-fold b-nofold))
        (host-write-string "FAIL pc-const-fold size: fold=") (host-write-udec b-fold)
        (host-write-string " nofold=") (host-write-udec b-nofold)
        (host-newline)
        (return-from run-pc-const-fold nil))))
  ;; 2. Intervening write invalidation: ADRP X8; ADD X8, X8, X10; ADD X9, X8, #0x123 -> 0 folds, bit-exact
  (rec-reset)
  (dotimes (i 4) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *cf-break-words* i)))
  (let ((f0 *rec-const-folds*) (na 0) (nb 0))
    (declare (type u64 f0) (type u32 na nb))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (aref (isa.a64::a64-x *ha*) 10) #x5500)
    (setq na (a64-run *ha* +hot-none+ 100))
    (hot-zero-cpu *hb* +hot-org+)
    (setf (aref (isa.a64::a64-x *hb*) 10) #x5500)
    (setq nb (rec-run *hb* +hot-none+ 100))
    (when (or (/= na nb) (not (hot-same-p *ha* *hb*))
              (/= (- *rec-const-folds* f0) 0))
      (host-write-string "FAIL pc-const-fold break: folds=") (host-write-udec (- *rec-const-folds* f0))
      (host-write-string " same=") (host-write-udec (if (hot-same-p *ha* *hb*) 1 0))
      (host-newline)
      (return-from run-pc-const-fold nil)))
  ;; 3. Hardwired zero / SP (reg 31) safety: ADRP X31; ADD X9, SP, #0x123 -> 0 folds, bit-exact
  (rec-reset)
  (dotimes (i 3) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *cf-zreg-words* i)))
  (let ((f0 *rec-const-folds*) (na 0) (nb 0))
    (declare (type u64 f0) (type u32 na nb))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (aref (isa.a64::a64-x *ha*) 31) #x7FFF0000)
    (setq na (a64-run *ha* +hot-none+ 100))
    (hot-zero-cpu *hb* +hot-org+)
    (setf (aref (isa.a64::a64-x *hb*) 31) #x7FFF0000)
    (setq nb (rec-run *hb* +hot-none+ 100))
    (when (or (/= na nb) (not (hot-same-p *ha* *hb*))
              (/= (- *rec-const-folds* f0) 0))
      (host-write-string "FAIL pc-const-fold zreg: folds=") (host-write-udec (- *rec-const-folds* f0))
      (host-write-string " same=") (host-write-udec (if (hot-same-p *ha* *hb*) 1 0))
      (host-newline)
      (return-from run-pc-const-fold nil)))
  ;; 4. Narrow 32-bit ADD W9, W8, #0x123 (with nonzero upper 32 bits in X8) -> 0 folds, bit-exact
  (rec-reset)
  (dotimes (i 3) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *cf-w32-words* i)))
  (let ((f0 *rec-const-folds*) (na 0) (nb 0))
    (declare (type u64 f0) (type u32 na nb))
    (hot-zero-cpu *ha* +hot-org+) (setq na (a64-run *ha* +hot-none+ 100))
    (hot-zero-cpu *hb* +hot-org+) (setq nb (rec-run *hb* +hot-none+ 100))
    (when (or (/= na nb) (not (hot-same-p *ha* *hb*)) (/= (- *rec-const-folds* f0) 0))
      (host-write-string "FAIL pc-const-fold w32: folds=") (host-write-udec (- *rec-const-folds* f0))
      (host-newline) (return-from run-pc-const-fold nil)))
  ;; 5. Chained self-updating ADD X8, X8, #0x123; ADD X8, X8, #0 -> 2 chained folds, bit-exact
  (rec-reset)
  (dotimes (i 4) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *cf-self-words* i)))
  (let ((f0 *rec-const-folds*) (na 0) (nb 0))
    (declare (type u64 f0) (type u32 na nb))
    (hot-zero-cpu *ha* +hot-org+) (setq na (a64-run *ha* +hot-none+ 100))
    (hot-zero-cpu *hb* +hot-org+) (setq nb (rec-run *hb* +hot-none+ 100))
    (when (or (/= na nb) (not (hot-same-p *ha* *hb*)) (/= (- *rec-const-folds* f0) 2))
      (host-write-string "FAIL pc-const-fold self: folds=") (host-write-udec (- *rec-const-folds* f0))
      (host-newline)
      (return-from run-pc-const-fold nil)))
  ;; 6. Chained ADD SP, X8, #0x10; ADD X9, SP, #0x20 -> 2 chained folds through real SP, bit-exact
  (rec-reset)
  (dotimes (i 4) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *cf-spchain-words* i)))
  (let ((f0 *rec-const-folds*) (na 0) (nb 0))
    (declare (type u64 f0) (type u32 na nb))
    (hot-zero-cpu *ha* +hot-org+) (setq na (a64-run *ha* +hot-none+ 100))
    (hot-zero-cpu *hb* +hot-org+) (setq nb (rec-run *hb* +hot-none+ 100))
    (when (or (/= na nb) (not (hot-same-p *ha* *hb*)) (/= (- *rec-const-folds* f0) 2))
      (host-write-string "FAIL pc-const-fold spchain: folds=") (host-write-udec (- *rec-const-folds* f0))
      (host-newline)
      (return-from run-pc-const-fold nil)))
  ;; 7. Interleaved 2-register constant-base ADRP/ADD/LDR + selective invalidation -> 3 folds, bit-exact
  (rec-reset)
  (dotimes (i 9) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *cf-interleaved-words* i)))
  (host-wmem-write32 (+ +hot-org+ #x2000) #xCAFEBABE)
  (host-wmem-write32 (+ +hot-org+ #x2004) #x00001234)
  (let ((f0 *rec-const-folds*) (na 0) (nb 0))
    (declare (type u64 f0) (type u32 na nb))
    (hot-zero-cpu *ha* +hot-org+) (setq na (a64-run *ha* +hot-none+ 100))
    (hot-zero-cpu *hb* +hot-org+) (setq nb (rec-run *hb* +hot-none+ 100))
    (when (or (/= na nb) (not (hot-same-p *ha* *hb*)) (/= (- *rec-const-folds* f0) 3))
      (host-write-string "FAIL pc-const-fold interleaved: folds=") (host-write-udec (- *rec-const-folds* f0))
      (host-write-string " same=") (host-write-udec (if (hot-same-p *ha* *hb*) 1 0))
      (host-newline)
      (return-from run-pc-const-fold nil)))
  t)

(defun run-selfloop-alu (label budget &optional (iters 200))
  (declare (type u32 budget iters))
  (let ((na 0) (nb 0) (sl0 *rec-self-loops*))
    (declare (type u32 na nb) (type u64 sl0))
    (dotimes (i +sl-alu-nwords+)
      (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *sl-alu-words* i)))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (aref (isa.a64::a64-x *ha*) 0) iters
          (aref (isa.a64::a64-x *ha*) 1) #x12345
          (aref (isa.a64::a64-x *ha*) 2) 17)
    (setq na (a64-run *ha* +hot-none+ 10000))
    (hot-zero-cpu *hb* +hot-org+)
    (setf (aref (isa.a64::a64-x *hb*) 0) iters
          (aref (isa.a64::a64-x *hb*) 1) #x12345
          (aref (isa.a64::a64-x *hb*) 2) 17)
    (loop
      (when (or (/= (isa.a64::a64-exc *hb*) 0) (>= nb 10000)) (return))
      (setq nb (+ nb (rec-run *hb* +hot-none+ budget))))
    (host-write-string label)
    (host-write-string ": ") (host-write-dec na) (host-write-string " run, sl ")
    (host-write-udec (if (> (- *rec-self-loops* sl0) 0) 1 0))
    (host-write-string (if (and (= na nb) (hot-same-p *ha* *hb*)) " same" " DIFFER"))
    (host-newline)))

(defun run-selfloop-mem (label budget)
  (declare (type u32 budget))
  (let ((na 0) (nb 0) (sl0 *rec-self-loops*))
    (declare (type u32 na nb) (type u64 sl0))
    (dotimes (i +sl-mem-nwords+)
      (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *sl-mem-words* i)))
    (dotimes (i 64)
      (host-wmem-write64 (+ +hot-data+ (* 8 i)) (wrap 64 (+ #x1000 (* i #x101)))))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (aref (isa.a64::a64-x *ha*) 0) 64
          (aref (isa.a64::a64-x *ha*) 1) +hot-data+
          (aref (isa.a64::a64-x *ha*) 2) 0)
    (setq na (a64-run *ha* +hot-none+ 10000))
    (hot-zero-cpu *hb* +hot-org+)
    (setf (aref (isa.a64::a64-x *hb*) 0) 64
          (aref (isa.a64::a64-x *hb*) 1) +hot-data+
          (aref (isa.a64::a64-x *hb*) 2) 0)
    (loop
      (when (or (/= (isa.a64::a64-exc *hb*) 0) (>= nb 10000)) (return))
      (setq nb (+ nb (rec-run *hb* +hot-none+ budget))))
    (host-write-string label)
    (host-write-string ": ") (host-write-dec na) (host-write-string " run, sl ")
    (host-write-udec (if (> (- *rec-self-loops* sl0) 0) 1 0))
    (host-write-string (if (and (= na nb) (hot-same-p *ha* *hb*)) " same" " DIFFER"))
    (host-newline)))

(defun run-selfloop-uncond (label budget)
  (declare (type u32 budget))
  (let ((na 0) (nb 0) (sl0 *rec-self-loops*))
    (declare (type u32 na nb) (type u64 sl0))
    (dotimes (i +sl-uncond-nwords+)
      (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *sl-uncond-words* i)))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (aref (isa.a64::a64-x *ha*) 1) 100)
    (setq na (a64-run *ha* +hot-none+ budget))
    (hot-zero-cpu *hb* +hot-org+)
    (setf (aref (isa.a64::a64-x *hb*) 1) 100)
    (setq nb (rec-run *hb* +hot-none+ budget))
    (host-write-string label)
    (host-write-string ": ") (host-write-dec na) (host-write-string " run, sl ")
    (host-write-udec (if (> (- *rec-self-loops* sl0) 0) 1 0))
    (host-write-string (if (and (= na nb) (hot-same-p *ha* *hb*)) " same" " DIFFER"))
    (host-newline)))

(defun run-selfloop-vec (label budget)
  (declare (type u32 budget))
  (let ((na 0) (nb 0) (sl0 *rec-self-loops*)
        (v0 #x00000001000000020000000300000004)
        (v1 #x0000000500000007000000090000000B)
        (v2 #x112233445566778899AABBCCDDEEFF00))
    (declare (type u32 na nb) (type u64 sl0))
    (dotimes (i +sl-vec-nwords+)
      (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *sl-vec-words* i)))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (aref (isa.a64::a64-x *ha*) 0) 64
          (aref (isa.a64::a64-v *ha*) 0) v0
          (aref (isa.a64::a64-v *ha*) 1) v1
          (aref (isa.a64::a64-v *ha*) 2) v2)
    (setq na (a64-run *ha* +hot-none+ 10000))
    (hot-zero-cpu *hb* +hot-org+)
    (setf (aref (isa.a64::a64-x *hb*) 0) 64
          (aref (isa.a64::a64-v *hb*) 0) v0
          (aref (isa.a64::a64-v *hb*) 1) v1
          (aref (isa.a64::a64-v *hb*) 2) v2)
    (loop
      (when (or (/= (isa.a64::a64-exc *hb*) 0) (>= nb 10000)) (return))
      (setq nb (+ nb (rec-run *hb* +hot-none+ budget))))
    (host-write-string label)
    (host-write-string ": ") (host-write-dec na) (host-write-string " run, sl ")
    (host-write-udec (if (> (- *rec-self-loops* sl0) 0) 1 0))
    (host-write-string (if (and (= na nb) (hot-same-p *ha* *hb*)) " same" " DIFFER"))
    (host-newline)))

(defun run-selfloop-fp (label fpcr)
  (declare (type u32 fpcr))
  (let ((na 0) (nb 0) (sl0 *rec-self-loops*))
    (declare (type u32 na nb) (type u64 sl0))
    (dotimes (i +sl-fp-nwords+)
      (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *sl-fp-words* i)))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (isa.a64::a64-fpcr *ha*) fpcr
          (aref (isa.a64::a64-x *ha*) 0) 16
          (aref (isa.a64::a64-x *ha*) 1) 7
          (aref (isa.a64::a64-v *ha*) 0) #x3FF0000000000000
          (aref (isa.a64::a64-v *ha*) 1) #x3FD5555555555555)
    (setq na (a64-run *ha* +hot-none+ 10000))
    (hot-zero-cpu *hb* +hot-org+)
    (setf (isa.a64::a64-fpcr *hb*) fpcr
          (aref (isa.a64::a64-x *hb*) 0) 16
          (aref (isa.a64::a64-x *hb*) 1) 7
          (aref (isa.a64::a64-v *hb*) 0) #x3FF0000000000000
          (aref (isa.a64::a64-v *hb*) 1) #x3FD5555555555555)
    (loop
      (when (or (/= (isa.a64::a64-exc *hb*) 0) (>= nb 10000)) (return))
      (setq nb (+ nb (rec-run *hb* +hot-none+ 10000))))
    (host-write-string label)
    (host-write-string ": ") (host-write-dec na) (host-write-string " run, sl ")
    (host-write-udec (if (> (- *rec-self-loops* sl0) 0) 1 0))
    (host-write-string (if (and (= na nb) (hot-same-p *ha* *hb*)) " same" " DIFFER"))
    (host-newline)))

(defmacro define-trace-superblock-words ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))
         (rel (from to bits) (ldb (byte bits 0) (- to from))))
    (let ((b-loop (list
                    (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 3 :sh 0)         ; 0: x1 += 3
                    (w 'isa.a64::b-uncond :imm26 (rel 1 4 26))                          ; 1: b 4
                    (w 'isa.a64::brk :imm16 0)                                          ; 2: brk
                    (w 'isa.a64::brk :imm16 0)                                          ; 3: brk
                    (w 'isa.a64::eor-log-shift-64 :rd 2 :rn 2 :rm 1 :shift 0 :imm6 0)   ; 4: x2 ^= x1
                    (w 'isa.a64::sub-addsub-imm-64 :rd 0 :rn 0 :imm12 1 :sh 0)          ; 5: x0 -= 1
                    (w 'isa.a64::cbnz-64 :rt 0 :imm19 (rel 6 0 19))                     ; 6: cbnz x0, 0
                    (w 'isa.a64::brk :imm16 0)))                                        ; 7: brk
          (bl-leaf (list
                     (w 'isa.a64::bl :imm26 (rel 0 4 26))                               ; 0: bl 4
                     (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 1 :sh 0)         ; 1: x1 += 1
                     (w 'isa.a64::brk :imm16 0)                                         ; 2: brk
                     (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 0 :imm12 0 :sh 0)         ; 3: nop
                     (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 7 :sh 0)         ; 4: x1 += 7
                     (w 'isa.a64::eor-log-shift-64 :rd 2 :rn 2 :rm 1 :shift 0 :imm6 0)  ; 5: x2 ^= x1
                     (w 'isa.a64::ret :rn 30)))                                         ; 6: ret
          (bl-alt  (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 99 :sh 0))
          (bl-clob (list
                     (w 'isa.a64::bl :imm26 (rel 0 4 26))                               ; 0: bl 4
                     (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 1 :sh 0)         ; 1: x1 += 1
                     (w 'isa.a64::brk :imm16 0)                                         ; 2: brk
                     (w 'isa.a64::add-addsub-imm-64 :rd 0 :rn 0 :imm12 0 :sh 0)         ; 3: nop
                     (w 'isa.a64::add-addsub-imm-64 :rd 9 :rn 30 :imm12 0 :sh 0)        ; 4: x9 = x30
                     (w 'isa.a64::add-addsub-imm-64 :rd 30 :rn 30 :imm12 4 :sh 0)       ; 5: x30 += 4
                     (w 'isa.a64::sub-addsub-imm-64 :rd 30 :rn 30 :imm12 4 :sh 0)       ; 6: x30 -= 4
                     (w 'isa.a64::ret :rn 30))))                                        ; 7: ret
      `(progn
         (defconstant +tr-bloop-n+ ,(length b-loop))
         (defconstant +tr-leaf-n+ ,(length bl-leaf))
         (defconstant +tr-clob-n+ ,(length bl-clob))
         (defconstant +tr-leaf-alt+ ,bl-alt)
         (declaim (type (simple-array u32 (,(length b-loop))) *tr-bloop-words*)
                  (type (simple-array u32 (,(length bl-leaf))) *tr-leaf-words*)
                  (type (simple-array u32 (,(length bl-clob))) *tr-clob-words*))
         (defparameter *tr-bloop-words*
           (make-array ,(length b-loop) :element-type '(unsigned-byte 32) :initial-contents ',b-loop))
         (defparameter *tr-leaf-words*
           (make-array ,(length bl-leaf) :element-type '(unsigned-byte 32) :initial-contents ',bl-leaf))
         (defparameter *tr-clob-words*
           (make-array ,(length bl-clob) :element-type '(unsigned-byte 32) :initial-contents ',bl-clob))))))

(define-trace-superblock-words)

(defun run-trace-superblock ()
  "Verify same-page B folding + 2-block self-loop, leaf BL..RET inlining + LR parity + SMC + tight budget,
   callee-clobbers-LR refusal, and XSAC AOT blobcache skip on traced blocks."
  ;; (a) 2-block B-folded loop -> self-loop + XSAC skip
  (rec-reset)
  (dotimes (i +tr-bloop-n+)
    (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *tr-bloop-words* i)))
  (let ((tr0 *rec-traces*) (sl0 *rec-self-loops*))
    (declare (type u64 tr0 sl0))
    (rec-aot-cache-begin-record #x1234 #x5678 #x9ABC)
    (rec-lookup +hot-org+)
    (let ((nrec *rec-aot-nrec*))
      (declare (type u32 nrec))
      (setq *rec-aot-cache-rec* 0)
      (when (/= nrec 0)
        (host-write-string "FAIL trace-superblock xsac-skip: nrec=") (host-write-udec nrec) (host-newline)
        (return-from run-trace-superblock nil)))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (aref (isa.a64::a64-x *ha*) 0) 20)
    (hot-zero-cpu *hb* +hot-org+)
    (setf (aref (isa.a64::a64-x *hb*) 0) 20)
    (let ((na (a64-run *ha* +hot-none+ 10000))
          (nb (rec-run *hb* +hot-none+ 10000)))
      (declare (type u32 na nb))
      (when (or (/= na nb) (not (hot-same-p *ha* *hb*))
                (= (- *rec-traces* tr0) 0) (= (- *rec-self-loops* sl0) 0))
        (host-write-string "FAIL trace-superblock bloop: na=") (host-write-udec na)
        (host-write-string " nb=") (host-write-udec nb)
        (host-write-string " tr=") (host-write-udec (- *rec-traces* tr0))
        (host-write-string " sl=") (host-write-udec (- *rec-self-loops* sl0)) (host-newline)
        (return-from run-trace-superblock nil))))
  ;; (b) Leaf BL..RET inlining + exact LR + tight budget 3 + SMC on inlined callee
  (rec-reset)
  (dotimes (i +tr-leaf-n+)
    (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *tr-leaf-words* i)))
  (let ((tr0 *rec-traces*))
    (declare (type u64 tr0))
    (hot-zero-cpu *ha* +hot-org+)
    (hot-zero-cpu *hb* +hot-org+)
    (let ((na (a64-run *ha* +hot-none+ 1000))
          (nb (rec-run *hb* +hot-none+ 1000)))
      (declare (type u32 na nb))
      (when (or (/= na nb) (not (hot-same-p *ha* *hb*))
                (/= (aref (isa.a64::a64-x *hb*) 30) (+ +hot-org+ 4))
                (= (- *rec-traces* tr0) 0))
        (host-write-string "FAIL trace-superblock leaf-cold") (host-newline)
        (return-from run-trace-superblock nil)))
    ;; Tight budget 3 (< traced block length 6)
    (hot-zero-cpu *ha* +hot-org+)
    (hot-zero-cpu *hb* +hot-org+)
    (let ((na (a64-run *ha* +hot-none+ 3))
          (nb (rec-run *hb* +hot-none+ 3)))
      (declare (type u32 na nb))
      (when (or (/= na nb) (not (hot-same-p *ha* *hb*)))
        (host-write-string "FAIL trace-superblock leaf-budget3") (host-newline)
        (return-from run-trace-superblock nil)))
    ;; SMC invalidation on inlined callee word 4 (+hot-org+ + 16) with 0 full resets
    (let ((g0 *rec-gen*))
      (declare (type u32 g0))
      (host-wmem-write32 (+ +hot-org+ 16) +tr-leaf-alt+)
      (os.horizon.kernel::os-code-gone (+ +hot-org+ 16) 4)
      (when (/= *rec-stale* 0) (rec-drop-stale))
      (hot-zero-cpu *ha* +hot-org+)
      (hot-zero-cpu *hb* +hot-org+)
      (let ((na (a64-run *ha* +hot-none+ 1000))
            (nb (rec-run *hb* +hot-none+ 1000)))
        (declare (type u32 na nb))
        (when (or (/= na nb) (not (hot-same-p *ha* *hb*)) (/= (- *rec-gen* g0) 0))
          (host-write-string "FAIL trace-superblock leaf-smc: gen=") (host-write-udec (- *rec-gen* g0)) (host-newline)
          (return-from run-trace-superblock nil)))))
  ;; (c) Callee touching X30 (LR) MUST refuse inlining
  (rec-reset)
  (dotimes (i +tr-clob-n+)
    (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *tr-clob-words* i)))
  (let ((tr0 *rec-traces*))
    (declare (type u64 tr0))
    (hot-zero-cpu *ha* +hot-org+)
    (hot-zero-cpu *hb* +hot-org+)
    (let ((na (a64-run *ha* +hot-none+ 1000))
          (nb (rec-run *hb* +hot-none+ 1000)))
      (declare (type u32 na nb))
      (when (or (/= na nb) (not (hot-same-p *ha* *hb*)) (/= (- *rec-traces* tr0) 0))
        (host-write-string "FAIL trace-superblock lr-clobber-refuse: tr=")
        (host-write-udec (- *rec-traces* tr0)) (host-newline)
        (return-from run-trace-superblock nil))))
  t)

(defmacro define-diamond-selfloop-words ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))
         (rel (from to bits) (ldb (byte bits 0) (- to from))))
    (let ((twoway-loop
            ;; Asymmetric if/else/join inside a loop:
            ;; Head (1): tbz x0, #0, Else (4)
            ;; Arm  (3): x1 += 7; x4 ^= x1 (Arm-only dirty); b Join (6)
            ;; Else (2): x1 += 13; x5 ^= x1 (Else-only dirty)
            ;; Join (2): x0 -= 1; cbnz x0, Head (0)
            (list
              (w 'isa.a64::tbz :rt 0 :b5 0 :b40 0 :imm14 (rel 0 4 14))                   ; 0: tbz x0, #0, 4 (Else)
              (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 7 :sh 0)                 ; 1: x1 += 7
              (w 'isa.a64::eor-log-shift-64 :rd 4 :rn 4 :rm 1 :shift 0 :imm6 0)          ; 2: x4 ^= x1
              (w 'isa.a64::b-uncond :imm26 (rel 3 6 26))                                 ; 3: b 6 (Join)
              (w 'isa.a64::add-addsub-imm-64 :rd 1 :rn 1 :imm12 13 :sh 0)                ; 4: x1 += 13
              (w 'isa.a64::eor-log-shift-64 :rd 5 :rn 5 :rm 1 :shift 0 :imm6 0)          ; 5: x5 ^= x1
              (w 'isa.a64::sub-addsub-imm-64 :rd 0 :rn 0 :imm12 1 :sh 0)                 ; 6: x0 -= 1
              (w 'isa.a64::cbnz-64 :rt 0 :imm19 (rel 7 0 19))                            ; 7: cbnz x0, 0
              (w 'isa.a64::brk :imm16 0)))                                               ; 8: brk
          (fwd-loop
            ;; Forward-skip if/then inside a loop:
            ;; Head (1): tbz x0, #0, Join (3)
            ;; Arm  (2): x4 += 11; x1 ^= x4
            ;; Join (2): x0 -= 1; cbnz x0, Head (0)
            (list
              (w 'isa.a64::tbz :rt 0 :b5 0 :b40 0 :imm14 (rel 0 3 14))                   ; 0: tbz x0, #0, 3 (Join)
              (w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 11 :sh 0)                ; 1: x4 += 11
              (w 'isa.a64::eor-log-shift-64 :rd 1 :rn 1 :rm 4 :shift 0 :imm6 0)          ; 2: x1 ^= x4
              (w 'isa.a64::sub-addsub-imm-64 :rd 0 :rn 0 :imm12 1 :sh 0)                 ; 3: x0 -= 1
              (w 'isa.a64::cbnz-64 :rt 0 :imm19 (rel 4 0 19))                            ; 4: cbnz x0, 0
              (w 'isa.a64::brk :imm16 0))))                                              ; 5: brk
      `(progn
         (defconstant +dm-twoway-n+ ,(length twoway-loop))
         (defconstant +dm-fwd-n+ ,(length fwd-loop))
         (declaim (type (simple-array u32 (,(length twoway-loop))) *dm-twoway-words*)
                  (type (simple-array u32 (,(length fwd-loop))) *dm-fwd-words*))
         (defparameter *dm-twoway-words*
           (make-array ,(length twoway-loop) :element-type '(unsigned-byte 32) :initial-contents ',twoway-loop))
         (defparameter *dm-fwd-words*
           (make-array ,(length fwd-loop) :element-type '(unsigned-byte 32) :initial-contents ',fwd-loop))))))

(define-diamond-selfloop-words)

(defun run-diamond-selfloop-case (kind init-x0 budget need-reg need-sl)
  (declare (type u8 kind need-reg need-sl) (type u32 budget) (type u64 init-x0))
  (rec-reset)
  (if (= kind 0)
      (dotimes (i +dm-twoway-n+)
        (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *dm-twoway-words* i)))
      (dotimes (i +dm-fwd-n+)
        (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *dm-fwd-words* i))))
  (let ((rg0 *rec-regions*) (sl0 *rec-self-loops*) (na 0) (nb 0))
    (declare (type u64 rg0 sl0) (type u32 na nb))
    (hot-zero-cpu *ha* +hot-org+)
    (setf (aref (isa.a64::a64-x *ha*) 0) init-x0
          (aref (isa.a64::a64-x *ha*) 1) 1
          (aref (isa.a64::a64-x *ha*) 4) #x100
          (aref (isa.a64::a64-x *ha*) 5) #x200)
    (setq na (a64-run *ha* +hot-none+ 10000))
    (hot-zero-cpu *hb* +hot-org+)
    (setf (aref (isa.a64::a64-x *hb*) 0) init-x0
          (aref (isa.a64::a64-x *hb*) 1) 1
          (aref (isa.a64::a64-x *hb*) 4) #x100
          (aref (isa.a64::a64-x *hb*) 5) #x200)
    (loop
      (when (or (/= (isa.a64::a64-exc *hb*) 0) (>= nb 10000)) (return))
      (setq nb (+ nb (rec-run *hb* +hot-none+ budget))))
    (when (or (/= na nb) (not (hot-same-p *ha* *hb*))
              (and (= need-reg 1) (= (- *rec-regions* rg0) 0))
              (and (= need-sl 1) (= (- *rec-self-loops* sl0) 0)))
      (host-write-string "FAIL diamond-selfloop: kind=") (host-write-udec kind)
      (host-write-string " x0=") (host-write-udec init-x0)
      (host-write-string " bud=") (host-write-udec budget)
      (host-write-string " na=") (host-write-udec na)
      (host-write-string " nb=") (host-write-udec nb)
      (host-write-string " rg=") (host-write-udec (- *rec-regions* rg0))
      (host-write-string " sl=") (host-write-udec (- *rec-self-loops* sl0)) (host-newline)
      (return-from run-diamond-selfloop-case nil)))
  t)

(defun run-diamond-selfloop ()
  "Verify two-way if/else/join diamond + forward-skip diamond inside hot self-loops (disjoint dirty GPRs,
   even/odd exit arms, and asymmetric budget boundaries)."
  (and (run-diamond-selfloop-case 0 100 10000 1 1)
       (run-diamond-selfloop-case 0 101 10000 1 1)
       (run-diamond-selfloop-case 0 1   10000 1 1)
       (run-diamond-selfloop-case 0 2   10000 1 1)
       (run-diamond-selfloop-case 0 20  6     0 0)
       (run-diamond-selfloop-case 0 20  12    0 0)
       (run-diamond-selfloop-case 0 20  13    0 0)
       (run-diamond-selfloop-case 0 20  14    0 0)
       (run-diamond-selfloop-case 1 100 10000 1 1)
       (run-diamond-selfloop-case 1 101 10000 1 1)
       (run-diamond-selfloop-case 1 20  9     0 0)
       (run-diamond-selfloop-case 1 20  10    0 0)))

(defun run-a64-zbranch-idiom ()
  "Verify A64 SUBS+B.NE memcpy and memset loop idioms vectorize (*REC-IDIOM-BLOCKS* > 0) with exact NZCV/mem parity."
  (let ((ok t)
        (src-base (+ +hot-data+ #x1000))
        (dst-a (+ +hot-data+ #x2000))
        (dst-b (+ +hot-data+ #x3000)))
    (declare (type u64 src-base dst-a dst-b))
    (dotimes (i 300)
      (host-wmem-write8 (+ src-base i) (logand (+ (* i 37) 11) #xFF)))
    ;; 1. memcpy: LDRB W3, [X1], #1; STRB W3, [X0], #1; SUBS X2, X2, #1; B.NE -3; BRK #0
    (rec-reset)
    (host-wmem-write32 (+ +hot-org+  0) #x38401423)
    (host-wmem-write32 (+ +hot-org+  4) #x38001403)
    (host-wmem-write32 (+ +hot-org+  8) #xF1000442)
    (host-wmem-write32 (+ +hot-org+ 12) #x54FFFFA1)
    (host-wmem-write32 (+ +hot-org+ 16) #xD4200000)
    (let ((id0 *rec-idiom-blocks*))
      (declare (type u64 id0))
      (dotimes (ci 4)
        (let ((cnt (case ci (0 1) (1 16) (2 17) (t 256))))
          (declare (type u64 cnt))
          (dotimes (i 260)
            (host-wmem-write8 (+ dst-a i) #xCC)
            (host-wmem-write8 (+ dst-b i) #xCC))
          (hot-zero-cpu *ha* +hot-org+)
          (setf (aref (isa.a64::a64-x *ha*) 0) dst-a
                (aref (isa.a64::a64-x *ha*) 1) src-base
                (aref (isa.a64::a64-x *ha*) 2) cnt)
          (let ((na (a64-run *ha* +hot-none+ 10000)))
            (declare (type u32 na))
            (hot-zero-cpu *hb* +hot-org+)
            (setf (aref (isa.a64::a64-x *hb*) 0) dst-b
                  (aref (isa.a64::a64-x *hb*) 1) src-base
                  (aref (isa.a64::a64-x *hb*) 2) cnt)
            (let ((nb (rec-run *hb* +hot-none+ 10000)))
              (declare (type u32 nb))
              (setf (aref (isa.a64::a64-x *ha*) 0) (- (aref (isa.a64::a64-x *ha*) 0) dst-a)
                    (aref (isa.a64::a64-x *hb*) 0) (- (aref (isa.a64::a64-x *hb*) 0) dst-b))
              (unless (and (= na nb) (hot-same-p *ha* *hb*))
                (setq ok nil))
              (dotimes (i 260)
                (when (/= (host-wmem-read8 (+ dst-a i)) (host-wmem-read8 (+ dst-b i)))
                  (setq ok nil)))))))
      (when (= (- *rec-idiom-blocks* id0) 0) (setq ok nil)))
    ;; 2. memset: STRB W1, [X0], #1; SUBS X2, X2, #1; B.NE -2; BRK #0
    (rec-reset)
    (host-wmem-write32 (+ +hot-org+  0) #x38001401)
    (host-wmem-write32 (+ +hot-org+  4) #xF1000442)
    (host-wmem-write32 (+ +hot-org+  8) #x54FFFFC1)
    (host-wmem-write32 (+ +hot-org+ 12) #xD4200000)
    (let ((id0 *rec-idiom-blocks*))
      (declare (type u64 id0))
      (dotimes (ci 4)
        (let ((cnt (case ci (0 1) (1 16) (2 17) (t 256))))
          (declare (type u64 cnt))
          (dotimes (i 260)
            (host-wmem-write8 (+ dst-a i) #x33)
            (host-wmem-write8 (+ dst-b i) #x33))
          (hot-zero-cpu *ha* +hot-org+)
          (setf (aref (isa.a64::a64-x *ha*) 0) dst-a
                (aref (isa.a64::a64-x *ha*) 1) #x5A
                (aref (isa.a64::a64-x *ha*) 2) cnt)
          (let ((na (a64-run *ha* +hot-none+ 10000)))
            (declare (type u32 na))
            (hot-zero-cpu *hb* +hot-org+)
            (setf (aref (isa.a64::a64-x *hb*) 0) dst-b
                  (aref (isa.a64::a64-x *hb*) 1) #x5A
                  (aref (isa.a64::a64-x *hb*) 2) cnt)
            (let ((nb (rec-run *hb* +hot-none+ 10000)))
              (declare (type u32 nb))
              (setf (aref (isa.a64::a64-x *ha*) 0) (- (aref (isa.a64::a64-x *ha*) 0) dst-a)
                    (aref (isa.a64::a64-x *hb*) 0) (- (aref (isa.a64::a64-x *hb*) 0) dst-b))
              (unless (and (= na nb) (hot-same-p *ha* *hb*))
                (setq ok nil))
              (dotimes (i 260)
                (when (/= (host-wmem-read8 (+ dst-a i)) (host-wmem-read8 (+ dst-b i)))
                  (setq ok nil)))))))
      (when (= (- *rec-idiom-blocks* id0) 0) (setq ok nil)))
    ok))

(defmacro define-dual-direct-test ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))
         (rel (from to bits) (ldb (byte bits 0) (- to from))))
    ;; Cross-page 2-target conditional branch loop (diamond/trace folding cannot fold cross-page):
    ;;   head (+0x0000): sub x1, x1, #1; tbnz x1, #0, arm1 (+0x1000)
    ;;   arm0 (+0x0008): add x4, x4, #3; cbnz x1, head; brk #0
    ;;   arm1 (+0x1000): add x5, x5, #5; cbnz x1, head; brk #0
    `(defun run-dual-direct ()
       (let ((ok t)
             (base (+ +hot-org+ #x3000))
             (arm0 (+ +hot-org+ #x3008))
             (arm1 (+ +hot-org+ #x4000)))
         (declare (type u64 base arm0 arm1))
         (host-wmem-write32 (+ base 0) ,(w 'isa.a64::sub-addsub-imm-64 :rd 1 :rn 1 :imm12 1 :sh 0))
         (host-wmem-write32 (+ base 4) ,(w 'isa.a64::tbnz :rt 1 :b5 0 :b40 0 :imm14 (rel 1 1024 14)))
         (host-wmem-write32 (+ arm0 0) ,(w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 3 :sh 0))
         (host-wmem-write32 (+ arm0 4) ,(w 'isa.a64::cbnz-64 :rt 1 :imm19 (rel 3 0 19)))
         (host-wmem-write32 (+ arm0 8) ,(w 'isa.a64::brk :imm16 0))
         (host-wmem-write32 (+ arm1 0) ,(w 'isa.a64::add-addsub-imm-64 :rd 5 :rn 5 :imm12 5 :sh 0))
         (host-wmem-write32 (+ arm1 4) ,(w 'isa.a64::cbnz-64 :rt 1 :imm19 (rel 1025 0 19)))
         (host-wmem-write32 (+ arm1 8) ,(w 'isa.a64::brk :imm16 0))
         (rec-reset)
         (let ((dd0 *rec-dual-directs*))
           (declare (type u64 dd0))
           ;; 1. Cold + warm + tight budget parity
           (dotimes (pass 3)
             (let ((budget (if (= pass 2) 5 10000))
                   (e0 (rec-entered)) (l0 (rec-linked)) (p0 (rec-probed)))
               (declare (type u32 budget) (type u64 e0 l0 p0))
               (hot-zero-cpu *ha* base)
               (setf (aref (isa.a64::a64-x *ha*) 1) 40)
               (hot-zero-cpu *hb* base)
               (setf (aref (isa.a64::a64-x *hb*) 1) 40)
               (let ((na (a64-run *ha* +hot-none+ budget))
                     (nb (rec-run *hb* +hot-none+ budget)))
                 (declare (type u32 na nb))
                 (when (= pass 2)
                   (loop while (and (= (isa.a64::a64-exc *ha*) 0) (< na 1000)) do
                     (setq na (+ na (a64-run *ha* +hot-none+ budget))))
                   (loop while (and (= (isa.a64::a64-exc *hb*) 0) (< nb 1000)) do
                     (setq nb (+ nb (rec-run *hb* +hot-none+ budget)))))
                 (unless (and (= na nb) (hot-same-p *ha* *hb*))
                   (setq ok nil)
                   (host-write-string "FAIL dual-direct parity pass=") (host-write-udec pass) (host-newline))
                 (when (= pass 1)
                   (let ((de (- (rec-entered) e0))
                         (dl (- (rec-linked) l0))
                         (dp (- (rec-probed) p0)))
                     (declare (type u64 de dl dp))
                     (unless (and (= de 1) (= dl 1) (= dp 0))
                       (setq ok nil)
                       (host-write-string "FAIL dual-direct warm chain e=") (host-write-udec de)
                       (host-write-string " l=") (host-write-udec dl)
                       (host-write-string " p=") (host-write-udec dp) (host-newline)))))))
           (when (<= *rec-dual-directs* dd0)
             (setq ok nil)
             (host-write-string "FAIL dual-direct counter did not increment") (host-newline)))
         ;; 2. Selective Arm-0 invalidation via os-code-gone (0 full resets, Arm-1 stays intact)
         (let ((g0 *rec-gen*))
           (declare (type u32 g0))
           (host-wmem-write32 (+ arm0 0) ,(w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 17 :sh 0))
           (os.horizon.kernel::os-code-gone arm0 16)
           (when (/= *rec-stale* 0) (rec-drop-stale))
           (hot-zero-cpu *ha* base)
           (setf (aref (isa.a64::a64-x *ha*) 1) 40)
           (hot-zero-cpu *hb* base)
           (setf (aref (isa.a64::a64-x *hb*) 1) 40)
           (let ((na (a64-run *ha* +hot-none+ 10000))
                 (nb (rec-run *hb* +hot-none+ 10000)))
             (declare (type u32 na nb))
             (unless (and (= na nb) (hot-same-p *ha* *hb*) (= *rec-gen* g0))
               (setq ok nil)
               (host-write-string "FAIL dual-direct unlink arm0") (host-newline))))
         ;; 3. Selective Arm-1 invalidation via os-code-gone (0 full resets, Arm-0 stays intact)
         (let ((g0 *rec-gen*))
           (declare (type u32 g0))
           (host-wmem-write32 (+ arm1 0) ,(w 'isa.a64::add-addsub-imm-64 :rd 5 :rn 5 :imm12 29 :sh 0))
           (os.horizon.kernel::os-code-gone arm1 16)
           (when (/= *rec-stale* 0) (rec-drop-stale))
           (hot-zero-cpu *ha* base)
           (setf (aref (isa.a64::a64-x *ha*) 1) 40)
           (hot-zero-cpu *hb* base)
           (setf (aref (isa.a64::a64-x *hb*) 1) 40)
           (let ((na (a64-run *ha* +hot-none+ 10000))
                 (nb (rec-run *hb* +hot-none+ 10000)))
             (declare (type u32 na nb))
             (unless (and (= na nb) (hot-same-p *ha* *hb*) (= *rec-gen* g0))
               (setq ok nil)
               (host-write-string "FAIL dual-direct unlink arm1") (host-newline))))
         ;; 4. rec-aot-cache-load-buf immediately after a dual-direct compile:
         ;;    must clear stale *rec-blk-dual-direct* / *rec-cell-imm2* / *rec-blk-direct-jmp2* so the
         ;;    restored single-exit block is not corrupted by Arm-1 repatching.
         (let ((rest-pc (+ +hot-org+ #x5000))
               (rest-dst (+ +hot-org+ #x6000))
               (nbytes 0)
               (nrec 0))
           (declare (type u64 rest-pc rest-dst) (type u32 nbytes nrec))
           (host-wmem-write32 (+ rest-pc 0) ,(w 'isa.a64::add-addsub-imm-64 :rd 6 :rn 6 :imm12 7 :sh 0))
           (host-wmem-write32 (+ rest-pc 4) ,(w 'isa.a64::b-uncond :imm26 (rel 1 1024 26)))
           (host-wmem-write32 (+ rest-dst 0) ,(w 'isa.a64::add-addsub-imm-64 :rd 6 :rn 6 :imm12 11 :sh 0))
           (host-wmem-write32 (+ rest-dst 4) ,(w 'isa.a64::brk :imm16 0))
           (rec-reset)
           (rec-aot-cache-begin-record 0 0 0)
           (hot-zero-cpu *hb* rest-pc)
           (rec-run *hb* +hot-none+ 100)
           (setq nbytes *rec-aot-pos*
                 nrec *rec-aot-nrec*
                 *rec-aot-cache-rec* 0)
           (rec-aot-put-u32 0 +rec-aot-blob-magic+)
           (rec-aot-put-u32 4 +rec-aot-blob-ver+)
           (rec-aot-put-u32 8 nrec)
           (rec-aot-put-u32 12 (rec-fm-active-p))
           ;; Now reset and compile the dual-direct block (leaves Arm-1 TLS live), then load the buffer
           (rec-reset)
           (hot-zero-cpu *hb* base)
           (setf (aref (isa.a64::a64-x *hb*) 1) 4)
           (rec-run *hb* +hot-none+ 2)
           (let ((loaded (rec-aot-cache-load-buf nbytes 4 64 1)))
             (declare (type u32 loaded))
             (hot-zero-cpu *ha* rest-pc)
             (hot-zero-cpu *hb* rest-pc)
             (let ((na (a64-run *ha* +hot-none+ 100))
                   (nb (rec-run *hb* +hot-none+ 100)))
               (declare (type u32 na nb))
               (unless (and (> nrec 0) (>= loaded 1) (= na nb) (hot-same-p *ha* *hb*))
                 (setq ok nil)
                 (host-write-string "FAIL dual-direct aot-load-buf nrec=") (host-write-udec nrec)
                 (host-write-string " loaded=") (host-write-udec loaded) (host-newline)))))
         ;; 5. Reset-and-recommit on a dual-direct block:
         ;;    (a) verify rec-reset-for preserves per-block Arm-1 TLS (*rec-blk-dual-direct*, *rec-cell-imm2*)
         ;;        so rec-translate-key's reset-and-recommit path can repatch/register/prelink Arm-1;
         ;;    (b) force +rec-no-room+ via *rec-region-limit* during rec-run, triggering rec-reset-for + recommit,
         ;;        and verify parity + warm direct chaining afterward.
         (rec-reset)
         (let ((saved-lim *rec-region-limit*)
               (rest-pc (+ +hot-org+ #x5000)))
           (declare (type u32 saved-lim) (type u64 rest-pc))
           ;; (a) Compile dual-direct block, verify Arm-1 TLS survives rec-reset-for
           (hot-zero-cpu *hb* base)
           (setf (aref (isa.a64::a64-x *hb*) 1) 4)
           (rec-run *hb* +hot-none+ 2)
           (let ((imm2 *rec-cell-imm2*))
             (declare (type u32 imm2))
             (rec-reset-for 1)
             (unless (and (= *rec-blk-dual-direct* 1) (> imm2 0) (= *rec-cell-imm2* imm2))
               (setq ok nil)
               (host-write-string "FAIL dual-direct rec-reset clobbered Arm-1 TLS") (host-newline)))
           ;; (b) Occupy code region with rest-pc, tighten *rec-region-limit* to force +rec-no-room+ -> reset -> recommit
           ;;     of base (2-insn budget so only base compiles under tight limit), then restore limit and run cold + warm.
           (hot-zero-cpu *hb* rest-pc)
           (rec-run *hb* +hot-none+ 100)
           (let ((g0 *rec-gen*)
                 (dd0 *rec-dual-directs*))
             (declare (type u32 g0) (type u64 dd0))
             (setq *rec-region-limit* (+ (host-code-used) 1))
             (hot-zero-cpu *hb* base)
             (setf (aref (isa.a64::a64-x *hb*) 1) 4)
             (rec-run *hb* +hot-none+ 2)
             (setq *rec-region-limit* saved-lim)
             (unless (and (> *rec-gen* g0) (> *rec-dual-directs* dd0) (= *rec-cells-once* 1))
               (setq ok nil)
               (host-write-string "FAIL dual-direct recommit meta") (host-newline)))
           ;; Run cold + warm after recommit to verify both Arm-0 and Arm-1 execute and chain cleanly
           (dotimes (pass 2)
             (let ((e0 (rec-entered)) (l0 (rec-linked)) (p0 (rec-probed)))
               (declare (type u64 e0 l0 p0))
               (hot-zero-cpu *ha* base)
               (setf (aref (isa.a64::a64-x *ha*) 1) 40)
               (hot-zero-cpu *hb* base)
               (setf (aref (isa.a64::a64-x *hb*) 1) 40)
               (let ((na (a64-run *ha* +hot-none+ 10000))
                     (nb (rec-run *hb* +hot-none+ 10000)))
                 (declare (type u32 na nb))
                 (unless (and (= na nb) (hot-same-p *ha* *hb*))
                   (setq ok nil)
                   (host-write-string "FAIL dual-direct recommit parity pass=") (host-write-udec pass) (host-newline))
                 (when (= pass 1)
                   (let ((de (- (rec-entered) e0))
                         (dl (- (rec-linked) l0))
                         (dp (- (rec-probed) p0)))
                     (declare (type u64 de dl dp))
                     (unless (and (= de 1) (= dl 1) (= dp 0))
                       (setq ok nil)
                       (host-write-string "FAIL dual-direct recommit warm e=") (host-write-udec de)
                       (host-write-string " l=") (host-write-udec dl)
                       (host-write-string " p=") (host-write-udec dp) (host-newline))))))))
         ok))))

(define-dual-direct-test)

(define-entry main "main" ()
  (host-wmem-reserve 39)
  ;; 0a. GPR write-first entry-load elision (size reduction + RMW/read-first parity)
  (unless (run-gpr-write-first) (return-from main 1))
  ;; 0b. Pass-1 block-feature gating (ALU self-loop = 0 probes) + A64 copy/fill idiom fast-path
  (unless (run-blk-feat-and-idiom) (return-from main 1))
  ;; 0c. Build-time 2-insn PC-const + ADD-imm fold (parity + invalidation + X31/SP safety)
  (unless (run-pc-const-fold) (return-from main 1))
  ;; 0d. Same-page B folding + leaf BL..RET trace superblock (self-loop, LR, SMC, refusal, XSAC skip)
  (unless (run-trace-superblock) (return-from main 1))
  ;; 0e. Two-way if/else/join diamond + forward-skip diamond inside hot self-loops
  (unless (run-diamond-selfloop) (return-from main 1))
  ;; 0f. A64 SUBS+B.NE zero-flag memcpy/memset idiom vectorization + NZCV/mem parity
  (unless (run-a64-zbranch-idiom)
    (host-write-string "FAIL a64-zbranch-idiom") (host-newline)
    (return-from main 1))
  ;; 1. Polymorphic BLR/RET/BR indirect branch loop (cold, warm, budgeted)
  (rec-reset)
  (poly-load (aref *poly-words* 22))
  (run-poly "poly cold" 200000)
  (run-poly "poly warm" 200000)
  (host-write-string "ibtc entries: ")
  (host-write-udec (rec-ibtc-entries))
  (host-newline)
  ;; Unaligned BR regression: target + 2 must not alias target in *rec-ibtc*
  (run-unaligned-br)
  (run-poly "poly budget 7" 7)
  ;; 2. Range-only os-code-gone on target 0 (must invalidate target 0's IBTC slot with 0 full resets)
  (let ((g0 *rec-gen*))
    (declare (type u32 g0))
    (poly-load +poly-target0-alt+)
    (os.horizon.kernel::os-code-gone (+ +hot-org+ +poly-target0-off+) 64)
    (when (/= *rec-stale* 0) (rec-drop-stale))
    (run-poly "poly after range-gone" 200000)
    (host-write-string "full resets on range-gone: ")
    (host-write-udec (- *rec-gen* g0))
    (host-newline))
  ;; 3. LDP/STP and 128-bit Q vector loads/stores (aligned, unaligned, page-crossing)
  (rec-reset)
  (run-mem "ldp/stp/q cold" 1000)
  (run-mem "ldp/stp/q warm" 1000)
  (run-mem "ldp/stp/q budget 3" 3)
  ;; 4. Declarative discovery + pre-translation (0 runtime compiles + parity + budget cap)
  (run-pretrans)
  ;; 5. Direct-jmp known-PC BL/B chaining + unlink/relink + tight-budget 2->6 + disp32 alignment
  (rec-reset)
  (setq *rec-last-direct-jmp* +code-full+)
  (dlink-load (aref *dlink-words* 6))
  (run-dlink "dlink cold" 10000)
  (when (and (/= *rec-last-direct-jmp* +code-full+)
             (/= (logand (+ *rec-last-direct-jmp* 1) 3) 0))
    (host-write-string "FAIL dlink disp32 unaligned: ")
    (host-write-hex *rec-last-direct-jmp* 8)
    (host-newline)
    (return-from main 1))
  (run-dlink "dlink warm" 10000)
  (run-dlink "dlink budget 3" 3)
  (let ((g0 *rec-gen*))
    (declare (type u32 g0))
    (dlink-load +dlink-callee-alt+)
    (os.horizon.kernel::os-code-gone (+ +hot-org+ 24) 16)
    (when (/= *rec-stale* 0) (rec-drop-stale))
    (run-dlink "dlink after range-gone" 10000)
    (host-write-string "dlink full resets: ")
    (host-write-udec (- *rec-gen* g0))
    (host-newline))
  ;; Tight-budget 2->6 insn unpatch/re-patch regression: replace 2-insn callee with 6-insn callee
  (dlink-load-6)
  (os.horizon.kernel::os-code-gone (+ +hot-org+ 24) 32)
  (when (/= *rec-stale* 0) (rec-drop-stale))
  (run-dlink "dlink 2->6 budget 3" 3)
  (run-dlink "dlink 2->6 budget 6" 6)
  ;; Cell exhaustion regression: saturating *rec-cells* triggers reset (cause 4),
  ;; repatches the placeholder cell 0 to a fresh cell, and executes bit-identically.
  (rec-reset)
  (dlink-load (aref *dlink-words* 6))
  (setq *rec-cells* +code-links+)
  (let ((g0 *rec-gen*)
        (slot (rec-lookup +hot-org+)))
    (declare (type u32 g0 slot))
    (when (or (= slot +rec-no-room+) (/= (- *rec-gen* g0) 1) (/= *rec-room-cause* 4) (>= *rec-cells* +code-links+))
      (host-write-string "FAIL dlink cell-exhaust: slot=") (host-write-udec slot)
      (host-write-string " gen=") (host-write-udec (- *rec-gen* g0))
      (host-write-string " cause=") (host-write-udec *rec-room-cause*)
      (host-write-string " cells=") (host-write-udec *rec-cells*)
      (host-newline)
      (return-from main 1))
    (hot-zero-cpu *ha* +hot-org+)
    (hot-zero-cpu *hb* +hot-org+)
    (let ((na (a64-run *ha* +hot-none+ 10000))
          (nb (rec-run *hb* +hot-none+ 10000)))
      (declare (type u32 na nb))
      (when (or (/= na nb) (not (hot-same-p *ha* *hb*)))
        (host-write-string "FAIL dlink cell-exhaust parity")
        (host-newline)
        (return-from main 1))))
  ;; 6. Intra-block self-loop fast back-edge (ALU, boundary budgets, 1-iter exit,
  ;;    ntargets=1 uncond, hot vector aliases, seeded-FP slow path, memory)
  (rec-reset)
  (run-selfloop-alu "selfloop alu cold" 10000)
  (run-selfloop-alu "selfloop alu budget 6" 6)
  (run-selfloop-alu "selfloop alu budget 11" 11)
  (run-selfloop-alu "selfloop alu budget 12" 12)
  (run-selfloop-alu "selfloop alu budget 17" 17)
  (run-selfloop-alu "selfloop alu 1-iter" 10000 1)
  (rec-reset)
  (run-selfloop-uncond "selfloop uncond cold" 20)
  (rec-reset)
  (run-selfloop-vec "selfloop vec cold" 10000)
  (rec-reset)
  (run-selfloop-fp "selfloop fp rz" (ash 3 22))
  (rec-reset)
  (run-selfloop-mem "selfloop mem cold" 10000)
  (run-selfloop-mem "selfloop mem budget 9" 9)
  ;; 7. Zero-register pairs (ORR W/X ZR,ZR; CSINC W/X ZR,ZR) and signed extend-reg (SXTB/SXTH/SXTW/SXTX #0..4):
  ;;    must compile natively, all but the BRK that ends them (it raises: 1 fallback), and match interpreter
  ;;    bit-for-bit (GPRs + NZCV).
  (rec-reset)
  (let ((fb0 *rec-fallback*))
    (declare (type u64 fb0))
    (dotimes (i +zr-sext-nwords+)
      (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *zr-sext-words* i)))
    (hot-zero-cpu *ha* +hot-org+)
    (hot-zero-cpu *hb* +hot-org+)
    (setf (aref (a64-x *ha*) 1) #xDEADBEEF12345678
          (aref (a64-x *ha*) 2) #xCAFEBABE87654321
          (aref (a64-x *ha*) 3) 5
          (aref (a64-x *ha*) 10) #x0000100000000100
          (aref (a64-x *ha*) 11) #x7FFFFFFF80008080
          (aref (a64-x *hb*) 1) #xDEADBEEF12345678
          (aref (a64-x *hb*) 2) #xCAFEBABE87654321
          (aref (a64-x *hb*) 3) 5
          (aref (a64-x *hb*) 10) #x0000100000000100
          (aref (a64-x *hb*) 11) #x7FFFFFFF80008080)
    (let ((na (a64-run *ha* +hot-none+ 1000))
          (nb (rec-run *hb* +hot-none+ 1000)))
      (declare (type u32 na nb))
      (when (or (/= na nb) (not (hot-same-p *ha* *hb*)) (/= *rec-fallback* (+ fb0 1)))
        (host-write-string "FAIL zr-sext parity/native: na=") (host-write-udec na)
        (host-write-string " nb=") (host-write-udec nb)
        (host-write-string " fb=") (host-write-udec (- *rec-fallback* fb0))
        (host-newline)
        (return-from main 1))))
  ;; 8. Dual-exit direct-jmp chaining for 2-target conditional branches + selective Arm-0/Arm-1 unlink
  (unless (run-dual-direct) (return-from main 1))
  0)

#-ctil (main)
