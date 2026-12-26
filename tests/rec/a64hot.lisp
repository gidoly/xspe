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

(defmacro define-cfold-words ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields)))
    `(progn
       ;; 1. ADRP X8, +0x1000; ADD X9, X8, #0x123; ADD X11, X8, X8; BRK #0 -> folds ADD X9 into immediate MOV
       ;; 1b. Same 4 insns with ADD X9, X10, #0x123 (X10 not const/aliased) -> must load X10 + add, larger code!
       (declaim (type (simple-array u32 (4)) *cf-pair-words* *cf-nofold-words* *cf-break-words*)
                (type (simple-array u32 (3)) *cf-zreg-words*))
       (defparameter *cf-pair-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 8 :immlo 1 :immhi 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 9 :rn 8 :imm12 #x123 :sh 0)
                                               ,(w 'isa.a64::add-addsub-shift-64 :rd 11 :rn 8 :rm 8 :shift 0 :imm6 0)
                                               ,(w 'isa.a64::brk :imm16 0))))
       (defparameter *cf-nofold-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 8 :immlo 1 :immhi 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 9 :rn 10 :imm12 #x123 :sh 0)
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
       (declaim (type (simple-array u32 (3)) *cf-zreg-words* *cf-w32-words*)
                (type (simple-array u32 (4)) *cf-self-words* *cf-spchain-words*))
       (defparameter *cf-zreg-words*
         (make-array 3 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 31 :immlo 1 :immhi 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 9 :rn 31 :imm12 #x123 :sh 0)
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; 4. Narrow 32-bit ADD W9, W8, #0x123 -> must NOT fold (32-bit wrap on 64-bit GPR), bit-exact!
       (defparameter *cf-w32-words*
         (make-array 3 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 8 :immlo 1 :immhi 0)
                                               ,(w 'isa.a64::add-addsub-imm-32 :rd 9 :rn 8 :imm12 #x123 :sh 0)
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; 5. Self-updating ADD X8, X8, #0x123; ADD X8, X8, #0 (plan-same NOP) -> bit-exact!
       (defparameter *cf-self-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 8 :immlo 1 :immhi 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 8 :rn 8 :imm12 #x123 :sh 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 8 :rn 8 :imm12 0 :sh 0)
                                               ,(w 'isa.a64::brk :imm16 0))))
       ;; 6. Chained ADD SP, X8, #0x10; ADD X9, SP, #0x20 -> must NOT fold through SP(31), bit-exact!
       (defparameter *cf-spchain-words*
         (make-array 4 :element-type '(unsigned-byte 32)
                       :initial-contents (list ,(w 'isa.a64::adrp :rd 8 :immlo 1 :immhi 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 31 :rn 8 :imm12 #x10 :sh 0)
                                               ,(w 'isa.a64::add-addsub-imm-64 :rd 9 :rn 31 :imm12 #x20 :sh 0)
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
      (setf (aref (isa.a64::a64-x *ha*) 10) #x5500)
      (setq na (a64-run *ha* +hot-none+ 100))
      (hot-zero-cpu *hb* +hot-org+)
      (setf (aref (isa.a64::a64-x *hb*) 10) #x5500)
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
  ;; 4. Narrow 32-bit ADD W9, W8, #0x123 -> 0 folds, bit-exact
  (rec-reset)
  (dotimes (i 3) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *cf-w32-words* i)))
  (let ((f0 *rec-const-folds*) (na 0) (nb 0))
    (declare (type u64 f0) (type u32 na nb))
    (hot-zero-cpu *ha* +hot-org+) (setq na (a64-run *ha* +hot-none+ 100))
    (hot-zero-cpu *hb* +hot-org+) (setq nb (rec-run *hb* +hot-none+ 100))
    (when (or (/= na nb) (not (hot-same-p *ha* *hb*)) (/= (- *rec-const-folds* f0) 0))
      (host-write-string "FAIL pc-const-fold w32: folds=") (host-write-udec (- *rec-const-folds* f0))
      (host-newline) (return-from run-pc-const-fold nil)))
  ;; 5. Self-updating ADD X8, X8, #0x123; ADD X8, X8, #0 -> bit-exact
  (rec-reset)
  (dotimes (i 4) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *cf-self-words* i)))
  (let ((na 0) (nb 0))
    (declare (type u32 na nb))
    (hot-zero-cpu *ha* +hot-org+) (setq na (a64-run *ha* +hot-none+ 100))
    (hot-zero-cpu *hb* +hot-org+) (setq nb (rec-run *hb* +hot-none+ 100))
    (when (or (/= na nb) (not (hot-same-p *ha* *hb*)))
      (host-write-string "FAIL pc-const-fold self") (host-newline)
      (return-from run-pc-const-fold nil)))
  ;; 6. Chained ADD SP, X8, #0x10; ADD X9, SP, #0x20 -> bit-exact
  (rec-reset)
  (dotimes (i 4) (host-wmem-write32 (+ +hot-org+ (* 4 i)) (aref *cf-spchain-words* i)))
  (let ((na 0) (nb 0))
    (declare (type u32 na nb))
    (hot-zero-cpu *ha* +hot-org+) (setq na (a64-run *ha* +hot-none+ 100))
    (hot-zero-cpu *hb* +hot-org+) (setq nb (rec-run *hb* +hot-none+ 100))
    (when (or (/= na nb) (not (hot-same-p *ha* *hb*)))
      (host-write-string "FAIL pc-const-fold spchain") (host-newline)
      (return-from run-pc-const-fold nil)))
  t)

(define-entry main "main" ()
  (host-wmem-reserve 39)
  ;; 0. Build-time 2-insn PC-const + ADD-imm fold (parity + invalidation + X31/SP safety)
  (unless (run-pc-const-fold) (return-from main 1))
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
  0)

#-ctil (main)
