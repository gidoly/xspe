;;;; fastmem.lisp - Host-neutral FastMem mid-block fault recovery tests (direct, chained,
;;;; self-loop, guarded-page retry precedence, hot/write-first GPRs, NZCV, and 128-bit vectors).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +fm-org+   #x8000000 "code base")
  (defconstant +fm-data+  #x9000000 "primary mapped data page")
  (defconstant +fm-guard+ #x9010000 "guarded 64 KiB page for retry-in-place precedence test")
  (defconstant +fm-oob+   #x0080000009000000 "non-canonical out-of-range address wrapping to +fm-data+"))
(defconstant +fm-none+ #xFFFFFFFFFFFFFFFF "no stop address")

;;; ---- Retry-in-place wmem_fault handler (verifies guard_fault precedence over fastmem_veh) ----

(declaim (type u32 *fm-guard-hits*))
(defparameter *fm-guard-hits* 0)

(core:define-entry fm-wmem-fault "wmem_fault" (ea)
  (declare (type (unsigned-byte 64) ea))
  (if (and (>= ea +fm-guard+) (< ea (+ +fm-guard+ #x10000)))
      (progn
        (setq *fm-guard-hits* (+ *fm-guard-hits* 1))
        (core:host-wmem-guard +fm-guard+ #x10000 0)
        1)
      0))

;;; ---- Test programs (encoded via DEFINSN) ---------------------------------------------------

(defmacro define-fm-progs ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))
         (rel (from to bits) (ldb (byte bits 0) (- to from))))
    (let (;; Prog 1: Direct block mid-block out-of-range load with hot GPRs, cold GPR,
          ;; write-first post-fault GPR sentinel (x20), and live NZCV flags
          (p1 (list
                (w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 #x11 :sh 0)       ; 0 hot x4
                (w 'isa.a64::add-addsub-imm-64 :rd 5 :rn 4 :imm12 #x22 :sh 0)       ; 1 hot x5
                (w 'isa.a64::eor-log-shift-64 :rd 6 :rn 4 :rm 5 :shift 0 :imm6 0)   ; 2 hot x6
                (w 'isa.a64::add-addsub-imm-64 :rd 19 :rn 19 :imm12 #x33 :sh 0)     ; 3 cold x19
                (w 'isa.a64::subs-addsub-imm-64 :rd 31 :rn 4 :imm12 #x11 :sh 0)     ; 4 set NZCV (Z=1,C=1)
                (w 'isa.a64::ldr-64-uimm :rt 7 :rn 1 :imm12 2)                      ; 5 FAULT: [x1 + 16]
                ;; Post-fault: write-first hot x20 + consume loaded x7 + check NZCV via CSINC
                (w 'isa.a64::movz-64 :rd 20 :imm16 #x5555 :hw 0)                    ; 6
                (w 'isa.a64::add-addsub-imm-64 :rd 20 :rn 20 :imm12 1 :sh 0)        ; 7
                (w 'isa.a64::add-addsub-imm-64 :rd 20 :rn 20 :imm12 2 :sh 0)        ; 8
                (w 'isa.a64::csinc-64 :rd 8 :rn 7 :rm 6 :cond 0)                    ; 9 EQ: x8 = x7 (Z=1!)
                (w 'isa.a64::add-addsub-shift-64 :rd 4 :rn 4 :rm 8 :shift 0 :imm6 0); 10
                (w 'isa.a64::add-addsub-shift-64 :rd 5 :rn 5 :rm 20 :shift 0 :imm6 0); 11
                (w 'isa.a64::brk :imm16 0)))                                        ; 12
          ;; Prog 2: Direct block mid-block out-of-range store
          (p2 (list
                (w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 #x40 :sh 0)       ; 0
                (w 'isa.a64::add-addsub-imm-64 :rd 5 :rn 4 :imm12 #x50 :sh 0)       ; 1
                (w 'isa.a64::str-64-uimm :rt 5 :rn 1 :imm12 3)                      ; 2 FAULT: [x1 + 24]
                (w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 7 :sh 0)          ; 3
                (w 'isa.a64::brk :imm16 0)))                                        ; 4
          ;; Prog 3: Guarded page retry-in-place (must hit wmem_fault, 0 fastmem bailouts)
          (p3 (list
                (w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 5 :sh 0)          ; 0
                (w 'isa.a64::ldr-64-uimm :rt 7 :rn 1 :imm12 0)                      ; 1 GUARDED: [x1]
                (w 'isa.a64::add-addsub-shift-64 :rd 4 :rn 4 :rm 7 :shift 0 :imm6 0); 2
                (w 'isa.a64::brk :imm16 0)))                                        ; 3
          ;; Prog 4: Chained block mid-block out-of-range fault (Block A loops 4x -> Block B faults)
          (p4 (list
                ;; Block A: loop x0 = 4 down to 0
                (w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 3 :sh 0)          ; 0 loop
                (w 'isa.a64::sub-addsub-imm-64 :rd 0 :rn 0 :imm12 1 :sh 0)          ; 1
                (w 'isa.a64::cbnz-64 :rt 0 :imm19 (rel 2 0 19))                     ; 2
                ;; Block B: chained target, faults mid-block at insn 2
                (w 'isa.a64::add-addsub-imm-64 :rd 5 :rn 4 :imm12 9 :sh 0)          ; 3
                (w 'isa.a64::add-addsub-imm-64 :rd 6 :rn 5 :imm12 1 :sh 0)          ; 4
                (w 'isa.a64::ldr-64-uimm :rt 7 :rn 1 :imm12 1)                      ; 5 FAULT: [x1 + 8]
                (w 'isa.a64::add-addsub-shift-64 :rd 4 :rn 6 :rm 7 :shift 0 :imm6 0); 6
                (w 'isa.a64::brk :imm16 0)))                                        ; 7
          ;; Prog 5: Self-loop iter-2+ mid-block fault (x2 = valid addr, x3 = oob addr, x1 starts = x2)
          ;; Iter 1 loads [x2], swaps x1 <- x3; iter 2 faults on [x3], swaps x1 <- x2; iter 3 loads [x2]
          (p5 (list
                (w 'isa.a64::ldr-64-uimm :rt 7 :rn 1 :imm12 0)                      ; 0 loop: FAULT on iter 2
                (w 'isa.a64::add-addsub-shift-64 :rd 4 :rn 4 :rm 7 :shift 0 :imm6 0); 1
                (w 'isa.a64::eor-log-shift-64 :rd 1 :rn 1 :rm 2 :shift 0 :imm6 0)   ; 2 x1 ^= (x2 ^ x3)
                (w 'isa.a64::sub-addsub-imm-64 :rd 0 :rn 0 :imm12 1 :sh 0)          ; 3
                (w 'isa.a64::cbnz-64 :rt 0 :imm19 (rel 4 0 19))                     ; 4
                (w 'isa.a64::brk :imm16 0)))                                        ; 5
          ;; Prog 6: Live 128-bit vector registers (Q0/Q1) across mid-block out-of-range fault
          (p6 (list
                (w 'isa.a64::ldr-v-q-uimm :size 0 :rt 0 :rn 2 :imm12 0)             ; 0 Q0 = [x2]
                (w 'isa.a64::ldr-v-q-uimm :size 0 :rt 1 :rn 2 :imm12 1)             ; 1 Q1 = [x2+16]
                (w 'isa.a64::ldr-64-uimm :rt 7 :rn 1 :imm12 2)                      ; 2 FAULT: [x1+16]
                (w 'isa.a64::str-v-q-uimm :size 0 :rt 0 :rn 3 :imm12 0)             ; 3 [x3] = Q0
                (w 'isa.a64::str-v-q-uimm :size 0 :rt 1 :rn 3 :imm12 1)             ; 4 [x3+16] = Q1
                (w 'isa.a64::add-addsub-shift-64 :rd 4 :rn 4 :rm 7 :shift 0 :imm6 0); 5
                (w 'isa.a64::brk :imm16 0)))                                        ; 6
          ;; Prog 7: 2-way if/else/join diamond with FastMem loads/stores in Arm, Else, and Join
          ;; + write-first GPR (x20) + live NZCV + live 128-bit vector Q0
          (p7 (list
                ;; Head [0..2]
                (w 'isa.a64::eor-advsimd :q 1 :rd 0 :rn 0 :rm 1)                    ; 0 Q0 ^= Q1 (live dirty 128b vec)
                (w 'isa.a64::subs-addsub-imm-64 :rd 31 :rn 4 :imm12 #x10 :sh 0)     ; 1 set NZCV (Z=1 when x4=#x10)
                (w 'isa.a64::cbnz-64 :rt 0 :imm19 (rel 2 7 19))                     ; 2 if x0 != 0 -> Else (7)
                ;; Arm [3..6] (FT path; insn 6 is elided B Join)
                (w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 #x11 :sh 0)       ; 3
                (w 'isa.a64::ldr-64-uimm :rt 7 :rn 1 :imm12 0)                      ; 4 FT Arm FAULT: [x1]
                (w 'isa.a64::movz-64 :rd 20 :imm16 #x1234 :hw 0)                    ; 5 write-first x20
                (w 'isa.a64::b-uncond :imm26 (rel 6 10 26))                         ; 6 B Join (10)
                ;; Else [7..9] (TK path)
                (w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 4 :imm12 #x22 :sh 0)       ; 7
                (w 'isa.a64::str-64-uimm :rt 4 :rn 1 :imm12 3)                      ; 8 TK Else FAULT: [x1+24]
                (w 'isa.a64::movz-64 :rd 20 :imm16 #x5678 :hw 0)                    ; 9 write-first x20
                ;; Join [10..15]
                (w 'isa.a64::csinc-64 :rd 8 :rn 4 :rm 20 :cond 0)                   ; 10 EQ: x8 = x4 (Z=1!)
                (w 'isa.a64::ldr-64-uimm :rt 9 :rn 5 :imm12 1)                      ; 11 FT/TK Join FAULT: [x5+8]
                (w 'isa.a64::add-addsub-shift-64 :rd 4 :rn 8 :rm 9 :shift 0 :imm6 0); 12
                (w 'isa.a64::eor-advsimd :q 1 :rd 0 :rn 0 :rm 2)                    ; 13 Q0 ^= Q2 (verifies Q0 intact)
                (w 'isa.a64::add-addsub-shift-64 :rd 4 :rn 4 :rm 7 :shift 0 :imm6 0); 14
                (w 'isa.a64::b-uncond :imm26 (rel 15 16 26))                        ; 15 B brk (16)
                (w 'isa.a64::brk :imm16 0))))                                       ; 16
      `(progn
         ,@(loop for (sym lst) in (list (list '*fm-p1* p1) (list '*fm-p2* p2) (list '*fm-p3* p3)
                                        (list '*fm-p4* p4) (list '*fm-p5* p5) (list '*fm-p6* p6)
                                        (list '*fm-p7* p7))
                 append `((declaim (type (simple-array u32 (,(length lst))) ,sym))
                          (defparameter ,sym
                            (make-array ,(length lst) :element-type 'u32 :initial-contents ',lst))))))))

(define-fm-progs)

(declaim (type a64 *fm-a* *fm-b*))
(defparameter *fm-a* (make-a64))
(defparameter *fm-b* (make-a64))

(defun fm-reset-cpu (cpu pc)
  (declare (type a64 cpu) (type u64 pc))
  (dotimes (i 32)
    (setf (aref (a64-x cpu) i) 0
          (aref (a64-v cpu) i) 0))
  (setf (a64-pc cpu) pc
        (a64-npc cpu) pc
        (a64-nzcv cpu) 0
        (a64-fpcr cpu) 0
        (a64-fpsr cpu) 0
        (a64-exc cpu) 0)
  nil)

(defun fm-same-p (a b)
  (declare (type a64 a b))
  (let ((ok 1))
    (declare (type u8 ok))
    (dotimes (i 32)
      (when (or (/= (aref (a64-x a) i) (aref (a64-x b) i))
                (/= (aref (a64-v a) i) (aref (a64-v b) i)))
        (setq ok 0)))
    (when (or (/= (a64-pc a) (a64-pc b))
              (/= (a64-nzcv a) (a64-nzcv b))
              (/= (a64-exc a) (a64-exc b)))
      (setq ok 0))
    (= ok 1)))

(defmacro fm-load-prog (base words)
  `(dotimes (i (length ,words))
     (host-wmem-write32 (+ ,base (* i 4)) (aref ,words i))))

(defun fm-check (label na nb ok)
  (declare (type u32 na nb))
  (host-write-string "fastmem: ")
  (host-write-string label)
  (host-write-string (if (and (= na nb) ok) " PASS" " FAIL"))
  (host-newline)
  nil)

(define-entry rec-fastmem-main "main" ()
  (host-wmem-reserve 39)
  ;; Seed primary data page (+fm-data+)
  (host-wmem-write64 (+ +fm-data+ 0)  #x1122334455667788)
  (host-wmem-write64 (+ +fm-data+ 8)  #xAABBCCDDEEFF0011)
  (host-wmem-write64 (+ +fm-data+ 16) #x0123456789ABCDEF)
  (host-wmem-write64 (+ +fm-data+ 24) 0)
  (host-wmem-write64 (+ +fm-data+ 32) #xCAFEBABEDEADBEEF)
  (host-wmem-write64 (+ +fm-data+ 40) #xFEEDFACED00DFEED)
  (host-wmem-write64 (+ +fm-data+ 48) #x13579BDF2468ACE0)
  (host-wmem-write64 (+ +fm-data+ 56) #x0F1E2D3C4B5A6978)
  (host-wmem-write64 (+ +fm-guard+ 0) #x5566778899AABBCC)

  ;; Test 1: Direct mid-block out-of-range load
  (let ((pc +fm-org+) (f0 *rec-fastmem-faults*))
    (declare (type u64 pc f0))
    (fm-load-prog pc *fm-p1*)
    (rec-reset)
    (fm-reset-cpu *fm-a* pc)
    (setf (aref (a64-x *fm-a*) 1) +fm-oob+
          (aref (a64-x *fm-a*) 4) #x100
          (aref (a64-x *fm-a*) 19) #x200
          (aref (a64-x *fm-a*) 20) #x9999)
    (fm-reset-cpu *fm-b* pc)
    (setf (aref (a64-x *fm-b*) 1) +fm-oob+
          (aref (a64-x *fm-b*) 4) #x100
          (aref (a64-x *fm-b*) 19) #x200
          (aref (a64-x *fm-b*) 20) #x9999)
    (let ((na (a64-run *fm-a* +fm-none+ 100))
          (nb (rec-run *fm-b* +fm-none+ 100)))
      (fm-check "direct-oob-load" na nb
                (and (fm-same-p *fm-a* *fm-b*) (> *rec-fastmem-faults* f0)))))

  ;; Test 2: Direct mid-block out-of-range store
  (let ((pc (+ +fm-org+ #x100)) (f0 *rec-fastmem-faults*))
    (declare (type u64 pc f0))
    (fm-load-prog pc *fm-p2*)
    (rec-reset)
    (host-wmem-write64 (+ +fm-data+ 24) 0)
    (fm-reset-cpu *fm-a* pc)
    (setf (aref (a64-x *fm-a*) 1) +fm-oob+ (aref (a64-x *fm-a*) 4) #x10)
    (let ((na (a64-run *fm-a* +fm-none+ 100))
          (ma (host-wmem-read64 (+ +fm-data+ 24))))
      (host-wmem-write64 (+ +fm-data+ 24) 0)
      (fm-reset-cpu *fm-b* pc)
      (setf (aref (a64-x *fm-b*) 1) +fm-oob+ (aref (a64-x *fm-b*) 4) #x10)
      (let ((nb (rec-run *fm-b* +fm-none+ 100))
            (mb (host-wmem-read64 (+ +fm-data+ 24))))
        (fm-check "direct-oob-store" na nb
                  (and (fm-same-p *fm-a* *fm-b*) (= ma mb) (> *rec-fastmem-faults* f0))))))

  ;; Test 3: Guarded page retry-in-place precedence (guard_fault before fastmem_veh)
  (let ((pc (+ +fm-org+ #x200)) (f0 *rec-fastmem-faults*) (g0 *fm-guard-hits*))
    (declare (type u64 pc f0) (type u32 g0))
    (fm-load-prog pc *fm-p3*)
    (rec-reset)
    (fm-reset-cpu *fm-a* pc)
    (setf (aref (a64-x *fm-a*) 1) +fm-guard+ (aref (a64-x *fm-a*) 4) #x10)
    (let ((na (a64-run *fm-a* +fm-none+ 100)))
      (let ((gr (core:host-wmem-guard +fm-guard+ #x10000 1)))
        (declare (type s32 gr))
        (fm-reset-cpu *fm-b* pc)
        (setf (aref (a64-x *fm-b*) 1) +fm-guard+ (aref (a64-x *fm-b*) 4) #x10)
        (let ((nb (rec-run *fm-b* +fm-none+ 100)))
          (fm-check "guard-retry-precedence" na nb
                    (and (fm-same-p *fm-a* *fm-b*)
                         (= *rec-fastmem-faults* f0)
                         (or (< gr 0) (> *fm-guard-hits* g0))))))))

  ;; Test 4: Chained block mid-block out-of-range fault
  (let ((pc (+ +fm-org+ #x300)) (f0 *rec-fastmem-faults*))
    (declare (type u64 pc f0))
    (fm-load-prog pc *fm-p4*)
    (rec-reset)
    ;; First warm the chain with valid address so Block A -> Block B is linked
    (fm-reset-cpu *fm-b* pc)
    (setf (aref (a64-x *fm-b*) 0) 4 (aref (a64-x *fm-b*) 1) +fm-data+)
    (rec-run *fm-b* +fm-none+ 200)
    (setq f0 *rec-fastmem-faults*)
    ;; Now run chained with out-of-range x1
    (fm-reset-cpu *fm-a* pc)
    (setf (aref (a64-x *fm-a*) 0) 4 (aref (a64-x *fm-a*) 1) +fm-oob+ (aref (a64-x *fm-a*) 4) #x77)
    (fm-reset-cpu *fm-b* pc)
    (setf (aref (a64-x *fm-b*) 0) 4 (aref (a64-x *fm-b*) 1) +fm-oob+ (aref (a64-x *fm-b*) 4) #x77)
    (let ((na (a64-run *fm-a* +fm-none+ 200))
          (nb (rec-run *fm-b* +fm-none+ 200)))
      (fm-check "chained-oob-load" na nb
                (and (fm-same-p *fm-a* *fm-b*) (> *rec-fastmem-faults* f0)))))

  ;; Test 5: Self-loop iter-2+ mid-block out-of-range fault
  (let ((pc (+ +fm-org+ #x400)) (f0 *rec-fastmem-faults*)
        (flip (logxor +fm-data+ +fm-oob+)))
    (declare (type u64 pc f0 flip))
    (fm-load-prog pc *fm-p5*)
    (rec-reset)
    (fm-reset-cpu *fm-a* pc)
    (setf (aref (a64-x *fm-a*) 0) 3 (aref (a64-x *fm-a*) 1) +fm-data+ (aref (a64-x *fm-a*) 2) flip)
    (fm-reset-cpu *fm-b* pc)
    (setf (aref (a64-x *fm-b*) 0) 3 (aref (a64-x *fm-b*) 1) +fm-data+ (aref (a64-x *fm-b*) 2) flip)
    (let ((na (a64-run *fm-a* +fm-none+ 200))
          (nb (rec-run *fm-b* +fm-none+ 200)))
      (fm-check "self-loop-iter2-fault" na nb
                (and (fm-same-p *fm-a* *fm-b*) (> *rec-fastmem-faults* f0)))))

  ;; Test 6: Live 128-bit vector registers across mid-block out-of-range fault
  (let ((pc (+ +fm-org+ #x500)) (f0 *rec-fastmem-faults*))
    (declare (type u64 pc f0))
    (fm-load-prog pc *fm-p6*)
    (rec-reset)
    (fm-reset-cpu *fm-a* pc)
    (setf (aref (a64-x *fm-a*) 1) +fm-oob+
          (aref (a64-x *fm-a*) 2) (+ +fm-data+ 32)
          (aref (a64-x *fm-a*) 3) (+ +fm-data+ #x100))
    (let ((na (a64-run *fm-a* +fm-none+ 100)))
      (fm-reset-cpu *fm-b* pc)
      (setf (aref (a64-x *fm-b*) 1) +fm-oob+
            (aref (a64-x *fm-b*) 2) (+ +fm-data+ 32)
            (aref (a64-x *fm-b*) 3) (+ +fm-data+ #x200))
      (let ((nb (rec-run *fm-b* +fm-none+ 100))
            (vok (and (= (host-wmem-read64 (+ +fm-data+ #x100)) (host-wmem-read64 (+ +fm-data+ #x200)))
                      (= (host-wmem-read64 (+ +fm-data+ #x108)) (host-wmem-read64 (+ +fm-data+ #x208)))
                      (= (host-wmem-read64 (+ +fm-data+ #x110)) (host-wmem-read64 (+ +fm-data+ #x210)))
                      (= (host-wmem-read64 (+ +fm-data+ #x118)) (host-wmem-read64 (+ +fm-data+ #x218))))))
        ;; Restore x3 before comparing CPU structs
        (setf (aref (a64-x *fm-b*) 3) (+ +fm-data+ #x100))
        (fm-check "vec128-oob-load" na nb
                  (and vok (fm-same-p *fm-a* *fm-b*) (> *rec-fastmem-faults* f0))))))

  ;; Test 7: Full-space :fastmem t has nil rec-wide-space-mask-bits and survives repeated faults
  (let ((mask-ok #.(if (and (getf (core::find-mem 'isa.a64::a64 nil) :fastmem)
                            (null (rec-wide-space-mask-bits (getf (core::find-mem 'isa.a64::a64 nil) :space))))
                       1 0))
        (pc +fm-org+)
        (f0 *rec-fastmem-faults*))
    (declare (type u8 mask-ok) (type u64 pc f0))
    (fm-load-prog pc *fm-p1*)
    (fm-reset-cpu *fm-a* pc)
    (setf (aref (a64-x *fm-a*) 1) +fm-oob+)
    (let ((na (a64-run *fm-a* +fm-none+ 100)))
      (fm-reset-cpu *fm-b* pc)
      (setf (aref (a64-x *fm-b*) 1) +fm-oob+)
      (let ((nb1 (rec-run *fm-b* +fm-none+ 100)))
        (fm-reset-cpu *fm-b* pc)
        (setf (aref (a64-x *fm-b*) 1) +fm-oob+)
        (let ((nb2 (rec-run *fm-b* +fm-none+ 100)))
          (fm-check "repeated-fault-unmasked" na nb2
                    (and (= mask-ok 1) (= nb1 na) (fm-same-p *fm-a* *fm-b*) (>= *rec-fastmem-faults* (+ f0 2))))))))

  ;; Test 8: 2-way if/else/join diamond with FastMem faults in FT Arm, FT Join, TK Else, and TK Join
  (let ((pc (+ +fm-org+ #x600)) (r0 *rec-regions*)
        (q0-init (logior (the (unsigned-byte 128) #xCAFEBABEDEADBEEF)
                         (ash (the (unsigned-byte 128) #xFEEDFACED00DFEED) 64)))
        (q1-init (logior (the (unsigned-byte 128) #x13579BDF2468ACE0)
                         (ash (the (unsigned-byte 128) #x0F1E2D3C4B5A6978) 64)))
        (q2-init (logior (the (unsigned-byte 128) #x0123456789ABCDEF)
                         (ash (the (unsigned-byte 128) #xFEDCBA9876543210) 64))))
    (declare (type u64 pc r0) (type (unsigned-byte 128) q0-init q1-init q2-init))
    (fm-load-prog pc *fm-p7*)
    (rec-reset)
    (dotimes (case-i 4)
      (let* ((tk (if (>= case-i 2) 1 0))
             (x1 (if (or (= case-i 0) (= case-i 2)) +fm-oob+ +fm-data+))
             (x5 (if (or (= case-i 1) (= case-i 3)) +fm-oob+ +fm-data+))
             (f0 *rec-fastmem-faults*)
             (na 0) (nb 0) (ma 0) (mb 0))
        (declare (type u64 tk x1 x5 f0 ma mb) (type u32 na nb))
        (host-wmem-write64 (+ +fm-data+ 24) 0)
        (fm-reset-cpu *fm-a* pc)
        (setf (aref (a64-x *fm-a*) 0) tk
              (aref (a64-x *fm-a*) 1) x1
              (aref (a64-x *fm-a*) 4) #x10
              (aref (a64-x *fm-a*) 5) x5
              (aref (a64-x *fm-a*) 7) #x77
              (aref (a64-x *fm-a*) 20) #x9999
              (aref (a64-v *fm-a*) 0) q0-init
              (aref (a64-v *fm-a*) 1) q1-init
              (aref (a64-v *fm-a*) 2) q2-init)
        (setq na (a64-run *fm-a* +fm-none+ 100)
              ma (host-wmem-read64 (+ +fm-data+ 24)))
        (host-wmem-write64 (+ +fm-data+ 24) 0)
        (fm-reset-cpu *fm-b* pc)
        (setf (aref (a64-x *fm-b*) 0) tk
              (aref (a64-x *fm-b*) 1) x1
              (aref (a64-x *fm-b*) 4) #x10
              (aref (a64-x *fm-b*) 5) x5
              (aref (a64-x *fm-b*) 7) #x77
              (aref (a64-x *fm-b*) 20) #x9999
              (aref (a64-v *fm-b*) 0) q0-init
              (aref (a64-v *fm-b*) 1) q1-init
              (aref (a64-v *fm-b*) 2) q2-init)
        (setq nb (rec-run *fm-b* +fm-none+ 100)
              mb (host-wmem-read64 (+ +fm-data+ 24)))
        (fm-check (case case-i
                    (0 "diamond-ft-arm")
                    (1 "diamond-ft-join")
                    (2 "diamond-tk-else")
                    (t "diamond-tk-join"))
                  na nb
                  (and (= ma mb) (fm-same-p *fm-a* *fm-b*)
                       (> *rec-regions* r0)
                       (= *rec-fastmem-faults* (+ f0 1)))))))
  0)
