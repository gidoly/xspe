;;;; a64space.lisp - Recompiler smaller guest-space masking tests (:guest-space-bits 37).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +sp-org+  #x8000000 "code base")
  (defconstant +sp-data+ #x9000000 "primary data page")
  (defconstant +sp-hi+   (ash 1 37) "first address past the 37-bit guest space"))
(defconstant +sp-none+ #xFFFFFFFFFFFFFFFF "no stop address")

(defmacro define-sp-progs ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields)))
    (let (;; Prog 1: wild address load (disp 0) at 2^37 + data -> wraps to data, X1 preserved
          (p1 (list
                (w 'isa.a64::ldr-64-uimm :rt 7 :rn 1 :imm12 0)
                (w 'isa.a64::add-addsub-imm-64 :rd 4 :rn 7 :imm12 1 :sh 0)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 2: wild address store (disp 0) at 2^37 + data + 8 -> wraps to data + 8, X1 preserved
          (p2 (list
                (w 'isa.a64::str-64-uimm :rt 5 :rn 1 :imm12 0)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 3: displacement crossing 2^37 boundary: [X1 + 16] with X1 = 2^37 - 8 -> wraps to #x8
          (p3 (list
                (w 'isa.a64::ldr-64-uimm :rt 7 :rn 1 :imm12 2)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 4: store with displacement crossing 2^37 boundary: [X1 + 24] with X1 = 2^37 - 8 -> wraps to #x10
          (p4 (list
                (w 'isa.a64::str-64-uimm :rt 5 :rn 1 :imm12 3)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 5: 128-bit vector load and store at 2^37 + data + #x20 / #x40
          (p5 (list
                (w 'isa.a64::ldr-v-q-uimm :size 0 :rt 0 :rn 1 :imm12 0)
                (w 'isa.a64::str-v-q-uimm :size 0 :rt 0 :rn 2 :imm12 0)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 6: negative displacement wraparound below 0: ldur x7, [x1, #-16] at x1 = 8 -> 2^37 - 8
          (p6 (list
                (w 'isa.a64::ldr-64-unscaled :rt 7 :rn 1 :imm9 (logand -16 #x1ff))
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 7: scaled register index crossing 2^37: ldr x7, [x1, x2, lsl #3]
          (p7 (list
                (w 'isa.a64::ldr-64-reg :rt 7 :rn 1 :rm 2 :option 3 :s 1)
                (w 'isa.a64::brk :imm16 0)))
          ;; Prog 8: stp post-index + ldp pre-index with writeback crossing 2^37
          (p8 (list
                (w 'isa.a64::stp-64-post :rt 5 :rt2 6 :rn 1 :imm7 2)
                (w 'isa.a64::ldp-64-pre :rt 7 :rt2 8 :rn 1 :imm7 (logand -2 #x7f))
                (w 'isa.a64::brk :imm16 0))))
      `(progn
         ,@(loop for (sym lst) in (list (list '*sp-p1* p1) (list '*sp-p2* p2) (list '*sp-p3* p3)
                                        (list '*sp-p4* p4) (list '*sp-p5* p5) (list '*sp-p6* p6)
                                        (list '*sp-p7* p7) (list '*sp-p8* p8))
                 append `((declaim (type (simple-array u32 (,(length lst))) ,sym))
                          (defparameter ,sym
                            (make-array ,(length lst) :element-type 'u32 :initial-contents ',lst))))))))

(define-sp-progs)

(declaim (type a64 *sp-a* *sp-b*))
(defparameter *sp-a* (make-a64))
(defparameter *sp-b* (make-a64))

(defun sp-reset (cpu pc)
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

(defun sp-same-p (a b)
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

(defmacro sp-load (base words)
  `(dotimes (i (length ,words))
     (host-wmem-write32 (+ ,base (* i 4)) (aref ,words i))))

(defun sp-say (name ok)
  (host-write-string "a64space37: ")
  (host-write-string name)
  (host-write-string (if ok " PASS" " FAIL"))
  (host-newline)
  nil)

(define-entry rec-a64space-main "main" ()
  (core:host-wmem-reserve 37)
  (rec-reset)
  (sp-load +sp-org+ *sp-p1*)
  (sp-load (+ +sp-org+ #x100) *sp-p2*)
  (sp-load (+ +sp-org+ #x200) *sp-p3*)
  (sp-load (+ +sp-org+ #x300) *sp-p4*)
  (sp-load (+ +sp-org+ #x400) *sp-p5*)
  (sp-load (+ +sp-org+ #x500) *sp-p6*)
  (sp-load (+ +sp-org+ #x600) *sp-p7*)
  (sp-load (+ +sp-org+ #x700) *sp-p8*)
  (with-isa (a64)
    (set-mem 64 +sp-data+ #x1122334455667788)
    (set-mem 64 #x8 #xAABBCCDDEEFF0011)
    (set-mem 64 (+ +sp-data+ #x20) #x0123456789ABCDEF)
    (set-mem 64 (+ +sp-data+ #x28) #xFEDCBA9876543210)
    (set-mem 64 (- +sp-hi+ 8) #x5566778899AABBCC))

  ;; 1. Wild load at 2^37 + data (disp 0)
  (let ((pc +sp-org+) (f0 *rec-fastmem-faults*) (wild (+ +sp-hi+ +sp-data+)))
    (declare (type u64 pc f0 wild))
    (sp-reset *sp-a* pc)
    (sp-reset *sp-b* pc)
    (setf (aref (a64-x *sp-a*) 1) wild (aref (a64-x *sp-b*) 1) wild)
    (a64-run *sp-a* +sp-none+ 100)
    (rec-run *sp-b* +sp-none+ 100)
    (sp-say "wild-load"
            (and (sp-same-p *sp-a* *sp-b*)
                 (= (aref (a64-x *sp-b*) 7) #x1122334455667788)
                 (= (aref (a64-x *sp-b*) 1) wild)
                 (= *rec-fastmem-faults* f0))))

  ;; 2. Wild store at 2^37 + data + 8 (disp 0)
  (let ((pc (+ +sp-org+ #x100)) (f0 *rec-fastmem-faults*) (wild (+ +sp-hi+ +sp-data+ 8)))
    (declare (type u64 pc f0 wild))
    (sp-reset *sp-a* pc)
    (sp-reset *sp-b* pc)
    (setf (aref (a64-x *sp-a*) 1) wild (aref (a64-x *sp-b*) 1) wild
          (aref (a64-x *sp-a*) 5) #xCAFEBABE12345678 (aref (a64-x *sp-b*) 5) #xCAFEBABE12345678)
    (with-isa (a64) (set-mem 64 (+ +sp-data+ 8) 0))
    (a64-run *sp-a* +sp-none+ 100)
    (let ((ma (with-isa (a64) (mem 64 (+ +sp-data+ 8)))))
      (declare (type u64 ma))
      (with-isa (a64) (set-mem 64 (+ +sp-data+ 8) 0))
      (rec-run *sp-b* +sp-none+ 100)
      (let ((mb (with-isa (a64) (mem 64 (+ +sp-data+ 8)))))
        (declare (type u64 mb))
        (sp-say "wild-store"
                (and (sp-same-p *sp-a* *sp-b*)
                     (= ma #xCAFEBABE12345678) (= mb ma)
                     (= (aref (a64-x *sp-b*) 1) wild)
                     (= *rec-fastmem-faults* f0))))))

  ;; 3. Displacement wrapping past 2^37: [2^37 - 8 + 16] -> #x8
  (let ((pc (+ +sp-org+ #x200)) (f0 *rec-fastmem-faults*) (edge (- +sp-hi+ 8)))
    (declare (type u64 pc f0 edge))
    (sp-reset *sp-a* pc)
    (sp-reset *sp-b* pc)
    (setf (aref (a64-x *sp-a*) 1) edge (aref (a64-x *sp-b*) 1) edge)
    (a64-run *sp-a* +sp-none+ 100)
    (rec-run *sp-b* +sp-none+ 100)
    (sp-say "disp-wrap-load"
            (and (sp-same-p *sp-a* *sp-b*)
                 (= (aref (a64-x *sp-b*) 7) #xAABBCCDDEEFF0011)
                 (= (aref (a64-x *sp-b*) 1) edge)
                 (= *rec-fastmem-faults* f0))))

  ;; 4. Store displacement wrapping past 2^37: [2^37 - 8 + 24] -> #x10
  (let ((pc (+ +sp-org+ #x300)) (f0 *rec-fastmem-faults*) (edge (- +sp-hi+ 8)))
    (declare (type u64 pc f0 edge))
    (sp-reset *sp-a* pc)
    (sp-reset *sp-b* pc)
    (setf (aref (a64-x *sp-a*) 1) edge (aref (a64-x *sp-b*) 1) edge
          (aref (a64-x *sp-a*) 5) #xDEADBEEF87654321 (aref (a64-x *sp-b*) 5) #xDEADBEEF87654321)
    (with-isa (a64) (set-mem 64 #x10 0))
    (a64-run *sp-a* +sp-none+ 100)
    (let ((ma (with-isa (a64) (mem 64 #x10))))
      (declare (type u64 ma))
      (with-isa (a64) (set-mem 64 #x10 0))
      (rec-run *sp-b* +sp-none+ 100)
      (let ((mb (with-isa (a64) (mem 64 #x10))))
        (declare (type u64 mb))
        (sp-say "disp-wrap-store"
                (and (sp-same-p *sp-a* *sp-b*)
                     (= ma #xDEADBEEF87654321) (= mb ma)
                     (= (aref (a64-x *sp-b*) 1) edge)
                     (= *rec-fastmem-faults* f0))))))

  ;; 5. Wild 128-bit vector load and store at 2^37 + data + #x20 / #x40
  (let ((pc (+ +sp-org+ #x400)) (f0 *rec-fastmem-faults*)
        (wsrc (+ +sp-hi+ +sp-data+ #x20)) (wdst (+ +sp-hi+ +sp-data+ #x40)))
    (declare (type u64 pc f0 wsrc wdst))
    (sp-reset *sp-a* pc)
    (sp-reset *sp-b* pc)
    (setf (aref (a64-x *sp-a*) 1) wsrc (aref (a64-x *sp-b*) 1) wsrc
          (aref (a64-x *sp-a*) 2) wdst (aref (a64-x *sp-b*) 2) wdst)
    (with-isa (a64) (set-mem 64 (+ +sp-data+ #x40) 0) (set-mem 64 (+ +sp-data+ #x48) 0))
    (a64-run *sp-a* +sp-none+ 100)
    (with-isa (a64) (set-mem 64 (+ +sp-data+ #x40) 0) (set-mem 64 (+ +sp-data+ #x48) 0))
    (rec-run *sp-b* +sp-none+ 100)
    (let ((lo (with-isa (a64) (mem 64 (+ +sp-data+ #x40))))
          (hi (with-isa (a64) (mem 64 (+ +sp-data+ #x48)))))
      (declare (type u64 lo hi))
      (sp-say "wild-vec128"
              (and (sp-same-p *sp-a* *sp-b*)
                   (= lo #x0123456789ABCDEF) (= hi #xFEDCBA9876543210)
                   (= (aref (a64-x *sp-b*) 1) wsrc) (= (aref (a64-x *sp-b*) 2) wdst)
                   (= *rec-fastmem-faults* f0)))))

  ;; 6. Negative displacement wraparound below 0: ldur x7, [x1, #-16] at x1 = 8 -> 2^37 - 8
  (let ((pc (+ +sp-org+ #x500)) (f0 *rec-fastmem-faults*))
    (declare (type u64 pc f0))
    (sp-reset *sp-a* pc)
    (sp-reset *sp-b* pc)
    (setf (aref (a64-x *sp-a*) 1) 8 (aref (a64-x *sp-b*) 1) 8)
    (a64-run *sp-a* +sp-none+ 100)
    (rec-run *sp-b* +sp-none+ 100)
    (sp-say "neg-disp-wrap"
            (and (sp-same-p *sp-a* *sp-b*)
                 (= (aref (a64-x *sp-b*) 7) #x5566778899AABBCC)
                 (= (aref (a64-x *sp-b*) 1) 8)
                 (= *rec-fastmem-faults* f0))))

  ;; 7. Scaled register index crossing 2^37: ldr x7, [x1, x2, lsl #3] -> wraps to +sp-data+
  (let ((pc (+ +sp-org+ #x600)) (f0 *rec-fastmem-faults*) (idx (ash 1 34)))
    (declare (type u64 pc f0 idx))
    (sp-reset *sp-a* pc)
    (sp-reset *sp-b* pc)
    (setf (aref (a64-x *sp-a*) 1) +sp-data+ (aref (a64-x *sp-b*) 1) +sp-data+
          (aref (a64-x *sp-a*) 2) idx (aref (a64-x *sp-b*) 2) idx)
    (a64-run *sp-a* +sp-none+ 100)
    (rec-run *sp-b* +sp-none+ 100)
    (sp-say "scaled-index"
            (and (sp-same-p *sp-a* *sp-b*)
                 (= (aref (a64-x *sp-b*) 7) #x1122334455667788)
                 (= (aref (a64-x *sp-b*) 1) +sp-data+)
                 (= (aref (a64-x *sp-b*) 2) idx)
                 (= *rec-fastmem-faults* f0))))

  ;; 8. stp post-index + ldp pre-index with writeback crossing 2^37 (straddling 2^37 - 8 and 0)
  (let ((pc (+ +sp-org+ #x700)) (f0 *rec-fastmem-faults*) (edge (- +sp-hi+ 8)))
    (declare (type u64 pc f0 edge))
    (sp-reset *sp-a* pc)
    (sp-reset *sp-b* pc)
    (setf (aref (a64-x *sp-a*) 1) edge (aref (a64-x *sp-b*) 1) edge
          (aref (a64-x *sp-a*) 5) #x13579BDF2468ACE0 (aref (a64-x *sp-b*) 5) #x13579BDF2468ACE0
          (aref (a64-x *sp-a*) 6) #xF0E1D2C3B4A59687 (aref (a64-x *sp-b*) 6) #xF0E1D2C3B4A59687)
    (with-isa (a64) (set-mem 64 edge 0) (set-mem 64 0 0))
    (a64-run *sp-a* +sp-none+ 100)
    (let ((ma0 (with-isa (a64) (mem 64 edge)))
          (ma1 (with-isa (a64) (mem 64 0))))
      (declare (type u64 ma0 ma1))
      (with-isa (a64) (set-mem 64 edge 0) (set-mem 64 0 0))
      (rec-run *sp-b* +sp-none+ 100)
      (let ((mb0 (with-isa (a64) (mem 64 edge)))
            (mb1 (with-isa (a64) (mem 64 0))))
        (declare (type u64 mb0 mb1))
        (sp-say "ldp-stp-wb-wrap"
                (and (sp-same-p *sp-a* *sp-b*)
                     (= ma0 #x13579BDF2468ACE0) (= mb0 ma0)
                     (= ma1 #xF0E1D2C3B4A59687) (= mb1 ma1)
                     (= (aref (a64-x *sp-b*) 7) #x13579BDF2468ACE0)
                     (= (aref (a64-x *sp-b*) 8) #xF0E1D2C3B4A59687)
                     (= (aref (a64-x *sp-b*) 1) edge)
                     (= *rec-fastmem-faults* f0))))))

  ;; 9. Verify rec-wide-space-mask-bits keeps safety mask when gb < space and returns nil when gb == space
  (sp-say "mask-bits-check"
          (= #.(if (and (getf (core::find-mem 'isa.a64::a64 nil) :fastmem)
                        (eql (rec-wide-space-mask-bits 64) 37)
                        (eql (rec-wide-space-mask-bits 39) 37)
                        (null (rec-wide-space-mask-bits 37)))
                   1 0)
             1))
  0)
