;;;; vrfpdiff.lisp - VR4300 FP arithmetic, conversions, and compares recompiled onto x86-64 against the interpreter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each single-instruction test terminates its block immediately with MFC0 r0, r12
;;;; (an outside-p instruction, so block len = 1) and runs with budget 1, asserting
;;;; runtime (rec-entered) > 0 and (rec-ran-native) > 0 on native cases. Also tests
;;;; non-RNE rounding (RM=1,2,3), cvt.{s,d}.{w,l} (including +-2^55 edges), -inf,
;;;; overflow, sticky Flags vs Cause clearing, mid-block CTC1 FCR31 switches, and
;;;; delay-slot trapping FPU ops (Cause.BD=1).

(in-package :rec)

(defconstant +org+ #x1000)
(defconstant +mfc0-stop+ #x40006000) ; MFC0 r0, r12 (outside-p): terminates a block cleanly

(defmacro define-fp-test-words ()
  (let ((bin-s '("add.s" "sub.s" "mul.s" "div.s"))
        (bin-d '("add.d" "sub.d" "mul.d" "div.d"))
        (un-s  '("sqrt.s" "abs.s" "neg.s"))
        (un-d  '("sqrt.d" "abs.d" "neg.d"))
        (cmps  '("f" "un" "eq" "ueq" "olt" "ult" "ole" "ule"
                 "sf" "ngle" "seq" "ngl" "lt" "nge" "le" "ngt")))
    `(progn
       (declaim (type (simple-array u32 (4)) *bin-s* *bin-d*)
                (type (simple-array u32 (3)) *un-s* *un-d*)
                (type (simple-array u32 (16)) *cmp-s* *cmp-d*)
                (type u32 *add-s-odd* *add-d-odd* *cvt-sd* *cvt-ds*
                          *cvt-sw* *cvt-dw* *cvt-sl* *cvt-dl* *ctc1-r1* *beq-taken*))
       (defparameter *bin-s*
         (make-array 4 :element-type '(unsigned-byte 32)
                     :initial-contents ',(mapcar (lambda (n) (isa-encode 'isa.mips::vr4300 (intern (string-upcase n) :isa.mips) :fd 6 :fs 2 :ft 4)) bin-s)))
       (defparameter *bin-d*
         (make-array 4 :element-type '(unsigned-byte 32)
                     :initial-contents ',(mapcar (lambda (n) (isa-encode 'isa.mips::vr4300 (intern (string-upcase n) :isa.mips) :fd 6 :fs 2 :ft 4)) bin-d)))
       (defparameter *un-s*
         (make-array 3 :element-type '(unsigned-byte 32)
                     :initial-contents ',(mapcar (lambda (n) (isa-encode 'isa.mips::vr4300 (intern (string-upcase n) :isa.mips) :fd 6 :fs 2)) un-s)))
       (defparameter *un-d*
         (make-array 3 :element-type '(unsigned-byte 32)
                     :initial-contents ',(mapcar (lambda (n) (isa-encode 'isa.mips::vr4300 (intern (string-upcase n) :isa.mips) :fd 6 :fs 2)) un-d)))
       (defparameter *cmp-s*
         (make-array 16 :element-type '(unsigned-byte 32)
                     :initial-contents ',(mapcar (lambda (c) (isa-encode 'isa.mips::vr4300 (intern (format nil "C.~A.S" (string-upcase c)) :isa.mips) :fs 2 :ft 4)) cmps)))
       (defparameter *cmp-d*
         (make-array 16 :element-type '(unsigned-byte 32)
                     :initial-contents ',(mapcar (lambda (c) (isa-encode 'isa.mips::vr4300 (intern (format nil "C.~A.D" (string-upcase c)) :isa.mips) :fs 2 :ft 4)) cmps)))
       ;; odd fs=3 to test Status.FR=0 (reads f2) vs Status.FR=1 (reads f3)
       (defparameter *add-s-odd* ,(isa-encode 'isa.mips::vr4300 'isa.mips::add.s :fd 6 :fs 3 :ft 4))
       (defparameter *add-d-odd* ,(isa-encode 'isa.mips::vr4300 'isa.mips::add.d :fd 6 :fs 3 :ft 4))
       (defparameter *cvt-sd* ,(isa-encode 'isa.mips::vr4300 'isa.mips::cvt.s.d :fd 6 :fs 2))
       (defparameter *cvt-ds* ,(isa-encode 'isa.mips::vr4300 'isa.mips::cvt.d.s :fd 6 :fs 2))
       (defparameter *cvt-sw* ,(isa-encode 'isa.mips::vr4300 'isa.mips::cvt.s.w :fd 6 :fs 2))
       (defparameter *cvt-dw* ,(isa-encode 'isa.mips::vr4300 'isa.mips::cvt.d.w :fd 6 :fs 2))
       (defparameter *cvt-sl* ,(isa-encode 'isa.mips::vr4300 'isa.mips::cvt.s.l :fd 6 :fs 2))
       (defparameter *cvt-dl* ,(isa-encode 'isa.mips::vr4300 'isa.mips::cvt.d.l :fd 6 :fs 2))
       (defparameter *ctc1-r1* ,(isa-encode 'isa.mips::vr4300 'isa.mips::ctc1 :rt 1 :rd 31))
       (defparameter *beq-taken* ,(isa-encode 'isa.mips::vr4300 'isa.mips::beq :rs 0 :rt 0 :offset 2)))))

(define-fp-test-words)

(declaim (type isa.mips::mips *a* *b*))
(defvar *a* (isa.mips::make-mips))
(defvar *b* (isa.mips::make-mips))

(defun fp-init (cpu status fcr31 f2 f3 f4 r1)
  (declare (type isa.mips::mips cpu) (type u32 status fcr31) (type u64 f2 f3 f4 r1))
  (isa.mips::vr4300-reset cpu)
  (isa.mips::mips-reset cpu #x80001000)
  (setf (aref (isa.mips::mips-cop0 cpu) 12) status
        (isa.mips::mips-fcr31 cpu) fcr31
        (aref (isa.mips::mips-gpr cpu) 1) r1
        (aref (isa.mips::mips-fpd cpu) 2) f2
        (aref (isa.mips::mips-fpd cpu) 3) f3
        (aref (isa.mips::mips-fpd cpu) 4) f4
        (aref (isa.mips::mips-fpd cpu) 6) #xDEADBEEFCAFEBABE)
  ;; exception vector at 80000180h: skip faulting insn (EPC += 4; ERET)
  (isa.mips::mips-bus-write32 #x180 #x401B7000)
  (isa.mips::mips-bus-write32 #x184 #x277B0004)
  (isa.mips::mips-bus-write32 #x188 #x409B7000)
  (isa.mips::mips-bus-write32 #x18C #x42000018))

(defun fp-same-p (a b)
  (declare (type isa.mips::mips a b))
  (let ((ok (and (= (isa.mips::mips-fcr31 a) (isa.mips::mips-fcr31 b))
                 (= (isa.mips::mips-exc a) (isa.mips::mips-exc b))
                 (= (isa.mips::mips-pc a) (isa.mips::mips-pc b))
                 (= (isa.mips::mips-npc a) (isa.mips::mips-npc b))
                 (= (isa.mips::mips-nnpc a) (isa.mips::mips-nnpc b))
                 (= (isa.mips::mips-bd a) (isa.mips::mips-bd b))
                 (= (isa.mips::mips-hi a) (isa.mips::mips-hi b))
                 (= (isa.mips::mips-lo a) (isa.mips::mips-lo b))
                 (= (aref (isa.mips::mips-cop0 a) 12) (aref (isa.mips::mips-cop0 b) 12))
                 (= (aref (isa.mips::mips-cop0 a) 13) (aref (isa.mips::mips-cop0 b) 13))
                 (= (aref (isa.mips::mips-cop0w a) 14) (aref (isa.mips::mips-cop0w b) 14)))))
    (dotimes (i 32)
      (unless (and (= (aref (isa.mips::mips-gpr a) i) (aref (isa.mips::mips-gpr b) i))
                   (= (aref (isa.mips::mips-fpd a) i) (aref (isa.mips::mips-fpd b) i)))
        (setq ok nil)))
    ok))

(defun fp-run-seq (cpu on w0 w1 w2 steps status fcr31 f2 f3 f4 r1)
  (declare (type isa.mips::mips cpu) (type u32 on w0 w1 w2 steps status fcr31) (type u64 f2 f3 f4 r1))
  (isa.mips::mips-bus-write32 (+ +org+ 0) w0)
  (isa.mips::mips-bus-write32 (+ +org+ 4) w1)
  (isa.mips::mips-bus-write32 (+ +org+ 8) w2)
  (isa.mips::mips-bus-write32 (+ +org+ 12) +mfc0-stop+)
  (fp-init cpu status fcr31 f2 f3 f4 r1)
  (setq *rec-enabled* on)
  (let ((n 0))
    (declare (type u32 n))
    (loop
      (when (>= n steps) (return))
      (setq sys.n64::*budget* (- steps n))
      (setq n (+ n (sys.n64::cpu-steps cpu 1))))
    (setq *rec-enabled* 1)
    n))

(defun fp-check-seq (w0 w1 w2 steps status fcr31 f2 f3 f4 r1)
  "run sequence W0..W2 interpreted vs recompiled, return 1 if bit-exact match, else 0"
  (declare (type u32 w0 w1 w2 steps status fcr31) (type u64 f2 f3 f4 r1))
  (rec-reset)
  (let ((na (fp-run-seq *a* 0 w0 w1 w2 steps status fcr31 f2 f3 f4 r1))
        (nb (fp-run-seq *b* 1 w0 w1 w2 steps status fcr31 f2 f3 f4 r1)))
    (declare (type u32 na nb))
    (if (and (= na nb) (fp-same-p *a* *b*))
        1
        (progn
          (host-write-string "FP DIFFER w0=") (host-write-hex w0 8)
          (host-write-string " st=") (host-write-hex status 8)
          (host-write-string " fcr=") (host-write-hex fcr31 8)
          (host-write-string " f6a=") (host-write-hex (aref (isa.mips::mips-fpd *a*) 6) 16)
          (host-write-string " f6b=") (host-write-hex (aref (isa.mips::mips-fpd *b*) 6) 16)
          (host-write-string " fcra=") (host-write-hex (isa.mips::mips-fcr31 *a*) 8)
          (host-write-string " fcrb=") (host-write-hex (isa.mips::mips-fcr31 *b*) 8)
          (host-write-string " ca=") (host-write-hex (aref (isa.mips::mips-cop0 *a*) 13) 8)
          (host-write-string " cb=") (host-write-hex (aref (isa.mips::mips-cop0 *b*) 13) 8)
          (host-write-string " epca=") (host-write-hex (aref (isa.mips::mips-cop0w *a*) 14) 16)
          (host-write-string " epcb=") (host-write-hex (aref (isa.mips::mips-cop0w *b*) 14) 16)
          (host-newline)
          0))))

(defun fp-check (word status fcr31 f2 f3 f4)
  (declare (type u32 word status fcr31) (type u64 f2 f3 f4))
  (fp-check-seq word +mfc0-stop+ +mfc0-stop+ 1 status fcr31 f2 f3 f4 0))

(declaim (type (simple-array u64 (9)) *f32-vals* *f64-vals*)
         (type (simple-array u64 (4)) *cvt-w-vals*)
         (type (simple-array u64 (5)) *cvt-l-vals*))
;; normal 1.5, normal -2.25, +0.0, -0.0, +inf, -inf, denormal, MIPS qNaN, MIPS sNaN
(defparameter *f32-vals*
  (make-array 9 :element-type '(unsigned-byte 64)
              :initial-contents '(#x3FC00000 #xC0100000 #x00000000 #x80000000
                                  #x7F800000 #xFF800000 #x00000001 #x7F800001 #x7FC00001)))
(defparameter *f64-vals*
  (make-array 9 :element-type '(unsigned-byte 64)
              :initial-contents '(#x3FF8000000000000 #xC002000000000000 #x0000000000000000 #x8000000000000000
                                  #x7FF0000000000000 #xFFF0000000000000 #x0000000000000001 #x7FF0000000000001 #x7FF8000000000001)))
(defparameter *cvt-w-vals*
  (make-array 4 :element-type '(unsigned-byte 64)
              :initial-contents '(#x00000000 #x0000002A #x80000000 #x7FFFFFFF)))
(defparameter *cvt-l-vals*
  (make-array 5 :element-type '(unsigned-byte 64)
              :initial-contents '(#x0000000000000000 #x007FFFFFFFFFFFFF #x0080000000000000
                                  #xFF80000000000000 #xFF7FFFFFFFFFFFFF)))

(define-entry main "main" ()
  (let ((same 0) (total 0) (ent0 0) (nat0 0) (ent-arith 0) (nat-arith 0) (ent-cmp 0) (nat-cmp 0) (ent-bail 0))
    (declare (type u32 same total) (type u64 ent0 nat0 ent-arith nat-arith ent-cmp nat-cmp ent-bail))
    (setq *rec-stack-check* 1)
    ;; 1. Binary arithmetic .s and .d across all 9 edge-case operands (CU1=1, FR=1, FCR31=0)
    (setq ent0 (rec-entered) nat0 (rec-ran-native))
    (dotimes (op 4)
      (dotimes (i 9)
        (let ((a (aref *f32-vals* i)) (b (aref *f32-vals* (mod (+ i 3) 9))))
          (declare (type u64 a b))
          (setq total (+ total 1) same (+ same (fp-check (aref *bin-s* op) #x24000000 0 a 0 b))))
        (let ((a (aref *f64-vals* i)) (b (aref *f64-vals* (mod (+ i 3) 9))))
          (declare (type u64 a b))
          (setq total (+ total 1) same (+ same (fp-check (aref *bin-d* op) #x24000000 0 a 0 b))))))
    ;; 2. Unary sqrt/abs/neg .s and .d + cvt.s.d / cvt.d.s
    (dotimes (op 3)
      (dotimes (i 9)
        (setq total (+ total 1) same (+ same (fp-check (aref *un-s* op) #x24000000 0 (aref *f32-vals* i) 0 0)))
        (setq total (+ total 1) same (+ same (fp-check (aref *un-d* op) #x24000000 0 (aref *f64-vals* i) 0 0)))))
    (dotimes (i 9)
      (setq total (+ total 1) same (+ same (fp-check *cvt-sd* #x24000000 0 (aref *f64-vals* i) 0 0)))
      (setq total (+ total 1) same (+ same (fp-check *cvt-ds* #x24000000 0 (aref *f32-vals* i) 0 0))))
    ;; 3. cvt.{s,d}.{w,l} including +-2^55 unimplemented boundaries
    (dotimes (i 4)
      (let ((v (aref *cvt-w-vals* i)))
        (declare (type u64 v))
        (setq total (+ total 1) same (+ same (fp-check *cvt-sw* #x24000000 0 v 0 0)))
        (setq total (+ total 1) same (+ same (fp-check *cvt-dw* #x24000000 0 v 0 0)))))
    (dotimes (i 5)
      (let ((v (aref *cvt-l-vals* i)))
        (declare (type u64 v))
        (setq total (+ total 1) same (+ same (fp-check *cvt-sl* #x24000000 0 v 0 0)))
        (setq total (+ total 1) same (+ same (fp-check *cvt-dl* #x24000000 0 v 0 0)))))
    ;; 4. Overflow and sticky Flags preserved while prior Cause bits are cleared
    (setq total (+ total 1) same (+ same (fp-check (aref *bin-s* 2) #x24000000 #x00017014 #x7F7FFFFF 0 #x40000000)))
    (setq total (+ total 1) same (+ same (fp-check (aref *bin-d* 2) #x24000000 #x00017014 #x7FEFFFFFFFFFFFFF 0 #x4000000000000000)))
    (setq total (+ total 1) same (+ same (fp-check (aref *bin-s* 0) #x24000000 #x0001F044 #x3F800000 0 #x40000000)))
    (setq ent-arith (- (rec-entered) ent0) nat-arith (- (rec-ran-native) nat0))
    ;; 5. Tiny/subnormal output with FS=0 (unimplemented trap) and FS=1 (flushed)
    (setq ent0 (rec-entered))
    (setq total (+ total 1) same (+ same (fp-check (aref *bin-s* 2) #x24000000 #x00000000 #x1E800000 0 #x1E800000)))
    (setq total (+ total 1) same (+ same (fp-check (aref *bin-s* 2) #x24000000 #x01000000 #x1E800000 0 #x1E800000)))
    (setq total (+ total 1) same (+ same (fp-check (aref *bin-d* 2) #x24000000 #x00000000 #x1F00000000000000 0 #x1F00000000000000)))
    (setq total (+ total 1) same (+ same (fp-check (aref *bin-d* 2) #x24000000 #x01000000 #x1F00000000000000 0 #x1F00000000000000)))
    ;; 6. Non-RNE rounding modes (RM = 1 RTZ, 2 RUP, 3 RDN)
    (dotimes (k 3)
      (let ((rm (+ k 1)))
        (declare (type u32 rm))
        (setq total (+ total 1) same (+ same (fp-check (aref *bin-s* 0) #x24000000 rm #x3F800000 0 #x33800000)))
        (setq total (+ total 1) same (+ same (fp-check (aref *bin-d* 3) #x24000000 rm #x3FF0000000000000 0 #x4008000000000000)))))
    ;; 7. FR=0 vs FR=1 register pairing (odd fs=3: f2=1.5, f3=3.0, f4=2.0)
    (setq total (+ total 1) same (+ same (fp-check *add-s-odd* #x20000000 0 #x3FC00000 #x40400000 #x40000000)))
    (setq total (+ total 1) same (+ same (fp-check *add-s-odd* #x24000000 0 #x3FC00000 #x40400000 #x40000000)))
    (setq total (+ total 1) same (+ same (fp-check *add-d-odd* #x20000000 0 #x3FF8000000000000 #x4008000000000000 #x4000000000000000)))
    (setq total (+ total 1) same (+ same (fp-check *add-d-odd* #x24000000 0 #x3FF8000000000000 #x4008000000000000 #x4000000000000000)))
    ;; 8. FCR31.Enables != 0 trap preservation (Z on 1/0, V on inf-inf & sNaN, I on 1+1e-7) + CU1=0
    (setq total (+ total 1) same (+ same (fp-check (aref *bin-s* 3) #x24000000 #x00000400 #x3F800000 0 #x00000000)))
    (setq total (+ total 1) same (+ same (fp-check (aref *bin-d* 3) #x24000000 #x00000400 #x3FF0000000000000 0 #x0000000000000000)))
    (setq total (+ total 1) same (+ same (fp-check (aref *bin-s* 1) #x24000000 #x00000800 #x7F800000 0 #x7F800000)))
    (setq total (+ total 1) same (+ same (fp-check (aref *bin-d* 1) #x24000000 #x00000800 #x7FF0000000000000 0 #x7FF0000000000000)))
    (setq total (+ total 1) same (+ same (fp-check (aref *bin-s* 0) #x24000000 #x00000800 #x7FC00001 0 #x3F800000)))
    (setq total (+ total 1) same (+ same (fp-check (aref *bin-s* 0) #x24000000 #x00000080 #x3F800000 0 #x33800000)))
    (setq total (+ total 1) same (+ same (fp-check (aref *bin-s* 0) #x00000000 #x00000000 #x3F800000 0 #x3F800000)))
    ;; 9. Mid-block CTC1 switching FCR31 (RM=2, Enables.Z=1) before an FP op + delay-slot trapping FP op (Cause.BD=1)
    (setq total (+ total 1) same (+ same (fp-check-seq *ctc1-r1* (aref *bin-s* 0) +mfc0-stop+ 2 #x24000000 0 #x3F800000 0 #x33800000 #x00000002)))
    (setq total (+ total 1) same (+ same (fp-check-seq *ctc1-r1* (aref *bin-s* 3) +mfc0-stop+ 2 #x24000000 0 #x3F800000 0 #x00000000 #x00000400)))
    (setq total (+ total 1) same (+ same (fp-check-seq *beq-taken* (aref *bin-s* 3) +mfc0-stop+ 2 #x24000000 #x00000400 #x3F800000 0 #x00000000 0)))
    (setq ent-bail (- (rec-entered) ent0))
    ;; 10. All 16 c.*.s and 16 c.*.d compares across (<, ==, >, qNaN, sNaN) with Enables=0 and Enables.V=1
    (setq ent0 (rec-entered) nat0 (rec-ran-native))
    (dotimes (c 16)
      (dotimes (m 5)
        (let ((sa (case m (0 #x3F800000) (1 #x40000000) (2 #x40400000) (3 #x7F800001) (t #x7FC00001)))
              (sb #x40000000)
              (da (case m (0 #x3FF0000000000000) (1 #x4000000000000000) (2 #x4008000000000000) (3 #x7FF0000000000001) (t #x7FF8000000000001)))
              (db #x4000000000000000))
          (declare (type u64 sa sb da db))
          (setq total (+ total 1) same (+ same (fp-check (aref *cmp-s* c) #x24000000 0 sa 0 sb)))
          (setq total (+ total 1) same (+ same (fp-check (aref *cmp-d* c) #x24000000 0 da 0 db)))
          (when (>= m 3)
            (setq total (+ total 1) same (+ same (fp-check (aref *cmp-s* c) #x24000000 #x00000800 sa 0 sb)))
            (setq total (+ total 1) same (+ same (fp-check (aref *cmp-d* c) #x24000000 #x00000800 da 0 db)))))))
    (setq ent-cmp (- (rec-entered) ent0) nat-cmp (- (rec-ran-native) nat0))
    (host-write-string "vr4300 fp diff: ") (host-write-udec same) (host-write-string "/") (host-write-udec total)
    (host-write-string " cases same, entered arith=") (host-write-string (if (> ent-arith 0) "yes" "NO"))
    (host-write-string " bail=") (host-write-string (if (> ent-bail 0) "yes" "NO"))
    (host-write-string " cmp=") (host-write-string (if (> ent-cmp 0) "yes" "NO"))
    (host-write-string ", ran-native arith=") (host-write-string (if (> nat-arith 0) "yes" "NO"))
    (host-write-string " cmp=") (host-write-string (if (> nat-cmp 0) "yes" "NO"))
    (host-newline)
    (if (and (= same total) (> ent-arith 0) (> ent-bail 0) (> ent-cmp 0) (> nat-arith 0) (> nat-cmp 0)) 0 1)))

#-ctil (main)
