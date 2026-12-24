;;;; decomphw.lisp - SIMD-accelerated guest-memory Inflate and Zstandard runtime dispatch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Native host DEFINSN kernels generated at build time from core:decomp-plan
;;;; (<build>/gen/decomphwpl.lisp, loaded before this file) are committed and invoked
;;;; via host-code-commit-kern / host-code-run-spans.
;;;;   - Native / fixed-model builds (*decomp-hw-static* = 1) emit ZERO runtime CPU
;;;;     feature checks.
;;;;   - Dynamic / portable builds (*decomp-hw-static* = 0) probe host CPU features ONCE
;;;;     at startup into a single cached u64 bitmask *decomp-hw-caps*.
;;;;   - When hardware kernels are unavailable (ctil --eval, DOS, missing host feature,
;;;;     aliased pages, or short streams/tails), callers fall back seamlessly to pure Lisp.

(in-package :lib)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *decomp-hw-static* 0
    "1 on native / fixed-model builds (zero runtime feature check); 0 on dynamic/portable builds."))

;;; ---- pre-generated native kernel descriptors (populated by <build>/gen/decomphwpl.lisp) ---

(declaim (type u32 *decomp-hw-kind* *decomp-hw-epoch* *decomp-hw-caps-probed*
               *decomp-inf-hw-req* *decomp-inf-hw-pad* *decomp-inf-hw-len* *decomp-inf-hw-entry*
               *decomp-xxh64-hw-req* *decomp-xxh64-hw-pad* *decomp-xxh64-hw-len* *decomp-xxh64-hw-entry*
               *decomp-zst-huf4x-hw-req* *decomp-zst-huf4x-hw-pad* *decomp-zst-huf4x-hw-len* *decomp-zst-huf4x-hw-entry*
               *decomp-zst-seq-hw-req* *decomp-zst-seq-hw-pad* *decomp-zst-seq-hw-len* *decomp-zst-seq-hw-entry*)
         (type u64 *decomp-hw-caps*)
         (type (simple-array u8 (4096)) *decomp-inf-hw-code*
               *decomp-xxh64-hw-code* *decomp-zst-huf4x-hw-code* *decomp-zst-seq-hw-code*)
         (type (simple-array u8 (8192)) *decomp-inf-tbl*
               *decomp-xxh64-tbl* *decomp-zst-hf-tbl* *decomp-zst-seq-tbl*)
         (type (simple-array u64 (16)) *decomp-hw-state*))

(defvar *decomp-hw-kind* 0)
(defvar *decomp-inf-hw-req* 0)
(defvar *decomp-inf-hw-pad* 0)
(defvar *decomp-inf-hw-len* 0)
(defvar *decomp-inf-hw-code* (make-array 4096 :element-type 'u8 :initial-element 0))
(defvar *decomp-xxh64-hw-req* 0)
(defvar *decomp-xxh64-hw-pad* 0)
(defvar *decomp-xxh64-hw-len* 0)
(defvar *decomp-xxh64-hw-code* (make-array 4096 :element-type 'u8 :initial-element 0))
(defvar *decomp-zst-huf4x-hw-req* 0)
(defvar *decomp-zst-huf4x-hw-pad* 0)
(defvar *decomp-zst-huf4x-hw-len* 0)
(defvar *decomp-zst-huf4x-hw-code* (make-array 4096 :element-type 'u8 :initial-element 0))
(defvar *decomp-zst-seq-hw-req* 0)
(defvar *decomp-zst-seq-hw-pad* 0)
(defvar *decomp-zst-seq-hw-len* 0)
(defvar *decomp-zst-seq-hw-code* (make-array 4096 :element-type 'u8 :initial-element 0))

(defparameter *decomp-hw-epoch* #xFFFFFFFF)
(defparameter *decomp-hw-caps-probed* 0)
(defparameter *decomp-hw-caps* 0)
(defparameter *decomp-inf-hw-entry* #xFFFFFFFF)
(defparameter *decomp-xxh64-hw-entry* #xFFFFFFFF)
(defparameter *decomp-zst-huf4x-hw-entry* #xFFFFFFFF)
(defparameter *decomp-zst-seq-hw-entry* #xFFFFFFFF)
(defparameter *decomp-hw-state* (make-array 16 :element-type 'u64 :initial-element 0))

;;; Inflate 8192-byte runtime table layout (shared by x86-64 and AArch64 DEFINSN kernels):
;;;   [   0..2047]: lfast[512]  x u32 LE (pre-packed 9-bit root litlen LUT, populated by inf-build-lit)
;;;                 lit:   bit31=1 | (sym<<8) | clen
;;;                 match: bit30=1 | (lbase<<16) | (clen<<8) | (clen+lex)
;;;                 eob:   bit29=1 | clen;  invalid: bit28=1
;;;                 sub:   bit27=1 | (sub_word_off<<16) | sub_bits;  unassigned: 0
;;;   [2048..3071]: dfast[256]  x u32 LE (pre-packed 8-bit root dist LUT, populated by inf-build-dist)
;;;                 valid: (dbase<<16) | (dclen<<8) | (dclen+dex)  (bit31=0)
;;;                 sub:   #xC0000000 | (sub_word_off<<16) | sub_bits
;;;                 invalid: #x80000000;  unassigned: 0
;;;   [3072..4607]: lsub[384]   x u32 LE (2nd-level litlen subtables, >= 340 RFC 1951 worst case)
;;;   [4608..6143]: dsub[384]   x u32 LE (2nd-level dist subtables, >= 160 RFC 1951 worst case)
;;;   [6144..6399]: shuf[16][16] PSHUFB/TBL masks (off = 1..15)
;;;   [6400..6415]: step[16] x u8 (9..16)
;;;   [6416..6671]: bitmask[32] x u64 LE ((1 << k) - 1, for non-BMI2 fallback; covers tot2 <= 28)
(defmacro make-decomp-inf-tbl ()
  (let ((v (make-array 8192 :element-type 'u8 :initial-element 0)))
    (flet ((put64 (off val)
             (dotimes (b 8)
               (setf (aref v (+ off b)) (logand (ash val (* -8 b)) #xFF)))))
      (loop for off from 1 to 15 do
        (dotimes (i 16)
          (setf (aref v (+ 6144 (* off 16) i)) (mod i off)))
        (setf (aref v (+ 6400 off)) (* (floor 16 off) off)))
      (dotimes (k 32)
        (put64 (+ 6416 (* 8 k)) (- (ash 1 k) 1))))
    `(make-array 8192 :element-type 'u8 :initial-contents ',(coerce v 'list))))

(defparameter *decomp-inf-tbl* (make-decomp-inf-tbl))

;;; XXH64 8192-byte runtime table:
;;;   [  0.. 39]: p1, p2, p3, p4, p5 (5 x u64 LE)
;;;   [ 48.. 63]: [p1, p1] (16B vector constant)
;;;   [ 64.. 79]: [p2, p2] (16B vector constant)
;;;   [ 80.. 95]: [p1+p2, p2] (16B initial v1, v2)
;;;   [ 96..111]: [0, -p1] (16B initial v3, v4)
(defmacro make-decomp-xxh64-tbl ()
  (let* ((v (make-array 8192 :element-type 'u8 :initial-element 0))
         (p1 #x9E3779B185EBCA87)
         (p2 #xC2B2AE3D27D4EB4F)
         (p3 #x165667B19E3779F9)
         (p4 #x85EBCA77C2B2AE63)
         (p5 #x27D4EB2F165667C5)
         (primes (list p1 p2 p3 p4 p5)))
    (flet ((put64 (off val)
             (dotimes (b 8)
               (setf (aref v (+ off b)) (logand (ash val (* -8 b)) #xFF)))))
      (loop for p in primes for idx from 0 do (put64 (* idx 8) p))
      (put64 48 p1) (put64 56 p1)
      (put64 64 p2) (put64 72 p2)
      (put64 80 (logand (+ p1 p2) #xFFFFFFFFFFFFFFFF)) (put64 88 p2)
      (put64 96 0) (put64 104 (logand (- 0 p1) #xFFFFFFFFFFFFFFFF)))
    `(make-array 8192 :element-type 'u8 :initial-contents ',(coerce v 'list))))

(defparameter *decomp-xxh64-tbl* (make-decomp-xxh64-tbl))

;;; Zstd Huffman 8192-byte runtime table: [0..4095] = *hf-tab*[2048] x u16 LE (populated by hf-build)
(defparameter *decomp-zst-hf-tbl* (make-array 8192 :element-type 'u8 :initial-element 0))

;;; Zstd FSE sequence 8192-byte runtime table layout (shared by x86-64 and AArch64 kernels):
;;;   [   0..2047]: LL_fse[512] x u32 LE: base(9b) | (nb(4b)<<9) | (llx(5b)<<13) | (sym(6b)<<18)
;;;   [2048..4095]: ML_fse[512] x u32 LE: base(9b) | (nb(4b)<<9) | (mlx(5b)<<13) | (sym(6b)<<18)
;;;   [4096..5119]: OF_fse[256] x u32 LE: base(8b) | (nb(4b)<<8) | (sym(6b)<<12)
;;;   [5120..5375]: shuf[16][16] PSHUFB/TBL masks (off = 1..15)
;;;   [5376..5391]: step[16] x u8 (9..16)
;;;   [5392..5535]: ll_baseline[36] x u32 LE
;;;   [5536..5747]: ml_baseline[53] x u32 LE
(defmacro make-decomp-zst-seq-tbl ()
  (let ((v (make-array 8192 :element-type 'u8 :initial-element 0))
        (ll-base '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 18 20 22 24 28 32 40 48 64 128 256 512
                   1024 2048 4096 8192 16384 32768 65536))
        (ml-base '(3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31
                   32 33 34 35 37 39 41 43 47 51 59 67 83 99 131 259 515 1027 2051 4099 8195 16387
                   32771 65539)))
    (flet ((put32 (off val)
             (dotimes (b 4)
               (setf (aref v (+ off b)) (logand (ash val (* -8 b)) #xFF)))))
      (loop for off from 1 to 15 do
        (dotimes (i 16)
          (setf (aref v (+ 5120 (* off 16) i)) (mod i off)))
        (setf (aref v (+ 5376 off)) (* (floor 16 off) off)))
      (loop for val in ll-base for i from 0 do (put32 (+ 5392 (* i 4)) val))
      (loop for val in ml-base for i from 0 do (put32 (+ 5536 (* i 4)) val)))
    `(make-array 8192 :element-type 'u8 :initial-contents ',(coerce v 'list))))

(defparameter *decomp-zst-seq-tbl* (make-decomp-zst-seq-tbl))

;;; ---- one-shot startup capability probe (used ONLY on dynamic/portable builds) --------------

(defun decomp-hw-probe-caps ()
  "Probe host CPU decompression capabilities ONCE into u64 *decomp-hw-caps*.
   Kind 1 bitmask: bit0=SSSE3, bit1=AVX+XCR0[2:1], bit2=BMI2.
   Kind 2 bitmask: req=0 (mandatory ARMv8.0-A AdvSIMD TBL)."
  (let ((caps 0))
    (declare (type u64 caps))
    (when (= *decomp-hw-kind* 1)
      (when (= (host-cpuid-ok) 1)
        (let ((max-leaf (host-cpuid 0 0 0))
              (ecx1 (host-cpuid 1 0 2))
              (xcr0 0))
          (declare (type u32 max-leaf ecx1 xcr0))
          ;; bit 0: SSSE3 (CPUID.1:ECX[9])
          (when (= (ldb (byte 1 9) ecx1) 1)
            (setq caps (logior caps 1)))
          ;; bit 1: AVX (ECX[28]) + OSXSAVE (ECX[27]) + XCR0[2:1]=11b
          (when (and (= (ldb (byte 1 27) ecx1) 1) (= (ldb (byte 1 28) ecx1) 1))
            (setq xcr0 (host-xgetbv0))
            (when (= (logand xcr0 6) 6)
              (setq caps (logior caps 2))))
          ;; bit 2: BMI2 (CPUID.7.0:EBX[8])
          ;; bit 3: AVX-512F + DQ + VL (EBX[16,17,31] + XCR0[7:5]=111b & XCR0[2:1]=11b)
          (when (>= max-leaf 7)
            (let ((ebx7 (host-cpuid 7 0 1)))
              (declare (type u32 ebx7))
              (when (= (ldb (byte 1 8) ebx7) 1)
                (setq caps (logior caps 4)))
              (when (and (= (logand xcr0 #xE6) #xE6)
                         (= (ldb (byte 1 16) ebx7) 1)
                         (= (ldb (byte 1 17) ebx7) 1)
                         (= (ldb (byte 1 31) ebx7) 1))
                (setq caps (logior caps 8))))))))
    (setq *decomp-hw-caps* caps *decomp-hw-caps-probed* 1)
    caps))

(defun decomp-hw-dynamic-ok-p (req)
  (declare (type u32 req))
  (when (= *decomp-hw-caps-probed* 0) (decomp-hw-probe-caps))
  (let ((req64 req))
    (declare (type u64 req64))
    (if (= (logand *decomp-hw-caps* req64) req64) 1 0)))

(defmacro decomp-hw-gate-ok (req)
  (if (and (boundp '*decomp-hw-static*) (= *decomp-hw-static* 1))
      1
      `(decomp-hw-dynamic-ok-p ,req)))

(defun decomp-hw-check-epoch ()
  (let ((ep (host-code-epoch-kern)))
    (declare (type u32 ep))
    (when (/= ep *decomp-hw-epoch*)
      (setq *decomp-inf-hw-entry* #xFFFFFFFF
            *decomp-xxh64-hw-entry* #xFFFFFFFF
            *decomp-zst-huf4x-hw-entry* #xFFFFFFFF
            *decomp-zst-seq-hw-entry* #xFFFFFFFF
            *decomp-hw-epoch* ep)))
  nil)

(defun decomp-inf-hw-commit ()
  "Return committed native host code entry for Inflate interior, or #xFFFFFFFF if unavailable."
  (decomp-hw-check-epoch)
  (let ((entry *decomp-inf-hw-entry*))
    (declare (type u32 entry))
    (when (= entry #xFFFFFFFF)
      (when (and (> *decomp-inf-hw-len* 0)
                 (= (decomp-hw-gate-ok *decomp-inf-hw-req*) 1))
        (setq entry (host-code-commit-kern *decomp-inf-hw-code* *decomp-inf-hw-len*))
        (when (/= entry #xFFFFFFFF)
          (setq *decomp-inf-hw-entry* entry))))
    entry))

(defun decomp-xxh64-hw-commit ()
  "Return committed native host code entry for XXH64, or #xFFFFFFFF if unavailable."
  (decomp-hw-check-epoch)
  (let ((entry *decomp-xxh64-hw-entry*))
    (declare (type u32 entry))
    (when (= entry #xFFFFFFFF)
      (when (and (> *decomp-xxh64-hw-len* 0)
                 (= (decomp-hw-gate-ok *decomp-xxh64-hw-req*) 1))
        (setq entry (host-code-commit-kern *decomp-xxh64-hw-code* *decomp-xxh64-hw-len*))
        (when (/= entry #xFFFFFFFF)
          (setq *decomp-xxh64-hw-entry* entry))))
    entry))

(defun decomp-xxh64-hw-run (ea n)
  "Run native DEFINSN XXH64 seed-0 over flat [EA, EA+N).
   Returns 1 if ran (64-bit hash in *DECOMP-HW-STATE*[1]), else 0."
  (declare (type u32 ea n))
  (if (< n 32)
      0
      (let ((entry (decomp-xxh64-hw-commit)))
        (declare (type u32 entry))
        (if (= entry #xFFFFFFFF)
            0
            (progn
              (setf (aref *decomp-hw-state* 0) (the u64 n)
                    (aref *decomp-hw-state* 1) 0)
              (host-code-run-spans entry ea n ea n 0 0 *decomp-xxh64-tbl* *decomp-hw-state*))))))

(defun decomp-zst-huf4x-hw-commit ()
  "Return committed native host code entry for Zstd 4-stream Huffman, or #xFFFFFFFF if unavailable."
  (decomp-hw-check-epoch)
  (let ((entry *decomp-zst-huf4x-hw-entry*))
    (declare (type u32 entry))
    (when (= entry #xFFFFFFFF)
      (when (and (> *decomp-zst-huf4x-hw-len* 0)
                 (= (decomp-hw-gate-ok *decomp-zst-huf4x-hw-req*) 1))
        (setq entry (host-code-commit-kern *decomp-zst-huf4x-hw-code* *decomp-zst-huf4x-hw-len*))
        (when (/= entry #xFFFFFFFF)
          (setq *decomp-zst-huf4x-hw-entry* entry))))
    entry))

(defun decomp-zst-seq-hw-commit ()
  "Return committed native host code entry for Zstd FSE sequence runner, or #xFFFFFFFF if unavailable."
  (decomp-hw-check-epoch)
  (let ((entry *decomp-zst-seq-hw-entry*))
    (declare (type u32 entry))
    (when (= entry #xFFFFFFFF)
      (when (and (> *decomp-zst-seq-hw-len* 0)
                 (= (decomp-hw-gate-ok *decomp-zst-seq-hw-req*) 1))
        (setq entry (host-code-commit-kern *decomp-zst-seq-hw-code* *decomp-zst-seq-hw-len*))
        (when (/= entry #xFFFFFFFF)
          (setq *decomp-zst-seq-hw-entry* entry))))
    entry))
