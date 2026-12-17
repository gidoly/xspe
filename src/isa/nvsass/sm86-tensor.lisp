;;;; tensor.lisp - SM86 matrix / tensor-core ops: HFMA2.MMA, MOVM, LDSM, HMMA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Semantics and fragment layouts from ScarletNX ([SCARLETNX] sm86.sail:
;;;; execute_HFMA2_MMA; sm86_translate.c: hmma, ldsm, movm; sm86.decode):
;;;;
;;;;   HFMA2.MMA  f16x2 add with signed zero product (when Ra or Rb is RZ).
;;;;   MOVM.16    8x8 matrix of 16-bit elements across warp lanes transposed.
;;;;   LDSM.16    load 1, 2, or 4 8x8 matrices of 16-bit elements from shared
;;;;              memory (*sm86-shared*) into consecutive GPRs Rd..Rd+(1<<cnt)-1.
;;;;   HMMA       warp m16n8k8 / m16n8k16 D = A * B + C on .F16 or .F32 C/D
;;;;              with f16 A/B accumulated in f32 :rne (sm86_translate.c:4460).
;;;;
;;;; MOVM, LDSM, and HMMA re-declare their DEFSM86ENC patterns here to expose
;;;; operand fields left '.' by tools/sailscaf (the Sail delegates to
;;;; Hmma()/Ldsm()/Movm() without Field() calls); encoding count stays 357.
;;;;
;;;; UNVERIFIED: Single-lane execution without active warp treats non-local
;;;; lane snapshots as 0; non-zero variants raise :not-described per Sail.

(in-package :isa.nvsass)

;;; ---- HFMA2.MMA ([sm86.sail] execute_HFMA2_MMA) --------------------------------

(defmacro hfma2-mma-body (c-expr neg-bv neg-cv)
  `(if (or (and (/= ra 255) (/= rb 255))
           (/= (logandc2 f73w19 4) 0))
       (raise :not-described)
       (let* ((sign (logxor a-neg ,neg-bv))
              (sz (if (= sign 1) #x80000000 0))
              (cv ,c-expr)
              (c0 (fmod :f32 (fcvt :f32 :f16 :rne (bit-field cv 0 16)) 0 ,neg-cv))
              (c1 (fmod :f32 (fcvt :f32 :f16 :rne (bit-field cv 16 16)) 0 ,neg-cv))
              (r0 (canon :f16 (fcvt :f16 :f32 :rne (fadd :f32 :rne sz c0))))
              (r1 (canon :f16 (fcvt :f16 :f32 :rne (fadd :f32 :rne sz c1)))))
         (set-reg gpr rd (logior (ash (wrap 16 r1) 16) (wrap 16 r0))))))

(defsm86 hfma2-mma-rr (:doc "HFMA2.MMA (reg): f16x2 RZ product + Rc")
  (hfma2-mma-body (reg gpr rc) b-neg (bit-at f73w19 2)))

(defsm86 hfma2-mma-ri (:doc "HFMA2.MMA (imm): f16x2 RZ product + imm")
  (hfma2-mma-body imm (bit-at f73w19 2) 0))

;;; ---- Helper to read pre-step warp snapshot of Ra+k or current lane ------------

(defun warp-snap-r (cpu k lane)
  (declare (type sm86 cpu) (type (unsigned-byte 2) k) (type (unsigned-byte 5) lane))
  (if (/= *sm86-warp-active* 0)
      (if (= (bit-at *sm86-warp-active* lane) 1)
          (case k
            (0 (aref *sm86-warp-r0* lane))
            (1 (aref *sm86-warp-r1* lane))
            (2 (aref *sm86-warp-r2* lane))
            (t (aref *sm86-warp-r3* lane)))
          0)
      (if (= lane (sm86-lane cpu)) (aref *sm86-warp-r0* 0) 0)))

(defun warp-snap-b (k lane)
  (declare (type (unsigned-byte 1) k) (type (unsigned-byte 5) lane))
  (if (and (/= *sm86-warp-active* 0) (= (bit-at *sm86-warp-active* lane) 1))
      (if (= k 0) (aref *sm86-warp-b0* lane) (aref *sm86-warp-b1* lane))
      0))

;;; ---- MOVM ([SCARLETNX] sm86_translate.c movm) ---------------------------------

(defsm86enc movm "..................................... f72w19:19 ........................................ ra:8 rd:8 pred-not:1 pred:3 001000111010" :sail "execute_MOVM" :form 0)

;; UNVERIFIED: Warp 8x8 transpose matrix move (PTX movmatrix.sync.aligned.m8n8.trans.b16).
(defsm86 movm (:doc "MOVM.16.MT88: 8x8 matrix transpose of f16x2 register across warp")
  (if (/= f72w19 0)
      (raise :not-described)
      (let* ((lane (logand (sm86-lane cpu) 31))
             (g (ash lane -2))
             (tt (logand lane 3))
             (from (+ (ash tt 3) (ash g -1)))
             (shift (* 16 (logand g 1)))
             (v0 (if (/= *sm86-warp-active* 0) (warp-snap-r cpu 0 from) (reg gpr ra)))
             (v1 (if (/= *sm86-warp-active* 0) (warp-snap-r cpu 0 (+ from 4)) (reg gpr ra)))
             (lo (bit-field v0 shift 16))
             (hi (bit-field v1 shift 16)))
        (set-reg gpr rd (logior (ash hi 16) lo)))))

;;; ---- LDSM ([SCARLETNX] sm86_translate.c ldsm) ---------------------------------

(defsm86enc ldsm ".................................... b91:1 f79w12:12 b78:1 f74w4:4 f72w2:2 ........ imm24:24 ........ ra:8 rd:8 pred-not:1 pred:3 100000111011" :sail "execute_LDSM" :form 0)

(defun ldsm-shared-word (byte-addr)
  (declare (type (unsigned-byte 32) byte-addr))
  (aref *sm86-shared* (mod (ash byte-addr -2) +shared-words+)))

(defun ldsm-shared-u16 (byte-addr)
  (declare (type (unsigned-byte 32) byte-addr))
  (let ((w (ldsm-shared-word byte-addr)))
    (bit-field w (* 16 (logand (ash byte-addr -1) 1)) 16)))

;; UNVERIFIED: PTX ldmatrix.sync.aligned.m8n8 load from *sm86-shared*.
(defsm86 ldsm (:doc "LDSM.16: warp shared-memory 8x8 matrix fragment load")
  (if (or (> f72w2 2) (/= f74w4 0) (/= f79w12 0) (= b91 1))
      (raise :not-described)
      (let* ((lane (logand (sm86-lane cpu) 31))
             (g (ash lane -2))
             (tt (logand lane 3))
             (bias (wrap 32 (sext 24 imm24)))
             (nmat (ash 1 f72w2))
             (trans (= b78 1)))
        (dotimes (m nmat)
          (let* ((m8 (* 8 m))
                 (dst (if (>= (+ rd m) 255) 255 (+ rd m)))
                 (val (if (not trans)
                          (let* ((row-lane (+ g m8))
                                 (base (if (/= *sm86-warp-active* 0)
                                           (warp-snap-r cpu 0 row-lane)
                                           (reg gpr ra)))
                                 (at (wrap 32 (+ base bias (* 4 tt)))))
                            (ldsm-shared-word at))
                          (let* ((r0 (+ (* 2 tt) m8))
                                 (col (* 2 g))
                                 (b0 (if (/= *sm86-warp-active* 0) (warp-snap-r cpu 0 r0) (reg gpr ra)))
                                 (b1 (if (/= *sm86-warp-active* 0) (warp-snap-r cpu 0 (+ r0 1)) (reg gpr ra)))
                                 (lo (ldsm-shared-u16 (wrap 32 (+ b0 bias col))))
                                 (hi (ldsm-shared-u16 (wrap 32 (+ b1 bias col)))))
                            (logior (ash hi 16) lo)))))
            (set-reg gpr dst val))))))

;;; ---- HMMA ([SCARLETNX] sm86_translate.c hmma) ---------------------------------

(defsm86enc hmma "..................................... f72w19:19 rc:8 ........................ rb:8 ra:8 rd:8 pred-not:1 pred:3 001000111100" :sail "execute_HMMA" :form 0)

(defun hmma-dot-elem (cpu ra rb k16 g tt row-i col-i c-f32-bits)
  (declare (type sm86 cpu) (type (unsigned-byte 8) ra rb) (type (unsigned-byte 1) k16)
           (type (unsigned-byte 5) g tt) (type (unsigned-byte 1) row-i col-i)
           (type (unsigned-byte 32) c-f32-bits))
  (let ((acc c-f32-bits)
        (ksteps (if (= k16 1) 2 1)))
    (declare (type (unsigned-byte 32) acc))
    (dotimes (ks ksteps)
      (let ((a-reg (+ row-i (* 2 ks)))
            (b-reg ks))
        (dotimes (q 4)
          (let* ((alane (+ (* 4 g) q))
                 (blane (+ (* 8 tt) (* 4 col-i) q))
                 (aw (if (/= *sm86-warp-active* 0)
                         (warp-snap-r cpu a-reg alane)
                         (if (and (= alane (sm86-lane cpu)) (< ra 255) (< (+ ra a-reg) 255))
                             (aref (sm86-r cpu) (+ ra a-reg))
                             0)))
                 (bw (if (/= *sm86-warp-active* 0)
                         (warp-snap-b b-reg blane)
                         (if (and (= blane (sm86-lane cpu)) (< rb 255) (< (+ rb b-reg) 255))
                             (aref (sm86-r cpu) (+ rb b-reg))
                             0))))
            (dotimes (p 2)
              (let* ((ah (bit-field aw (* 16 p) 16))
                     (bh (bit-field bw (* 16 p) 16))
                     (af (fcvt :f32 :f16 :rne ah))
                     (bf (fcvt :f32 :f16 :rne bh))
                     (prod (fmul :f32 :rne af bf)))
                (setf acc (canon :f32 (fadd :f32 :rne acc prod)))))))))
    acc))

(defun hmma-c-in (f32 c0 c1 c2 c3 row-i col-i)
  (declare (type (unsigned-byte 1) f32 row-i col-i)
           (type (unsigned-byte 32) c0 c1 c2 c3))
  (let ((idx (+ (* 2 row-i) col-i)))
    (if (= f32 1)
        (case idx (0 c0) (1 c1) (2 c2) (t c3))
        (let ((w (if (= row-i 0) c0 c1)))
          (fcvt :f32 :f16 :rne (bit-field w (* 16 col-i) 16))))))

;; UNVERIFIED: Single-lane HMMA reads own lane for matching fragment and 0 for peers;
;; full warp runs PTX mma.sync.aligned.m16n8k{8,16}.row.col.{f16,f32} over active lanes.
(defsm86 hmma (:doc "HMMA: warp m16n8k8 / m16n8k16 tensor-core matrix multiply-accumulate")
  (if (/= (logandc2 f72w19 #x18) 0)
      (raise :not-described)
      (let* ((k16 (bit-at f72w19 3))
             (f32 (bit-at f72w19 4))
             (lane (logand (sm86-lane cpu) 31))
             (g (ash lane -2))
             (tt (logand lane 3))
             (c0 (if (= rc 255) 0 (reg gpr rc)))
             (c1 (if (or (= rc 255) (>= (+ rc 1) 255)) 0 (reg gpr (+ rc 1))))
             (c2 (if (or (= rc 255) (>= (+ rc 2) 255)) 0 (reg gpr (+ rc 2))))
             (c3 (if (or (= rc 255) (>= (+ rc 3) 255)) 0 (reg gpr (+ rc 3))))
             (e00 (hmma-dot-elem cpu ra rb k16 g tt 0 0 (hmma-c-in f32 c0 c1 c2 c3 0 0)))
             (e01 (hmma-dot-elem cpu ra rb k16 g tt 0 1 (hmma-c-in f32 c0 c1 c2 c3 0 1)))
             (e10 (hmma-dot-elem cpu ra rb k16 g tt 1 0 (hmma-c-in f32 c0 c1 c2 c3 1 0)))
             (e11 (hmma-dot-elem cpu ra rb k16 g tt 1 1 (hmma-c-in f32 c0 c1 c2 c3 1 1))))
        (if (= f32 1)
            (progn
              (set-reg gpr rd e00)
              (when (< rd 254) (set-reg gpr (+ rd 1) e01))
              (when (< rd 253) (set-reg gpr (+ rd 2) e10))
              (when (< rd 252) (set-reg gpr (+ rd 3) e11)))
            (progn
              (set-reg gpr rd (logior (ash (canon :f16 (fcvt :f16 :f32 :rne e01)) 16)
                                      (canon :f16 (fcvt :f16 :f32 :rne e00))))
              (when (< rd 254)
                (set-reg gpr (+ rd 1)
                         (logior (ash (canon :f16 (fcvt :f16 :f32 :rne e11)) 16)
                                 (canon :f16 (fcvt :f16 :f32 :rne e10))))))))))
