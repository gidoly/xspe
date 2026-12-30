;;;; vicgrv_gpu.lisp - Live GPU-vs-CPU parity test for shared grv compute VIC (src/present/vicgrv.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Compiled & executed identically on BOTH Vulkan (grvspv, 0 VUIDs) and DX12 (grvdxil cs_6_0, --dx12-debug 1).
;;;; Compares PRESENT-GPU-VIC output in wide guest memory (wmem) byte-for-byte against the exact CPU
;;;; h1x-vic-execute ConfigStruct 3x4 color-matrix reference across linear, GOB block-linear, NV12/NV21,
;;;; RGBA8/BGRA8, crop/offset preserve-dst, and mat-en=0 passthrough cases.

(in-package :present)

(defun vgt-gob-off (x y pitch bh)
  (declare (type u32 x y pitch bh))
  (if (= bh 255)
      (+ (* y pitch) x)
      (let* ((gx (logior (ash (logand x 32) 3)
                         (ash (logand x 16) 1)
                         (logand x 15)))
             (gy-in (logior (ash (ash (logand y 7) -1) 6)
                            (ash (logand y 1) 4)))
             (bx (+ (ash (ash x -6) (+ 9 bh)) gx))
             (gy (ash y -3))
             (gobs-x (ash (+ pitch 63) -6))
             (blk-bytes (ash 512 bh))
             (in-blk (ash (logand gy (- (ash 1 bh) 1)) 9))
             (blk-row (* (ash gy (- (the s32 bh))) gobs-x blk-bytes)))
        (declare (type u32 gx gy-in bx gy gobs-x blk-bytes in-blk blk-row))
        (+ bx blk-row in-blk gy-in))))

(defun vgt-surf-bytes (pitch rows bh)
  (declare (type u32 pitch rows bh))
  (if (= bh 255)
      (* pitch rows)
      (let* ((gob-row (* (ash (+ pitch 63) -6) 64))
             (block-rows (ash 1 (+ 3 bh)))
             (aligned-rows (* (floor (+ rows block-rows -1) block-rows) block-rows)))
        (declare (type u32 gob-row block-rows aligned-rows))
        (* gob-row aligned-rows))))

(defun vgt-s32 (u)
  (declare (type u32 u))
  (if (>= u #x80000000) (- (the s64 u) #x100000000) (the s64 u)))

(defun vgt-mat-chan (q0 q1 q2 c0 c1 c2 c3 msh clo chi)
  (declare (type u32 q0 q1 q2 c0 c1 c2 c3 msh clo chi))
  (let* ((sum (+ (* (the s64 q0) (vgt-s32 c0))
                 (* (the s64 q1) (vgt-s32 c1))
                 (* (the s64 q2) (vgt-s32 c2))))
         (v (ash (+ (ash sum (- (the s32 msh))) (vgt-s32 c3)) -8))
         (cv (if (< v (the s64 clo)) (the s64 clo)
                 (if (> v (the s64 chi)) (the s64 chi) v)))
         (out (ash (ldb (byte 32 0) cv) -2)))
    (declare (type s64 sum v cv) (type u32 out))
    (if (> out 255) 255 out)))

(defun vgt-run-case (p sw sh w h src-bh dst-bh flags sx0 sy0 dx0 dy0
                     mat-en msh alpha8 clo chi
                     m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23
                     preserve-dst)
  "Run one GPU-vs-CPU parity case -> mismatch count (0 = exact match)."
  (declare (type present p)
           (type u32 sw sh w h src-bh dst-bh flags sx0 sy0 dx0 dy0
                 mat-en msh alpha8 clo chi
                 m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23 preserve-dst))
  (let* ((y-pitch (if (= src-bh 255) (logand (+ sw 63) (lognot 63)) (* (ash (+ sw 63) -6) 64)))
         (uv-pitch (if (= src-bh 255) (logand (+ sw 63) (lognot 63)) (* (ash (+ sw 63) -6) 64)))
         (dst-pitch (if (= dst-bh 255) (* sw 4) (* (ash (+ (* sw 4) 63) -6) 64)))
         (y-lim (vgt-surf-bytes y-pitch sh src-bh))
         (uv-lim (vgt-surf-bytes uv-pitch (ash (+ sh 1) -1) src-bh))
         (dst-lim (vgt-surf-bytes dst-pitch sh dst-bh))
         (y-ea #x1000000)
         (uv-ea #x1200000)
         (dst-ea #x1400000)
         (ref-ea #x1800000)
         (swap-rb (/= (logand flags 4) 0))
         (swap-uv (/= (logand flags 8) 0))
         (mismatches 0))
    (declare (type u32 y-pitch uv-pitch dst-pitch y-lim uv-lim dst-lim mismatches)
             (type u64 y-ea uv-ea dst-ea ref-ea))
    ;; Zero source planes, then fill deterministic Y and UV patterns
    (dotimes (i y-lim) (core:wmem-write 8 (+ y-ea i) 0))
    (dotimes (i uv-lim) (core:wmem-write 8 (+ uv-ea i) 0))
    (dotimes (py sh)
      (dotimes (px sw)
        (let ((y8 (logand (+ 16 (* px 13) (* py 23)) #xFF))
              (yo (vgt-gob-off px py y-pitch src-bh)))
          (declare (type u32 y8 yo))
          (when (< yo y-lim) (core:wmem-write 8 (+ y-ea yo) y8)))))
    (dotimes (cy (ash (+ sh 1) -1))
      (dotimes (cx (ash (+ sw 1) -1))
        (let ((c0 (logand (+ 40 (* cx 29) (* cy 37)) #xFF))
              (c1 (logand (+ 200 (- (* cx 19)) (* cy 31)) #xFF))
              (o0 (vgt-gob-off (* cx 2) cy uv-pitch src-bh))
              (o1 (vgt-gob-off (+ (* cx 2) 1) cy uv-pitch src-bh)))
          (declare (type u32 c0 c1 o0 o1))
          (when (< o0 uv-lim) (core:wmem-write 8 (+ uv-ea o0) c0))
          (when (< o1 uv-lim) (core:wmem-write 8 (+ uv-ea o1) c1)))))
    ;; Fill dst & ref with identical sentinel pattern so preserve-dst and padding are verified bit-for-bit
    (dotimes (i dst-lim)
      (let ((s (logand (+ #xA5 (* i 7)) #xFF)))
        (declare (type u32 s))
        (core:wmem-write 8 (+ dst-ea i) s)
        (core:wmem-write 8 (+ ref-ea i) s)))
    ;; Compute exact CPU reference into ref-ea
    (dotimes (py h)
      (dotimes (px w)
        (let* ((sx (+ px sx0))
               (sy (+ py sy0))
               (dx (+ px dx0))
               (dy (+ py dy0))
               (yo (vgt-gob-off sx sy y-pitch src-bh))
               (uo (vgt-gob-off (logand sx (lognot 1)) (ash sy -1) uv-pitch src-bh))
               (vo (vgt-gob-off (+ (logand sx (lognot 1)) 1) (ash sy -1) uv-pitch src-bh))
               (y8 (if (< yo y-lim) (core:wmem-read 8 (+ y-ea yo)) 0))
               (c0 (if (< uo uv-lim) (core:wmem-read 8 (+ uv-ea uo)) 0))
               (c1 (if (< vo uv-lim) (core:wmem-read 8 (+ uv-ea vo)) 0))
               (u8 (if swap-uv c1 c0))
               (v8 (if swap-uv c0 c1))
               (q0 (ash y8 2))
               (q1 (ash u8 2))
               (q2 (ash v8 2))
               (r (if (/= mat-en 0) (vgt-mat-chan q0 q1 q2 m00 m01 m02 m03 msh clo chi) y8))
               (g (if (/= mat-en 0) (vgt-mat-chan q0 q1 q2 m10 m11 m12 m13 msh clo chi) u8))
               (b (if (/= mat-en 0) (vgt-mat-chan q0 q1 q2 m20 m21 m22 m23 msh clo chi) v8))
               (b0 (if swap-rb b r))
               (b2 (if swap-rb r b))
               (doff (vgt-gob-off (* dx 4) dy dst-pitch dst-bh)))
          (declare (type u32 sx sy dx dy yo uo vo y8 c0 c1 u8 v8 q0 q1 q2 r g b b0 b2 doff))
          (when (< (+ doff 3) dst-lim)
            (core:wmem-write 8 (+ ref-ea doff) b0)
            (core:wmem-write 8 (+ ref-ea doff 1) g)
            (core:wmem-write 8 (+ ref-ea doff 2) b2)
            (core:wmem-write 8 (+ ref-ea doff 3) alpha8)))))
    ;; Execute on GPU via shared present-gpu-vic
    (let ((ok (present-gpu-vic p w h y-ea y-lim uv-ea uv-lim dst-ea dst-lim
                               y-pitch uv-pitch dst-pitch src-bh dst-bh flags
                               sx0 sy0 dx0 dy0 mat-en msh alpha8 clo chi
                               m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23
                               preserve-dst)))
      (declare (type u32 ok))
      (when (= ok 0)
        (return-from vgt-run-case #xFFFF)))
    ;; Compare every byte of dst-ea against ref-ea
    (dotimes (i dst-lim)
      (unless (= (core:wmem-read 8 (+ dst-ea i)) (core:wmem-read 8 (+ ref-ea i)))
        (setq mismatches (+ mismatches 1))))
    mismatches))

(define-entry main "main" ()
  (core:host-wmem-reserve 39)
  (let ((rc (present-open 64 64 2)))
    (declare (type s32 rc))
    (when (< rc 0)
      (host-write-string "FAIL: present-open rc=")
      (host-write-udec (ldb (byte 32 0) rc))
      (host-newline)
      (return-from main 1))
    (let ((p *present*) (total-mis 0))
      (declare (type u32 total-mis))
      ;; Case 1: NV12 linear -> RGBA8 linear, BT.601 ConfigStruct matrix (mat-en=1, msh=1)
      (setq total-mis (+ total-mis
                         (vgt-run-case p 32 16 32 16 255 255 16 0 0 0 0
                                       1 1 255 0 1023
                                       596 0 817 (ldb (byte 32 0) -114084)
                                       596 (ldb (byte 32 0) -200) (ldb (byte 32 0) -416) 69460
                                       596 1033 0 (ldb (byte 32 0) -141696)
                                       0)))
      ;; Case 2: NV21 linear -> BGRA8 linear, BT.709 ConfigStruct matrix (mat-en=1, msh=2, alpha=128, clamp 16..960)
      (setq total-mis (+ total-mis
                         (vgt-run-case p 32 16 32 16 255 255 28 0 0 0 0
                                       1 2 128 16 960
                                       1192 0 1836 (ldb (byte 32 0) -127144)
                                       1192 (ldb (byte 32 0) -218) (ldb (byte 32 0) -546) 39348
                                       1192 2163 0 (ldb (byte 32 0) -148076)
                                       0)))
      ;; Case 3: NV12 GOB block-linear bh=1 -> RGBA8 GOB block-linear bh=1, preserve-dst=1
      (setq total-mis (+ total-mis
                         (vgt-run-case p 64 32 64 32 1 1 16 0 0 0 0
                                       1 1 255 0 1023
                                       596 0 817 (ldb (byte 32 0) -114084)
                                       596 (ldb (byte 32 0) -200) (ldb (byte 32 0) -416) 69460
                                       596 1033 0 (ldb (byte 32 0) -141696)
                                       1)))
      ;; Case 4: NV12 linear crop/offset (sx0=6, sy0=4, dx0=8, dy0=6, w=24, h=12) with preserve-dst=1
      (setq total-mis (+ total-mis
                         (vgt-run-case p 48 24 24 12 255 255 16 6 4 8 6
                                       1 1 255 0 1023
                                       596 0 817 (ldb (byte 32 0) -114084)
                                       596 (ldb (byte 32 0) -200) (ldb (byte 32 0) -416) 69460
                                       596 1033 0 (ldb (byte 32 0) -141696)
                                       1)))
      ;; Case 5: NV12 linear mat-en=0 passthrough with custom alpha=200
      (setq total-mis (+ total-mis
                         (vgt-run-case p 16 8 16 8 255 255 16 0 0 0 0
                                       0 0 200 0 1023
                                       0 0 0 0 0 0 0 0 0 0 0 0
                                       0)))
      (let ((dispatches (wrap 32 *present-vic-gpu-dispatches*)))
        (declare (type u32 dispatches))
        (present-close)
        (if (and (= total-mis 0) (= dispatches 5))
            (progn
              (host-write-string "PASS: present_vicgrv_gpu cases=5 dispatches=")
              (host-write-udec dispatches)
              (host-write-string " mismatches=0")
              (host-newline)
              0)
            (progn
              (host-write-string "FAIL: present_vicgrv_gpu dispatches=")
              (host-write-udec dispatches)
              (host-write-string " mismatches=")
              (host-write-udec total-mis)
              (host-newline)
              1))))))
