;;;; depth_stencil_wb_batch.lisp - deterministic unit test for batched depth/depth-stencil writebacks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defvar *ds-wb-buf* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *ds-enq-count* 0)
(defvar *ds-enq-depth* 0)
(defvar *ds-enq-stencil* 0)
(defvar *ds-flush-waits* 0)
(defvar *ds-single-wbs* 0)

(defun present::pr-open (p) (declare (ignore p)) 1)

(defun mx-valid-gva-p (gva)
  (declare (type (unsigned-byte 64) gva))
  (if (and (/= gva 0) (< gva #x10000000000)) 1 0))

(defun ds-wb-put-u32 (off val)
  (declare (type (unsigned-byte 32) off val))
  (setf (aref *ds-wb-buf* off) (ldb (byte 8 0) val)
        (aref *ds-wb-buf* (+ off 1)) (ldb (byte 8 8) val)
        (aref *ds-wb-buf* (+ off 2)) (ldb (byte 8 16) val)
        (aref *ds-wb-buf* (+ off 3)) (ldb (byte 8 24) val))
  nil)

(defun ds-wb-put-u16 (off val)
  (declare (type (unsigned-byte 32) off val))
  (setf (aref *ds-wb-buf* off) (ldb (byte 8 0) val)
        (aref *ds-wb-buf* (+ off 1)) (ldb (byte 8 8) val))
  nil)

(defun ds-wb-get (off bytes)
  (declare (type (unsigned-byte 32) off bytes))
  (case bytes
    (1 (aref *ds-wb-buf* off))
    (2 (logior (aref *ds-wb-buf* off)
               (ash (aref *ds-wb-buf* (+ off 1)) 8)))
    (4 (logior (aref *ds-wb-buf* off)
               (ash (aref *ds-wb-buf* (+ off 1)) 8)
               (ash (aref *ds-wb-buf* (+ off 2)) 16)
               (ash (aref *ds-wb-buf* (+ off 3)) 24)))
    (otherwise 0)))

(defun ds-wb-to-wmem (wb-off pa bytes)
  (declare (type (unsigned-byte 32) wb-off bytes) (type (unsigned-byte 64) pa))
  (dotimes (k bytes)
    (wmem-write 8 (wrap 64 (+ pa k)) (aref *ds-wb-buf* (+ wb-off k))))
  nil)

(defun present::present-read-rect-enqueue (p img x y w h off bpp aspect)
  (declare (type (unsigned-byte 32) img x y w h off bpp aspect) (ignore p x y))
  (setq *ds-enq-count* (+ *ds-enq-count* 1))
  (if (= aspect 1)
      (progn
        (setq *ds-enq-stencil* (+ *ds-enq-stencil* 1))
        (dotimes (px (* w h))
          (setf (aref *ds-wb-buf* (+ off px)) (logand (+ (* img 17) px #xA0) #xFF))))
      (progn
        (setq *ds-enq-depth* (+ *ds-enq-depth* 1))
        (dotimes (px (* w h))
          (cond
            ((= bpp 2) (ds-wb-put-u16 (+ off (* px 2)) (logand (+ (* img #x100) px #x1234) #xFFFF)))
            ((= bpp 4)
             (let ((val (if (= img 3)
                            (logand (+ #x00345600 px) #xFFFFFF)
                            (logior #x3F000000 (ash (logand img #xF) 16) px))))
               (ds-wb-put-u32 (+ off (* px 4)) val)))))))
  0)

(defun present::present-read-flush-wait (p)
  (declare (ignore p))
  (setq *ds-flush-waits* (+ *ds-flush-waits* 1))
  nil)

(defun ds-d32f-p (hfmt)
  (declare (type (unsigned-byte 32) hfmt))
  (= hfmt 2))

(defun ds-clear-slot (slot)
  (declare (type (unsigned-byte 32) slot))
  (setf (aref (present:rtc-dirty present:*rtcache*) slot) 0)
  (core::rtcache-dirty-remove present:*rtcache* slot)
  nil)

(defun ds-single-wb (p slot)
  (declare (ignore p))
  (setq *ds-single-wbs* (+ *ds-single-wbs* 1))
  (ds-clear-slot slot)
  nil)

(defun ds-register-depth-slot (slot img gva w h fmt hfmt span)
  (declare (type (unsigned-byte 32) slot img w h fmt hfmt) (type (unsigned-byte 64) gva span))
  (let ((rc present:*rtcache*))
    (setf (aref (present:rtc-image rc) slot) img
          (aref (present:rtc-address rc) slot) gva
          (aref (present:rtc-width rc) slot) w
          (aref (present:rtc-height rc) slot) h
          (aref (present:rtc-guest-fmt rc) slot) fmt
          (aref (present:rtc-host-fmt rc) slot) hfmt
          (aref (present:rtc-depth-p rc) slot) 1
          (aref (present:rtc-layout rc) slot) 1
          (aref (present:rtc-pitch rc) slot) (* w (isel:mxgfx-depth-bpp fmt))
          (aref (present:rtc-tile-mode rc) slot) 0
          (aref (present:rtc-span-bytes rc) slot) span
          (aref (present:rtc-dirty rc) slot) 1)
    (core::rtcache-dirty-add rc slot))
  nil)

(defun ds-sync-all (gva bytes)
  (declare (type (unsigned-byte 64) gva bytes))
  (mx-sync-targets-batched nil gva bytes 1 rc slot gva-s span
    (values (mx-wb-color-batch-bytes rc slot 4 4 0) 4 4 0)
    ds-single-wb
    ds-wb-get
    (ds-clear-slot slot)
    fmt bpp hbpp xfm dst src
    (isel:mxgfx-wb-color-texel bpp xfm ds-wb-get dst src)
    ds-wb-to-wmem
    ds-d32f-p))

(defun test-depth-stencil-wb-batch ()
  (gmmu-reset)
  (gmmu-map #x10000000 #x100010000 #x40000 0)
  (core:gpuown-reset core:*gpuown*)
  (present:rtcache-reset)
  (let ((fmt-d16    (mx-zeta-texfmt #x13))
        (fmt-d32f   (mx-zeta-texfmt #x0A))
        (fmt-d24s8  (mx-zeta-texfmt #x14))
        (fmt-d32fs8 (mx-zeta-texfmt #x19)))
    ;; 1. Multi-target batch across D16, D32F, D24S8, D32FS8 -> 1 flush-wait, 6 plane enqueues, bit-exact WMEM
    (setq *ds-enq-count* 0 *ds-enq-depth* 0 *ds-enq-stencil* 0 *ds-flush-waits* 0 *ds-single-wbs* 0)
    (ds-register-depth-slot 0 1 #x10000000 4 2 fmt-d16    1 16)
    (ds-register-depth-slot 1 2 #x10001000 4 2 fmt-d32f   2 32)
    (ds-register-depth-slot 2 3 #x10002000 4 2 fmt-d24s8  1 32)
    (ds-register-depth-slot 3 4 #x10003000 4 2 fmt-d32fs8 2 64)
    (let ((nsync (ds-sync-all #x10000000 #x4000)))
      ;; Verify bit-exact pixel 0 and pixel 7 of each format
      (let* ((d16-p0 (wmem-read 16 #x100010000))
             (d16-p7 (wmem-read 16 #x10001000E))
             (d32-p0 (wmem-read 32 #x100011000))
             (d32-p7 (wmem-read 32 #x10001101C))
             (d24s8-p0 (wmem-read 32 #x100012000))
             (d24s8-p7 (wmem-read 32 #x10001201C))
             (d32fs8-d0 (wmem-read 32 #x100013000))
             (d32fs8-s0 (wmem-read 32 #x100013004))
             (d32fs8-d7 (wmem-read 32 #x100013038))
             (d32fs8-s7 (wmem-read 32 #x10001303C)))
        (unless (and (= nsync 4) (= *ds-flush-waits* 1) (= *ds-single-wbs* 0)
                     (= *ds-enq-count* 6) (= *ds-enq-depth* 4) (= *ds-enq-stencil* 2))
          (error "multi-ds batch counts mismatch: nsync=~D waits=~D single=~D enq=~D (~D/~D)"
                 nsync *ds-flush-waits* *ds-single-wbs* *ds-enq-count* *ds-enq-depth* *ds-enq-stencil*))
        (unless (and (= d16-p0 #x1334) (= d16-p7 #x133B)
                     (= d32-p0 #x3F020000) (= d32-p7 #x3F020007)
                     (= d24s8-p0 (logior (ash #x345600 8) (logand (+ (* 3 17) 0 #xA0) #xFF)))
                     (= d24s8-p7 (logior (ash #x345607 8) (logand (+ (* 3 17) 7 #xA0) #xFF)))
                     (= d32fs8-d0 #x3F040000)
                     (= d32fs8-s0 (logand (+ (* 4 17) 0 #xA0) #xFF))
                     (= d32fs8-d7 #x3F040007)
                     (= d32fs8-s7 (logand (+ (* 4 17) 7 #xA0) #xFF)))
          (error "multi-ds bit-exact mismatch: d16=(~X ~X) d32=(~X ~X) d24s8=(~X ~X) d32fs8=(~X/~X ~X/~X)"
                 d16-p0 d16-p7 d32-p0 d32-p7 d24s8-p0 d24s8-p7 d32fs8-d0 d32fs8-s0 d32fs8-d7 d32fs8-s7))
        (format t "multi-ds ok nsync=~D waits=~D enq=~D~%" nsync *ds-flush-waits* *ds-enq-count*)))

    ;; 2. Single combined D24S8 target still coalesces both planes into 1 flush-wait
    (present:rtcache-reset)
    (setq *ds-enq-count* 0 *ds-enq-depth* 0 *ds-enq-stencil* 0 *ds-flush-waits* 0 *ds-single-wbs* 0)
    (ds-register-depth-slot 0 3 #x10002000 4 2 fmt-d24s8 1 32)
    (let ((nsync (ds-sync-all #x10002000 #x1000)))
      (unless (and (= nsync 1) (= *ds-flush-waits* 1) (= *ds-single-wbs* 0)
                   (= *ds-enq-count* 2) (= *ds-enq-depth* 1) (= *ds-enq-stencil* 1))
        (error "single-d24s8 mismatch: nsync=~D waits=~D single=~D enq=~D"
               nsync *ds-flush-waits* *ds-single-wbs* *ds-enq-count*))
      (format t "single-d24s8 ok waits=~D enq=~D~%" *ds-flush-waits* *ds-enq-count*))

    ;; 3. Atomic 2-slot capacity split: 17 combined D24S8 targets (34 planes > 32) -> 2 flush-waits (16 + 1)
    (present:rtcache-reset)
    (setq *ds-enq-count* 0 *ds-enq-depth* 0 *ds-enq-stencil* 0 *ds-flush-waits* 0 *ds-single-wbs* 0)
    (dotimes (i 17)
      (ds-register-depth-slot i (+ i 1) (+ #x10000000 (* i #x1000)) 4 2 fmt-d24s8 1 32))
    (let ((nsync (ds-sync-all #x10000000 #x20000)))
      (unless (and (= nsync 17) (= *ds-flush-waits* 2) (= *ds-single-wbs* 0)
                   (= *ds-enq-count* 34) (= *ds-enq-depth* 17) (= *ds-enq-stencil* 17))
        (error "cap-split mismatch: nsync=~D waits=~D single=~D enq=~D"
               nsync *ds-flush-waits* *ds-single-wbs* *ds-enq-count*))
      (format t "cap-split ok nsync=~D waits=~D enq=~D~%" nsync *ds-flush-waits* *ds-enq-count*))

    ;; 4. Oversized depth target (> +gfx-writeback-limit+) falls back cleanly to single-wb-fn
    (present:rtcache-reset)
    (setq *ds-enq-count* 0 *ds-flush-waits* 0 *ds-single-wbs* 0)
    (ds-register-depth-slot 0 1 #x10000000 4096 2048 fmt-d24s8 1 #x2000000)
    (let ((nsync (ds-sync-all #x10000000 #x2000000)))
      (unless (and (= nsync 1) (= *ds-flush-waits* 0) (= *ds-single-wbs* 1) (= *ds-enq-count* 0))
        (error "oversize fallback mismatch: nsync=~D waits=~D single=~D enq=~D"
               nsync *ds-flush-waits* *ds-single-wbs* *ds-enq-count*))
      (format t "oversize-fallback ok single=~D waits=~D~%" *ds-single-wbs* *ds-flush-waits*))))

(test-depth-stencil-wb-batch)
