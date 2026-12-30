;;;; mtlhosts.lisp - Metal presenter device-layer defhosts (tools/ctil/resolute/metal/metal.h).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each defhost matches tools/ctil/resolute/metal/metal.h 1:1. Reference bodies
;;;; record calls into *PRESENT-MTL-TRACE* and maintain deterministic handles and
;;;; an upload buffer for ECL and ctil --eval tests without Apple hardware.

(in-package :present)

(defvar *present-mtl-trace* nil
  "When non-nil, a list accumulating traced host_mtlp_* calls (newest first).")
(defvar *ref-images* 0)
(defvar *ref-surface-size* 0)
(defvar *ref-title* "")
(defvar *ref-title-chars* nil)
(defvar *ref-mtl-upload* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))

(defun present-mtl-trace-reset (&optional trace)
  (setq *present-mtl-trace* (if trace (list :start) nil)
        *ref-images* 0
        *ref-title* ""
        *ref-title-chars* nil)
  (fill *ref-mtl-upload* 0)
  nil)

(defun mtlp-trace (name &rest args)
  (when *present-mtl-trace*
    (push (cons name args) *present-mtl-trace*))
  nil)

(defhost host-mtlp-open ((width u32) (height u32) (mode u32)) s32
  (setq *ref-images* 0)
  (mtlp-trace "open" width height mode)
  0)

(defhost host-mtlp-close () nil
  (mtlp-trace "close")
  nil)

(defhost host-mtlp-device () u64 #xDE71CE)
(defhost host-mtlp-queue () u64 #x090E)
(defhost host-mtlp-residency-set () u64 #xE51D)
(defhost host-mtlp-binary-archive () u64 #xBA01)

(defun present-cap-uma-direct ()
  "Apple silicon unified memory supports direct MTLStorageModeShared uploads."
  (declare (values u32))
  1)

(defun present-cap-astc-ldr ()
  "Apple silicon GPUs support native hardware ASTC_LDR textures."
  (declare (values u32))
  1)

(defhost host-mtlp-poll () s32 0)

(defhost host-mtlp-title ((c u32)) nil
  (if (= c 0)
      (setq *ref-title* (coerce (reverse *ref-title-chars*) 'string)
            *ref-title-chars* nil)
      (push (code-char c) *ref-title-chars*))
  nil)

(defhost host-mtlp-title-fact ((which u32)) nil
  (map nil (lambda (c) (push c *ref-title-chars*))
       (case which (1 "the reference Metal device") (2 "0000000") (t "?")))
  nil)

(defun host-vkp-title (c)
  (declare (type u32 c))
  (host-mtlp-title c))

(defun host-vkp-title-fact (which)
  (declare (type u32 which))
  (host-mtlp-title-fact which))

(defhost host-mtlp-video-mode ((width u32) (height u32)) nil
  (mtlp-trace "video-mode" width height)
  nil)

(defhost host-mtlp-surface-size () u32 *ref-surface-size*)

(defhost host-mtlp-show-rect ((x u32) (y u32) (w u32) (h u32)) nil
  (mtlp-trace "show-rect" x y w h)
  nil)

;; the compute rasteriser: the reference bodies answer nothing, the compiled
;; build binds these names to present.m's host_mtlp_* ([MTLSDK])
;; host-mtlp-compute-pipeline: a Metal 4 compute pipeline of LIBRARY's function NAME
(defhost host-mtlp-compute-pipeline ((library u64) (name string)) u64 0 0)
(defhost host-mtlp-argument-table ((buffers u32) (textures u32) (samplers u32)) u64 0)
(defhost host-mtlp-compute-begin ((pipeline u64) (table u64)) nil nil)
(defhost host-mtlp-compute-texture ((table u64) (slot u32) (texture u64)) nil nil)
(defhost host-mtlp-compute-sampler ((table u64) (slot u32) (sampler u64)) nil nil)
(defhost host-mtlp-compute-address ((table u64) (slot u32) (address u64)) nil nil)
(defhost host-mtlp-compute-dispatch ((gx u32) (gy u32) (gz u32)) nil nil)
(defhost host-mtlp-compute-dispatch-tg ((gx u32) (gy u32) (gz u32) (tx u32) (ty u32) (tz u32)) nil nil)
(defhost host-mtl-4-render-command-encoder-draw-primitives-indirect
    ((enc u64) (primitive-type u64) (indirect-buffer-addr u64)) nil
  (declare (ignore enc primitive-type indirect-buffer-addr))
  nil)
(defhost host-mtl-4-render-command-encoder-draw-indexed-primitives-indirect
    ((enc u64) (primitive-type u64) (index-type u64) (index-buffer u64) (index-buffer-length u64)
     (indirect-buffer-addr u64)) nil
  (declare (ignore enc primitive-type index-type index-buffer index-buffer-length indirect-buffer-addr))
  nil)
(defhost host-mtlp-compute-end () nil nil)
(defhost host-mtlp-read-texture ((image u32) (x u32) (y u32) (w u32) (h u32) (offset u32) (texel-bytes u32)) s32 0)
(defhost host-mtlp-upload-texture ((image u32) (x u32) (y u32) (w u32) (h u32) (offset u32) (texel-bytes u32)) nil nil)
(defhost host-mtlp-blit-image-rect ((dst u32) (src u32) (dx u32) (dy u32) (dw u32) (dh u32)
                                    (sx u32) (sy u32) (sw u32) (sh u32) (dst-layer u32) (src-layer u32)
                                    (linear u8)) u32
  (mtlp-trace "blit-image-rect" dst src dx dy dw dh sx sy sw sh dst-layer src-layer linear)
  (if (or (= dst 0) (= src 0) (= dst src)
          (= dw 0) (= dh 0) (= sw 0) (= sh 0) (/= dw sw) (/= dh sh) (/= linear 0))
      0 1))

(defhost host-mtlp-detile-copy ((image u32) (level u32) (layer u32) (x u32) (y u32) (z u32)
                                (w u32) (h u32) (d u32) (offset u32) (row-pitch u32) (slice-bytes u32)) u32
  (mtlp-trace "detile-copy" image level layer x y z w h d offset row-pitch slice-bytes)
  (if (or (= image 0) (= w 0) (= h 0) (= row-pitch 0)) 0 1))

(defhost host-mtlp-image ((width u32) (height u32) (format u32)) u32
  (setq *ref-images* (+ *ref-images* 1))
  (mtlp-trace "image" width height format)
  *ref-images*)

(defhost host-mtlp-image-memoryless ((width u32) (height u32) (format u32)) u32
  (setq *ref-images* (+ *ref-images* 1))
  (mtlp-trace "image-memoryless" width height format)
  *ref-images*)

(defhost host-mtlp-texture ((width u32) (height u32) (depth u32) (layers u32) (levels u32) (format u32) (flags u32)) u32
  (setq *ref-images* (+ *ref-images* 1))
  (mtlp-trace "texture" width height depth layers levels format flags)
  *ref-images*)

(defhost host-mtlp-image-handle ((image u32)) u64
  (if (= image 0) 0 (logior #x7E000000 image)))

(defhost host-mtlp-image-free ((image u32)) nil
  (mtlp-trace "image-free" image)
  nil)

(defhost host-mtlp-texture-copy ((image u32) (level u32) (layer u32) (width u32) (height u32) (depth u32)
                                 (row-bytes u32) (offset u32)) nil
  (mtlp-trace "texture-copy" image level layer width height depth row-bytes offset)
  nil)

(defhost host-mtlp-upload-buffer ((k u32)) u64
  (declare (ignore k))
  #x80000000)

;; guest memory imported in place as an MTLBuffer: the reference host's flat mapping is off by default
(defparameter *ref-guest-pinned* 0 "reference host: 1 for a flat, pinned guest mapping")
(defparameter *ref-guest-page* 4096 "reference host: the guest mapping's page size")
(defparameter *ref-guest-size* 0 "reference host: the guest mapping's bytes")
(defparameter *ref-guest-flat-base* 0 "reference host: the guest mapping's host address")
(defparameter *ref-guest-gpu-base* 0 "reference host: the imported buffer's GPU address")
(defparameter *ref-guest-gen* 0 "reference host: the guest mapping's generation")
(defhost host-mtlp-guest-pinned () u32 *ref-guest-pinned*)
(defhost host-mtlp-guest-page () u32 *ref-guest-page*)
(defhost host-mtlp-guest-flat ((ea u32) (bytes u32)) u64
  (if (and (/= *ref-guest-flat-base* 0) (> bytes 0)
           (<= (+ (wrap 64 ea) (wrap 64 bytes)) (wrap 64 *ref-guest-size*)))
      (+ (wrap 64 *ref-guest-flat-base*) (wrap 64 ea))
      0))
(defhost host-mtlp-guest-size () u32 *ref-guest-size*)
(defhost host-mtlp-guest-gen () u32 *ref-guest-gen*)
(defhost host-mtlp-guest-import ((ptr u64) (bytes u32) (offset u32) (gen u32)) u64
  (declare (ignore gen))
  (if (and (/= ptr 0) (> bytes 0) (/= *ref-guest-gpu-base* 0)
           (<= (+ (wrap 64 bytes) (wrap 64 offset)) (wrap 64 *ref-guest-size*)))
      (+ (wrap 64 *ref-guest-gpu-base*) (wrap 64 offset))
      0))

(defhost host-mtlp-upload-size () u32 (* 16 1024 1024))
(defhost host-mtlp-upload-chunk () u32 (* 16 1024 1024))
(defhost host-mtlp-in-flight () u32 3)

(defhost host-mtlp-put8 ((offset u32) (value u32)) nil
  (when (< offset 65536)
    (setf (aref *ref-mtl-upload* offset) (ldb (byte 8 0) value)))
  nil)

(defhost host-mtlp-put16 ((offset u32) (value u32)) nil
  (when (< (+ offset 1) 65536)
    (setf (aref *ref-mtl-upload* offset) (ldb (byte 8 0) value)
          (aref *ref-mtl-upload* (+ offset 1)) (ldb (byte 8 8) value)))
  nil)

(defhost host-mtlp-put32 ((offset u32) (value u32)) nil
  (when (< (+ offset 3) 65536)
    (setf (aref *ref-mtl-upload* offset) (ldb (byte 8 0) value)
          (aref *ref-mtl-upload* (+ offset 1)) (ldb (byte 8 8) value)
          (aref *ref-mtl-upload* (+ offset 2)) (ldb (byte 8 16) value)
          (aref *ref-mtl-upload* (+ offset 3)) (ldb (byte 8 24) value)))
  nil)

(defhost host-mtlp-get ((offset u32) (bytes u32)) u32
  (let ((v 0))
    (when (<= (+ offset bytes) 65536)
      (dotimes (i (min bytes 4))
        (setq v (logior v (ash (aref *ref-mtl-upload* (+ offset i)) (* 8 i))))))
    v))

(defhost host-mtlp-put-constants ((offset u32) (words (simple-array (unsigned-byte 32) (1872))) (bytes u32)) nil
  (declare (ignore words))
  (mtlp-trace "put-constants" offset bytes)
  nil)

(defhost host-mtlp-put-guest ((offset u32) (ea u32) (bytes u32) (swap u32)) nil
  (mtlp-trace "put-guest" offset ea bytes swap)
  nil)

(defhost host-mtlp-get-guest-rect ((ea u32) (offset u32) (row-bytes u32) (height u32) (dst-pitch u32) (swap u32)) nil
  (mtlp-trace "get-guest-rect" ea offset row-bytes height dst-pitch swap)
  nil)

(defhost host-mtlp-library-function ((lib u64) (name string)) u64
  (mtlp-trace "library-function" lib name)
  (if (= lib 0) 0 (logior #xF0000000 (logand lib #xFFFFFFF))))

(defhost host-mtlp-frame-begin () u64
  (mtlp-trace "frame-begin")
  #xCB01)

(defhost host-mtlp-pass-barrier () nil
  (mtlp-trace "pass-barrier")
  nil)

(defhost host-mtlp-frame-end ((image u32)) s32
  (mtlp-trace "frame-end" image)
  0)

(defhost host-mtlp-set-flip-v ((flip u32)) nil
  (mtlp-trace "set-flip-v" flip)
  nil)

(defhost host-mtlp-wait () nil
  (mtlp-trace "wait")
  nil)

(defhost host-mtlp-flush () nil
  (mtlp-trace "flush")
  nil)

(defhost host-mtlp-read-image ((image u32) (width u32) (height u32) (offset u32) (texel-bytes u32)) s32
  (mtlp-trace "read-image" image width height offset texel-bytes)
  0)

(defhost host-mtlp-pixel ((x u32) (y u32)) u32
  (declare (ignore x y))
  0)

(defhost host-mtlp-dump ((path string)) s32
  (mtlp-trace "dump" path)
  0)

(defhost host-mtlp-say ((s string)) nil
  (write-line s *error-output*)
  nil)

(defhost host-mtlp-release ((handle u64)) nil
  (mtlp-trace "release" handle)
  nil)

(defhost host-mtlp-host-mem-import-align () u32 0)

(defun present-host-mem-import-align ()
  "Minimum host pointer and size alignment (OS page size: 16384 on Apple silicon, 4096 on x86_64) for Metal newBufferWithBytesNoCopy."
  (host-mtlp-host-mem-import-align))

(defun present-cap-host-mem-import ()
  "Non-zero (+GFX-CAP-HOST-MEM-IMPORT+) when Metal supports zero-copy host memory import, else 0."
  (if (> (present-host-mem-import-align) 0)
      +gfx-cap-host-mem-import+
      0))

;;; ---- host settings of the Metal presenter (tools/ctil/resolute/metal/) -----------------------------

(define-host-setting "MTL_DEVICE" "N"
  "the Metal physical device by index (default 0: the system default / first Metal 4 device)")
(define-host-setting "MTL_OFF" "KEYS"
  "Metal features turned off, a comma list of names or 0x keys (default: none)")
(define-host-setting "MTL_ARCHIVE" "FILE"
  "path to a Metal binary archive loaded and updated with compiled pipelines (default: none)")
(define-host-setting "MTL_CAPTURE" "FILE"
  "write a Metal GPU capture trace document to FILE (requires MTL_CAPTURE_ENABLED=1; default: off)")

(host-does :gpu-wait host-mtlp-wait host-mtlp-flush host-mtlp-frame-begin host-mtlp-frame-end
           host-mtlp-read-image host-mtlp-read-texture)
(host-does :compile host-mtlp-compute-pipeline host-mtlp-library-function)
(defmacro present-storage-fmtless-ok () 0)
