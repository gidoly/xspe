;;;; swframe.lisp - the presenter where the CPU is the GPU host (XSPE_GPU=sw): pictures to the platform's screen, shown, shot.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The frames the rasterizer draws (swraster.lisp) and the pictures a machine makes itself go to the
;;;; platform's screen (vdhosts.lisp, tools/ctil/resolute/screen: a window, or offscreen for --shot,
;;;; --headless and <PREFIX>_PRESENT_DUMP), as on the SGX and the i915. No GPU is opened.
;;;;
;;;;   (present-open w h mode)       -> 0, or negative (the screen's: -5 a display and no window)
;;;;   (present-picture w h)         -> 1: then PRESENT-PICTURE-PUT each pixel, PRESENT-SHOW
;;;;   (present-show-black)          a black picture of the size shown last
;;;;   (present-shot path)           the picture shown last as a PPM -> 0, or negative

(in-package :present)

(defun present-vic-multi-reset ()
  "SW presenter stub: multi-slot VIC fallback to CPU."
  nil)

(defun present-vic-multi-has-bl-src-p ()
  "SW presenter stub: no staged BL sources."
  0)

(defun present-vic-multi-add-slot (dx0 dy0 dw dh sx0 sy0 sw sh y-ea y-lim uv-ea uv-lim
                                   y-pitch uv-pitch src-bh vu mat-en msh blend alpha10 clo chi
                                   m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23)
  "SW presenter stub: multi-slot VIC fallback to CPU."
  (declare (type u64 y-ea uv-ea)
           (type u32 dx0 dy0 dw dh sx0 sy0 sw sh y-lim uv-lim y-pitch uv-pitch src-bh vu
                 mat-en msh blend alpha10 clo chi
                 m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23)
           (ignorable dx0 dy0 dw dh sx0 sy0 sw sh y-ea y-lim uv-ea uv-lim y-pitch uv-pitch src-bh vu
                      mat-en msh blend alpha10 clo chi
                      m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23))
  0)

(defun present-gpu-vic-multi (p tx0 ty0 tx1 ty1 dst-y-ea dst-y-lim dst-uv-ea dst-uv-lim
                              dst-y-pitch dst-uv-pitch dst-bh flags bg0 bg1 bg2 bg3 preserve-dst)
  "SW presenter stub: multi-slot VIC fallback to CPU."
  (declare (type u64 dst-y-ea dst-uv-ea)
           (type u32 tx0 ty0 tx1 ty1 dst-y-lim dst-uv-lim dst-y-pitch dst-uv-pitch dst-bh flags
                 bg0 bg1 bg2 bg3 preserve-dst)
           (ignorable p tx0 ty0 tx1 ty1 dst-y-ea dst-y-lim dst-uv-ea dst-uv-lim
                      dst-y-pitch dst-uv-pitch dst-bh flags bg0 bg1 bg2 bg3 preserve-dst))
  0)

(defun present-nvdec-publish (p luma-ea luma-lim chroma-ea chroma-lim y-pitch uv-pitch bh ch)
  "SW presenter stub: no GPU-staged NVDEC cache."
  (declare (type u64 luma-ea chroma-ea)
           (type u32 luma-lim chroma-lim y-pitch uv-pitch bh ch)
           (ignorable p luma-ea luma-lim chroma-ea chroma-lim y-pitch uv-pitch bh ch))
  0)

(defun present-nvdec-invalidate-va (va bytes)
  "SW presenter stub: no GPU-staged NVDEC cache."
  (declare (type u64 va bytes) (ignorable va bytes))
  0)

(defun present-nvdec-invalidate-ch (ch)
  "SW presenter stub: no GPU-staged NVDEC cache."
  (declare (type u32 ch) (ignorable ch))
  nil)


(declaim (notinline present-sw-raster-close))
(defun present-sw-raster-close ()
  "overridden by swgrvraster.lisp to settle in-flight ring slots and reset tracker state on close"
  nil)

(defun present-compute-dispatch-indirect (p cs-handle arg-src arg-off cb-mask cb-addrs cb-sizes va-limit
                                          has-ssbo has-tex &optional (win-written 0) (sto-mask 0) (sto-written 0))
  "Stub for GPU-native compute indirect dispatch on SW presenter (falls back cleanly to 0)."
  (declare (type present p) (type u64 cs-handle arg-off va-limit)
           (type u32 arg-src cb-mask has-ssbo has-tex win-written sto-mask sto-written)
           (type (simple-array (unsigned-byte 64) (8)) cb-addrs)
           (type (simple-array (unsigned-byte 32) (8)) cb-sizes)
           (ignore p cs-handle arg-src arg-off cb-mask cb-addrs cb-sizes va-limit
                   has-ssbo has-tex win-written sto-mask sto-written))
  0)

(defun present-dispatch-indirect (p gfx cs-handle cb-mask cb-addrs cb-sizes va-limit has-ssbo has-tex
                                  &optional (win-written 0) (sto-mask 0) (sto-written 0))
  "Stub for core:gfx DISPATCH-INDIRECT on SW presenter (falls back cleanly to 0)."
  (declare (type present p) (type core:gfx gfx) (type u64 cs-handle va-limit)
           (type u32 cb-mask has-ssbo has-tex win-written sto-mask sto-written)
           (type (simple-array (unsigned-byte 64) (8)) cb-addrs)
           (type (simple-array (unsigned-byte 32) (8)) cb-sizes)
           (ignore p gfx cs-handle cb-mask cb-addrs cb-sizes va-limit
                   has-ssbo has-tex win-written sto-mask sto-written))
  0)

(defun present-write-gpu-semaphore (p addr lo hi four-words fallback-ts)
  "Stub for async GPU semaphore/timestamp write on SW presenter (falls back cleanly to 0)."
  (declare (type present p) (type u64 addr fallback-ts) (type u32 lo hi four-words)
           (ignore p addr lo hi four-words fallback-ts))
  0)

(defun present-patch-cb-from-indirect (p cb-addr cb-off arg-is-wb arg-off indexed)
  "Stub on software presenter: GPU CB0 indirect base-vertex/base-instance patch not applicable -> 0."
  (declare (ignore p cb-addr cb-off arg-is-wb arg-off indexed))
  0)

(define-screen-frame sw
  :max-w 2048 :max-pixels 4194304
  :direct t :notinline-picture t
  :touch-overlay t :prof t
  :sw-zpass t :pair-summary t
  :before-close ((present-sw-raster-close)
                 (present-sw-status)))
