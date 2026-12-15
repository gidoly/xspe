;;;; noraster.lisp - fallback PRESENT-RASTER-* surface for GPU hosts without a compute rasterizer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded when XSPE_GPU_HAS_RASTER is OFF and the host has no hardware planner of its own
;;;; (mtl, d3dkmt_nv, dx12, and non-cfl i915 models). PRESENT-RASTER-OPEN returns -1 so callers
;;;; such as src/sys/ps1/show.lisp stay on the CPU reference rasterizer and show pictures via
;;;; PRESENT-PICTURE / PRESENT-SHOW.

(in-package :present)

(defun present-raster-open (w h)
  (declare (type u32 w h) (ignore w h))
  -1)

(defun present-raster-draw (g)
  (declare (type gfx g) (ignore g))
  0)

(defun present-raster-upload-begin (w h)
  (declare (type u32 w h) (ignore w h))
  0)

(defun present-raster-upload (x y w h at)
  (declare (type u32 x y w h at) (ignore x y w h at))
  nil)

(defun present-raster-show (x y w h wide)
  (declare (type u32 x y w h wide) (ignore x y w h wide))
  1)

(defun present-raster-read (x y w h)
  (declare (type u32 x y w h) (ignore x y w h))
  -1)

(defun present-raster-put16 (at v)
  (declare (type u32 at v) (ignore at v))
  nil)

(defun present-raster-get (at bytes)
  (declare (type u32 at bytes) (ignore at bytes))
  0)

(defun present-raster-want-x () 0)
(defun present-raster-want-y () 0)
(defun present-raster-want-w () 0)
(defun present-raster-want-h () 0)
