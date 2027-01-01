;;;; gpuwb_present_stub.lisp - minimal present:* cache/WPG stubs for standalone gpuwb.lisp tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defconstant +present-wpg-dirty-runs-cap+ 64)
(defmacro +present-wseen-intrajob+ () #x8000000000000000)
(defmacro present-wseen-intrajob-p (tok)
  `(/= (logand ,tok (+present-wseen-intrajob+)) 0))

(defun present-wpg-tracked-p ()
  "Standalone test stub: WPG tracking inactive."
  0)

(defun present-wpg-mark-all ()
  "Standalone test stub: no-op."
  nil)

(defun present-wpg-set-hw (on)
  "Standalone test stub: no-op."
  (declare (type (unsigned-byte 32) on) (ignore on))
  nil)

(defun present-pbufcache-open (entries least)
  "Standalone test stub: no-op."
  (declare (type (unsigned-byte 32) entries least) (ignore entries least))
  0)

(defun present-pbufcache-reset ()
  "Standalone test stub: no-op."
  nil)

(defun present-stage-invalidate ()
  "Standalone test stub: no-op."
  nil)

(defun present-stage-invalidate-range (address bytes)
  "Standalone test stub: no-op."
  (declare (type (unsigned-byte 64) address bytes) (ignore address bytes))
  nil)

(defun present-cbuf-invalidate ()
  "Standalone test stub: no-op."
  nil)

(defun present-cbuf-invalidate-range (address bytes)
  "Standalone test stub: no-op."
  (declare (type (unsigned-byte 64) address bytes) (ignore address bytes))
  nil)

(defun present-query-room ()
  "Standalone test stub: query pool always has room."
  1)

(defun present-query-clear ()
  "Standalone test stub: no-op."
  nil)

(defun present-query-count ()
  "Standalone test stub: zero passing samples."
  0)

(defun present-query-mark ()
  "Standalone test stub: no mark allocated."
  0)

(defun present-query-mark-read (id)
  "Standalone test stub: zero passing samples."
  (declare (type (unsigned-byte 32) id) (ignore id))
  0)

(defun present-query-marks-reset ()
  "Standalone test stub: no-op."
  nil)

(defun present-flush (p)
  "Standalone test stub: no-op."
  (declare (ignore p))
  nil)

(defun present-flush-flip-upload (p)
  "Standalone test stub: no-op."
  (declare (ignore p))
  nil)

(defun present-gpu-wait ()
  "Standalone test stub: no-op."
  nil)

(defun present-frame (p)
  "Standalone test stub: no-op."
  (declare (ignore p))
  nil)

(defmacro +gfx-win-wb-cap+ () 32)
(declaim (type (simple-array (unsigned-byte 64) (32)) *stub-gfx-win-wb-addr*)
         (type (simple-array (unsigned-byte 32) (32)) *stub-gfx-win-wb-size*)
         (type (unsigned-byte 32) *stub-gfx-win-wb-count*))
(defparameter *stub-gfx-win-wb-addr* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *stub-gfx-win-wb-size* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *stub-gfx-win-wb-count* 0)

(defun gfx-win-wb-count ()
  "Standalone test stub: number of pending compute writeback windows."
  *stub-gfx-win-wb-count*)

(defun gfx-win-wb-addr (i)
  "Standalone test stub: GPU VA of pending compute writeback window I."
  (declare (type (unsigned-byte 32) i))
  (aref *stub-gfx-win-wb-addr* i))

(defun gfx-win-wb-size (i)
  "Standalone test stub: byte size of pending compute writeback window I."
  (declare (type (unsigned-byte 32) i))
  (aref *stub-gfx-win-wb-size* i))

(defun present-ensure-color-target (p address width height guest-fmt layout pitch tile-mode span)
  "Standalone test stub: no on-demand colour target."
  (declare (ignore p address width height guest-fmt layout pitch tile-mode span))
  0)

(defun present-ensure-depth-target (p address width height guest-fmt layout pitch tile-mode span)
  "Standalone test stub: no on-demand depth target."
  (declare (ignore p address width height guest-fmt layout pitch tile-mode span))
  0)

(defun present-vic-multi-reset ()
  "Standalone test stub: no-op."
  nil)

(defun present-vic-multi-has-bl-src-p ()
  "Standalone test stub: no staged BL sources."
  0)

(defun present-vic-multi-add-slot (dx0 dy0 dw dh sx0 sy0 sw sh y-ea y-lim uv-ea uv-lim
                                   y-pitch uv-pitch src-bh vu mat-en msh blend alpha10 clo chi
                                   m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23)
  "Standalone test stub: no-op."
  (declare (ignore dx0 dy0 dw dh sx0 sy0 sw sh y-ea y-lim uv-ea uv-lim
                   y-pitch uv-pitch src-bh vu mat-en msh blend alpha10 clo chi
                   m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23))
  0)

(defun present-gpu-vic-multi (p tx0 ty0 tx1 ty1 dst-y-ea dst-y-lim dst-uv-ea dst-uv-lim
                              dst-y-pitch dst-uv-pitch dst-bh flags bg0 bg1 bg2 bg3 preserve-dst)
  "Standalone test stub: fall back to CPU."
  (declare (ignore p tx0 ty0 tx1 ty1 dst-y-ea dst-y-lim dst-uv-ea dst-uv-lim
                   dst-y-pitch dst-uv-pitch dst-bh flags bg0 bg1 bg2 bg3 preserve-dst))
  0)

(defun present-nvdec-publish (p luma-ea luma-lim chroma-ea chroma-lim y-pitch uv-pitch bh ch)
  "Standalone test stub: no-op."
  (declare (ignore p luma-ea luma-lim chroma-ea chroma-lim y-pitch uv-pitch bh ch))
  0)

(defun present-nvdec-invalidate-va (va bytes)
  "Standalone test stub: no-op."
  (declare (ignore va bytes))
  0)

(defun present-nvdec-invalidate-ch (ch)
  "Standalone test stub: no-op."
  (declare (ignore ch))
  nil)

(defun present-stage-cwb-image (p gva scode bpp w h pitch goff)
  "Standalone test stub: no CWB staging image."
  (declare (ignore p gva scode bpp w h pitch goff))
  0)

(defun present-free-cwb-image (p img)
  "Standalone test stub: no-op."
  (declare (ignore p img))
  nil)
