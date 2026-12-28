;;;; bank.lisp - the driver's constant banks 0 and 2 of each shader stage, which the binds of cmdbind.lisp write.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_draw.c, src/nx/gpu/draw_state.h and docs/layers/gpu/nvn.md
;;;; ([SCARLETNX]).
;;;;
;;;; NVN's driver keeps two constant banks of its own for each stage. A
;;;; program reads them as constant buffers 0 and 2:
;;;;
;;;;   bank 0 (0x870 bytes): the storage buffers' descriptors {address, size}
;;;;     of 16 bytes, from 0x110 + 0x100 * the stage's place (vertex 0x110,
;;;;     tessellation control 0x210, tessellation evaluation 0x310, geometry
;;;;     0x410, fragment 0x510; compute 0x310), the point size at 0x610, and
;;;;     the vertex stage's base vertex and base instance at 0x640 and 0x644
;;;;   bank 2 (0xA00 bytes): the words 0 to 7, then the handles of 8 bytes:
;;;;     combined textures from 0x20, images from 0x120, separate textures
;;;;     from 0x168, separate samplers from 0x568
;;;;
;;;; The banks are at fixed GPU addresses past the end of the scratch ring
;;;; (+nvn-scratch-ring+), one pair for each NVNshaderStage (0 to 5). A queue
;;;; binds the banks of the five graphics stages to their constant buffers 0
;;;; and 2, and names constant buffer 2 for the bound textures' handles
;;;; (SET_BINDLESS_TEXTURE), as it starts. A bind writes its words into a bank
;;;; with SET_CONSTANT_BUFFER_SELECTOR and LOAD_CONSTANT_BUFFER, in order with
;;;; the draws, where NVN's driver calls a macro that does the same (macro 7).

(in-package :sys.nx.nvn)

(defconstant +bank0-bytes+ #x870)
(defconstant +bank2-bytes+ #xA00)
(defconstant +bank0-select+ #x900)          ; the selector's size: bank 0's bytes rounded up to 256
(defconstant +bank-stride+ #x1300)          ; a stage's two banks: bank 0, then bank 2 at +#x900
(defconstant +bank-point-size+ #x610)
(defconstant +bank-base-vertex+ #x640)
(defconstant +bank-base-instance+ #x644)
(defconstant +bank2-tex+ #x20)
(defconstant +bank2-img+ #x120)
(defconstant +bank2-septex+ #x168)
(defconstant +bank2-samp+ #x568)
(defconstant +bank-point-max+ #x44FFFE00)   ; 2047.9375, Maxwell's largest point size, as NVN's driver writes it

(defun nvn-bank-gpu (stage bank)
  "the GPU address of constant bank BANK (0 or 2) of NVNshaderStage STAGE (0 to 5)"
  (declare (type (unsigned-byte 32) stage bank))
  (+ +nvn-scratch-gpu+ +nvn-scratch-ring+ (* stage +bank-stride+) (if (= bank 0) 0 +bank0-select+)))

(defun nvn-bank-bytes (bank)
  (declare (type (unsigned-byte 32) bank))
  (if (= bank 0) +bank0-bytes+ +bank2-bytes+))

(defun nvn-bank-ssbo (stage)
  "the byte offset in bank 0 of STAGE's table of storage buffer descriptors"
  (declare (type (unsigned-byte 32) stage))
  (case stage (0 #x110) (3 #x210) (4 #x310) (2 #x410) (1 #x510) (otherwise #x310)))

(defun nvn-emit-bank-select (cb stage bank offset)
  "select bank BANK of STAGE for the LOAD_CONSTANT_BUFFER words that follow, from byte OFFSET"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) stage bank offset))
  (let ((gva (nvn-bank-gpu stage bank)))
    (declare (type (unsigned-byte 64) gva))
    (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-constant-buffer-selector-a) 4)
    (nvn-emit-word cb (if (= bank 0) +bank0-select+ +bank2-bytes+))
    (nvn-emit-word cb (ldb (byte 8 32) gva))
    (nvn-emit-word cb (ldb (byte 32 0) gva))
    (nvn-emit-word cb offset))
  nil)

(defun nvn-banks-start ()
  "the banks' first contents, as NVN's driver starts them: bank 2 of each stage the words 0 to 7, bank 0 of each
   graphics stage the point size 2047.9375, the rest 0; once, at the first queue"
  (when (= *nvn-banks-started* 0)
    (nv-gpu-wait-idle)
    (when (= *nvn-banks-started* 0)
      (setq *nvn-banks-started* 1)
      (nvn-scratch-ensure)
      (dotimes (s 6)
        (let ((b0 (nvn-bank-gpu s 0))
              (b2 (nvn-bank-gpu s 2)))
          (declare (type (unsigned-byte 64) b0 b2))
          (dotimes (k (ash +bank0-select+ -2)) (mx-write32-cpu (+ b0 (* 4 k)) 0))
          (dotimes (k (ash +bank2-bytes+ -2)) (mx-write32-cpu (+ b2 (* 4 k)) (if (< k 8) k 0)))
          (when (< s 5) (mx-write32-cpu (+ b0 +bank-point-size+) +bank-point-max+))))))
  nil)

(defun nvn-banks-bind-words (gva i)
  "write at word I of GVA the methods that bind the graphics stages' banks to constant buffers 0 and 2, name
   constant buffer 2 for the handles, and initialize the default [0.0, 1.0] depth range of viewports 0..15
   (67 + 64 = 131 words total, within queue.lisp's 640-byte inline init buffer) -> the next word"
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) i))
  (nv-gpu-wait-idle)
  (let ((n i)
        (dmode (if (/= *nvn-device* 0) (nr32 (+ *nvn-device* +dev-depth-mode+)) +nvn-depth-minus-w+)))
    (declare (type (unsigned-byte 32) n dmode))
    (let ((sz (if (= dmode +nvn-depth-zero+) (f32-bits 1.0) (f32-bits 0.5)))
          (tz (if (= dmode +nvn-depth-zero+) 0 (f32-bits 0.5))))
      (declare (type (unsigned-byte 32) sz tz))
      (macrolet ((put (w) `(progn (mx-write32-cpu (+ gva (* 4 n)) ,w) (setq n (+ n 1)))))
        (dotimes (s 5)
          ;; the stage's BIND_GROUP_CONSTANT_BUFFER group, as state.lisp's nvn-mx-cb-group gives it
          (let ((grp (case s (0 0) (1 4) (2 3) (3 1) (otherwise 2))))
            (declare (type (unsigned-byte 32) grp))
            (dotimes (k 2)
              (let* ((bank (* 2 k))
                     (b (nvn-bank-gpu s bank)))
                (declare (type (unsigned-byte 32) bank) (type (unsigned-byte 64) b))
                (put (pb-header +pb-increasing+ +nvn-sub-3d+ (mxr :3d set-constant-buffer-selector-a) 3))
                (put (if (= bank 0) +bank0-select+ +bank2-bytes+))
                (put (ldb (byte 8 32) b))
                (put (ldb (byte 32 0) b))
                (put (pb-header +pb-inline+ +nvn-sub-3d+ (mxr :3d bind-group-constant-buffer grp)
                                (logior 1 (ash bank 4))))))))
        (put (pb-header +pb-inline+ +nvn-sub-3d+ (mxr :3d set-bindless-texture) 2))
        ;; NVN initializes all 16 viewports to depth range [0.0, 1.0] (ScarletNX nvn_draw.c), so SetViewport
        ;; without SetDepthRange keeps a non-collapsed Z transform; 16 viewports fit 67 + 64 = 131 words.
        (dotimes (j 16)
          (put (pb-header +pb-increasing+ +nvn-sub-3d+ (mxr :3d set-viewport-scale-z j) 1))
          (put sz)
          (put (pb-header +pb-increasing+ +nvn-sub-3d+ (mxr :3d set-viewport-offset-z j) 1))
          (put tz))))
    n))
