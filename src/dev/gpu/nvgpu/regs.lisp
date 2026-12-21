;;;; regs.lisp - the engines' register files and their state, for each channel, with sizes fixed at build time.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/gpu.h (GpuChannel's r3d, r3d_shadow,
;;;; rcomp, r2d, rdma, ri2m, mme_code, mme_start, mme_params, i2m;
;;;; [SCARLETNX]), whose sizes are Eden's register counts
;;;; (src/video_core/engines/*.h; GPL-2.0-or-later):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project
;;;;
;;;; Each class bound to a subchannel has its registers; a method call
;;;; stores its value in the register with the method's number (a method
;;;; index: the byte offset of NVIDIA's class headers divided by 4), then
;;;; the methods that act do what they do (m3d.lisp, compute.lisp,
;;;; upload.lisp, dma.lisp). As in ScarletNX, each channel has
;;;; its own copy of each engine's registers: the hardware keeps one engine
;;;; and saves a channel's registers in its context when it switches, which
;;;; is the same to the channel.
;;;;
;;;; The layout is fixed at build time: +CHANNELS+ channels, each with
;;;;
;;;;   * the 3D engine's 0x1000 registers (a header's 12-bit method reaches
;;;;     each; 0xE00 up are the macros' call methods), and the shadow RAM of
;;;;     its first 0xE00
;;;;   * compute's 0x1000, the 2D engine's 0x400, the copy engine's 0x200,
;;;;     the inline-to-memory class's 0x80: ScarletNX's counts. A method past
;;;;     its class's registers is counted (*MX-PAST*, said once) and dropped,
;;;;     as ScarletNX drops it
;;;;   * the macro code: 0x2000 words, and 0x80 start addresses (ScarletNX's
;;;;     mme_code and mme_start; the upload pointers wrap in them)
;;;;   * a macro call's parameters: 0x1FFF words at most, because a call
;;;;     takes the words of one command header, whose count field has 13
;;;;     bits (host.lisp): ScarletNX keeps room for 0x10000
;;;;   * an inline-to-memory launch's destination and its bytes still owed
;;;;     (upload.lisp)
;;;;
;;;; Nothing is made at run time.

(in-package :dev.gpu.nvgpu)

(defconstant +m3d-regs+ #x1000)
(defconstant +m3d-shadow-regs+ #xE00)   ; Eden's Maxwell3D::Regs::NUM_REGS: the macros' methods are above
(defconstant +compute-regs+ #x1000)
(defconstant +twod-regs+ #x400)
(defconstant +dma-regs+ #x200)
(defconstant +i2m-regs+ #x80)
(defconstant +mme-code-words+ (mx-model-case (:ga10f #x4000) (t #x2000)))
(defconstant +mme-code-mask+ (- +mme-code-words+ 1))
(defconstant +mme-starts+ (mx-model-case (:ga10f #x100) (t #x80)))
(defconstant +mme-starts-mask+ (- +mme-starts+ 1))
(defconstant +mme-params+ #x1FFF)       ; a command header's count: 13 bits
(defconstant +mme-params-room+ #x2000)  ; the stride of a channel's parameters

(declaim (type (simple-array (unsigned-byte 32) (524288)) *mx-r3d* *mx-rcomp*)
         (type (simple-array (unsigned-byte 32) (458752)) *mx-r3d-shadow*)
         (type (simple-array (unsigned-byte 32) (131072)) *mx-r2d*)
         (type (simple-array (unsigned-byte 32) (65536)) *mx-rdma*)
         (type (simple-array (unsigned-byte 32) (16384)) *mx-ri2m*)
         (type (simple-array (unsigned-byte 32) (1048576)) *mx-mme-params*)
         (type (simple-array (unsigned-byte 32) (128)) *mx-mme-upload* *mx-mme-start-ptr* *mx-mme-np*
               *mx-mme-index* *mx-mme-group* *mx-i2m-len* *mx-i2m-pitch* *mx-i2m-size* *mx-i2m-off*
               *mx-i2m-x* *mx-i2m-y* *mx-i2m-layer* *mx-i2m-width* *mx-i2m-height* *mx-i2m-blk*
               *mx-i2m-sem-val*)
         (type (simple-array (unsigned-byte 64) (128)) *mx-i2m-addr* *mx-i2m-wlo* *mx-i2m-whi* *mx-i2m-sem-addr*)
         (type (simple-array (unsigned-byte 8) (128)) *mx-shadow-mode* *mx-mme-collecting* *mx-mme-comp*
               *mx-i2m-linear* *mx-i2m-wact* *mx-i2m-sem-act* *mx-i2m-sem-one*)
         (type (unsigned-byte 32) *mx-i2m-pending*))
(mx-model-case
 (:ga10f
  (declaim (type (simple-array (unsigned-byte 32) (2097152)) *mx-mme-code*)
           (type (simple-array (unsigned-byte 32) (32768)) *mx-mme-start*))
  (defparameter *mx-mme-code* (make-array 2097152 :element-type '(unsigned-byte 32) :initial-element 0))
  (defparameter *mx-mme-start* (make-array 32768 :element-type '(unsigned-byte 32) :initial-element 0)))
 (t
  (declaim (type (simple-array (unsigned-byte 32) (1048576)) *mx-mme-code*)
           (type (simple-array (unsigned-byte 32) (16384)) *mx-mme-start*))
  (defparameter *mx-mme-code* (make-array 1048576 :element-type '(unsigned-byte 32) :initial-element 0))
  (defparameter *mx-mme-start* (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0))))
(defparameter *mx-r3d* (make-array 524288 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-r3d-shadow* (make-array 458752 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-rcomp* (make-array 524288 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-r2d* (make-array 131072 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-rdma* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-ri2m* (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-mme-params* (make-array 1048576 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-mme-upload* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-mme-start-ptr* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-mme-np* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-mme-index* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-mme-group* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-mme-collecting* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mx-mme-comp* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mx-shadow-mode* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mx-i2m-addr* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-i2m-len* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-i2m-pitch* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-i2m-size* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-i2m-off* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-i2m-linear* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
;; a block linear destination's origin (bytes across, rows down), slice, width (bytes), height and block (log2 of
;; its GOBs high in bits 3:0, deep in 7:4), latched at the launch
(defparameter *mx-i2m-x* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-i2m-y* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-i2m-layer* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-i2m-width* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-i2m-height* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-i2m-blk* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-i2m-wlo* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-i2m-whi* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-i2m-wact* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mx-i2m-sem-addr* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-i2m-sem-val* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-i2m-sem-act* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mx-i2m-sem-one* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mx-i2m-pending* 0)

;; a register of channel CH: (mx-r3d ch m) and its kin, places for SETF
(defmacro mx-r3d (ch m) `(aref *mx-r3d* (+ (* ,ch #x1000) ,m)))
(defmacro mx-r3d-shadow (ch m) `(aref *mx-r3d-shadow* (+ (* ,ch #xE00) ,m)))
(defmacro mx-rcomp (ch m) `(aref *mx-rcomp* (+ (* ,ch #x1000) ,m)))
(defmacro mx-r2d (ch m) `(aref *mx-r2d* (+ (* ,ch #x400) ,m)))
(defmacro mx-rdma (ch m) `(aref *mx-rdma* (+ (* ,ch #x200) ,m)))
(defmacro mx-ri2m (ch m) `(aref *mx-ri2m* (+ (* ,ch #x80) ,m)))
(defmacro mx-mme-group (ch)
  `(let ((g (aref *mx-mme-group* ,ch)))
     (declare (type (unsigned-byte 32) g))
     (if (= g 0) ,ch (- g 1))))
(defmacro mx-mme-code (ch pc) `(aref *mx-mme-code* (+ (* (mx-mme-group ,ch) +mme-code-words+) (logand ,pc +mme-code-mask+))))
(defmacro mx-mme-start (ch i)
  `(aref *mx-mme-start* (+ (* (mx-mme-group ,ch) +mme-starts+) (logand ,i +mme-starts-mask+))))
(defmacro mx-mme-param (ch i) `(aref *mx-mme-params* (+ (* ,ch #x2000) ,i)))

(defun maxwell-channel-share (ch owner)
  "channel CH shares the MME code and start-address tables of channel OWNER (channels of one TSG)"
  (declare (type (unsigned-byte 32) ch owner))
  (when (and (< ch +channels+) (< owner +channels+))
    (setf (aref *mx-mme-group* ch) (+ (mx-mme-group owner) 1)))
  nil)

(defun mx-engines-reset (ch)
  "channel CH's engines as at power on: every register 0, no macro, no launch"
  (declare (type (unsigned-byte 32) ch))
  (let ((grp (mx-mme-group ch))
        (shared nil))
    (declare (type (unsigned-byte 32) grp))
    (dotimes (other +channels+)
      (when (and (/= other ch) (= (aref *sp-used* other) 1) (= (mx-mme-group other) grp))
        (setq shared t)))
    (unless shared
      (dotimes (i +mme-code-words+) (setf (mx-mme-code ch i) 0))
      (dotimes (i +mme-starts+) (setf (mx-mme-start ch i) 0)))
    (setf (aref *mx-mme-group* ch) 0))
  (dotimes (m +m3d-regs+) (setf (mx-r3d ch m) 0 (mx-rcomp ch m) 0))
  (dotimes (m +m3d-shadow-regs+) (setf (mx-r3d-shadow ch m) 0))
  (dotimes (m +twod-regs+) (setf (mx-r2d ch m) 0))
  (dotimes (m +dma-regs+) (setf (mx-rdma ch m) 0))
  (dotimes (m +i2m-regs+) (setf (mx-ri2m ch m) 0))
  (when (/= (aref *mx-i2m-wact* ch) 0)
    (setf (aref *mx-i2m-wact* ch) 0)
    (when (> *mx-i2m-pending* 0)
      (setq *mx-i2m-pending* (- *mx-i2m-pending* 1))))
  (setf (aref *mx-mme-upload* ch) 0 (aref *mx-mme-start-ptr* ch) 0 (aref *mx-mme-np* ch) 0
        (aref *mx-mme-index* ch) 0 (aref *mx-mme-collecting* ch) 0 (aref *mx-mme-comp* ch) 0
        (aref *mx-shadow-mode* ch) 0
        (aref *mx-i2m-addr* ch) 0 (aref *mx-i2m-len* ch) 0 (aref *mx-i2m-pitch* ch) 0 (aref *mx-i2m-size* ch) 0
        (aref *mx-i2m-off* ch) 0 (aref *mx-i2m-linear* ch) 0 (aref *mx-i2m-x* ch) 0 (aref *mx-i2m-y* ch) 0
        (aref *mx-i2m-layer* ch) 0 (aref *mx-i2m-width* ch) 0 (aref *mx-i2m-height* ch) 0 (aref *mx-i2m-blk* ch) 0
        (aref *mx-i2m-wlo* ch) 0 (aref *mx-i2m-whi* ch) 0
        (aref *mx-i2m-sem-addr* ch) 0 (aref *mx-i2m-sem-val* ch) 0
        (aref *mx-i2m-sem-act* ch) 0 (aref *mx-i2m-sem-one* ch) 0)
  nil)
