;;;; macro-mme.lisp - the 3D engine's macro unit on the GM20B (model :macro :mme): a call on src/isa/nvmme (model mme).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/maxwell/engines.c (macro_call) and
;;;; mme.c (mme_bind, mme_out, mme_reg, mme_run) ([SCARLETNX]), which are
;;;; ported from Eden (src/video_core/macro.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2020 yuzu Emulator Project
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; The Switch's macro unit (src/isa/nvmme, model mme) runs a call of the 3D engine
;;;; (m3d.lisp collects its parameters):
;;;;
;;;;   * its code is the channel's code RAM (regs.lisp, LOAD_MME_INSTRUCTION_
;;;;     RAM), from the start that LOAD_MME_START_ADDRESS_RAM gave the macro
;;;;   * the first parameter is in register 1 at the start; each parameter
;;;;     after it comes in order, and one past the last reads 0
;;;;   * a send goes to this engine as a method call (a send to 0xE00 or
;;;;     above only sets that register, as Ryujinx's interpreter does: no
;;;;     call starts inside a call); a read reads this engine's register
;;;;
;;;; The package names isa.nvmme's symbols in full: the GA10F loads
;;;; model mme2 and not model mme.

(in-package :dev.gpu.nvgpu)

(declaim (type isa.nvmme:mme *mx-mme*) (type (unsigned-byte 32) *mx-mme-ch* *mx-mme-next* *mx-mme-n*))
(defparameter *mx-mme* (isa.nvmme:make-mme)) ; the unit: one call runs at a time
(defparameter *mx-mme-ch* 0)            ; the channel of the call that runs
(defparameter *mx-mme-next* 0)          ; its next parameter
(defparameter *mx-mme-n* 0)             ; its parameters

(defun isa.nvmme:mme-fetch (pc)
  (declare (type (unsigned-byte 32) pc))
  (mx-mme-code *mx-mme-ch* pc))

(defun isa.nvmme:mme-param ()
  (if (< *mx-mme-next* *mx-mme-n*)
      (prog1 (mx-mme-param *mx-mme-ch* *mx-mme-next*) (setq *mx-mme-next* (+ *mx-mme-next* 1)))
      0))

(defun isa.nvmme:mme-send (method value)
  (declare (type (unsigned-byte 32) method value))
  (let ((m (logand method #xFFF)))
    (declare (type (unsigned-byte 32) m))
    (if (>= m (mxr :3d call-mme-macro))
        (setf (mx-r3d *mx-mme-ch* m) value)
        (mx-3d-method *mx-mme-ch* m value 1)))
  nil)

(defun isa.nvmme:mme-read (method)
  (declare (type (unsigned-byte 32) method))
  (mx-r3d *mx-mme-ch* (logand method #xFFF)))

(defun mx-macro-run (ch index n)
  "macro INDEX of channel CH over its N parameters"
  (declare (type (unsigned-byte 32) ch index n))
  (setq *mx-mme-ch* ch *mx-mme-next* 1 *mx-mme-n* n *mx-macros* (+ *mx-macros* 1))
  (isa.nvmme:mme-start *mx-mme* (mx-mme-start ch index) (if (> n 0) (mx-mme-param ch 0) 0))
  (isa.nvmme:mme-run *mx-mme*)
  nil)

(defun mx-macro-code-invalidate (ch pc)
  "drop any cached decode for channel CH's macro word PC after an upload"
  (declare (type (unsigned-byte 32) ch pc) (ignorable ch))
  (isa.nvmme:mme-dc-invalidate-slot *mx-mme* pc)
  nil)

(defun mx-macro-channel-reset (ch)
  "drop cached macro decodes when channel CH resets"
  (declare (type (unsigned-byte 32) ch) (ignorable ch))
  (isa.nvmme:mme-dc-invalidate *mx-mme*)
  nil)

(defun mx-macro-counts-reset ()
  "the unit's counts as at power on"
  (setq isa.nvmme:*mme-illegal* 0 isa.nvmme:*mme-alu-zero* 0 isa.nvmme:*mme-cut* 0)
  (setf (isa.nvmme:mme-dc-misses *mx-mme*) 0)
  nil)
