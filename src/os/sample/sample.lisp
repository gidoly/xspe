;;;; sample.lisp - instructional OS/HLE layer: abstract audio/gfx/input + ISA-parametric hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Follows the src/os/README.md contract:
;;;;   - Parametrised over guest ISA via overridable NOTINLINE hooks (boards in
;;;;     src/sys/<machine>/ redefine SAMPLE-OS-READ-ARG / SAMPLE-OS-WRITE-RET).
;;;;   - Uses core's abstract audio (AUD-RS, AUD-SAT16), core's abstract graphics
;;;;     (MAKE-GFX, GFX-CLEAR, GFX-FLIP), and lib's abstract HID (HOST-HID-SAMPLE).
;;;;   - Contains NO machine.cmake and NO host-backend APIs (no isa.vk, isa.dx12, hostisa.*).

(in-package :os.sample)

(defparameter *sample-os-stop* 0)
(defparameter *sample-os-frames* 0)
(defparameter *sample-os-gfx* (make-gfx))
(defparameter *sample-os-aud-rs* (make-aud-rs))

(defconstant +sys-exit+ 1)
(defconstant +sys-present+ 2)
(defconstant +sys-read-pad+ 3)

;; Board-overridable ABI hooks: a machine in src/sys/ defines these over its guest CPU registers.
(declaim (notinline sample-os-read-arg sample-os-write-ret))

(defun sample-os-read-arg (index)
  (declare (type u32 index) (ignore index))
  0)

(defun sample-os-write-ret (value)
  (declare (type u64 value) (ignore value))
  nil)

(defun sample-os-reset ()
  (setq *sample-os-stop* 0
        *sample-os-frames* 0
        *sample-os-gfx* (make-gfx))
  (aud-rs-set *sample-os-aud-rs* 48000 48000 (aud-code aud-interp linear))
  nil)

(defun sample-os-audio-submit (left right)
  "Push one stereo sample through core's abstract audio resampler to AUDIO-PUT."
  (declare (type s32 left right))
  (let ((l (aud-sat16 left))
        (r (aud-sat16 right)))
    (aud-rs-feed (*sample-os-aud-rs* l r ol or)
      (audio-put ol or)))
  nil)

(defun sample-os-gfx-present (fb-addr width height pitch)
  "Post a frame into core's abstract graphics state (presenter handles every GPU host)."
  (declare (type u64 fb-addr) (type u32 width height pitch))
  (gfx-clear *sample-os-gfx* 1 0 0.0 0.0 0.0 1.0 1.0 0 0 0 width height)
  (gfx-flip *sample-os-gfx* 0 fb-addr width height pitch 0)
  (setq *sample-os-frames* (+ *sample-os-frames* 1))
  nil)

(defun sample-os-hid-read (slot)
  "Sample abstract HID input state (lib:hid) without referencing host input APIs."
  (declare (type u32 slot))
  (host-hid-sample slot))

(defun sample-os-service-call (service-id arg)
  "Example HLE service hook invoked by guest OS traps."
  (declare (type u32 service-id) (type u64 arg))
  (case service-id
    (1 (sample-os-hid-read (wrap 32 arg)))
    (otherwise 0)))

(defun sample-os-syscall (num)
  "ISA-parametric syscall dispatcher reading arguments and writing results via board hooks."
  (declare (type u32 num))
  (case num
    (#.+sys-exit+
     (setq *sample-os-stop* 1)
     (sample-os-write-ret 0))
    (#.+sys-present+
     (sample-os-gfx-present (sample-os-read-arg 0)
                            (wrap 32 (sample-os-read-arg 1))
                            (wrap 32 (sample-os-read-arg 2))
                            (wrap 32 (sample-os-read-arg 3)))
     (sample-os-write-ret 0))
    (#.+sys-read-pad+
     (sample-os-write-ret (sample-os-hid-read (wrap 32 (sample-os-read-arg 0)))))
    (otherwise
     (sample-os-write-ret (sample-os-service-call num (sample-os-read-arg 0)))))
  nil)
