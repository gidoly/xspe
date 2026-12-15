;;;; sample.lisp - instructional video/display device: scanout MMIO + core:gfx flip.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Demonstrates how to model a display/CRTC/scanout controller under src/dev/video/:
;;;;   - Derive from DEV (:include dev) for scanout address/geometry/vblank MMIO.
;;;;   - Emit scanout flips into core's abstract GFX state (GFX-FLIP in src/core/gfx/gfx.lisp)
;;;;     and compose with DEV.VIDEO.FB (src/dev/video/fb) when scanning out RGBA pixels.
;;;;   - Keep zero host windowing/GPU APIs (no X11, SDL, Vulkan, DX12, Metal, hostisa.*).

(in-package :dev.video.sample)

(defconstant +reg-ctrl+ #x00)       ; bit 0: scanout enable, bit 1: vblank-irq-enable
(defconstant +reg-status+ #x04)     ; bit 0: vblank (W1C)
(defconstant +reg-fb-addr+ #x08)
(defconstant +reg-width+ #x0C)
(defconstant +reg-height+ #x10)
(defconstant +reg-pitch+ #x14)

(defstruct (sample-video (:include dev) (:conc-name svid-))
  (gfx (make-gfx) :type gfx)
  (frames 0 :type u64))

(defun sample-video-reset (v)
  (declare (type sample-video v))
  (dev-reset v)
  (setf (svid-gfx v) (make-gfx) (svid-frames v) 0)
  nil)

(defun sample-video-scanout (v)
  "Commit the configured scanout surface to core's abstract GFX state and latch vblank."
  (declare (type sample-video v))
  (when (logbitp 0 (dev-reg v +reg-ctrl+))
    (gfx-flip (svid-gfx v)
              0
              (dev-reg v +reg-fb-addr+)
              (dev-reg v +reg-width+)
              (dev-reg v +reg-height+)
              (dev-reg v +reg-pitch+)
              0)
    (setf (svid-frames v) (+ (svid-frames v) 1))
    (dev-set-bits v +reg-status+ 1)
    (when (logbitp 1 (dev-reg v +reg-ctrl+))
      (setf (dev-irq v) 1)))
  nil)

(defun sample-video-read (v off)
  (declare (type sample-video v) (type u32 off))
  (dev-read v off))

(defun sample-video-write (v off val mask)
  (declare (type sample-video v) (type u32 off val mask))
  (case (logand off #xFFC)
    (#.+reg-status+
     (dev-w1c v +reg-status+ val mask)
     (when (= (logand (dev-reg v +reg-status+) 1) 0)
       (setf (dev-irq v) 0)))
    (otherwise
     (dev-store v off val mask)))
  nil)
