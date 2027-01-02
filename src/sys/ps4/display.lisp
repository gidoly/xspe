;;;; display.lisp - the PS4's display: how a scan-out buffer is laid out and shown.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The scan-out buffers, the flip queue, vblanks and labels are the Orbis
;;;; display's (src/os/orbis/display.lisp); this file is the PS4's
;;;; DISPLAY-SHOW, which that file calls at a flip. What VideoOut's HLE
;;;; (src/os/orbis/hle/videoout.lisp) asks for, an lle build's kernel driver
;;;; would: this file does not depend on the HLE.
;;;;
;;;; A buffer's tiling is 0, the GPU's Display2DThin (tile mode 10), or 1,
;;;; linear. A flip shows it through the presenter: a buffer the GPU
;;;; rendered on the device is shown from its image (src/isel/pm4vk.lisp);
;;;; otherwise its pixels are read from guest memory, detiled (isa.pm4's
;;;; tile-offset) and shown as a picture (src/present/picture.lisp).
;;;;
;;;; Write-back (switch ps4-write-back, cmake -DXSPE_PS4_WRITE_BACK=ON; off by default:
;;;; it waits for the device at every flip): a flipped buffer the GPU drew is
;;;; copied from its image back into guest memory, laid out as the buffer is
;;;; (Display2DThin re-tiled by tile-offset, or linear), so the CPU reads what
;;;; was drawn. The image's texels are the colour buffer's bytes (the
;;;; target's Vulkan format follows CB_COLOR_INFO's FORMAT and COMP_SWAP:
;;;; src/isa/pm4/derive.lisp), written as they are.
;;;;
;;;; Pixel formats as shadPS4's src/core/libraries/videoout/buffer.h names
;;;; them [SHADPS4].

(in-package :sys.ps4)

(defconstant +pf-a8r8g8b8-srgb+ #x80000000)
(defconstant +pf-a8b8g8r8-srgb+ #x80002200)
(defconstant +pf-a2r10g10b10+ #x88060000)
(defconstant +pf-a2r10g10b10-srgb+ #x88000000)
(defconstant +pf-a2r10g10b10-pq+ #x88740000)
(defconstant +pf-a16r16g16b16-float+ #xC1060000)
(defconstant +display-tile-mode+ 10)       ; Display2DThin

(defun display-rgba (format w)
  "a pixel word of FORMAT as R G B A bytes, R lowest"
  (declare (type u32 format w))
  (cond ((= format +pf-a8b8g8r8-srgb+) w)
        ((or (= format +pf-a2r10g10b10+) (= format +pf-a2r10g10b10-srgb+) (= format +pf-a2r10g10b10-pq+))
         (logior (ldb (byte 8 22) w) (ash (ldb (byte 8 12) w) 8) (ash (ldb (byte 8 2) w) 16)
                 (ash (* 85 (ldb (byte 2 30) w)) 24)))
        (t (logior (ldb (byte 8 16) w) (logand w #xFF00FF00) (ash (ldb (byte 8 0) w) 16)))))  ; A8R8G8B8

(defun half-unorm8 (h)
  "an IEEE half in [0, 1] as a byte"
  (declare (type u32 h))
  (let ((f (bits16-f32 h)))
    (cond ((not (> f 0.0)) 0) ((>= f 1.0) 255) (t (floor (+ (* f 255.0) 0.5))))))

(defun display-bits (i)
  "buffer I's bits a pixel"
  (declare (type u32 i))
  (if (= (aref *dsp-format* i) +pf-a16r16g16b16-float+) 64 32))

(defun display-pitch (i)
  "buffer I's pixels a row in memory (tiled: aligned as tile mode 10 needs)"
  (declare (type u32 i))
  (let ((p (max (aref *dsp-pitch* i) (aref *dsp-width* i))))
    (declare (type u32 p))
    (if (= (aref *dsp-tiling* i) 0)
        (let ((a (tile-pitch-align +display-tile-mode+ (display-bits i)))) (* a (ceiling p a)))
        p)))

(defun display-rows (i)
  "buffer I's rows in memory (tiled: aligned as tile mode 10 needs)"
  (declare (type u32 i))
  (let ((h (aref *dsp-height* i)))
    (declare (type u32 h))
    (if (= (aref *dsp-tiling* i) 0)
        (let ((a (tile-height-align +display-tile-mode+ (display-bits i)))) (* a (ceiling h a)))
        h)))

(defun display-pixel-at (i x y pitch rows bits)
  "the guest address of buffer I's pixel (X, Y)"
  (declare (type u32 i x y pitch rows bits))
  (wrap 32 (+ (aref *dsp-address* i)
              (if (= (aref *dsp-tiling* i) 0)
                  (tile-offset +display-tile-mode+ bits x y pitch rows)
                  (* (floor bits 8) (+ x (* y pitch)))))))

(defmacro define-ps4-display-backend ()
  "Define DISPLAY-WRITE-BACK and DISPLAY-SHOW-GPU for the active presenter's neutral target API."
  (let ((vk-img (find-symbol "PRESENT-COLOR-TARGET-IMAGE" :present))
        (vk-read (find-symbol "PRESENT-READ-TARGET-AT" :present))
        (vk-flush (find-symbol "PRESENT-FLUSH" :present))
        (vk-wait (find-symbol "HOST-VKP-WAIT" :present))
        (vk-get (find-symbol "HOST-VKP-GET" :present))
        (dx-show (find-symbol "PRESENT-DX12GFX-SHOW" :present))
        (dx-rt (find-symbol "RTCACHE-AT" :present))
        (mtl-show (find-symbol "PRESENT-SHOW-TARGET" :present))
        (mtl-cnt (find-symbol "PR-TARGET-COUNT" :present))
        (mtl-addr (find-symbol "PR-TARGET-ADDRESS" :present))
        (mtl-img (find-symbol "PR-TARGET-IMAGE" :present))
        (mtl-fmt (find-symbol "PR-TARGET-FORMAT" :present))
        (mtl-dp (find-symbol "PRESENT-SURFACE-DEPTH-P" :present))
        (sw-flip (find-symbol "PRESENT-SW-FLIP" :present))
        (fend (find-symbol "PRESENT-FRAME-END" :present)))
    `(progn
       (defun display-write-back (i)
         "buffer I's image (the GPU drew it) into guest memory, laid out as the buffer is -> 1, or 0 when it
          has none. The frame recorded so far is submitted and waited for"
         (declare (type u32 i) (ignorable i))
         ,(if (and vk-read vk-flush vk-wait vk-get)
              `(progn
                 (when (>= i +display-buffers+) (return-from display-write-back 0))
                 (let* ((bits (display-bits i)) (pitch (display-pitch i)) (rows (display-rows i))
                        (w (aref *dsp-width* i)) (h (aref *dsp-height* i)) (bytes (floor bits 8)))
                   (declare (type u32 bits pitch rows w h bytes))
                   (when (= (,vk-read present:*present* (aref *dsp-address* i) w h bytes) 0)
                     (return-from display-write-back 0))
                   (,vk-flush present:*present*)
                   (,vk-wait)
                   (dotimes (y h)
                     (dotimes (x w)
                       (let ((at (display-pixel-at i x y pitch rows bits)) (o (* bytes (+ x (* y w)))))
                         (declare (type u32 at o))
                         (mem-write 32 at (,vk-get o 4) :le)
                         (when (= bytes 8)
                           (mem-write 32 (wrap 32 (+ at 4)) (,vk-get (+ o 4) 4) :le)))))
                   1))
              `0))
       (defun display-show-gpu (i base w h)
         "show buffer I from the presenter's GPU render-target cache if present -> 1, else 0"
         (declare (type u32 i base w h) (ignorable i base w h))
         ,(cond
            ((and vk-img fend)
             `(let ((image (,vk-img present:*present* base)))
                (if (= image 0)
                    0
                    (progn
                      (build-case (:ps4-write-back (display-write-back i)))
                      (,fend present:*present* image)
                      (setq *dsp-shown* (+ *dsp-shown* 1))
                      1))))
            ((and dx-show dx-rt fend)
             `(if (= base 0)
                  0
                  (let ((image (,dx-rt base)))
                    (declare (type u32 image))
                    (if (= image 0)
                        0
                        (progn
                          (,fend present:*present* image)
                          (setq *dsp-shown* (+ *dsp-shown* 1))
                          1)))))
            ((and mtl-show mtl-cnt mtl-addr mtl-img mtl-fmt mtl-dp fend)
             `(if (= base 0)
                  0
                  (let ((p present:*present*) (found 0))
                    (declare (type u32 found))
                    (dotimes (k (,mtl-cnt p))
                      (when (and (= (aref (,mtl-addr p) k) base)
                                 (/= (aref (,mtl-img p) k) 0)
                                 (= (,mtl-dp (aref (,mtl-fmt p) k)) 0))
                        (setq found (aref (,mtl-img p) k))
                        (return)))
                    (if (= found 0)
                        0
                        (progn
                          (,fend p found)
                          (setq *dsp-shown* (+ *dsp-shown* 1))
                          1)))))
            (sw-flip
             `(if (and (/= base 0) (= (,sw-flip base w h) 1))
                  (progn (setq *dsp-shown* (+ *dsp-shown* 1)) 1)
                  0))
            (t `0))))))

(define-ps4-display-backend)

(defun display-show (i)
  "show buffer I through the presenter -> 1, or 0 when nothing was shown"
  (declare (type u32 i))
  (when (>= i +display-buffers+) (present:present-show-black) (return-from display-show 0))
  (let ((bits (display-bits i)) (pitch (display-pitch i)) (height (display-rows i)))
    (let* ((w (aref *dsp-width* i)) (h (aref *dsp-height* i)) (base (aref *dsp-address* i))
           (format (wrap 32 (aref *dsp-format* i))) (wide (= format +pf-a16r16g16b16-float+)))
      (declare (type u32 w h base format bits pitch height))
      ;; a buffer the GPU drew: its image on the device (and with ps4-write-back in guest memory)
      (when (= (display-show-gpu i base w h) 1)
        (return-from display-show 1))
      (when (or (= base 0) (= (present:present-picture w h) 0))
        (return-from display-show 0))
      (dotimes (y h)
        (dotimes (x w)
          (let ((at (display-pixel-at i x y pitch height bits)))
            (present:present-picture-put
             (+ x (* y w))
             (if wide
                 (let ((q (mem-read 64 at :le)))
                   (logior (half-unorm8 (ldb (byte 16 0) q)) (ash (half-unorm8 (ldb (byte 16 16) q)) 8)
                           (ash (half-unorm8 (ldb (byte 16 32) q)) 16) #xFF000000))
                 (display-rgba format (mem-read 32 at :le)))))))
      (present:present-show)
      (setq *dsp-shown* (+ *dsp-shown* 1))
      1)))
