;; Layered and stencil-masked Maxwell clears through the presenter (src/dev/gpu/nvgpu/draw.lisp,
;; src/present/frame.lisp): 64 x 32 A8B8G8R8 (#xD5) + Z24S8 (#x14) targets with 4 layers.
;;
;;   1. Layer 0: clear colour to black, depth 1.0, stencil #xAA (unmasked); then clear stencil to
;;      #x55 with RESPECT_STENCIL_MASK and SET_STENCIL_MASK #x0F -> stencil becomes #xA5; then clear
;;      stencil to #x00 with SET_STENCIL_MASK 0 (skipped/no-op, #xA5 kept). Draw a green triangle
;;      over the target with stencil compare == #xA5 -> layer 0 pixel reads green (FF00FF00).
;;   2. Layer 2: full colour clear to blue, masked colour clear (R+A), partial-stencil clear (#x0F),
;;      and an out-of-bounds layer 5 clear (skipped cleanly). Layer 0 pixel stays green (FF00FF00).

(defpackage :present-mxclear-test
  (:use :cl :core :lib :dev.gpu.nvgpu :isa.nvsass)
  (:import-from :dev.gpu.nvgpu #:mx-method-index #:mx-sph-lo #:mx-color-texfmt #:*mx-undrawn*)
  (:export #:main))

(in-package :present-mxclear-test)

(defmacro mxi (name &rest idx) (apply #'mx-method-index :3d name idx))
(defun mxm (m v) (mx-3d-method 0 m v 1))

(defun count-line (label x)
  (declare (type (unsigned-byte 64) x))
  (host-write-string label) (host-write-string " ") (host-write-udec x) (host-newline))

(defun show (label x)
  (declare (type (unsigned-byte 32) x))
  (host-write-string label) (host-write-string " ") (host-write-hex x 8) (host-newline))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sph-bits (words kind field n &optional (w 1) (v 1))
    (let ((lo (mx-sph-lo kind field)))
      (dotimes (k n words)
        (let ((b (+ lo (* k w))))
          (setf (nth (ash b -5) words) (logior (nth (ash b -5) words) (ash v (logand b 31))))))))

  (defun mc-vtg-sph ()
    (let ((w (make-list 20 :initial-element 0)))
      (setf (nth 0 w) (logior 1 (ash 1 10)))
      (sph-bits w :vtg 'generic-imap-x 4)
      (sph-bits w :vtg 'omap-position-x 4)
      (sph-bits w :vtg 'generic-omap-x 4)
      w))

  (defun mc-ps-sph ()
    (let ((w (make-list 20 :initial-element 0)))
      (setf (nth 0 w) (logior 2 (ash 5 10)) (nth 18 w) #xF)
      (sph-bits w :ps 'generic-imap-x 4 2 1)
      w))

  (defun code-words (items)
    (loop for x across (isa.nvsass::sm53-program
                        (mapcar (lambda (it) (cons (intern (symbol-name (car it)) :isa.nvsass) (cdr it))) items))
          append (list (ldb (byte 32 0) x) (ldb (byte 32 32) x))))

  (defun mxclear-programs ()
    (list (cons #x000 (append (mc-vtg-sph)
                              (code-words '((ald :rd 0 :ra 255 :offset #x80 :size 3 :rc 255)
                                            (ast :rd 0 :ra 255 :offset #x70 :size 3 :rc 255)
                                            (mov32i :rd 4 :imm32 0)
                                            (mov32i :rd 5 :imm32 #x3F800000)
                                            (mov32i :rd 6 :imm32 0)
                                            (mov32i :rd 7 :imm32 #x3F800000)
                                            (ast :rd 4 :ra 255 :offset #x80 :size 3 :rc 255)
                                            (exit)))))
          (cons #x400 (append (mc-ps-sph)
                              (code-words '((ipa :rd 0 :ra 255 :attr #x80 :mode 0 :pred-d 7)
                                            (ipa :rd 1 :ra 255 :attr #x84 :mode 0 :pred-d 7)
                                            (ipa :rd 2 :ra 255 :attr #x88 :mode 0 :pred-d 7)
                                            (ipa :rd 3 :ra 255 :attr #x8C :mode 0 :pred-d 7)
                                            (exit))))))))

(defmacro mxclear-put-programs ()
  `(progn ,@(loop for (off . words) in (mxclear-programs)
                  append (loop for w in words for i from 0
                               collect `(wmem-write 32 ,(+ #x2000000000 off (* 4 i)) ,w)))))

(defun put-f32 (gpa v)
  (declare (type (unsigned-byte 64) gpa) (type single-float v))
  (wmem-write 32 gpa (f32-bits v)))

(defun setup ()
  (host-wmem-reserve 39)
  (maxwell-reset)
  (mx-3d-reset 0)
  (gmmu-map #x300000 #x2000000000 #x100000 0)
  (mxclear-put-programs)
  ;; full-screen triangle at #x340000
  (let ((b (+ #x2000000000 #x40000)))
    (put-f32 b -1.0) (put-f32 (+ b 4) -1.0) (put-f32 (+ b 8) 0.0) (put-f32 (+ b 12) 1.0)
    (put-f32 (+ b 16) 3.0) (put-f32 (+ b 20) -1.0) (put-f32 (+ b 24) 0.0) (put-f32 (+ b 28) 1.0)
    (put-f32 (+ b 32) -1.0) (put-f32 (+ b 36) 3.0) (put-f32 (+ b 40) 0.0) (put-f32 (+ b 44) 1.0))
  ;; bank 0 at #x350000: green (0.0, 1.0, 0.0, 1.0)
  (put-f32 (+ #x2000000000 #x50000) 0.0) (put-f32 (+ #x2000000000 #x50004) 1.0)
  (put-f32 (+ #x2000000000 #x50008) 0.0) (put-f32 (+ #x2000000000 #x5000C) 1.0)
  ;; 4-layer A8B8G8R8 (#xD5) + Z24S8 (#x14) targets
  (mxm (mxi set-ct-select) 1)
  (mxm #x200 0) (mxm #x201 #x100000) (mxm #x202 64) (mxm #x203 32)
  (mxm #x204 #xD5) (mxm #x205 0) (mxm #x206 4)
  (mxm #x3F8 0) (mxm #x3F9 #x200000) (mxm #x3FA #x14) (mxm #x3FB 0)
  (mxm #x48A 64) (mxm #x48B 32) (mxm #x48C 4) (mxm #x54E 1)
  (mxm #x3FD (ash 64 16)) (mxm #x3FE (ash 32 16))
  ;; programs, bank 0 (256 bytes at #x350000 -> group 0 slot 0), vertex stream, viewport, scissor
  (mxm (mxi set-program-region-a) 0) (mxm (mxi set-program-region-b) #x300000)
  (mxm (mxi set-pipeline-shader 0) 0) (mxm (mxi set-pipeline-program 0) 0)
  (mxm (mxi set-pipeline-shader 1) (logior 1 (ash 1 4))) (mxm (mxi set-pipeline-program 1) 0)
  (mxm (mxi set-pipeline-shader 5) (logior 1 (ash 5 4))) (mxm (mxi set-pipeline-program 5) #x400)
  (mxm (mxi set-constant-buffer-selector-a) #x100)
  (mxm (mxi set-constant-buffer-selector-b) 0) (mxm (mxi set-constant-buffer-selector-c) #x350000)
  (mxm (mxi bind-group-constant-buffer 0) 1)
  (mxm (mxi set-vertex-attribute-a 0) (logior (ash 1 21) (ash 7 27)))
  (mxm (mxi set-vertex-stream-a-format 0) (logior 16 (ash 1 12)))
  (mxm (mxi set-vertex-stream-a-location-a 0) 0) (mxm (mxi set-vertex-stream-a-location-b 0) #x340000)
  (mxm (mxi set-vertex-stream-limit-a-a 0) 0) (mxm (mxi set-vertex-stream-limit-a-b 0) #x34002F)
  (mxm (mxi set-viewport-scale-offset) 1)
  (mxm (mxi set-viewport-z-clip) (mxv :3d set-viewport-z-clip range zero-to-positive-w))
  (mxm (mxi set-viewport-scale-x 0) (f32-bits 32.0)) (mxm (mxi set-viewport-scale-y 0) (f32-bits 16.0))
  (mxm (mxi set-viewport-scale-z 0) (f32-bits 0.5))
  (mxm (mxi set-viewport-offset-x 0) (f32-bits 32.0)) (mxm (mxi set-viewport-offset-y 0) (f32-bits 16.0))
  (mxm (mxi set-viewport-offset-z 0) (f32-bits 0.5))
  (mxm (mxi set-viewport-clip-horizontal 0) (ash 64 16)) (mxm (mxi set-viewport-clip-vertical 0) (ash 32 16))
  (mxm (mxi set-scissor-enable 0) 1)
  (mxm (mxi set-scissor-horizontal 0) (ash 64 16)) (mxm (mxi set-scissor-vertical 0) (ash 32 16))
  (mxm (mxi set-ct-write 0) #x1111)
  nil)

(define-entry main "main" ()
  (setup)
  (if (/= (present:present-open 64 32 2) 0)
      (progn (host-write-string "SKIP: no Vulkan device") (host-newline))
      (let ((p present:*present*))
        ;; 1. Layer 0: clear colour black, depth 1.0, stencil #xAA (unmasked)
        (mxm #x360 0) (mxm #x361 0) (mxm #x362 0) (mxm #x363 (f32-bits 1.0))
        (mxm #x364 (f32-bits 1.0)) (mxm #x368 #xAA) (mxm #x43E 0)
        (mxm #x674 #x3D) (mxm #x674 2)
        ;; 2. Partial stencil mask (#x0F) clear to #x55 on layer 0 -> stencil becomes #xA5
        (mxm #x43E 1) (mxm (mxi set-stencil-mask) #x0F) (mxm #x368 #x55)
        (mxm #x674 2)
        ;; 3. Zero stencil mask clear on layer 0 -> #xA5 preserved
        (mxm (mxi set-stencil-mask) 0) (mxm #x368 0)
        (mxm #x674 2)
        ;; 4. Draw green triangle where stencil == #xA5
        (mxm (mxi set-stencil-test) 1)
        (mxm (mxi set-stencil-func) (mxv :3d set-stencil-func v ogl-equal))
        (mxm (mxi set-stencil-func-ref) #xA5)
        (mxm (mxi set-stencil-func-mask) #xFF)
        (mxm (mxi set-stencil-mask) 0)
        (mxm (mxi set-vertex-array-start) 0)
        (mxm (mxi begin) 4)
        (mxm (mxi draw-vertex-array) 3)
        (mxm (mxi end) 0)
        ;; 5. Layer 2: full colour clear to blue, masked R+A clear, partial stencil clear, and OOB layer 5
        (mxm #x360 0) (mxm #x361 0) (mxm #x362 (f32-bits 1.0)) (mxm #x363 (f32-bits 1.0))
        (mxm #x43E 0) (mxm #x674 (logior #x3C (ash 2 10)))
        (mxm #x360 (f32-bits 1.0)) (mxm #x362 0)
        (mxm #x674 (logior #x24 (ash 2 10)))
        (mxm #x43E 1) (mxm (mxi set-stencil-mask) #x0F) (mxm #x368 #x55)
        (mxm #x674 (logior 2 (ash 2 10)))
        (mxm #x43E 0) (mxm #x674 (logior #x3C (ash 5 10)))
        (count-line "undrawn" *mx-undrawn*)
        (count-line "clears" (present:pr-clears p))
        (count-line "draws" (present:pr-draws p))
        (count-line "skipped" (present:pr-skipped p))
        (present:present-frame-end p (present:present-target p #x100000 64 32 (mx-color-texfmt #xD5)))
        (show "layer 0 (16,16)" (present:host-vkp-pixel 16 16))
        (present:present-close))))
