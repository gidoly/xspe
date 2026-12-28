;;;; mxunits.lisp - a fragment program's high texture units (16..27) on the Vulkan presenter (src/sys/nx/gpudraw.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Set 0 has 32 texture bindings. The vertex stage's units are 28 to 31, the fragment stage's 0 to 27, so a fragment
;;;; program can sample up to 28 textures without colliding with vertex textures. Texture k is one texel whose red is
;;;; k + 1; pixel program #x400 reads 18 of them (0..17) and #xA00 reads 22 of them (0..21): red the sum of the first
;;;; 16 (136), green unit 16, blue the last unit (17 or 21).
;;;;
;;;;   1. 18 units (0..17) and 22 units (0..21), with a vertex program that samples nothing: drawn
;;;;   2. a vertex program that takes its w from a texture (unit 28), and a pixel program of 16 or 18 units: both drawn
;;;;   3. an integer texture (A8B8G8R8_UINT) on unit 21: refused by mx-vk-high-units-ok-p (reason 7)
;;;;   4. unit 17 is the corner of a render target: a copy, made before the draw's data block, so the draw resolves its
;;;;      units once (*MX-VK-CORNER-COPY* + 1), and made again when the target was drawn into

(defpackage :present-mxunits-test
  (:use :cl :core :lib :dev.gpu.nvgpu :isa.nvsass)
  (:import-from :dev.gpu.nvgpu #:mx-method-index #:mx-sph-lo #:mx-color-texfmt #:mx-vk-tex-refuse
                #:mx-vk-stage-unit-range #:*mx-gfx* #:*mx-vk-drawn* #:*mx-vk-unshaded* #:*mx-vk-why*
                #:*mx-vk-corner-copy* #:*mx-vk-corner-in-place*)
  (:export #:main))

(in-package :present-mxunits-test)

(defmacro mxi (name &rest idx) (apply #'mx-method-index :3d name idx))
(defun mxm (m v) (mx-3d-method 0 m v 1))

(defun count-line (label x)
  (declare (type (unsigned-byte 64) x))
  (host-write-string label) (host-write-string " ") (host-write-udec x) (host-newline))

(defun gput (offset v)
  "V at OFFSET of the memory that GPU address #x300000 maps"
  (declare (type (unsigned-byte 32) offset v))
  (wmem-write 32 (+ #x2000000000 offset) v))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sph-bits (words kind field n)
    (let ((lo (mx-sph-lo kind field)))
      (dotimes (k n words)
        (let ((b (+ lo k)))
          (setf (nth (ash b -5) words) (logior (nth (ash b -5) words) (ash 1 (logand b 31))))))))

  (defun mu-vtg-sph ()
    (let ((w (make-list 20 :initial-element 0)))
      (setf (nth 0 w) (logior 1 (ash 1 10)))
      (sph-bits w :vtg 'generic-imap-x 4)
      (sph-bits w :vtg 'omap-position-x 4)
      w))

  (defun mu-ps-sph ()
    (let ((w (make-list 20 :initial-element 0)))
      (setf (nth 0 w) (logior 2 (ash 5 10)) (nth 18 w) #xF)
      w))

  (defun code-words (items)
    (loop for x across (isa.nvsass::sm53-program
                        (mapcar (lambda (it) (cons (intern (symbol-name (car it)) :isa.nvsass) (cdr it))) items))
          append (list (ldb (byte 32 0) x) (ldb (byte 32 32) x))))

  (defun fetch (rd word comp)
    "component COMP of the texture at handle WORD at its corner, to RD; register 5 is 0"
    `(texs :rd ,rd :ra 5 :rb 5 :rd2 255 :offset ,word :swz ,comp :ttype 2 :fp32 1))

  (defun mu-pixel (units)
    "red: the sum of the first 16 units' red; green: unit 16; blue: last unit (17 or 21), or 0"
    (append (mu-ps-sph)
            (code-words `((mov32i :rd 0 :imm32 0) (mov32i :rd 1 :imm32 0) (mov32i :rd 2 :imm32 0) (mov32i :rd 3 :imm32 #x3F800000)
                          (mov32i :rd 5 :imm32 0)
                          ,@(loop for k below (min units 16)
                                  append (list (fetch 4 k 0) '(fadd-r :rd 0 :ra 0 :rb 4)))
                          ,@(when (> units 16) (list (fetch 1 16 0)))
                          ,@(when (> units 17)
                              (loop for k from 17 below units
                                    append (list (fetch 4 k 0) '(fadd-r :rd 2 :ra 2 :rb 4))))
                          (exit)))))

  (defun mxunits-programs ()
    (list (cons #x000 (append (mu-vtg-sph)
                              (code-words '((ald :rd 0 :ra 255 :offset #x80 :size 3 :rc 255)
                                            (ast :rd 0 :ra 255 :offset #x70 :size 3 :rc 255)
                                            (exit)))))
          ;; w is texture 0's alpha, 1.0
          (cons #x200 (append (mu-vtg-sph)
                              (code-words `((ald :rd 0 :ra 255 :offset #x80 :size 2 :rc 255)
                                            (mov32i :rd 5 :imm32 0)
                                            ,(fetch 3 0 3)
                                            (ast :rd 0 :ra 255 :offset #x70 :size 3 :rc 255)
                                            (exit)))))
          (cons #x400 (mu-pixel 18))
          (cons #x800 (mu-pixel 16))
          (cons #xA00 (mu-pixel 22)))))

(defmacro mxunits-put-programs ()
  `(progn ,@(loop for (off . words) in (mxunits-programs)
                  append (loop for w in words for i from 0 collect `(gput ,(+ off (* 4 i)) ,w)))))

(defun texture-header (index word0 address word2 pitch w h)
  "header INDEX of the pool: format WORD0, texels at ADDRESS, block linear or pitch (WORD2), one level"
  (declare (type (unsigned-byte 32) index word0 address word2 pitch w h))
  (let ((at (+ #x80000 (* 32 index))))
    (declare (type (unsigned-byte 32) at))
    (gput at word0) (gput (+ at 4) address) (gput (+ at 8) word2) (gput (+ at 12) pitch)
    (gput (+ at 16) (logior (- w 1) (ash 1 23))) (gput (+ at 20) (logior (- h 1) (ash 1 31))))
  nil)

(defun handle (word index)
  "both stages' handle WORD: header INDEX, sampler 0"
  (declare (type (unsigned-byte 32) word index))
  (gput (+ #x83000 (* 4 word)) index)
  nil)

(defun target (address w h)
  "colour target 0: A8B8G8R8, block linear, W x H at ADDRESS; the clip and viewport 0 over it"
  (declare (type (unsigned-byte 32) address w h))
  (mxm #x200 0) (mxm #x201 address) (mxm #x202 w) (mxm #x203 h) (mxm #x204 #xD5) (mxm #x205 0) (mxm #x206 1)
  (mxm (mxi set-surface-clip-horizontal) (ash w 16)) (mxm (mxi set-surface-clip-vertical) (ash h 16))
  (let ((x (* 0.5 (float w 1.0))) (y (* 0.5 (float h 1.0))))
    (mxm (mxi set-viewport-scale-x 0) (f32-bits x)) (mxm (mxi set-viewport-offset-x 0) (f32-bits x))
    (mxm (mxi set-viewport-scale-y 0) (f32-bits y)) (mxm (mxi set-viewport-offset-y 0) (f32-bits y)))
  nil)

(defun clear (red)
  (declare (type single-float red))
  (mxm (mxi set-color-clear-value 0) (f32-bits red)) (mxm (mxi set-color-clear-value 1) 0)
  (mxm (mxi set-color-clear-value 2) 0) (mxm (mxi set-color-clear-value 3) (f32-bits 1.0))
  (mxm (mxi clear-surface) #x3C)
  nil)

(defun setup ()
  (host-wmem-reserve 39)
  (maxwell-reset)
  (mx-3d-reset 0)
  (gmmu-map #x300000 #x2000000000 #x100000 0)
  (mxunits-put-programs)
  (mxm (mxi set-ct-select) 1) (mxm (mxi set-ct-write 0) #x1111)
  (mxm (mxi set-viewport-scale-offset) 1)
  (mxm (mxi set-viewport-z-clip) (mxv :3d set-viewport-z-clip range zero-to-positive-w))
  (mxm (mxi set-viewport-scale-z 0) (f32-bits 0.5)) (mxm (mxi set-viewport-offset-z 0) (f32-bits 0.5))
  (mxm (mxi set-program-region-a) 0) (mxm (mxi set-program-region-b) #x300000)
  ;; stream 0: one triangle over the whole target
  (dotimes (v 3)
    (let ((at (+ #x40000 (* 16 v))))
      (declare (type (unsigned-byte 32) at))
      (gput at (f32-bits (if (= v 1) 3.0 -1.0))) (gput (+ at 4) (f32-bits (if (= v 2) 3.0 -1.0)))
      (gput (+ at 8) 0) (gput (+ at 12) (f32-bits 1.0))))
  (mxm (mxi set-vertex-stream-a-format 0) (logior 16 (ash 1 12)))
  (mxm (mxi set-vertex-stream-a-location-a 0) 0) (mxm (mxi set-vertex-stream-a-location-b 0) #x340000)
  (mxm (mxi set-vertex-stream-limit-a-a 0) 0) (mxm (mxi set-vertex-stream-limit-a-b 0) #x34002F)
  (mxm (mxi set-vertex-attribute-a 0) (logior (ash 1 21) (ash 7 27)))
  ;; textures 0 to 21 (A8B8G8R8, one texel, pitch 32), header 22 Z24S8 sampling stencil (numeric kind 1 on spec via live zeta target),
  ;; header 23 the 6 x 5 corner of the 8 x 8 target at #x400000; sampler 0
  (dotimes (k 22)
    (texture-header k #x58D24908 (+ #x382000 (* 32 k)) #x400000 1 1 1)
    (gput (+ #x82000 (* 32 k)) (logior #xFF000000 (+ k 1)))
    (handle k k))
  (texture-header 22 #x76D24A0E #x420000 #x600000 0 8 8)
  (texture-header 23 #x58D24908 #x400000 #x600000 0 6 5)
  (gput #x81000 #x92) (gput #x81004 #x51)
  (mxm #x55D 0) (mxm #x55E #x380000) (mxm #x55F 23)
  (mxm #x557 0) (mxm #x558 #x381000) (mxm #x559 0)
  ;; the handles: slot 2 of both stages' groups, which SET_BINDLESS_TEXTURE names
  (mxm (mxi set-constant-buffer-selector-a) #x100) (mxm (mxi set-constant-buffer-selector-b) 0)
  (mxm (mxi set-constant-buffer-selector-c) #x383000)
  (mxm (mxi bind-group-constant-buffer 0) (logior 1 (ash 2 4)))
  (mxm (mxi bind-group-constant-buffer 4) (logior 1 (ash 2 4)))
  (mxm (mxi set-bindless-texture) 2)
  nil)

(defun draw-case (p label vertex pixel)
  "the target cleared to 0, a draw with the programs at VERTEX and PIXEL: how it went, and a pixel"
  (declare (type present:present p) (type (unsigned-byte 32) vertex pixel))
  (target #x100000 16 16)
  (clear 0.0)
  (mxm (mxi set-pipeline-shader 0) 0) (mxm (mxi set-pipeline-program 0) 0)
  (mxm (mxi set-pipeline-shader 1) (logior 1 (ash 1 4))) (mxm (mxi set-pipeline-program 1) vertex)
  (mxm (mxi set-pipeline-shader 5) (logior 1 (ash 5 4))) (mxm (mxi set-pipeline-program 5) pixel)
  (let ((drawn *mx-vk-drawn*) (why (aref *mx-vk-why* 7)) (copies *mx-vk-corner-copy*))
    (declare (type (unsigned-byte 64) drawn why copies))
    (mxm (mxi set-vertex-array-start) 0) (mxm (mxi begin) 4) (mxm (mxi draw-vertex-array) 3) (mxm (mxi end) 0)
    (host-write-string label)
    (host-write-string ": drawn ") (host-write-udec (- *mx-vk-drawn* drawn))
    (host-write-string ", refused for a unit ") (host-write-udec (- (aref *mx-vk-why* 7) why))
    (host-write-string ", corner copies ") (host-write-udec (- *mx-vk-corner-copy* copies)))
  (let ((image (present:present-target p #x100000 16 16 (mx-color-texfmt #xD5))))
    (declare (type (unsigned-byte 32) image))
    (present:present-end-pass p)
    (present:present-frame p)
    (present:host-vkp-read-image image 16 16 0 4)
    (present:present-flush p)
    (present:host-vkp-wait)
    (host-write-string ", pixel ") (host-write-hex (present:host-vkp-get (* 4 (+ 8 (* 8 16))) 4) 8) (host-newline))
  nil)

(define-entry main "main" ()
  (setup)
  (multiple-value-bind (base count) (mx-vk-stage-unit-range (gfx-code shade-stage vertex))
    (count-line "vertex units from" base) (count-line "vertex units" count))
  (multiple-value-bind (base count) (mx-vk-stage-unit-range (gfx-code shade-stage fragment))
    (count-line "fragment units from" base) (count-line "fragment units" count))
  (if (/= (present:present-open 16 16 2) 0)
      (progn (host-write-string "SKIP: no Vulkan device") (host-newline))
      (let ((p present:*present*))
        (draw-case p "18 fragment units" #x000 #x400)
        (draw-case p "22 fragment units" #x000 #xA00)
        (draw-case p "16, and one of the vertex stage" #x200 #x800)
        (mx-vk-tex-refuse *mx-gfx* 0 1)
        (draw-case p "18, and one of the vertex stage" #x200 #x400)
        (mxm (mxi set-zt-select) 1) (mxm (mxi set-zt-a) 0) (mxm (mxi set-zt-b) #x420000)
        (mxm (mxi set-zt-format) (mxv :3d set-zt-format v z24s8))
        (mxm (mxi set-zt-size-a) 8) (mxm (mxi set-zt-size-b) 8) (mxm (mxi set-zt-size-c) 1) (mxm (mxi set-zt-block-size) 0)
        (mxm (mxi clear-surface) 3) (mxm (mxi set-zt-select) 0)
        (handle 21 22)
        (draw-case p "an integer texture on unit 21" #x000 #xA00)
        (handle 17 23)
        (target #x400000 8 8) (clear 0.25)
        (draw-case p "a target's corner on unit 17" #x000 #x400)
        ;; 80h to the bit: 0.5 lies between two values, and one card takes the lower, another the upper
        (target #x400000 8 8) (clear (/ 128.0 255.0))
        (draw-case p "and after a clear of the target" #x000 #x400)
        (count-line "corners read in place" *mx-vk-corner-in-place*)
        (count-line "unshaded" *mx-vk-unshaded*)
        (present:present-close))))
