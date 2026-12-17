;;;; mxcubemipint.lisp - Switch 1 Vulkan lifted refusals: cube textures, mip levels > 0,
;;;;   integer vertex attributes, integer colour targets, and integer textures (src/sys/nx/gpuvk.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Covers on live Vulkan with Khronos validation (-DVALIDATE=ON):
;;;;   1. 16x16 block-linear A8B8G8R8 cubemap (6 faces) uploaded with VK_IMAGE_CREATE_CUBE_COMPATIBLE_BIT
;;;;      and sampled via VK_IMAGE_VIEW_TYPE_CUBE along +X, -X, +Y, -Y, +Z, -Z; non-square 16x8 cube refused.
;;;;   2. 16x16 5-level block-linear 2D mipmap chain (GM20B block-height shrinking) sampled at LOD 0..4,
;;;;      overspecified max-mip-level=15 clamped to 5 (checked by TXQ levels), and 8x8 4-level cubemap
;;;;      sampled at LOD 0 and LOD 2 across faces +Z and -Z.
;;;;   3. Integer vertex attributes (R32G32B32A32_UINT + R8G8B8A8_SINT) added in VS and passed flat to
;;;;      an A8B8G8R8_UINT (#xD9) colour target with blending enabled in guest state.
;;;;   4. Integer textures (A8B8G8R8 UINT via TLD, A8B8G8R8 SINT via TEX with linear+border+aniso TSC
;;;;      clamped by mx-vk-sampler) added in FS and written to an A8B8G8R8_SINT (#xD8) colour target.

(in-package :dev.gpu.nvgpu)

(defmacro mxi (name &rest idx) (apply #'mx-method-index :3d name idx))
(defun mxm (m v) (mx-3d-method 0 m v 1))

(defun gput (gpa v)
  (declare (type (unsigned-byte 64) gpa) (type (unsigned-byte 32) v))
  (wmem-write 32 gpa v))

(defun put-f32 (gpa v)
  (declare (type (unsigned-byte 64) gpa) (type single-float v))
  (wmem-write 32 gpa (f32-bits v)))

(defun show (label x)
  (declare (type (unsigned-byte 32) x))
  (host-write-string label) (host-write-string " ") (host-write-hex x 8) (host-newline))

(defun count-line (label x)
  (declare (type (unsigned-byte 64) x))
  (host-write-string label) (host-write-string " ") (host-write-udec x) (host-newline))

(defun fill-bl-rgba (base w h bh color)
  "fill a W x H block-linear A8B8G8R8 surface (block height log2 BH) at GPA BASE with 32-bit texel COLOR"
  (declare (type (unsigned-byte 64) base) (type (unsigned-byte 32) w h bh color))
  (let ((wb (* w 4)))
    (declare (type (unsigned-byte 32) wb))
    (dotimes (y h)
      (dotimes (x w)
        (gput (+ base (mx-bl-offset (* x 4) y 0 wb h bh 0)) color))))
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sph-bits (words kind field n &optional (w 1) (v 1))
    (let ((lo (mx-sph-lo kind field)))
      (dotimes (k n words)
        (let ((b (+ lo (* k w))))
          (setf (nth (ash b -5) words) (logior (nth (ash b -5) words) (ash v (logand b 31))))))))

  (defun cmi-vtg-sph (imap-mask omap-gen0)
    (let ((w (make-list 20 :initial-element 0))
          (base (mx-sph-lo :vtg 'generic-imap-x)))
      (setf (nth 0 w) (logior 1 (ash 1 10)))
      (dotimes (g 4)
        (when (logbitp g imap-mask)
          (dotimes (c 4)
            (let ((b (+ base (* 4 g) c)))
              (setf (nth (ash b -5) w) (logior (nth (ash b -5) w) (ash 1 (logand b 31))))))))
      (sph-bits w :vtg 'omap-position-x 4)
      (when omap-gen0 (sph-bits w :vtg 'generic-omap-x 4))
      w))

  (defun cmi-ps-sph (imap-gen0)
    (let ((w (make-list 20 :initial-element 0)))
      (setf (nth 0 w) (logior 2 (ash 5 10)) (nth 18 w) #xF)
      (when imap-gen0 (sph-bits w :ps 'generic-imap-x 4 2 1))
      w))

  (defun code-words (items)
    (loop for x across (isa.nvsass::sm53-program
                        (mapcar (lambda (it) (cons (intern (symbol-name (car it)) :isa.nvsass) (cdr it))) items))
          append (list (ldb (byte 32 0) x) (ldb (byte 32 32) x))))

  (defun cmi-programs ()
    (list
     ;; #x000 VS: position only
     (cons #x000 (append (cmi-vtg-sph 1 nil)
                         (code-words '((ald :rd 0 :ra 255 :offset #x80 :size 3 :rc 255)
                                       (ast :rd 0 :ra 255 :offset #x70 :size 3 :rc 255)
                                       (exit)))))
     ;; #x400 FS: sample cube (handle word 0) along c[0][0..2] at explicit LOD c[0][3]
     (cons #x400 (append (cmi-ps-sph nil)
                         (code-words '((mov-c :rd 4 :cbuf-bank 0 :cbuf-offset 0 :mask 15)
                                       (mov-c :rd 5 :cbuf-bank 0 :cbuf-offset 1 :mask 15)
                                       (mov-c :rd 6 :cbuf-bank 0 :cbuf-offset 2 :mask 15)
                                       (mov-c :rd 7 :cbuf-bank 0 :cbuf-offset 3 :mask 15)
                                       (tex :rd 0 :ra 4 :rb 7 :offset 0 :ttype 3 :lod 3 :mask 15)
                                       (exit)))))
     ;; #x800 FS: sample 2D mipmapped texture (handle word 1) at (0.5, 0.5) with explicit LOD c[0][0]
     (cons #x800 (append (cmi-ps-sph nil)
                         (code-words '((mov32i :rd 4 :imm32 #x3F000000)
                                       (mov32i :rd 5 :imm32 #x3F000000)
                                       (mov-c :rd 6 :cbuf-bank 0 :cbuf-offset 0 :mask 15)
                                       (tex :rd 0 :ra 4 :rb 6 :offset 1 :ttype 1 :lod 3 :mask 15)
                                       (exit)))))
     ;; #xC00 FS: sample mipmapped cube (handle word 2) along c[0][0..2] at explicit LOD c[0][3]
     (cons #xC00 (append (cmi-ps-sph nil)
                         (code-words '((mov-c :rd 4 :cbuf-bank 0 :cbuf-offset 0 :mask 15)
                                       (mov-c :rd 5 :cbuf-bank 0 :cbuf-offset 1 :mask 15)
                                       (mov-c :rd 6 :cbuf-bank 0 :cbuf-offset 2 :mask 15)
                                       (mov-c :rd 7 :cbuf-bank 0 :cbuf-offset 3 :mask 15)
                                       (tex :rd 0 :ra 4 :rb 7 :offset 2 :ttype 3 :lod 3 :mask 15)
                                       (exit)))))
     ;; #x1000 VS: attr 0 (float pos), attr 1 (UINT4), attr 2 (SINT4) -> varying 0 = attr1 + attr2
     (cons #x1000 (append (cmi-vtg-sph 7 t)
                          (code-words '((ald :rd 0 :ra 255 :offset #x80 :size 3 :rc 255)
                                        (ast :rd 0 :ra 255 :offset #x70 :size 3 :rc 255)
                                        (ald :rd 4 :ra 255 :offset #x90 :size 3 :rc 255)
                                        (ald :rd 8 :ra 255 :offset #xA0 :size 3 :rc 255)
                                        (iadd-r :rd 12 :ra 4 :rb 8)
                                        (iadd-r :rd 13 :ra 5 :rb 9)
                                        (iadd-r :rd 14 :ra 6 :rb 10)
                                        (iadd-r :rd 15 :ra 7 :rb 11)
                                        (ast :rd 12 :ra 255 :offset #x80 :size 3 :rc 255)
                                        (exit)))))
     ;; #x1400 FS: flat varying 0 -> colour target 0 (integer passthrough)
     (cons #x1400 (append (cmi-ps-sph t)
                          (code-words '((ipa :rd 0 :ra 255 :attr #x80 :mode 0 :pred-d 7)
                                        (ipa :rd 1 :ra 255 :attr #x84 :mode 0 :pred-d 7)
                                        (ipa :rd 2 :ra 255 :attr #x88 :mode 0 :pred-d 7)
                                        (ipa :rd 3 :ra 255 :attr #x8C :mode 0 :pred-d 7)
                                        (exit)))))
     ;; #x1800 FS: TLD UINT texture (word 3) + TEX SINT texture (word 4) -> colour target 0 (SINT)
     (cons #x1800 (append (cmi-ps-sph nil)
                          (code-words '((mov32i :rd 12 :imm32 0)
                                        (mov32i :rd 13 :imm32 0)
                                        (mov32i :rd 14 :imm32 0)
                                        (tld :rd 4 :ra 12 :rb 14 :offset 3 :ttype 1 :lod 1 :mask 15)
                                        (mov32i :rd 16 :imm32 #x3E800000)
                                        (mov32i :rd 17 :imm32 #x3E800000)
                                        (tex :rd 8 :ra 16 :rb 255 :offset 4 :ttype 1 :lod 1 :mask 15)
                                        (iadd-r :rd 0 :ra 4 :rb 8)
                                        (iadd-r :rd 1 :ra 5 :rb 9)
                                        (iadd-r :rd 2 :ra 6 :rb 10)
                                        (iadd-r :rd 3 :ra 7 :rb 11)
                                        (exit)))))
     ;; #x1C00 FS: TXQ on clamped overspecified mip texture (word 5) -> (w, h, d, levels) to UINT target
     (cons #x1C00 (append (cmi-ps-sph nil)
                          (code-words '((mov32i :rd 12 :imm32 0)
                                        (txq :rd 0 :ra 12 :offset 5 :mask 15 :query 1 :pred 7)
                                        (exit))))))))

(defmacro cmi-put-programs ()
  `(progn ,@(loop for (off . words) in (cmi-programs)
                  append (loop for w in words for i from 0
                               collect `(gput ,(+ #x2000000000 off (* 4 i)) ,w)))))

(defun set-tic (idx w0 addr bh max-lvl tex-type w h)
  "write a block-linear TIC descriptor at pool index IDX"
  (declare (type (unsigned-byte 32) idx w0 addr bh max-lvl tex-type w h))
  (let ((b (+ #x2000080000 (* 32 idx))))
    (declare (type (unsigned-byte 64) b))
    (gput b w0)
    (gput (+ b 4) addr)
    (gput (+ b 8) #x600000)
    (gput (+ b 12) (logior (ash bh 3) (ash max-lvl 28)))
    (gput (+ b 16) (logior (ash tex-type 23) (- w 1)))
    (gput (+ b 20) (logior #x80000000 (- h 1)))
    (gput (+ b 24) 0)
    (gput (+ b 28) 0))
  nil)

(defun set-cb0 (w0 w1 w2 w3)
  (declare (type (unsigned-byte 32) w0 w1 w2 w3))
  (gput (+ #x2000000000 #x50000) w0)
  (gput (+ #x2000000000 #x50004) w1)
  (gput (+ #x2000000000 #x50008) w2)
  (gput (+ #x2000000000 #x5000C) w3)
  nil)

(defun set-progs (vs fs)
  (declare (type (unsigned-byte 32) vs fs))
  (mxm (mxi set-pipeline-shader 0) 0)
  (mxm (mxi set-pipeline-program 0) 0)
  (mxm (mxi set-pipeline-shader 1) (logior 1 (ash 1 4)))
  (mxm (mxi set-pipeline-program 1) vs)
  (mxm (mxi set-pipeline-shader 5) (logior 1 (ash 5 4)))
  (mxm (mxi set-pipeline-program 5) fs)
  nil)

(defun set-target0 (addr fmt)
  (declare (type (unsigned-byte 32) addr fmt))
  (mxm (mxi set-ct-select) 1)
  (mxm #x200 0) (mxm #x201 addr) (mxm #x202 64) (mxm #x203 32)
  (mxm #x204 fmt) (mxm #x205 0) (mxm #x206 1)
  (mxm (mxi set-surface-clip-horizontal) (ash 64 16))
  (mxm (mxi set-surface-clip-vertical) (ash 32 16))
  (mxm (mxi set-ct-write 0) #x1111)
  nil)

(defun draw3 ()
  (mxm (mxi set-vertex-array-start) 0)
  (mxm (mxi begin) 4)
  (mxm (mxi draw-vertex-array) 3)
  (mxm (mxi end) 0)
  nil)

(defun read-target0-px (p addr fmt)
  "read pixel (16, 16) from colour target 0 (64 x 32, 4 bpp) as a packed u32"
  (declare (type present:present p) (type (unsigned-byte 32) addr fmt))
  (let ((img (present:present-target p addr 64 32 (mx-color-texfmt fmt))))
    (declare (type (unsigned-byte 32) img))
    (present:present-end-pass p)
    (present:host-vkp-read-image img 64 32 0 4)
    (present:present-flush p)
    (present:host-vkp-wait)
    (present:host-vkp-get (* 4 (+ 16 (* 16 64))) 4)))

(defun setup ()
  (host-wmem-reserve 39)
  (maxwell-reset)
  (mx-3d-reset 0)
  (gmmu-map #x300000 #x2000000000 #x100000 0)
  (cmi-put-programs)
  ;; Float-only vertex stream at #x340000 (stride 16)
  (let ((b (+ #x2000000000 #x40000)))
    (declare (type (unsigned-byte 64) b))
    (put-f32 b -1.0) (put-f32 (+ b 4) -1.0) (put-f32 (+ b 8) 0.0) (put-f32 (+ b 12) 1.0)
    (put-f32 (+ b 16) 3.0) (put-f32 (+ b 20) -1.0) (put-f32 (+ b 24) 0.0) (put-f32 (+ b 28) 1.0)
    (put-f32 (+ b 32) -1.0) (put-f32 (+ b 36) 3.0) (put-f32 (+ b 40) 0.0) (put-f32 (+ b 44) 1.0))
  ;; Integer-attribute vertex stream at #x341000 (stride 36: float4 pos + UINT4 + SINT4)
  (dotimes (v 3)
    (let ((b (+ #x2000000000 #x41000 (* 36 v)))
          (x (case v (0 -1.0) (1 3.0) (otherwise -1.0)))
          (y (case v (0 -1.0) (1 -1.0) (otherwise 3.0))))
      (declare (type (unsigned-byte 64) b) (type single-float x y))
      (put-f32 b x) (put-f32 (+ b 4) y) (put-f32 (+ b 8) 0.0) (put-f32 (+ b 12) 1.0)
      (gput (+ b 16) 10) (gput (+ b 20) 20) (gput (+ b 24) 30) (gput (+ b 28) 40)
      (gput (+ b 32) #x0CF605FD))) ; SINT8 (-3, 5, -10, 12)
  ;; Viewport 64x32
  (mxm (mxi set-viewport-scale-offset) 1)
  (mxm (mxi set-viewport-z-clip) (mxv :3d set-viewport-z-clip range zero-to-positive-w))
  (mxm (mxi set-viewport-scale-x 0) (f32-bits 32.0)) (mxm (mxi set-viewport-offset-x 0) (f32-bits 32.0))
  (mxm (mxi set-viewport-scale-y 0) (f32-bits 16.0)) (mxm (mxi set-viewport-offset-y 0) (f32-bits 16.0))
  (mxm (mxi set-viewport-scale-z 0) (f32-bits 0.5)) (mxm (mxi set-viewport-offset-z 0) (f32-bits 0.5))
  (mxm (mxi set-program-region-a) 0) (mxm (mxi set-program-region-b) #x300000)
  ;; Pixel cbuf bank 0 (#x350000) and bindless handle bank 2 (#x383000)
  (mxm (mxi set-constant-buffer-selector-a) #x100) (mxm (mxi set-constant-buffer-selector-b) 0)
  (mxm (mxi set-constant-buffer-selector-c) #x350000)
  (mxm (mxi bind-group-constant-buffer 4) 1)
  (mxm (mxi set-constant-buffer-selector-a) #x100) (mxm (mxi set-constant-buffer-selector-b) 0)
  (mxm (mxi set-constant-buffer-selector-c) #x383000)
  (mxm (mxi bind-group-constant-buffer 4) (logior 1 (ash 2 4)))
  (mxm (mxi set-bindless-texture) 2)
  ;; TIC pool (#x380000, max 6) and TSC pool (#x381000, max 1)
  (mxm #x55D 0) (mxm #x55E #x380000) (mxm #x55F 6)
  (mxm #x557 0) (mxm #x558 #x381000) (mxm #x559 1)
  ;; TSC 0: clamp-to-edge, nearest, mip-point, max-lod 15.0
  (gput #x2000081000 #x92) (gput #x2000081004 #x91) (gput #x2000081008 #x00F00000)
  ;; TSC 1: clamp-to-border, linear, mip-linear, aniso 16x (clamped for integer textures)
  (gput #x2000081020 #x007000DB) (gput #x2000081024 #xE2) (gput #x2000081028 #x00F00000)
  ;; Handle table in pixel bank 2 (#x383000)
  (gput #x2000083000 0)                    ; word 0: TIC 0 | TSC 0 (16x16 1-level cube)
  (gput #x2000083004 2)                    ; word 1: TIC 2 | TSC 0 (16x16 5-level 2D)
  (gput #x2000083008 4)                    ; word 2: TIC 4 | TSC 0 (8x8 4-level cube)
  (gput #x200008300C (logior 5 (ash 1 20))) ; word 3: TIC 5 | TSC 1 (2x2 UINT)
  (gput #x2000083010 (logior 6 (ash 1 20))) ; word 4: TIC 6 | TSC 1 (2x2 SINT)
  (gput #x2000083014 3)                    ; word 5: TIC 3 | TSC 0 (16x16 overspecified 16 -> 5 levels)
  ;; TIC 0: 16x16 1-level cube A8B8G8R8 UNORM at #x384000 (bh=1, layer-stride=1024)
  (set-tic 0 #x58D24908 #x384000 1 0 3 16 16)
  (fill-bl-rgba #x2000084000 16 16 1 #xFF1122EE) ; +X
  (fill-bl-rgba #x2000084400 16 16 1 #xFF22EE11) ; -X
  (fill-bl-rgba #x2000084800 16 16 1 #xFFEE1122) ; +Y
  (fill-bl-rgba #x2000084C00 16 16 1 #xFF33CCDD) ; -Y
  (fill-bl-rgba #x2000085000 16 16 1 #xFFDD33CC) ; +Z
  (fill-bl-rgba #x2000085400 16 16 1 #xFFCCDD33) ; -Z
  ;; TIC 1: non-square 16x8 cube (must be refused cleanly)
  (set-tic 1 #x58D24908 #x384000 0 0 3 16 8)
  ;; TIC 2: 16x16 5-level 2D A8B8G8R8 UNORM at #x388000 (bh=1; levels at +0, +400, +600, +800, +A00)
  (set-tic 2 #x58D24908 #x388000 1 4 1 16 16)
  (fill-bl-rgba #x2000088000 16 16 1 #xFF302010) ; lod 0
  (fill-bl-rgba #x2000088400 8  8  0 #xFF605040) ; lod 1
  (fill-bl-rgba #x2000088600 4  4  0 #xFF908070) ; lod 2
  (fill-bl-rgba #x2000088800 2  2  0 #xFFC0B0A0) ; lod 3
  (fill-bl-rgba #x2000088A00 1  1  0 #xFFF0E0D0) ; lod 4
  ;; TIC 3: same 16x16 2D at #x388000 with overspecified max-mip-level=15 (clamped to 5)
  (set-tic 3 #x58D24908 #x388000 1 15 1 16 16)
  ;; TIC 4: 8x8 4-level cube A8B8G8R8 UNORM at #x38C000 (bh=0, 4 levels * 512 = 2048 per face)
  (set-tic 4 #x58D24908 #x38C000 0 3 3 8 8)
  (fill-bl-rgba (+ #x200008C000 (* 4 #x800) #x000) 8 8 0 #xFF11AA22) ; +Z lod 0
  (fill-bl-rgba (+ #x200008C000 (* 4 #x800) #x400) 2 2 0 #xFF99BB44) ; +Z lod 2
  (fill-bl-rgba (+ #x200008C000 (* 5 #x800) #x000) 8 8 0 #xFF22AA11) ; -Z lod 0
  (fill-bl-rgba (+ #x200008C000 (* 5 #x800) #x400) 2 2 0 #xFF44BB99) ; -Z lod 2
  ;; TIC 5: 2x2 A8B8G8R8 UINT at #x390000 (100, 50, 20, 10)
  (set-tic 5 #x58D49208 #x390000 0 0 1 2 2)
  (fill-bl-rgba #x2000090000 2 2 0 #x0A143264)
  ;; TIC 6: 2x2 A8B8G8R8 SINT at #x391000 (-110, 30, -25, 100)
  (set-tic 6 #x58D36D88 #x391000 0 0 1 2 2)
  (fill-bl-rgba #x2000091000 2 2 0 #x64E71E92)
  nil)

(defun bind-float-stream ()
  (mxm (mxi set-vertex-stream-a-format 0) (logior 16 (ash 1 12)))
  (mxm (mxi set-vertex-stream-a-location-a 0) 0) (mxm (mxi set-vertex-stream-a-location-b 0) #x340000)
  (mxm (mxi set-vertex-stream-limit-a-a 0) 0) (mxm (mxi set-vertex-stream-limit-a-b 0) #x34002F)
  (mxm (mxi set-vertex-attribute-a 0) (logior (ash 1 21) (ash 7 27)))
  (mxm (mxi set-vertex-attribute-a 1) #x40)
  (mxm (mxi set-vertex-attribute-a 2) #x40)
  nil)

(defun bind-int-stream ()
  (mxm (mxi set-vertex-stream-a-format 0) (logior 36 (ash 1 12)))
  (mxm (mxi set-vertex-stream-a-location-a 0) 0) (mxm (mxi set-vertex-stream-a-location-b 0) #x341000)
  (mxm (mxi set-vertex-stream-limit-a-a 0) 0) (mxm (mxi set-vertex-stream-limit-a-b 0) #x34106B)
  (mxm (mxi set-vertex-attribute-a 0) (logior (ash 1 21) (ash 7 27)))
  (mxm (mxi set-vertex-attribute-a 1) (logior (ash 16 7) (ash 1 21) (ash 4 27)))
  (mxm (mxi set-vertex-attribute-a 2) (logior (ash 32 7) (ash #x0A 21) (ash 3 27)))
  nil)

(declaim (type (unsigned-byte 8) *cmi-allow-spec*))
(defparameter *cmi-allow-spec* 0)

(define-entry main "main" ()
  (setup)
  (let ((int-ok (and (/= (present:present-surface-vk-format (mx-color-texfmt #xD9)) 0)
                     (/= (present:present-surface-vk-format (mx-color-texfmt #xD8)) 0))))
    (cond ((and (not int-ok) (= *cmi-allow-spec* 0))
           (host-write-string "SKIP: integer formats require device limits") (host-newline))
          ((/= (present:present-open 64 32 2) 0)
           (host-write-string "SKIP: no Vulkan device") (host-newline))
          (t
           (let ((p present:*present*))
             ;; 0. Non-square cube must be refused cleanly
             (let ((bad (dev.gpu.nvgpu::mx-vk-texture p 0 0 1)))
               (declare (type (unsigned-byte 32) bad))
               (count-line "non-square cube img" bad)
               (count-line "tex refused" dev.gpu.nvgpu::*mx-vk-tex-refused*))
             ;; 1. 6-face cubemap sampling (+X, -X, +Y, -Y, +Z, -Z) onto UNORM target #x100000
             (bind-float-stream)
             (set-target0 #x100000 #xD5)
             (set-progs #x000 #x400)
             (set-cb0 (f32-bits 1.0) 0 0 0) (draw3) (show "cube +X" (read-target0-px p #x100000 #xD5))
             (set-cb0 (f32-bits -1.0) 0 0 0) (draw3) (show "cube -X" (read-target0-px p #x100000 #xD5))
             (set-cb0 0 (f32-bits 1.0) 0 0) (draw3) (show "cube +Y" (read-target0-px p #x100000 #xD5))
             (set-cb0 0 (f32-bits -1.0) 0 0) (draw3) (show "cube -Y" (read-target0-px p #x100000 #xD5))
             (set-cb0 0 0 (f32-bits 1.0) 0) (draw3) (show "cube +Z" (read-target0-px p #x100000 #xD5))
             (set-cb0 0 0 (f32-bits -1.0) 0) (draw3) (show "cube -Z" (read-target0-px p #x100000 #xD5))
             ;; 2. 2D 5-level mipmap chain sampled at LOD 0..4
             (set-progs #x000 #x800)
             (set-cb0 (f32-bits 0.0) 0 0 0) (draw3) (show "mip2d lod 0" (read-target0-px p #x100000 #xD5))
             (set-cb0 (f32-bits 1.0) 0 0 0) (draw3) (show "mip2d lod 1" (read-target0-px p #x100000 #xD5))
             (set-cb0 (f32-bits 2.0) 0 0 0) (draw3) (show "mip2d lod 2" (read-target0-px p #x100000 #xD5))
             (set-cb0 (f32-bits 3.0) 0 0 0) (draw3) (show "mip2d lod 3" (read-target0-px p #x100000 #xD5))
             (set-cb0 (f32-bits 4.0) 0 0 0) (draw3) (show "mip2d lod 4" (read-target0-px p #x100000 #xD5))
             ;; 3. Multi-level cubemap (8x8, 4 levels) across +Z/-Z at LOD 0 and LOD 2
             (set-progs #x000 #xC00)
             (set-cb0 0 0 (f32-bits 1.0) (f32-bits 0.0)) (draw3) (show "mipcube +Z lod 0" (read-target0-px p #x100000 #xD5))
             (set-cb0 0 0 (f32-bits 1.0) (f32-bits 2.0)) (draw3) (show "mipcube +Z lod 2" (read-target0-px p #x100000 #xD5))
             (set-cb0 0 0 (f32-bits -1.0) (f32-bits 2.0)) (draw3) (show "mipcube -Z lod 2" (read-target0-px p #x100000 #xD5))
             (when int-ok
               ;; 4. Integer vertex attrs (UINT4 + SINT4) -> A8B8G8R8_UINT (#xD9) target at #x120000 with blend enabled
               (bind-int-stream)
               (set-target0 #x120000 #xD9)
               (mxm (mxi set-blend 0) 1)
               (set-progs #x1000 #x1400)
               (draw3)
               (show "int-vtx-rt-uint" (read-target0-px p #x120000 #xD9))
               ;; 5. Overspecified max-mip-level=15 clamped to 5 via TXQ -> A8B8G8R8_UINT (#xD9) target
               (bind-float-stream)
               (set-progs #x000 #x1C00)
               (draw3)
               (show "txq-clamped-levels" (read-target0-px p #x120000 #xD9))
               ;; 6. Integer textures (UINT via TLD + SINT via TEX with linear+border TSC) -> A8B8G8R8_SINT (#xD8) at #x140000
               (set-target0 #x140000 #xD8)
               (set-progs #x000 #x1800)
               (draw3)
               (show "int-tex-rt-sint" (read-target0-px p #x140000 #xD8))
               (mxm (mxi set-blend 0) 0))
             (count-line "drawn" dev.gpu.nvgpu::*mx-vk-drawn*)
             (count-line "unshaded" dev.gpu.nvgpu::*mx-vk-unshaded*)
             (count-line "refused 4 (int vtx)" (aref dev.gpu.nvgpu::*mx-vk-why* 4))
             (count-line "refused 6 (int rt)" (aref dev.gpu.nvgpu::*mx-vk-why* 6))
             (count-line "refused 8 (int tex)" (aref dev.gpu.nvgpu::*mx-vk-why* 8))
             (present:present-frame-end p 0)
             (present:present-close))))))
