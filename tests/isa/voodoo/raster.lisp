;;;; raster.lisp - the reference Voodoo on small cases whose pixels follow from the equations.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each case writes registers as a driver does (VD-WRITE at the build's model's addresses)
;;;; and compares pixels with values worked out by hand from [SST1] 5 (and [MAME]'s dither
;;;; and W-float formulas, refs.md), shown in the comments. The buffers: 64-pixel rows
;;;; (fbiInit1 tiles 1), 2 pages apart (fbiInit2: 4096 bytes, 2048 pixels, 32 rows).

(in-package :isa.voodoo)

(defvar *vt-fail* 0)
(defvar *vt* (make-vd))

(defmacro wr (name v &optional (chip 0))
  `(vd-write *vt* (logior (vd-reg-address ,name) (ash ,chip 10)) ,v))

(defun check (what got want)
  (if (eql got want)
      (format t "ok   ~A: ~S~%" what got)
      (progn (incf *vt-fail*) (format t "FAIL ~A: ~S, want ~S~%" what got want))))

(defun vd-refused-what (vd)
  "((kind . count) ...) of the kinds VD-REFUSE counted"
  (let ((out nil) (i 0))
    (dolist (k *vd-refuse-names* (nreverse out))
      (when (> (aref (vd-refused vd) i) 0) (push (cons k (aref (vd-refused vd) i)) out))
      (incf i))))

(defun px (x y &optional (buf 0)) (vd-pixel *vt* buf x y))

(defun setup ()
  (vd-reset *vt*)
  (fill (vd-fb *vt*) 0)
  (wr "fbiInit1" (vd-set-field fbiInit1 tiles 0 1))
  (wr "fbiInit2" (vd-set-field fbiInit2 buffer-offset 0 1))
  (dotimes (i 24) (vd-write *vt* (* 4 (+ 8 i)) 0)))

(defun tri (ax ay bx by cx cy)
  "vertices in whole pixels, as 12.4"
  (wr "vertexAx" (* 16 ax)) (wr "vertexAy" (* 16 ay)) (wr "vertexBx" (* 16 bx)) (wr "vertexBy" (* 16 by))
  (wr "vertexCx" (* 16 cx)) (wr "vertexCy" (* 16 cy))
  (wr "triangleCMD" 0))

(defun count-pixels (buf)
  (let ((n 0)) (dotimes (y 16) (dotimes (x 16) (when (/= (px x y buf) 0) (incf n)))) n))

(defun rgb565 (r g b) (logior (ash (ash r -3) 11) (ash (ash g -2) 5) (ash b -3)))

;;; 1. flat: A (0,0) B (0,8) C (8,8); a centre is inside when 0 <= x + 1/2 and x + 1/2 < y + 1/2
;;;    (left inclusive, right exclusive): row y has x = 0 .. y-1, 0+1+...+7 = 28 pixels.
;;;    fbzColorPath 0: other = iterated, factor (0 XOR #xFF) + 1 = 256: the iterated colour.
(setup)
(wr "fbzMode" (vd-set-field fbzMode rgb-write 0 1))
(wr "fbzColorPath" 0)
(wr "startR" (ash 200 12)) (wr "startG" (ash 100 12)) (wr "startB" (ash 50 12))
(tri 0 0 0 8 8 8)
(check "flat: pixels covered" (count-pixels 0) 28)
(check "flat: (0,1)" (px 0 1) (rgb565 200 100 50))          ; 52006
(check "flat: (6,7)" (px 6 7) 52006)
(check "flat: (1,1) not covered (on the right edge)" (px 1 1) 0)
(check "flat: (7,7) not covered" (px 7 7) 0)
(check "flat: pixelsOut" (vd-pixels-out *vt*) 28)

;;; 2. Gouraud: dR/dx = 16, dB/dy = 8: R = 16 x, B = 8 y at pixel (x, y) (from vertex A's pixel)
(setup)
(wr "fbzMode" (vd-set-field fbzMode rgb-write 0 1))
(wr "dRdX" (ash 16 12)) (wr "dBdY" (ash 8 12))
(tri 0 0 0 8 8 8)
(check "gouraud: (3,5)" (px 3 5) (rgb565 48 0 40))           ; R 48, B 40
(check "gouraud: (6,7)" (px 6 7) (rgb565 96 0 56))
;;; the same with float registers: fdRdX 16.0 is 16 << 12
(setup)
(wr "fbzMode" (vd-set-field fbzMode rgb-write 0 1))
(wr "fdRdX" (f32-bits 16.0)) (wr "fdBdY" (f32-bits 8.0))
(wr "fvertexAx" (f32-bits 0.0)) (wr "fvertexAy" (f32-bits 0.0)) (wr "fvertexBx" (f32-bits 0.0))
(wr "fvertexBy" (f32-bits 8.0)) (wr "fvertexCx" (f32-bits 8.0)) (wr "fvertexCy" (f32-bits 8.0))
(wr "ftriangleCMD" 0)
(check "gouraud, floats: (3,5)" (px 3 5) (rgb565 48 0 40))

;;; 3. textures: S = x, T = y texels (dS/dx = dT/dy = 1.0 in 14.18), level 0 256 x 256,
;;;    point sampled; the texel at (3, 5) written through the texture window ([SST1] 8: T at
;;;    bit 9, the word of S at bit 2; 16-bit texels: word 1 holds S 2 and 3; 8-bit ones, S =
;;;    word * 2 [MAME]: word 1 holds S 2..5). TMU0 passes its texel: textureMode #x08241000
;;;    (zero other, add local: optn64's TM_LOCAL); fbzColorPath: other = TREX, texturing on.
(defun tex-case (name format texel want)
  (setup)
  (wr "fbzMode" (vd-set-field fbzMode rgb-write 0 1))
  (wr "fbzColorPath" (vd-set-field fbzColorPath texture-enable (vd-set-field fbzColorPath rgbselect 0 1) 1))
  (wr "textureMode" (logior #x08241000 (vd-set-field textureMode tformat 0 format)) 2)
  (wr "tLOD" 0 2)
  (wr "texBaseAddr" 0 2)
  (wr "dSdX" (ash 1 18) 2) (wr "dTdY" (ash 1 18) 2)
  (vd-tex-write *vt* (logior #x800000 (ash 5 9) (ash 1 2))
                (if (< format 8) (ash texel 8) (ash texel 16)))
  (tri 0 0 0 8 8 8)
  (check (format nil "texture ~A: (3,5)" name) (px 3 5) want))
(tex-case "RGB332 #x1C" 0 #x1C (rgb565 0 255 0))
(tex-case "A8 #x80" 2 #x80 (rgb565 128 128 128))
(tex-case "I8 #x40" 3 #x40 (rgb565 64 64 64))
(tex-case "AI44 #x3C" 4 #x3C (rgb565 204 204 204))             ; I = #xC * 17
(tex-case "ARGB8332 #xFFE3" 8 #xFFE3 (rgb565 255 0 255))       ; 7 -> 255, 3 -> 255
(tex-case "RGB565 #x07E0" 10 #x07E0 #x07E0)
(tex-case "ARGB1555 #xFC00" 11 #xFC00 (rgb565 255 0 0))
(tex-case "ARGB4444 #xF0F0" 12 #xF0F0 (rgb565 0 255 0))
(tex-case "AI88 #x80C8" 13 #x80C8 (rgb565 200 200 200))
(format t "refused so far: ~S~%" (vd-refused-what *vt*))

;;; 4. depth: Z 20.12, test less (1), write on; red at #x8000, then green at #x4000 (passes),
;;;    then blue at #xC000 (fails on every pixel: 28 fails)
(setup)
(wr "fbzMode" (logior (vd-set-field fbzMode rgb-write 0 1) (vd-set-field fbzMode aux-write 0 1)
                      (vd-set-field fbzMode depth 0 1) (vd-set-field fbzMode depth-func 0 1)))
(wr "color1" 0) (wr "zaColor" #xFFFF)
(wr "clipLeftRight" 64) (wr "clipLowYHighY" 32)
(wr "fastfillCMD" 0)
(check "fastfill: depth #xFFFF" (px 2 2 2) #xFFFF)
(wr "startZ" (ash #x8000 12)) (wr "startR" (ash 255 12)) (tri 0 0 0 8 8 8)
(wr "startZ" (ash #x4000 12)) (wr "startR" 0) (wr "startG" (ash 255 12)) (tri 0 0 0 8 8 8)
(wr "startZ" (ash #xC000 12)) (wr "startG" 0) (wr "startB" (ash 255 12)) (tri 0 0 0 8 8 8)
(check "depth: (2,5) green" (px 2 5) (rgb565 0 255 0))
(check "depth: (2,5) depth" (px 2 5 2) #x4000)
(check "depth: zfuncFail" (vd-zfunc-fail *vt*) 28)

;;; the W-buffer's float ([MAME] compute_wfloat; W with 32 fraction bits)
(check "wfloat 1.0" (vd-wfloat (ash 1 32)) 0)
(check "wfloat 0.5" (vd-wfloat (ash 1 31)) #x1000)              ; e 0, mantissa #x000 inverted, + 1
(check "wfloat 0.25" (vd-wfloat (ash 1 30)) #x2000)
(check "wfloat 0" (vd-wfloat 0) #xFFFF)

;;; 5. alpha blend: the buffer blue (248), a red (248) triangle of alpha 128, source factor
;;;    ASRC_ALPHA (129), destination AOMSRC_ALPHA (128): R (248 * 129) >> 8 = 124,
;;;    B (255 * 128) >> 8 = 127 (blue 31 read back as 255)
(setup)
(wr "fbzMode" (vd-set-field fbzMode rgb-write 0 1))
(wr "color1" #x0000F8) (wr "clipLeftRight" 64) (wr "clipLowYHighY" 32) (wr "fastfillCMD" 0)
(wr "alphaMode" (logior (vd-set-field alphaMode alpha-blend 0 1) (vd-set-field alphaMode src-rgb 0 1)
                        (vd-set-field alphaMode dst-rgb 0 5)))
(wr "startR" (ash 248 12)) (wr "startA" (ash 128 12))
(tri 0 0 0 8 8 8)
(check "blend: (2,5)" (px 2 5) (rgb565 124 0 127))
(check "blend: (9,9) untouched" (px 9 9) (rgb565 0 0 248))
;;; alpha test: greater (4) than 200 fails for alpha 128: 28 fails, nothing drawn
(wr "alphaMode" (logior (vd-set-field alphaMode alpha-test 0 1) (vd-set-field alphaMode alpha-func 0 4)
                        (vd-set-field alphaMode alpha-ref 0 200)))
(wr "startB" (ash 248 12)) (tri 0 0 0 8 8 8)
(check "alpha test: afuncFail" (vd-afunc-fail *vt*) 28)

;;; 6. fog by iterated alpha 127: C + ((fog - C) * 128) >> 8; C (200, 0, 0), fog (0, 0, 240):
;;;    R 200 - 100 = 100, B 120
(setup)
(wr "fbzMode" (vd-set-field fbzMode rgb-write 0 1))
(wr "fogMode" (logior (vd-set-field fogMode enable 0 1) (vd-set-field fogMode fogalpha 0 1)))
(wr "fogColor" 240)
(wr "startR" (ash 200 12)) (wr "startA" (ash 127 12))
(tri 0 0 0 8 8 8)
(check "fog, iterated alpha: (2,5)" (px 2 5) (rgb565 100 0 120))
;;;    by the table: W 0.5, its float #x1000, entry #x1000 >> 10 = 4, of factor 4 * 4 = 16 and
;;;    no step: R 200 + ((-200 * 17) >> 8) = 200 - 14 = 186, B (240 * 17) >> 8 = 15
(setup)
(wr "fbzMode" (vd-set-field fbzMode rgb-write 0 1))
(wr "fogMode" (vd-set-field fogMode enable 0 1))
(wr "fogColor" 240)
(dotimes (i 32) (vd-write *vt* (+ (vd-reg-address "fogTable") (* 4 i))
                          (logior (ash (* 8 i) 8) (ash (+ (* 8 i) 4) 24))))
(wr "startR" (ash 200 12)) (wr "startW" (ash 1 29))
(tri 0 0 0 8 8 8)
(check "fog, table: (2,5)" (px 2 5) (rgb565 186 0 15))

;;; 7. dither ([MAME]: 4x4 matrix 0 8 2 10 / ..., R/B ((v << 1) - (v >> 4) + (v >> 7) + d) >> 4,
;;;    G ((v << 2) - (v >> 4) + (v >> 6) + d) >> 4): fastfill of (100, 100, 100)
(setup)
(wr "fbzMode" (logior (vd-set-field fbzMode rgb-write 0 1) (vd-set-field fbzMode dither 0 1)))
(wr "color1" #x646464) (wr "clipLeftRight" 64) (wr "clipLowYHighY" 32) (wr "fastfillCMD" 0)
(check "dither (0,0), d 0" (px 0 0) (logior (ash 12 11) (ash 24 5) 12))
(check "dither (1,0), d 8" (px 1 0) (logior (ash 12 11) (ash 25 5) 12))
(check "dither (0,1), d 12" (px 0 1) (logior (ash 12 11) (ash 25 5) 12))

;;; 8. swapbufferCMD: buffer 1 becomes the front; a fill of the back buffer lands in buffer 0
(wr "swapbufferCMD" 0)
(check "swap: front" (vd-front *vt*) 1)
(wr "fbzMode" (logior (vd-set-field fbzMode rgb-write 0 1) (vd-set-field fbzMode draw-buffer 0 1)))
(wr "color1" #xFF0000) (wr "fastfillCMD" 0)
(check "swap: back = buffer 0" (px 5 5 0) (rgb565 255 0 0))

;;; 9. Voodoo2 triangle setup unit (sSetupMode, sVx, sVy, sARGB, sBeginTriCMD, sDrawTriCMD),
;;;    2D BitBLT engine (rect fill + clip, screen-to-screen + chroma + XOR ROP, CPU-to-screen bltData),
;;;    chromaRange, clutData, intrCtrl/userIntrCMD, cmdFifoBump, and TMU multi-base / NCC tables
(with-model (voodoo)
  (feature-case
   (:setup
    ;; 9a. sBeginTriCMD / sDrawTriCMD: 4-vertex strip covering (0,0)-(8,8) with RGB setup
    (setup)
    (wr "fbzMode" (vd-set-field fbzMode rgb-write 0 1))
    (wr "sSetupMode" (vd-set-field sSetupMode setup-rgb 0 1))
    (wr "sVx" (f32-bits 0.0)) (wr "sVy" (f32-bits 0.0)) (wr "sARGB" #xFF00FF00) (wr "sBeginTriCMD" 0)
    (wr "sVx" (f32-bits 0.0)) (wr "sVy" (f32-bits 8.0)) (wr "sARGB" #xFF00FF00) (wr "sDrawTriCMD" 0)
    (wr "sVx" (f32-bits 8.0)) (wr "sVy" (f32-bits 0.0)) (wr "sARGB" #xFF00FF00) (wr "sDrawTriCMD" 0)
    (wr "sVx" (f32-bits 8.0)) (wr "sVy" (f32-bits 8.0)) (wr "sARGB" #xFF00FF00) (wr "sDrawTriCMD" 0)
    (check "sSetup strip tri 0 (2,2)" (px 2 2) (rgb565 0 255 0))
    (check "sSetup strip tri 1 (6,6)" (px 6 6) (rgb565 0 255 0))
    ;; backface culling: positive area culled when cull=1, cull-negative=0
    (setup)
    (wr "fbzMode" (vd-set-field fbzMode rgb-write 0 1))
    (wr "sSetupMode" (logior (vd-set-field sSetupMode setup-rgb 0 1) (vd-set-field sSetupMode cull 0 1)))
    (wr "sVx" (f32-bits 0.0)) (wr "sVy" (f32-bits 0.0)) (wr "sARGB" #xFFFF0000) (wr "sBeginTriCMD" 0)
    (wr "sVx" (f32-bits 8.0)) (wr "sVy" (f32-bits 0.0)) (wr "sARGB" #xFFFF0000) (wr "sDrawTriCMD" 0)
    (wr "sVx" (f32-bits 0.0)) (wr "sVy" (f32-bits 8.0)) (wr "sARGB" #xFFFF0000) (wr "sDrawTriCMD" 0)
    (check "sSetup cull skips positive area" (px 2 2) 0)

    ;; 9b. 2D BitBLT: rectangle fill with clip, screen-to-screen copy + src chroma key, CPU-to-screen
    (setup)
    (let ((stride (* 2 (vd-row-pixels *vt*))))
      (wr "bltSrcBaseAddr" 0)
      (wr "bltDstBaseAddr" 0)
      (wr "bltXYStrides" (logior stride (ash stride 16)))
      (wr "bltClipX" (logior (ash 2 16) 6))
      (wr "bltClipY" (logior (ash 2 16) 6))
      (wr "bltRop" #x000C) ; ROP0 = copy src
      (wr "bltColor" (rgb565 255 0 0))
      (wr "bltDstXY" (logior 0 (ash 0 16)))
      (wr "bltSize" (logior 7 (ash 7 16))) ; 8x8
      ;; op=2 (rect fill), clip enable (bit 16), launch (bit 31)
      (wr "bltCommand" (logior 2 (ash 1 16) (ash 1 31)))
      (check "blt fill inside clip (3,3)" (px 3 3) (rgb565 255 0 0))
      (check "blt fill outside clip (1,1)" (px 1 1) 0)
      ;; screen-to-screen copy from (2,2) to (10,2), size 4x4, with src chroma skipping black (#x0000)
      (wr "bltSrcChromaRange" 0) ; min=0, max=0
      (wr "bltRop" (logior #xC (ash #xA 8))) ; ROP0=copy, ROP2(src hit)=keep dst
      (wr "bltSrcXY" (logior 1 (ash 1 16)))
      (wr "bltDstXY" (logior 10 (ash 1 16)))
      (wr "bltSize" (logior 3 (ash 3 16)))
      (wr "bltCommand" (logior 0 (ash 1 10) (ash 1 31)))
      (check "blt s2s copied (11,2)" (px 11 2) (rgb565 255 0 0))
      (check "blt s2s chroma kept (10,1)" (px 10 1) 0)
      ;; CPU-to-screen BLT: 2x1 pixels at (20,0) via bltData
      (wr "bltRop" #x000C)
      (wr "bltDstXY" (logior 20 (ash 0 16)))
      (wr "bltSize" (logior 1 (ash 0 16)))
      (wr "bltCommand" (logior 1 (ash 1 31)))
      (wr "bltData" (logior (rgb565 0 0 255) (ash (rgb565 0 255 0) 16)))
      (check "blt cpu2s px 0 (20,0)" (px 20 0) (rgb565 0 0 255))
      (check "blt cpu2s px 1 (21,0)" (px 21 0) (rgb565 0 255 0)))

    ;; 9c. chromaRange: red in [100, 200] inclusive rejected, red 240 drawn
    (setup)
    (wr "fbzMode" (logior (vd-set-field fbzMode rgb-write 0 1) (vd-set-field fbzMode chroma 0 1)))
    (wr "chromaKey" (ash 100 16))
    (wr "chromaRange" (logior (ash 1 28) (ash 200 16) #x00FFFF))
    (wr "startR" (ash 150 12)) (tri 0 0 0 4 4 4)
    (check "chromaRange rejects R=150" (px 1 2) 0)
    (wr "startR" (ash 240 12)) (tri 0 0 0 4 4 4)
    (check "chromaRange passes R=240" (px 1 2) (rgb565 240 0 0))

    ;; 9d. clutData, intrCtrl/userIntrCMD, cmdFifoBump, and TMU nccTable0
    (wr "clutData" (logior (ash 5 24) #x123456))
    (check "clutData[5]" (aref (vd-clut *vt*) 5) #x123456)
    (wr "intrCtrl" (ash 1 5)) ; enable user interrupt
    (wr "userIntrCMD" (logior 1 (ash #x42 2)))
    (let ((ic (aref (vd-reg *vt*) (ash (vd-reg-address "intrCtrl") -2))))
      (check "userIntrCMD gen bit" (ldb (byte 1 11) ic) 1)
      (check "userIntrCMD tag" (ldb (byte 8 12) ic) #x42)
      (check "userIntrCMD active-low pin" (ldb (byte 1 31) ic) 0))
    (wr "cmdFifoDepth" 10)
    (wr "cmdFifoBump" 7)
    (check "cmdFifoBump adds to depth" (aref (vd-reg *vt*) (ash (vd-reg-address "cmdFifoDepth") -2)) 17)
    (vd-write *vt* (+ (ash 2 10) (vd-reg-address "nccTable0") 4) #xCAFEBABE)
    (check "nccTable0 word 1 on TMU0" (aref (vd-treg *vt*) (+ (ash (vd-reg-address "nccTable0") -2) 1)) #xCAFEBABE))
   (t nil)))

;;; 10. DEFTEXFMT-derived decoders and compare mask
(check "tex-bpp 0/10" (+ (* 10 (vd-tex-bpp 0)) (vd-tex-bpp 10)) 12)
(check "expand565 #xF800" (vd-expand565 #xF800) #xFFFF0000)
(check "compare mask 0..7"
       (let ((m 0))
         (dotimes (f 8 m)
           (when (vd-compare f 1 2) (setq m (logior m (ash 1 f))))
           (when (vd-compare f 2 2) (setq m (logior m (ash 1 (+ f 8)))))
           (when (vd-compare f 3 2) (setq m (logior m (ash 1 (+ f 16)))))))
       #xF0CCAA)

;;; the abstract state's view of the last writes
(let ((gfx (vd-gfx *vt*)))
  (format t "gfx: draws ~D, clears ~D, flips ~D, stages ~D, fog source ~D, dither rule ~D~%"
          (gs draw serial) (gs clear serial) (gs flip serial) (gs stage count) (gs fog source) (gs raster dither-rule)))
(format t "refused: ~S~%" (vd-refused-what *vt*))
(format t "failures: ~D~%" *vt-fail*)
