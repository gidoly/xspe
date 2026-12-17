;; The 2D engine's blit (src/dev/gpu/nvgpu/blit.lisp) on hand-built pushbuffers. Each case (BLIT ADDR WORDS PAIRS...)
;; writes its 2D registers (each (method value)), the last the start (#x237), then prints WORDS words of the
;; destination at ADDR. The lines before "kit:" are those that f2ref.c prints from ScarletNX's fermi2d.c and
;; fermi2d_ref.c for the same words (maxwell_blit2d_scarletnx); the rest are this test's own.

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defconstant +guest+ #x1000000000)
(defconstant +opb+ #x2000)
(defconstant +done+ #x8000)
(maxwell-reset)
(gmmu-map 0 +guest+ #x100000 0)
(defun gput (gva v) (wmem-write 32 (gmmu-translate gva) v))
(defun gget (gva) (wmem-read 32 (gmmu-translate gva)))
(defvar *opb* +opb+)
(defvar *runs* 0)
(defvar *words* nil)
(defun w (&rest ws) (setq *words* (append *words* ws)))
(defun h (mode sub m n) (pb-header mode sub m n))
(defconstant +ch+ 23)
(defun run ()
  (setq *runs* (+ *runs* 1))
  (w (h 1 0 4 4) 0 +done+ *runs* (logior 2 (ash 1 24)))
  (let ((va *opb*) (n (length *words*)))
    (loop for x in *words* for i from 0 do (gput (+ va (* 4 i)) x))
    (setq *opb* (+ *opb* (* 4 n)) *words* nil)
    (maxwell-submit-begin +ch+ 1 0 +no-syncpt+ 0)
    (maxwell-submit-entry (logior va (ash n 42)))
    (maxwell-run 0)))

;;; the sources: 16 KiB of bytes (i * 37 + 11) mod 256 at #x10000; 1 KiB of floats at #x20000, the 16 of *FLOATS*
;;; again and again (f2ref.c writes the same)
(defparameter *floats*
  '(#x3F800000 #xBF000000 #x3EAAAAAB #x477FE000 #x47800000 #x33800000 #x33000000 #x387FC000
    #x7F800000 #xC2F6E979 #x3DCCCCCD #x40490FDB #x00000001 #x80000000 #x3F7FF000 #x3F801000))
(dotimes (k 4096)
  (let ((b (lambda (i) (logand (+ (* i 37) 11) 255))) (i (* 4 k)))
    (gput (+ #x10000 i) (logior (funcall b i) (ash (funcall b (+ i 1)) 8) (ash (funcall b (+ i 2)) 16)
                                (ash (funcall b (+ i 3)) 24)))))
(dotimes (k 256) (gput (+ #x20000 (* 4 k)) (nth (mod k 16) *floats*)))

;;; the 2D class on subchannel 3, as NVN binds it
(w (h 1 3 0 1) #x902D)
(run)

(defvar *case* 0)
(defmacro blit (addr n &rest pairs)
  `(progn
     (dolist (p ',pairs) (w (h 1 3 (first p) 1) (second p)))
     (run)
     (setq *case* (+ *case* 1))
     (format t "case ~D:" *case*)
     (dotimes (k ,n)
       (when (= (mod k 8) 0) (terpri))
       (format t " ~8,'0X" (gget (+ ,addr (* 4 k)))))
     (terpri)))

;;; the registers: SET_DST_FORMAT #x80, _MEMORY_LAYOUT #x81 (1 pitch), _BLOCK_SIZE #x82 (height 6:4, depth 10:8),
;;; _DEPTH #x83, _LAYER #x84, _PITCH #x85, _WIDTH #x86, _HEIGHT #x87, _OFFSET_UPPER #x88, _LOWER #x89; SET_SRC_*
;;; #x8C to #x95 the same (no layer); the sample mode #x223 (origin bit 0: 1 corner); the destination rectangle
;;; #x22C to #x22F; DU_DX #x230 (fraction) #x231 (integer), DV_DY #x232 #x233, SRC_X0 #x234 #x235, SRC_Y0 #x236 and
;;; the start #x237

;;; the cases {
;; 1: pitch to pitch, A8B8G8R8 (#xD5), one to one: the destination 32 x 16 (pitch 128) at #x40000, its rectangle
;; 4 2 20 10 from source pixel 10 5 (the source 64 x 64, pitch 256)
(blit #x40000 512 (#x80 #xD5) (#x81 1) (#x83 1) (#x84 0) (#x85 128) (#x86 32) (#x87 16) (#x88 0) (#x89 #x40000)
      (#x8C #xD5) (#x8D 1) (#x8F 1) (#x91 256) (#x92 64) (#x93 64) (#x94 0) (#x95 #x10000)
      (#x223 0) (#x22C 4) (#x22D 2) (#x22E 20) (#x22F 10)
      (#x230 0) (#x231 1) (#x232 0) (#x233 1) (#x234 0) (#x235 10) (#x236 0) (#x237 5))
;; 2: scaled, the corner origin: DU_DX 2.5, DV_DY 0.75, from 1.25 3.5; the rectangle -3 0 19 16 (cut to 0..15)
(blit #x48000 512 (#x80 #xD5) (#x81 1) (#x83 1) (#x84 0) (#x85 128) (#x86 32) (#x87 16) (#x88 0) (#x89 #x48000)
      (#x223 1) (#x22C #xFFFFFFFD) (#x22D 0) (#x22E 19) (#x22F 16)
      (#x230 #x80000000) (#x231 2) (#x232 #xC0000000) (#x233 0) (#x234 #x40000000) (#x235 1) (#x236 #x80000000)
      (#x237 3))
;; 3: pitch to block linear, a 2D array's layer 2: 40 x 20 pixels, blocks two GOBs high, at #x50000; the layer at
;; #x50000 + 192 x 32 x 2 = #x53000 (rows of 160 bytes cut up to 192, 20 rows cut up to 32)
(blit #x53000 1536 (#x80 #xD5) (#x81 0) (#x82 #x10) (#x83 1) (#x84 2) (#x85 0) (#x86 40) (#x87 20) (#x88 0)
      (#x89 #x50000) (#x223 0) (#x22C 0) (#x22D 0) (#x22E 40) (#x22F 20)
      (#x230 0) (#x231 1) (#x232 0) (#x233 1) (#x234 0) (#x235 0) (#x236 0) (#x237 0))
;; 4: block linear to block linear: case 3's layer (its plane at #x53000) to slice 3 of a 3D surface 16 x 8 x 4, in
;; blocks one GOB high and two slices deep, at #x60000; half the size, from 8 4
(blit #x60000 512 (#x80 #xD5) (#x81 0) (#x82 #x100) (#x83 4) (#x84 3) (#x86 16) (#x87 8) (#x88 0) (#x89 #x60000)
      (#x8C #xD5) (#x8D 0) (#x8E #x10) (#x8F 1) (#x92 40) (#x93 20) (#x94 0) (#x95 #x53000)
      (#x22C 0) (#x22D 0) (#x22E 16) (#x22F 8)
      (#x230 #x80000000) (#x231 1) (#x232 #x80000000) (#x233 1) (#x234 0) (#x235 8) (#x236 0) (#x237 4))
;; 5: RGBA32F (#xC0) to RGBA16F (#xCA), one to one: 16 x 4 floats (pitch 256) to #x70000 (pitch 128)
(blit #x70000 128 (#x80 #xCA) (#x81 1) (#x83 1) (#x84 0) (#x85 128) (#x86 16) (#x87 4) (#x88 0) (#x89 #x70000)
      (#x8C #xC0) (#x8D 1) (#x8F 1) (#x91 256) (#x92 16) (#x93 4) (#x94 0) (#x95 #x20000)
      (#x22C 0) (#x22D 0) (#x22E 16) (#x22F 4)
      (#x230 0) (#x231 1) (#x232 0) (#x233 1) (#x234 0) (#x235 0) (#x236 0) (#x237 0))
;; 6: R32F (#xE5) to RG16F (#xDE): one component in, two out (the second 0); 64 x 4 to #x72000 (pitch 256)
(blit #x72000 256 (#x80 #xDE) (#x81 1) (#x85 256) (#x86 64) (#x87 4) (#x89 #x72000)
      (#x8C #xE5) (#x91 256) (#x92 64) (#x93 4) (#x95 #x20000)
      (#x22C 0) (#x22D 0) (#x22E 64) (#x22F 4) (#x237 0))
;; 7: RGBX16F (#xCE) to RGBA32F (#xC0): case 5's halves back, the padding's alpha 1; to #x74000 (pitch 256)
(blit #x74000 256 (#x80 #xC0) (#x81 1) (#x85 256) (#x86 16) (#x87 4) (#x89 #x74000)
      (#x8C #xCE) (#x91 128) (#x92 16) (#x93 4) (#x95 #x70000)
      (#x22C 0) (#x22D 0) (#x22E 16) (#x22F 4) (#x237 0))
;;; }

;;; past ScarletNX's lines: what only the kit has. Formats that differ and are not both float formats (A8B8G8R8 to
;;; A8R8G8B8, which ScarletNX's renderer converts in a shader): each pixel through its canonical value; the source's
;;; bytes 0B 30 55 7A (R G B A) become the word 7A0B3055. A step of 256 pixels: refused. The bilinear filter: said
;;; once, the nearest pixel taken.
(format t "kit:~%")
(blit #x76000 4 (#x80 #xCF) (#x81 1) (#x85 128) (#x86 32) (#x87 16) (#x89 #x76000)
      (#x8C #xD5) (#x91 256) (#x92 64) (#x93 64) (#x95 #x10000) (#x22E 4) (#x22F 1) (#x237 0))
(blit #x76000 4 (#x80 #xD5) (#x231 256) (#x237 0))
(blit #x76000 4 (#x231 1) (#x223 #x10) (#x237 0))
;;; the conversions declared at build time (blit.lisp, DEFINE-MX-BLIT-CONVERSIONS), 4 pixels of row 0 each, to
;;; #x78000 (pitch 128), worked out by hand:
;;; 11: RGBA32F to A8B8G8R8, the floats 1, -0.5, 1/3, 65504 | 65536, 2^-24, 2^-25, 2^-14 | +inf, -123.456, 0.1, pi |
;;;     a denormal, -0, 0.99998474, 1.0001221: each to the nearest step of 255, saturated: FF 00 55 FF | FF 00 00 00 |
;;;     FF 00 1A FF (0.1 * 255 is 25.5 in single precision, to even 26) | 00 00 FF FF: FF5500FF 000000FF FF1A00FF
;;;     FFFF0000
(defmacro cv (dst src saddr spitch)
  `(blit #x78000 4 (#x80 ,dst) (#x81 1) (#x85 128) (#x86 32) (#x87 16) (#x88 0) (#x89 #x78000)
         (#x8C ,src) (#x8D 1) (#x91 ,spitch) (#x92 16) (#x93 16) (#x94 0) (#x95 ,saddr)
         (#x22C 0) (#x22D 0) (#x22E 4) (#x22F 1) (#x230 0) (#x231 1) (#x232 0) (#x233 1)
         (#x234 0) (#x235 0) (#x236 0) (#x237 0)))
(cv #xD5 #xC0 #x20000 256)
;;; 12: A8B8G8R8 to R5G6B5, the source bytes 0B 30 55 7A, 9F C4 E9 0E: R 11 * 31 / 255 = 1.34 -> 1, G 48 * 63 / 255
;;;     = 11.86 -> 12, B 85 * 31 / 255 = 10.33 -> 10: #x098A; R 159 -> 19, G 196 -> 48, B 233 -> 28: #x9E1C. Two
;;;     pixels a word: 9E1C098A, then the next two
(cv #xE8 #xD5 #x10000 256)
;;; 13: A8B8G8R8 to X8R8G8B8: the alpha lands in the X padding, as in case 8: 7A0B3055 ...; 14: to O8R8G8B8, whose
;;;     padding is written ones: FF0B3055 ...; 15: X8B8G8R8 to A8B8G8R8: the source's padding reads as alpha 1:
;;;     FF55300B ...
(cv #xE6 #xD5 #x10000 256)
(cv #xFE #xD5 #x10000 256)
(cv #xD5 #xF9 #x10000 256)
;;; 16: AY8 (#x1D) has no texel format (and no size: the colour formats' codes have no #x1D): refused, counted, said
;;;     once; nothing written (15's words stay)
(cv #xD5 #x1D #x10000 256)
(format t "blits ~D, pixels ~D, unconverted ~D, refused ~D, unrun ~D~%" *mx-blits* *mx-blit-pixels*
        *mx-blits-unconverted* *mx-refused* *mx-unrun*)
