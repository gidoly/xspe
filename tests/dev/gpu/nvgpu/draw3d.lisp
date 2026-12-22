;; The 3D engine's draws and clears (src/dev/gpu/nvgpu/draw.lisp) on hand-built pushbuffers: the abstract state of
;; each event, then the draws' and clears' own values. The state's lines ("rt", "zt", "vp", "sc", "rs", "ds", "st",
;; "bl", "vx", "ix", "pg") are those that dsref.c prints from ScarletNX's draw_state.c for the same register words
;; (maxwell_draw3d_scarletnx); the lines of the events and the counts are this test's own, each worked out from the
;; class header ([OPENGPUDOC] clb197.h) in the comments.

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defconstant +guest+ #x1000000000)
(defconstant +opb+ #x2000)
(defconstant +done+ #x8000)
(maxwell-reset)
(gmmu-map 0 +guest+ #x10000 0)
(defun gput (gva v) (wmem-write 32 (gmmu-translate gva) v))
(defvar *opb* +opb+)
(defvar *runs* 0)
(defvar *words* nil)
(defun w (&rest ws) (setq *words* (append *words* ws)))
(defun h (mode sub m n) (pb-header mode sub m n))
(defconstant +ch+ 22)
(defun run ()
  (setq *runs* (+ *runs* 1))
  (w (h 1 0 4 4) 0 +done+ *runs* (logior 2 (ash 1 24)))
  (let ((va *opb*) (n (length *words*)))
    (loop for x in *words* for i from 0 do (gput (+ va (* 4 i)) x))
    (setq *opb* (+ *opb* (* 4 n)) *words* nil)
    (maxwell-submit-begin +ch+ 1 0 +no-syncpt+ 0)
    (maxwell-submit-entry (logior va (ash n 42)))
    (maxwell-run 0)))
;; the register words of a case: each (method value) as a header of its own on subchannel 0 (the 3D class)
(defun regs (pairs) (dolist (p pairs) (w (h 1 0 (first p) 1) (second p))))

;;; each event's state between "state {" and "}" (floats as their bits; a format as the GPU's code of its texel
;;; format, MX-TEXFMT-GPU). The lines that do not start with "x" are
;;; those that dsref.c prints from ScarletNX's draw_state.c for the same register words; the "x" lines are fields that
;;; ScarletNX's draw state does not hold (it takes them elsewhere, or not at all)
(defun fb (x) (f32-bits x))
(defun state-lines ()
  (let ((gfx *mx-gfx*))
    (format t "state {~%rt ~D~%" (gs color-target count))
    (dotimes (i (gs color-target count))
      (format t "rt ~D fmt ~X addr ~X pitch ~D layout ~D tile ~X~%" i (mx-texfmt-gpu (gs color-target i format)) (gs attachment i address)
              (gs attachment i pitch) (gs attachment i layout) (gs attachment i tile-mode)))
    (format t "zt fmt ~X addr ~X pitch ~D tile ~X~%" (mx-texfmt-gpu (gs depth-target format)) (gs depth-attachment address)
            (gs depth-attachment pitch) (gs depth-attachment tile-mode))
    (format t "x zt stencil ~X pass ~D ~D ~D ~D ~D~%" (mx-texfmt-gpu (gs depth-target stencil-format)) (gs pass x) (gs pass y)
            (gs pass width) (gs pass height) (gs pass layers))
    (dotimes (j 2)
      (format t "vp ~D ~X ~X ~X ~X ~X ~X~%" j (fb (gs viewport j x)) (fb (gs viewport j y)) (fb (gs viewport j width))
              (fb (gs viewport j height)) (fb (gs viewport j min-depth)) (fb (gs viewport j max-depth)))
      (format t "sc ~D ~D ~D ~D ~D~%" j (gs scissor j x) (gs scissor j y) (gs scissor j width) (gs scissor j height)))
    (format t "rs discard ~D clamp ~D clip ~D cull ~D front ~D poly ~D line ~X prov ~D neg1 ~D origin ~D ~D~%"
            (gs raster discard) (gs raster depth-clamp) (gs raster depth-clip) (gs raster cull-mode)
            (gs raster front-face) (gs raster polygon-mode-front) (fb (gs raster line-width))
            (gs raster provoking-vertex) (gs raster depth-negative-one)
            (gs coordinates origin-bottom) (gs coordinates origin-height))
    (format t "x rs back ~D point ~X~%" (gs raster polygon-mode-back) (fb (gs raster point-size)))
    (format t "rs bias ~D ~X ~X ~X samples ~D mask ~X a2c ~D a2o ~D~%" (gs depth-bias enable)
            (fb (gs depth-bias constant)) (fb (gs depth-bias slope)) (fb (gs depth-bias clamp)) (gs multisample samples)
            (gs multisample sample-mask) (gs multisample alpha-to-coverage) (gs multisample alpha-to-one))
    (format t "ds test ~D write ~D cmp ~D alpha ~D ~D ~X~%" (gs depth test) (gs depth write) (gs depth compare)
            (gs alpha-test enable) (gs alpha-test compare) (fb (gs alpha-test reference)))
    (format t "x ds bounds ~D ~X ~X~%" (gs depth bounds-test) (fb (gs depth bounds-min)) (fb (gs depth bounds-max)))
    (format t "st ~D" (gs stencil test))
    (dotimes (f 2)
      (format t " | ~D ~D ~D ~D ~X ~X ~X" (gs stencil-face f fail-op) (gs stencil-face f depth-fail-op)
              (gs stencil-face f pass-op) (gs stencil-face f compare) (gs stencil-face f reference)
              (gs stencil-face f compare-mask) (gs stencil-face f write-mask)))
    (terpri)
    (dotimes (i 3)
      (format t "bl ~D ~D ~D ~D ~D ~D ~D ~D mask ~X~%" i (gs blend i enable) (gs blend i color-op) (gs blend i src-color)
              (gs blend i dst-color) (gs blend i alpha-op) (gs blend i src-alpha) (gs blend i dst-alpha)
              (gs blend i write-mask)))
    (format t "bl const ~X ~X ~X ~X logic ~D ~D~%" (fb (gs blend-constant r)) (fb (gs blend-constant g))
            (fb (gs blend-constant b)) (fb (gs blend-constant a)) (gs logic-op enable) (gs logic-op op))
    (format t "vx ~D" (gs vertex-binding count))
    (dotimes (s 2)
      (format t " | ~D ~D ~D ~X ~D" (gs vertex-binding s stride) (gs vertex-binding s input-rate)
              (gs vertex-binding s divisor) (gs vertex-buffer s address) (gs vertex-buffer s size)))
    (dotimes (i 3)
      (format t " | ~D ~D ~X ~D" (gs vertex-attribute i enable) (gs vertex-attribute i binding)
              (mx-texfmt-gpu (gs vertex-attribute i format)) (gs vertex-attribute i offset)))
    (terpri)
    (format t "ix ~X ~D ~D restart ~D ~X patch ~D~%" (gs index address) (gs index size) (gs index type)
            (gs primitive restart) (gs primitive restart-index) (gs primitive patch-points))
    (format t "pg ~X ~X~%}~%" (gs program (gfx-code shade-stage vertex) identity) (gs program (gfx-code shade-stage fragment) identity))))

(defvar *state* t)                      ; print the state lines at the next event
(defun mx-event (ch kind)
  (let ((gfx *mx-gfx*))
    (cond ((= kind +mx-event-draw+)
           (format t "draw ch ~D kind ~D count ~D instances ~D first ~D voff ~D finst ~D topology ~D~%" ch
                   (gs draw kind) (gs draw count) (gs draw instances) (gs draw first) (gs draw vertex-offset)
                   (gs draw first-instance) (gs primitive topology)))
          ((= kind +mx-event-clear+)
           (format t "clear ch ~D aspects ~D att ~D mask ~X smask ~X layer ~D rgba ~X ~X ~X ~X depth ~X stencil ~X rect ~D ~D ~D ~D~%" ch
                   (gs clear aspects) (gs clear attachment) (gs clear write-mask) (gs clear stencil-mask)
                   (gs clear layer) (fb (gs clear r)) (fb (gs clear g)) (fb (gs clear b)) (fb (gs clear a))
                   (fb (gs clear depth)) (gs clear stencil) (gs clear x) (gs clear y) (gs clear width)
                   (gs clear height)))))
  (when *state* (state-lines) (setq *state* nil)))

;;; the classes on subchannels 0-4, as NVN binds them; the channel's 3D defaults
(mx-3d-reset +ch+)
(w (h 1 0 0 1) #xB197)
(run)

;;; case 1 (the words dsref.c's case 1 has):
;;;   SET_CT_SELECT #x487: 2 targets, slot 0 takes target registers 1, slot 1 takes 0 (bits 6:4 = 1, 9:7 = 0)
;;;   target 1 (#x210..): A8B8G8R8 (#xD5) block linear, 4 GOBs high (#x20 = block-height 2), 1280 x 720 at #x1_0010_0000
;;;   target 0 (#x200..): R32F (#xE5) pitch linear (bit 12), 4096 bytes a row, 2 layers, at #x2000_0000
;;;   the depth target (#x3F8..): Z24S8 (#x14), blocks 8 GOBs high (#x30), 1280 wide, on (#x54E)
;;;   the surface clip 1280 x 720; viewport 0: scale 640, -360, 0.5, offset 640, 360, 0.5, z from 0 (#x35F = 1)
;;;   and its swizzle +x -y +z +w (#x6420 with y NEG_Y 3: #x6430); viewport 1: scale 100 50 1, offset 300 200 0
;;;   scissor 0 on: x 10..100, y 20..200; cull back faces; CCW front; filled; the depth bias of filled
;;;   polygons on, 2.0, slope 1.5, clamp 0.25; 4x2 samples, sample mask #x00FF in each pixel; alpha to coverage
(defparameter *case1*
  '((#x487 #x00000012)
    (#x210 #x01) (#x211 #x00100000) (#x212 1280) (#x213 720) (#x214 #xD5) (#x215 #x20) (#x216 1)
    (#x200 #x00) (#x201 #x20000000) (#x202 4096) (#x203 256) (#x204 #xE5) (#x205 #x1000) (#x206 2)
    (#x3F8 #x00) (#x3F9 #x30000000) (#x3FA #x14) (#x3FB #x30) (#x48A 1280) (#x48B 720) (#x48C #x10001) (#x54E 1)
    (#x3FD #x05000000) (#x3FE #x02D00000)
    (#x64B 1) (#x35F 1)
    (#x280 #x44200000) (#x281 #xC3B40000) (#x282 #x3F000000) (#x283 #x44200000) (#x284 #x43B40000) (#x285 #x3F000000)
    (#x286 #x6430)
    (#x288 #x42C80000) (#x289 #x42480000) (#x28A #x3F800000) (#x28B #x43960000) (#x28C #x43480000) (#x28D 0)
    (#x380 1) (#x381 #x0064000A) (#x382 #x00C80014)
    (#x646 1) (#x648 #x405) (#x647 #x901) (#x36B #x1B02) (#x36C #x1B01)
    (#x372 1) (#x56F #x40000000) (#x55B #x3FC00000) (#x61F #x3E800000)
    (#x574 3) (#x3EF #xFF) (#x3F0 #xFF) (#x3F1 #xFF) (#x3F2 #xFF) (#x54F 1)))
;;;   the depth test on, its write on, GL LEQUAL (#x203); bounds on, 0.25 to 0.75; the alpha test on, D3D GREATER (5),
;;;   0.5; the stencil test on, two-sided: front fail D3D KEEP (1), zfail GL INCR (#x8507), zpass D3D REPLACE (3),
;;;   GL EQUAL (#x202), ref #x80, func mask #x0F, mask #xF0; back GL ZERO (0), D3D DECRSAT (5), GL INVERT (#x150A),
;;;   D3D NOTEQUAL (6), ref 1, masks #xFF #x3C
;;;   blending: per target (#x4B9), target 0 on: GL ADD, GL SRC_ALPHA, GL ONE_MINUS_SRC_ALPHA, alpha 0 (the colour's);
;;;   target 1 off, D3D REVSUBTRACT, D3D ONE, D3D ZERO, alpha D3D MAX, D3D DESTALPHA, D3D INVDESTALPHA; target 2's
;;;   alpha factor GL CONSTANT_ALPHA (#xC003); colour writes R G B on target 0, A on target 1; the blend constant
;;;   0.25 0.5 0.75 1.0; the logic operation on, XOR (#x1506)
;;;   (target 2's colour write #x1111 too, which xspe's reset and ScarletNX's differ in: maxwell_reset)
;;;   streams 0 and 1 on: stride 32 and 8 (bit 12 the enable), at #x3_0000_0000 to #x3_0000_FFFF and #x4000 to
;;;   #x40FF, stream 1 per instance, divisor 2; attributes 0 and 1 active from stream 0 (offset 0, R32_G32_B32 float:
;;;   size 2, type 7; offset 12, A8B8G8R8 unorm with R and B swapped), attribute 2 from stream 1, R32 float
;;;   (#x458 to #x45A: the stream in bits 4:0, the offset in 20:7, the size in 26:21, the type in 29:27, R and B
;;;   swapped in 31)
;;;   the index buffer at #x5000..#x5FFF, 2-byte indices; restart on at #xFFFF; patches of 3
;;;   the programs: the region at #x8_0000_0000, slot 1 (vertex) at #x100 on, slot 5 (pixel) at #x900 on
(defparameter *case2*
  '((#x4B3 1) (#x4BA 1) (#x4C3 #x203) (#x66F 1) (#x3E7 #x3E800000) (#x3E8 #x3F400000)
    (#x4BB 1) (#x4C5 5) (#x4C4 #x3F000000)
    (#x4E0 1) (#x565 1) (#x4E1 1) (#x4E2 #x8507) (#x4E3 3) (#x4E4 #x202) (#x4E5 #x80) (#x4E6 #x0F) (#x4E7 #xF0)
    (#x566 0) (#x567 5) (#x568 #x150A) (#x569 6) (#x3D5 1) (#x3D7 #xFF) (#x3D6 #x3C)
    (#x4B9 1) (#x4D8 1) (#x4D9 0)
    (#x781 #x8006) (#x782 #x4302) (#x783 #x4303) (#x784 0) (#x785 0) (#x786 0)
    (#x789 3) (#x78A 2) (#x78B 1) (#x78C 5) (#x78D 7) (#x78E 8)
    (#x795 #xC003)
    (#x680 #x0111) (#x681 #x1000) (#x682 #x1111)
    (#x4C7 #x3E800000) (#x4C8 #x3F000000) (#x4C9 #x3F400000) (#x4CA #x3F800000) (#x671 1) (#x672 #x1506)
    (#x700 #x1020) (#x701 3) (#x702 0) (#x7C0 3) (#x7C1 #xFFFF)
    (#x704 #x1008) (#x705 0) (#x706 #x4000) (#x7C2 0) (#x7C3 #x40FF) (#x621 1) (#x707 2)
    (#x458 #x38400000)
    (#x459 #x95E00600)
    (#x45A #x3A400001)
    (#x5F2 0) (#x5F3 #x5000) (#x5F4 0) (#x5F5 #x5FFF) (#x5F6 1) (#x591 1) (#x592 #xFFFF) (#x373 3)
    (#x582 8) (#x583 0) (#x810 #x11) (#x811 #x100) (#x850 #x51) (#x851 #x900)))

(regs *case1*)
(regs *case2*)
;; a draw: BEGIN triangles (4), instance FIRST; 6 vertices from 3; END
(w (h 1 0 #x586 1) 4 (h 1 0 #x35D 1) 3 (h 1 0 #x35E 1) 6 (h 1 0 #x585 1) 0)
(run)

;;; the draws: an instanced run (BEGIN SUBSEQUENT twice: instances 1 and 2, the base instance 10 added); an indexed
;;; END (DRAW_INDEX_BUFFER 12 from 5, base vertex -2), whose count END then clears; the next END draws vertices again
(w (h 1 0 #x50E 1) 10)
(w (h 1 0 #x586 1) (logior 5 (ash 1 26)) (h 1 0 #x585 1) 0)
(w (h 1 0 #x586 1) (logior 5 (ash 1 26)) (h 1 0 #x585 1) 0)
(w (h 1 0 #x50D 1) #xFFFFFFFE (h 1 0 #x5F7 1) 5 (h 1 0 #x5F8 1) 12)
(w (h 1 0 #x586 1) 4 (h 1 0 #x585 1) 0 (h 1 0 #x585 1) 0)
;; the one-method draws: vertex array FIRST (start 7, 9 vertices, lines 1), SUBSEQUENT; index buffer 16 FIRST (first 2,
;; 30 indices, strip 5), index buffer 8 SUBSEQUENT
(w (h 1 0 #x485 1) (logior 7 (ash 9 16) (ash 1 28)) (h 1 0 #x486 1) (logior 7 (ash 9 16) (ash 1 28)))
(w (h 1 0 #x5FA 1) (logior 2 (ash 30 16) (ash 5 28)) (h 1 0 #x5FE 1) (logior 2 (ash 30 16) (ash 5 28)))
;; the separate topology: LEGACY_TRIANGLEFAN_IMM (#x1017) in place of BEGIN's points; then off again
(w (h 1 0 #x652 1) 1 (h 1 0 #x65C 1) #x1017 (h 1 0 #x586 1) 0 (h 1 0 #x585 1) 0)
(w (h 1 0 #x652 1) 0 (h 1 0 #x586 1) 0 (h 1 0 #x585 1) 0)
(run)

;;; the clears. Colour slot 1, R and A (bits 2 and 5), cut by the clear rectangle (16..1000, 8..600) and scissor 0
;;; (10..100, 20..200): 16..100, 20..200; the colour 1.0 0.5 0.25 0.0
(w (h 1 0 #x360 4) #x3F800000 #x3F000000 #x3E800000 0 (h 1 0 #x35B 1) #x03E80010 (h 1 0 #x35C 1) #x02580008
   (h 1 0 #x43E 1) #x110 (h 1 0 #x674 1) (logior 4 32 (ash 1 6)))
;; depth and stencil, viewport 0's clip (x 0 width 640, y 100 height 50) only: 0..640, 100..150; depth 0.5, stencil #x7F
(w (h 1 0 #x364 1) #x3F000000 (h 1 0 #x368 1) #x7F (h 1 0 #x300 1) #x02800000 (h 1 0 #x301 1) #x00320064
   (h 1 0 #x43E 1) #x1000 (h 1 0 #x674 1) 3)
;; no control: the surface clip, colour slot 0 all four channels; then RESPECT_STENCIL_MASK (#x43E = 1) with mask #x3C and 0
(w (h 1 0 #x43E 1) 0 (h 1 0 #x674 1) #x3C
   (h 1 0 #x4E7 1) #x3C (h 1 0 #x43E 1) 1 (h 1 0 #x674 1) (logior 2 (ash 2 10))
   (h 1 0 #x4E7 1) 0 (h 1 0 #x674 1) (logior 2 (ash 2 10))
   (h 1 0 #x43E 1) 0 (h 1 0 #x4E7 1) #xF0)
(run)

;;; the render enable: never (override 2), so no event; then conditional on the report at #x6000: its two words
;;; both set draws, one of them 0 does not; always (override 1) draws
(gput #x6000 1) (gput #x6004 0)
(w (h 1 0 #x651 1) 2 (h 1 0 #x485 1) (ash 3 16) (h 1 0 #x674 1) #x3C)
(w (h 1 0 #x651 1) 0 (h 1 0 #x554 1) 0 (h 1 0 #x555 1) #x6000 (h 1 0 #x556 1) 2 (h 1 0 #x485 1) (ash 4 16))
(run)
(gput #x6004 1)
(w (h 1 0 #x485 1) (ash 5 16) (h 1 0 #x556 1) 0 (h 1 0 #x485 1) (ash 6 16) (h 1 0 #x651 1) 1 (h 1 0 #x485 1) (ash 7 16))
(run)

;;; what the abstract state has no place for, and values no header names: each counted and said once (with the value
;;; in effect). A depth function #x99 (always), a stencil op #x99 (zero), a blend factor #x4310 (one), a blend op
;;; #x99 (add), a topology #xFF (triangle-list), slot 0 (VertexA) on, attribute 20 active, a swizzle +y +x, a clear of
;;; layer 1
(setq *state* t)
(w (h 1 0 #x4C3 1) #x99 (h 1 0 #x4E1 1) #x99 (h 1 0 #x781 1) #x99 (h 1 0 #x782 1) #x4310 (h 1 0 #x800 1) 1
   (h 1 0 #x46C 1) 0 (h 1 0 #x286 1) #x6402
   (h 1 0 #x586 1) #xFF (h 1 0 #x35D 1) 0 (h 1 0 #x35E 1) 3 (h 1 0 #x585 1) 0
   (h 1 0 #x674 1) (logior #x3C (ash 1 10)))
(run)

;;; SET_PRIMITIVE_TOPOLOGY #x99 (no header value) with SET_PRIMITIVE_TOPOLOGY_CONTROL on (#x652 = 1) and BEGIN
;;; points (#x586 = 0): falls back to BEGIN's topology (point-list), not triangle-list; then off again
(w (h 1 0 #x652 1) 1 (h 1 0 #x65C 1) #x99 (h 1 0 #x586 1) 0 (h 1 0 #x585 1) 0 (h 1 0 #x652 1) 0)
(run)

;;; fixed-function branches not exercised above:
;;;   branch 1: common blend (#x4B9 = 0, alpha op and dest fallback to colour), single colour write mask (#x3E4 = 1,
;;;   target 0's mask #x1010 = G+A on all targets), single-sided stencil (#x565 = 0, back copies front), cull off
;;;   (#x646 = 0), flip-y + lower-left origin (#x4EB = #x11, CCW front flipped to CW), point polygon mode (#x1B00)
;;;   with poly-offset-point on (#x370 = 1, fill off), smooth line width 3.0 (#x55C = 1, #x4EC = #x40400000),
;;;   z-clip from -w (#x35F = 0, depth-negative-one = 1, vp 0 min-depth = 0.0, vp 1 min-depth = -1.0)
(setq *state* t)
(w (h 1 0 #x4C3 1) #x203 (h 1 0 #x4E1 1) 1 (h 1 0 #x46C 1) #x40 (h 1 0 #x286 1) #x6420
   (h 1 0 #x4B9 1) 0 (h 1 0 #x4D0 1) #x800A (h 1 0 #x4D1 1) #x4302 (h 1 0 #x4D2 1) #x4303
   (h 1 0 #x4D3 1) 0 (h 1 0 #x4D4 1) 2 (h 1 0 #x4D6 1) 0
   (h 1 0 #x3E4 1) 1 (h 1 0 #x680 1) #x1010 (h 1 0 #x681 1) #x0001
   (h 1 0 #x565 1) 0
   (h 1 0 #x646 1) 0 (h 1 0 #x4EB 1) #x11
   (h 1 0 #x36B 1) #x1B00 (h 1 0 #x372 1) 0 (h 1 0 #x370 1) 1
   (h 1 0 #x55C 1) 1 (h 1 0 #x4EC 1) #x40400000
   (h 1 0 #x35F 1) 0
   (h 1 0 #x485 1) (ash 3 16))
(run)

;;;   branch 2: cull front (#x646 = 1, #x648 = #x404), line polygon mode (#x1B01) with poly-offset-line on (#x371 = 1,
;;;   point off), raster discard (#xDF = 0), viewport transform off (#x64B = 0 -> surface clip 0 0 1280 720, 0..1)
(setq *state* t)
(w (h 1 0 #x646 1) 1 (h 1 0 #x648 1) #x404
   (h 1 0 #x36B 1) #x1B01 (h 1 0 #x370 1) 0 (h 1 0 #x371 1) 1
   (h 1 0 #xDF 1) 0 (h 1 0 #x64B 1) 0
   (h 1 0 #x485 1) (ash 3 16))
(run)

;;;   branch 3: cull front-and-back (#x648 = #x408), raster enable back on (#xDF = 1)
(setq *state* t)
(w (h 1 0 #x648 1) #x408 (h 1 0 #xDF 1) 1 (h 1 0 #x485 1) (ash 3 16))
(run)

;;;   branch 4: VertexB (slot 1) stays active when SET_PIPELINE_SHADER(1) (#x810) is 0 and only its program offset
;;;   (#x811 = #x200) is set, and a >4 GiB index buffer limit (#x5F4 = 1, #x5F5 = #x5FFF) keeps its 64-bit size
(setq *state* t)
(w (h 1 0 #x810 1) 0 (h 1 0 #x811 1) #x200 (h 1 0 #x5F4 1) 1 (h 1 0 #x5F5 1) #x5FFF (h 1 0 #x485 1) (ash 3 16))
(run)

;;;   branch 5: SET_TIR (#x3ED = 1) with guest sample mask 1 (#x3EF..#x3F2) derives sample-mask #xFFFFFFFF
(setq *state* t)
(w (h 1 0 #x3ED 1) 1 (h 1 0 #x3EF 4) 1 1 1 1 (h 1 0 #x485 1) (ash 3 16))
(run)

(format t "draws ~D clears ~D render-off ~D odd ~D undrawn ~D unrun ~D~%" *mx-draws* *mx-clears* *mx-render-off*
        *mx-odd-values* *mx-undrawn* *mx-unrun*)
