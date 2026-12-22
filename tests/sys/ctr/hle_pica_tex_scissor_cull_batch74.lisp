;;;; hle_pica_tex_scissor_cull_batch74.lisp - End-to-end 3DS HLE tests for Batch 74:
;;;;   - Live PICA200 3D texture sampling, scissor test, and face culling through
;;;;     gsp::Gpu ProcessCommandList (GX 0x01):
;;;;     * Morton-tiled 8x8 texture decoding on TEX0 (GPUREG_TEXUNIT0_* #x081..#x085, #x08E):
;;;;       RGBA8 (0), RGB8 (1), RGBA5551 (2), RGB565 (3), RGBA4 (4), LA8/IA8 (5),
;;;;       L8/I8 (7), ETC1 individual mode (12), ETC1A4 differential + flip mode (13)
;;;;     * Texture wrap ClampToBorder + GPUREG_TEXUNIT0_BORDER_COLOR (#x081)
;;;;     * Multi-unit texture sampling & TEV combine: TEX0 * TEX1 (MODULATE) and
;;;;       TEX2 sharing TC1 via GPUREG_TEXUNIT_CONFIG (#x080) bit 13 (+ ADD stage 1)
;;;;     * Scissor test (GPUREG_SCISSORTEST_MODE #x065, POS #x066, DIM #x067):
;;;;       Include (3) vs Exclude (1) vs Disabled (0)
;;;;     * Face culling (GPUREG_FACECULLING_CONFIG #x040):
;;;;       KeepCCW (2), KeepCW (1), Disabled (0) on CCW and CW triangles
;;;;     * Exact Morton-tiled VRAM RGBA8 (#x18000000 / VA #x1F000000) pixel verification
;;;;       with zero stand-ins / unknown SVCs / unknown IPCs
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(declaim (type u32 *b74-fail* *b74-srv* *b74-gsp* *b74-ev* *b74-shmem* *b74-va*
               *b74-irq-q* *b74-gx-q*))
(defparameter *b74-fail* 0)
(defparameter *b74-srv* 0)
(defparameter *b74-gsp* 0)
(defparameter *b74-ev* 0)
(defparameter *b74-shmem* 0)
(defparameter *b74-va* #x10000000)
(defparameter *b74-irq-q* #x10000000)
(defparameter *b74-gx-q* #x10000800)

(defconstant +b74-fb-pa+ #x18000000)
(defconstant +b74-fb-va+ #x1F000000)
(defconstant +b74-zb-pa+ #x18010000)
(defconstant +b74-zb-va+ #x1F010000)
(defconstant +b74-cmd-va+ #x30006000)
(defconstant +b74-vbuf-va+ #x30010000)
(defconstant +b74-vbuf-pa+ #x20010000)
(defconstant +b74-tex0-va+ #x30012000)
(defconstant +b74-tex0-pa+ #x20012000)
(defconstant +b74-tex1-va+ #x30013000)
(defconstant +b74-tex1-pa+ #x20013000)
(defconstant +b74-tex2-va+ #x30014000)
(defconstant +b74-tex2-pa+ #x20014000)

(defun b74-check (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *b74-fail* (+ *b74-fail* 1)))
  nil)

(defun b74-check-nz (code got)
  (declare (type u32 code got))
  (when (= got 0)
    (say 0 "FAIL #" (udec code) ": expected non-zero")
    (setq *b74-fail* (+ *b74-fail* 1)))
  nil)

(defun b74-cb () (+ (tls-of *cur*) #x80))

(defun b74-send (sess)
  (declare (type u32 sess))
  (setf (r 0) sess)
  (ctr-svc *cpu* #x32)
  (r 0))

(defmacro b74-write-str (ea s)
  (let ((n (length s)) (forms nil))
    (dotimes (i n)
      (push `(wr8 (+ ,ea ,i) ,(char-code (char s i))) forms))
    (push `(wr8 (+ ,ea ,n) 0) forms)
    `(progn ,@(nreverse forms) ,n)))

(defmacro b74-open-service (name)
  (let ((n (length name)) (writes nil))
    (dotimes (i (min n 8))
      (push `(wr8 (+ cb 4 ,i) ,(char-code (char name i))) writes))
    `(let ((cb (b74-cb)))
       (declare (type u32 cb))
       (wr32 cb #x00050100)
       (wr32 (+ cb 4) 0)
       (wr32 (+ cb 8) 0)
       ,@(nreverse writes)
       (wr32 (+ cb 12) ,n)
       (wr32 (+ cb 16) 0)
       (b74-send *b74-srv*)
       (if (= (rd32 (+ cb 4)) +ok+) (rd32 (+ cb 12)) 0))))

;;; ---- GX queue, interrupt & PICA200 command-list helpers -----------------------------------------

(defun b74-gx-push (hdr a1 a2 a3 a4 a5 a6 a7)
  (declare (type u32 hdr a1 a2 a3 a4 a5 a6 a7))
  (let* ((q *b74-gx-q*)
         (idx (rd8 q))
         (cnt (rd8 (+ q 1)))
         (slot (mod (+ idx cnt) 15))
         (cmd (+ q #x20 (* slot #x20))))
    (declare (type u32 q idx cnt slot cmd))
    (wr32 cmd hdr)
    (wr32 (+ cmd 4) a1)
    (wr32 (+ cmd 8) a2)
    (wr32 (+ cmd 12) a3)
    (wr32 (+ cmd 16) a4)
    (wr32 (+ cmd 20) a5)
    (wr32 (+ cmd 24) a6)
    (wr32 (+ cmd 28) a7)
    (wr8 (+ q 1) (+ cnt 1)))
  nil)

(defun b74-gx-trigger ()
  (let ((cb (b74-cb)))
    (declare (type u32 cb))
    (wr32 cb #x000C0000)
    (b74-send *b74-gsp*)
    (rd32 (+ cb 4))))

(defun b74-irq-count () (rd8 (+ *b74-irq-q* 1)))

(defun b74-irq-pop ()
  (let ((q *b74-irq-q*) (idx (rd8 *b74-irq-q*)) (cnt (rd8 (+ *b74-irq-q* 1))))
    (declare (type u32 q idx cnt))
    (if (= cnt 0)
        #xFF
        (let ((id (rd8 (+ q #xC (mod idx #x34)))))
          (declare (type u32 id))
          (wr8 q (mod (+ idx 1) #x34))
          (wr8 (+ q 1) (- cnt 1))
          id))))

(defun b74-wait-event (ev)
  (declare (type u32 ev))
  (setf (r 0) ev (r 2) 0 (r 3) 0)
  (ctr-svc *cpu* #x24)
  (r 0))

(defun b74-f32 (x) (f32-bits (float x 1.0)))
(defun b74-f24 (x) (isa.pica:pica-f32->f24 (b74-f32 x)))

(defun b74-pair (ea val reg mask extra group)
  (declare (type u32 ea val reg mask extra group))
  (wr32 ea val)
  (wr32 (+ ea 4) (logior (ldb (byte 16 0) reg)
                         (ash (ldb (byte 4 0) mask) 16)
                         (ash (ldb (byte 8 0) extra) 20)
                         (ash (ldb (byte 1 0) group) 31)))
  (+ ea 8))

(defun b74-reg (ea reg val)
  (declare (type u32 ea reg val))
  (b74-pair ea val reg #xF 0 0))

(defun b74-submit-list (start end code-base)
  "submit [START, END) as GX 0x01 ProcessCommandList, verify P3D IRQ (5)"
  (declare (type u32 start end code-base))
  (b74-gx-push #x01 start (- end start) 0 0 0 0 0)
  (b74-check code-base (b74-gx-trigger) +ok+)
  (b74-check (+ code-base 1) (b74-wait-event *b74-ev*) +ok+)
  (b74-check (+ code-base 2) (b74-irq-count) 1)
  (b74-check (+ code-base 3) (b74-irq-pop) 5)
  nil)

(defun b74-clear-vram (code-base)
  "clear 16x16 RGBA8 color buffer to 0 and D24S8 depth/stencil buffer to #x00FFFFFF via GX MemoryFill"
  (declare (type u32 code-base))
  (b74-gx-push #x02
               +b74-fb-va+ #x00000000 (+ +b74-fb-va+ #x400)
               +b74-zb-va+ #x00FFFFFF (+ +b74-zb-va+ #x400)
               #x02010201)
  (b74-check code-base (b74-gx-trigger) +ok+)
  (b74-check (+ code-base 1) (b74-wait-event *b74-ev*) +ok+)
  (b74-check (+ code-base 2) (b74-irq-count) 1)
  (b74-check (+ code-base 3) (b74-irq-pop) 0)
  nil)

(defun b74-vram-color (x y)
  "read raw Morton-tiled RGBA8 word (#xRRGGBBAA LE) at screen (X, Y) in 16x16 VRAM color buffer"
  (declare (type u32 x y))
  (rd32 (+ +b74-fb-va+ (isa.pica:pica-tile8-offset x (- 15 y) 16 4))))

(defun b74-lit-pixels ()
  "count non-zero pixels in the 16x16 VRAM color buffer"
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (y 16)
      (dotimes (x 16)
        (unless (= (b74-vram-color x y) 0) (setq n (+ n 1)))))
    n))

(defun b74-zero-buf (va bytes)
  (declare (type u32 va bytes))
  (dotimes (i (floor bytes 4))
    (wr32 (+ va (* i 4)) 0))
  nil)

(defun b74-tex-write-bytes (va x y bpp val)
  "write BPP (1-4) little-endian bytes of VAL at Morton-tiled (X, Y) in an 8x8 texture at VA"
  (declare (type u32 va x y bpp val))
  (let ((ea (+ va (* bpp (isa.pica:pica-morton8 x y)))))
    (declare (type u32 ea))
    (dotimes (i bpp)
      (wr8 (+ ea i) (ldb (byte 8 (* 8 i)) val))))
  nil)

(defun b74-write-vertex (idx x y z w u0 v0 u1 v1)
  "write vertex IDX (32 bytes: pos4 f32 + tc0/tc1 4xf32) into linear vertex buffer"
  (declare (type u32 idx))
  (let ((ea (+ +b74-vbuf-va+ (* idx 32))))
    (declare (type u32 ea))
    (wr32 ea (b74-f32 x)) (wr32 (+ ea 4) (b74-f32 y))
    (wr32 (+ ea 8) (b74-f32 z)) (wr32 (+ ea 12) (b74-f32 w))
    (wr32 (+ ea 16) (b74-f32 u0)) (wr32 (+ ea 20) (b74-f32 v0))
    (wr32 (+ ea 24) (b74-f32 u1)) (wr32 (+ ea 28) (b74-f32 v1)))
  nil)

(defun b74-tev-tex0-only (p)
  "configure TEV stage 0 = REPLACE(TEX0=3), stages 1-5 = REPLACE(PREVIOUS=15)"
  (declare (type u32 p))
  (dolist (at '(#x0C0 #x0C8 #x0D0 #x0D8 #x0F0 #x0F8))
    (setq p (b74-reg p at (if (= at #x0C0) #x00030003 #x000F000F)))
    (setq p (b74-reg p (+ at 1) 0))
    (setq p (b74-reg p (+ at 2) 0))
    (setq p (b74-reg p (+ at 3) 0))
    (setq p (b74-reg p (+ at 4) 0)))
  p)

(defun b74-draw-tex0-fmt (fmt vtx-offset code-base)
  "select TEX0 format FMT, draw 3 vertices from VTX-OFFSET, verify P3D IRQ"
  (declare (type u32 fmt vtx-offset code-base))
  (let ((p +b74-cmd-va+))
    (declare (type u32 p))
    (setq p (b74-reg p #x08E fmt))
    (setq p (b74-reg p #x228 3))
    (setq p (b74-reg p #x22A vtx-offset))
    (setq p (b74-reg p #x22E 1))
    (setq p (b74-reg p #x010 #x12345678))
    (b74-submit-list +b74-cmd-va+ p code-base))
  nil)

;;; ---- Section A: GSP Setup, Pipeline Init & Vertex Buffer ----------------------------------------

(defun test-b74-setup ()
  (let ((cb (b74-cb)))
    (declare (type u32 cb))
    ;; AcquireRight (#x16)
    (wr32 cb #x00160042) (wr32 (+ cb 4) 0) (wr32 (+ cb 8) #x20) (wr32 (+ cb 12) 0)
    (b74-send *b74-gsp*)
    (b74-check 1 (rd32 (+ cb 4)) +ok+)
    ;; CreateEvent (SVC #x17)
    (setf (r 1) 0)
    (ctr-svc *cpu* #x17)
    (b74-check 2 (r 0) +ok+)
    (setq *b74-ev* (r 1))
    (b74-check-nz 3 *b74-ev*)
    ;; RegisterInterruptRelayQueue (#x13)
    (wr32 cb #x00130042) (wr32 (+ cb 4) 0) (wr32 (+ cb 8) 0) (wr32 (+ cb 12) *b74-ev*)
    (b74-send *b74-gsp*)
    (b74-check 4 (rd32 (+ cb 4)) +gsp-first-init+)
    (setq *b74-shmem* (rd32 (+ cb 16)))
    (b74-check-nz 5 *b74-shmem*)
    ;; MapMemoryBlock (SVC #x1F)
    (setf (r 0) *b74-shmem* (r 1) *b74-va* (r 2) 3 (r 3) 3)
    (ctr-svc *cpu* #x1F)
    (b74-check 6 (r 0) +ok+)
    (setq *b74-irq-q* *b74-va*
          *b74-gx-q* (+ *b74-va* #x800))
    ;; Clear VRAM
    (b74-clear-vram 10)
    ;; Populate vertices:
    ;;   v0..v2: CCW lower-left triangle with tc0 = tc1 in [0,1]x[0,1]
    (b74-write-vertex 0 -1 -1 -0.5 1  0.0 0.0  0.0 0.0)
    (b74-write-vertex 1  1 -1 -0.5 1  1.0 0.0  1.0 0.0)
    (b74-write-vertex 2 -1  1 -0.5 1  0.0 1.0  0.0 1.0)
    ;;   v3..v5: CCW lower-left triangle with tc0.u in [-0.5, 1.5], tc0.v = 0.25 (for border color test)
    (b74-write-vertex 3 -1 -1 -0.5 1 -0.5 0.25  0.0 0.0)
    (b74-write-vertex 4  1 -1 -0.5 1  1.5 0.25  0.0 0.0)
    (b74-write-vertex 5 -1  1 -0.5 1 -0.5 0.25  0.0 0.0)
    ;;   v6..v8: CW lower-left triangle (swapped v1/v2 of v0..v2, for face culling test)
    (b74-write-vertex 6 -1 -1 -0.5 1  0.0 0.0  0.0 0.0)
    (b74-write-vertex 7 -1  1 -0.5 1  0.0 1.0  0.0 1.0)
    (b74-write-vertex 8  1 -1 -0.5 1  1.0 0.0  1.0 0.0)
    ;; Upload base PICA200 pipeline state:
    ;;   16x16 RGBA8 FB, 16x16 D24S8 ZB, VSH MOV o0,v0 / MOV o1,v1 / END,
    ;;   OUTMAP0=pos(0..3), OUTMAP1=tc0/tc1(12..15), TEX0 8x8 at +b74-tex0-pa+
    (let ((p +b74-cmd-va+))
      (declare (type u32 p))
      (setq p (b74-reg p #x11E (logior 16 (ash 15 12))))
      (setq p (b74-reg p #x117 0))
      (setq p (b74-reg p #x11D (floor +b74-fb-pa+ 8)))
      (setq p (b74-reg p #x116 3))
      (setq p (b74-reg p #x11C (floor +b74-zb-pa+ 8)))
      (setq p (b74-reg p #x113 15))
      (setq p (b74-reg p #x115 3))
      (setq p (b74-reg p #x041 (b74-f24 8)))
      (setq p (b74-reg p #x043 (b74-f24 8)))
      (setq p (b74-reg p #x068 0))
      (setq p (b74-reg p #x04D (b74-f24 -1)))
      (setq p (b74-reg p #x04E (b74-f24 0)))
      (setq p (b74-reg p #x06D 1))
      (setq p (b74-reg p #x1C6 1))
      (setq p (b74-reg p #x040 0))
      (setq p (b74-reg p #x065 0))
      ;; VSH: 0: MOV o0, v0 (#x4C000000), 1: MOV o1, v1 (#x4C201000), 2: END (#x88000000)
      (setq p (b74-reg p #x2CB 0))
      (setq p (b74-pair p #x4C000000 #x2CC #xF 2 0))
      (wr32 p #x4C201000) (wr32 (+ p 4) #x88000000)
      (setq p (+ p 8))
      ;; Opdesc 0: xyzw mask + xyzw swizzles
      (setq p (b74-reg p #x2D5 0))
      (setq p (b74-reg p #x2D6 #x0D86C36F))
      (setq p (b74-reg p #x2BA #x7FFF0000))
      (setq p (b74-reg p #x2B9 1))
      (setq p (b74-reg p #x2BB #x00000010))
      (setq p (b74-reg p #x2BD 3))
      (setq p (b74-reg p #x04F 2))
      (setq p (b74-reg p #x050 #x03020100))
      (setq p (b74-reg p #x051 #x0F0E0D0C))
      ;; Vertex loader 0: attr 0 = 4xf32, attr 1 = 4xf32, stride = 32, count = 2
      (setq p (b74-reg p #x200 (floor +b74-vbuf-pa+ 8)))
      (setq p (b74-reg p #x201 #x000000FF))
      (setq p (b74-reg p #x202 #x10000000))
      (setq p (b74-reg p #x203 0))
      (setq p (b74-reg p #x204 #x00000010))
      (setq p (b74-reg p #x205 #x20200000))
      ;; TEX0 enabled, 8x8, ClampToEdge, addr = +b74-tex0-pa+
      (setq p (b74-reg p #x080 1))
      (setq p (b74-reg p #x081 0))
      (setq p (b74-reg p #x082 (logior (ash 8 16) 8)))
      (setq p (b74-reg p #x083 0))
      (setq p (b74-reg p #x085 (floor +b74-tex0-pa+ 8)))
      ;; TEV stage 0 = REPLACE(TEX0), logic op COPY, color write #xF
      (setq p (b74-tev-tex0-only p))
      (setq p (b74-reg p #x100 0))
      (setq p (b74-reg p #x102 3))
      (setq p (b74-reg p #x104 0))
      (setq p (b74-reg p #x105 0))
      (setq p (b74-reg p #x107 (ash #xF 8)))
      (setq p (b74-reg p #x25E 0))
      (setq p (b74-reg p #x010 #x12345678))
      (b74-submit-list +b74-cmd-va+ p 15)))
  nil)

;;; ---- Section B: Morton-Tiled Texture Formats (RGBA8..ETC1A4) + Border Color ---------------------

(defun test-b74-texture-formats ()
  ;; 1. RGBA8 (fmt 0): 4 BPP Morton-tiled
  (b74-zero-buf +b74-tex0-va+ 256)
  (b74-tex-write-bytes +b74-tex0-va+ 0 7 4 #x112233FF)
  (b74-tex-write-bytes +b74-tex0-va+ 1 6 4 #xAABBCCDD)
  (b74-tex-write-bytes +b74-tex0-va+ 4 5 4 #x44556688)
  (b74-draw-tex0-fmt 0 0 20)
  (b74-check 24 (b74-vram-color 0 0) #x112233FF)
  (b74-check 25 (b74-vram-color 2 2) #xAABBCCDD)
  (b74-check 26 (b74-vram-color 8 4) #x44556688)

  ;; 1b. ClampToBorder + GPUREG_TEXUNIT0_BORDER_COLOR (#x081 = #x80336699 -> VRAM RGBA8 #x99663380)
  (let ((p +b74-cmd-va+))
    (declare (type u32 p))
    (setq p (b74-reg p #x081 #x80336699))
    (setq p (b74-reg p #x083 (ash 1 12))) ; wrap_s = ClampToBorder (1), wrap_t = ClampToEdge (0)
    (setq p (b74-reg p #x228 3))
    (setq p (b74-reg p #x22A 3))          ; v3..v5: u in [-0.5, 1.5], v = 0.25 (ty = 5)
    (setq p (b74-reg p #x22E 1))
    (setq p (b74-reg p #x083 0))          ; restore ClampToEdge
    (setq p (b74-reg p #x010 #x12345678))
    (b74-submit-list +b74-cmd-va+ p 27))
  (b74-check 31 (b74-vram-color 0 0) #x99663380)  ; u < 0 -> border color
  (b74-check 32 (b74-vram-color 8 0) #x44556688)  ; u = 0.5625 -> tx=4, ty=5
  (b74-check 33 (b74-vram-color 14 0) #x99663380) ; u > 1 -> border color

  ;; 2. RGB8 (fmt 1): 3 BPP Morton-tiled (unaligned 3-byte reads)
  (b74-zero-buf +b74-tex0-va+ 256)
  (b74-tex-write-bytes +b74-tex0-va+ 1 6 3 #xC08040)
  (b74-tex-write-bytes +b74-tex0-va+ 2 6 3 #x123456)
  (b74-draw-tex0-fmt 1 0 34)
  (b74-check 38 (b74-vram-color 2 2) #xC08040FF)
  (b74-check 39 (b74-vram-color 4 2) #x123456FF)

  ;; 3. RGBA5551 / RGB5A1 (fmt 2): 2 BPP Morton-tiled
  ;;   #xFC01 -> R5=31(#xFF), G5=16(#x84), B5=0(#x00), A1=1(#xFF) -> #xFF8400FF
  ;;   #x07D0 -> R5=0(#x00),  G5=31(#xFF), B5=8(#x42), A1=0(#x00) -> #x00FF4200
  (b74-zero-buf +b74-tex0-va+ 128)
  (b74-tex-write-bytes +b74-tex0-va+ 1 6 2 #xFC01)
  (b74-tex-write-bytes +b74-tex0-va+ 2 6 2 #x07D0)
  (b74-draw-tex0-fmt 2 0 40)
  (b74-check 44 (b74-vram-color 2 2) #xFF8400FF)
  (b74-check 45 (b74-vram-color 4 2) #x00FF4200)

  ;; 4. RGB565 (fmt 3): 2 BPP Morton-tiled
  ;;   #xFC10 -> R5=31(#xFF), G6=32(#x82), B5=16(#x84), A=#xFF -> #xFF8284FF
  (b74-zero-buf +b74-tex0-va+ 128)
  (b74-tex-write-bytes +b74-tex0-va+ 1 6 2 #xFC10)
  (b74-draw-tex0-fmt 3 0 46)
  (b74-check 50 (b74-vram-color 2 2) #xFF8284FF)

  ;; 5. RGBA4 (fmt 4): 2 BPP Morton-tiled
  ;;   #xA5C3 -> R=#xAA, G=#x55, B=#xCC, A=#x33 -> #xAA55CC33
  (b74-zero-buf +b74-tex0-va+ 128)
  (b74-tex-write-bytes +b74-tex0-va+ 1 6 2 #xA5C3)
  (b74-draw-tex0-fmt 4 0 51)
  (b74-check 55 (b74-vram-color 2 2) #xAA55CC33)

  ;; 6. LA8 / IA8 (fmt 5): 2 BPP Morton-tiled (hi byte = I, lo byte = A)
  ;;   #x7A3C -> R=G=B=#x7A, A=#x3C -> #x7A7A7A3C
  (b74-zero-buf +b74-tex0-va+ 128)
  (b74-tex-write-bytes +b74-tex0-va+ 1 6 2 #x7A3C)
  (b74-draw-tex0-fmt 5 0 56)
  (b74-check 60 (b74-vram-color 2 2) #x7A7A7A3C)

  ;; 7. L8 / I8 (fmt 7): 1 BPP Morton-tiled
  ;;   #x9E -> R=G=B=#x9E, A=#xFF -> #x9E9E9EFF
  (b74-zero-buf +b74-tex0-va+ 64)
  (b74-tex-write-bytes +b74-tex0-va+ 1 6 1 #x9E)
  (b74-draw-tex0-fmt 7 0 61)
  (b74-check 65 (b74-vram-color 2 2) #x9E9E9EFF)

  ;; 8. ETC1 (fmt 12): 32 bytes/8x8 tile, four 4x4 blocks (8 bytes each).
  ;;   sub-block 2 (at +16) covers tx=0..3, ty=4..7; individual mode (diff=0, flip=0):
  ;;   hi=#xA26C4804, lo=#x00000000:
  ;;     (tx=1,ty=6) -> (bx=1,by=2) -> first half +2  -> #xAC6846FF
  ;;     (tx=2,ty=6) -> (bx=2,by=2) -> second half +5 -> #x27D18DFF
  (b74-zero-buf +b74-tex0-va+ 64)
  (wr32 (+ +b74-tex0-va+ 16) #x00000000)
  (wr32 (+ +b74-tex0-va+ 20) #xA26C4804)
  (b74-draw-tex0-fmt 12 0 66)
  (b74-check 70 (b74-vram-color 2 2) #xAC6846FF)
  (b74-check 71 (b74-vram-color 4 2) #x27D18DFF)

  ;; 9. ETC1A4 (fmt 13): 64 bytes/8x8 tile, four 4x4 blocks (8B alpha + 8B ETC1).
  ;;   sub-block 2 (at +32): alpha lo=#x05000000 (texel 6 -> #x55), hi=#x00000C00 (texel 10 -> #xCC)
  ;;   differential + flip mode: hi=#xA256800B, lo=#x00400000 (sign bit for texel 6):
  ;;     (tx=1,ty=6) -> (bx=1,by=2) -> #xAC397B55
  ;;     (tx=2,ty=6) -> (bx=2,by=2) -> #xBE4B8DCC
  (b74-zero-buf +b74-tex0-va+ 64)
  (wr32 (+ +b74-tex0-va+ 32) #x05000000)
  (wr32 (+ +b74-tex0-va+ 36) #x00000C00)
  (wr32 (+ +b74-tex0-va+ 40) #x00400000)
  (wr32 (+ +b74-tex0-va+ 44) #xA256800B)
  (b74-draw-tex0-fmt 13 0 72)
  (b74-check 76 (b74-vram-color 2 2) #xAC397B55)
  (b74-check 77 (b74-vram-color 4 2) #xBE4B8DCC)
  nil)

;;; ---- Section C: Multi-Texture TEX0 * TEX1 (+ TEX2 sharing TC1) TEV Combine ----------------------

(defun test-b74-multi-texture ()
  (b74-clear-vram 80)
  ;; TEX0 (RGBA8): (1,6) = #xC08040FF
  (b74-zero-buf +b74-tex0-va+ 256)
  (b74-tex-write-bytes +b74-tex0-va+ 1 6 4 #xC08040FF)
  ;; TEX1 (RGBA8): (1,6) = #x80FF8080
  (b74-zero-buf +b74-tex1-va+ 256)
  (b74-tex-write-bytes +b74-tex1-va+ 1 6 4 #x80FF8080)
  ;; TEX2 (L8): (1,6) = #x20 -> R=G=B=#x20, A=#xFF
  (b74-zero-buf +b74-tex2-va+ 64)
  (b74-tex-write-bytes +b74-tex2-va+ 1 6 1 #x20)
  ;; Pass 1: TEX0 * TEX1 (MODULATE) -> #x60802080
  (let ((p +b74-cmd-va+))
    (declare (type u32 p))
    (setq p (b74-reg p #x080 3)) ; enable TEX0 + TEX1
    (setq p (b74-reg p #x08E 0)) ; TEX0 = RGBA8
    (setq p (b74-reg p #x091 0))
    (setq p (b74-reg p #x092 (logior (ash 8 16) 8)))
    (setq p (b74-reg p #x093 0))
    (setq p (b74-reg p #x095 (floor +b74-tex1-pa+ 8)))
    (setq p (b74-reg p #x096 0)) ; TEX1 = RGBA8
    ;; TEV stage 0: MODULATE(TEX0=3, TEX1=4) RGB & Alpha
    (setq p (b74-reg p #x0C0 (logior 3 (ash 4 4) (ash 3 16) (ash 4 20))))
    (setq p (b74-reg p #x0C1 0))
    (setq p (b74-reg p #x0C2 (logior 1 (ash 1 16))))
    (setq p (b74-reg p #x228 3))
    (setq p (b74-reg p #x22A 0))
    (setq p (b74-reg p #x22E 1))
    (setq p (b74-reg p #x010 #x12345678))
    (b74-submit-list +b74-cmd-va+ p 85))
  (b74-check 89 (b74-vram-color 2 2) #x60802080)

  ;; Pass 2: enable TEX2 sharing TC1 (bit 13 of #x080) + TEV stage 1 ADD(PREV=15, TEX2=5) RGB
  ;;   #x60802080 + (#x20,#x20,#x20) -> #x80A04080
  (let ((p +b74-cmd-va+))
    (declare (type u32 p))
    (setq p (b74-reg p #x080 (logior 7 (ash 1 13))))
    (setq p (b74-reg p #x099 0))
    (setq p (b74-reg p #x09A (logior (ash 8 16) 8)))
    (setq p (b74-reg p #x09B 0))
    (setq p (b74-reg p #x09D (floor +b74-tex2-pa+ 8)))
    (setq p (b74-reg p #x09E 7)) ; TEX2 = L8
    ;; TEV stage 1: RGB = ADD(PREV=15, TEX2=5), Alpha = REPLACE(PREV=15)
    (setq p (b74-reg p #x0C8 (logior 15 (ash 5 4) (ash 15 16))))
    (setq p (b74-reg p #x0C9 0))
    (setq p (b74-reg p #x0CA 2))
    (setq p (b74-reg p #x228 3))
    (setq p (b74-reg p #x22A 0))
    (setq p (b74-reg p #x22E 1))
    (setq p (b74-reg p #x010 #x12345678))
    (b74-submit-list +b74-cmd-va+ p 90))
  (b74-check 94 (b74-vram-color 2 2) #x80A04080)
  nil)

;;; ---- Section D: Scissor Test (Include / Exclude) & Face Culling (CCW / CW) ----------------------

(defun test-b74-scissor-and-culling ()
  ;; Fill entire TEX0 (8x8 RGBA8) with solid #x33CC66FF so every drawn pixel is non-zero
  (dotimes (ty 8)
    (dotimes (tx 8)
      (b74-tex-write-bytes +b74-tex0-va+ tx ty 4 #x33CC66FF)))

  ;; D1: Scissor Include (mode = 3) on [2..5] x [2..5] -> exactly 16 pixels drawn
  (b74-clear-vram 95)
  (let ((p +b74-cmd-va+))
    (declare (type u32 p))
    (setq p (b74-reg p #x080 1))
    (setq p (b74-reg p #x08E 0))
    (setq p (b74-tev-tex0-only p))
    (setq p (b74-reg p #x065 3)) ; Include
    (setq p (b74-reg p #x066 (logior 2 (ash 2 16))))
    (setq p (b74-reg p #x067 (logior 5 (ash 5 16))))
    (setq p (b74-reg p #x228 3))
    (setq p (b74-reg p #x22A 0))
    (setq p (b74-reg p #x22E 1))
    (setq p (b74-reg p #x010 #x12345678))
    (b74-submit-list +b74-cmd-va+ p 100))
  (b74-check 104 (b74-lit-pixels) 16)
  (b74-check 105 (b74-vram-color 2 2) #x33CC66FF)
  (b74-check 106 (b74-vram-color 5 5) #x33CC66FF)
  (b74-check 107 (b74-vram-color 1 2) 0)
  (b74-check 108 (b74-vram-color 6 2) 0)
  (b74-check 109 (b74-vram-color 2 6) 0)

  ;; D2: Scissor Exclude (mode = 1) on [2..5] x [2..5] -> 120 - 16 = 104 pixels drawn
  (b74-clear-vram 110)
  (let ((p +b74-cmd-va+))
    (declare (type u32 p))
    (setq p (b74-reg p #x065 1)) ; Exclude
    (setq p (b74-reg p #x228 3))
    (setq p (b74-reg p #x22A 0))
    (setq p (b74-reg p #x22E 1))
    (setq p (b74-reg p #x010 #x12345678))
    (b74-submit-list +b74-cmd-va+ p 115))
  (b74-check 119 (b74-lit-pixels) 104)
  (b74-check 120 (b74-vram-color 0 0) #x33CC66FF)
  (b74-check 121 (b74-vram-color 2 2) 0)
  (b74-check 122 (b74-vram-color 5 5) 0)
  (b74-check 123 (b74-vram-color 6 2) #x33CC66FF)

  ;; D3: Face Culling KeepCCW (mode = 2): CW (v6..v8) culled, CCW (v0..v2) drawn
  (b74-clear-vram 124)
  (let ((p +b74-cmd-va+))
    (declare (type u32 p))
    (setq p (b74-reg p #x065 0)) ; scissor off
    (setq p (b74-reg p #x040 2)) ; KeepCCW
    (setq p (b74-reg p #x228 3))
    (setq p (b74-reg p #x22A 6)) ; CW triangle -> culled
    (setq p (b74-reg p #x22E 1))
    (setq p (b74-reg p #x010 #x12345678))
    (b74-submit-list +b74-cmd-va+ p 129))
  (b74-check 133 (b74-lit-pixels) 0)
  (let ((p +b74-cmd-va+))
    (declare (type u32 p))
    (setq p (b74-reg p #x22A 0)) ; CCW triangle -> drawn
    (setq p (b74-reg p #x22E 1))
    (setq p (b74-reg p #x010 #x12345678))
    (b74-submit-list +b74-cmd-va+ p 134))
  (b74-check 138 (b74-lit-pixels) 120)
  (b74-check 139 (b74-vram-color 2 2) #x33CC66FF)

  ;; D4: Face Culling KeepCW (mode = 1): CCW (v0..v2) culled, CW (v6..v8) drawn
  (b74-clear-vram 140)
  (let ((p +b74-cmd-va+))
    (declare (type u32 p))
    (setq p (b74-reg p #x040 1)) ; KeepCW
    (setq p (b74-reg p #x22A 0)) ; CCW triangle -> culled
    (setq p (b74-reg p #x22E 1))
    (setq p (b74-reg p #x010 #x12345678))
    (b74-submit-list +b74-cmd-va+ p 145))
  (b74-check 149 (b74-lit-pixels) 0)
  (let ((p +b74-cmd-va+))
    (declare (type u32 p))
    (setq p (b74-reg p #x22A 6)) ; CW triangle -> drawn
    (setq p (b74-reg p #x22E 1))
    (setq p (b74-reg p #x010 #x12345678))
    (b74-submit-list +b74-cmd-va+ p 150))
  (b74-check 154 (b74-lit-pixels) 120)
  (b74-check 155 (b74-vram-color 2 2) #x33CC66FF)

  ;; D5: Face Culling Disabled (mode = 0): CW triangle drawn
  (b74-clear-vram 156)
  (let ((p +b74-cmd-va+))
    (declare (type u32 p))
    (setq p (b74-reg p #x040 0)) ; Disabled
    (setq p (b74-reg p #x22A 6)) ; CW triangle -> drawn
    (setq p (b74-reg p #x22E 1))
    (setq p (b74-reg p #x010 #x12345678))
    (b74-submit-list +b74-cmd-va+ p 161))
  (b74-check 165 (b74-lit-pixels) 120)

  ;; Cleanup GSP
  (let ((cb (b74-cb)))
    (declare (type u32 cb))
    (wr32 cb #x00140000)
    (b74-send *b74-gsp*)
    (b74-check 166 (rd32 (+ cb 4)) +ok+)
    (setf (r 0) *b74-shmem* (r 1) *b74-va*)
    (ctr-svc *cpu* #x20)
    (b74-check 167 (r 0) +ok+)
    (handle-close *b74-shmem*)
    (handle-close *b74-ev*)
    (handle-close *b74-gsp*))
  nil)

(defun run-hle-batch74-tests ()
  (setq *b74-fail* 0 *fmt-verbose* 0)
  (mem-set-mode 0)
  (mem-set-linear #x234)
  (ctr-map +tls-base+ #x4000 +ms-static+ (logior +perm-r+ +perm-w+))
  (ctr-map #x08000000 #x10000 +ms-private+ (logior +perm-r+ +perm-w+))
  (ctr-map #x1F000000 #x20000 +ms-static+ (logior +perm-r+ +perm-w+))
  (ctr-map #x30000000 #x20000 +ms-continuous+ (logior +perm-r+ +perm-w+))
  (setf (arm-pc *cpu*) #x00100000 (aref (arm-r *cpu*) 13) #x0800FF00)
  (hle-boot)
  ;; Connect to srv: via SVC #x2D
  (b74-write-str #x08001080 "srv:")
  (setf (r 0) 0 (r 1) #x08001080)
  (ctr-svc *cpu* #x2D)
  (b74-check 0 (r 0) +ok+)
  (setq *b74-srv* (r 1))
  (setq *b74-gsp* (b74-open-service "gsp::Gpu"))
  (b74-check-nz 168 *b74-gsp*)
  (test-b74-setup)
  (test-b74-texture-formats)
  (test-b74-multi-texture)
  (test-b74-scissor-and-culling)
  (handle-close *b74-srv*)
  (b74-check 170 *srv-standins* 0)
  (b74-check 171 *svc-unknown* 0)
  (b74-check 172 *ipc-unknown-count* 0)
  (say 0 "ctr_hle_pica_tex_scissor_cull_batch74: " (udec *b74-fail*) " failures")
  (if (= *b74-fail* 0) 0 1))

(unless (= (run-hle-batch74-tests) 0)
  (error "ctr_hle_pica_tex_scissor_cull_batch74 failed"))
