;;;; state.lisp - the DS's 3D engine as a machine: matrices, the command port, vertex and polygon RAM, the picture.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Nintendo DS's 3D engine ([GBATEK] "DS 3D Video"): a geometry engine
;;;; that takes commands through a FIFO (or a port per command), keeps four
;;;; matrices and their stacks, lights vertices, clips and projects
;;;; polygons into a polygon and a vertex RAM of two banks that swap at the
;;;; vertical blank after SWAP_BUFFERS; and a rendering engine that draws
;;;; the swapped bank's polygons into the 256 x 192 picture that engine A
;;;; shows as BG0. The layout of the state is [SCARLETNX-NDSGPU]'s
;;;; src/nds/gpu/gpu3d_state.h (melonDS's GPU3D.h), as one record per field
;;;; (SoA):
;;;;
;;;;   matrices  proj pos vec tex (20.12, 4 x 4, row-major as the commands
;;;;             load them) and clip (proj x pos); their stacks (projection
;;;;             and texture 1 entry, position and vector 32 with the 31st
;;;;             the last one the console has) and pointers
;;;;   v-*       the vertex store: vertex RAM (two banks of 6144), then the
;;;;             current polygon's 4 vertices (+vt-temp+), the clipper's two
;;;;             buffers of 10 (+vt-clip+, +vt-ctmp+) and the box test's
;;;;             cube (+vt-cube+). A vertex: clip coordinates, colour (5.12),
;;;;             texture coordinates (12.4), whether a clip made it, its
;;;;             screen position and colour as drawn
;;;;   p-*       polygon RAM (two banks of 2048): its vertices (10 indices
;;;;             into the vertex store), count, z and w as drawn, attributes,
;;;;             texture parameters and palette, flags, bounds, sort key
;;;;   rlist     the polygons the rendering engine draws, in order
;;;;   raw rraw  the rendering registers 4000330h-40003BFh as written, and as
;;;;             the last swap latched them for the rendering engine
;;;;   col dep att  the picture (render.lisp): per pixel colour (R G B 6
;;;;             bits, A 5 bits, a byte each), depth (24 bits), attributes
;;;;   wait-*    the commands sent after SWAP_BUFFERS, which wait for the swap
;;;;   gfx       the abstract graphics state each polygon is drawn through
;;;;
;;;; The memories the engine reads (texture image and palette slots) are the
;;;; board's: GX-TEX-READ and GX-TEXPAL-READ, which the machine defines again.

(in-package :isa.ndsgx)

(defconstant +vtx-bank+ 6144)     ; vertices of a bank
(defconstant +poly-bank+ 2048)    ; polygons of a bank
(defconstant +vt-temp+ 12288)     ; the polygon being sent: 4 vertices
(defconstant +vt-clip+ 12292)     ; the clipper's vertices: 10
(defconstant +vt-ctmp+ 12302)     ; the clipper's second buffer: 10
(defconstant +vt-cube+ 12312)     ; the box test's corners: 8
(defconstant +gx-waits+ 65536)    ; commands that wait for a swap

;;; ---- gaps: what the description does not do, counted and said one time ----------------------
;;;   +gap-command+   a command byte that is no command: ignored, as [SCARLETNX-NDSGPU] does; no
;;;                   source here says what the console does with it
;;;   +gap-queue+     more than +gx-waits+ commands wait for a swap: the rest are dropped
;;;   +gap-antialias+ DISP3DCNT's anti-aliasing: an edge's coverage is not described, edges are
;;;                   drawn whole

(defconstant +gap-command+ 0)
(defconstant +gap-queue+ 1)
(defconstant +gap-antialias+ 2)

(defstruct (gx (:conc-name gx-))
  (gfx (make-gfx) :type gfx)
  (powcnt #x0C :type u32)                ; POWCNT1 bits 2 (rendering) and 3 (geometry): the board's
  (gxstat 0 :type u32)                   ; GXSTAT's stored bits: 1 box test, 15 stack error, 30-31 IRQ
  (disp-cnt 0 :type u32)                 ; DISP3DCNT
  (zero-dot-w #xFFFFFF :type u32)        ; DISP_1DOT_DEPTH as a w limit
  ;; the command port
  (num-commands 0 :type u8) (cur-command 0 :type u32) (param-count 0 :type u8) (total-params 0 :type u8)
  (param 0 :type u32)                    ; a command's one parameter
  (exec-params (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (exec-count 0 :type u8)
  ;; matrices
  (matrix-mode 0 :type u8)
  (proj (make-array 16 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (16)))
  (pos (make-array 16 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (16)))
  (vec (make-array 16 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (16)))
  (tex (make-array 16 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (16)))
  (clip (make-array 16 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (16)))
  (clip-dirty 1 :type u8)
  (proj-stk (make-array 16 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (16)))
  (tex-stk (make-array 16 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (16)))
  (pos-stk (make-array 512 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (512)))
  (vec-stk (make-array 512 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (512)))
  (proj-sp 0 :type u8) (pos-sp 0 :type u8) (tex-sp 0 :type u8)
  (viewport (make-array 6 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (6)))
  ;; the vertex being made
  (polygon-mode 0 :type u8)
  (cur-x 0 :type s16) (cur-y 0 :type s16) (cur-z 0 :type s16)
  (vcolor (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (3)))
  (tcoord (make-array 2 :element-type '(signed-byte 16) :initial-element 0) :type (simple-array (signed-byte 16) (2)))
  (raw-tcoord (make-array 2 :element-type '(signed-byte 16) :initial-element 0) :type (simple-array (signed-byte 16) (2)))
  (normal (make-array 3 :element-type '(signed-byte 16) :initial-element 0) :type (simple-array (signed-byte 16) (3)))
  ;; lighting: four lights' directions (s.10) and colours, the specular reciprocal, the material
  (light-dir (make-array 12 :element-type '(signed-byte 16) :initial-element 0) :type (simple-array (signed-byte 16) (12)))
  (light-color (make-array 12 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (12)))
  (spec-recip (make-array 4 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (4)))
  (mat (make-array 12 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (12)))  ; diffuse ambient specular emission
  (use-shininess 0 :type u8)
  (shininess (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (128)))
  (polygon-attr 0 :type u32) (cur-polygon-attr 0 :type u32) (tex-param 0 :type u32) (tex-palette 0 :type u32)
  ;; the tests' results
  (pos-test (make-array 4 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (4)))
  (vec-test (make-array 3 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (3)))
  ;; strips
  (vertex-num 0 :type u32) (vertex-in-poly 0 :type u8) (consecutive 0 :type u32)
  (last-strip #xFFFF :type u16)          ; the last polygon of a strip, #xFFFF none
  ;; the vertex store (SoA)
  (v-px (make-array 12320 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (12320)))
  (v-py (make-array 12320 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (12320)))
  (v-pz (make-array 12320 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (12320)))
  (v-pw (make-array 12320 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (12320)))
  (v-cr (make-array 12320 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (12320)))
  (v-cg (make-array 12320 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (12320)))
  (v-cb (make-array 12320 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (12320)))
  (v-ts (make-array 12320 :element-type '(signed-byte 16) :initial-element 0) :type (simple-array (signed-byte 16) (12320)))
  (v-tt (make-array 12320 :element-type '(signed-byte 16) :initial-element 0) :type (simple-array (signed-byte 16) (12320)))
  (v-clipped (make-array 12320 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (12320)))
  (v-fx (make-array 12320 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (12320)))
  (v-fy (make-array 12320 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (12320)))
  (v-fr (make-array 12320 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (12320)))
  (v-fg (make-array 12320 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (12320)))
  (v-fb (make-array 12320 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (12320)))
  ;; polygon RAM (SoA): 10 vertex indices, 10 z and w a polygon
  (p-v (make-array 40960 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (40960)))
  (p-z (make-array 40960 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (40960)))
  (p-w (make-array 40960 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (40960)))
  (p-n (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (4096)))
  (p-attr (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4096)))
  (p-texp (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4096)))
  (p-pal (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4096)))
  ;; flags: 0 degenerate, 1 facing the view, 2 translucent, 3 shadow mask, 4 shadow, 5 a line, 6 w-buffer
  (p-flags (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (4096)))
  (p-ytop (make-array 4096 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (4096)))
  (p-ybot (make-array 4096 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (4096)))
  (p-key (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4096)))
  (bank 0 :type u8)
  (num-vertices 0 :type u32) (num-polygons 0 :type u32) (num-opaque 0 :type u32)
  (rlist (make-array 2048 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (2048)))
  (sort-tmp (make-array 2048 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (2048)))
  (render-count 0 :type u32)
  (flush-request 0 :type u8) (flush-attr 0 :type u8)
  ;; the rendering registers as written and as latched at the swap
  (raw (make-array 144 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (144)))
  (rraw (make-array 144 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (144)))
  (render-disp-cnt 0 :type u32)
  (render-changed 1 :type u8)            ; 1: the picture is drawn again at the next line 214
  (bound 0 :type u32)                    ; 1: the textures have been taken (PX-BIND-TEXTURES)
  ;; the commands that wait for the swap
  (wait-cmd (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (65536)))
  (wait-param (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (65536)))
  (wait-count 0 :type u32)
  ;; the picture: 192 rows of 256 are drawn and shown, and there is room for 256, so that a place of 16 bits is always in it
  (col (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (65536)))
  (dep (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (65536)))
  (att (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (65536)))
  ;; counters: swaps, polygons drawn, pixels written
  (frames 0 :type u64) (draws 0 :type u64) (pixels 0 :type u64)
  (gaps (make-array 3 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (3)))
  (said 0 :type u8))

;;; ---- the vertex store ----------------------------------------------------------------------

(defmacro vx (gx field i)
  "field FIELD (px py pz pw cr cg cb ts tt clipped fx fy fr fg fb) of vertex I of the store"
  `(aref (,(intern (format nil "GX-V-~A" (symbol-name field)) :isa.ndsgx) ,gx) ,i))

(defun vcopy (gx dst src)
  "vertex SRC of the store copied to DST"
  (declare (type gx gx) (type u32 dst src))
  (setf (vx gx px dst) (vx gx px src) (vx gx py dst) (vx gx py src) (vx gx pz dst) (vx gx pz src)
        (vx gx pw dst) (vx gx pw src) (vx gx cr dst) (vx gx cr src) (vx gx cg dst) (vx gx cg src)
        (vx gx cb dst) (vx gx cb src) (vx gx ts dst) (vx gx ts src) (vx gx tt dst) (vx gx tt src)
        (vx gx clipped dst) (vx gx clipped src) (vx gx fx dst) (vx gx fx src) (vx gx fy dst) (vx gx fy src)
        (vx gx fr dst) (vx gx fr src) (vx gx fg dst) (vx gx fg src) (vx gx fb dst) (vx gx fb src))
  nil)

(defun vpos (gx i comp)
  "clip coordinate COMP (0 x, 1 y, 2 z, 3 w) of vertex I"
  (declare (type gx gx) (type u32 i) (type u8 comp))
  (case comp (0 (vx gx px i)) (1 (vx gx py i)) (2 (vx gx pz i)) (t (vx gx pw i))))

(defun set-vpos (gx i comp v)
  (declare (type gx gx) (type u32 i) (type u8 comp) (type s32 v))
  (case comp (0 (setf (vx gx px i) v)) (1 (setf (vx gx py i) v)) (2 (setf (vx gx pz i) v)) (t (setf (vx gx pw i) v)))
  nil)

;;; ---- the rendering registers (raw, from 4000330h) ------------------------------------------

(defmacro raw8 (arr at) `(aref ,arr (- ,at #x330)))
(defmacro raw16 (arr at) `(logior (aref ,arr (- ,at #x330)) (ash (aref ,arr (+ (- ,at #x330) 1)) 8)))
(defmacro raw32 (arr at) `(logior (raw16 ,arr ,at) (ash (raw16 ,arr (+ ,at 2)) 16)))

;;; ---- what the board supplies ---------------------------------------------------------------
;;; The texture image slots (VRAM banks mapped to texture memory, 512 KiB) and the texture
;;; palette slots (96 KiB). The machine defines these again over its VRAM (src/sys/nds/gpu.lisp);
;;; alone they read 0.

(declaim (notinline gx-tex-read gx-texpal-read))

(defun gx-tex-read (gx width offset)
  "WIDTH (8, 16, 32) bits of texture image memory at OFFSET"
  (declare (type gx gx) (type u8 width) (type u32 offset) (ignorable gx width offset))
  0)

(defun gx-texpal-read (gx width offset)
  "WIDTH (8, 16, 32) bits of texture palette memory at OFFSET"
  (declare (type gx gx) (type u8 width) (type u32 offset) (ignorable gx width offset))
  0)

;;; ---- gaps ----------------------------------------------------------------------------------

(defun gap-say (gap)
  (declare (type u8 gap))
  (host-write-string "ndsgx: ")
  (case gap
    (0 (host-write-string "a geometry command byte that is no command is ignored: no source describes it"))
    (1 (host-write-string "more than 65536 commands wait for the buffer swap: the rest are dropped"))
    (t (host-write-string "anti-aliasing's edge coverage is not described: edges are drawn whole")))
  (host-newline)
  nil)

(defun gx-gap (gx gap)
  "GAP met once more: counted, and said the first time"
  (declare (type gx gx) (type u8 gap))
  (setf (aref (gx-gaps gx) gap) (wrap 64 (+ (aref (gx-gaps gx) gap) 1)))
  (unless (logbitp gap (gx-said gx))
    (setf (gx-said gx) (logior (gx-said gx) (ash 1 gap)))
    (gap-say gap))
  nil)

(defun gx-gap-count (gx gap)
  (declare (type gx gx) (type u8 gap))
  (aref (gx-gaps gx) gap))
