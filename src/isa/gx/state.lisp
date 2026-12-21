;;;; state.lisp - GX as a machine: the CP, XF and BP registers, the FIFO's parse, the vertices of a primitive, the EFB.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The GameCube's graphics processor takes a byte stream (cmd.lisp): the
;;;; CPU writes it to the write-gather pipe, a display list holds it in
;;;; memory. Its state is three register files, each as the stream writes
;;;; it, and what it draws into:
;;;;
;;;;   cp   the command processor's registers 00h-FFh (LOAD_CP_REG, 08h):
;;;;        the vertex descriptor (50h, 60h), the eight vertex formats (70h,
;;;;        80h, 90h + n), the arrays' bases and strides (A0h, B0h + n), the
;;;;        matrix indices (30h, 40h)
;;;;   xf   the transform unit's memory, words 000h-7FFh (LOAD_XF_REG, 10h,
;;;;        and LOAD_INDX_A-D, 20h-38h): the position and texture matrices
;;;;        at 000h-0FFh, the normal matrices at 400h, the post-transform
;;;;        matrices at 500h, the lights at 600h
;;;;   xr   its registers 1000h-1057h: the channels (1009h-1011h), the
;;;;        matrix indices (1018h, 1019h), the viewport (101Ah-101Fh), the
;;;;        projection (1020h-1026h), the texture coordinate generators
;;;;        (103Fh-1047h, 1050h-1057h)
;;;;   bp   the raster's registers 00h-FFh (LOAD_BP_REG, 61h), 24 bits each,
;;;;        through the mask of FEh: the generation mode (00h), the scissor
;;;;        (20h, 21h), the TEV's order (28h-2Fh), its stages (C0h-DFh), its
;;;;        colour registers (E0h-E7h) and constants (F6h-FDh), the texture
;;;;        coordinates' scale (30h-3Fh), the pixel engine (40h-43h, F3h),
;;;;        the copies (49h-54h), the texture maps (80h-BBh), the TLUT loads
;;;;        (64h, 65h)
;;;;   color depth  the embedded frame buffer: 640 x 528 pixels a line apart
;;;;        640, a pixel's colour as #xRRGGBBAA and its depth (24 bits)
;;;;   tmem the texture memory's upper 512 KiB, where the TLUT loads go
;;;;
;;;; The register layouts are libogc's (gx.c builds every word the SDK
;;;; sends); YAGCD's chapter 5 names the same. What the stream asks for runs
;;;; when its last byte arrives: GX takes no time here, and the pixel
;;;; engine's draw-done and tokens are raised at once (FINISH, TOKEN for the
;;;; machine, src/sys/gc/gx.lisp).

(in-package :isa.gx)

(defconstant +efb-width+ 640)
(defconstant +efb-height+ 528)
(defconstant +efb-pixels+ (* 640 528))
(defconstant +mem-size+ #x01800000)    ; MEM1's 24 MiB
(defconstant +mem2-base+ #x10000000)   ; Wii MEM2 base (64 MiB)
(defconstant +mem2-size+ #x04000000)
(defconstant +xf-words+ #x800)
(defconstant +xr-count+ #x58)
(defconstant +tmem-size+ #x80000)
(defconstant +vertex-bytes+ 256)       ; the most a vertex takes in the stream (about 140)
(defconstant +mem1-pages+ 6144)        ; MEM1's 4 KiB pages
(defconstant +host-pages+ 22528)       ; MEM1 (6144) + Wii MEM2 (16384) 4 KiB pages

;;; ---- gaps: what the description does not do, counted and said one time ------------------------
;;;   +gap-opcode+     a command byte that is no command: skipped (Dolphin stops on one)
;;;   +gap-lighting+   a channel with lighting on: its material colour stands for the lit one
;;;   +gap-primitive+  reserved (lines, line strips and points are drawn)
;;;   +gap-clip+       a triangle with a vertex behind the eye (w <= 0): not drawn (no clipping)
;;;   +gap-indirect+   indirect texturing (BP 10h-1Fh, a TEV stage's indirect index): not applied
;;;   +gap-fog+        fog (BP EEh-F2h): not applied
;;;   +gap-format+     a pixel format other than RGB8_Z24 and RGBA6_Z24, a texture copy format
;;;                    not described, a gamma other than 1.0: the copy or pixel as RGB8
;;;   +gap-copy+       a display copy that scales its lines, or frame to field: lines one to one
;;;   +gap-memory+     a read or write past MEM1's 24 MiB: reads 0, writes nothing
;;;   +gap-call+       a display list called from a display list: not run
;;;   +gap-lod+        a texture's level of detail: the base level, through the magnification filter
;;;   +gap-cull+       culling: front faces taken as clockwise on the screen, which no document here
;;;                    confirms

(defconstant +gap-opcode+ 0)
(defconstant +gap-lighting+ 1)
(defconstant +gap-primitive+ 2)
(defconstant +gap-clip+ 3)
(defconstant +gap-indirect+ 4)
(defconstant +gap-fog+ 5)
(defconstant +gap-format+ 6)
(defconstant +gap-copy+ 7)
(defconstant +gap-memory+ 8)
(defconstant +gap-call+ 9)
(defconstant +gap-lod+ 10)
(defconstant +gap-cull+ 11)
(defconstant +gap-count+ 12)

(defstruct (flipper (:conc-name fl-))
  (gfx (make-gfx) :type gfx)             ; the abstract state a GPU host draws from (derive.lisp)
  (cp (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (256)))
  (xf (make-array #x800 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (#x800)))
  (xr (make-array #x58 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (#x58)))
  (bp (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (256)))
  (bp-mask #xFFFFFF :type u32)           ; BP FEh: the bits the next BP write changes
  ;; the TEV's constant colours K0-K3: BP E0h-E7h written with bit 23 set, RA then BG
  (kreg (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (8)))
  ;; a vertex's texture matrix indices and texture coordinates as it brings them (vtx.lisp)
  (tmi (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (8)))
  (ts (make-array 16 :element-type 'single-float :initial-element 0.0) :type (simple-array single-float (16)))
  ;; a pixel's TEV registers PREV, C0, C1, C2, each r g b a, 11 bits signed
  (tr (make-array 16 :element-type '(signed-byte 16) :initial-element 0)
   :type (simple-array (signed-byte 16) (16)))
  ;; the stream's parse: STATE 0 an opcode, 1 a command's bytes, 2 LOAD_XF_REG's words, 3 a
  ;; draw's vertices; NEED the bytes the part still takes, HAVE those in BUF
  (state 0 :type u8)
  (op 0 :type u8)
  (need 0 :type u32)
  (have 0 :type u32)
  (buf (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (256)))
  (xf-addr 0 :type u32) (xf-left 0 :type u32)
  (vtx-left 0 :type u32)                 ; a draw's vertices still to come
  (vtx-size 0 :type u32)                 ; the bytes of one
  (vtx-n 0 :type u32)                    ; the draw's vertices so far
  (in-call 0 :type u8)                   ; 1 while a display list runs
  ;; the primitive's vertices, four slots (SoA): screen x and y (pixels), z (24-bit units),
  ;; the clip w; colour 0 and 1 (#xRRGGBBAA); eight texture coordinates' s t q
  (vx (make-array 4 :element-type 'single-float :initial-element 0.0) :type (simple-array single-float (4)))
  (vy (make-array 4 :element-type 'single-float :initial-element 0.0) :type (simple-array single-float (4)))
  (vz (make-array 4 :element-type 'single-float :initial-element 0.0) :type (simple-array single-float (4)))
  (vw (make-array 4 :element-type 'single-float :initial-element 0.0) :type (simple-array single-float (4)))
  (vc0 (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4)))
  (vc1 (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4)))
  (vt (make-array 96 :element-type 'single-float :initial-element 0.0) :type (simple-array single-float (96)))
  ;; scratch texture coordinates for expanding lines and points into quads (raster.lisp)
  (vt-a (make-array 24 :element-type 'single-float :initial-element 0.0) :type (simple-array single-float (24)))
  (vt-b (make-array 24 :element-type 'single-float :initial-element 0.0) :type (simple-array single-float (24)))
  ;; the embedded frame buffer and the texture memory's TLUT half
  (color (make-array +efb-pixels+ :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (337920)))
  (depth (make-array +efb-pixels+ :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (337920)))
  (tmem (make-array +tmem-size+ :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (#x80000)))
  ;; per 4 KiB page of MEM1 (0..6143) and Wii MEM2 (6144..22527), the copies a host keeps there
  ;; in images of its own, memory behind them (GX-TOUCH)
  (host-pages (make-array +host-pages+ :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (22528)))
  (mem2-en 0 :type u8)                   ; 1 when Wii MEM2 (10000000h-13FFFFFFh) is present
  ;; the pixel engine's signals for the machine: draw-dones since it last looked, the last token,
  ;; tokens with an interrupt since it last looked
  (finish 0 :type u32)
  (token 0 :type u32)
  (token-int 0 :type u32)
  ;; counts
  (commands 0 :type u64) (draws 0 :type u64) (triangles 0 :type u64) (pixels 0 :type u64)
  (copies 0 :type u64)
  (vertices 0 :type u64) (xform-usec 0 :type u64)  ; vertices transformed, and the host's time it took
  (gaps (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (16)))
  (said 0 :type u32))

(defun gap-say (gap)
  (declare (type u8 gap))
  (host-write-string "gx: ")
  (case gap
    (0 (host-write-string "a command byte that is no command is skipped: no document says what GX does with it"))
    (1 (host-write-string "a channel with lighting on gives its material colour: lighting is not described yet"))
    (2 (host-write-string "primitive not supported"))
    (3 (host-write-string "a triangle with a vertex behind the eye is not drawn: clipping is not described yet"))
    (4 (host-write-string "indirect texturing is not applied yet"))
    (5 (host-write-string "fog is not applied yet"))
    (6 (host-write-string "a pixel format, copy format or gamma not described yet: drawn or copied as RGB8, gamma 1.0"))
    (7 (host-write-string "a display copy that scales its lines or makes fields: copied one line to one"))
    (8 (host-write-string "a read or write past MEM1's 24 MiB: reads 0, writes nothing"))
    (9 (host-write-string "a display list called from a display list is not run"))
    (10 (host-write-string "a texture's level of detail is not computed: the base level, magnification filter"))
    (t (host-write-string "culling takes front faces as clockwise on the screen, unconfirmed")))
  (host-newline)
  nil)

(defun gx-gap (g gap)
  "GAP met once more: counted, and said the first time"
  (declare (type flipper g) (type u8 gap))
  (setf (aref (fl-gaps g) gap) (wrap 64 (+ (aref (fl-gaps g) gap) 1)))
  (unless (logbitp gap (fl-said g))
    (setf (fl-said g) (logior (fl-said g) (ash 1 gap)))
    (gap-say gap))
  nil)

(defun gx-gap-count (g gap)
  (declare (type flipper g) (type u8 gap))
  (aref (fl-gaps g) gap))

(defun gx-reset (g)
  "power on: every register 0 (BP FEh's mask all ones), the stream at an opcode, the EFB black"
  (declare (type flipper g))
  (dotimes (i 256) (setf (aref (fl-cp g) i) 0 (aref (fl-bp g) i) 0))
  (dotimes (i #x800) (setf (aref (fl-xf g) i) 0))
  (dotimes (i #x58) (setf (aref (fl-xr g) i) 0))
  (dotimes (i 8) (setf (aref (fl-kreg g) i) 0))
  (dotimes (i +efb-pixels+) (setf (aref (fl-color g) i) 0 (aref (fl-depth g) i) 0))
  (dotimes (i +tmem-size+) (setf (aref (fl-tmem g) i) 0))
  (dotimes (i 16) (setf (aref (fl-gaps g) i) 0))
  (setf (fl-bp-mask g) #xFFFFFF (fl-state g) 0 (fl-op g) 0 (fl-need g) 0 (fl-have g) 0
        (fl-xf-addr g) 0 (fl-xf-left g) 0 (fl-vtx-left g) 0 (fl-vtx-size g) 0 (fl-vtx-n g) 0
        (fl-in-call g) 0 (fl-finish g) 0 (fl-token g) 0 (fl-token-int g) 0 (fl-commands g) 0
        (fl-draws g) 0 (fl-triangles g) 0 (fl-pixels g) 0 (fl-copies g) 0 (fl-said g) 0
        (fl-vertices g) 0 (fl-xform-usec g) 0)
  nil)

;;; ---- memory ------------------------------------------------------------------------------------
;;; GX reads its arrays, display lists, textures and TLUTs and writes its copies in MEM1, by
;;; physical address, big-endian.
;;;
;;; A GPU host may keep a copy in an image of its own (GX-HOST-COPY) and leave memory behind it:
;;; the pages the copy covers count it in FL-HOST-PAGES, and an access of N bytes (8 at most) at PA
;;; that lands on a counted page asks the host to write back the copies it overlaps first
;;; (GX-TOUCH), so that whoever reads or writes memory there, the CPU, a DMA or GX itself, meets
;;; what the console's copy would have left. With no copy kept every page counts 0, and the check
;;; costs a load and a compare an access.

(declaim (notinline gx-host-write-back gx-copied))

(defun gx-host-write-back (g pa bytes)
  "the copies the host keeps that overlap BYTES of memory at PA written there and forgotten"
  (declare (type flipper g) (type u32 pa bytes) (ignorable g pa bytes))
  nil)

(defun gx-copied (g pa bytes)
  "a copy wrote BYTES of memory from PA, or a host keeps it for them (GX-COPY): the machine's to know, as
   the GameCube's recompiler drops its blocks of code there (src/sys/gc/bus.lisp)"
  (declare (type flipper g) (type u32 pa bytes) (ignorable g pa bytes))
  nil)

(defmacro gx-page-idx (pa)
  "4 KiB page index into FL-HOST-PAGES for MEM1 or Wii MEM2, or +HOST-PAGES+ if out of range"
  (let ((a (gensym "A")))
    `(let ((,a ,pa))
       (cond ((< ,a +mem-size+) (ash ,a -12))
             ((and (>= ,a +mem2-base+) (< ,a (+ +mem2-base+ +mem2-size+)))
              (+ +mem1-pages+ (ash (- ,a +mem2-base+) -12)))
             (t +host-pages+)))))

(defmacro gx-touch (g pa n)
  "before an access of N (1-8, a constant) bytes of MEM1 or MEM2 at PA: the host's copies there written back"
  (let ((pages (gensym "PAGES")) (a (gensym "PA")) (i0 (gensym "I0")) (i1 (gensym "I1")))
    (if (> n 1)
        `(let* ((,pages (fl-host-pages ,g)) (,a ,pa)
                (,i0 (gx-page-idx ,a)) (,i1 (gx-page-idx (+ ,a ,(- n 1)))))
           (when (and (< ,i0 +host-pages+) (< ,i1 +host-pages+)
                      (/= (logior (aref ,pages ,i0) (aref ,pages ,i1)) 0))
             (gx-host-write-back ,g ,a ,n)))
        `(let* ((,pages (fl-host-pages ,g)) (,a ,pa) (,i0 (gx-page-idx ,a)))
           (when (and (< ,i0 +host-pages+) (/= (aref ,pages ,i0) 0))
             (gx-host-write-back ,g ,a ,n))))))

(defun gx-mem-valid-p (g a n)
  "true when [A, A+N) lies within MEM1, or Wii MEM2 when FL-MEM2-EN is 1"
  (declare (type flipper g) (type u32 a n))
  (let ((end (+ (the u64 a) n)))
    (declare (type u64 end))
    (or (<= end +mem-size+)
        (and (= (fl-mem2-en g) 1)
             (>= a +mem2-base+)
             (<= end (+ +mem2-base+ +mem2-size+))))))

(defun gx-read8 (g a)
  (declare (type flipper g) (type u32 a))
  (if (gx-mem-valid-p g a 1) (progn (gx-touch g a 1) (mem-read 8 a)) (progn (gx-gap g +gap-memory+) 0)))

(defun gx-read16 (g a)
  (declare (type flipper g) (type u32 a))
  (if (gx-mem-valid-p g a 2) (progn (gx-touch g a 2) (mem-read 16 a)) (progn (gx-gap g +gap-memory+) 0)))

(defun gx-read32 (g a)
  (declare (type flipper g) (type u32 a))
  (if (gx-mem-valid-p g a 4) (progn (gx-touch g a 4) (mem-read 32 a)) (progn (gx-gap g +gap-memory+) 0)))

(defun gx-write8 (g a v)
  (declare (type flipper g) (type u32 a) (type u8 v))
  (if (gx-mem-valid-p g a 1) (progn (gx-touch g a 1) (mem-write 8 a v)) (gx-gap g +gap-memory+))
  nil)

;;; ---- register fields ---------------------------------------------------------------------------

(defmacro bp (g reg) `(aref (fl-bp ,g) ,reg))
(defmacro bpf (g reg pos size) `(ldb (byte ,size ,pos) (aref (fl-bp ,g) ,reg)))
(defmacro cpr (g reg) `(aref (fl-cp ,g) ,reg))
(defmacro xr (g addr) `(aref (fl-xr ,g) (- ,addr #x1000)))

(defun xf-float (g addr)
  "XF memory word ADDR as a single float"
  (declare (type flipper g) (type u32 addr))
  (bits-f32 (aref (fl-xf g) (logand addr #x7FF))))

(defun clamp-s32 (v)
  "an integer kept to a signed 32-bit's range"
  (declare (type (signed-byte 64) v))
  (the (signed-byte 32) (cond ((< v -2147483648) -2147483648) ((> v 2147483647) 2147483647) (t v))))

(defun xr-float (g addr)
  (declare (type flipper g) (type u32 addr))
  (bits-f32 (aref (fl-xr g) (- addr #x1000))))

;;; ---- the EFB as a GPU host's targets ---------------------------------------------------------------
;;; Its colour as RGBA8 (the pixel format applies when it is read back or copied) and its depth's
;;; 24 bits, as formats a host plans targets for (src/core/texfmt.lisp)

(deftexfmt gx-efb-rgba8 (:code #x18100 :usage (:color) :props (:endian :little))
  (32 (r 8 unorm) (g 8 unorm) (b 8 unorm) (a 8 unorm)))
(deftexfmt gx-efb-z24 (:code #x18200 :usage (:depth) :channels (d 0 0 1) :props (:endian :little))
  (24 (d 24 unorm)))
