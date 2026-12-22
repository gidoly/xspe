;;;; cmd.lisp - GX's command stream: the opcodes, the CP, XF and BP writes, display lists, draws and their primitives.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The stream is bytes, big-endian, an opcode then what it takes ([LIBOGC]
;;;; gx.h's GX_LOAD_*_REG macros and GX_Begin; [YAGCD] chapter 5):
;;;;
;;;;   00h          NOP
;;;;   08h r v      LOAD_CP_REG: CP register r (8 bits) = v (32)
;;;;   10h n a v..  LOAD_XF_REG: n + 1 words (16 bits) from XF address a (16)
;;;;   20h-38h i w  LOAD_INDX_A-D: (w >> 12) + 1 words to XF address w & FFFh,
;;;;                from element i (16 bits) of array 12-15 (CP ACh-AFh, BCh-BFh)
;;;;   40h a s      CALL_DL: s bytes of commands at a (32 bits each)
;;;;   44h, 48h     a performance metric; INVL_VC, the vertex cache: nothing here
;;;;   61h w        LOAD_BP_REG: BP register w >> 24 = w & FFFFFFh, through the
;;;;                mask BP FEh set for this one write
;;;;   80h-BFh n    a draw of n (16 bits) vertices of vertex format op & 7:
;;;;                quads (80h, 88h), triangles (90h), a strip (98h), a fan
;;;;                (A0h), lines (A8h), a line strip (B0h), points (B8h)
;;;;
;;;; BP writes that act: 45h the draw-done (the pixel engine's finish), 47h a
;;;; token, 48h a token with its interrupt, 52h a copy (copy.lisp), 65h a TLUT
;;;; load (bits 0-9 its place in texture memory's upper half in 512-byte
;;;; units, 10-20 its size in 32-byte lines, from memory at BP 64h * 32).
;;;; E0h-E7h with bit 23 set are the TEV's constants, kept apart from its
;;;; registers ([LIBOGC] GX_SetTevKColor).

(in-package :isa.gx)

(defun xf-write (g addr v)
  (declare (type flipper g) (type u32 addr v))
  (gx-host-flush g)
  (cond ((< addr #x800) (setf (aref (fl-xf g) addr) v))
        ((and (>= addr #x1000) (< addr (+ #x1000 +xr-count+))) (setf (aref (fl-xr g) (- addr #x1000)) v))
        (t nil))
  nil)

(defun tlut-load (g v)
  (declare (type flipper g) (type u32 v))
  (let ((src (ash (bpf g #x64 0 24) 5)) (at (* 512 (ldb (byte 10 0) v))) (bytes (* 32 (ldb (byte 11 10) v))))
    (declare (type u32 src at bytes))
    (dotimes (i bytes)
      (setf (aref (fl-tmem g) (logand (+ at i) (- +tmem-size+ 1))) (gx-read8 g (+ src i)))))
  nil)

(defun bp-write (g w)
  "LOAD_BP_REG's word W"
  (declare (type flipper g) (type u32 w))
  (let* ((reg (ldb (byte 8 24) w)) (v (ldb (byte 24 0) w)) (mask (fl-bp-mask g)))
    (declare (type u8 reg) (type u32 v mask))
    (gx-host-flush g)
    (cond ((= reg #xFE) (setf (fl-bp-mask g) v))
          ((and (>= reg #xE0) (<= reg #xE7) (logbitp 23 v))
           (setf (aref (fl-kreg g) (- reg #xE0)) v (fl-bp-mask g) #xFFFFFF))
          (t
           (setf (aref (fl-bp g) reg) (logior (logand (aref (fl-bp g) reg) (logxor mask #xFFFFFF)) (logand v mask))
                 (fl-bp-mask g) #xFFFFFF)
           (case reg
             (#x45 (setf (fl-finish g) (wrap 32 (+ (fl-finish g) 1))))
             (#x47 (setf (fl-token g) (ldb (byte 16 0) v)))
             (#x48 (setf (fl-token g) (ldb (byte 16 0) v) (fl-token-int g) (wrap 32 (+ (fl-token-int g) 1))))
             (#x52 (gx-copy g))
             (#x65 (tlut-load g v))
             (t nil)))))
  nil)

(defun prim-slot (prim n)
  "the slot vertex N of a primitive PRIM (the opcode's high five bits) takes"
  (declare (type u8 prim) (type u32 n))
  (case prim
    ((#x80 #x88) (logand n 3))
    ((#x90 #x98) (mod n 3))
    (#xA0 (if (= n 0) 0 (+ 1 (logand (- n 1) 1))))
    ((#xA8 #xB0) (logand n 1))
    (t 0)))

(defun assemble (g prim n)
  "the primitives vertex N (just transformed) completes"
  (declare (type flipper g) (type u8 prim) (type u32 n))
  (case prim
    ((#x80 #x88) (when (= (logand n 3) 3) (gx-host-triangle g 0 1 2) (gx-host-triangle g 0 2 3)))
    (#x90 (when (= (mod n 3) 2) (gx-host-triangle g 0 1 2)))
    (#x98 (when (>= n 2)
            (let ((a (mod (- n 2) 3)) (b (mod (- n 1) 3)) (c (mod n 3)))
              (declare (type (unsigned-byte 2) a b c))
              (if (= (logand n 1) 1) (gx-host-triangle g b a c) (gx-host-triangle g a b c)))))
    (#xA0 (when (>= n 2) (gx-host-triangle g 0 (+ 1 (logand (- n 2) 1)) (+ 1 (logand (- n 1) 1)))))
    (#xA8 (when (= (logand n 1) 1) (gx-line g 0 1)))
    (#xB0 (when (>= n 1) (gx-line g (logand (- n 1) 1) (logand n 1))))
    (#xB8 (gx-point g 0))
    (t nil))
  nil)

(defun draw-vertex (g)
  "the vertex in BUF, the draw's next"
  (declare (type flipper g))
  (let ((prim (logand (fl-op g) #xF8)) (n (fl-vtx-n g)))
    (declare (type u8 prim) (type u32 n))
    (let ((t0 (gx-host-clock)))
      (declare (type u64 t0))
      (gx-vertex g (logand (fl-op g) 7) (prim-slot prim n))
      (setf (fl-vertices g) (wrap 64 (+ (fl-vertices g) 1))
            (fl-xform-usec g) (wrap 64 (+ (fl-xform-usec g) (- (max (gx-host-clock) t0) t0)))))
    (assemble g prim n)
    (setf (fl-vtx-n g) (+ n 1) (fl-vtx-left g) (- (fl-vtx-left g) 1))
    (if (= (fl-vtx-left g) 0)
        (setf (fl-state g) 0)
        (setf (fl-have g) 0 (fl-need g) (fl-vtx-size g))))
  nil)

(defun buf-u16 (g i) (declare (type flipper g) (type u8 i)) (logior (ash (aref (fl-buf g) i) 8) (aref (fl-buf g) (+ i 1))))
(defun buf-u32 (g i)
  (declare (type flipper g) (type u8 i))
  (logior (ash (buf-u16 g i) 16) (buf-u16 g (+ i 2))))

(defun command (g)
  "the command in OP and BUF, whole"
  (declare (type flipper g))
  (let ((op (fl-op g)))
    (declare (type u8 op))
    (setf (fl-state g) 0)
    (cond ((= op #x08) (gx-host-flush g) (setf (aref (fl-cp g) (aref (fl-buf g) 0)) (buf-u32 g 1)))
          ((= op #x10) (setf (fl-xf-left g) (+ (buf-u16 g 0) 1) (fl-xf-addr g) (buf-u16 g 2)
                             (fl-state g) 2 (fl-need g) 4 (fl-have g) 0))
          ((and (>= op #x20) (<= op #x38))
           (let* ((array (+ 12 (ash (- op #x20) -3))) (w (buf-u16 g 2))
                  (from (wrap 32 (+ (cpr g (+ #xA0 array)) (* (buf-u16 g 0) (cpr g (+ #xB0 array)))))))
             (declare (type u8 array) (type u32 w from))
             (dotimes (i (+ (ldb (byte 4 12) w) 1))
               (xf-write g (+ (ldb (byte 12 0) w) i) (gx-read32 g (wrap 32 (+ from (* 4 i))))))))
          ((= op #x40) (gx-call g (buf-u32 g 0) (buf-u32 g 4)))
          ((= op #x61) (bp-write g (buf-u32 g 0)))
          (t ;; a draw
           (let ((count (buf-u16 g 0)) (size (vertex-bytes g (logand op 7))))
             (declare (type u32 count size))
             (setf (fl-draws g) (wrap 64 (+ (fl-draws g) 1)) (fl-vtx-n g) 0)
             (cond ((= count 0) nil)
                   ((> size +vertex-bytes+) (gx-gap g +gap-format+))
                   ((= size 0) (setf (fl-vtx-left g) count) (dotimes (i count) (draw-vertex g)))
                   (t (setf (fl-vtx-size g) size (fl-vtx-left g) count (fl-state g) 3 (fl-need g) size
                            (fl-have g) 0)))))))
  nil)

(defun gx-fifo-byte (g b)
  "one byte of the command stream"
  (declare (type flipper g) (type u8 b))
  (case (fl-state g)
    (0 (setf (fl-op g) b (fl-have g) 0 (fl-commands g) (wrap 64 (+ (fl-commands g) 1)))
       (let ((need (cond ((= b #x08) 5) ((= b #x10) 4) ((and (>= b #x20) (<= b #x38) (= (logand b 7) 0)) 4)
                         ((= b #x40) 8) ((= b #x61) 4) ((and (>= b #x80) (< b #xC0)) 2)
                         ((or (= b #x00) (= b #x44) (= b #x48)) 0)
                         (t (gx-gap g +gap-opcode+) 0))))
         (declare (type u8 need))
         (when (> need 0) (setf (fl-state g) 1 (fl-need g) need))))
    (2 (setf (aref (fl-buf g) (fl-have g)) b (fl-have g) (+ (fl-have g) 1))
       (when (= (fl-have g) 4)
         (xf-write g (fl-xf-addr g) (buf-u32 g 0))
         (setf (fl-xf-addr g) (logand (+ (fl-xf-addr g) 1) #xFFFF) (fl-xf-left g) (- (fl-xf-left g) 1) (fl-have g) 0)
         (when (= (fl-xf-left g) 0) (setf (fl-state g) 0))))
    (t (setf (aref (fl-buf g) (fl-have g)) b (fl-have g) (+ (fl-have g) 1))
       (when (= (fl-have g) (fl-need g))
         (if (= (fl-state g) 3) (draw-vertex g) (command g)))))
  nil)

(defun gx-fifo-reset (g)
  "discard any partial command in the FIFO stream"
  (declare (type flipper g))
  (setf (fl-state g) 0 (fl-op g) 0 (fl-need g) 0 (fl-have g) 0
        (fl-xf-addr g) 0 (fl-xf-left g) 0 (fl-vtx-left g) 0 (fl-vtx-size g) 0 (fl-vtx-n g) 0)
  nil)

(defun gx-fifo-push (g bytes v)
  "a write of BYTES (1, 2, 4 or 8) bytes V to the write-gather pipe, its high byte first"
  (declare (type flipper g) (type (unsigned-byte 4) bytes) (type u64 v))
  (dotimes (i bytes)
    (gx-fifo-byte g (ldb (byte 8 (* 8 (- bytes 1 i))) v)))
  nil)

(defun gx-call (g addr size)
  "the display list of SIZE bytes at ADDR"
  (declare (type flipper g) (type u32 addr size))
  (if (= (fl-in-call g) 1)
      (gx-gap g +gap-call+)
      (progn
        (setf (fl-in-call g) 1)
        (dotimes (i size) (gx-fifo-byte g (gx-read8 g (wrap 32 (+ addr i)))))
        ;; a list that ends in the middle of a command leaves nothing behind
        (setf (fl-state g) 0 (fl-in-call g) 0)))
  nil)
