;;;; detile.lisp - a texture layout's detile shader, written from the machine's own offset function.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A GPU that lays its textures out in tiles describes the layout once: a
;;;; lane function (core DEFLANE) from a byte's place (x its byte in the row,
;;;; y its row, z its slice) and the layout's own words to the byte's offset
;;;; in the guest's bytes (the Switch's MX-BL-OFFSET, src/dev/gpu/nvgpu/gob.lisp).
;;;; DEFINE-DETILE makes the compute shader that lays such a texture out in
;;;; packed rows from that function's body, through SX (sx.lisp): no layout
;;;; is written here, and none is done on the CPU. This is the Vita's way
;;;; (docs/texfmt.md, "Layouts": one integer form is both the CPU's function
;;;; and, through SX, the presenter's compute shader, src/isel/gxmvktx.lisp),
;;;; with the form kept by core DEFLANE.
;;;;
;;;; DETILE-FORM puts a lane's body into the terms of SX before SX reads it:
;;;; a call of a lane is its body with the arguments put in; a constant
;;;; +NAME+ is (sx-const +NAME+); (wrap n x) is x for n of 32 or more (every
;;;; operation is modulo 2^32) and a mask below; let* is let, progn its last
;;;; form, declarations go; (ash x k) by a form is (shl x k), or (shr x k)
;;;; for k = (- e) (a lane names a right shift by a form so); truncate and
;;;; rem of values that are not negative are OpSDiv and OpSRem.
;;;;
;;;;   (define-detile name lane n)   NAME, the dispatch of LANE's shader; LANE
;;;;                                 takes (x y z) and N words of its own
;;;;   (detile-reserve p src-bytes out-bytes)
;;;;                                 a block of the upload space -> its offset
;;;;                                 AT, or #xFFFFFFFF when it has no room: the
;;;;                                 caller puts the guest's bytes at AT + 64
;;;;   (name p at row-bytes rows word e1 .. eN)
;;;;                                 the shader over the last block reserved
;;;;                                 -> the offset of the packed rows (for
;;;;                                 host-vkp-texture-copy), or #xFFFFFFFF when
;;;;                                 the shader cannot be made
;;;;   (name-close p)                its pipeline destroyed (the device closes)
;;;;
;;;; The block at a dynamic offset of set 1 binding 2 (words): 0 the output
;;;; words, 1 the source's first word (16), 2 the output's first word, 3 the
;;;; bytes of a packed row, 4 the rows of a slice, 5 the last word a read may
;;;; take, 6 invocations a row of the dispatch, 7 1 when four bytes of the
;;;; output that start at a multiple of 4 are four bytes of the source that
;;;; do (the word path: one offset, one load; else four of each), 8 on the
;;;; layout's own words. Word w of the output is byte 4w (to 4w + 3) of the
;;;; packed rows: x = i rem row-bytes, y = (i / row-bytes) rem rows, z =
;;;; i / (row-bytes rows).
;;;;
;;;; The bound: a block is at most 16 MiB (the window of binding 2,
;;;; GCN_DATA_BYTES), so each offset the shader works out is less than 2^24,
;;;; and SX's 32-bit arithmetic gives the lane's exact value: its +, *, left
;;;; shifts, AND and OR are the same modulo 2^32 as in 64 bits, and its right
;;;; shifts take only the place and the layout's words, each less than 2^31.
;;;; A texture past the bound is the caller's to refuse.

(in-package :present)

;;; ---- the blocks and the shader -------------------------------------------------------------------------------

(defconstant +detile-window+ #x1000000) ; the bytes of binding 2's window: a block's most

(declaim (type u32 *detile-out* *detile-dst*))
(defparameter *detile-out* 0)           ; the last block's output words
(defparameter *detile-dst* 0)           ; and its output's first word

(defun detile-block-room-p (p at end-bytes)
  "true when a detile block of END-BYTES at AT fits inside both P's upload buffer and +DETILE-WINDOW+"
  (declare (type present p) (type u32 at end-bytes))
  (and (<= (+ at end-bytes) (pr-upload-size p)) (<= end-bytes +detile-window+)
       (<= at (- (pr-upload-size p) +detile-window+))))

(defun detile-reserve (p src-bytes out-bytes)
  "a block of the upload space for SRC-BYTES of the guest's and OUT-BYTES of packed rows -> its offset, or
   #xFFFFFFFF when the frame's upload space or the window has no room"
  (declare (type present p) (type u32 src-bytes out-bytes))
  (let* ((at (logand (+ (pr-upload p) 255) (lognot 255)))
         (src-words (floor (+ src-bytes 3) 4))
         (dst (logand (+ 16 src-words 3) (lognot 3)))  ; 16 bytes aligned, for any texel's copy
         (out-words (floor (+ out-bytes 3) 4))
         (end (* 4 (+ dst out-words))))
    (declare (type u32 at src-words dst out-words end))
    (when (or (> (+ src-bytes 64) +detile-window+) (> out-bytes +detile-window+) (not (detile-block-room-p p at end)))
      (return-from detile-reserve #xFFFFFFFF))
    (setf (pr-upload p) (+ at end) *detile-out* out-words *detile-dst* dst)
    (host-vkp-put32 at out-words)
    (host-vkp-put32 (+ at 4) 16)
    (host-vkp-put32 (+ at 8) dst)
    (host-vkp-put32 (+ at 20) (max 16 (+ 15 src-words)))
    (host-vkp-put32 (+ at 56) 0)
    at))

(defun detile-begin ()
  "begin a 64-lane detile compute graph (flat SSBO at set 1 binding 2)"
  (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0)
  (sxg-begin))

(defun detile-compile-spv ()
  "close the detile graph and compile it via grvspv -> word count in ISEL:*GS-WORDS*, or 0"
  (sxg-end)
  (setq isel:*gs-sb-flat* 1 isel:*gs-sb-set* 1 isel:*gs-sb-base* 2 isel:*gs-sb-readonly* 0
        isel:*gs-local-x* 64 isel:*gs-local-y* 1 isel:*gs-local-z* 1
        isel:*gs-nan-preserve* 0 isel:*gs-denorm-preserve* 0 isel:*gs-use-iface* 0 isel:*gs-harness* 0
        isel:*gs-const-pool-words* 0 isel:*gs-priv-words* 0 isel:*gs-raster-mem-bits* 0
        isel::*gs-ban-srem* #.(if (driver-banned :spirv "OpSRem") 1 0))
  (isel:grvspv-compile-stage (gfx-code shade-stage compute)))

(defun detile-pipeline-of (p)
  "the module built since DETILE-BEGIN, ended, as a compute pipeline -> its handle, 0 on failure"
  (declare (type present p))
  (let ((n (detile-compile-spv)) (pipe 0))
    (declare (type u32 n) (type u64 pipe))
    (when (> n 0)
      (let ((module (present-vk-module (pr-device p) isel:*gs-words* n)))
        (declare (type u64 module))
        (unless (= module 0)
          (setq pipe (host-vkp-compute-pipeline module))
          (host-vk-destroy-shader-module (pr-device p) module 0))))
    pipe))

(defun detile-run (p pipe at row-bytes rows word)
  "PIPE over the last block DETILE-RESERVE gave, at AT (its words 8 on from the caller) -> the packed rows' offset"
  (declare (type present p) (type u64 pipe) (type u32 at row-bytes rows word))
  (let* ((out-words (max 1 *detile-out*)) (groups (floor (+ out-words 63) 64))
         (gx (min groups 32768)) (gy (floor (+ groups gx -1) gx)))
    (declare (type u32 out-words groups gx gy))
    (host-vkp-put32 (+ at 12) row-bytes)
    (host-vkp-put32 (+ at 16) rows)
    (host-vkp-put32 (+ at 24) (* 64 gx))
    (host-vkp-put32 (+ at 28) word)
    (present-end-pass p)
    (host-vkp-compute-dispatch pipe at 0 0 gx gy 1)
    (+ at (* 4 *detile-dst*))))

(defun detile-dispatch-to-image (p pipe at count src dst dw dh mode w8 w9 w10 w11 w12 w13 end image level layer w h)
  "write detile block header words, run PIPE, and copy packed output into IMAGE -> 0, or 2 if PIPE is 0"
  (declare (type present p) (type u64 pipe)
           (type u32 at count src dst dw dh mode w8 w9 w10 w11 w12 w13 end image level layer w h))
  (when (= pipe 0) (return-from detile-dispatch-to-image 2))
  (host-vkp-put32 at count) (host-vkp-put32 (+ at 4) src) (host-vkp-put32 (+ at 8) dst)
  (host-vkp-put32 (+ at 20) (- end 1)) (host-vkp-put32 (+ at 32) w8) (host-vkp-put32 (+ at 36) w9)
  (host-vkp-put32 (+ at 40) w10) (host-vkp-put32 (+ at 44) w11)
  (host-vkp-put32 (+ at 48) w12) (host-vkp-put32 (+ at 52) w13)
  (setf (pr-upload p) (+ at (* 4 end)) *detile-out* count *detile-dst* dst)
  (let ((packed (detile-run p pipe at dw dh mode)))
    (declare (type u32 packed))
    (host-vkp-texture-copy image level layer w h 1 packed))
  0)

;; (define-detile name lane n): NAME, the dispatch of the detile shader of LANE, a lane function of (x y z) and N
;; words of its layout; its pipeline made at first use (*NAME-PIPE*)
(defmacro define-detile (name lane n)
  (let ((pipe (intern (format nil "*~A-PIPE*" (symbol-name name)) (symbol-package name)))
        (body (intern (format nil "~A-BODY" (symbol-name name)) (symbol-package name)))
        (close (intern (format nil "~A-CLOSE" (symbol-name name)) (symbol-package name)))
        (es (loop for k below n collect (intern (format nil "E~D" k) :present))))
    `(progn
       (declaim (type u64 ,pipe))
       (defparameter ,pipe 0)
       (define-detile-body ,name ,lane ,n)
       (defun ,close (p)
         (declare (type present p))
         (unless (= ,pipe 0) (host-vk-destroy-pipeline (pr-device p) ,pipe 0))
         (setq ,pipe 0)
         nil)
       (defun ,name (p at row-bytes rows word ,@es)
         "the detile shader over the block at AT (DETILE-RESERVE) -> the packed rows' offset, or #xFFFFFFFF"
         (declare (type present p) (type u32 at row-bytes rows word ,@es))
         (when (= ,pipe 0)
           (detile-begin)
           (,body)
           (setq ,pipe (detile-pipeline-of p)))
         (if (= ,pipe 0)
             #xFFFFFFFF
             (progn
               ,@(loop for e in es for k from 8 collect `(host-vkp-put32 (+ at ,(* 4 k)) ,e))
               (detile-run p ,pipe at row-bytes rows word)))))))
