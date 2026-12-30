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
;;;; The bound: a block is at most 16 MiB, and at most what binding 2 shows
;;;; (GCN_DATA_BYTES, less than that when the upload space is small), so each
;;;; offset the shader works out is less than 2^24, and SX's 32-bit arithmetic
;;;; gives the lane's exact value: its +, *, left shifts, AND and OR are the
;;;; same modulo 2^32 as in 64 bits, and its right shifts take only the place
;;;; and the layout's words, each less than 2^31.
;;;; A texture past the bound is the caller's to refuse.

(in-package :present)

;;; ---- the blocks and the shader -------------------------------------------------------------------------------

(defconstant +detile-window+ #x1000000) ; a block's most bytes, whatever binding 2 shows

(defun present-detile-window ()
  "the most bytes of a detile block here: what binding 2 shows of the upload space, 16 MiB at most"
  (min +detile-window+ (present-gcn-data-bytes)))

(declaim (type u32 *detile-out* *detile-dst*))
(defparameter *detile-out* 0)           ; the last block's output words
(defparameter *detile-dst* 0)           ; and its output's first word

(defun detile-room-p (at end-bytes size chunk shown)
  "true when END-BYTES at AT end before SIZE and in the SHOWN bytes of binding 2, which starts at AT and stays in AT's CHUNK"
  (declare (type u32 at end-bytes size chunk shown))
  (and (<= (+ (the u64 at) end-bytes) size)
       (<= end-bytes (min shown +detile-window+))
       (<= (+ (the u64 (mod at (max 1 chunk))) shown) chunk)))

(defun detile-block-room-p (p at end-bytes)
  "true when a detile block of END-BYTES at AT fits in P's upload space and in what binding 2 shows from AT"
  (declare (type present p) (type u32 at end-bytes))
  (detile-room-p at end-bytes (pr-upload-size p) (host-vkp-upload-chunk) (present-gcn-data-bytes)))

(defun detile-place (p end-bytes)
  "where a detile block of END-BYTES goes in P's upload space, in the next chunk of the slot when this one has no room for
   what binding 2 shows -> its offset, or #xFFFFFFFF: the slot has no room, or no slot has"
  (declare (type present p) (type u32 end-bytes))
  (when (> end-bytes (present-detile-window)) (return-from detile-place #xFFFFFFFF))
  (flet ((next () (logand (+ (pr-upload p) 255) (lognot 255))))
    (unless (detile-block-room-p p (next) end-bytes)
      (present-upload-room p (+ 255 (present-gcn-data-bytes))))
    (if (detile-block-room-p p (next) end-bytes) (next) #xFFFFFFFF)))

(defun detile-reserve (p src-bytes out-bytes)
  "a block of the upload space for SRC-BYTES of the guest's and OUT-BYTES of packed rows -> its offset, or
   #xFFFFFFFF when the frame's upload space or the window has no room"
  (declare (type present p) (type u32 src-bytes out-bytes))
  (when (or (> src-bytes +detile-window+) (> out-bytes +detile-window+)) (return-from detile-reserve #xFFFFFFFF))
  (let* ((src-words (floor (+ src-bytes 3) 4))
         (dst (logand (+ 16 src-words 3) (lognot 3)))  ; 16 bytes aligned, for any texel's copy
         (out-words (floor (+ out-bytes 3) 4))
         (end (* 4 (+ dst out-words)))
         (at (detile-place p end)))
    (declare (type u32 at src-words dst out-words end))
    (when (= at #xFFFFFFFF) (return-from detile-reserve #xFFFFFFFF))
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

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(detile-dispatch-ssbo)))

(defun detile-dispatch-ssbo (p pipe src-goff src-bytes dst-goff dst-bytes row-bytes rows pitch mode preserve-dst
                             w8 w9 w10 w11)
  "Dispatch detile/retile PIPE between GPU-resident SSBO offsets SRC-GOFF and DST-GOFF -> 1 on GPU, 0 fallback.
   MODE 1 = tiled->linear word path, MODE 2 = linear->tiled word path (requires 4B-aligned row-bytes & pitch)."
  (declare (type present p) (type u64 pipe)
           (type u32 src-goff src-bytes dst-goff dst-bytes row-bytes rows pitch mode preserve-dst w8 w9 w10 w11))
  (when (or (= pipe 0) (= (pr-open p) 0) (= src-bytes 0) (= dst-bytes 0) (= row-bytes 0) (= rows 0)
            (/= (logand dst-goff #x80000000) 0)
            (< pitch row-bytes) (/= (logand row-bytes 3) 0) (/= (logand pitch 3) 0)
            (and (/= mode 1) (/= mode 2)))
    (return-from detile-dispatch-ssbo 0))
  (let* ((lin-bytes64 (* (the u64 pitch) (the u64 rows)))
         (src-total64 (+ 64 (ash (ash (+ (the u64 src-bytes) 3) -2) 2)))
         (dst-off64 (ash (ash (+ src-total64 15) -4) 4))
         (end64 (+ dst-off64 (the u64 dst-bytes))))
    (declare (type u64 lin-bytes64 src-total64 dst-off64 end64))
    (when (or (= lin-bytes64 0)
              (> lin-bytes64 (if (= mode 1) (the u64 dst-bytes) (the u64 src-bytes)))
              (> end64 (the u64 +detile-window+)))
      (return-from detile-dispatch-ssbo 0))
    (let* ((lin-words (wrap 32 (ash lin-bytes64 -2)))
           (src-words (ash (+ src-bytes 3) -2))
           (dst-words (ash (+ dst-bytes 3) -2))
           (at (detile-reserve p src-bytes dst-bytes)))
      (declare (type u32 lin-words src-words dst-words at))
      (when (or (= lin-words 0) (= at #xFFFFFFFF))
        (return-from detile-dispatch-ssbo 0))
      (let* ((dst-w *detile-dst*)
             (dst-at (+ at (* 4 dst-w)))
             (max-w (if (= mode 2)
                        dst-words
                        (max 16 (+ 15 src-words))))
             (groups (floor (+ (max 1 lin-words) 63) 64))
             (gx (min groups 32768))
             (gy (floor (+ groups gx -1) gx)))
        (declare (type u32 dst-w dst-at max-w groups gx gy))
        (when (= (host-vkp-copy-ssbo (+ at 64) src-goff src-bytes) 0)
          (return-from detile-dispatch-ssbo 0))
        (when (and (/= preserve-dst 0) (= (host-vkp-copy-ssbo dst-at dst-goff dst-bytes) 0))
          (return-from detile-dispatch-ssbo 0))
        (host-vkp-put32 at lin-words)
        (host-vkp-put32 (+ at 12) row-bytes)
        (host-vkp-put32 (+ at 16) rows)
        (host-vkp-put32 (+ at 20) max-w)
        (host-vkp-put32 (+ at 24) (* 64 gx))
        (host-vkp-put32 (+ at 28) mode)
        (host-vkp-put32 (+ at 32) w8)
        (host-vkp-put32 (+ at 36) w9)
        (host-vkp-put32 (+ at 40) w10)
        (host-vkp-put32 (+ at 44) w11)
        (host-vkp-put32 (+ at 56) pitch)
        (setq *detile-out* lin-words)
        (present-end-pass p)
        (when (= (host-vkp-compute-dispatch pipe at 0 0 gx gy 1) 0)
          (return-from detile-dispatch-ssbo 0))
        (if (= (host-vkp-copy-ssbo dst-goff dst-at dst-bytes) 0) 0 1)))))

;; (define-detile name lane n): NAME, the dispatch of the detile shader of LANE, a lane function of (x y z) and N
;; words of its layout; its pipeline made at first use (*NAME-PIPE*)
(defmacro define-detile (name lane n &optional retile)
  (let ((pipe (intern (format nil "*~A-PIPE*" (symbol-name name)) (symbol-package name)))
        (body (intern (format nil "~A-BODY" (symbol-name name)) (symbol-package name)))
        (pso-fn (intern (format nil "~A-PIPE" (symbol-name name)) (symbol-package name)))
        (close (intern (format nil "~A-CLOSE" (symbol-name name)) (symbol-package name)))
        (es (loop for k below n collect (intern (format nil "E~D" k) :present))))
    `(progn
       (declaim (type u64 ,pipe))
       (defparameter ,pipe 0)
       (define-detile-body ,name ,lane ,n ,retile)
       (defun ,pso-fn (p)
         "Return (compiling once per presenter lifetime) the Vulkan detile compute pipeline handle -> u64 or 0."
         (declare (type present p))
         (when (= ,pipe 0)
           (detile-begin)
           (,body)
           (setq ,pipe (detile-pipeline-of p)))
         ,pipe)
       (defun ,close (p)
         (declare (type present p))
         (unless (= ,pipe 0) (host-vk-destroy-pipeline (pr-device p) ,pipe 0))
         (setq ,pipe 0)
         nil)
       (defun ,name (p at row-bytes rows word ,@es)
         "the detile shader over the block at AT (DETILE-RESERVE) -> the packed rows' offset, or #xFFFFFFFF"
         (declare (type present p) (type u32 at row-bytes rows word ,@es))
         (let ((pl (,pso-fn p)))
           (declare (type u64 pl))
           (if (= pl 0)
               #xFFFFFFFF
               (progn
                 ,@(loop for e in es for k from 8 collect `(host-vkp-put32 (+ at ,(* 4 k)) ,e))
                 (detile-run p pl at row-bytes rows word))))))))

;;; ---- host-neutral grv compute index/stride repack (idxrepackbody.lisp) --------------------------------------

(declaim (type u64 *idxrepack-pipe*))
(defparameter *idxrepack-pipe* 0)

(defun idxrepack-reset ()
  "Reset cached Vulkan idxrepack pipeline handle to 0 on presenter open."
  (setq *idxrepack-pipe* 0)
  nil)

(defun idxrepack-close (p)
  "Destroy cached Vulkan idxrepack compute pipeline on presenter close."
  (declare (type present p))
  (when (and (/= *idxrepack-pipe* 0) (/= (pr-device p) 0))
    (host-vk-destroy-pipeline (pr-device p) *idxrepack-pipe* 0))
  (setq *idxrepack-pipe* 0)
  nil)

(defun present-gpu-idxrepack (p mode lanes out-bytes src-gva src-bytes flags const-a aux)
  "Dispatch shared grv compute IDXREPACK-BODY into P's upload buffer -> output byte offset, or #xFFFFFFFF.
   Stages SRC-BYTES from SRC-GVA (when > 0) after the 64-byte header, dispatches LANES items, and returns
   the 16-byte-aligned output offset inside the upload ring (valid for the current upload epoch)."
  (declare (type present p)
           (type u32 mode lanes out-bytes src-bytes flags const-a aux)
           (type u64 src-gva))
  (when (or (= (pr-open p) 0) (= (pr-cb p) 0) (= lanes 0) (= out-bytes 0))
    (return-from present-gpu-idxrepack #xFFFFFFFF))
  (when (= *idxrepack-pipe* 0)
    (detile-begin)
    (idxrepack-body)
    (setq *idxrepack-pipe* (detile-pipeline-of p)))
  (when (= *idxrepack-pipe* 0)
    (return-from present-gpu-idxrepack #xFFFFFFFF))
  (when (or (> (+ src-bytes 64) +detile-window+)
            (> out-bytes +detile-window+))
    (return-from present-gpu-idxrepack #xFFFFFFFF))
  (let* ((src-words (ash (+ src-bytes 3) -2))
         (dst-word (logand (+ 16 src-words 3) (lognot 3)))
         (out-words (ash (+ out-bytes 3) -2))
         (end-bytes (* 4 (+ dst-word out-words)))
         (at (detile-place p end-bytes))
         (up-gen (pr-uploads p)))
    (declare (type u32 src-words dst-word out-words end-bytes at up-gen))
    (when (or (= at #xFFFFFFFF) (= (pr-cb p) 0))
      (return-from present-gpu-idxrepack #xFFFFFFFF))
    (when (> src-bytes 0)
      (when (or (= (present-guest-put (+ at 64) src-gva src-bytes) 0)
                (= (pr-cb p) 0)
                (/= (pr-uploads p) up-gen))
        (return-from present-gpu-idxrepack #xFFFFFFFF)))
    (let* ((groups (floor (+ lanes 63) 64))
           (gx (min groups 32768))
           (gy (floor (+ groups gx -1) gx))
           (last-src (if (= src-words 0) 15 (+ 15 src-words))))
      (declare (type u32 groups gx gy last-src))
      (host-vkp-put32 at lanes)
      (host-vkp-put32 (+ at 4) 16)
      (host-vkp-put32 (+ at 8) dst-word)
      (host-vkp-put32 (+ at 12) mode)
      (host-vkp-put32 (+ at 16) flags)
      (host-vkp-put32 (+ at 20) last-src)
      (host-vkp-put32 (+ at 24) (* 64 gx))
      (host-vkp-put32 (+ at 28) const-a)
      (host-vkp-put32 (+ at 32) aux)
      (present-end-pass p)
      (when (= (host-vkp-compute-dispatch *idxrepack-pipe* at 0 0 gx gy 1) 0)
        (return-from present-gpu-idxrepack #xFFFFFFFF))
      (setf (pr-upload p) (+ at end-bytes))
      (setq *present-idxrepack-gpu-dispatches* (+ *present-idxrepack-gpu-dispatches* 1)
            *present-idxrepack-gpu-bytes* (+ *present-idxrepack-gpu-bytes* out-bytes))
      (+ at (* 4 dst-word)))))

;;; ---- host-neutral grv compute VIC NV12/NV21 -> RGBA8/BGRA8 (vicgrv.lisp) ------------------------------------

(declaim (type u64 *vicgrv-pipe* *present-vic-gpu-dispatches*))
(defparameter *vicgrv-pipe* 0)
(defparameter *present-vic-gpu-dispatches* 0)

(defun vicgrv-reset ()
  "Reset cached Vulkan vicgrv pipeline handle to 0 on presenter open."
  (setq *vicgrv-pipe* 0)
  nil)

(defun vicgrv-close (p)
  "Destroy cached Vulkan vicgrv compute pipeline on presenter close."
  (declare (type present p))
  (when (and (/= *vicgrv-pipe* 0) (/= (pr-device p) 0))
    (host-vk-destroy-pipeline (pr-device p) *vicgrv-pipe* 0))
  (setq *vicgrv-pipe* 0)
  nil)

(defun vicgrv-pipeline-of (p)
  "Compile (once per presenter lifetime) shared VICGRV-BODY via grvspv -> Vulkan compute pipeline handle or 0."
  (declare (type present p))
  (when (= *vicgrv-pipe* 0)
    (setq isel::*grv-group-log2* 6 *sxg-group-y-log2* 0 *sx-image-io* 0)
    (vicgrv-body)
    (setq isel:*gs-sb-flat* 1 isel:*gs-sb-set* 1 isel:*gs-sb-base* 2 isel:*gs-sb-readonly* 0
          isel:*gs-local-x* 64 isel:*gs-local-y* 1 isel:*gs-local-z* 1
          isel:*gs-nan-preserve* 0 isel:*gs-denorm-preserve* 0 isel:*gs-use-iface* 0 isel:*gs-harness* 0
          isel:*gs-const-pool-words* 0 isel:*gs-priv-words* 0 isel:*gs-raster-mem-bits* 0
          isel::*gs-ban-srem* #.(if (driver-banned :spirv "OpSRem") 1 0))
    (let ((n (isel:grvspv-compile-stage (gfx-code shade-stage compute))))
      (declare (type u32 n))
      (when (> n 0)
        (let ((mod (present-vk-module (pr-device p) isel:*gs-words* n)))
          (declare (type u64 mod))
          (unless (= mod 0)
            (setq *vicgrv-pipe* (host-vkp-compute-pipeline mod))
            (host-vk-destroy-shader-module (pr-device p) mod 0))))))
  *vicgrv-pipe*)

(defun present-gpu-vic (p w h src-y-ea src-y-lim src-uv-ea src-uv-lim dst-ea dst-lim
                        y-pitch uv-pitch dst-pitch src-bh dst-bh flags
                        sx0 sy0 dx0 dy0 mat-en msh alpha8 clo chi
                        m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23
                        preserve-dst)
  "Dispatch shared grv compute VICGRV-BODY on Vulkan -> 1 if handled on GPU, 0 to fall back to CPU."
  (declare (type present p)
           (type u64 src-y-ea src-uv-ea dst-ea)
           (type u32 w h src-y-lim src-uv-lim dst-lim y-pitch uv-pitch dst-pitch src-bh dst-bh flags
                 sx0 sy0 dx0 dy0 mat-en msh alpha8 clo chi
                 m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23 preserve-dst))
  (when (or (= (pr-open p) 0) (= w 0) (= h 0) (= src-y-lim 0) (= src-uv-lim 0) (= dst-lim 0)
            (> dst-lim *gfx-writeback-limit*))
    (return-from present-gpu-vic 0))
  ;; Flush any pending compute writebacks before staging/reading back VIC output so
  ;; present-flush -> present-before-flush cannot overwrite P.wb_buf[0] before wb-to-wmem.
  (when (and (= *present-vk-flushing-wb* 0) (> (gfx-win-wb-count) 0))
    (present-before-flush p))
  (let ((pipe (vicgrv-pipeline-of p)))
    (declare (type u64 pipe))
    (when (= pipe 0) (return-from present-gpu-vic 0))
    (let* ((src-y-w 36)
           (src-y-words (ash (+ src-y-lim 3) -2))
           (src-uv-w (+ src-y-w src-y-words))
           (src-uv-words (ash (+ src-uv-lim 3) -2))
           (dst-w (logand (+ src-uv-w src-uv-words 3) (lognot 3)))
           (dst-words (ash (+ dst-lim 3) -2))
           (end-bytes64 (* 4 (+ (the u64 dst-w) (the u64 dst-words)))))
      (declare (type u32 src-y-w src-y-words src-uv-w src-uv-words dst-w dst-words)
               (type u64 end-bytes64))
      (when (> end-bytes64 (the u64 (present-detile-window)))
        (return-from present-gpu-vic 0))
      (when (= (pr-cb p) 0)
        (present-frame p))
      (let* ((end-bytes (wrap 32 end-bytes64))
             (at (detile-place p end-bytes)))
        (declare (type u32 end-bytes at))
        (when (or (= at #xFFFFFFFF) (= (pr-cb p) 0))
          (return-from present-gpu-vic 0))
        (let* ((total (* (the u64 w) (the u64 h)))
               (groups64 (ash (+ total 63) -6))
               (groups (wrap 32 groups64))
               (gx (min groups 32768))
               (gy (floor (+ groups gx -1) gx))
               (grid-w (* 64 gx))
               (lim (- dst-w 1)))
          (declare (type u64 total groups64) (type u32 groups gx gy grid-w lim))
          (when (or (= total 0) (> groups64 #xFFFFFFFF) (> gy 65535))
            (return-from present-gpu-vic 0))
          ;; Header words 0..15 (64B)
          (host-vkp-put32 at w)
          (host-vkp-put32 (+ at 4) h)
          (host-vkp-put32 (+ at 8) src-y-w)
          (host-vkp-put32 (+ at 12) src-uv-w)
          (host-vkp-put32 (+ at 16) dst-w)
          (host-vkp-put32 (+ at 20) y-pitch)
          (host-vkp-put32 (+ at 24) uv-pitch)
          (host-vkp-put32 (+ at 28) dst-pitch)
          (host-vkp-put32 (+ at 32) src-bh)
          (host-vkp-put32 (+ at 36) dst-bh)
          (host-vkp-put32 (+ at 40) flags)
          (host-vkp-put32 (+ at 44) lim)
          (host-vkp-put32 (+ at 48) grid-w)
          (host-vkp-put32 (+ at 52) (logior (logand sx0 #xFFFF) (ash (logand sy0 #xFFFF) 16)))
          (host-vkp-put32 (+ at 56) (logior (logand dx0 #xFFFF) (ash (logand dy0 #xFFFF) 16)))
          (host-vkp-put32 (+ at 60) 16)
          ;; Extended ConfigStruct block at words 16..31 (64B)
          (host-vkp-put32 (+ at 64) m00)
          (host-vkp-put32 (+ at 68) m01)
          (host-vkp-put32 (+ at 72) m02)
          (host-vkp-put32 (+ at 76) m03)
          (host-vkp-put32 (+ at 80) m10)
          (host-vkp-put32 (+ at 84) m11)
          (host-vkp-put32 (+ at 88) m12)
          (host-vkp-put32 (+ at 92) m13)
          (host-vkp-put32 (+ at 96) m20)
          (host-vkp-put32 (+ at 100) m21)
          (host-vkp-put32 (+ at 104) m22)
          (host-vkp-put32 (+ at 108) m23)
          (host-vkp-put32 (+ at 112) (logior (logand mat-en 1) (ash (logand msh 15) 8) (ash (logand alpha8 #xFF) 16)))
          (host-vkp-put32 (+ at 116) (logior (logand clo #xFFFF) (ash (logand chi #xFFFF) 16)))
          (host-vkp-put32 (+ at 120) src-y-lim)
          (host-vkp-put32 (+ at 124) src-uv-lim)
          (host-vkp-put32 (+ at 128) dst-lim)
          ;; Bulk upload Y, UV (and optional preserved dst) directly from guest wmem
          (host-vkp-put-wmem (+ at (* 4 src-y-w)) src-y-ea src-y-lim)
          (host-vkp-put-wmem (+ at (* 4 src-uv-w)) src-uv-ea src-uv-lim)
          (when (/= preserve-dst 0)
            (host-vkp-put-wmem (+ at (* 4 dst-w)) dst-ea dst-lim))
          (present-end-pass p)
          (when (= (host-vkp-compute-dispatch pipe at 0 0 gx gy 1) 0)
            (return-from present-gpu-vic 0))
          (setf (pr-upload p) (+ at end-bytes))
          (when (/= (host-vkp-read-upload (+ at (* 4 dst-w)) dst-lim) 0)
            (return-from present-gpu-vic 0))
          (present-flush p)
          (host-vkp-wait)
          (host-vkp-wb-to-wmem 0 dst-ea dst-lim)
          (setq *present-vic-gpu-dispatches* (+ *present-vic-gpu-dispatches* 1))
          1)))))
