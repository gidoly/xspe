;;;; input.lisp - the generic vertex input and constant buffers: a draw's buffers staged from guest memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine's derivation puts a draw's buffers into the abstract state
;;;; (src/core/gfx/gfx.lisp) by guest address and size: VERTEX-BUFFER b for each
;;;; VERTEX-BINDING in use, CONSTANT-BUFFER i for each that its programs may
;;;; read. PRESENT-STAGE-INPUTS copies their bytes into the frame's upload
;;;; buffer and sets their BUFFER and OFFSET there, as Vulkan binds them
;;;; (vkCmdBindVertexBuffers, a dynamic uniform buffer). It names no GPU: the
;;;; bytes come through (PRESENT-GUEST-PUT at address bytes), which does
;;;; nothing here and which a machine defines again over its own memory (the
;;;; Switch's GPU addresses: src/sys/nx/gpudraw.lisp).
;;;;
;;;;   (present-stage-inputs p gfx) -> the buffers staged; each one that is
;;;;                                not is counted (*PRESENT-INPUT-REFUSED*)
;;;;
;;;; The bound: a vertex buffer or constant buffer of at most
;;;; +PRESENT-INPUT-MOST+ bytes (64 KiB, a constant buffer's most on every
;;;; GPU described, and the most of the guest's vertex data that one draw
;;;; stages; a buffer the derivation gives as larger, as the Switch's
;;;; streams whose limit is the end of memory, is staged for its first 64 KiB
;;;; only and counted); offsets aligned to 256 bytes (Vulkan's
;;;; minUniformBufferOffsetAlignment, at most 256). The upload space is the
;;;; frame's: a buffer for which it has no room is not staged.

(in-package :present)

(defconstant +present-input-most+ #x10000)
(defconstant +present-vb-most+ #x100000)

(declaim (type u32 *present-input-staged* *present-input-refused* *present-input-cut*)
         (type u8 *present-input-cut-said*))
(defparameter *present-input-staged* 0) ; buffers staged
(defparameter *present-input-refused* 0); buffers not staged: no room, or the machine gave no bytes
(defparameter *present-input-cut* 0)    ; buffers staged for their first +PRESENT-INPUT-MOST+ / +PRESENT-VB-MOST+ bytes only
(defparameter *present-input-cut-said* 0)

(defvar *present-idx-scratch* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *present-vb-staged-bytes* (make-array 16 :element-type 'u32 :initial-element 0))
(declaim (type (simple-array (unsigned-byte 8) (65536)) *present-idx-scratch*)
         (type (simple-array u32 (16)) *present-vb-staged-bytes*))

(declaim (type u64 *present-import-offset* *present-last-stage-wseen*))
(defparameter *present-import-offset* 0)
(defparameter *present-last-stage-wseen* 0)

(declaim (notinline present-import-vb))
(defun present-import-vb (address bytes)
  "A machine with stable guest pages can return a host buffer and set *present-import-offset*."
  (declare (type u64 address) (type u32 bytes) (ignore address bytes))
  0)

(declaim (notinline present-guest-put present-guest-get))
(defun present-guest-put (at address bytes)
  "BYTES of guest memory at ADDRESS into the upload space at AT -> 1, or 0 when no machine gives them (here). A
   machine defines it again over its memory"
  (declare (type u32 at bytes) (type u64 address) (ignorable at address bytes))
  0)

(defun present-guest-get (address bytes)
  "BYTES of guest memory at ADDRESS into *PRESENT-IDX-SCRATCH* at 0 -> 1, or 0 when no machine gives them"
  (declare (type u64 address) (type u32 bytes) (ignorable address bytes))
  0)

(declaim (notinline present-stage-merge-wb))
(defun present-stage-merge-wb (p dst-off address bytes)
  "Overlay overlapping GPU-resident compute writebacks onto DST-OFF -> 1 if merged on GPU, 0 to fall back to CPU flush."
  (declare (type present p) (type u32 dst-off bytes) (type u64 address) (ignorable p dst-off address bytes))
  0)

(declaim (notinline present-storage-input-buffer))
(defun present-storage-input-buffer (p offset)
  "Resident storage usable as draw input, or zero if this presenter needs a staged copy."
  (declare (type present p) (type u32 offset) (ignore p offset))
  0)

(declaim (notinline present-storage-input-local))
(defun present-storage-input-local (p offset)
  (declare (type present p) (type u32 offset) (ignore p))
  offset)

(defun present-input-buffer-of (p at)
  (declare (type present p) (type u32 at))
  (if (logbitp 31 at) (present-storage-input-buffer p (logand at #x7FFFFFFF)) (present-upload-buffer-of p at)))

(defun present-input-local (p at)
  (declare (type present p) (type u32 at))
  (if (logbitp 31 at) (present-storage-input-local p (logand at #x7FFFFFFF)) (present-upload-local p at)))

(defun present-stage (p address bytes &optional (align 1) (draw-input 0))
  "Stage BYTES at guest ADDRESS -> offset or #xFFFFFFFF on failure. Only DRAW-INPUT callers
   decode bit 31 as persistent storage. Recheck the newest overlapping window at each draw.
   Directly binds GPU-resident compute writeback windows when covered and aligned to ALIGN (power of two);
   overlays partial compute-writeback overlaps on the GPU when PRESENT-STAGE-MERGE-WB is supported;
   otherwise reuses a previously staged upload offset in the same upload epoch when valid and not invalidated."
  (declare (type present p) (type u64 address) (type u32 bytes align) (type u8 draw-input))
  (setq *present-last-stage-wseen* 0)
  (let ((goff (gfx-win-wb-locate address bytes)))
    (declare (type u32 goff))
    (when (and (/= goff #xFFFFFFFF)
               (or (not (logbitp 31 goff))
                   (and (= draw-input 1) (/= (present-storage-input-buffer p (logand goff #x7FFFFFFF)) 0)))
               (or (<= align 1) (= (logand goff (- align 1)) 0)))
      (gfx-win-wb-note-direct-bind bytes)
      (return-from present-stage goff)))
  (when (= (gfx-win-wb-overlaps-p address bytes) 1)
    (let ((at (present-upload-block p bytes)))
      (declare (type u32 at))
      (when (= at #xFFFFFFFF)
        (setq *present-input-refused* (+ *present-input-refused* 1))
        (return-from present-stage #xFFFFFFFF))
      (setq *present-ssbo-staging* 1)
      (let ((put-ok (present-guest-put at address bytes)))
        (declare (type u32 put-ok))
        (setq *present-ssbo-staging* 0)
        (when (= put-ok 0)
          (setq *present-input-refused* (+ *present-input-refused* 1))
          (return-from present-stage #xFFFFFFFF)))
      (when (= (present-stage-merge-wb p at address bytes) 1)
        (gfx-win-wb-note-direct-bind bytes)
        (setq *present-input-staged* (+ *present-input-staged* 1))
        (return-from present-stage at))
      ;; GPU merge unavailable or failed: fall back to coherent CPU flush + re-stage.
      ;; If the CPU flush inside PRESENT-GUEST-PUT rotated the frame (PR-UPLOADS changed),
      ;; re-allocate AT in the fresh upload ring and re-copy so AT never points to unallocated space.
      (let ((up-gen (pr-uploads p)))
        (declare (type u32 up-gen))
        (when (= (present-guest-put at address bytes) 0)
          (setq *present-input-refused* (+ *present-input-refused* 1))
          (return-from present-stage #xFFFFFFFF))
        (when (/= (pr-uploads p) up-gen)
          (setq at (present-upload-block p bytes))
          (when (or (= at #xFFFFFFFF) (= (present-guest-put at address bytes) 0))
            (setq *present-input-refused* (+ *present-input-refused* 1))
            (return-from present-stage #xFFFFFFFF)))
        (setq *present-input-staged* (+ *present-input-staged* 1))
        (return-from present-stage at))))
  (multiple-value-bind (hit slot) (present-bufcache-lookup p address bytes)
    (declare (type u32 hit slot))
    (unless (= hit #xFFFFFFFF)
      (return-from present-stage hit))
    (let ((at (present-upload-block p bytes)))
      (declare (type u32 at))
      (when (= at #xFFFFFFFF)
        (setq *present-input-refused* (+ *present-input-refused* 1))
        (return-from present-stage #xFFFFFFFF))
      (let ((wseen (present-wpg-arm-or-intrajob address (the u64 bytes))))
        (declare (type u64 wseen))
        (if (= (present-guest-put at address bytes) 0)
            (progn (setq *present-input-refused* (+ *present-input-refused* 1)) #xFFFFFFFF)
            (progn
              (when (= (logand wseen (+present-wseen-intrajob+)) 0)
                (setq *present-last-stage-wseen* wseen))
              (present-bufcache-store p address bytes at slot wseen)
              (setq *present-input-staged* (+ *present-input-staged* 1))
              at))))))

(defun present-pbuf-stage-bytes (p address bytes)
  "Override pbufcache.lisp staging hook using upload ring + PRESENT-GUEST-PUT."
  (declare (type present p) (type u64 address) (type u32 bytes))
  (let ((up-at (present-upload-block p bytes)))
    (declare (type u32 up-at))
    (when (or (= up-at #xFFFFFFFF) (= (present-guest-put up-at address bytes) 0))
      (return-from present-pbuf-stage-bytes #xFFFFFFFF))
    up-at))

(defun present-upload-block (p bytes)
  "BYTES of the upload space, 256-byte aligned -> their offset, or #xFFFFFFFF when the frame has no room"
  (declare (type present p) (type u32 bytes))
  (present-upload-room p (+ bytes 256))
  (let ((at (logand (+ (pr-upload p) 255) (lognot 255))))
    (declare (type u32 at))
    (if (> (+ at bytes) (pr-upload-size p))
        #xFFFFFFFF
        (progn (setf (pr-upload p) (+ at bytes)) at))))

(defun present-note-input-cut (given taken)
  "count a buffer cut from GIVEN to TAKEN bytes, and log the first cut once -> TAKEN"
  (declare (type u64 given) (type u32 taken))
  (setq *present-input-cut* (+ *present-input-cut* 1))
  (when (= *present-input-cut-said* 0)
    (setq *present-input-cut-said* 1)
    (host-write-string "present: input buffer cut from ") (host-write-udec given)
    (host-write-string " to ") (host-write-udec taken)
    (host-write-string " bytes (further cuts counted)")
    (host-newline))
  taken)

(defun present-stage-bytes (size)
  "the bytes a buffer of SIZE is staged for: at most +PRESENT-INPUT-MOST+ (counted and said once when cut)"
  (declare (type u64 size))
  (if (> size +present-input-most+)
      (present-note-input-cut size +present-input-most+)
      size))

(defun present-vb-cap (p)
  "Maximum bytes staged per vertex/index buffer from P's upload budget (at least +PRESENT-VB-MOST+ when the chunk fits)."
  (declare (type present p))
  (let* ((chunk (pr-upload-chunk p))
         (lim (pr-upload-limit p))
         (half (if (> chunk 0) (ash chunk -1) +present-vb-most+))
         (cap (cond
                ((>= chunk (* 2 +present-vb-most+)) (max +present-vb-most+ half))
                ((> half 0) half)
                (t +present-vb-most+))))
    (declare (type u32 chunk lim half cap))
    (if (> lim 0) (min cap lim) cap)))

(defun present-stage-vb-bytes (size &optional (cap +present-vb-most+))
  "the bytes a vertex buffer of SIZE is staged for: at most CAP (counted and said once when cut)"
  (declare (type u64 size) (type u32 cap))
  (if (> size cap)
      (present-note-input-cut size cap)
      size))

(defun present-draw-max-vertex (p gfx)
  "Upper bound on vertex count read by GFX (1..+PRESENT-VB-MOST+), or 0 when guest indices cannot be read."
  (declare (type present p) (type gfx gfx))
  (let ((vb-cap (present-vb-cap p)))
    (declare (type u32 vb-cap))
    (if (/= (gfx-ref gfx draw kind) (gfx-code draw-kind indexed))
        (the u32 (min +present-vb-most+ (+ (the u64 (gfx-ref gfx draw first)) (max 1 (gfx-ref gfx draw count)))))
        (let* ((elem (gfx-index-bytes (gfx-ref gfx index type)))
               (icnt (gfx-ref gfx draw count))
               (in-bytes (* (the u64 icnt) (the u64 elem)))
               (base (wrap 64 (+ (gfx-ref gfx index address) (* (the u64 (gfx-ref gfx draw first)) (the u64 elem)))))
               (restart (gfx-ref gfx primitive restart))
               (ridx (gfx-ref gfx primitive restart-index))
               (s *present-idx-scratch*)
               (mx 0))
          (declare (type u32 elem icnt ridx mx) (type u64 in-bytes base) (type u8 restart))
          (cond ((= icnt 0) 1)
                ((or (= (gfx-ref gfx index address) 0) (> in-bytes vb-cap)) 0)
                (t (let ((hit (if (= restart 0) (present-ibmax-lookup p base icnt elem) #xFFFFFFFF)))
                     (declare (type u32 hit))
                     (if (/= hit #xFFFFFFFF)
                         (setq mx hit)
                         (let ((done 0)
                               (max-chunk (floor 65536 elem))
                               (wseen (if (= restart 0) (present-wpg-arm-or-intrajob base in-bytes) 0))
                               (rval (case elem
                                       (1 (logand ridx #xFF))
                                       (2 (logand ridx #xFFFF))
                                       (t ridx))))
                           (declare (type u32 done max-chunk rval) (type u64 wseen))
                           (loop while (< done icnt)
                                 do (let* ((chunk (min (- icnt done) max-chunk))
                                           (rbytes (* chunk elem))
                                           (gaddr (wrap 64 (+ base (* (the u64 done) (the u64 elem))))))
                                      (declare (type u32 chunk rbytes) (type u64 gaddr))
                                      (when (= (present-guest-get gaddr rbytes) 0)
                                        (return-from present-draw-max-vertex 0))
                                      (dotimes (k chunk)
                                        (let* ((o (* k elem))
                                               (idx (case elem
                                                      (1 (aref s o))
                                                      (2 (logior (aref s o) (ash (aref s (1+ o)) 8)))
                                                      (t
                                                        (logior (aref s o) (ash (aref s (1+ o)) 8)
                                                                (ash (aref s (+ o 2)) 16)
                                                                (ash (aref s (+ o 3)) 24))))))
                                          (declare (type u32 o idx))
                                          (when (and (or (= restart 0) (/= idx rval)) (> idx mx))
                                            (setq mx idx))))
                                      (setq done (+ done chunk))))
                           (when (= restart 0)
                             (present-ibmax-store base icnt elem mx wseen)))))
                   (let ((voff (gfx-ref gfx draw vertex-offset)))
                     (declare (type (signed-byte 32) voff))
                     (the u32 (min +present-vb-most+ (+ (the u64 (if (> voff 0) voff 0)) (the u64 mx) 1))))))))))

(defun present-stage-vb-span (gfx b max-v &optional (cap +present-vb-most+))
  "Byte span to stage for vertex binding B of GFX given MAX-V (0 when unknown), clamped to CAP."
  (declare (type gfx gfx) (type u32 b max-v cap))
  (let ((size (gfx-ref gfx vertex-buffer b size)))
    (declare (type u64 size))
    (cond ((<= size (min +present-vb-most+ cap)) (the u32 size))
          ((= max-v 0) (present-stage-vb-bytes size cap))
          (t (let* ((stride (gfx-ref gfx vertex-binding b stride))
                    (inst-p (= (gfx-ref gfx vertex-binding b input-rate) (gfx-code input-rate instance)))
                    (elem-cnt (if inst-p
                                  (+ (gfx-ref gfx draw first-instance)
                                     (max 1 (ceiling (max 1 (gfx-ref gfx draw instances))
                                                     (max 1 (gfx-ref gfx vertex-binding b divisor)))))
                                  max-v))
                    (base-need (max 16 (* (the u64 (max 16 stride)) (the u64 elem-cnt))))
                    (max-end 0))
               (declare (type u32 stride elem-cnt) (type u64 base-need max-end))
               (dotimes (i 16)
                 (when (and (= (gfx-ref gfx vertex-attribute i enable) 1)
                            (= (gfx-ref gfx vertex-attribute i binding) b))
                   (let ((end (+ (the u64 (gfx-ref gfx vertex-attribute i offset)) 16)))
                     (declare (type u64 end))
                     (when (> end max-end) (setq max-end end)))))
               (let* ((attr-need (if (> max-end 0)
                                     (+ (* (the u64 (if (> elem-cnt 0) (- elem-cnt 1) 0)) (the u64 stride)) max-end)
                                     0))
                      (need (max (the u64 (gfx-vertex-buffer-bytes gfx b max-v cap))
                                 base-need attr-need)))
                 (declare (type u64 attr-need need))
                 (if (> need cap)
                     (present-note-input-cut size cap)
                     (the u32 (min size need)))))))))

(defun present-stage-vertices (p gfx &optional (vb-mask #xFFFF))
  "the vertex buffers of the bindings in use of GFX (filtered by VB-MASK) staged: their BUFFER, OFFSET, and
   *PRESENT-VB-STAGED-BYTES* set -> the number staged"
  (declare (type present p) (type gfx gfx) (type u32 vb-mask))
  (let ((n 0)
        (nb (min 16 (gfx-ref gfx vertex-binding count)))
        (vb-cap (present-vb-cap p))
        (max-v 0)
        (have-max-v 0))
    (declare (type u32 n nb vb-cap max-v) (type u8 have-max-v))
    (dotimes (b 16)
      (setf (aref *present-vb-staged-bytes* b) 0))
    (dotimes (b nb)
      (let ((size (gfx-ref gfx vertex-buffer b size))
            (address (gfx-ref gfx vertex-buffer b address))
            (new-buf 0)
            (new-off 0)
            (new-bytes 0))
        (declare (type u64 size address new-buf new-off new-bytes))
        (when (and (logbitp b vb-mask) (/= size 0) (/= address 0))
          (let ((so (gfx-so-lookup-vb address (gfx-ref gfx vertex-binding b stride))))
            (declare (type u32 so))
            (if (< so +gfx-so-entries+)
                (let* ((off (- address (aref *gfx-so-va* so)))
                       (rem (- (aref *gfx-so-size* so) off)))
                  (declare (type u64 off rem))
                  (setq new-buf (aref *gfx-so-host-buf* so)
                        new-off off
                        new-bytes (min #xFFFFFFFF (min size rem))
                        n (+ n 1)))
                (progn
                  (when (and (> size (min +present-vb-most+ vb-cap)) (= have-max-v 0))
                    (setq max-v (present-draw-max-vertex p gfx)
                          have-max-v 1))
                  (let* ((bytes (present-stage-vb-span gfx b max-v vb-cap))
                         (buf (present-import-vb address bytes))
                         (poff *present-import-offset*)
                         (at 0))
                    (declare (type u32 bytes at) (type u64 buf poff))
                    (when (= buf 0)
                      (if (= (present-kept-end) 0)
                          (multiple-value-bind (ph po) (present-pbufcache-lookup-or-patch p address bytes 0)
                            (declare (type u64 ph po))
                            (if (/= ph 0)
                                (setq buf ph poff po)
                                (progn
                                  (setq at (present-stage p address bytes 4 1))
                                  (when (and (/= at #xFFFFFFFF)
                                             (/= *present-last-stage-wseen* 0)
                                             (= (logand *present-last-stage-wseen* (+present-wseen-intrajob+)) 0))
                                    (let ((ph2 (present-pbufcache-promote p address bytes at *present-last-stage-wseen* 0 bytes)))
                                      (declare (type u64 ph2))
                                      (when (/= ph2 0)
                                        (setq buf ph2 poff 0)))))))
                          (setq at (present-stage p address bytes 4 1))))
                    (unless (= at #xFFFFFFFF)
                      (setq new-buf (if (= buf 0) (present-input-buffer-of p at) buf)
                            new-off (if (= buf 0) (present-input-local p at) poff)
                            new-bytes bytes
                            n (+ n 1))))))))
        (setf (gfx-ref gfx vertex-buffer b buffer) new-buf
              (gfx-ref gfx vertex-buffer b offset) new-off
              (aref *present-vb-staged-bytes* b) new-bytes)))
    n))

(defun present-stage-inputs (p gfx)
  "the vertex buffers of the bindings in use and the constant buffers of GFX staged: their BUFFER and OFFSET set ->
   the number staged"
  (declare (type present p) (type gfx gfx))
  (let ((n 0))
    (declare (type u32 n))
    (setq n (present-stage-vertices p gfx))
    (dotimes (i 90)
      (let ((size (gfx-ref gfx constant-buffer i size)) (address (gfx-ref gfx constant-buffer i address)))
        (declare (type u32 size) (type u64 address))
        (setf (gfx-ref gfx constant-buffer i buffer) 0 (gfx-ref gfx constant-buffer i offset) 0)
        (unless (or (= size 0) (= address 0))
          (let ((at (present-stage p address (present-stage-bytes size) 256)))
            (declare (type u32 at))
            (unless (= at #xFFFFFFFF)
              (setf (gfx-ref gfx constant-buffer i buffer) (present-upload-buffer-of p at)
                    (gfx-ref gfx constant-buffer i offset) (present-upload-local p at))
              (setq n (+ n 1)))))))
    n))
