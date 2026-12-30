;;;; replay.lisp - core:gfx draws replayed on a host GPU: vertices, indices, textures, targets, for any guest and host.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The PRESENT-REPLAY-* interface a machine whose command processor derives core:gfx state draws through. The host
;;;; supplies the RH-* forms (src/present/vkhook.lisp) and the parts that are its own (src/present/vkgfx.lisp): the
;;;; shader modules, the programs' binding, the draw's commit and a target's read-back. No host and no guest is named here.

(in-package :present)

(defun present-replay-topology (topology)
  "canonical host topology for TOPOLOGY (or its DEFGFXREWRITE), #xFF when unsupported"
  (declare (type u8 topology))
  (let ((h (gfx-rewrite-topology topology)))
    (if (> h (gfx-code topology triangle-fan)) #xFF h)))

(defmacro present-replay-upload-indices ((p g topology indexed count first k-var) guest-index-form)
  "Upload u32 indices for TOPOLOGY/INDEXED/COUNT/FIRST into P's upload buffer, or take those that are kept there
   (kept.lisp) -> (values range at): the largest index in RANGE's low word, the smallest in its high word (0 and 0 for
   none), all ones when they do not fit; AT where they are."
  (let ((pv (gensym "P")) (gv (gensym "G")) (tv (gensym "TOPO")) (iv (gensym "IDX")) (cv (gensym "CNT"))
        (fv (gensym "FIRST")) (n (gensym "N")) (at (gensym "AT")) (largest (gensym "MAX")) (smallest (gensym "MIN"))
        (wide (gensym "WIDE")) (ea (gensym "EA")) (q (gensym "Q")) (range (gensym "RANGE")) (h (gensym "H")) (ii (gensym "I"))
        (ri (gensym "RESTART")) (what (gensym "WHAT")) (kept (gensym "KEPT")) (place (gensym "PLACE")))
    `(block replay-idx
       (let* ((,pv ,p) (,gv ,g) (,tv ,topology) (,iv ,indexed) (,cv ,count) (,fv ,first)
              (,n (gfx-rewrite-count ,tv ,cv)) (,at (present-align ,pv)) (,largest 0) (,smallest #xFFFFFFFF))
         (declare (type present ,pv) (type gfx ,gv) (type u8 ,tv) (type u1 ,iv)
                  (type u32 ,cv ,fv ,n ,at ,largest ,smallest))
         (when (> (+ ,at (* 4 ,n)) (pr-upload-size ,pv)) (return-from replay-idx (values #xFFFFFFFFFFFFFFFF ,at)))
         (let* ((,wide (if (= (gfx-ref ,gv index type) (gfx-code index-type uint32)) 1 0))
                (,ea (wrap 32 (+ (gfx-ref ,gv index address) (* (if (= ,wide 1) 4 2) ,fv)))))
           (when (and (= ,iv 1) (= (gfx-rewrite-indexed ,tv) 0)
                      (<= (the (unsigned-byte 64) (+ ,ea (* (if (= ,wide 1) 4 2) ,n))) #x100000000))
             (let ((,ri (logand (gfx-ref ,gv primitive restart-index) (if (= ,wide 1) #xFFFFFFFF #xFFFF))))
               (declare (type u32 ,ri))
               (multiple-value-bind (,what ,kept ,place)
                   (present-kept-find ,pv ,ea (* (if (= ,wide 1) 4 2) ,n)
                                      (present-kept-indices ,wide (gfx-ref ,gv primitive restart) ,ri) (* 4 ,n))
                 (declare (type u32 ,what ,kept ,place))
                 (when (= ,what 1) (return-from replay-idx (values (present-kept-note ,place) ,kept)))
                 (when (= ,what 2) (setq ,at ,kept))
                 (let ((,range (rh-put-indices ,at ,ea ,n ,wide (gfx-ref ,gv primitive restart) ,ri)))
                   (declare (type u64 ,range))
                   (cond ((and (= ,what 2) (= ,range #xFFFFFFFFFFFFFFFF)) (present-pbufcache-invalidate-range ,ea 1))
                         ((= ,what 2) (present-kept-set-note ,place ,range))
                         ((/= ,range #xFFFFFFFFFFFFFFFF) (setf (pr-upload ,pv) (+ ,at (* 4 ,n)))))
                   (return-from replay-idx (values ,range ,at)))))))
         (when (and (= ,iv 0) (= ,tv (gfx-code topology quad-list)))
           (let ((,q (floor ,cv 4)))
             (declare (type u32 ,q))
             (when (= (rh-put-quad-indices ,at ,q ,fv) 0)
               (setf (pr-upload ,pv) (+ ,at (* 4 ,n)))
               (return-from replay-idx (values (if (= ,q 0) 0 (logior (wrap 32 (+ ,fv (* 4 ,q) -1)) (ash ,fv 32))) ,at)))
             (return-from replay-idx (values #xFFFFFFFFFFFFFFFF ,at))))
         (dotimes (,h ,n)
           (let* ((,k-var (+ ,fv (gfx-rewrite-source ,tv ,h ,cv)))
                  (,ii (if (= ,iv 1) ,guest-index-form ,k-var)))
             (unless (= ,ii #xFFFFFFFF) (setq ,largest (max ,largest ,ii) ,smallest (min ,smallest ,ii)))
             (rh-put32 (+ ,at (* 4 ,h)) ,ii)))
         (setf (pr-upload ,pv) (+ ,at (* 4 ,n)))
         (values (logior ,largest (ash (min ,largest ,smallest) 32)) ,at)))))

(defun present-replay-viewport-params (g at)
  "write pass-normalised viewport scale and offset (8 f32 words) into the upload buffer at AT"
  (declare (type gfx g) (type u32 at))
  (let ((pw (float (max 1 (gfx-ref g pass width)) 1.0)) (ph (float (max 1 (gfx-ref g pass height)) 1.0))
        (x (gfx-ref g viewport 0 x)) (w (gfx-ref g viewport 0 width))
        (y (gfx-ref g viewport 0 y)) (h (gfx-ref g viewport 0 height)))
    (rh-put32 at (f32-bits (/ w pw))) (rh-put32 (+ at 4) (f32-bits (rh-clip-y (/ h ph))))
    (rh-put32 (+ at 8) (f32-bits 1.0)) (rh-put32 (+ at 12) (f32-bits 1.0))
    (rh-put32 (+ at 16) (f32-bits (/ (- (+ (* 2.0 x) w) pw) pw)))
    (rh-put32 (+ at 20) (f32-bits (rh-clip-y (/ (- (+ (* 2.0 y) h) ph) ph))))
    (rh-put32 (+ at 24) 0) (rh-put32 (+ at 28) 0))
  nil)

(defmacro present-replay-put-constants (vp arr bytes)
  `(rh-put-constants ,vp ,arr ,bytes))

(defun present-replay-put32 (at val)
  (declare (type u32 at val))
  (rh-put32 at val)
  nil)

(defun present-replay-convert-be (use code src dst n gbytes hbytes)
  "convert N big-endian elements/blocks of CODE for USE (0 texture, 1 shadow, 2 color, 3 vertex)"
  (declare (type u8 use) (type u32 code src dst n gbytes hbytes))
  (case use
    (0 (rh-convert-be :texture code src dst n gbytes hbytes))
    (1 (rh-convert-be :shadow code src dst n gbytes hbytes))
    (2 (rh-convert-be :color code src dst n gbytes hbytes))
    (otherwise (rh-convert-be :vertex code src dst n gbytes hbytes)))
  nil)

(defun present-replay-host-block-bytes (code use)
  (declare (type u32 code) (type u8 use))
  (case use
    (0 (rh-format-host-bytes code :texture))
    (1 (rh-format-host-bytes code :shadow))
    (2 (rh-format-host-bytes code :color))
    (otherwise (rh-format-host-bytes code :vertex))))

(defun present-replay-vertex-format-ok-p (code)
  (declare (type u32 code))
  (/= (rh-format-of code :vertex) 0))

(defun present-replay-upload-const4 (p w0 w1 w2 w3)
  "upload a 4-word constant vertex attribute -> upload offset, or #xFFFFFFFF when full"
  (declare (type present p) (type u32 w0 w1 w2 w3))
  (let ((at (present-align p)))
    (when (> (+ at 16) (pr-upload-size p)) (return-from present-replay-upload-const4 #xFFFFFFFF))
    (rh-put32 at w0) (rh-put32 (+ at 4) w1)
    (rh-put32 (+ at 8) w2) (rh-put32 (+ at 12) w3)
    (setf (pr-upload p) (+ at 16))
    at))

(defmacro present-replay-upload-imm4 ((p arr count attr-idx))
  "Upload COUNT 4-word immediate vertex attributes for ATTR-IDX (64 words/vertex) -> offset or #xFFFFFFFF."
  (let ((pv (gensym "P")) (av (gensym "ARR")) (cv (gensym "CNT")) (iv (gensym "I"))
        (at (gensym "AT")) (v (gensym "V")) (k (gensym "K")))
    `(block replay-imm
       (let* ((,pv ,p) (,av ,arr) (,cv ,count) (,iv ,attr-idx) (,at (present-align ,pv)))
         (declare (type present ,pv) (type u32 ,cv ,at) (type u8 ,iv))
         (when (> (+ ,at (* ,cv 16)) (pr-upload-size ,pv)) (return-from replay-imm #xFFFFFFFF))
         (dotimes (,v ,cv)
           (dotimes (,k 4) (rh-put32 (+ ,at (* 16 ,v) (* 4 ,k)) (aref ,av (+ (* 64 ,v) (* 4 ,iv) ,k)))))
         (setf (pr-upload ,pv) (+ ,at (* ,cv 16)))
         ,at))))

(defun present-replay-bind-vertex-attr (pg loc nbind code on imm-p stride at)
  "record vertex buffer offset AT and descriptor in PG for attribute LOC at binding NBIND"
  (declare (type gfx pg) (type u8 loc) (type u32 nbind code stride at))
  (let ((hf (if on (rh-format-of code :vertex) (rh-vec4-vertex-format))))
    (setf (aref (pc-vb-offsets (rp-pc (rh-ctx))) nbind) at)
    (pair-vertex-binding-set pg loc nbind hf
                             (cond (imm-p 16)
                                   ((and on (/= stride 0)) (rh-format-host-bytes code :vertex))
                                   (t 0))))
  nil)

;;; ---- a target and the guest memory under it ----
;;; A console's targets are its memory: what wrote an address last is what a texture there reads. Here a
;;; target is an image of its own, so the presenter must know which is newer. The GPU's writes are seen
;;; (a machine calls PRESENT-REPLAY-MARK-TARGET after a clear or a draw); the CPU's are not, so a few lines
;;; of the memory under the target are hashed when the GPU writes the target and again when something
;;; would read it: a difference says that something else wrote the memory since. The memory is then what
;;; is read, until the GPU writes the target again.

(defun present-replay-memory-mark (address pitch row-bytes rows)
  "a hash of at most 33 lines of 64 bytes among ROWS rows of ROW-BYTES bytes, PITCH apart (0: packed), from
   guest ADDRESS: the first, then two in each halving of the size, so that a small texture in a large
   target's place is seen too"
  (declare (type u32 address pitch row-bytes rows))
  (let ((h (host-mem-hash address (min 64 row-bytes))) (stride (if (= pitch 0) row-bytes pitch))
        (half (ash (* (wrap 64 row-bytes) rows) -1)) (at #x9E3779B9))
    (declare (type u64 h half) (type u32 stride at))
    (dotimes (k 32 h)
      (when (< half 64) (return h))
      (let* ((q (+ half (ash (* half (ash at -8)) -24)))
             (row (wrap 32 (floor q row-bytes))) (x (logand (wrap 32 (mod q row-bytes)) #xFFFFFFC0)))
        (declare (type u64 q) (type u32 row x))
        (setq h (present-mix h (host-mem-hash (wrap 32 (+ address (* row stride) x)) (min 64 (- row-bytes x))))
              at (wrap 32 (+ at #x9E3779B9)))
        (when (= (logand k 1) 1) (setq half (ash half -1)))))))

(defun present-replay-mark-of (address)
  "the entry that holds the mark of the target at ADDRESS, 128 for none"
  (declare (type u64 address))
  (dotimes (i 128 128)
    (when (= (aref (rp-mark-address (rh-ctx)) i) address) (return i))))

(defun present-replay-mark-new (p)
  "an entry for a new mark: a free one, else one whose target is gone (at most 128 targets live)"
  (declare (type present p))
  (let ((free (present-replay-mark-of 0)))
    (declare (type u32 free))
    (when (< free 128) (return-from present-replay-mark-new free))
    (dotimes (i 128 0)
      (when (= (present-target-at p (aref (rp-mark-address (rh-ctx)) i)) 0) (return i)))))

(defun present-replay-mark-target (p address pitch row-bytes rows)
  "the GPU wrote the target at ADDRESS (ROWS rows of ROW-BYTES bytes, PITCH apart, 0: packed), or, with
   ROWS 0, the target noted there went to memory: the target is what the memory should hold from now on"
  (declare (type present p) (type u64 address) (type u32 pitch row-bytes rows))
  (let ((i (present-replay-mark-of address)))
    (declare (type u32 i))
    (when (or (= address 0) (and (= rows 0) (= i 128)) (and (/= rows 0) (= row-bytes 0)))
      (return-from present-replay-mark-target nil))
    (when (= i 128)
      (setq i (present-replay-mark-new p))
      (setf (aref (rp-mark-address (rh-ctx)) i) address))
    (unless (= rows 0)
      (setf (aref (rp-mark-pitch (rh-ctx)) i) pitch (aref (rp-mark-row (rh-ctx)) i) row-bytes
            (aref (rp-mark-rows (rh-ctx)) i) rows))
    (setf (rp-marks (rh-ctx)) 1
          (aref (rp-mark-hash (rh-ctx)) i)
          (present-replay-memory-mark (wrap 32 address) (aref (rp-mark-pitch (rh-ctx)) i) (aref (rp-mark-row (rh-ctx)) i)
                                     (aref (rp-mark-rows (rh-ctx)) i))))
  nil)

(defun present-replay-forget-mark (address)
  "something else wrote the memory of the target at ADDRESS: the memory is read until the GPU writes the target again"
  (declare (type u64 address))
  (let ((i (if (= address 0) 128 (present-replay-mark-of address))))
    (declare (type u32 i))
    (unless (= i 128)
      (setf (aref (rp-mark-address (rh-ctx)) i) 0 (rp-overwritten (rh-ctx)) (+ (rp-overwritten (rh-ctx)) 1))))
  nil)

(defun present-replay-target-current-p (address)
  "1 while the target at ADDRESS is newer than the memory under it; 0 when something wrote the memory since the
   GPU wrote the target, or the GPU never did. Always 1 for a machine that notes no target"
  (declare (type u64 address))
  (when (= (rp-marks (rh-ctx)) 0) (return-from present-replay-target-current-p 1))
  (let ((i (if (= address 0) 128 (present-replay-mark-of address))))
    (declare (type u32 i))
    (cond ((= i 128) 0)
          ((= (aref (rp-mark-hash (rh-ctx)) i)
              (present-replay-memory-mark (wrap 32 address) (aref (rp-mark-pitch (rh-ctx)) i)
                                         (aref (rp-mark-row (rh-ctx)) i) (aref (rp-mark-rows (rh-ctx)) i)))
           1)
          (t (setf (aref (rp-mark-address (rh-ctx)) i) 0 (rp-overwritten (rh-ctx)) (+ (rp-overwritten (rh-ctx)) 1))
             0))))

(defun present-replay-invalidate-rect (address stride row-bytes rows)
  "guest memory 2D rect (ADDRESS, STRIDE, ROW-BYTES, ROWS) was overwritten: drop any marked target whose rows meet it"
  (declare (type u64 address) (type u32 stride row-bytes rows))
  (when (or (= address 0) (= row-bytes 0) (= rows 0) (= (rp-marks (rh-ctx)) 0))
    (return-from present-replay-invalidate-rect 0))
  (let ((dropped 0))
    (declare (type u32 dropped))
    (dotimes (i 128 dropped)
      (let ((ma (aref (rp-mark-address (rh-ctx)) i)))
        (declare (type u64 ma))
        (when (and (/= ma 0)
                   (> (present-rows-overlap ma (aref (rp-mark-pitch (rh-ctx)) i)
                                            (aref (rp-mark-row (rh-ctx)) i) (aref (rp-mark-rows (rh-ctx)) i)
                                            address stride row-bytes rows) 0))
          (setf (aref (rp-mark-address (rh-ctx)) i) 0
                (rp-overwritten (rh-ctx)) (+ (rp-overwritten (rh-ctx)) 1))
          (setq dropped (+ dropped 1)))))))

(defmacro define-present-replay-texel-bytes ()
  (let ((fs (remove-if-not (lambda (f) (and (not (tf-host f)) (not (tf-codec f))
                                            (intersection '(:texture :color :depth) (tf-usage f))))
                           *texfmts*)))
    `(defun present-replay-texel-bytes (code)
       "the guest bytes of a texel of format CODE, 0 for a block format or none"
       (declare (type u32 code) (ignorable code))
       (case code ,@(mapcar (lambda (f) `(,(tf-code f) ,(texfmt-block-bytes f))) fs) (otherwise 0)))))
(define-present-replay-texel-bytes)

(defun present-replay-target-at-for (p address want-depth &optional (want-w 0) (want-h 0) (want-bytes 0))
  "render target slot + 1 at ADDRESS preferring matching WANT-W x WANT-H and WANT-DEPTH, breaking ties by recency;
   with WANT-BYTES, only a target whose texels have that many bytes"
  (declare (type present p) (type u64 address) (type u1 want-depth) (type u32 want-w want-h want-bytes))
  (let ((best 0) (best-score 0) (best-use 0))
    (declare (type u32 best best-score best-use))
    (unless (= address 0)
      (let ((ht (pr-target-ht p))
            (b (present-target-hash-bucket address)))
        (declare (type u32 b))
        (dotimes (step (present-target-ht-cap))
          (declare (ignore step))
          (setf (pr-target-probe-steps p) (+ (pr-target-probe-steps p) 1))
          (let ((i (aref ht b)))
            (declare (type u32 i))
            (when (= i (present-targets)) (return))
            (when (and (= (aref (pr-target-address p) i) address)
                       (or (= want-bytes 0) (= (present-replay-texel-bytes (aref (pr-target-format p) i)) want-bytes)))
              (let* ((is-d (if (rh-depth-format-p (rh-surface-format (aref (pr-target-format p) i))) 1 0))
                     (size-ok (and (> want-w 0) (= (aref (pr-target-width p) i) want-w) (= (aref (pr-target-height p) i) want-h)))
                     (score (+ 1 (if (= is-d want-depth) 2 0) (if size-ok 4 0)))
                     (use (aref (pr-target-use p) i)))
                (when (or (> score best-score) (and (= score best-score) (>= use best-use)))
                  (setq best (+ i 1) best-score score best-use use)))))
          (setq b (logand (+ b 1) (present-target-ht-mask))))))
    best))

(defun present-replay-texture-target (p g u want-depth)
  "slot + 1 of the target that texture unit U reads, 0 when it reads memory: the target at its address, while
   nothing wrote the memory since, if its texels are the texture's size (a block format's never are)"
  (declare (type present p) (type gfx g) (type u8 u) (type u1 want-depth))
  (let* ((address (gfx-ref g texture u address)) (bytes (present-replay-texel-bytes (gfx-ref g texture u format)))
         (slot (if (or (= (gfx-ref g texture u enable) 0) (= bytes 0))
                   0
                   (present-replay-target-at-for p address want-depth (gfx-ref g texture u width)
                                                (gfx-ref g texture u height) bytes))))
    (declare (type u64 address) (type u32 bytes slot))
    (when (and (= slot 0) (/= (gfx-ref g texture u enable) 0) (/= bytes 0) (/= address 0))
      (present-target-check-lost p address))
    (if (or (= slot 0) (= (present-replay-target-current-p address) 0)) 0 slot)))

(defun present-replay-depth-target-at-p (p address want-w want-h)
  "T when ADDRESS matches a depth render target in P that is newer than the memory under it"
  (declare (type present p) (type u64 address) (type u32 want-w want-h))
  (let ((slot (present-replay-target-at-for p address 0 want-w want-h)))
    (declare (type u32 slot))
    (and (/= slot 0) (rh-depth-format-p (rh-surface-format (aref (pr-target-format p) (- slot 1))))
         (= (present-replay-target-current-p address) 1))))

;; what somebody else wrote into a target's memory, put into the target: a patch is W x H texels of its image, packed.
;; The texels go into the upload buffer one after another, and a patch that continues the last one downwards joins it
(defstruct (present-patch (:conc-name ppt-))
  (image 0 :type u32) (code 0 :type u32) (guest 0 :type u32) (host 0 :type u32) ; the bytes of a texel, here and there
  (at 0 :type u32)                                              ; the next free byte of the upload buffer
  (x 0 :type u32) (y 0 :type u32) (w 0 :type u32) (h 0 :type u32) (from 0 :type u32)) ; the patch that waits, H 0: none

(declaim (type present-patch *present-patch*))
(defvar *present-patch* (make-present-patch))

(defun present-replay-patch-begin (p image code guest-bytes texels)
  "patches of IMAGE, of format CODE, begin: at most TEXELS of them -> 1, 0 when the upload buffer has no room"
  (declare (type present p) (type u32 image code guest-bytes texels))
  (let ((c *present-patch*) (host (present-replay-host-block-bytes code 2)))
    (declare (type u32 host))
    (present-frame p)
    (present-end-pass p)
    (let ((at (present-upload-block p (* texels host))))
      (declare (type u32 at))
      (when (= at #xFFFFFFFF) (return-from present-replay-patch-begin 0))
      (setf (ppt-image c) image (ppt-code c) code (ppt-guest c) guest-bytes (ppt-host c) host
            (ppt-at c) at (ppt-h c) 0)
      1)))

(defun present-replay-patch-flush ()
  (let ((c *present-patch*))
    (unless (= (ppt-h c) 0)
      (rh-texture-copy-box (ppt-image c) 0 0 (ppt-x c) (ppt-y c) 0 (ppt-w c) (ppt-h c) 1 (ppt-from c))
      (setf (ppt-h c) 0)))
  nil)

(defun present-replay-patch-texels (ea n)
  "N more texels of the row that PRESENT-REPLAY-PATCH-ROW ends, from guest EA"
  (declare (type u32 ea n))
  (let ((c *present-patch*))
    (present-replay-convert-be 2 (ppt-code c) ea (ppt-at c) n (ppt-guest c) (ppt-host c))
    (setf (ppt-at c) (+ (ppt-at c) (* n (ppt-host c)))))
  nil)

(defun present-replay-patch-row (x y w)
  "the last W texels given are those from (X, Y) on"
  (declare (type u32 x y w))
  (let ((c *present-patch*))
    (if (and (/= (ppt-h c) 0) (= x (ppt-x c)) (= w (ppt-w c)) (= y (+ (ppt-y c) (ppt-h c))))
        (setf (ppt-h c) (+ (ppt-h c) 1))
        (progn
          (present-replay-patch-flush)
          (setf (ppt-x c) x (ppt-y c) y (ppt-w c) w (ppt-h c) 1 (ppt-from c) (- (ppt-at c) (* w (ppt-host c)))))))
  nil)

(defmacro present-replay-target-containing ((p address code-var) format-bytes-form)
  "slot + 1 of the colour target that a write-back would store over ADDRESS, or 0: one the GPU wrote since its last
   write-back, its rows as far apart as in guest memory. What lies between its rows is not its own: another target
   may stand there"
  (let ((pv (gensym "P")) (av (gensym "ADDR")) (i (gensym "I")) (base (gensym "BASE")) (row (gensym "ROW"))
        (stride (gensym "STRIDE")))
    `(let ((,pv ,p) (,av ,address))
       (declare (type present ,pv) (type u64 ,av))
       (dotimes (,i (pr-target-count ,pv) 0)
         (let* ((,base (aref (pr-target-address ,pv) ,i)) (,code-var (aref (pr-target-format ,pv) ,i))
                (,row (* (aref (pr-target-width ,pv) ,i) ,format-bytes-form))
                (,stride (max (aref (pr-target-pitch ,pv) ,i) ,row)))
           (declare (type u64 ,base) (type u32 ,code-var ,row ,stride))
           (when (and (= (aref (pr-target-new ,pv) ,i) 1) (/= ,row 0) (>= ,av ,base)
                      (< ,av (+ ,base (* (aref (pr-target-height ,pv) ,i) ,stride)))
                      (< (mod (- ,av ,base) ,stride) ,row)
                      (not (rh-depth-format-p (rh-surface-format ,code-var))))
             (return (+ ,i 1))))))))

(defun present-replay-srgb-by-view (code srgb)
  "gamma mask (R G B) a view of CODE can decode itself (7 or 0)"
  (declare (type u32 code) (type u4 srgb))
  (let* ((hf0 (rh-format-of code :texture))
         (hf (if (/= hf0 0) hf0 (rh-decode-format code))))
    (declare (type u32 hf0 hf))
    (if (and (= (logand srgb 7) 7) (/= (rh-srgb-format hf) 0)
             (<= (gfx-code component-swizzle r) (rh-texture-channel code 0) (gfx-code component-swizzle b))
             (<= (gfx-code component-swizzle r) (rh-texture-channel code 1) (gfx-code component-swizzle b))
             (<= (gfx-code component-swizzle r) (rh-texture-channel code 2) (gfx-code component-swizzle b)))
        7 0)))

(defun present-replay-texture-key (g u)
  "hash of unit U's texture shape (everything except the address)"
  (declare (type gfx g) (type u8 u))
  (let ((h #xCBF29CE484222325))
    (declare (type u64 h))
    (setq h (present-mix h (gfx-ref g texture u format)))
    (setq h (present-mix h (logior (gfx-ref g texture u width) (ash (gfx-ref g texture u height) 16)
                                   (ash (gfx-ref g texture u depth) 32) (ash (gfx-ref g texture u levels) 48))))
    (setq h (present-mix h (logior (gfx-ref g texture u kind) (ash (gfx-ref g texture u layout) 8)
                                   (ash (gfx-ref g texture u border) 16) (ash (gfx-ref g texture u pitch) 24))))
    (present-mix h (max 1 (gfx-ref g texture u layers)))))

(defun present-replay-texture-faces (g u)
  (declare (type gfx g) (type u8 u))
  (let ((k (gfx-ref g texture u kind))
        (layers (max 1 (gfx-ref g texture u layers))))
    (declare (type u8 k) (type u32 layers))
    (cond ((or (gfx-texture-cube-p k) (gfx-texture-cube-array-p k)) (max 6 layers))
          ((gfx-texture-d2-array-p k) layers)
          (t 1))))

(defun present-replay-texture-shadow-p (g u)
  (declare (type gfx g) (type u8 u))
  (let ((k (gfx-ref g texture u kind)))
    (or (= k (gfx-code texture-kind d2-shadow))
        (= k (gfx-code texture-kind cube-shadow))
        (= k (gfx-code texture-kind d2-array-shadow))
        (= k (gfx-code texture-kind cube-array-shadow)))))

(defun present-replay-texture-no-format (code use)
  (declare (type u32 code) (type u8 use))
  (present-texture-no-format (rp-refusal (rh-ctx)) code use))

(defun present-replay-texture-decoded (code)
  (declare (type u32 code))
  (setf (rp-tex-decoded (rh-ctx)) (+ (rp-tex-decoded (rh-ctx)) 1))
  (present-texture-decoded (rp-refusal (rh-ctx)) code))

(defun present-replay-sampler-normalized (p g u)
  "cached sampler for unit U forcing normalised coordinates while preserving G's unnormalized flag"
  (declare (type present p) (type gfx g) (type u8 u))
  (let ((unnorm (gfx-ref g texture u unnormalized)))
    (declare (type u8 unnorm))
    (setf (gfx-ref g texture u unnormalized) 0)
    (prog1 (pair-sampler-key (rp-pc (rh-ctx)) p g u (present-sampler-key g u))
      (setf (gfx-ref g texture u unnormalized) unnorm))))

(defun present-replay-dummy (p kind)
  "1x1 zero/depth dummy texture view for KIND in the cache"
  (declare (type present p) (type u8 kind))
  (let* ((k (if (or (= kind (gfx-code texture-kind none)) (>= kind 10))
                (gfx-code texture-kind d2) kind))
         (depth (or (= k (gfx-code texture-kind d2-shadow))
                    (= k (gfx-code texture-kind cube-shadow))
                    (= k (gfx-code texture-kind d2-array-shadow))
                    (= k (gfx-code texture-kind cube-array-shadow))))
         (cube (or (gfx-texture-cube-p k) (gfx-texture-cube-array-p k)))
         (format (if depth (rh-dummy-depth-format) (rh-rgba8-format)))
         (layers (if cube 6 1)))
    (when (= (aref (rp-dummy (rh-ctx)) k) 0)
      (let ((image (rh-texture 1 1 1 layers 1 format
                                     (logior (if cube 1 0) (if (= k (gfx-code texture-kind d3)) 2 0))))
            (at (present-align p)))
        (when (= image 0) (return-from present-replay-dummy 0))
        (rh-put32 at 0) (setf (pr-upload p) (+ at 4))
        (present-end-pass p)
        (dotimes (f layers) (rh-texture-copy image 0 f 1 1 1 at))
        (rh-image-use image 1)
        (setf (aref (rp-dummy (rh-ctx)) k) image)))
    (pair-view-of (rp-pc (rh-ctx)) p (aref (rp-dummy (rh-ctx)) k) format (rh-view-type k)
                  #x06050403 (rh-aspect (if depth 1 0) 0) 1 layers)))

(defmacro present-replay-swizzle-word ((code g u rtt ch-var) rtt-channel-form)
  "4-byte packed component mapping for unit U (through RTT-CHANNEL-FORM when RTT=1, else rh-texture-channel)."
  (let ((cv (gensym "CODE")) (gv (gensym "G")) (uv (gensym "U")) (rv (gensym "RTT"))
        (w (gensym "W")) (o (gensym "O")) (s (gensym "S")) (v (gensym "V")))
    `(let ((,cv ,code) (,gv ,g) (,uv ,u) (,rv ,rtt) (,w 0))
       (declare (type u32 ,cv ,w) (type gfx ,gv) (type u8 ,uv) (type u1 ,rv))
       (dotimes (,o 4 ,w)
         (let* ((,s (case ,o (0 (gfx-ref ,gv texture ,uv swizzle-r)) (1 (gfx-ref ,gv texture ,uv swizzle-g))
                      (2 (gfx-ref ,gv texture ,uv swizzle-b)) (otherwise (gfx-ref ,gv texture ,uv swizzle-a))))
                (,v (if (< ,s (gfx-code component-swizzle r))
                        ,s
                        (let ((,ch-var (- ,s (gfx-code component-swizzle r))))
                          (if (= ,rv 1) ,rtt-channel-form (rh-texture-channel ,cv ,ch-var))))))
           (setq ,w (logior ,w (ash ,v (* 8 ,o)))))))))

(defun present-replay-tex-finish-upload (image)
  "transition IMAGE to sampled layout and count the upload in the pair-cache"
  (declare (type u32 image))
  (rh-image-use image 1)
  (let ((c (rp-pc (rh-ctx)))) (setf (pc-tex-uploads c) (+ (pc-tex-uploads c) 1)))
  nil)

(defmacro present-replay-upload-gfx-level
    ((p g u use kind image face level base
      &key level-blocks-fn level-extent-fn level-offset-fn texel-offset-fn format-bytes-fn place-fn run-fn))
  "Upload one face/level of unit U into IMAGE (with optional GPU TEXDEC when KIND /= 0) -> 0 ok, 1 full.
   A machine whose memory is not where its GPU counts it says so with (PLACE-FN ea), where the byte that the GPU calls
   EA lies, and (RUN-FN ea n), how many of the N bytes from there on lie together."
  (let ((pv (gensym "P")) (gv (gensym "G")) (uv (gensym "U")) (usv (gensym "USE")) (kv (gensym "KIND"))
        (imv (gensym "IMG")) (fv (gensym "FACE")) (lv (gensym "LVL")) (bv (gensym "BASE"))
        (code (gensym "CODE")) (layout (gensym "LAY")) (w (gensym "W")) (h (gensym "H")) (d (gensym "D"))
        (pitch (gensym "PITCH")) (border (gensym "BDR")) (wb (gensym "WB")) (hb (gensym "HB"))
        (ew (gensym "EW")) (eh (gensym "EH")) (dl (gensym "DL")) (gb (gensym "GB")) (hb2 (gensym "HBY"))
        (obpp (gensym "OBPP")) (oslice (gensym "OSLICE")) (hdr (gensym "HDR")) (start (gensym "ST")) (at (gensym "AT"))
        (z (gensym "Z")) (y (gensym "Y")) (x (gensym "X")) (row (gensym "ROW")) (src (gensym "SRC")) (dst (gensym "DST"))
        (n (gensym "N")))
    `(block replay-ulvl
       (let* ((,pv ,p) (,gv ,g) (,uv ,u) (,usv ,use) (,kv ,kind) (,imv ,image) (,fv ,face) (,lv ,level) (,bv ,base)
              (,code (gfx-ref ,gv texture ,uv format)) (,layout (gfx-ref ,gv texture ,uv layout))
              (,w (gfx-ref ,gv texture ,uv width)) (,h (gfx-ref ,gv texture ,uv height)) (,d (gfx-ref ,gv texture ,uv depth))
              (,pitch (gfx-ref ,gv texture ,uv pitch)) (,border (gfx-ref ,gv texture ,uv border))
              (,wb (,level-blocks-fn ,code ,w ,lv)) (,hb (,level-blocks-fn ,code ,h ,lv))
              (,ew (,level-extent-fn ,w ,lv)) (,eh (,level-extent-fn ,h ,lv)) (,dl (,level-extent-fn ,d ,lv))
              (,gb (,format-bytes-fn ,code))
              (,hb2 (if (/= ,kv 0) ,gb (present-replay-host-block-bytes ,code ,usv)))
              (,obpp (if (/= ,kv 0) (rh-decode-bytes ,code) 0))
              (,oslice (if (/= ,kv 0) (wrap 32 (rh-decode-slice-bytes ,kv ,obpp ,ew ,eh)) 0))
              (,hdr (if (/= ,kv 0) (if (> ,dl 1) (* 256 ,dl) 64) 0))
              (,start (wrap 32 (+ ,bv (,level-offset-fn ,code ,layout ,w ,h ,d ,pitch ,border ,lv))))
              (,at (if (/= ,kv 0)
                       (rh-decode-reserve ,pv (+ (* ,wb ,hb ,dl ,gb) (- ,hdr 64)) (* ,dl ,oslice))
                       (present-upload-block ,pv (* ,wb ,hb ,dl ,hb2)))))
         (declare (type u32 ,gb ,hb2 ,obpp ,oslice ,hdr ,start ,at))
         (when (or (= ,at #xFFFFFFFF) (and (/= ,kv 0) (> ,dl 1) (/= (logand ,oslice 3) 0)))
           (return-from replay-ulvl 1))
         (dotimes (,z ,dl)
           (dotimes (,y ,hb)
             (let ((,row (+ ,at ,hdr (* ,hb2 ,wb (+ ,y (* ,hb ,z))))))
               (declare (type u32 ,row))
               (if (= ,layout (gfx-code texture-layout linear))
                   (let ((,src (wrap 32 (+ ,start (,texel-offset-fn ,code ,layout ,w ,h ,d ,pitch ,border ,lv 0 ,y ,z)))))
                     ,(if place-fn
                          `(let ((,x 0))
                             (declare (type u32 ,x))
                             (loop while (< ,x ,wb)
                                   do (let ((,n (max 1 (floor (,run-fn ,src (* (- ,wb ,x) ,gb)) ,gb)))
                                            (,dst (+ ,row (* ,x ,hb2))))
                                        (declare (type u32 ,n ,dst))
                                        (if (/= ,kv 0) (rh-put-guest ,dst (,place-fn ,src) (* ,n ,gb) 0)
                                            (present-replay-convert-be ,usv ,code (,place-fn ,src) ,dst ,n ,gb ,hb2))
                                        (setq ,x (+ ,x ,n) ,src (wrap 32 (+ ,src (* ,n ,gb)))))))
                          `(if (/= ,kv 0) (rh-put-guest ,row ,src (* ,wb ,gb) 0)
                               (present-replay-convert-be ,usv ,code ,src ,row ,wb ,gb ,hb2))))
                   (dotimes (,x ,wb)
                     (let ((,src ,(let ((ea `(wrap 32 (+ ,start
                                                         (,texel-offset-fn ,code ,layout ,w ,h ,d ,pitch ,border ,lv
                                                                           ,x ,y ,z)))))
                                    (if place-fn `(,place-fn ,ea) ea)))
                           (,dst (+ ,row (* ,x ,hb2))))
                       (if (/= ,kv 0) (rh-put-guest ,dst ,src ,gb 0)
                           (present-replay-convert-be ,usv ,code ,src ,dst 1 ,gb ,hb2))))))))
         (let ((,dst (if (/= ,kv 0)
                         (rh-decode-slices
                          ,pv ,kv ,code (if (and (rh-decode-astc-p ,kv) (/= (logand (gfx-ref ,gv texture ,uv srgb) 7) 0)) 1 0)
                          ,at 0 ,ew ,eh ,dl (* ,wb ,gb) ,hb ,obpp (floor ,hdr 4) (rh-decode-dst))
                         ,at)))
           (declare (type u32 ,dst))
           (rh-texture-copy ,imv ,lv ,fv ,ew ,eh ,dl ,dst))
         0))))

(defmacro present-replay-upload-gfx-texture
    ((p g u use image &key face-bytes-form level-blocks-fn level-extent-fn level-offset-fn texel-offset-fn
      format-bytes-fn place-fn run-fn))
  "Upload every face and mip level of unit U into IMAGE and transition to sampled -> 0 ok, 1 full."
  (let ((pv (gensym "P")) (gv (gensym "G")) (uv (gensym "U")) (usv (gensym "USE"))
        (imv (gensym "IMG")) (code (gensym "CODE")) (kind (gensym "KIND")) (fb (gensym "FB"))
        (base (gensym "BASE")) (f (gensym "F")) (l (gensym "L")))
    `(block replay-utex
       (let* ((,pv ,p) (,gv ,g) (,uv ,u) (,usv ,use) (,imv ,image)
              (,code (gfx-ref ,gv texture ,uv format))
              (,kind (if (= ,usv 0) (rh-decode-kind ,code) 0))
              (,fb ,face-bytes-form)
              (,base (wrap 32 (gfx-ref ,gv texture ,uv address))))
         (declare (type present ,pv) (type gfx ,gv) (type u8 ,uv ,usv) (type u32 ,imv ,code ,kind ,fb ,base))
         (dotimes (,f (present-replay-texture-faces ,gv ,uv))
           (dotimes (,l (gfx-ref ,gv texture ,uv levels))
             (unless (= (present-replay-upload-gfx-level
                          (,pv ,gv ,uv ,usv ,kind ,imv ,f ,l (wrap 32 (+ ,base (* ,f ,fb)))
                           :level-blocks-fn ,level-blocks-fn :level-extent-fn ,level-extent-fn
                           :level-offset-fn ,level-offset-fn :texel-offset-fn ,texel-offset-fn
                           :format-bytes-fn ,format-bytes-fn :place-fn ,place-fn :run-fn ,run-fn))
                        0)
               (rh-image-use ,imv 1)
               (return-from replay-utex 1))))
         (present-replay-tex-finish-upload ,imv)
         0))))

(defmacro present-replay-ensure-gfx-texture
    ((p g u use bytes-form upload-fn &key picture-hash-form content-hash-form))
  "Ensure core:gfx texture unit U in the pair-cache (supporting BC/ASTC GPU decode fallback) -> slot+1 or 0.
   PICTURE-HASH-FORM: the hash of a display buffer (USE 2), which its flip has made already; CONTENT-HASH-FORM: that of
   the texture's memory, when it is not the BYTES at its address."
  (let ((pv (gensym "P")) (gv (gensym "G")) (uv (gensym "U")) (usv (gensym "USE"))
        (pc (gensym "PC")) (addr (gensym "ADDR")) (bytes (gensym "BYTES")) (code (gensym "CODE"))
        (hf (gensym "HF")) (faces (gensym "FACES")) (flags (gensym "FLAGS"))
        (hf0 (gensym "HF0")) (dec (gensym "DEC")) (img (gensym "IMG")) (sl (gensym "SL")))
    `(block replay-gtex
       (let* ((,pv ,p) (,gv ,g) (,uv ,u) (,usv ,use) (,pc (rp-pc (rh-ctx)))
              (,addr (gfx-ref ,gv texture ,uv address)) (,bytes ,bytes-form)
              (,code (gfx-ref ,gv texture ,uv format)) (,hf 0) (,faces 1) (,flags 0))
         (declare (type present ,pv) (type gfx ,gv) (type u8 ,uv ,usv) (type pair-cache ,pc)
                  (type u32 ,bytes ,code ,hf ,faces ,flags))
         (pair-texture-ensure
           (,pc ,pv ,addr (present-replay-texture-key ,gv ,uv) (+ (pr-frames ,pv) 1) ,img ,sl
            :return-slot t :format ,hf :w (gfx-ref ,gv texture ,uv width) :h (gfx-ref ,gv texture ,uv height)
            :d (gfx-ref ,gv texture ,uv depth) :layers ,faces :levels (gfx-ref ,gv texture ,uv levels) :flags ,flags
            :hash-form ,(let ((content (or content-hash-form `(present-texture-hash (wrap 32 ,addr) ,bytes))))
                          (if picture-hash-form `(if (= ,usv 2) ,picture-hash-form ,content) content))
            :on-hit (setf (pc-tex-hits ,pc) (+ (pc-tex-hits ,pc) 1))
            :on-upload-hit (progn (present-end-pass ,pv)
                                  (unless (= (,upload-fn ,pv ,gv ,uv ,usv (aref (pc-tex-image ,pc) ,sl)) 0)
                                    (setf (aref (pc-tex-hash ,pc) ,sl) 0 (pc-tex-full ,pc) (+ (pc-tex-full ,pc) 1))))
            :on-upload-new (progn (present-end-pass ,pv)
                                  (unless (= (,upload-fn ,pv ,gv ,uv ,usv (aref (pc-tex-image ,pc) ,sl)) 0)
                                    (setf (aref (pc-tex-hash ,pc) ,sl) 0 (pc-tex-full ,pc) (+ (pc-tex-full ,pc) 1)))))
           (let* ((,hf0 (case ,usv (0 (rh-format-of ,code :texture)) (1 (rh-format-of ,code :shadow))
                          (otherwise (rh-format-of ,code :color))))
                  (,dec (and (= ,usv 0) (= ,hf0 0) (/= (rh-decode-kind ,code) 0))))
             (setq ,hf (if ,dec (rh-decode-format ,code) ,hf0)
                   ,faces (present-replay-texture-faces ,gv ,uv)
                   ,flags (logior (if (and (or (gfx-texture-cube-p (gfx-ref ,gv texture ,uv kind))
                                               (gfx-texture-cube-array-p (gfx-ref ,gv texture ,uv kind)))
                                           (>= ,faces 6)
                                           (= (mod ,faces 6) 0)
                                           (= (gfx-ref ,gv texture ,uv width) (gfx-ref ,gv texture ,uv height)))
                                      1 0)
                                  (if (= (gfx-ref ,gv texture ,uv kind) (gfx-code texture-kind d3)) 2 0)
                                  (if (= (rh-srgb-format ,hf) 0) 0 4)))
             (when (and ,dec (/= ,hf 0)) (present-replay-texture-decoded ,code))
             (when (= ,hf 0)
               (present-replay-texture-no-format ,code ,usv)
               (return-from replay-gtex 0))))))))

;;; ---- a cube whose faces were drawn ----
;;; Each face of a console's cube, and each of its levels, is a target of its own: a 2D image. The view a cube's
;;; shader reads must be a cube's (VUID-vkCmdDraw-viewType-07752: with a 2D view it reads past the image's end), so
;;; the faces are copied into one image with six layers, on the GPU, again when one of them was drawn since.

(defun present-replay-cube-target (p address width height bytes format)
  "slot + 1 of the colour target at ADDRESS that is WIDTH x HEIGHT, has texels of BYTES bytes and is newer than the
   memory there, 0 for none; with a FORMAT, only a target of that format"
  (declare (type present p) (type u64 address) (type u32 width height bytes format))
  (let* ((slot (present-replay-target-at-for p address 0 width height bytes)) (i (- (max slot 1) 1))
         (code (aref (pr-target-format p) i)))
    (declare (type u32 slot i code))
    (if (or (= slot 0) (/= (aref (pr-target-width p) i) width) (/= (aref (pr-target-height p) i) height)
            (and (/= format 0) (/= code format)) (rh-depth-format-p (rh-surface-format code))
            (= (present-replay-target-current-p address) 0))
        0
        slot)))

(defmacro present-replay-cube-levels ((p g u) face-bytes-form level-offset-fn)
  "how many levels of unit U's cube, from level 0 on, have a target of one format for each of the six faces; CTX's
   CUBE-SLOT gets them. FACE-BYTES-FORM: the guest bytes from one face to the next"
  (let ((pv (gensym "P")) (gv (gensym "G")) (uv (gensym "U")) (fb (gensym "FB")) (code (gensym "CODE"))
        (w (gensym "W")) (h (gensym "H")) (bytes (gensym "BYTES")) (fmt (gensym "FMT")) (n (gensym "N")) (l (gensym "L"))
        (f (gensym "F")) (slot (gensym "SLOT")) (at (gensym "AT")))
    `(let* ((,pv ,p) (,gv ,g) (,uv ,u) (,fb ,face-bytes-form) (,code (gfx-ref ,gv texture ,uv format))
            (,w (gfx-ref ,gv texture ,uv width)) (,h (gfx-ref ,gv texture ,uv height))
            (,bytes (present-replay-texel-bytes ,code)) (,fmt 0) (,n 0))
       (declare (type u32 ,fb ,code ,w ,h ,bytes ,fmt ,n))
       (block replay-cube-levels
         (when (= ,bytes 0) (return-from replay-cube-levels 0))
         (dotimes (,l (min 14 (gfx-ref ,gv texture ,uv levels)))
           (let ((,at (+ (gfx-ref ,gv texture ,uv address)
                         (,level-offset-fn ,code (gfx-ref ,gv texture ,uv layout) ,w ,h (gfx-ref ,gv texture ,uv depth)
                                           (gfx-ref ,gv texture ,uv pitch) (gfx-ref ,gv texture ,uv border) ,l))))
             (declare (type u64 ,at))
             (dotimes (,f 6)
               (let ((,slot (present-replay-cube-target ,pv (+ ,at (* ,f ,fb)) (max 1 (ash ,w (- ,l)))
                                                       (max 1 (ash ,h (- ,l))) ,bytes ,fmt)))
                 (declare (type u32 ,slot))
                 (when (= ,slot 0) (return-from replay-cube-levels ,n))
                 (setq ,fmt (aref (pr-target-format ,pv) (- ,slot 1)))
                 (setf (aref (rp-cube-slot (rh-ctx)) (+ (* 6 ,l) ,f)) ,slot))))
           (setq ,n (+ ,l 1)))
         ,n))))

(defun present-replay-cube-stamp (p n)
  "changes when one of the first N targets of CTX's CUBE-SLOT was drawn since: a pass gives its targets a new use,
   and a copy (PRESENT-REPLAY-CUBE-FILL) ends the open pass, so what is drawn after it is in another pass"
  (declare (type present p) (type u32 n))
  (let ((h #xCBF29CE484222325))
    (declare (type u64 h))
    (dotimes (k n h)
      (let* ((i (- (aref (rp-cube-slot (rh-ctx)) k) 1)) (image (aref (pr-target-image p) i)))
        (declare (type u32 i image))
        (setq h (present-mix (present-mix h (logior (aref (pr-target-use p) i) (ash image 32))) (rh-image-gen image)))))))

(defun present-replay-cube-fill (p image levels width height)
  "the targets in CTX's CUBE-SLOT copied into IMAGE's faces and LEVELS -> 1, 0 when one could not be. Each target is
   left as a texture's image is: another unit of this draw may read it as the 2D texture it is too"
  (declare (type present p) (type u32 image levels width height))
  (let ((ok 1))
    (declare (type u1 ok))
    (setf (rp-cube-copies (rh-ctx)) (wrap 32 (+ (rp-cube-copies (rh-ctx)) 1)))
    (present-end-pass p)
    (dotimes (l levels)
      (dotimes (f 6)
        (let ((src (aref (pr-target-image p) (- (aref (rp-cube-slot (rh-ctx)) (+ (* 6 l) f)) 1))))
          (declare (type u32 src))
          (when (= (rh-image-copy src image l f (max 1 (ash width (- l))) (max 1 (ash height (- l)))) 0) (setq ok 0))
          (rh-image-use src 1)
          (setf (aref (pr-sampled p) src) 1))))
    (rh-image-use image 1)
    ok))

(defun present-replay-cube-image (p g u levels)
  "slot + 1 in the pair cache of the cube of unit U whose LEVELS are the targets in CTX's CUBE-SLOT, 0 when it cannot
   be made"
  (declare (type present p) (type gfx g) (type u8 u) (type u32 levels))
  (let* ((pc (rp-pc (rh-ctx))) (w (gfx-ref g texture u width)) (h (gfx-ref g texture u height))
         (hf (rh-surface-format (aref (pr-target-format p) (- (aref (rp-cube-slot (rh-ctx)) 0) 1)))))
    (declare (type u32 w h hf))
    (macrolet ((fill ()
                 '(when (= (present-replay-cube-fill p image levels w h) 0)
                   (setf (aref (pc-tex-hash pc) slot) 0 (pc-tex-full pc) (+ (pc-tex-full pc) 1)))))
      (pair-texture-ensure
          (pc p (gfx-ref g texture u address) (present-mix (present-replay-texture-key g u) (logior (ash hf 32) (ash levels 8) 6))
           (+ (pr-frames p) 1) image slot
           :check-once nil :return-slot t :format hf :w w :h h :layers 6 :levels levels
           :flags 5 :hash-form (present-replay-cube-stamp p (* 6 levels))    ; a cube, with views of other formats
           :on-upload-hit (fill) :on-upload-new (fill))))))

(defmacro present-replay-prepare-gfx-unit
    ((p g u ch-var &key depth-fmt-form rtt-channel-form ensure-tex-form face-bytes-form level-offset-fn))
  "Prepare unit U's view, sampler (normalised), and layout into the pair-cache (dummy, RTT with self-read, or cached texture)."
  (let ((pv (gensym "P")) (gv (gensym "G")) (uv (gensym "U")) (pc (gensym "PC"))
        (kind (gensym "KIND")) (shadow (gensym "SHD")) (tcode (gensym "TC")) (wd (gensym "WD")) (tgt (gensym "TGT"))
        (img (gensym "IMG")) (hf (gensym "HF")) (depth (gensym "DEP")) (byv (gensym "BYV"))
        (vv0 (gensym "VV0")) (vv (gensym "VV")) (self (gensym "SELF")) (entry (gensym "ENT")) (cube (gensym "CUBE"))
        (flat (gensym "FLAT")) (cent (gensym "CENT")))
    `(let* ((,pv ,p) (,gv ,g) (,uv ,u) (,pc (rp-pc (rh-ctx)))
            (,kind (gfx-ref ,gv texture ,uv kind)) (,shadow (present-replay-texture-shadow-p ,gv ,uv))
            (,tcode (gfx-ref ,gv texture ,uv format))
            (,wd (if (or ,shadow ,depth-fmt-form) 1 0))
            ;; a target is one 2D image: what a cube's or a volume's shader reads is never it
            (,flat (= (rh-view-type ,kind) (rh-view-2d)))
            (,tgt (if ,flat (present-replay-texture-target ,pv ,gv ,uv ,wd) 0))
            (,cube (if (and (= (gfx-ref ,gv texture ,uv enable) 1) (= ,wd 0) (gfx-texture-cube-p ,kind))
                       (present-replay-cube-levels (,pv ,gv ,uv) ,face-bytes-form ,level-offset-fn)
                       0))
            (,cent (if (= ,cube 0) 0 (present-replay-cube-image ,pv ,gv ,uv ,cube))))
       (cond ((or (= (gfx-ref ,gv texture ,uv enable) 0) (= ,kind (gfx-code texture-kind none)))
              (setf (aref (pc-views ,pc) ,uv) (present-replay-dummy ,pv ,kind)
                    (aref (pc-layouts ,pc) ,uv) (rh-layout :sampled)))
             ((/= ,tgt 0)
              (let* ((,img (aref (pr-target-image ,pv) (- ,tgt 1)))
                     (,hf (rh-surface-format (aref (pr-target-format ,pv) (- ,tgt 1))))
                     (,depth (rh-depth-format-p ,hf))
                     (,byv (if (or ,depth ,shadow) 0 (present-replay-srgb-by-view ,tcode (gfx-ref ,gv texture ,uv srgb))))
                     (,vv0 (if ,depth ,hf (rh-rtt-view-format ,hf ,tcode)))
                     (,vv (if (and (/= ,byv 0) (/= (rh-srgb-format ,vv0) 0)) (rh-srgb-format ,vv0) ,vv0))
                     (,self (and (not ,depth) (= (gfx-ref ,gv texture ,uv address) (gfx-ref ,gv attachment 0 address)))))
                (setq ,img (rh-sampled-image ,pv ,gv ,img ,self))
                (setf (pc-tex-rtt ,pc) (+ (pc-tex-rtt ,pc) 1)
                      (aref (pc-views ,pc) ,uv)
                      (pair-view-of ,pc ,pv ,img ,vv (rh-view-2d)
                                    (if ,depth #x03030303 (present-replay-swizzle-word (,tcode ,gv ,uv 1 ,ch-var) ,rtt-channel-form))
                                    (rh-aspect (if ,depth 1 0) 0) 1 1)
                      (aref (pc-layouts ,pc) ,uv) (cond (,self (rh-layout :self))
                                                        (,depth (rh-layout :depth))
                                                        (t (rh-layout :sampled))))))
             ((/= ,cent 0)
              (let* ((,hf (aref (pc-tex-format ,pc) (- ,cent 1)))
                     (,byv (present-replay-srgb-by-view ,tcode (gfx-ref ,gv texture ,uv srgb)))
                     (,vv0 (rh-rtt-view-format ,hf ,tcode))
                     (,vv (if (and (/= ,byv 0) (/= (rh-srgb-format ,vv0) 0)) (rh-srgb-format ,vv0) ,vv0)))
                (setf (pc-tex-rtt ,pc) (+ (pc-tex-rtt ,pc) 1)
                      (aref (pc-views ,pc) ,uv)
                      (pair-view-of ,pc ,pv (aref (pc-tex-image ,pc) (- ,cent 1)) ,vv (rh-view-cube)
                                    (present-replay-swizzle-word (,tcode ,gv ,uv 1 ,ch-var) ,rtt-channel-form)
                                    (rh-aspect 0 0) ,cube 6)
                      (aref (pc-layouts ,pc) ,uv) (rh-layout :sampled))))
             (t
              (let ((,entry ,ensure-tex-form))
                (if (= ,entry 0)
                    (setf (aref (pc-views ,pc) ,uv) (present-replay-dummy ,pv ,kind)
                          (aref (pc-layouts ,pc) ,uv) (rh-layout :sampled))
                    (let* ((,hf (aref (pc-tex-format ,pc) (- ,entry 1)))
                           (,byv (if ,shadow 0 (present-replay-srgb-by-view ,tcode (gfx-ref ,gv texture ,uv srgb)))))
                      (setf (aref (pc-views ,pc) ,uv)
                            (pair-view-of ,pc ,pv (aref (pc-tex-image ,pc) (- ,entry 1))
                                          (if (= ,byv 0) ,hf (rh-srgb-format ,hf)) (rh-view-type ,kind)
                                          (if ,shadow #x03030303 (present-replay-swizzle-word (,tcode ,gv ,uv 0 ,ch-var) ,rtt-channel-form))
                                          (rh-aspect (if (rh-depth-format-p ,hf) 1 0) 0)
                                          (gfx-ref ,gv texture ,uv levels) (present-replay-texture-faces ,gv ,uv))
                            (aref (pc-layouts ,pc) ,uv) (rh-layout :sampled)))))))
       (setf (aref (pc-samplers ,pc) ,uv) (present-replay-sampler-normalized ,pv ,gv ,uv))
       nil)))

(defun present-replay-pc ()
  "active replay backend's pair-cache"
  (rp-pc (rh-ctx)))

(defun present-replay-stage-cache (frag-p)
  "active replay backend's shader stage cache (0 = vertex, 1 = fragment)"
  (declare (type u1 frag-p))
  (if (= frag-p 1) (rp-fs-cache (rh-ctx)) (rp-vs-cache (rh-ctx))))

(defun present-replay-stage-inputs (frag-p slot)
  "input attribute bitmask stored for stage FRAG-P at SLOT"
  (declare (type u1 frag-p) (type u32 slot))
  (aref (sc-inputs (present-replay-stage-cache frag-p)) slot))

(defun present-replay-stage-samplers (frag-p slot)
  "sampler unit bitmask stored for stage FRAG-P at SLOT"
  (declare (type u1 frag-p) (type u32 slot))
  (aref (sc-samplers (present-replay-stage-cache frag-p)) slot))

(defun present-replay-stage-aux (frag-p slot)
  "auxiliary metadata stored for stage FRAG-P at SLOT"
  (declare (type u1 frag-p) (type u32 slot))
  (aref (sc-aux (present-replay-stage-cache frag-p)) slot))

(defun present-replay-made () (rp-made (rh-ctx)))
(defun present-replay-failed () (rp-failed (rh-ctx)))
(defun present-replay-untranslated () (rp-untranslated (rh-ctx)))
(defun present-replay-no-format () (texrefusal-count (rp-refusal (rh-ctx))))
(defun present-replay-tex-decoded () (rp-tex-decoded (rh-ctx)))

(defun present-replay-add-untranslated (n)
  (declare (type u32 n))
  (setf (rp-untranslated (rh-ctx)) (+ (rp-untranslated (rh-ctx)) n)))

(defun present-replay-inc-failed ()
  (setf (rp-failed (rh-ctx)) (+ (rp-failed (rh-ctx)) 1)))

(defun present-replay-vp-up () (rp-vp-up (rh-ctx)))
(defun present-replay-vp-off () (rp-vp-off (rh-ctx)))
(defun present-replay-fp-up () (rp-fp-up (rh-ctx)))
(defun present-replay-fp-off () (rp-fp-off (rh-ctx)))

(defun present-replay-set-vp-cache (up off)
  (declare (type u32 up off))
  (setf (rp-vp-up (rh-ctx)) up (rp-vp-off (rh-ctx)) off))

(defun present-replay-set-fp-cache (up off)
  (declare (type u32 up off))
  (setf (rp-fp-up (rh-ctx)) up (rp-fp-off (rh-ctx)) off))

(defun present-replay-set-vb-count (n)
  (declare (type u32 n))
  (setf (pc-vb-count (rp-pc (rh-ctx))) n))

(defun present-replay-tex-image (slot)
  (declare (type u32 slot))
  (aref (pc-tex-image (rp-pc (rh-ctx))) slot))

(defun present-replay-overwritten () (rp-overwritten (rh-ctx)))

(defun present-replay-async-enable (on)
  "Enable (non-zero) or disable (0, deterministic synchronous default) async shader/PSO enqueueing."
  (declare (type u32 on))
  (setf *progs-async-enabled* (if (/= on 0) 1 0))
  *progs-async-enabled*)

(defun present-replay-async-enqueue (key-lo key-hi stage)
  "Enqueue (KEY-LO, KEY-HI, STAGE) on the backend-neutral async compile queue -> slot or +PROGS-ASYNC-CAP+."
  (declare (type u64 key-lo key-hi) (type u8 stage))
  (progs-async-enqueue key-lo key-hi stage))

(defun present-replay-async-poll (key-lo key-hi stage)
  "Return the async compile state (+PROGS-ASYNC-STATE-*+) for (KEY-LO, KEY-HI, STAGE)."
  (declare (type u64 key-lo key-hi) (type u8 stage))
  (progs-async-poll key-lo key-hi stage))

(defun present-replay-async-pump (budget)
  "Claim up to BUDGET queued async compile jobs -> number of jobs claimed."
  (declare (type u32 budget))
  (let ((taken 0))
    (declare (type u32 taken))
    (dotimes (i budget taken)
      (declare (ignore i))
      (let ((slot (progs-async-take-next)))
        (declare (type u32 slot))
        (if (>= slot (+progs-async-cap+))
            (return taken)
            (setq taken (+ taken 1)))))))

(defun present-replay-async-pending ()
  "Total async shader/PSO jobs currently queued or compiling."
  (progs-async-pending-count))

(defun present-replay-async-stats ()
  "Log summary counters for the backend-neutral async shader/PSO compile queue."
  (progs-async-stats))

(defun present-replay-async-reset ()
  "Clear all queued/compiling/completed async shader/PSO compile entries and counters."
  (progs-async-reset))
