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
  (let ((pw (float (max 1 (gfx-pass-right g)) 1.0)) (ph (float (max 1 (gfx-pass-bottom g)) 1.0))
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

;; the entries of a TARGET-MARKS: (PRESENT-TARGETS) stands for none
(defun present-replay-mark-of (m address)
  "the entry of M that holds the mark of the target at ADDRESS"
  (declare (type target-marks m) (type u64 address))
  (do-present-ht-probe (i (tmk-ht m) (present-target-hash-bucket address)
                        (present-target-ht-cap) (present-target-ht-mask) (present-targets))
    (when (= (aref (tmk-address m) i) address) (return-from present-replay-mark-of i)))
  (present-targets))

(defun present-replay-mark-place (m i address)
  "entry I of M is ADDRESS's from now on"
  (declare (type target-marks m) (type u32 i) (type u64 address))
  (setf (aref (tmk-address m) i) address)
  (present-ht-insert-slot (tmk-ht m) (present-target-hash-bucket address) i
                          (present-target-ht-cap) (present-target-ht-mask) (present-targets))
  nil)

(defun present-replay-mark-unplace (m i)
  "entry I of M is no address's"
  (declare (type target-marks m) (type u32 i))
  (present-ht-remove-slot (tmk-ht m) (present-target-hash-bucket (aref (tmk-address m) i)) i
                          (present-target-ht-cap) (present-target-ht-mask) (present-targets)
                          (e (present-target-hash-bucket (aref (tmk-address m) e))))
  nil)

(defun present-replay-mark-drop (m i)
  "entry I of M goes, and the last one takes its place"
  (declare (type target-marks m) (type u32 i))
  (let ((last (- (tmk-count m) 1)))
    (declare (type u32 last))
    (present-replay-mark-unplace m i)
    (when (< i last)
      (present-replay-mark-unplace m last)
      (setf (aref (tmk-hash m) i) (aref (tmk-hash m) last) (aref (tmk-pitch m) i) (aref (tmk-pitch m) last)
            (aref (tmk-row m) i) (aref (tmk-row m) last) (aref (tmk-rows m) i) (aref (tmk-rows m) last))
      (present-replay-mark-place m i (aref (tmk-address m) last)))
    (setf (tmk-count m) last))
  nil)

(defun present-replay-mark-new (p m address)
  "an entry of M for a mark of ADDRESS, which has none yet. More marks than targets: some are of targets that are gone,
   and those go first. So there is one for every target, and none is only what an address without a target gets"
  (declare (type present p) (type target-marks m) (type u64 address))
  (when (>= (tmk-count m) (pr-target-count p))
    (let ((i 0))
      (declare (type u32 i))
      (loop while (< i (tmk-count m))
            do (if (= (present-target-at p (aref (tmk-address m) i)) 0)
                   (present-replay-mark-drop m i)
                   (setq i (1+ i))))))
  (let ((i (tmk-count m)))
    (declare (type u32 i))
    (when (< i (present-targets))
      (setf (tmk-count m) (1+ i))
      (present-replay-mark-place m i address))
    i))

(defun present-replay-mark-target (p address pitch row-bytes rows)
  "the GPU wrote the target at ADDRESS (ROWS rows of ROW-BYTES bytes, PITCH apart, 0: packed), or, with
   ROWS 0, the target noted there went to memory: the target is what the memory should hold from now on"
  (declare (type present p) (type u64 address) (type u32 pitch row-bytes rows))
  (let* ((m (rp-mark (rh-ctx))) (i (present-replay-mark-of m address)))
    (declare (type u32 i))
    (when (or (= address 0) (and (= rows 0) (= i (present-targets))) (and (/= rows 0) (= row-bytes 0)))
      (return-from present-replay-mark-target nil))
    (when (= i (present-targets))
      (setq i (present-replay-mark-new p m address))
      (when (= i (present-targets)) (return-from present-replay-mark-target nil)))
    (unless (= rows 0)
      (setf (aref (tmk-pitch m) i) pitch (aref (tmk-row m) i) row-bytes (aref (tmk-rows m) i) rows))
    (setf (rp-marks (rh-ctx)) 1
          (aref (tmk-hash m) i)
          (present-replay-memory-mark (wrap 32 address) (aref (tmk-pitch m) i) (aref (tmk-row m) i)
                                     (aref (tmk-rows m) i))))
  nil)

(defun present-replay-mark-overwritten (m i)
  "something else wrote the memory of entry I's target"
  (declare (type target-marks m) (type u32 i))
  (present-replay-mark-drop m i)
  (setf (rp-overwritten (rh-ctx)) (+ (rp-overwritten (rh-ctx)) 1))
  nil)

(defun present-replay-forget-mark (address)
  "something else wrote the memory of the target at ADDRESS: the memory is read until the GPU writes the target again"
  (declare (type u64 address))
  (let* ((m (rp-mark (rh-ctx))) (i (if (= address 0) (present-targets) (present-replay-mark-of m address))))
    (declare (type u32 i))
    (unless (= i (present-targets)) (present-replay-mark-overwritten m i)))
  nil)

(defun present-replay-target-current-p (address)
  "1 while the target at ADDRESS is newer than the memory under it; 0 when something wrote the memory since the
   GPU wrote the target, or the GPU never did. Always 1 for a machine that notes no target"
  (declare (type u64 address))
  (when (= (rp-marks (rh-ctx)) 0) (return-from present-replay-target-current-p 1))
  (let* ((m (rp-mark (rh-ctx))) (i (if (= address 0) (present-targets) (present-replay-mark-of m address))))
    (declare (type u32 i))
    (cond ((= i (present-targets)) 0)
          ((= (aref (tmk-hash m) i)
              (present-replay-memory-mark (wrap 32 address) (aref (tmk-pitch m) i) (aref (tmk-row m) i)
                                         (aref (tmk-rows m) i)))
           1)
          (t (present-replay-mark-overwritten m i) 0))))

(defun present-replay-invalidate-rect (address stride row-bytes rows)
  "guest memory 2D rect (ADDRESS, STRIDE, ROW-BYTES, ROWS) was overwritten: drop any marked target whose rows meet it"
  (declare (type u64 address) (type u32 stride row-bytes rows))
  (when (or (= address 0) (= row-bytes 0) (= rows 0) (= (rp-marks (rh-ctx)) 0))
    (return-from present-replay-invalidate-rect 0))
  (let ((m (rp-mark (rh-ctx))) (dropped 0) (i 0))
    (declare (type u32 dropped i))
    (loop while (< i (tmk-count m))
          do (if (> (present-rows-overlap (aref (tmk-address m) i) (aref (tmk-pitch m) i) (aref (tmk-row m) i)
                                          (aref (tmk-rows m) i) address stride row-bytes rows)
                    0)
                 (progn (present-replay-mark-overwritten m i) (setq dropped (1+ dropped)))
                 (setq i (1+ i))))
    dropped))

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
  "render target slot + 1 at ADDRESS preferring matching WANT-W x WANT-H and WANT-DEPTH (1 a depth target, 0 a colour
   one, 2 either), breaking ties by recency; with WANT-BYTES, only a target whose texels have that many bytes"
  (declare (type present p) (type u64 address) (type u2 want-depth) (type u32 want-w want-h want-bytes))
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
                  (setq best (1+ i) best-score score best-use use)))))
          (setq b (logand (1+ b) (present-target-ht-mask))))))
    best))

(defun present-replay-texture-target (p g u want-depth)
  "slot + 1 of the target that texture unit U reads, 0 when it reads memory: the target at its address, while
   nothing wrote the memory since, if its texels are the texture's size (a block format's never are). WANT-DEPTH: the
   unit can read a depth target alone; one of colours reads what the memory was used for last, colour or depth"
  (declare (type present p) (type gfx g) (type u8 u) (type u1 want-depth))
  (let* ((address (gfx-ref g texture u address)) (bytes (present-replay-texel-bytes (gfx-ref g texture u format)))
         (slot (if (or (= (gfx-ref g texture u enable) 0) (= bytes 0))
                   0
                   (present-replay-target-at-for p address (if (= want-depth 1) 1 2) (gfx-ref g texture u width)
                                                (gfx-ref g texture u height) bytes))))
    (declare (type u64 address) (type u32 bytes slot))
    (when (and (= slot 0) (/= (gfx-ref g texture u enable) 0) (/= bytes 0) (/= address 0))
      (present-target-check-lost p address))
    (if (or (= slot 0) (= (present-replay-target-current-p address) 0)) 0 slot)))

(defun present-replay-depth-target-at-p (p g u want-depth)
  "T when texture unit U reads a depth target (PRESENT-REPLAY-TEXTURE-TARGET): what the shader is told and what the unit
   gets are one answer"
  (declare (type present p) (type gfx g) (type u8 u) (type u1 want-depth))
  (let ((slot (present-replay-texture-target p g u want-depth)))
    (declare (type u32 slot))
    (and (/= slot 0) (rh-depth-format-p (rh-surface-format (aref (pr-target-format p) (1- slot)))))))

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

(defun present-replay-recast-geom (old-w old-h old-hbpp old-pitch new-w new-h new-hbpp new-pitch need-align4 allow-packed)
  "Byte-reinterpretation rectangle from (OLD-W, OLD-H, OLD-HBPP, OLD-PITCH) into (NEW-W, NEW-H, NEW-HBPP, NEW-PITCH)
   -> (values copy-old-w copy-old-h copy-new-w copy-new-h), all 0 when layouts do not share a direct linear copy.
   NEED-ALIGN4 requires copied byte extents to be 4-byte multiples; ALLOW-PACKED enables Case 2 (both packed)."
  (declare (type u32 old-w old-h old-hbpp old-pitch new-w new-h new-hbpp new-pitch)
           (type boolean need-align4 allow-packed))
  (when (or (= old-w 0) (= old-h 0) (= old-hbpp 0) (= new-w 0) (= new-h 0) (= new-hbpp 0))
    (return-from present-replay-recast-geom (values 0 0 0 0)))
  (let* ((old-row64 (* (the u64 old-w) (the u64 old-hbpp)))
         (old-stride64 (max (the u64 old-pitch) old-row64))
         (new-row64 (* (the u64 new-w) (the u64 new-hbpp)))
         (new-stride64 (max (the u64 new-pitch) new-row64)))
    (declare (type u64 old-row64 old-stride64 new-row64 new-stride64))
    ;; Case 1: identical row stride (handles both linear and tiled same-stride format changes)
    (when (= old-stride64 new-stride64)
      (let* ((step (if need-align4
                       (lcm old-hbpp new-hbpp 4)
                       (lcm old-hbpp new-hbpp)))
             (min-row (min old-row64 new-row64))
             (row-bytes (- min-row (mod min-row (max 1 step)))))
        (declare (type u64 step min-row row-bytes))
        (when (> row-bytes 0)
          (let ((cow (wrap 32 (floor row-bytes old-hbpp)))
                (cnw (wrap 32 (floor row-bytes new-hbpp)))
                (ch (min old-h new-h)))
            (declare (type u32 cow cnw ch))
            (when (and (> cow 0) (> cnw 0) (> ch 0))
              (return-from present-replay-recast-geom (values cow ch cnw ch))))))
      (return-from present-replay-recast-geom (values 0 0 0 0)))
    ;; Case 2: both surfaces tightly packed in linear memory
    (when (and allow-packed (= old-stride64 old-row64) (= new-stride64 new-row64))
      (let ((old-total (* old-row64 (the u64 old-h)))
            (new-total (* new-row64 (the u64 new-h))))
        (declare (type u64 old-total new-total))
        (if (>= old-total new-total)
            (when (and (= (mod new-total old-row64) 0)
                       (or (not need-align4) (= (mod new-total 4) 0)))
              (let ((coh (wrap 32 (floor new-total old-row64))))
                (declare (type u32 coh))
                (when (and (> coh 0) (<= coh old-h))
                  (return-from present-replay-recast-geom (values old-w coh new-w new-h)))))
            (let* ((cnh64 (floor old-total new-row64))
                   (copy-bytes (* cnh64 new-row64)))
              (declare (type u64 cnh64 copy-bytes))
              (when (and (> cnh64 0) (<= cnh64 new-h)
                         (= (mod copy-bytes old-row64) 0)
                         (or (not need-align4) (= (mod copy-bytes 4) 0)))
                (let ((coh (wrap 32 (floor copy-bytes old-row64)))
                      (cnh (wrap 32 cnh64)))
                  (declare (type u32 coh cnh))
                  (when (and (> coh 0) (<= coh old-h))
                    (return-from present-replay-recast-geom (values old-w coh new-w cnh)))))))))
    (values 0 0 0 0)))

(defun present-replay-dirty-color-target (p address)
  "Find the most recently used live dirty colour render target at ADDRESS (wrap-safe stamp age)
   -> (values slot+1 best-age), or (values 0 #xFFFFFFFF) for none."
  (declare (type present p) (type u64 address))
  (let ((old-slot 0) (best-age #xFFFFFFFF) (stamp (pr-target-stamp p)))
    (declare (type u32 old-slot best-age stamp))
    (unless (= address 0)
      (do-present-ht-probe (i (pr-target-ht p) (present-target-hash-bucket address)
                            (present-target-ht-cap) (present-target-ht-mask) (present-targets)
                            :on-step (setf (pr-target-probe-steps p) (+ (pr-target-probe-steps p) 1)))
        (when (and (= (aref (pr-target-address p) i) address)
                   (/= (aref (pr-target-image p) i) 0)
                   (= (aref (pr-target-new p) i) 1)
                   (not (rh-depth-format-p (rh-surface-format (aref (pr-target-format p) i)))))
          (let ((age (wrap 32 (- stamp (aref (pr-target-use p) i)))))
            (declare (type u32 age))
            (when (or (= old-slot 0) (< age best-age))
              (setq old-slot (1+ i) best-age age))))))
    (values old-slot best-age)))

(defun present-replay-newer-overlap-p (p oi best-age address old-stride old-row coh new-stride new-row cnh)
  "T when any live dirty target K /= OI newer than BEST-AGE (wrap-safe) overlaps the source or destination region
   at ADDRESS, else NIL."
  (declare (type present p) (type u32 oi best-age old-stride old-row coh new-stride new-row cnh) (type u64 address))
  (let ((stamp (pr-target-stamp p)))
    (declare (type u32 stamp))
    (dotimes (k (pr-target-count p) nil)
      (when (and (/= k oi)
                 (/= (aref (pr-target-address p) k) 0)
                 (/= (aref (pr-target-image p) k) 0)
                 (= (aref (pr-target-new p) k) 1)
                 (< (wrap 32 (- stamp (aref (pr-target-use p) k))) best-age))
        (let* ((ka (aref (pr-target-address p) k))
               (kf (aref (pr-target-format p) k))
               (kb (rh-format-host-bytes kf :color))
               (krow (* (aref (pr-target-width p) k) (if (> kb 0) kb 4)))
               (kpitch (aref (pr-target-pitch p) k))
               (kh (aref (pr-target-height p) k)))
          (declare (type u64 ka) (type u32 kf kb krow kpitch kh))
          (when (or (/= (present-rows-overlap address new-stride new-row cnh ka kpitch krow kh) 0)
                    (/= (present-rows-overlap address old-stride old-row coh ka kpitch krow kh) 0))
            (return-from present-replay-newer-overlap-p t)))))))

(defun present-replay-target-recast (p address width height format pitch allow-packed)
  "When a dirty colour target of another shape/format is already resident at ADDRESS and the host supports
   GPU-to-GPU reinterpretation, create the replacement target (ADDRESS, WIDTH, HEIGHT, FORMAT) and initialize
   its overlapping bytes directly on the GPU without writing the old image back to guest memory
   -> (values image recast-w recast-h), or (values 0 0 0) when no GPU recast was performed (leaving any
   existing target untouched for the caller)."
  (declare (type present p) (type u64 address) (type u32 width height format pitch) (type boolean allow-packed))
  (when (or (= (rh-recast-capable-p) 0) (= address 0)
            (rh-depth-format-p (rh-surface-format format))
            (/= (present-target-find p address width height format) 0))
    (return-from present-replay-target-recast (values 0 0 0)))
  (multiple-value-bind (old-slot best-age) (present-replay-dirty-color-target p address)
    (declare (type u32 old-slot best-age))
    (when (= old-slot 0)
      (return-from present-replay-target-recast (values 0 0 0)))
    (let* ((oi (1- old-slot))
           (old-img (aref (pr-target-image p) oi))
           (old-w (aref (pr-target-width p) oi))
           (old-h (aref (pr-target-height p) oi))
           (old-fmt (aref (pr-target-format p) oi))
           (old-pitch (aref (pr-target-pitch p) oi))
           (old-off (aref (pr-target-offset p) oi))
           (old-hbpp (rh-format-host-bytes old-fmt :color))
           (old-xfm (rh-format-transform old-fmt :color))
           (new-hbpp (rh-format-host-bytes format :color))
           (new-xfm (rh-format-transform format :color)))
      (declare (type u32 oi old-img old-w old-h old-fmt old-pitch old-off old-hbpp old-xfm new-hbpp new-xfm))
      (when (or (= old-img 0) (= old-hbpp 0) (= new-hbpp 0) (= old-xfm 1) (= new-xfm 1))
        (return-from present-replay-target-recast (values 0 0 0)))
      (multiple-value-bind (cow coh cnw cnh)
          (present-replay-recast-geom old-w old-h old-hbpp old-pitch
                                      width height new-hbpp pitch
                                      (/= old-xfm new-xfm) allow-packed)
        (declare (type u32 cow coh cnw cnh))
        ;; Require 100% of old-img to be covered by the recast (cow == old-w and coh == old-h):
        ;; once the caller draws into the replacement target, PRESENT-TARGET-DRAWN clears pr-target-new
        ;; on every other shape at ADDRESS, so any uncopied tail of old-img must fall back to rsx-give-rect.
        (when (or (= cow 0) (= coh 0) (= cnw 0) (= cnh 0)
                  (< cow old-w) (< coh old-h)
                  (= (rh-recast-fits-p cow coh old-hbpp old-xfm new-xfm) 0))
          (return-from present-replay-target-recast (values 0 0 0)))
        ;; Decline recast if any newer dirty target k /= oi overlaps the recasted source or destination region
        ;; (e.g. a sub-surface drawn at address + offset after old-slot); rsx-give-rect will order both cleanly.
        (let ((new-row (* cnw new-hbpp))
              (new-stride (max pitch (* width new-hbpp)))
              (old-row (* cow old-hbpp))
              (old-stride (max old-pitch (* old-w old-hbpp))))
          (declare (type u32 new-row new-stride old-row old-stride))
          (when (present-replay-newer-overlap-p p oi best-age address old-stride old-row coh
                                                new-stride new-row cnh)
            (return-from present-replay-target-recast (values 0 0 0))))
        ;; Allocate the new target in its own slot while keeping old-img untouched in old-slot.
        (multiple-value-bind (image deferred-old) (rh-target-swap p address width height format old-img)
          (declare (type u32 image deferred-old))
          (when (= image 0)
            (unless (= deferred-old 0) (rh-image-free deferred-old))
            (return-from present-replay-target-recast (values 0 0 0)))
          (if (and (/= old-img image)
                   (= (rh-recast-image p old-img cow coh old-hbpp old-xfm
                                       image cnw cnh new-hbpp new-xfm) 1))
              (progn
                ;; 100% of old-img was copied into image; release any deferred replacement, drop old-img,
                ;; and propagate dirty state + pitch onto the replacement slot so every reader (rsx-sync-rect,
                ;; rsx-give-owed, cross-bpp texture recast) sees it even if the upcoming draw is skipped.
                (unless (= deferred-old 0)
                  (rh-image-free deferred-old))
                (when (and (/= old-img image) (/= deferred-old old-img))
                  (rh-target-drop-image p old-img))
                (let ((nslot (present-target-find-slot p address width height format)))
                  (declare (type s32 nslot))
                  (when (>= nslot 0)
                    (setf (aref (pr-target-new p) nslot) 1
                          (aref (pr-target-pitch p) nslot) pitch
                          (aref (pr-target-offset p) nslot) old-off)))
                (values image cnw cnh))
              (progn
                ;; Recast failed: drop the newly allocated image and keep old-img intact for fallback.
                (unless (= deferred-old 0) (rh-image-free deferred-old))
                (when (/= image old-img)
                  (rh-target-drop-image p image))
                (values 0 0 0))))))))

(defun present-replay-texture-recast (p g u allow-gpu)
  "When 2D linear texture unit U samples ADDRESS at a different texel size than a live dirty colour target
   resident there, reinterpret the target directly on GPU into a pair-cache texture image keyed by the
   target's draw stamp -> pair-cache slot + 1, or 0 to fall back (caller writes back before guest read)."
  (declare (type present p) (type gfx g) (type u8 u) (type boolean allow-gpu))
  (let* ((address (gfx-ref g texture u address))
         (tcode (gfx-ref g texture u format))
         (tw (gfx-ref g texture u width))
         (th (gfx-ref g texture u height))
         (tpitch (gfx-ref g texture u pitch)))
    (declare (type u64 address) (type u32 tcode tw th tpitch))
    (when (or (= (rh-recast-capable-p) 0) (not allow-gpu) (= address 0)
              (/= (gfx-ref g texture u enable) 1)
              (/= (gfx-ref g texture u levels) 1)
              (/= (gfx-ref g texture u border) 0)
              (/= (gfx-ref g texture u layout) (gfx-code texture-layout linear))
              (= (present-replay-texel-bytes tcode) 0))
      (return-from present-replay-texture-recast 0))
    (multiple-value-bind (old-slot best-age) (present-replay-dirty-color-target p address)
      (declare (type u32 old-slot best-age))
      (when (= old-slot 0)
        (return-from present-replay-texture-recast 0))
      (let* ((oi (1- old-slot))
             (old-img (aref (pr-target-image p) oi))
             (old-w (aref (pr-target-width p) oi))
             (old-h (aref (pr-target-height p) oi))
             (old-fmt (aref (pr-target-format p) oi))
             (old-pitch (aref (pr-target-pitch p) oi))
             (old-hbpp (rh-format-host-bytes old-fmt :color))
             (old-xfm (rh-format-transform old-fmt :color))
             (hf (rh-format-of tcode :texture))
             (new-hbpp (rh-format-host-bytes tcode :texture))
             (new-xfm (rh-format-transform tcode :texture)))
        (declare (type u32 oi old-img old-w old-h old-fmt old-pitch old-hbpp old-xfm hf new-hbpp new-xfm))
        (when (or (= old-img 0) (= hf 0) (rh-depth-format-p hf)
                  (= old-hbpp 0) (= new-hbpp 0) (= old-xfm 1) (= new-xfm 1))
          (return-from present-replay-texture-recast 0))
        (multiple-value-bind (cow coh cnw cnh)
            (present-replay-recast-geom old-w old-h old-hbpp old-pitch
                                        tw th new-hbpp tpitch
                                        (/= old-xfm new-xfm) t)
          (declare (type u32 cow coh cnw cnh))
          (when (or (= cow 0) (= coh 0) (/= cnw tw) (/= cnh th)
                    (= (rh-recast-fits-p cow coh old-hbpp old-xfm new-xfm) 0))
            (return-from present-replay-texture-recast 0))
          (let ((new-row (* cnw new-hbpp))
                (new-stride (max tpitch (* tw new-hbpp)))
                (old-row (* cow old-hbpp))
                (old-stride (max old-pitch (* old-w old-hbpp))))
            (declare (type u32 new-row new-stride old-row old-stride))
            (when (present-replay-newer-overlap-p p oi best-age address old-stride old-row coh
                                                  new-stride new-row cnh)
              (return-from present-replay-texture-recast 0)))
          (when (= (present-replay-target-current-p address) 0)
            (return-from present-replay-texture-recast 0))
          (let ((pc (rp-pc (rh-ctx)))
                (ok t))
            (declare (type boolean ok))
            (let ((entry
                    (pair-texture-ensure
                        (pc p address
                         (present-mix (present-replay-texture-key g u) (logior (ash hf 32) #x524543))
                         (+ (pr-frames p) 1) image slot
                         :check-once nil :return-slot t :format hf :w tw :h th :layers 1 :levels 1
                         :flags (if (= (rh-srgb-format hf) 0) 0 4)
                         :hash-form (present-mix (present-mix (logior (aref (pr-target-use p) oi) (ash old-img 32))
                                                              (rh-image-gen old-img))
                                                 (logior old-fmt (ash old-pitch 32)))
                         :on-upload-hit
                         (if (= (rh-recast-image p old-img cow coh old-hbpp old-xfm
                                                 image tw th new-hbpp new-xfm) 1)
                             (setf (rp-tex-recasts (rh-ctx)) (wrap 32 (+ (rp-tex-recasts (rh-ctx)) 1)))
                             (progn (present-replay-texture-again pc slot) (setq ok nil)))
                         :on-upload-new
                         (if (= (rh-recast-image p old-img cow coh old-hbpp old-xfm
                                                 image tw th new-hbpp new-xfm) 1)
                             (setf (rp-tex-recasts (rh-ctx)) (wrap 32 (+ (rp-tex-recasts (rh-ctx)) 1)))
                             (progn (present-replay-texture-again pc slot) (setq ok nil)))))))
              (declare (type u32 entry))
              (if ok entry 0))))))))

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

(defun present-replay-swizzle (g u out)
  "what output OUT (0 R to 3 A) of texture unit U gets"
  (declare (type gfx g) (type u8 u) (type u32 out))
  (case out
    (0 (gfx-ref g texture u swizzle-r)) (1 (gfx-ref g texture u swizzle-g))
    (2 (gfx-ref g texture u swizzle-b)) (otherwise (gfx-ref g texture u swizzle-a))))

(defun present-replay-srgb-by-view (g u)
  "the outputs of texture unit U (bits R G B A) whose gamma a view of the texture decodes itself, 0: none, the shader
   has to. The unit's mask counts outputs, and an sRGB view decodes the texel's own R, G and B, before the swizzle: it
   serves when no output of a texel's colour is to stay as it is, and no texel's alpha is to be decoded as a colour"
  (declare (type gfx g) (type u8 u))
  (let* ((code (gfx-ref g texture u format)) (srgb (gfx-ref g texture u srgb))
         (hf0 (rh-format-of code :texture)) (hf (if (/= hf0 0) hf0 (rh-decode-format code)))
         (colour 0) (alpha 0))
    (declare (type u32 code hf0 hf) (type u4 srgb colour alpha))
    (dotimes (o 4)
      (let ((s (present-replay-swizzle g u o)))
        (declare (type u32 s))
        (when (>= s (gfx-code component-swizzle r))
          (let ((c (rh-texture-channel code (- s (gfx-code component-swizzle r)))))
            (declare (type u32 c))
            (cond ((= c (gfx-code component-swizzle a)) (setq alpha (logior alpha (ash 1 o))))
                  ((>= c (gfx-code component-swizzle r)) (setq colour (logior colour (ash 1 o)))))))))
    (if (and (= (logand srgb 7) 7) (/= (rh-srgb-format hf) 0) (= (logand alpha 7) 0)
             (= (logand colour (lognot srgb)) 0))
        (logior 7 (logand colour 8))
        0)))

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
    (let ((v (pair-view-of (rp-pc (rh-ctx)) p (aref (rp-dummy (rh-ctx)) k) format (rh-view-type k)
                           #x06050403 (rh-aspect (if depth 1 0) 0) 1 layers)))
      (declare (type u64 v))
      (if (and (= v 0) (gfx-texture-cube-array-p k))
          ;; Devices without imageCubeArray cannot create CUBE_ARRAY views: fall back to a 6-layer CUBE view.
          (pair-view-of (rp-pc (rh-ctx)) p (aref (rp-dummy (rh-ctx)) k) format
                        (rh-view-type (if depth (gfx-code texture-kind cube-shadow) (gfx-code texture-kind cube)))
                        #x06050403 (rh-aspect (if depth 1 0) 0) 1 6)
          v))))

(defmacro present-replay-swizzle-word ((code g u rtt ch-var) rtt-channel-form)
  "4-byte packed component mapping for unit U (through RTT-CHANNEL-FORM when RTT=1, else rh-texture-channel)."
  (let ((cv (gensym "CODE")) (gv (gensym "G")) (uv (gensym "U")) (rv (gensym "RTT"))
        (w (gensym "W")) (o (gensym "O")) (s (gensym "S")) (v (gensym "V")))
    `(let ((,cv ,code) (,gv ,g) (,uv ,u) (,rv ,rtt) (,w 0))
       (declare (type u32 ,cv ,w) (type gfx ,gv) (type u8 ,uv) (type u1 ,rv))
       (dotimes (,o 4 ,w)
         (let* ((,s (present-replay-swizzle ,gv ,uv ,o))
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
      &key level-blocks-fn level-extent-fn level-offset-fn texel-offset-fn format-bytes-fn place-fn run-fn as))
  "Upload one face/level of unit U into IMAGE (with optional GPU TEXDEC when KIND /= 0) -> 0 ok, 1 full. AS, not 0: the
   texels are of this format, which has as many bytes as the unit's (KIND 0).
   A machine whose memory is not where its GPU counts it says so with (PLACE-FN ea), where the byte that the GPU calls
   EA lies, and (RUN-FN ea n), how many of the N bytes from there on lie together."
  (let ((pv (gensym "P")) (gv (gensym "G")) (uv (gensym "U")) (usv (gensym "USE")) (kv (gensym "KIND"))
        (imv (gensym "IMG")) (fv (gensym "FACE")) (lv (gensym "LVL")) (bv (gensym "BASE"))
        (code (gensym "CODE")) (layout (gensym "LAY")) (w (gensym "W")) (h (gensym "H")) (d (gensym "D"))
        (pitch (gensym "PITCH")) (border (gensym "BDR")) (wb (gensym "WB")) (hb (gensym "HB"))
        (ew (gensym "EW")) (eh (gensym "EH")) (dl (gensym "DL")) (gb (gensym "GB")) (hb2 (gensym "HBY"))
        (obpp (gensym "OBPP")) (oslice (gensym "OSLICE")) (hdr (gensym "HDR")) (start (gensym "ST")) (at (gensym "AT"))
        (z (gensym "Z")) (y (gensym "Y")) (x (gensym "X")) (row (gensym "ROW")) (src (gensym "SRC")) (dst (gensym "DST"))
        (n (gensym "N")) (tv (gensym "TV")) (asv (gensym "AS")))
    `(block replay-ulvl
       (let* ((,pv ,p) (,gv ,g) (,uv ,u) (,usv ,use) (,kv ,kind) (,imv ,image) (,fv ,face) (,lv ,level) (,bv ,base)
              (,code (gfx-ref ,gv texture ,uv format)) (,layout (gfx-ref ,gv texture ,uv layout))
              (,asv ,(or as 0)) (,tv (if (= ,asv 0) ,code ,asv))
              (,w (gfx-ref ,gv texture ,uv width)) (,h (gfx-ref ,gv texture ,uv height)) (,d (gfx-ref ,gv texture ,uv depth))
              (,pitch (gfx-ref ,gv texture ,uv pitch)) (,border (gfx-ref ,gv texture ,uv border))
              (,wb (,level-blocks-fn ,code ,w ,lv)) (,hb (,level-blocks-fn ,code ,h ,lv))
              (,ew (,level-extent-fn ,w ,lv)) (,eh (,level-extent-fn ,h ,lv)) (,dl (,level-extent-fn ,d ,lv))
              (,gb (,format-bytes-fn ,code))
              (,hb2 (if (/= ,kv 0) ,gb (present-replay-host-block-bytes ,tv ,usv)))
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
                                            (present-replay-convert-be ,usv ,tv (,place-fn ,src) ,dst ,n ,gb ,hb2))
                                        (setq ,x (+ ,x ,n) ,src (wrap 32 (+ ,src (* ,n ,gb)))))))
                          `(if (/= ,kv 0) (rh-put-guest ,row ,src (* ,wb ,gb) 0)
                               (present-replay-convert-be ,usv ,tv ,src ,row ,wb ,gb ,hb2))))
                   (dotimes (,x ,wb)
                     (let ((,src ,(let ((ea `(wrap 32 (+ ,start
                                                         (,texel-offset-fn ,code ,layout ,w ,h ,d ,pitch ,border ,lv
                                                                           ,x ,y ,z)))))
                                    (if place-fn `(,place-fn ,ea) ea)))
                           (,dst (+ ,row (* ,x ,hb2))))
                       (if (/= ,kv 0) (rh-put-guest ,dst ,src ,gb 0)
                           (present-replay-convert-be ,usv ,tv ,src ,dst 1 ,gb ,hb2))))))))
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
      format-bytes-fn place-fn run-fn as))
  "Upload every face and mip level of unit U into IMAGE and transition to sampled -> 0 ok, 1 full. AS: see the level's."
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
                           :format-bytes-fn ,format-bytes-fn :place-fn ,place-fn :run-fn ,run-fn :as ,as))
                        0)
               (rh-image-use ,imv 1)
               (return-from replay-utex 1))))
         (present-replay-tex-finish-upload ,imv)
         0))))

(defun present-replay-texture-again (pc slot)
  "the texture in SLOT has not got all its texels: the next draw that reads it uploads it. PRESENT-FRAME gives each draw
   a frame with room, so only one that uploads more than that finds none. TEX-CHECKED stays the frame: an image that
   this frame used is not given away"
  (declare (type pair-cache pc) (type u32 slot))
  (setf (aref (pc-tex-hash pc) slot) 0
        (aref (pc-tex-looked pc) slot) (wrap 32 (- (pc-tex-look pc) 1))
        (pc-tex-full pc) (+ (pc-tex-full pc) 1))
  nil)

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
                                    (present-replay-texture-again ,pc ,sl)))
            :on-upload-new (progn (present-end-pass ,pv)
                                  (unless (= (,upload-fn ,pv ,gv ,uv ,usv (aref (pc-tex-image ,pc) ,sl)) 0)
                                    (present-replay-texture-again ,pc ,sl))))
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

;;; ---- a texture whose faces or levels were drawn ----
;;; Each face of a console's cube, and each level of a texture, is a target of its own when it is drawn: a 2D image.
;;; A view with levels, or a cube's, needs them in one image (VUID-vkCmdDraw-viewType-07752: with a 2D view a cube's
;;; shader reads past the image's end), so they are copied into one, on the GPU, again when one of them was drawn
;;; since. A level that was not drawn is the memory's: a title may write level 0 with its processors and have the GPU
;;; draw the smaller ones from it.

(defun present-replay-cube-target (p address width height bytes format depth)
  "slot + 1 of the colour target, or with DEPTH 1 the depth target, at ADDRESS that is WIDTH x HEIGHT, has texels of
   BYTES bytes and is newer than the memory there, 0 for none; with a FORMAT, only a target of that format"
  (declare (type present p) (type u64 address) (type u32 width height bytes format) (type u1 depth))
  (let* ((slot (present-replay-target-at-for p address (if (= depth 1) 1 2) width height bytes)) (i (- (max slot 1) 1))
         (code (aref (pr-target-format p) i)))
    (declare (type u32 slot i code))
    (if (or (= slot 0) (/= (aref (pr-target-width p) i) width) (/= (aref (pr-target-height p) i) height)
            (and (/= format 0) (/= code format)) (/= depth (if (rh-depth-format-p (rh-surface-format code)) 1 0))
            (= (present-replay-target-current-p address) 0))
        0
        slot)))

(defun present-replay-levels-place (g u)
  (declare (type gfx g) (type u8 u))
  (logior (gfx-ref g texture u address) (ash (gfx-ref g texture u width) 32) (ash (gfx-ref g texture u height) 48)))

(defun present-replay-levels-shape (g u)
  (declare (type gfx g) (type u8 u))
  (logior (gfx-ref g texture u format) (ash (gfx-ref g texture u levels) 20) (ash (gfx-ref g texture u kind) 26)
          (ash (gfx-ref g texture u layout) 32) (ash (gfx-ref g texture u border) 38)
          (ash (gfx-ref g texture u pitch) 40)))

(defun present-replay-levels-entry (place)
  (declare (type u64 place))
  (ldb (byte 10 0) (logxor (ash place -7) (ash place -17) (ash place -33))))

(defun present-replay-levels-known-p (g u)
  "1 when unit U's texture is known to have no target under any of its levels and faces but the first: it was asked
   (PRESENT-REPLAY-DRAWN-LEVELS), and no target was made or put out since"
  (declare (type gfx g) (type u8 u))
  (let* ((c (rh-ctx)) (place (present-replay-levels-place g u)) (i (present-replay-levels-entry place)))
    (declare (type u64 place) (type u32 i))
    (if (and (= (aref (rp-levels-epoch c) i) (ptm-epoch *present-tmemo*)) (= (aref (rp-levels-place c) i) place)
             (= (aref (rp-levels-shape c) i) (present-replay-levels-shape g u)))
        1
        0)))

(defun present-replay-drawn-levels (p g u face-bytes depth)
  "how unit U's texture is made of targets: 0, it is not; N below 256, its first N levels, every face of them drawn and
   nothing behind them; 256 + its levels, some faces and levels drawn, the others the memory's. CTX's CUBE-SLOT gets the
   target of each face of each level, 0 for none; LEVEL-AT says where each level starts in a face, and FACE-BYTES how
   far it is from one face to the next. DEPTH 1: it is a depth texture"
  (declare (type present p) (type gfx g) (type u8 u) (type u32 face-bytes) (type u1 depth))
  (let* ((c (rh-ctx)) (address (gfx-ref g texture u address))
         (faces (if (gfx-texture-cube-p (gfx-ref g texture u kind)) 6 1))
         (levels (min 14 (gfx-ref g texture u levels))) (w (gfx-ref g texture u width)) (h (gfx-ref g texture u height))
         (bytes (present-replay-texel-bytes (gfx-ref g texture u format)))
         (format 0) (drawn 0) (whole 0) (near 0))
    (declare (type u64 address) (type u32 faces levels w h bytes format drawn whole near))
    (unless (= bytes 0)
      (dotimes (l levels)
        (let ((here 0) (lw (max 1 (ash w (- l)))) (lh (max 1 (ash h (- l)))))
          (declare (type u32 here lw lh))
          (dotimes (f faces)
            (let* ((at (+ address (aref (rp-level-at c) l) (* f face-bytes)))
                   (any (present-replay-target-at-for p at 2 lw lh bytes))
                   (slot (if (= any 0) 0 (present-replay-cube-target p at lw lh bytes format depth))))
              (declare (type u64 at) (type u32 any slot))
              (when (and (/= any 0) (or (= faces 6) (> l 0))) (setq near 1))
              (setf (aref (rp-cube-slot c) (+ (* 6 l) f)) slot)
              (unless (= slot 0)
                (setq format (aref (pr-target-format p) (1- slot)) here (1+ here) drawn (1+ drawn)))))
          (when (and (= here faces) (= whole l)) (setq whole (1+ l))))))
    (setf (rp-level-code c) format)
    (when (= near 0)
      (let* ((place (present-replay-levels-place g u)) (i (present-replay-levels-entry place)))
        (declare (type u64 place) (type u32 i))
        (setf (aref (rp-levels-place c) i) place (aref (rp-levels-shape c) i) (present-replay-levels-shape g u)
              (aref (rp-levels-epoch c) i) (ptm-epoch *present-tmemo*))))
    (cond ((or (= drawn 0) (and (= faces 1) (= drawn 1) (= whole 1))) 0) ; level 0 alone is a target as it is
          ((= drawn (* faces whole)) whole)
          ;; the memory's levels are read as a depth texture's, into an image of the targets' format
          ((and (= depth 1) (/= (rh-surface-format format) (rh-format-of (gfx-ref g texture u format) :shadow))) 0)
          (t (+ 256 levels)))))

(defmacro present-replay-unit-levels ((p g u depth) face-bytes-form level-offset-fn)
  "PRESENT-REPLAY-DRAWN-LEVELS of unit U, a flat or cube texture, 0 at once when it is known to have none"
  (let ((pv (gensym "P")) (gv (gensym "G")) (uv (gensym "U")) (l (gensym "L")))
    `(let ((,pv ,p) (,gv ,g) (,uv ,u))
       (cond ((and (not (gfx-texture-cube-p (gfx-ref ,gv texture ,uv kind))) (<= (gfx-ref ,gv texture ,uv levels) 1)) 0)
             ((= (present-replay-levels-known-p ,gv ,uv) 1) 0)
             (t (dotimes (,l (min 14 (gfx-ref ,gv texture ,uv levels)))
                  (setf (aref (rp-level-at (rh-ctx)) ,l)
                        (,level-offset-fn (gfx-ref ,gv texture ,uv format) (gfx-ref ,gv texture ,uv layout)
                                          (gfx-ref ,gv texture ,uv width) (gfx-ref ,gv texture ,uv height)
                                          (gfx-ref ,gv texture ,uv depth) (gfx-ref ,gv texture ,uv pitch)
                                          (gfx-ref ,gv texture ,uv border) ,l)))
                (present-replay-drawn-levels ,pv ,gv ,uv ,face-bytes-form ,depth))))))

(defun present-replay-cube-stamp (p levels faces)
  "changes when one of the targets of CTX's CUBE-SLOT was drawn since: a pass gives its targets a new use, and a copy
   (PRESENT-REPLAY-CUBE-FILL) ends the open pass, so what is drawn after it is in another pass"
  (declare (type present p) (type u32 levels faces))
  (let ((h #xCBF29CE484222325))
    (declare (type u64 h))
    (dotimes (l levels h)
      (dotimes (f faces)
        (let ((slot (aref (rp-cube-slot (rh-ctx)) (+ (* 6 l) f))))
          (declare (type u32 slot))
          (if (= slot 0)
              (setq h (present-mix h 1))
              (let ((image (aref (pr-target-image p) (1- slot))))
                (declare (type u32 image))
                (setq h (present-mix (present-mix h (logior (aref (pr-target-use p) (1- slot)) (ash image 32)))
                                     (rh-image-gen image))))))))))

(defun present-replay-cube-fill (p image levels faces width height)
  "the targets in CTX's CUBE-SLOT copied into IMAGE's FACES and LEVELS -> 1, 0 when one could not be. Each target is
   left as a texture's image is: another unit of this draw may read it as the 2D texture it is too"
  (declare (type present p) (type u32 image levels faces width height))
  (let ((ok 1))
    (declare (type u1 ok))
    (setf (rp-cube-copies (rh-ctx)) (wrap 32 (+ (rp-cube-copies (rh-ctx)) 1)))
    (present-end-pass p)
    (dotimes (l levels)
      (dotimes (f faces)
        (let ((slot (aref (rp-cube-slot (rh-ctx)) (+ (* 6 l) f))))
          (declare (type u32 slot))
          (unless (= slot 0)
            (let ((src (aref (pr-target-image p) (1- slot))))
              (declare (type u32 src))
              (when (= (rh-image-copy src image l f (max 1 (ash width (- l))) (max 1 (ash height (- l)))) 0)
                (setq ok 0))
              (rh-image-use src 1)
              (setf (aref (pr-sampled p) src) 1))))))
    (rh-image-use image 1)
    ok))

(defmacro present-replay-levels-image ((p g u made) ensure-tex-form levels-upload)
  "slot + 1 in the pair cache of the image of unit U's texture that is MADE of targets (PRESENT-REPLAY-DRAWN-LEVELS), 0
   when it cannot be. The levels that are the memory's are read as texels of the targets' format: LEVELS-UPLOAD is
   ((image code) form), again when ENSURE-TEX-FORM, the texture as the memory alone has it, finds other bytes"
  (let* ((pv (gensym "P")) (gv (gensym "G")) (uv (gensym "U")) (mv (gensym "MADE")) (hf (gensym "HF"))
         (levels (gensym "LEVELS")) (faces (gensym "FACES")) (mixed (gensym "MIXED")) (entry (gensym "ENT"))
         (bytes (gensym "BYTES")) (pc (gensym "PC")) (w (gensym "W")) (h (gensym "H")) (slot (gensym "SLOT"))
         (full (gensym "FULL")) (image (first (first levels-upload))) (code (second (first levels-upload)))
         (fill `(let ((,full 0))
                  (declare (type u32 ,full))
                  (present-end-pass ,pv)
                  (unless (= ,mixed 0) (setq ,full ,(second levels-upload)))
                  (when (or (/= ,full 0) (= (present-replay-cube-fill ,pv ,image ,levels ,faces ,w ,h) 0))
                    (present-replay-texture-again ,pc ,slot)))))
    `(let* ((,pv ,p) (,gv ,g) (,uv ,u) (,mv ,made) (,pc (rp-pc (rh-ctx))) (,code (rp-level-code (rh-ctx)))
            (,hf (rh-surface-format ,code)) (,mixed (ash ,mv -8)) (,levels (ldb (byte 8 0) ,mv))
            (,faces (if (gfx-texture-cube-p (gfx-ref ,gv texture ,uv kind)) 6 1))
            (,w (gfx-ref ,gv texture ,uv width)) (,h (gfx-ref ,gv texture ,uv height))
            (,entry (if (= ,mixed 0) 0 ,ensure-tex-form))
            (,bytes (if (= ,entry 0) 0 (aref (pc-tex-hash ,pc) (- ,entry 1)))))
       (declare (type u32 ,mv ,code ,hf ,mixed ,levels ,faces ,w ,h ,entry) (type u64 ,bytes))
       (pair-texture-ensure
           (,pc ,pv (gfx-ref ,gv texture ,uv address)
            (present-mix (present-replay-texture-key ,gv ,uv) (logior (ash ,hf 32) (ash ,mv 8) 6))
            (+ (pr-frames ,pv) 1) ,image ,slot
            :check-once nil :return-slot t :format ,hf :w ,w :h ,h :layers ,faces :levels ,levels
            ;; a cube, and either with views of other formats, but a depth's has none
            :flags (logior (if (= ,faces 6) 1 0) (if (rh-depth-format-p ,hf) 0 4))
            :hash-form (present-mix (present-replay-cube-stamp ,pv ,levels ,faces) ,bytes)
            :on-upload-hit ,fill :on-upload-new ,fill)))))

(defmacro present-replay-prepare-gfx-unit
    ((p g u ch-var &key depth-fmt-form rtt-channel-form ensure-tex-form face-bytes-form level-offset-fn
                      levels-upload (allow-tex-recast t) sync-dirty-rt))
  "Prepare unit U's view, sampler (normalised), and layout into the pair-cache (dummy, RTT with self-read, an image of
   what was drawn of its faces and levels, a cross-bpp GPU recast of a live dirty target, or cached texture)."
  (let ((pv (gensym "P")) (gv (gensym "G")) (uv (gensym "U")) (pc (gensym "PC"))
        (kind (gensym "KIND")) (shadow (gensym "SHD")) (tcode (gensym "TC")) (wd (gensym "WD")) (tgt (gensym "TGT"))
        (img (gensym "IMG")) (hf (gensym "HF")) (depth (gensym "DEP")) (byv (gensym "BYV"))
        (vv0 (gensym "VV0")) (vv (gensym "VV")) (self (gensym "SELF")) (entry (gensym "ENT")) (cube (gensym "CUBE"))
        (flat (gensym "FLAT")) (cent (gensym "CENT")) (rent (gensym "RENT")) (ds (gensym "DS")) (da (gensym "DA")))
    `(let* ((,pv ,p) (,gv ,g) (,uv ,u) (,pc (rp-pc (rh-ctx)))
            (,kind (gfx-ref ,gv texture ,uv kind)) (,shadow (present-replay-texture-shadow-p ,gv ,uv))
            (,tcode (gfx-ref ,gv texture ,uv format))
            (,wd (if (or ,shadow ,depth-fmt-form) 1 0))
            ;; a target is one 2D image: what a cube's or a volume's shader reads is never it
            (,flat (= (rh-view-type ,kind) (rh-view-2d)))
            (,cube (if (and (= (gfx-ref ,gv texture ,uv enable) 1) (or ,flat (gfx-texture-cube-p ,kind)))
                       (present-replay-unit-levels (,pv ,gv ,uv ,wd) ,face-bytes-form ,level-offset-fn)
                       0))
            (,tgt (if (and ,flat (= ,cube 0)) (present-replay-texture-target ,pv ,gv ,uv ,wd) 0))
            (,cent (if (= ,cube 0)
                       0
                       (present-replay-levels-image (,pv ,gv ,uv ,cube) ,ensure-tex-form ,levels-upload)))
            (,rent (if (and (= (gfx-ref ,gv texture ,uv enable) 1) ,flat (= ,tgt 0) (= ,cent 0) (= ,wd 0))
                       (present-replay-texture-recast ,pv ,gv ,uv ,allow-tex-recast)
                       0)))
       (cond ((or (= (gfx-ref ,gv texture ,uv enable) 0) (= ,kind (gfx-code texture-kind none)))
              (setf (aref (pc-views ,pc) ,uv) (present-replay-dummy ,pv ,kind)
                    (aref (pc-layouts ,pc) ,uv) (rh-layout :sampled)))
             ((/= ,tgt 0)
              (let* ((,img (aref (pr-target-image ,pv) (- ,tgt 1)))
                     (,hf (rh-surface-format (aref (pr-target-format ,pv) (- ,tgt 1))))
                     (,depth (rh-depth-format-p ,hf))
                     (,byv (if (or ,depth ,shadow) 0 (present-replay-srgb-by-view ,gv ,uv)))
                     (,vv0 (if ,depth ,hf (rh-rtt-view-format ,hf ,tcode)))
                     (,vv (if (and (/= ,byv 0) (/= (rh-srgb-format ,vv0) 0)) (rh-srgb-format ,vv0) ,vv0))
                     (,self (and (not ,depth) (= (gfx-ref ,gv texture ,uv address) (gfx-ref ,gv attachment 0 address)))))
                (setq ,img (rh-sampled-image ,pv ,gv ,img ,self))
                (let ((,vv0 (pair-view-of ,pc ,pv ,img ,vv (rh-view-2d)
                                          (if ,depth #x03030303 (present-replay-swizzle-word (,tcode ,gv ,uv 1 ,ch-var) ,rtt-channel-form))
                                          (rh-aspect (if ,depth 1 0) 0) 1 1)))
                  (declare (type u64 ,vv0))
                  (if (= ,vv0 0)
                      (setf (aref (pc-views ,pc) ,uv) (present-replay-dummy ,pv ,kind)
                            (aref (pc-layouts ,pc) ,uv) (rh-layout :sampled))
                      (setf (pc-tex-rtt ,pc) (+ (pc-tex-rtt ,pc) 1)
                            (aref (pc-views ,pc) ,uv) ,vv0
                            (aref (pc-layouts ,pc) ,uv) (cond (,self (rh-layout :self))
                                                              (,depth (rh-layout :depth))
                                                              (t (rh-layout :sampled))))))))
             ((/= ,cent 0)
              (let* ((,hf (aref (pc-tex-format ,pc) (- ,cent 1)))
                     (,depth (rh-depth-format-p ,hf))
                     (,byv (if ,depth 0 (present-replay-srgb-by-view ,gv ,uv)))
                     (,vv0 (if ,depth ,hf (rh-rtt-view-format ,hf ,tcode)))
                     (,vv (if (and (/= ,byv 0) (/= (rh-srgb-format ,vv0) 0)) (rh-srgb-format ,vv0) ,vv0)))
                (let ((,vv0 (pair-view-of ,pc ,pv (aref (pc-tex-image ,pc) (- ,cent 1)) ,vv
                                          (if ,flat (rh-view-2d) (rh-view-cube))
                                          (if ,depth #x03030303 (present-replay-swizzle-word (,tcode ,gv ,uv 1 ,ch-var) ,rtt-channel-form))
                                          (rh-aspect (if ,depth 1 0) 0) (ldb (byte 8 0) ,cube) (if ,flat 1 6))))
                  (declare (type u64 ,vv0))
                  (if (= ,vv0 0)
                      (setf (aref (pc-views ,pc) ,uv) (present-replay-dummy ,pv ,kind)
                            (aref (pc-layouts ,pc) ,uv) (rh-layout :sampled))
                      (setf (pc-tex-rtt ,pc) (+ (pc-tex-rtt ,pc) 1)
                            (aref (pc-views ,pc) ,uv) ,vv0
                            (aref (pc-layouts ,pc) ,uv) (rh-layout :sampled))))))
             ((/= ,rent 0)
              (let* ((,hf (aref (pc-tex-format ,pc) (- ,rent 1)))
                     (,byv (present-replay-srgb-by-view ,gv ,uv))
                     (,vv (pair-view-of ,pc ,pv (aref (pc-tex-image ,pc) (- ,rent 1))
                                        (if (and (/= ,byv 0) (/= (rh-srgb-format ,hf) 0)) (rh-srgb-format ,hf) ,hf)
                                        (rh-view-2d)
                                        (present-replay-swizzle-word (,tcode ,gv ,uv 0 ,ch-var) ,rtt-channel-form)
                                        (rh-aspect 0 0) 1 1)))
                (declare (type u64 ,vv))
                (if (= ,vv 0)
                    (setf (aref (pc-views ,pc) ,uv) (present-replay-dummy ,pv ,kind)
                          (aref (pc-layouts ,pc) ,uv) (rh-layout :sampled))
                    (setf (pc-tex-rtt ,pc) (+ (pc-tex-rtt ,pc) 1)
                          (aref (pc-views ,pc) ,uv) ,vv
                          (aref (pc-layouts ,pc) ,uv) (rh-layout :sampled)))))
             (t
              ,@(when sync-dirty-rt
                  (let ((svar (first (first sync-dirty-rt)))
                        (sbody (second sync-dirty-rt)))
                    `((multiple-value-bind (,ds ,da)
                          (present-replay-dirty-color-target ,pv (gfx-ref ,gv texture ,uv address))
                        (declare (type u32 ,ds ,da) (ignore ,da))
                        (unless (= ,ds 0)
                          (let ((,svar ,ds))
                            (declare (type u32 ,svar))
                            (unless (= ,sbody 0)
                              (pair-textures-stale ,pc))))))))
              (let ((,entry ,ensure-tex-form))
                (if (= ,entry 0)
                    (setf (aref (pc-views ,pc) ,uv) (present-replay-dummy ,pv ,kind)
                          (aref (pc-layouts ,pc) ,uv) (rh-layout :sampled))
                    (let* ((,hf (aref (pc-tex-format ,pc) (- ,entry 1)))
                           (,byv (if ,shadow 0 (present-replay-srgb-by-view ,gv ,uv)))
                           (,vv (pair-view-of ,pc ,pv (aref (pc-tex-image ,pc) (- ,entry 1))
                                              (if (= ,byv 0) ,hf (rh-srgb-format ,hf)) (rh-view-type ,kind)
                                              (if ,shadow #x03030303 (present-replay-swizzle-word (,tcode ,gv ,uv 0 ,ch-var) ,rtt-channel-form))
                                              (rh-aspect (if (rh-depth-format-p ,hf) 1 0) 0)
                                              (gfx-ref ,gv texture ,uv levels) (present-replay-texture-faces ,gv ,uv))))
                      (declare (type u64 ,vv))
                      (setf (aref (pc-views ,pc) ,uv) (if (= ,vv 0) (present-replay-dummy ,pv ,kind) ,vv)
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
(defun present-replay-tex-recasts () (rp-tex-recasts (rh-ctx)))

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

(defun present-replay-target (p address width height format)
  "Find or allocate a render target image at guest ADDRESS of WIDTH x HEIGHT and guest FORMAT -> image id or 0."
  (declare (type present p) (type u64 address) (type u32 width height format))
  (multiple-value-bind (img evicted) (rh-target-swap p address width height format 0)
    (declare (type u32 img evicted) (ignore evicted))
    img))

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
            (setq taken (1+ taken)))))))

(defun present-replay-async-pending ()
  "Total async shader/PSO jobs currently queued or compiling."
  (progs-async-pending-count))

(defun present-replay-async-stats ()
  "Log summary counters for the backend-neutral async shader/PSO compile queue."
  (progs-async-stats))

(defun present-replay-async-reset ()
  "Clear all queued/compiling/completed async shader/PSO compile entries and counters."
  (progs-async-reset))
