;;;; cls3d.lisp - the 3D class of the host's card: its method tables, the pushbuffer words from them, a clear.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The methods come by name from the tables of src/dev/gpu/nvgpu/gen ([OPENGPUDOC]), read as host classes
;;;; (hostcls.cmake there). Two tables serve the five classes of the SM table: MAXWELL_B's for Pascal and AMPERE_B's
;;;; for Turing, Ampere and Ada. What this file sends was held against the header of each card's own class
;;;; (classes/3d/clc097.h, clc197.h, clc597.h, clc797.h, clc997.h): the methods, fields and values are the same in all
;;;; five. NVRM-3D-METHOD and NVRM-3D-WORD look a name up in each table and stop the build when the tables
;;;; differ, so one pushbuffer serves every card. A method that differs needs a form for each class.

(in-package :hostisa.nvrm)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *nvrm-3d-tables*
    '(("PASCAL_A" #xB197) ("PASCAL_B" #xB197) ("TURING_A" #xC797) ("AMPERE_B" #xC797) ("ADA_A" #xC797))
    "each 3D class of the SM table and the class whose method table it is driven with")

  (defun nvrm-3d-table-list ()
    "the tables in use as MXR's engines; an error for an SM whose 3D class has none"
    (let ((out nil))
      (dolist (row (remove 0 *nvrm-sms* :key (lambda (r) (nvrm-sm-row-value r :class-3d))) (nreverse out))
        (let ((e (find (nvrm-sm-row-value row :class-3d) *nvrm-3d-tables*
                       :key (lambda (c) (nvrm-const-value (first c))))))
          (unless e (error "nvrm: SM~D's 3D class has no method table (cls3d.lisp)" (first row)))
          (unless (member (second e) out :key #'second)
            (push (list :host (second e)) out))))))

  (defun nvrm-3d-same (what fn)
    "FN of each table, which must be the same in all"
    (let* ((all (mapcar fn (nvrm-3d-table-list))) (one (first all)))
      (unless (every (lambda (x) (equal x one)) all)
        (error "nvrm: the 3D classes' tables differ in ~A: ~S" what all))
      one))

  (defun nvrm-3d-method-index (address)
    "the number of ADDRESS, a method's name or (NAME INDEX...)"
    (let ((a (if (consp address) address (list address))))
      (nvrm-3d-same address (lambda (e) (apply #'dev.gpu.nvgpu:mx-method-index e a)))))

  (defun nvrm-3d-field (method field)
    "(hi lo (value n)...) of FIELD: the bits must be the same in all tables, and the values are the first table's"
    (nvrm-3d-same (list method field)
                  (lambda (e) (let ((f (dev.gpu.nvgpu:mx-field-find e method field))) (list (second f) (third f)))))
    (rest (dev.gpu.nvgpu:mx-field-find (first (nvrm-3d-table-list)) method field)))

  (defun nvrm-3d-value (method field name)
    "the value NAME (a keyword) of FIELD"
    (nvrm-3d-same (list method field name)
                  (lambda (e)
                    (or (second (find (symbol-name name) (cdddr (dev.gpu.nvgpu:mx-field-find e method field))
                                      :key (lambda (x) (symbol-name (first x))) :test #'string=))
                        (error "nvrm: ~A ~A has no value ~A" method field name)))))

  (defun nvrm-3d-b197-index (a) (apply #'dev.gpu.nvgpu:mx-method-index '(:host #xB197) (if (consp a) a (list a))))
  (defun nvrm-3d-b197-field (m f) (rest (dev.gpu.nvgpu:mx-field-find '(:host #xB197) m f)))
  (defun nvrm-3d-b197-value (m f n)
    (or (second (find (symbol-name n) (cdddr (dev.gpu.nvgpu:mx-field-find '(:host #xB197) m f)) :key (lambda (x) (symbol-name (first x))) :test #'string=))
        (error "nvrm: #xB197 ~A ~A has no value ~A" m f n)))
  (defun nvrm-3d-c797-index (a) (apply #'dev.gpu.nvgpu:mx-method-index '(:host #xC797) (if (consp a) a (list a))))
  (defun nvrm-3d-c797-field (m f) (rest (dev.gpu.nvgpu:mx-field-find '(:host #xC797) m f)))
  (defun nvrm-3d-c797-value (m f n)
    (or (second (find (symbol-name n) (cdddr (dev.gpu.nvgpu:mx-field-find '(:host #xC797) m f)) :key (lambda (x) (symbol-name (first x))) :test #'string=))
        (error "nvrm: #xC797 ~A ~A has no value ~A" m f n)))
  (defun nvrm-3d-word-expand (field-fn value-fn method fields)
    (let ((const 0) (forms nil))
      (dolist (f fields)
        (destructuring-bind (hi lo &rest values) (funcall field-fn method (first f))
          (declare (ignore values))
          (let* ((w (+ 1 (- hi lo))) (v (if (keywordp (second f)) (funcall value-fn method (first f) (second f)) (second f))))
            (cond ((not (integerp v)) (push (if (= w 32) v `(ash (logand ,v ,(- (ash 1 w) 1)) ,lo)) forms))
                  ((< -1 v (ash 1 w)) (setq const (logior const (ash v lo))))
                  (t (error "nvrm: ~A ~A: ~D does not fit" method (first f) v))))))
      (cond ((null forms) const) ((and (= const 0) (null (rest forms))) (first forms)) (t `(logior ,const ,@(nreverse forms))))))
  (defun nvrm-3d-emit-expand (index-fn word-macro set32 arg-off sends)
    (let ((off (gensym "OFF")) (at 0) (out nil) (runs nil))
      ;; the runs of consecutive methods, the last run first: (first-number last-number word...), the last word first
      (dolist (s sends)
        (let ((m (funcall index-fn (first s))) (word `(,word-macro ,(if (consp (first s)) (first (first s)) (first s)) ,@(rest s))))
          (if (and runs (= m (+ 1 (second (first runs)))))
              (setf (first runs) (list* (first (first runs)) m word (cddr (first runs))))
              (push (list m m word) runs))))
      (dolist (r (reverse runs))
        (let ((words (reverse (cddr r))))
          (push `(,set32 (+ ,off ,at) ,(nvrm-pb-header (nvrm-const-value "NV_PB_MODE_INCREMENT") (* 4 (first r)) (nvrm-const-value "NVRM_3D_SUBCH") (length words))) out)
          (incf at 4) (dolist (w words) (push `(,set32 (+ ,off ,at) ,w) out) (incf at 4))))
      `(let ((,off ,arg-off)) (declare (type u32 ,off)) ,@(nreverse out) ,at)))
  (defun nvrm-3d-color-plans (engine)
    "((guest-code . hw-code) ...): guest :color texfmts matching ENGINE's SET_COLOR_TARGET_FORMAT table without repack.
     #xB197 (MAXWELL_B, Pascal's table) and #xC797 (AMPERE_B, Turing/Ampere/Ada's table) share the same table."
    (flet ((nw (ws) (mapcar (lambda (w) (cons (first w) (mapcar (lambda (f) (list (symbol-name (first f)) (second f) (symbol-name (third f)))) (rest w)))) ws))
           (nc (cs) (mapcar (lambda (c) (if (symbolp c) (symbol-name c) c)) cs)))
      (let ((hosts (loop for (name code) in (dev.gpu.nvgpu::mx-header-values engine 'set-color-target-format 'v)
                         for words = (and (/= code 0) (dev.gpu.nvgpu::mx-name-words :color name))
                         when words collect (core::make-texfmt :name (symbol-name name) :code code :words words
                                                               :block (list 1 1 (/ (reduce #'+ (mapcar #'first words)) 8))
                                                               :channels (dev.gpu.nvgpu::mx-color-channels words) :host t))))
        (loop for g in core::*texfmts*
              for ok = (and (not (core::tf-host g)) (member :color (core::tf-usage g)) (not (core::tf-codec g)))
              for exact = (and ok (eq (getf (core::tf-props g) :endian :big) :little)
                               (let ((gw (nw (core::tf-words g))) (gc (nc (core::tf-channels g))))
                                 (find-if (lambda (h) (and (equal gw (nw (core::tf-words h))) (equal gc (nc (core::tf-channels h))))) hosts)))
              for plan = (and ok (not exact) (core::texfmt-select g (remove (core::texfmt-block-bytes g) hosts :key #'core::texfmt-block-bytes :test #'/=) :swizzle nil))
              when (or exact (and plan (eq (getf plan :transform) :copy)))
                collect (cons (core::tf-code g) (core::tf-code (or exact (getf plan :host))))))))

  (defun nvrm-3d-depth-plans (engine)
    "((guest-code . hw-code) ...): guest :depth/:stencil texfmts matching ENGINE's SET_ZT_FORMAT table without repack.
     #xB197 (MAXWELL_B, Pascal's table) and #xC797 (AMPERE_B, Turing/Ampere/Ada's table) share the same table."
    (flet ((nw (ws) (mapcar (lambda (w) (cons (first w) (mapcar (lambda (f) (list (symbol-name (first f)) (second f) (symbol-name (third f)))) (rest w)))) ws))
           (nc (cs) (mapcar (lambda (c) (if (symbolp c) (symbol-name c) c)) cs)))
      (let ((hosts (loop for (name code) in (dev.gpu.nvgpu::mx-header-values engine 'set-zt-format 'v)
                         for words = (and (/= code 0) (dev.gpu.nvgpu::mx-name-words :zeta name))
                         when words collect (core::make-texfmt :name (symbol-name name) :code code :words words
                                                               :block (list 1 1 (/ (reduce #'+ (mapcar #'first words)) 8))
                                                               :channels (if (some (lambda (w) (assoc 'dev.gpu.nvgpu::d (cdr w))) words)
                                                                             '(dev.gpu.nvgpu::d 0 0 1) '(dev.gpu.nvgpu::s 0 0 1))
                                                               :host t))))
        (loop for g in core::*texfmts*
              for ok = (and (not (core::tf-host g))
                            (or (member :depth (core::tf-usage g)) (member :stencil (core::tf-usage g)))
                            (not (core::tf-codec g)))
              for exact = (and ok (eq (getf (core::tf-props g) :endian :big) :little)
                               (let ((gw (nw (core::tf-words g))) (gc (nc (core::tf-channels g))))
                                 (find-if (lambda (h) (and (equal gw (nw (core::tf-words h))) (equal gc (nc (core::tf-channels h))))) hosts)))
              for plan = (and ok (not exact) (core::texfmt-select g (remove (core::texfmt-block-bytes g) hosts :key #'core::texfmt-block-bytes :test #'/=) :swizzle nil))
              when (or exact (and plan (eq (getf plan :transform) :copy)))
                collect (cons (core::tf-code g) (core::tf-code (or exact (getf plan :host)))))))))

(defmacro nvrm-3d-method (name &rest idx)
  "the byte offset of method NAME of the 3D class, or of element IDX (integers) of an array method"
  (* 4 (nvrm-3d-method-index (cons name idx))))

(defmacro nvrm-3d-word (method &rest fields)
  "a value of METHOD with each (FIELD VALUE) in its place. VALUE is a keyword, one of the field's named values; an
integer; or a u32 form, of which the field takes its low bits."
  (nvrm-3d-word-expand #'nvrm-3d-field #'nvrm-3d-value method fields))

(defmacro nvrm-3d-emit-body (set32 arg-off &rest sends)
  "Emit the 3D class's methods SENDS in order at ARG-OFF -> bytes. A send is (METHOD (FIELD VALUE)...): METHOD a name or
(NAME INDEX), the fields as in NVRM-3D-WORD. Methods whose numbers follow each other share one header."
  (nvrm-3d-emit-expand #'nvrm-3d-method-index 'nvrm-3d-word set32 arg-off sends))

(defmacro nvrm-3d-b197-method (name &rest idx)
  "Byte offset of method NAME (or element IDX) in #xB197 alone (Pascal's table, for methods #xC797 lacks or changed)."
  (* 4 (nvrm-3d-b197-index (cons name idx))))

(defmacro nvrm-3d-b197-word (method &rest fields)
  "Value of METHOD from #xB197 alone (Pascal's table, for fields #xC797 lacks or widened, e.g. SET_PIPELINE_REGISTER_COUNT)."
  (nvrm-3d-word-expand #'nvrm-3d-b197-field #'nvrm-3d-b197-value method fields))

(defmacro nvrm-3d-b197-emit-body (set32 arg-off &rest sends)
  "Emit SENDS from #xB197 alone (Pascal's table, for Pascal-only methods such as SET_PROGRAM_REGION and SET_PIPELINE_PROGRAM) -> bytes."
  (nvrm-3d-emit-expand #'nvrm-3d-b197-index 'nvrm-3d-b197-word set32 arg-off sends))

(defmacro nvrm-3d-c797-method (name &rest idx)
  "Byte offset of method NAME (or element IDX) in #xC797 (Turing/Ampere/Ada 3D table)."
  (* 4 (nvrm-3d-c797-index (cons name idx))))

(defmacro nvrm-3d-c797-word (method &rest fields)
  "Value of METHOD from #xC797 (Turing/Ampere/Ada 3D table)."
  (nvrm-3d-word-expand #'nvrm-3d-c797-field #'nvrm-3d-c797-value method fields))

(defmacro nvrm-3d-c797-emit-body (set32 arg-off &rest sends)
  "Emit SENDS from #xC797 (Turing/Ampere/Ada 3D table, e.g. SET_PIPELINE_PROGRAM_ADDRESS_A/B) -> bytes."
  (nvrm-3d-emit-expand #'nvrm-3d-c797-index 'nvrm-3d-c797-word set32 arg-off sends))

(defmacro nvrm-3d-b197-rt-emit (head word rt va-hi va-lo width height fmt mem)
  "Emit #xB197 SET_COLOR_TARGET_{A..LAYER} + SET_COLOR_COMPRESSION for runtime RT (0..7) via HEAD/WORD."
  (let* ((base-a (nvrm-3d-b197-index '(set-color-target-a 0)))
         (stride-a (- (nvrm-3d-b197-index '(set-color-target-a 1)) base-a))
         (base-cc (nvrm-3d-b197-index '(set-color-compression 0)))
         (stride-cc (- (nvrm-3d-b197-index '(set-color-compression 1)) base-cc)))
    (unless (and (= (nvrm-3d-b197-index '(set-color-target-b 0)) (+ base-a 1))
                 (= (nvrm-3d-b197-index '(set-color-target-width 0)) (+ base-a 2))
                 (= (nvrm-3d-b197-index '(set-color-target-height 0)) (+ base-a 3))
                 (= (nvrm-3d-b197-index '(set-color-target-format 0)) (+ base-a 4))
                 (= (nvrm-3d-b197-index '(set-color-target-memory 0)) (+ base-a 5))
                 (= (nvrm-3d-b197-index '(set-color-target-third-dimension 0)) (+ base-a 6))
                 (= (nvrm-3d-b197-index '(set-color-target-array-pitch 0)) (+ base-a 7))
                 (= (nvrm-3d-b197-index '(set-color-target-layer 0)) (+ base-a 8)))
      (error "nvrm: #xB197 SET_COLOR_TARGET_* methods are not consecutive"))
    (let ((rtv (gensym "RT")))
      `(let ((,rtv ,rt))
         (declare (type u32 ,rtv))
         (,head (+ ,base-a (* ,stride-a ,rtv)) 9)
         (,word ,va-hi) (,word ,va-lo) (,word ,width) (,word ,height)
         (,word ,fmt) (,word ,mem) (,word 1) (,word 0) (,word 0)
         (,head (+ ,base-cc (* ,stride-cc ,rtv)) 1)
         (,word ,(nvrm-3d-b197-word set-color-compression (enable :false)))))))

(defmacro nvrm-3d-state-known-p (group gfx n)
  "1 when #xB197 (same state words as #xC797) can express GROUP of GFX for N targets, else 0."
  `(dev.gpu.nvgpu::mx-state-known-p ,group (:host #xB197) ,gfx ,n))

(defmacro nvrm-3d-state-methods ((group gfx n) head word)
  "Emit GROUP of GFX for N targets from #xB197 (same state words as #xC797)."
  `(dev.gpu.nvgpu::mx-state-methods (,group (:host #xB197) ,gfx ,n) ,head ,word))

(defmacro nvrm-3d-viewport-methods ((gfx n) head word)
  "Emit N viewports and scissors of GFX from #xB197 (same methods as #xC797)."
  `(dev.gpu.nvgpu::mx-viewport-methods ((:host #xB197) ,gfx ,n) ,head ,word))

(defmacro define-nvrm-3d-vertex-key (name)
  "Define (NAME code) mapping guest vertex formats to #xB197's SET_VERTEX_ATTRIBUTE_A key (same table in #xC797)."
  `(dev.gpu.nvgpu::define-mx-vertex-key ,name (:host #xB197)))

(defmacro nvrm-3d-input-refusal (gfx key)
  "Refusal code for GFX's vertex input against #xB197's limits (same attribute/stride limits in #xC797)."
  `(dev.gpu.nvgpu::mx-input-refusal ((:host #xB197) ,gfx ,key)))

(defmacro nvrm-3d-input-methods ((gfx key zeros &rest keys) head word)
  "Emit GFX's vertex input for #xB197 (Pascal: uses SET_VERTEX_STREAM_LIMIT_A and SET_INDEX_BUFFER_C/D, unlike #xC797's SIZE_A/B)."
  `(dev.gpu.nvgpu::mx-input-methods ((:host #xB197) ,gfx ,key ,zeros ,@keys) ,head ,word))

(defmacro nvrm-3d-c797-input-methods ((gfx key zeros &rest keys) head word)
  "Emit GFX's vertex input for #xC797 (Turing/Ampere/Ada: uses SET_VERTEX_STREAM_SIZE_A/B and SET_INDEX_BUFFER_SIZE_A/B)."
  `(dev.gpu.nvgpu::mx-input-methods ((:host #xC797) ,gfx ,key ,zeros ,@keys) ,head ,word))

(defmacro define-nvrm-3d-color-key (name)
  "Define (NAME code) mapping guest :color texfmts to #xB197's SET_COLOR_TARGET_FORMAT value (same table in #xC797)."
  (let ((by-key nil))
    (loop for (code . hw) in (nvrm-3d-color-plans '(:host #xB197))
          do (let ((e (assoc hw by-key))) (if e (push code (cdr e)) (push (list hw code) by-key))))
    `(defun ,name (code) (declare (type u32 code))
       (case code ,@(loop for (hw . codes) in (sort by-key #'< :key #'first) collect `(,(sort (copy-list codes) #'<) ,hw)) (otherwise 0)))))

(defmacro define-nvrm-3d-depth-key (name)
  "Define (NAME code) mapping guest :depth texfmts to #xB197's SET_ZT_FORMAT value (same table in #xC797)."
  (let ((by-key nil))
    (loop for (code . hw) in (nvrm-3d-depth-plans '(:host #xB197))
          do (let ((e (assoc hw by-key))) (if e (push code (cdr e)) (push (list hw code) by-key))))
    `(defun ,name (code) (declare (type u32 code))
       (case code ,@(loop for (hw . codes) in (sort by-key #'< :key #'first) collect `(,(sort (copy-list codes) #'<) ,hw)) (otherwise 0)))))

(defmacro define-nvrm-3d-texture-key (name)
  "Define (NAME code) mapping guest texfmts to Pascal/Maxwell TIC format key (declarative via dev.gpu.nvgpu)."
  `(dev.gpu.nvgpu::define-mx-texture-key ,name))

(defun nvrm-3d-texture-refusal (gfx u key va)
  "Refusal code (0 = ok) for texture unit U of GFX at card GPU VA with TIC format KEY."
  (declare (type gfx gfx) (type u32 u key) (type u64 va))
  (dev.gpu.nvgpu::mx-texture-refusal gfx u key va))

(defun nvrm-3d-texture-head (gfx u key va words)
  "Encode 8-word TIC descriptor for texture unit U of GFX at VA into WORDS -> 0 or refusal."
  (declare (type gfx gfx) (type u32 u key) (type u64 va) (type (simple-array u32 (8)) words))
  (dev.gpu.nvgpu::mx-texture-head gfx u key va words))

(defun nvrm-3d-sampler-refusal (gfx u)
  "Refusal code (0 = ok) for sampler unit U of GFX."
  (declare (type gfx gfx) (type u32 u))
  (dev.gpu.nvgpu::mx-sampler-refusal gfx u))

(defun nvrm-3d-sampler-head (gfx u words)
  "Encode 8-word TSC descriptor for sampler unit U of GFX into WORDS -> 0 or refusal."
  (declare (type gfx gfx) (type u32 u) (type (simple-array u32 (8)) words))
  (dev.gpu.nvgpu::mx-sampler-head gfx u words))

(defun nvrm-3d-tex-row-bytes (comps width)
  "Byte width of one row (or compressed block row) of WIDTH texels for TIC component layout COMPS."
  (declare (type u32 comps width))
  (dev.gpu.nvgpu::mx-tex-row-bytes comps width))

(defun nvrm-3d-tex-block-rows (comps height)
  "Number of block rows (or scanlines for uncompressed formats) of HEIGHT texels for TIC component layout COMPS."
  (declare (type u32 comps height))
  (dev.gpu.nvgpu::mx-tex-block-rows comps height))

(defun nvrm-3d-bl-size (wb h bh)
  "Byte size of a 2D blocklinear surface WB bytes wide, H rows high, 2^BH GOBs per block (z=0, bd=0)."
  (declare (type u32 wb h bh))
  (let* ((gx (ash (+ wb 63) -6))
         (br (ash (+ (ash (+ h 7) -3) (- (ash 1 bh) 1)) (- bh)))
         (bsz (ash 512 bh)))
    (declare (type u32 gx br bsz))
    (wrap 64 (* (wrap 64 gx) (wrap 64 br) (wrap 64 bsz)))))

(defun nvrm-3d-bl-offset (x y wb bh)
  "Byte offset of byte X of row Y in a 2D blocklinear surface WB bytes wide, 2^BH GOBs per block (z=0, bd=0).
   GOB intra-tile layout (64B x 8 rows = 512B): gx = ((x&32)<<3)|((x&16)<<1)|(x&15), gy = (((y&7)>>1)<<6)|((y&1)<<4)."
  (declare (type u32 x y wb bh))
  (let* ((gx (ash (+ wb 63) -6))
         (gy (ash y -3))
         (gob-x (logior (ash (logand x 32) 3) (ash (logand x 16) 1) (logand x 15)))
         (gob-y (logior (ash (ash (logand y 7) -1) 6) (ash (logand y 1) 4)))
         (blk-x (ash (ash x -6) (+ 9 bh)))
         (blk-y (wrap 64 (* (wrap 64 (ash gy (- bh))) (wrap 64 gx) (wrap 64 (ash 512 bh)))))
         (in-blk (ash (logand gy (- (ash 1 bh) 1)) 9)))
    (declare (type u32 gx gy gob-x gob-y blk-x in-blk) (type u64 blk-y))
    (wrap 64 (+ (wrap 64 blk-x) (wrap 64 gob-x) blk-y (wrap 64 in-blk) (wrap 64 gob-y)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun nvrm-3d-sph-scalar (kind field)
    "(word width bit-in-word) of scalar SPH FIELD in KIND (:vtg, :ps, or :common checked equal in both)."
    (let ((f (if (eq kind :common)
                 (let ((v (dev.gpu.nvgpu::mx-sph-find :vtg field))
                       (p (dev.gpu.nvgpu::mx-sph-find :ps field)))
                   (unless (and (= (first v) (first p)) (= (second v) (second p)) (equal (third v) (third p)))
                     (error "nvrm: SPH :vtg and :ps differ in ~A" field))
                   v)
                 (dev.gpu.nvgpu::mx-sph-find kind field))))
      (destructuring-bind (hi lo strides &rest values) f
        (declare (ignore values))
        (when strides (error "nvrm: SPH ~A ~A has elements" kind field))
        (list (floor lo 32) (+ 1 (- hi lo)) (mod lo 32))))))

(defmacro nvrm-3d-sph-word (kind field)
  "Word index (0..19) of scalar SPH FIELD in KIND (:vtg, :ps or :common)."
  (first (nvrm-3d-sph-scalar kind field)))

(defmacro nvrm-3d-sph-in (kind field word)
  "Extract scalar SPH FIELD of KIND (:vtg, :ps or :common) from its 32-bit WORD."
  (destructuring-bind (w width lo) (nvrm-3d-sph-scalar kind field)
    (declare (ignore w))
    `(ldb (byte ,width ,lo) ,word)))

(defmacro nvrm-3d-sph-val (kind field value)
  "Named integer value VALUE of SPH FIELD in KIND (:vtg or :ps)."
  `(dev.gpu.nvgpu:mxsv ,kind ,field ,value))

(defmacro nvrm-3d-emit-bind-body (set32 arg-off class-id)
  "Emit SET_OBJECT of the 3D class CLASS-ID on its subchannel -> 8."
  `(nvrm-3d-emit-body ,set32 ,arg-off (set-object (class-id ,class-id))))

(defmacro nvrm-3d-emit-release-body (set32 arg-off gpu-va payload)
  "Emit the 3D engine's release of PAYLOAD (one word) at GPU-VA, after the writes of all that came before -> 20."
  (let ((va (gensym "VA")))
    `(let ((,va ,gpu-va))
       (declare (type u64 ,va))
       (nvrm-3d-emit-body ,set32 ,arg-off
         (set-report-semaphore-a (offset-upper (wrap 32 (ash ,va -32))))
         (set-report-semaphore-b (offset-lower (wrap 32 ,va)))
         (set-report-semaphore-c (payload ,payload))
         (set-report-semaphore-d (operation :release) (release :after-all-preceeding-writes-complete)
                                 (pipeline-location :all) (structure-size :one-word) (flush-disable :false))))))

;; The state is the one a clear needs and no more, each part set here, since nothing else sets the channel's 3D state
;; yet ([MESATU] nvk_cmd_clear.c, nvk_cmd_draw.c: the same methods for a linear target). The rectangle's right and
;; bottom edges are exclusive (nvk_cmd_clear.c).
(defmacro nvrm-3d-emit-clear-body (set32 arg-off gpu-va pitch width height format x0 y0 x1 y1 r g b a &optional (mask4 #xF) (srgb 0) (tiled 0) (bh 0))
  "Emit the clear of pixels X0 <= x < X1, Y0 <= y < Y1 of a linear or blocklinear colour target -> bytes.
   GPU-VA is a u64 variable, the rest u32 variables: FORMAT is a SET_COLOR_TARGET_FORMAT value, R G B A the bits of
   single floats, MASK4 bits 0..3 R..A, SRGB 0/1, TILED 0=pitch/1=blocklinear, BH 0..5 GOB height log2."
  (if (and (integerp mask4) (integerp srgb) (= srgb 0) (integerp tiled) (= tiled 0))
      `(nvrm-3d-emit-body ,set32 ,arg-off
         (set-render-enable-c (mode :true))
         (set-window-clip-enable (v :false))
         (set-anti-alias (samples :mode-1x1))
         (set-surface-clip-horizontal (x 0) (width ,width))
         (set-surface-clip-vertical (y 0) (height ,height))
         ((set-color-target-a 0) (offset-upper (wrap 32 (ash ,gpu-va -32))))
         ((set-color-target-b 0) (offset-lower (wrap 32 ,gpu-va)))
         ((set-color-target-width 0) (v ,pitch))                       ; of a pitch target: its bytes a row
         ((set-color-target-height 0) (v ,height))
         ((set-color-target-format 0) (v ,format))
         ((set-color-target-memory 0) (layout :pitch)
                                      (third-dimension-control :third-dimension-defines-array-size))
         ((set-color-target-third-dimension 0) (v 1))
         ((set-color-target-array-pitch 0) (v 0))
         ((set-color-target-layer 0) (offset 0))
         ((set-color-compression 0) (enable :false))
         (set-ct-select (target-count 1))
         (set-zt-select (target-count 0))
         (set-srgb-write (enable :false))
         (set-clear-surface-control (respect-stencil-mask :false) (use-clear-rect :true) (use-scissor0 :false)
                                    (use-viewport-clip0 :false))
         (set-clear-rect-horizontal (xmin ,x0) (xmax ,x1))
         (set-clear-rect-vertical (ymin ,y0) (ymax ,y1))
         ((set-color-clear-value 0) (v ,r))
         ((set-color-clear-value 1) (v ,g))
         ((set-color-clear-value 2) (v ,b))
         ((set-color-clear-value 3) (v ,a))
         (clear-surface (r-enable ,(logand mask4 1)) (g-enable ,(logand (ash mask4 -1) 1))
                        (b-enable ,(logand (ash mask4 -2) 1)) (a-enable ,(logand (ash mask4 -3) 1))
                        (mrt-select 0) (rt-array-index 0)))
      (let ((mv (gensym "MASK4")) (sv (gensym "SRGB")) (tv (gensym "TILED")) (bv (gensym "BH"))
            (wval (gensym "WVAL"))
            (bl-val (nvrm-3d-value 'set-color-target-memory 'layout :blocklinear))
            (pt-val (nvrm-3d-value 'set-color-target-memory 'layout :pitch)))
        `(let* ((,mv ,mask4) (,sv ,srgb) (,tv ,tiled) (,bv ,bh)
                (,wval (if (/= ,tv 0) ,width ,pitch)))
           (declare (type u32 ,mv ,sv ,tv ,bv ,wval))
           (nvrm-3d-emit-body ,set32 ,arg-off
             (set-render-enable-c (mode :true))
             (set-window-clip-enable (v :false))
             (set-anti-alias (samples :mode-1x1))
             (set-surface-clip-horizontal (x 0) (width ,width))
             (set-surface-clip-vertical (y 0) (height ,height))
             ((set-color-target-a 0) (offset-upper (wrap 32 (ash ,gpu-va -32))))
             ((set-color-target-b 0) (offset-lower (wrap 32 ,gpu-va)))
             ((set-color-target-width 0) (v ,wval))
             ((set-color-target-height 0) (v ,height))
             ((set-color-target-format 0) (v ,format))
             ((set-color-target-memory 0) (block-width :one-gob) (block-height (if (/= ,tv 0) ,bv 0))
                                          (block-depth :one-gob)
                                          (layout (if (/= ,tv 0) ,bl-val ,pt-val))
                                          (third-dimension-control :third-dimension-defines-array-size))
             ((set-color-target-third-dimension 0) (v 1))
             ((set-color-target-array-pitch 0) (v 0))
             ((set-color-target-layer 0) (offset 0))
             ((set-color-compression 0) (enable :false))
             (set-ct-select (target-count 1))
             (set-zt-select (target-count 0))
             (set-srgb-write (enable (if (/= ,sv 0) 1 0)))
             (set-clear-surface-control (respect-stencil-mask :false) (use-clear-rect :true) (use-scissor0 :false)
                                        (use-viewport-clip0 :false))
             (set-clear-rect-horizontal (xmin ,x0) (xmax ,x1))
             (set-clear-rect-vertical (ymin ,y0) (ymax ,y1))
             ((set-color-clear-value 0) (v ,r))
             ((set-color-clear-value 1) (v ,g))
             ((set-color-clear-value 2) (v ,b))
             ((set-color-clear-value 3) (v ,a))
             (clear-surface (r-enable (logand ,mv 1)) (g-enable (logand (ash ,mv -1) 1))
                            (b-enable (logand (ash ,mv -2) 1)) (a-enable (logand (ash ,mv -3) 1))
                            (mrt-select 0) (rt-array-index 0)))))))

(defmacro nvrm-3d-emit-zt-clear-body (set32 arg-off gpu-va width height format bh x0 y0 x1 y1 z-bits stencil z-en s-en &optional (stencil-mask #xFF))
  "Emit the clear of pixels X0 <= x < X1, Y0 <= y < Y1 of a blocklinear depth/stencil target -> bytes."
  (let ((va (gensym "ZVA")) (sm (gensym "SMASK")))
    `(let ((,va ,gpu-va) (,sm (logand ,stencil-mask #xFF)))
       (declare (type u64 ,va) (type u32 ,sm))
       (nvrm-3d-b197-emit-body ,set32 ,arg-off
         (set-render-enable-c (mode :true))
         (set-window-clip-enable (v :false))
         (set-anti-alias (samples :mode-1x1))
         (set-surface-clip-horizontal (x 0) (width ,width))
         (set-surface-clip-vertical (y 0) (height ,height))
         (set-ct-select (target-count 0))
         (set-zt-a (offset-upper (wrap 32 (ash ,va -32))))
         (set-zt-b (offset-lower (wrap 32 ,va)))
         (set-zt-format (v ,format))
         (set-zt-block-size (width :one-gob) (height ,bh) (depth :one-gob))
         (set-zt-array-pitch (v 0))
         (set-zt-size-a (width ,width))
         (set-zt-size-b (height ,height))
         (set-zt-size-c (third-dimension 1) (control :array-size-is-one))
         (set-zt-layer (offset 0))
         (set-zt-select (target-count 1))
         (set-stencil-mask (v ,sm))
         (set-clear-surface-control (respect-stencil-mask :true) (use-clear-rect :true) (use-scissor0 :false)
                                    (use-viewport-clip0 :false))
         (set-clear-rect-horizontal (xmin ,x0) (xmax ,x1))
         (set-clear-rect-vertical (ymin ,y0) (ymax ,y1))
         (set-z-clear-value (v ,z-bits))
         (set-stencil-clear-value (v (logand ,stencil #xFF)))
         (clear-surface (z-enable (if (/= ,z-en 0) 1 0)) (stencil-enable (if (/= ,s-en 0) 1 0))
                        (mrt-select 0) (rt-array-index 0))))))

(defmacro nvrm-3d-emit-wfi-body (set32 arg-off)
  "Emit WAIT_FOR_IDLE + shader & texture data cache invalidations on the 3D subchannel -> bytes."
  `(nvrm-3d-emit-body ,set32 ,arg-off
     (wait-for-idle (v 0))
     (invalidate-shader-caches (instruction :true) (data :true) (constant :true))
     (invalidate-texture-data-cache (lines :all))))

(defmacro nvrm-3d-emit-so-buffer-body (head word idx enable va size start-offset)
  "Emit SET_STREAM_OUT_BUFFER_{ENABLE,ADDRESS_A,ADDRESS_B,SIZE,LOAD_WRITE_POINTER} for buffer IDX (0..3)."
  (let ((i (gensym "SOI")) (en (gensym "SOEN")) (v (gensym "SOVA")) (sz (gensym "SOSZ")) (off (gensym "SOOFF"))
        (base (nvrm-3d-method-index '(set-stream-out-buffer-enable 0)))
        (stride (- (nvrm-3d-method-index '(set-stream-out-buffer-enable 1))
                   (nvrm-3d-method-index '(set-stream-out-buffer-enable 0)))))
    `(let ((,i ,idx) (,en ,enable) (,v ,va) (,sz ,size) (,off ,start-offset))
       (declare (type u32 ,i ,en ,sz ,off) (type u64 ,v))
       (if (/= ,en 0)
           (progn
             (,head (+ ,base (* ,i ,stride)) 5)
             (,word (nvrm-3d-b197-word set-stream-out-buffer-enable (v :true)))
             (,word (wrap 32 (ash ,v -32)))
             (,word (wrap 32 ,v))
             (,word ,sz)
             (,word ,off))
           (progn
             (,head (+ ,base (* ,i ,stride)) 1)
             (,word (nvrm-3d-b197-word set-stream-out-buffer-enable (v :false))))))))

(defmacro nvrm-3d-emit-so-control-body (head word idx stream comp-count stride-bytes)
  "Emit SET_STREAM_OUT_CONTROL_{STREAM,COMPONENT_COUNT,STRIDE} for buffer IDX (0..3)."
  (let ((i (gensym "SOI")) (st (gensym "SOST")) (cc (gensym "SOCC")) (sb (gensym "SOSB"))
        (base (nvrm-3d-method-index '(set-stream-out-control-stream 0)))
        (stride (- (nvrm-3d-method-index '(set-stream-out-control-stream 1))
                   (nvrm-3d-method-index '(set-stream-out-control-stream 0)))))
    `(let ((,i ,idx) (,st ,stream) (,cc ,comp-count) (,sb ,stride-bytes))
       (declare (type u32 ,i ,st ,cc ,sb))
       (,head (+ ,base (* ,i ,stride)) 3)
       (,word (nvrm-3d-b197-word set-stream-out-control-stream (select ,st)))
       (,word (nvrm-3d-b197-word set-stream-out-control-component-count (max ,cc)))
       (,word ,sb))))

(defmacro nvrm-3d-emit-so-report-body (head word idx report-va)
  "Emit SET_REPORT_SEMAPHORE_A..D (1-word :streaming-byte-count report for stream-out buffer IDX 0..3) at REPORT-VA."
  (let ((i (gensym "SOI")) (va (gensym "RVA"))
        (base (nvrm-3d-method-index 'set-report-semaphore-a)))
    (nvrm-3d-method-index 'set-report-semaphore-b)
    (nvrm-3d-method-index 'set-report-semaphore-c)
    (nvrm-3d-method-index 'set-report-semaphore-d)
    `(let ((,i ,idx) (,va ,report-va))
       (declare (type u32 ,i) (type u64 ,va))
       (,head ,base 4)
       (,word (nvrm-3d-word set-report-semaphore-a (offset-upper (wrap 32 (ash ,va -32)))))
       (,word (nvrm-3d-word set-report-semaphore-b (offset-lower (wrap 32 ,va))))
       (,word (nvrm-3d-word set-report-semaphore-c (payload 0)))
       (,word (nvrm-3d-word set-report-semaphore-d
                            (operation :report-only)
                            (pipeline-location :streaming-output)
                            (report :streaming-byte-count)
                            (sub-report ,i)
                            (structure-size :one-word)
                            (flush-disable :false))))))

(defmacro nvrm-3d-color-format (name)
  "the SET_COLOR_TARGET_FORMAT value NAME, a keyword"
  (nvrm-3d-value 'set-color-target-format 'v name))
