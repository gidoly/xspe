;;;; pdraw.lisp - a programmable GPU's draw: the abstract state's vertex input, indices and dynamic state, with modules the machine gives.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine whose programs are translated at run time (the Switch's SM53
;;;; code: src/sys/nx/gpuvk.lisp) gives a draw's modules and binds its data
;;;; block (set 1 binding 2, HOST-VKP-BIND-GCN); the rest of the draw is the
;;;; abstract state's (src/core/gfx.lisp), and it names no GPU:
;;;;
;;;;   (present-draw p gfx vs fs) -> 1 when drawn, else 0, the draw skipped
;;;;                              (PRESENT-SKIP) and its reason in
;;;;                              *PRESENT-DRAW-WHY*
;;;;
;;;;   vertices   each enabled VERTEX-ATTRIBUTE i at location i (a program's
;;;;              attribute slot of index i: src/core/shade.lisp), its
;;;;              format the build's Vulkan format of its texfmt code (use
;;;;              :vertex); a format with no Vulkan format, or one whose
;;;;              bytes need a transform, is refused (reason 3). The
;;;;              VERTEX-BUFFERs of the bindings in use are staged
;;;;              (PRESENT-STAGE-VERTICES, input.lisp: their first 64 KiB); an
;;;;              enabled attribute whose binding has no buffer is refused
;;;;              (reason 3)
;;;;   indices    an indexed draw's COUNT indices from FIRST, staged; 8-bit
;;;;              indices are refused (reason 2: VK_EXT_index_type_uint8 is
;;;;              not in Vulkan's required set)
;;;;   targets    the pass of the state (PRESENT-PASS), the host's formats of
;;;;              its colour and depth targets
;;;;   state      the pipeline from the abstract state with the modules as
;;;;              the vertex and fragment programs (a program's PREFIX, a
;;;;              part the module already holds, is 0 in the pipeline's
;;;;              state); viewport 0 and scissor 0, depth, cull, the stencil
;;;;              references and the blend constants as dynamic state; one
;;;;              sample (a multisampled target is drawn at one sample)
;;;;
;;;; Reasons (PRESENT-SKIP's): 1 no target or an empty viewport or scissor,
;;;; 2 indices, 3 vertex input, 4 pipeline.

(in-package :present)

(declaim (type u32 *present-draw-why*))
(defparameter *present-draw-why* 0)     ; the last skipped draw's reason (PRESENT-SKIP's numbering)

(defun present-draw-skip (p why)
  (declare (type present p) (type u8 why))
  (setq *present-draw-why* why)
  (present-skip p why)
  0)

(defun present-draw-indices (p gfx)
  "an indexed draw's indices staged -> their offset in the upload space, #xFFFFFFFF when refused"
  (declare (type present p) (type gfx gfx))
  (let* ((type (gfx-ref gfx index type))
         (size (if (= type (gfx-code index-type uint16)) 2 4))
         (bytes (* size (gfx-ref gfx draw count)))
         (from (* size (gfx-ref gfx draw first))))
    (declare (type u32 type size) (type u64 bytes from))
    (if (or (= type (gfx-code index-type uint8)) (= (gfx-ref gfx index address) 0) (= bytes 0)
            (> (+ from bytes) (gfx-ref gfx index size)) (> bytes +present-input-most+))
        #xFFFFFFFF
        (present-stage p (+ (gfx-ref gfx index address) from) bytes))))

(defun present-draw-state (p pg gfx vs fs)
  "the pipeline's state PG from GFX with the modules VS and FS -> 0, or the reason the draw is refused"
  (declare (type present p) (type gfx pg gfx) (type u64 vs fs))
  (present-copy-gfx pg gfx)
  (dotimes (s 6) (setf (gfx-ref pg program s identity) 0 (gfx-ref pg program s prefix) 0))
  (setf (gfx-ref pg program (gfx-code shade-stage vertex) identity) vs
        (gfx-ref pg program (gfx-code shade-stage fragment) identity) fs)
  (dotimes (i 16)
    (when (= (gfx-ref gfx vertex-attribute i enable) 1)
      (let ((code (gfx-ref gfx vertex-attribute i format)))
        (declare (type u32 code))
        (when (or (= (vk-format-of code :vertex) 0) (/= (vk-format-transform code :vertex) 0))
          (return-from present-draw-state 3))
        (setf (gfx-ref pg vertex-attribute i format) (vk-format-of code :vertex)))))
  (dotimes (i 4)
    (setf (gfx-ref pg color-target i format)
          (if (= (aref (pr-pass-color p) i) 0) 0 (present-surface-vk-format (gfx-ref gfx color-target i format)))))
  (setf (gfx-ref pg viewport count) 1 (gfx-ref pg scissor count) 1 (gfx-ref pg multisample samples) 1
        (gfx-ref pg depth-target format) (present-surface-vk-format (gfx-ref gfx depth-target format))
        (gfx-ref pg depth-target stencil-format) (present-surface-vk-format (gfx-ref gfx depth-target stencil-format)))
  (when (= (pr-pass-depth p) 0)
    (setf (gfx-ref pg depth-target format) 0 (gfx-ref pg depth test) 0 (gfx-ref pg depth write) 0
          (gfx-ref pg depth-target stencil-format) 0))
  (when (= (gfx-ref pg depth-target stencil-format) 0) (setf (gfx-ref pg stencil test) 0))
  0)

(defun present-draw-validate-verts (gfx)
  "0 when every enabled vertex attribute has a transform-free Vulkan format, else 3"
  (declare (type gfx gfx))
  (dotimes (i 16 0)
    (when (= (gfx-ref gfx vertex-attribute i enable) 1)
      (let ((code (gfx-ref gfx vertex-attribute i format)))
        (declare (type u32 code))
        (when (or (= (vk-format-of code :vertex) 0) (/= (vk-format-transform code :vertex) 0))
          (return-from present-draw-validate-verts 3))))))

(defmacro define-present-draw-key-fn ()
  "Define (PRESENT-DRAW-KEY p gfx vs fs): exact FNV-1a key of PRESENT-PIPELINE-KEY without copying GFX"
  (flet ((field-expr (f form)
           (let ((g (symbol-name (gff-group f))) (n (symbol-name (gff-name f))))
             (cond ((and (string= g "PROGRAM") (string= n "IDENTITY"))
                    `(cond ((= i ,(gfx-code shade-stage vertex)) vs)
                           ((= i ,(gfx-code shade-stage fragment)) fs)
                           (t 0)))
                   ((and (string= g "PROGRAM") (string= n "PREFIX")) 0)
                   ((and (string= g "VERTEX-ATTRIBUTE") (string= n "FORMAT"))
                    `(if (= (gfx-ref gfx vertex-attribute i enable) 1)
                         (vk-format-of (gfx-ref gfx vertex-attribute i format) :vertex)
                         (gfx-ref gfx vertex-attribute i format)))
                   ((and (string= g "COLOR-TARGET") (string= n "FORMAT"))
                    `(if (< i 4)
                         (if (= (aref (pr-pass-color p) i) 0)
                             0
                             (present-surface-vk-format (gfx-ref gfx color-target i format)))
                         (gfx-ref gfx color-target i format)))
                   ((and (string= g "VIEWPORT") (string= n "COUNT")) 1)
                   ((and (string= g "SCISSOR") (string= n "COUNT")) 1)
                   ((and (string= g "MULTISAMPLE") (string= n "SAMPLES")) 1)
                   ((and (string= g "DEPTH-TARGET") (string= n "FORMAT"))
                    `(if (= (pr-pass-depth p) 0) 0 (present-surface-vk-format (gfx-ref gfx depth-target format))))
                   ((and (string= g "DEPTH-TARGET") (string= n "STENCIL-FORMAT"))
                    `(if (= (pr-pass-depth p) 0) 0 (present-surface-vk-format (gfx-ref gfx depth-target stencil-format))))
                   ((and (string= g "STENCIL") (string= n "TEST"))
                    `(if (or (= (pr-pass-depth p) 0)
                             (= (present-surface-vk-format (gfx-ref gfx depth-target stencil-format)) 0))
                         0
                         (gfx-ref gfx stencil test)))
                   (t form))))
         (val (f expr) (if (eq (gfx-lisp-type (gff-type f)) 'single-float) `(f32-bits ,expr) expr)))
    `(defun present-draw-key (p gfx vs fs)
       "exact pipeline key for GFX, VS and FS in the current pass without copying GFX"
       (declare (type present p) (type gfx gfx) (type u64 vs fs))
       (let ((h #xCBF29CE484222325))
         (declare (type u64 h))
         ,@(mapcar (lambda (f)
                     (let ((acc (gfx-sym 'gfx (gff-slot f))))
                       (if (and (gff-index f) (not (gff-count f)))
                           `(dotimes (i ,(gff-index f))
                              (setq h (present-mix h ,(val f (field-expr f `(aref (,acc gfx) i))))))
                           `(setq h (present-mix h ,(val f (field-expr f `(,acc gfx))))))))
                   (present-key-fields))
         h))))
(define-present-draw-key-fn)

(defun present-pipeline-by-key (p gfx key)
  "find or create pipeline for state GFX under precomputed KEY -> handle, 0 on failure"
  (declare (type present p) (type gfx gfx) (type u64 key))
  (let ((cached (present-pipeline-find p key)))
    (declare (type u64 cached))
    (unless (= cached 0)
      (return-from present-pipeline-by-key cached))
    (unless (present-pipeline-room-p p)
      (return-from present-pipeline-by-key 0))
    (let ((handle (vk-emit-graphics-pipeline *present-arena* (pr-device p) (pr-layout p) gfx (present-dynamic))))
      (vka-reset *present-arena*)
      (unless (= handle 0)
        (present-pipeline-store p key handle))
      handle)))

(defun present-draw (p gfx vs fs)
  "the draw of GFX with the vertex module VS and the fragment module FS (the machine bound the data block) -> 1, or
   0 when it was skipped"
  (declare (type present p) (type gfx gfx) (type u64 vs fs))
  (present-frame p)
  (let ((a *present-arena*) (pg *present-gfx*) (indexed (= (gfx-ref gfx draw kind) (gfx-code draw-kind indexed)))
        (at #xFFFFFFFF))
    (declare (type u32 at))
    (let ((vw (gfx-ref gfx viewport 0 width)) (vh (gfx-ref gfx viewport 0 height)))
      (unless (and (> (abs vw) 0.5) (> (abs vh) 0.5) (< (abs vw) 32768.0) (< (abs vh) 32768.0)
                   (> (gfx-ref gfx scissor 0 width) 0) (> (gfx-ref gfx scissor 0 height) 0))
        (return-from present-draw (present-draw-skip p 1))))
    (when (/= (present-draw-validate-verts gfx) 0)
      (return-from present-draw (present-draw-skip p 3)))
    (when indexed
      (setq at (present-draw-indices p gfx))
      (when (= at #xFFFFFFFF) (return-from present-draw (present-draw-skip p 2))))
    (present-stage-vertices p gfx)
    ;; every enabled attribute's binding has its buffer (Vulkan reads it)
    (dotimes (i 16)
      (when (and (= (gfx-ref gfx vertex-attribute i enable) 1)
                 (or (>= (gfx-ref gfx vertex-attribute i binding) (gfx-ref gfx vertex-binding count))
                     (= (gfx-ref gfx vertex-buffer (gfx-ref gfx vertex-attribute i binding) buffer) 0)))
        (return-from present-draw (present-draw-skip p 3))))
    (when (= (present-pass p gfx) 0) (return-from present-draw (present-draw-skip p 1)))
    ;; kept draw resolve (ScarletNX#3173: hold the kept resolve by its entry's real key)
    (let ((key (present-draw-key p gfx vs fs)) (pipeline 0))
      (declare (type u64 key pipeline))
      (if (and (= (pr-kept-valid p) 1) (= (pr-kept-key p) key) (= (pr-kept-pass-serial p) (pr-pass-serial p))
               (= (pr-kept-vs p) vs) (= (pr-kept-fs p) fs) (/= (pr-kept-pipeline p) 0))
          (progn
            (setq pipeline (pr-kept-pipeline p))
            (setf (pr-cont-taken p) (+ (pr-cont-taken p) 1)))
          (let ((why (cond ((= (pr-kept-valid p) 0) 0)
                           ((/= (pr-kept-pass-serial p) (pr-pass-serial p)) 1)
                           ((or (/= (pr-kept-vs p) vs) (/= (pr-kept-fs p) fs)) 2)
                           (t 3))))
            (setf (aref (pr-cont-why p) why) (+ (aref (pr-cont-why p) why) 1))
            (let ((swhy (present-draw-state p pg gfx vs fs)))
              (declare (type u32 swhy))
              (unless (= swhy 0) (return-from present-draw (present-draw-skip p swhy))))
            (setq pipeline (present-pipeline-by-key p pg key))
            (when (= pipeline 0) (return-from present-draw (present-draw-skip p 4)))
            (setf (pr-kept-valid p) 1 (pr-kept-key p) key (pr-kept-pipeline p) pipeline
                  (pr-kept-vs p) vs (pr-kept-fs p) fs (pr-kept-pass-serial p) (pr-pass-serial p))))
      (unless (= pipeline (pr-pipeline p))
        (vk-emit-bind-pipeline a (pr-cb p) pipeline)
        (setf (pr-pipeline p) pipeline)))
    (let* ((cb (pr-cb p))
           (vpx (gfx-ref gfx viewport 0 x)) (vpy (gfx-ref gfx viewport 0 y))
           (vpw (gfx-ref gfx viewport 0 width)) (vph (gfx-ref gfx viewport 0 height))
           (vpmin (gfx-ref gfx viewport 0 min-depth)) (vpmax (gfx-ref gfx viewport 0 max-depth))
           (vpxb (f32-bits vpx)) (vpyb (f32-bits vpy)) (vpwb (f32-bits vpw)) (vphb (f32-bits vph))
           (vpminb (f32-bits vpmin)) (vpmaxb (f32-bits vpmax))
           (scx (min (max (gfx-ref gfx scissor 0 x) 0) (pr-pass-width p)))
           (scy (min (max (gfx-ref gfx scissor 0 y) 0) (pr-pass-height p)))
           (scw (min (gfx-ref gfx scissor 0 width) (- (pr-pass-width p) scx)))
           (sch (min (gfx-ref gfx scissor 0 height) (- (pr-pass-height p) scy)))
           (dtest (if (= (pr-pass-depth p) 0) 0 (gfx-ref gfx depth test)))
           (dwrite (if (= (pr-pass-depth p) 0) 0 (gfx-ref gfx depth write)))
           (dcmp (gfx-ref gfx depth compare))
           (cull (gfx-ref gfx raster cull-mode)) (face (gfx-ref gfx raster front-face))
           (ref0 (gfx-ref gfx stencil-face 0 reference)) (ref1 (gfx-ref gfx stencil-face 1 reference))
           (bcr (gfx-ref gfx blend-constant r)) (bcg (gfx-ref gfx blend-constant g))
           (bcb (gfx-ref gfx blend-constant b)) (bca (gfx-ref gfx blend-constant a))
           (bcrb (f32-bits bcr)) (bcgb (f32-bits bcg)) (bcbb (f32-bits bcb)) (bcab (f32-bits bca))
           (dv (pr-dyn-valid p)))
      (declare (type u32 vpxb vpyb vpwb vphb vpminb vpmaxb scw sch ref0 ref1 bcrb bcgb bcbb bcab)
               (type (signed-byte 32) scx scy)
               (type u1 dtest dwrite dv) (type u8 dcmp cull face))
      (when (or (= dv 0) (/= (pr-dyn-vp-x p) vpxb) (/= (pr-dyn-vp-y p) vpyb)
                (/= (pr-dyn-vp-w p) vpwb) (/= (pr-dyn-vp-h p) vphb)
                (/= (pr-dyn-vp-min p) vpminb) (/= (pr-dyn-vp-max p) vpmaxb))
        (vk-emit-viewport a cb 0 vpx vpy vpw vph vpmin vpmax)
        (setf (pr-dyn-vp-x p) vpxb (pr-dyn-vp-y p) vpyb (pr-dyn-vp-w p) vpwb (pr-dyn-vp-h p) vphb
              (pr-dyn-vp-min p) vpminb (pr-dyn-vp-max p) vpmaxb))
      (when (or (= dv 0) (/= (pr-dyn-sc-x p) scx) (/= (pr-dyn-sc-y p) scy)
                (/= (pr-dyn-sc-w p) scw) (/= (pr-dyn-sc-h p) sch))
        (vk-emit-scissor a cb 0 scx scy scw sch)
        (setf (pr-dyn-sc-x p) scx (pr-dyn-sc-y p) scy (pr-dyn-sc-w p) scw (pr-dyn-sc-h p) sch))
      (when (or (= dv 0) (/= (pr-dyn-dtest p) dtest) (/= (pr-dyn-dwrite p) dwrite) (/= (pr-dyn-dcmp p) dcmp))
        (vk-emit-depth a cb dtest dwrite dcmp)
        (setf (pr-dyn-dtest p) dtest (pr-dyn-dwrite p) dwrite (pr-dyn-dcmp p) dcmp))
      (when (or (= dv 0) (/= (pr-dyn-cull p) cull) (/= (pr-dyn-face p) face))
        (vk-emit-raster a cb cull face)
        (setf (pr-dyn-cull p) cull (pr-dyn-face p) face))
      (when (or (= dv 0) (/= (pr-dyn-ref0 p) ref0))
        (vk-emit-stencil-reference a cb 1 ref0)
        (setf (pr-dyn-ref0 p) ref0))
      (when (or (= dv 0) (/= (pr-dyn-ref1 p) ref1))
        (vk-emit-stencil-reference a cb 2 ref1)
        (setf (pr-dyn-ref1 p) ref1))
      (when (or (= dv 0) (/= (pr-dyn-bc-r p) bcrb) (/= (pr-dyn-bc-g p) bcgb)
                (/= (pr-dyn-bc-b p) bcbb) (/= (pr-dyn-bc-a p) bcab))
        (vk-emit-blend-constants a cb bcr bcg bcb bca)
        (setf (pr-dyn-bc-r p) bcrb (pr-dyn-bc-g p) bcgb (pr-dyn-bc-b p) bcbb (pr-dyn-bc-a p) bcab))
      (setf (pr-dyn-valid p) 1)
      (dotimes (b (min 16 (gfx-ref gfx vertex-binding count)))
        (let ((vbuf (gfx-ref gfx vertex-buffer b buffer)) (voff (gfx-ref gfx vertex-buffer b offset)))
          (declare (type u64 vbuf voff))
          (unless (= vbuf 0)
            (when (or (= (logand (pr-vb-valid p) (ash 1 b)) 0)
                      (/= (aref (pr-vb-buf p) b) vbuf) (/= (aref (pr-vb-off p) b) voff))
              (vk-emit-vertex-buffer a cb b vbuf voff)
              (setf (pr-vb-valid p) (logior (pr-vb-valid p) (ash 1 b))
                    (aref (pr-vb-buf p) b) vbuf (aref (pr-vb-off p) b) voff)))))
      (if indexed
          (let* ((ibuf (present-upload-buffer-of p at)) (ioff (present-upload-local p at))
                 (itype (gfx-ref gfx index type))
                 (isz (if (= itype (gfx-code index-type uint16)) 2 4))
                 (first-idx 0))
            (declare (type u64 ibuf ioff) (type u32 isz first-idx) (type u8 itype))
            (setf (pr-ib-binds p) (+ (pr-ib-binds p) 1))
            (if (and (= (pr-ib-cb p) cb) (= (pr-ib-buf p) ibuf) (= (pr-ib-type p) itype)
                     (>= ioff (pr-ib-off p)) (= (mod (- ioff (pr-ib-off p)) isz) 0))
                (progn
                  (setq first-idx (floor (- ioff (pr-ib-off p)) isz))
                  (setf (pr-ib-kept p) (+ (pr-ib-kept p) 1)))
                (progn
                  (let ((why (cond ((/= (pr-ib-cb p) cb) 0)
                                   ((/= (pr-ib-buf p) ibuf) 1)
                                   ((/= (pr-ib-type p) itype) 2)
                                   ((< ioff (pr-ib-off p)) 3)
                                   (t 4))))
                    (setf (aref (pr-ib-why p) why) (+ (aref (pr-ib-why p) why) 1)))
                  (vk-emit-index-buffer a cb ibuf ioff itype)
                  (setf (pr-ib-cb p) cb (pr-ib-buf p) ibuf (pr-ib-off p) ioff (pr-ib-type p) itype)))
            (vk-emit-draw-indexed a cb (gfx-ref gfx draw count) (max 1 (gfx-ref gfx draw instances)) first-idx
                                  (gfx-ref gfx draw vertex-offset) (gfx-ref gfx draw first-instance)))
          (vk-emit-draw a cb (gfx-ref gfx draw count) (max 1 (gfx-ref gfx draw instances)) (gfx-ref gfx draw first)
                        (gfx-ref gfx draw first-instance))))
    (vka-reset a)
    (setf (pr-draws p) (+ (pr-draws p) 1))
    1))
