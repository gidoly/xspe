;;;; fmtdef.lisp - the GPU's formats as tables: DEFINE-MX-FORMATS (gen/formats.lisp) and their lookups.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The GPU names a texel's layout with a format code in three places: a
;;;; texture header's COMPONENTS field (:texture, clb197tex.h's
;;;; TEXHEAD_BL_COMPONENTS_SIZES), a colour target's SET_COLOR_TARGET_FORMAT
;;;; (:color) and the depth target's SET_ZT_FORMAT (:zeta). tools/isagen/mx.lisp
;;;; writes each list from NVIDIA's headers ([OPENGPUDOC]) as a
;;;; DEFINE-MX-FORMATS form in gen/formats.lisp, with each format's block:
;;;; WIDTH by HEIGHT texels in BITS bits. A plain format is a block of one
;;;; texel (R32_G32_B32 is 1 1 96), a 4:2:2 one of two (G8B8G8R8 is 2 1 32),
;;;; a compressed one of its codec's (DXT1 is 4 4 64, ASTC_2D_10X8 is 10 8
;;;; 128). The components' types (UNORM, SINT, FLOAT ...) are the texture
;;;; header's own fields, or are in a target format's name; this table only
;;;; sizes the formats.
;;;;
;;;; DEFINE-MX-FORMAT-LOOKUP makes, for one kind, the functions that a
;;;; description calls at run time with a code: PREFIX-BW, PREFIX-BH and
;;;; PREFIX-BITS (0 for a code that is no format of the kind) and
;;;; PREFIX-BYTES (a block's bytes; 0 also for a block of less than a byte,
;;;; R1's, which the kit does not size). (mx-format KIND NAME) is a
;;;; format's code at build time.

(in-package :dev.gpu.nvgpu)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *mx-formats* (make-hash-table :test 'equal) "KIND -> ((name code w h bits) ...)")

  (defun mx-formats-of (kind)
    (or (gethash (symbol-name kind) *mx-formats*) (error "no Maxwell formats of kind ~S" kind))))

(defmacro define-mx-formats (kind header prefix &rest formats)
  "a kind's formats, as tools/isagen/mx.lisp writes them from NVIDIA's header (gen/formats.lisp)"
  (declare (ignore header prefix))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf (gethash ,(symbol-name kind) *mx-formats*) ',formats)))

(defmacro mx-format (kind name)
  "the code of format NAME of KIND"
  (let ((f (find (symbol-name name) (mx-formats-of kind) :key (lambda (x) (symbol-name (first x))) :test #'string=)))
    (unless f (error "~S has no format ~A (gen/formats.lisp)" kind name))
    (second f)))

(defmacro define-mx-format-lookup (kind prefix)
  "PREFIX-BW, PREFIX-BH, PREFIX-BITS and PREFIX-BYTES of a code of KIND"
  (flet ((fn (suffix) (intern (format nil "~A-~A" (symbol-name prefix) suffix) :dev.gpu.nvgpu))
         (cases (key) (mapcar (lambda (f) `(,(second f) ,(funcall key f))) (mx-formats-of kind))))
    `(progn
       (defun ,(fn "BW") (code)
         (declare (type (unsigned-byte 32) code))
         (case code ,@(cases #'third) (otherwise 0)))
       (defun ,(fn "BH") (code)
         (declare (type (unsigned-byte 32) code))
         (case code ,@(cases #'fourth) (otherwise 0)))
       (defun ,(fn "BITS") (code)
         (declare (type (unsigned-byte 32) code))
         (case code ,@(cases #'fifth) (otherwise 0)))
       (defun ,(fn "BYTES") (code)
         (declare (type (unsigned-byte 32) code))
         (case code ,@(cases (lambda (f) (if (= (mod (fifth f) 8) 0) (floor (fifth f) 8) 0))) (otherwise 0))))))
