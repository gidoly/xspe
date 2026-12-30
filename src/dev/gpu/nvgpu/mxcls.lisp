;;;; mxcls.lisp - the tables of NVIDIA's class methods: a class's methods, fields and values by name.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The tables are DEFINE-MX-CLASS forms that tools/isagen/mx.lisp writes from NVIDIA's class headers
;;;; ([OPENGPUDOC]) into gen/. This file needs the package alone, so a build whose guest has no NVIDIA GPU can load it
;;;; for the host's card (hostcls.cmake makes the host's forms from the same gen/ files); defmx.lisp, which comes after
;;;; it, adds the guest's engines.

(in-package :dev.gpu.nvgpu)

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; the class tables: "ENGINE/METHOD" -> (index strides fields), fields ((name hi lo (value n) ...) ...).
  ;; ENGINE is an engine of the guest's GPU (:3d), or (:host CLASS): a class of the host's card, by its number. The two
  ;; have keys of their own, so one class number can be the guest's and the host's.
  (defvar *mx-class-methods* (make-hash-table :test 'equal))

  (defun mx-engine-key (engine)
    "the part of a table key that names ENGINE: the guest's engine, or the host's class"
    (cond ((symbolp engine) (symbol-name engine))
          ((and (consp engine) (eq (first engine) :host) (integerp (second engine)) (null (cddr engine)))
           (format nil "HOST-~4,'0X" (second engine)))
          (t (error "~S is no engine and no (:HOST CLASS)" engine))))

  (defun mx-key (engine name) (concatenate 'string (mx-engine-key engine) "/" (symbol-name name)))

  (defun mx-class-register (engine methods)
    (dolist (m methods)
      (setf (gethash (mx-key engine (first m)) *mx-class-methods*) (rest m))))

  (defun mx-method-find (engine name)
    (or (gethash (mx-key engine name) *mx-class-methods*)
        (error "~S has no method ~A in its class table (gen/methods.lisp)" engine name)))

  (defun mx-method-index (engine name &rest idx)
    "the number of method NAME of ENGINE, with the indices IDX of an array method (integers)"
    (destructuring-bind (base strides fields) (mx-method-find engine name)
      (declare (ignore fields))
      (unless (<= (length idx) (length strides))
        (error "~S ~A has ~D indices, not ~D" engine name (length strides) (length idx)))
      (+ base (reduce #'+ (mapcar #'* idx strides)))))

  (defun mx-field-find (engine method field)
    (or (if (keywordp method)
            ;; a descriptor's kind (defmx.lisp): the field's bits in its word
            (destructuring-bind (hi lo strides &rest values) (mx-tex-find method field)
              (declare (ignore strides))
              (list* field (mod hi 32) (mod lo 32) values))
            (find (symbol-name field) (third (mx-method-find engine method))
                  :key (lambda (f) (symbol-name (first f))) :test #'string=))
        (error "~S ~A has no field ~A" engine method field))))

(defmacro define-mx-class (engine class name header &rest methods)
  "a class's methods, as tools/isagen/mx.lisp writes them from NVIDIA's header (the model's :methods, gen/methods.lisp or
   gen/ga10f.lisp); the class's number is the constant +CLASS-<ENGINE>+ (+class-3d+, +class-compute+, +class-i2m+,
   +class-2d+, +class-dma+)"
  (declare (ignore name header))
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (mx-class-register ,engine ',methods))
     (defconstant ,(intern (format nil "+CLASS-~A+" (symbol-name engine)) :dev.gpu.nvgpu) ,class)))

(defmacro define-mx-host-class (class name header &rest methods)
  "the methods of a class of the host's card, in the form of DEFINE-MX-CLASS. MXR, MXF, MXW and MXV read them with
   (:host CLASS) in place of the engine. The guest's table and its +CLASS-<ENGINE>+ stay as they are."
  (declare (ignore name header))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (mx-class-register '(:host ,class) ',methods)))

(defmacro define-mx-extra (engine &rest methods)
  "methods a program sends that the class's header does not name: (name index (strides) fields), as in
   DEFINE-MX-CLASS; each with its source where it is used"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (dolist (m ',methods)
       (when (gethash (mx-key ,engine (first m)) *mx-class-methods*)
         (error "~S ~A is in the class's header already" ,engine (first m))))
     (mx-class-register ,engine ',methods)))

(defmacro mxr (engine name &rest idx)
  "the number of method NAME of ENGINE; IDX are the indices of an array method (forms)"
  (destructuring-bind (base strides fields) (mx-method-find engine name)
    (declare (ignore fields))
    (unless (<= (length idx) (length strides))
      (error "~S ~A has ~D indices, not ~D" engine name (length strides) (length idx)))
    (if (every #'integerp idx)
        (apply #'mx-method-index engine name idx)
        `(+ ,base ,@(mapcar (lambda (x s) `(* ,x ,s)) idx strides)))))

(defmacro mxf (engine method field value)
  "field FIELD of a value of method METHOD"
  (destructuring-bind (hi lo &rest values) (rest (mx-field-find engine method field))
    (declare (ignore values))
    `(ldb (byte ,(+ 1 (- hi lo)) ,lo) ,value)))

(defmacro mxw (engine method &rest fields)
  "a value of METHOD with each (FIELD VALUE) in its place: VALUE a name of the field's values or a number"
  (let ((w 0))
    (dolist (f fields w)
      (destructuring-bind (hi lo &rest values) (rest (mx-field-find engine method (first f)))
        (let ((v (if (integerp (second f))
                     (second f)
                     (or (second (find (symbol-name (second f)) values :key (lambda (x) (symbol-name (first x)))
                                       :test #'string=))
                         (error "~S ~A ~A has no value ~A" engine method (first f) (second f))))))
          (unless (< v (ash 1 (+ 1 (- hi lo)))) (error "~S ~A ~A: ~D does not fit" engine method (first f) v))
          (setq w (dpb v (byte (+ 1 (- hi lo)) lo) w)))))))

(defmacro mxv (engine method field name)
  "the value NAME of field FIELD of method METHOD"
  (let ((v (find (symbol-name name) (cdddr (mx-field-find engine method field))
                 :key (lambda (x) (symbol-name (first x))) :test #'string=)))
    (unless v (error "~S ~A ~A has no value ~A" engine method field name))
    (second v)))

;; the fields of the shader program header (SPH), as tools/isagen/mx.lisp --sph writes them (gen/sph.lisp): KIND (:vtg the
;; vertex, tessellation and geometry programs' type 1, :ps the pixel programs' type 2, of version 3; :vtg4 and :ps4
;; of version 4) and NAME -> (hi lo (stride...) (value n)...), bits of the header's words (20 in version 3, 32 in 4)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *mx-sph-fields* (make-hash-table :test 'equal))
  (defun mx-sph-find (kind name)
    (or (gethash (list (symbol-name kind) (symbol-name name)) *mx-sph-fields*)
        (error "the ~A header has no field ~A (gen/sph.lisp)" kind name)))
  (defun mx-sph-lo (kind name) (second (mx-sph-find kind name))))

(defmacro define-mx-sph (kind header prefix &rest fields)
  "a type of the shader program header's fields, as tools/isagen/mx.lisp --sph writes them from NVIDIA's header (gen/sph.lisp)"
  (declare (ignore header prefix))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (dolist (f ',fields) (setf (gethash (list ,(symbol-name kind) (symbol-name (first f))) *mx-sph-fields*) (rest f)))))

(defmacro mxs (kind words name &rest idx)
  "field NAME (of element IDX of an array field) of a header of KIND in WORDS, a (simple-array (unsigned-byte 32) (N)),
   N the header's words"
  (destructuring-bind (hi lo strides &rest values) (mx-sph-find kind name)
    (declare (ignore values))
    (let ((w (+ 1 (- hi lo))))
      (unless (= (length idx) (length strides)) (error "the SPH field ~A has ~D indices" name (length strides)))
      (if (null strides)
          `(ldb (byte ,w ,(mod lo 32)) (aref ,words ,(floor lo 32)))
          ;; each element in one word: its width divides 32, its place and its stride
          (progn
            (unless (and (= (mod 32 w) 0) (= (mod lo w) 0) (= (mod (first strides) w) 0))
              (error "the SPH field ~A's elements cross words" name))
            `(let ((b (+ ,lo (* ,(first idx) ,(first strides)))))
               (declare (type (unsigned-byte 32) b))
               (logand (ash (aref ,words (ash b -5)) (- (logand b 31))) ,(- (ash 1 w) 1))))))))

(defmacro mxsv (kind name value)
  "the value VALUE of the SPH field NAME of a header of KIND"
  (let ((v (find (symbol-name value) (cdddr (mx-sph-find kind name)) :key (lambda (x) (symbol-name (first x)))
                 :test #'string=)))
    (unless v (error "the SPH field ~A has no value ~A" name value))
    (second v)))

;; the fields of the texture header (TIC) and the sampler (TSC), as tools/isagen/mx.lisp --tex writes them (gen/tex.lisp):
;; KIND (:tic-bl, :tic-pitch, :tic-1d, :tsc) and NAME -> (hi lo () (value n)...), bits of the descriptor's 8 words
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *mx-tex-fields* (make-hash-table :test 'equal))
  (defun mx-tex-find (kind name)
    (or (gethash (list (symbol-name kind) (symbol-name name)) *mx-tex-fields*)
        (error "the ~A descriptor has no field ~A (gen/tex.lisp)" kind name)))
  (defun mx-tex-header-values (name)
    "the ((value n) ...) of field NAME of the block linear texture header"
    (cdddr (mx-tex-find :tic-bl name))))

(defmacro define-mx-tex (kind header prefix &rest fields)
  "a texture header's or the sampler's fields, as tools/isagen/mx.lisp --tex writes them from the class header (gen/tex.lisp)"
  (declare (ignore header prefix))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (dolist (f ',fields) (setf (gethash (list ,(symbol-name kind) (symbol-name (first f))) *mx-tex-fields*) (rest f)))))

(defmacro mxt (kind words name)
  "field NAME of a descriptor of KIND in WORDS, a (simple-array (unsigned-byte 32) (8))"
  (destructuring-bind (hi lo strides &rest values) (mx-tex-find kind name)
    (declare (ignore strides values))
    `(ldb (byte ,(+ 1 (- hi lo)) ,(mod lo 32)) (aref ,words ,(floor lo 32)))))

(defmacro mxtv (kind name value)
  "the value VALUE of the field NAME of a descriptor of KIND"
  (let ((v (find (symbol-name value) (cdddr (mx-tex-find kind name)) :key (lambda (x) (symbol-name (first x)))
                 :test #'string=)))
    (unless v (error "the ~A field ~A has no value ~A" kind name value))
    (second v)))
