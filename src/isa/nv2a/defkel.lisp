;;;; defkel.lisp - the Kelvin class as an ISA: DEFMETHOD-KEL, the method table, enumerants.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A method is the NV2A's instruction: the pusher (pfifo.lisp) writes a 32-bit
;;;; value to a method address of the class bound to a subchannel. The Kelvin
;;;; class's (NV097, the 3D class) methods are given as effects on the abstract
;;;; graphics state (src/core/gfx.lisp), as src/isa/rsx/defrsx.lisp gives the
;;;; RSX's:
;;;;
;;;;   (defmethod-kel NV097_SET_DEPTH_FUNC #x354 (value)
;;;;     (setf (gs depth compare) (kel->gfx compare-op value)))
;;;;
;;;;   (defmethod-kel NV097_SET_VERTEX_DATA_ARRAY_FORMAT (#x1760 16 4) (value i) ...)
;;;;
;;;; * NAME is the method's name as [ENVYTOOLS] and [XEMU] spell it (NV097_...).
;;;; * ADDRESS is the byte address in the class's 8 KiB method space, or (BASE
;;;;   COUNT STRIDE) for an arrayed method; STRIDE is a power of two.
;;;; * The body sees NV2A (the machine, state.lisp) and GFX (its abstract state,
;;;;   for GS). (kreg NAME [i]) reads a method's register as last written: every
;;;;   write is stored before the body runs.
;;;; * DEFINE-KEL-REGISTERS names methods that only store their value.
;;;;   DEFINE-KEL-UNRUN names methods that act on the hardware but that this area
;;;;   does not describe: each is counted and said by name one time.
;;;; * DEFKEL-DERIVE gives a helper that derives abstract fields from several
;;;;   registers; its writes count as those of each method that calls it.
;;;;
;;;; KEL-SEM-BODY returns a method's recorded body, KEL-WRITES the (group field)
;;;; pairs it assigns, for a matcher. The dispatcher (dispatch.lisp) is
;;;; generated from the table.

(in-package :isa.nv2a)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defstruct (kel-method-info (:conc-name kmi-))
    name base count stride params body doc fn writes unrun)

  (defvar *kel-methods* nil "every method, in definition order")
  (defvar *kel-helpers* nil "((name . writes) ...): the DEFKEL-DERIVE helpers")
  (defvar *kel-enum-maps* nil "((kind (value . code) ...) ...)")

  (defun kel-find-method (name &optional (errorp t))
    (or (find (string name) *kel-methods* :key (lambda (m) (symbol-name (kmi-name m))) :test #'string=)
        (and errorp (error "no Kelvin method ~A" name))))

  (defun kel-method-at (address)
    "the method that ADDRESS (a byte address) belongs to, and the element index; or nil"
    (dolist (m *kel-methods* nil)
      (let ((d (- address (kmi-base m))))
        (when (and (>= d 0) (< d (* (kmi-count m) (kmi-stride m))) (= (mod d (kmi-stride m)) 0))
          (return (values m (floor d (kmi-stride m))))))))

  (defun kel-word-index (m i)
    (+ (ash (kmi-base m) -2) (* i (ash (kmi-stride m) -2))))

  (defun kel-collect-writes (body)
    (let ((out (reverse (gfx-collect-writes body))))
      (labels ((walk (x)
                 (when (consp x)
                   (let ((h (and (symbolp (car x)) (assoc (car x) *kel-helpers*))))
                     (when h (dolist (w (cdr h)) (pushnew w out :test #'equal))))
                   (mapc #'walk x))))
        (walk body))
      (reverse out)))

  (defun kel-register-method (name base count stride params body doc fn &optional unrun)
    (unless (and (integerp base) (= (mod base 4) 0) (< base #x2000))
      (error "~A: ~S is not a Kelvin method address" name base))
    (unless (and (integerp stride) (>= stride 4) (= (logcount stride) 1))
      (error "~A: the stride ~S is not a power of two" name stride))
    (unless (<= (+ base (* (- count 1) stride)) #x1FFC)
      (error "~A: elements beyond the method space" name))
    (dotimes (i count)
      (let ((m (kel-method-at (+ base (* i stride)))))
        (when (and m (not (string= (symbol-name (kmi-name m)) (symbol-name name))))
          (error "~A overlaps ~A at ~X" name (kmi-name m) (+ base (* i stride))))))
    (let ((m (make-kel-method-info :name name :base base :count count :stride stride :params params
                                   :body body :doc doc :fn fn :writes (kel-collect-writes body) :unrun unrun))
          (old (kel-find-method name nil)))
      (setq *kel-methods* (if old (substitute m old *kel-methods*) (append *kel-methods* (list m))))
      m))

  (defun kel-fn-name (name)
    (intern (concatenate 'string "KEL/" (symbol-name name)) :isa.nv2a))

  (defun kel-address-spec (address)
    (if (consp address)
        (destructuring-bind (base &optional (count 1) (stride 4)) address (list base count stride))
        (list address 1 4))))

(defun kel-sem-body (name)
  "the semantics of method NAME as DEFMETHOD-KEL recorded it: (params . body)"
  (let ((m (kel-find-method name))) (cons (kmi-params m) (kmi-body m))))

(defun kel-writes (name)
  "the (group field) pairs of the abstract state that method NAME assigns"
  (kmi-writes (kel-find-method name)))

(defmacro kreg (name &optional (i 0))
  "the register of Kelvin method NAME (element I) of the machine NV2A: a place"
  (let ((m (kel-find-method name)))
    `(aref (nv2a-kelvin nv2a)
           ,(if (integerp i)
                (progn (unless (< -1 i (kmi-count m)) (error "~A has no element ~D" name i))
                       (kel-word-index m i))
                `(+ ,(ash (kmi-base m) -2) (* ,i ,(ash (kmi-stride m) -2)))))))

(defmacro kreg-f (name &optional (i 0))
  "the register of Kelvin method NAME as a single float (its bits)"
  `(bits-f32 (kreg ,name ,i)))

(defmacro defmethod-kel (name address params &body body)
  (destructuring-bind (base count stride) (kel-address-spec address)
    (let* ((doc (and (stringp (car body)) (cdr body) (pop body)))
           (fn (kel-fn-name name))
           (value (first params))
           (index (or (second params) (intern "INDEX" :isa.nv2a))))
      (when (and (> count 1) (null (second params)))
        (error "~A is arrayed: name its index" name))
      `(progn
         (eval-when (:compile-toplevel :load-toplevel :execute)
           (kel-register-method ',name ,base ,count ,stride ',params ',body ,doc ',fn))
         (defun ,fn (nv2a ,value ,index)
           ,@(and doc (list doc))
           (declare (type nv2a nv2a) (type u32 ,value) (type u16 ,index) (ignorable nv2a ,value ,index))
           (let ((gfx (nv2a-gfx nv2a)))
             (declare (ignorable gfx))
             ,@body)
           nil)
         ',name))))

(defmacro defmethods-kel (methods params &body body)
  "one body for several methods: METHODS is ((name address) ...)"
  `(progn ,@(mapcar (lambda (m) `(defmethod-kel ,(first m) ,(second m) ,params ,@body)) methods)))

(defmacro define-kel-registers (&rest methods)
  "methods that only store their value: (name address [doc]) ..."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     ,@(mapcar (lambda (m)
                 (destructuring-bind (base count stride) (kel-address-spec (second m))
                   `(kel-register-method ',(first m) ,base ,count ,stride nil nil ,(third m) nil)))
               methods)))

(defmacro define-kel-unrun (&rest methods)
  "methods that act on the hardware but are not described: (name address) ... Each write is stored,
   counted, and the method's name said one time"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     ,@(mapcar (lambda (m)
                 (destructuring-bind (base count stride) (kel-address-spec (second m))
                   `(kel-register-method ',(first m) ,base ,count ,stride nil nil nil nil t)))
               methods)))

(defmacro defkel-derive (name params &body body)
  "a helper that derives abstract state from registers, shared by methods: (NAME nv2a args...)"
  (let ((doc (and (stringp (car body)) (cdr body) (pop body))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *kel-helpers* (cons (cons ',name (kel-collect-writes ',body))
                                   (remove ',name *kel-helpers* :key #'car))))
       (defun ,name (nv2a ,@(mapcar #'first params))
         ,@(and doc (list doc))
         (declare (type nv2a nv2a) ,@(mapcar (lambda (p) `(type ,(second p) ,(first p))) params))
         (let ((gfx (nv2a-gfx nv2a)))
           (declare (ignorable gfx))
           ,@body)
         nil))))

;;; ---- Kelvin enumerants -> canonical codes --------------------------------------------------------

(defmacro define-kel-enum (kind &rest pairs)
  "(define-kel-enum kind (name kelvin-value...) ...): the Kelvin values of each canonical enumerant"
  (let ((map nil))
    (dolist (p pairs)
      (let ((code (gfx-enum-code kind (first p))))
        (dolist (v (rest p)) (push (cons v code) map))))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *kel-enum-maps* (cons '(,kind ,@(nreverse map)) (remove ',kind *kel-enum-maps* :key #'car)))
       ',kind)))

(defmacro kel->gfx (kind x)
  "the canonical code of the Kelvin value X of enumeration KIND (0 for a value Kelvin does not define)"
  (let ((m (or (cdr (assoc (symbol-name kind) *kel-enum-maps* :key #'symbol-name :test #'string=))
               (error "no Kelvin map for ~S" kind))))
    `(case ,x ,@(mapcar (lambda (p) `(,(car p) ,(cdr p))) m) (otherwise 0))))

;; [XEMU] nv2a_regs.h: Kelvin takes GL's values
(define-kel-enum topology
  (point-list 1) (line-list 2) (line-loop 3) (line-strip 4) (triangle-list 5) (triangle-strip 6)
  (triangle-fan 7) (quad-list 8) (quad-strip 9) (polygon 10))
(define-kel-enum compare-op
  (never #x200) (less #x201) (equal #x202) (less-or-equal #x203) (greater #x204) (not-equal #x205)
  (greater-or-equal #x206) (always #x207))
(define-kel-enum stencil-op
  (zero 0) (keep #x1E00) (replace #x1E01) (increment-and-clamp #x1E02) (decrement-and-clamp #x1E03)
  (invert #x150A) (increment-and-wrap #x8507) (decrement-and-wrap #x8508))
(define-kel-enum blend-factor
  (zero 0) (one 1) (src-color #x300) (one-minus-src-color #x301) (src-alpha #x302)
  (one-minus-src-alpha #x303) (dst-alpha #x304) (one-minus-dst-alpha #x305) (dst-color #x306)
  (one-minus-dst-color #x307) (src-alpha-saturate #x308) (constant-color #x8001)
  (one-minus-constant-color #x8002) (constant-alpha #x8003) (one-minus-constant-alpha #x8004))
(define-kel-enum blend-op
  (add #x8006) (min #x8007) (max #x8008) (subtract #x800A) (reverse-subtract #x800B)
  (reverse-subtract-signed #xF005) (add-signed #xF006))
(define-kel-enum logic-op
  (clear #x1500) (and #x1501) (and-reverse #x1502) (copy #x1503) (and-inverted #x1504) (no-op #x1505)
  (xor #x1506) (or #x1507) (nor #x1508) (equivalent #x1509) (invert #x150A) (or-reverse #x150B)
  (copy-inverted #x150C) (or-inverted #x150D) (nand #x150E) (set #x150F))
(define-kel-enum cull-mode (front #x404) (back #x405) (front-and-back #x408))
(define-kel-enum front-face (clockwise #x900) (counter-clockwise #x901))
(define-kel-enum polygon-mode (point #x1B00) (line #x1B01) (fill #x1B02))
(define-kel-enum shade-model (flat #x1D00) (smooth #x1D01))
;; SET_TEXTURE_ADDRESS: 1 wrap, 2 mirror, 3 clamp to edge, 4 border, 5 clamp (GL's CLAMP)
(define-kel-enum address-mode (repeat 1) (mirrored-repeat 2) (clamp-to-edge 3) (clamp-to-border 4) (clamp 5))

;;; ---- refusals ------------------------------------------------------------------------------------

(declaim (notinline nv2a-log-kel-refuse))
(defun nv2a-log-kel-refuse (method what)
  "sink for KEL-REFUSE messages (a machine with a worker thread may defer this to the main thread)"
  (declare (type u32 method) (type string what) (ignorable method))
  (host-write-string "nv2a: ") (host-write-string what) (host-write-string " is refused: counted")
  (host-newline)
  nil)

(defun kel-refuse (nv2a method what)
  "METHOD's value means what this area does not describe: counted, WHAT said the first time"
  (declare (type nv2a nv2a) (type u32 method) (type string what))
  (setf (nv2a-refused nv2a) (wrap 64 (+ (nv2a-refused nv2a) 1)))
  (let ((k (logand (ash method -2) 2047)))
    (when (= (aref (nv2a-said nv2a) k) 0)
      (setf (aref (nv2a-said nv2a) k) 1)
      (nv2a-log-kel-refuse method what)))
  nil)
