;;;; emit.lisp - building SPIR-V modules at run time: sections, ids, instruction words.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The run-time recompiler writes SPIR-V as u32 words. An SPV-MODULE holds
;;;; one fixed-size word buffer per section of the module's logical layout,
;;;; so instructions can be written in any order and still come out in the
;;;; order the specification requires; SPV-FINISH writes the header and the
;;;; sections into one buffer. Everything here that runs is static Lisp: the
;;;; grammar is consulted while the macros expand.
;;;;
;;;;   (let ((m (make-spv-module)))
;;;;     (spv-op m OpCapability 'Shader)
;;;;     (let* ((u32 (spv-op m OpTypeInt :new 32 0))
;;;;            (one (spv-op m OpConstant u32 :new 1)))
;;;;       (spv-op m OpDecorate one 'SpecId 7)   ; an enumerant and its parameter
;;;;       ...)
;;;;     (spv-finish m out #x00010300))
;;;;
;;;; SPV-OP checks the operands against the grammar at expansion time:
;;;;   ids, LiteralInteger, LiteralFloat  a form giving the u32 word
;;;;   :new for the IdResult              allocate an id: SPV-OP returns it
;;;;   LiteralString                      a literal string (encoded now)
;;;;   an enumerant kind                  'Name (or '(A B) for a BitEnum):
;;;;                                      the value now, and its parameters
;;;;                                      follow; or a form giving the word
;;;;   LiteralContextDependentNumber      a form (one word), or (:u64 form)
;;;; SPV-OP returns the instruction's result id, or 0 if it has none.

(in-package :isa.spirv)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; (key capacity-in-words), in module order
  (defparameter *spv-sections*
    '((:cap 64) (:ext 64) (:import 16) (:model 4) (:entry 256) (:mode 256)
      (:debug 4096) (:annot 32768) (:types 32768) (:code 524288)))

  (defun spv-sec-sym (key suffix)
    (intern (concatenate 'string "SPVM-" (symbol-name key) suffix) :isa.spirv))

  (defun spv-put-sym (key)
    (intern (concatenate 'string "SPV-PUT-" (symbol-name key)) :isa.spirv))

  (defun spv-sec-cap (key)
    (or (second (assoc key *spv-sections*)) (error "unknown SPIR-V section ~S" key)))

  (defun spv-total-words ()
    (+ 5 (reduce #'+ (mapcar #'second *spv-sections*) :initial-value 0))))

(defmacro define-spv-module ()
  `(progn
     (defstruct (spv-module (:conc-name spvm-))
       ,@(mapcan (lambda (s)
                   (let ((name (intern (symbol-name (first s)))) (cap (second s)))
                     `((,name (make-array ,cap :element-type '(unsigned-byte 32) :initial-element 0)
                              :type (simple-array (unsigned-byte 32) (,cap)))
                       (,(intern (concatenate 'string (symbol-name (first s)) "-N")) 0
                        :type (unsigned-byte 32)))))
                 *spv-sections*)
       (bound 1 :type (unsigned-byte 32))
       ;; cached TCS/TES gl_PerVertex interface block variables (input, output) and emitted capability bits
       (pv-in 0 :type (unsigned-byte 32))
       (pv-out 0 :type (unsigned-byte 32))
       (pv-caps 0 :type (unsigned-byte 8))
       ;; set when a section was full: the module is then incomplete
       (overflow 0 :type (unsigned-byte 1)))
     ,@(mapcar (lambda (s)
                 (let ((fn (spv-put-sym (first s)))
                       (arr (spv-sec-sym (first s) ""))
                       (n (spv-sec-sym (first s) "-N"))
                       (cap (second s)))
                   `(defun ,fn (m word)
                      (declare (type spv-module m) (type (unsigned-byte 32) word))
                      (let ((i (,n m)))
                        (declare (type (unsigned-byte 32) i))
                        (if (< i ,cap)
                            (progn (setf (aref (,arr m) i) word)
                                   (setf (,n m) (+ i 1)))
                            (setf (spvm-overflow m) 1)))
                      nil)))
               *spv-sections*)))

(define-spv-module)

(defmacro spv-words-capacity () (spv-total-words))

(defun make-spv-words ()
  "A buffer for SPV-FINISH"
  (make-array (spv-words-capacity) :element-type '(unsigned-byte 32) :initial-element 0))

(defun spv-id (m)
  "A new result id"
  (declare (type spv-module m))
  (let ((id (spvm-bound m)))
    (setf (spvm-bound m) (1+ id))
    id))

;; (spv-put m :section word): append a word to a section
(defmacro spv-put (m sec word)
  `(,(spv-put-sym sec) ,m ,(if (integerp word) (ldb (byte 32 0) word) `(ldb (byte 32 0) ,word))))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun spv-string-words-of (s)
    "The words of the literal string S: UTF-8 (ASCII here), NUL-terminated,
     little-endian within each word, zero-padded"
    (let ((words nil) (n (length s)))
      (loop for i from 0 to n by 4
            do (let ((w 0))
                 (loop for k below 4
                       for j = (+ i k)
                       when (< j n) do (setq w (logior w (ash (char-code (char s j)) (* 8 k)))))
                 (push w words)))
      (nreverse words)))

  (defun spv-section-of (inst)
    (let ((name (spvi-name inst)) (class (spvi-class inst)))
      (cond ((string= name "OpCapability") :cap)
            ((string= name "OpExtension") :ext)
            ((string= name "OpExtInstImport") :import)
            ((string= name "OpMemoryModel") :model)
            ((string= name "OpEntryPoint") :entry)
            ((member name '("OpExecutionMode" "OpExecutionModeId") :test #'string=) :mode)
            ((member name '("OpVariable" "OpUndef" "OpLine" "OpNoLine") :test #'string=)
             (error "~A belongs to more than one section: use SPV-OP-IN" name))
            ((string= class "Debug") :debug)
            ((string= class "Annotation") :annot)
            ((member class '("Type-Declaration" "Constant-Creation") :test #'string=) :types)
            (t :code))))

  (defun spv-quoted-p (x) (and (consp x) (eq (car x) 'quote)))

  (defun spv-operand-words (kind arg rest inst)
    "-> the word forms of ARG for an operand of KIND, the remaining args
     (an enumerant's parameters are taken from REST)"
    (let ((k (spv-find-kind kind nil)))
      (cond
        ((string= kind "LiteralString")
         (unless (stringp arg)
           (error "~A: a LiteralString operand must be a literal string, not ~S" (spvi-name inst) arg))
         (values (spv-string-words-of arg) rest))
        ((and (consp arg) (eq (car arg) :u64))
         (values (list `(ldb (byte 32 0) ,(second arg)) `(ldb (byte 32 32) ,(second arg))) rest))
        ((and k (member (spvk-category k) '(:value-enum :bit-enum)))
         (if (spv-quoted-p arg)
             (let* ((names (if (listp (second arg)) (second arg) (list (second arg))))
                    (words (list (spv-enum-value kind names))))
               ;; the parameters of each enumerant, in order
               (dolist (n names)
                 (dolist (p (spve-params (spv-find-enum kind n)))
                   (when (null rest)
                     (error "~A: ~A wants its parameters" (spvi-name inst) n))
                   (multiple-value-bind (ws r) (spv-operand-words (first p) (car rest) (cdr rest) inst)
                     (setq words (append words ws) rest r))))
               (values words rest))
             (values (list arg) rest)))
        ((and k (eq (spvk-category k) :composite))
         ;; a pair: one argument per base
         (let ((words nil) (args (cons arg rest)))
           (dolist (b (spvk-bases k))
             (when (null args) (error "~A: ~A wants ~D arguments" (spvi-name inst) kind (length (spvk-bases k))))
             (multiple-value-bind (ws r) (spv-operand-words b (car args) (cdr args) inst)
               (setq words (append words ws) args r)))
           (values words args)))
        (t (values (list arg) rest)))))

  (defun spv-encode-args (inst args)
    "-> the operand word forms, the IdResult argument (or nil)"
    (let ((words nil) (result nil))
      (dolist (op (spvi-operands inst))
        (let ((kind (first op)) (q (third op)))
          (flet ((one ()
                   (when (string= kind "IdResult") (setq result (car args)))
                   (multiple-value-bind (ws r) (spv-operand-words kind (car args) (cdr args) inst)
                     (setq words (append words ws) args r))))
            (cond ((eq q :*) (loop while args do (one)))
                  ((eq q :?) (when args (one)))
                  ((null args)
                   (error "~A: missing operand ~A~@[ (~A)~]" (spvi-name inst) kind (second op)))
                  (t (one))))))
      (when args (error "~A: ~D argument(s) too many: ~S" (spvi-name inst) (length args) args))
      (values words result))))

;; (spv-op-in m :section OpName args...)
;; Operand expressions are evaluated first, in order, before any word of the
;; instruction is written: an operand may itself emit an instruction, as in
;; (spv-op m OpStore p (spv-op m OpLoad ty :new q)).
(defmacro spv-op-in (m sec op &rest args)
  (let* ((inst (spv-find-inst op))
         (newp (member :new args))
         (mm (if (symbolp m) m (gensym "M")))
         (id (when newp (gensym "ID")))
         (temps nil)
         (args (mapcar (lambda (a)
                         (flet ((hoist (form)
                                  (let ((g (gensym "OPND"))) (push (list g form) temps) g)))
                           (cond ((eq a :new) id)
                                 ((or (atom a) (spv-quoted-p a)) a)
                                 ((eq (car a) :u64)
                                  (if (atom (second a)) a (list :u64 (hoist (second a)))))
                                 (t (hoist a)))))
                       args)))
    (multiple-value-bind (words result) (spv-encode-args inst args)
      (let* ((put (spv-put-sym sec))
             (hdr (logior (ash (1+ (length words)) 16) (spvi-opcode inst)))
             (binds (append (unless (symbolp m) `((,mm ,m)))
                            (reverse temps)
                            (and newp `((,id (spv-id ,mm))))))
             (body `((,put ,mm ,hdr)
                     ,@(mapcar (lambda (w)
                                 `(,put ,mm ,(if (integerp w) (ldb (byte 32 0) w) `(ldb (byte 32 0) ,w))))
                               words)
                     ,(or result 0))))
        (if binds `(let* ,binds ,@body) `(progn ,@body))))))

;; (spv-op m OpName args...): in the section the instruction belongs to
(defmacro spv-op (m op &rest args)
  `(spv-op-in ,m ,(spv-section-of (spv-find-inst op)) ,op ,@args))

;; Instructions of a length known only at run time:
;;   (let ((at (spv-open m :code OpPhi)))
;;     (spv-put m :code type) ... (spv-close m :code at))
(defmacro spv-open (m sec op)
  (let ((mm (gensym "M")) (at (gensym "AT")))
    `(let* ((,mm ,m) (,at (,(spv-sec-sym sec "-N") ,mm)))
       (spv-put ,mm ,sec ,(spvi-opcode (spv-find-inst op)))
       ,at)))

(defmacro spv-close (m sec at)
  (let ((mm (gensym "M")) (a (gensym "A")) (arr (spv-sec-sym sec "")) (n (spv-sec-sym sec "-N")))
    `(let* ((,mm ,m) (,a ,at))
       (when (< ,a ,(spv-sec-cap sec))
         (setf (aref (,arr ,mm) ,a)
               (logior (ash (- (,n ,mm) ,a) 16) (ldb (byte 16 0) (aref (,arr ,mm) ,a)))))
       nil)))

;; (spv-finish m out version) -> the number of words written to OUT (a
;; MAKE-SPV-WORDS buffer): the header, then every section. VERSION is
;; #x00MMmm00 (#x00010300 for SPIR-V 1.3). 0 if a section overflowed.
(defmacro define-spv-finish ()
  `(defun spv-finish (m out version)
     (declare (type spv-module m)
              (type (simple-array (unsigned-byte 32) (,(spv-total-words))) out)
              (type (unsigned-byte 32) version))
     (setf (aref out 0) ,(getf *spv-grammar* :magic)
           (aref out 1) version
           (aref out 2) 0             ; generator: none registered
           (aref out 3) (spvm-bound m)
           (aref out 4) 0)            ; schema
     (let ((n 5))
       (declare (type (unsigned-byte 32) n))
       ,@(mapcar (lambda (s)
                   (let ((arr (spv-sec-sym (first s) "")) (cnt (spv-sec-sym (first s) "-N")))
                     `(dotimes (i (,cnt m))
                        (setf (aref out n) (aref (,arr m) i))
                        (setq n (1+ n)))))
                 *spv-sections*)
       (if (= (spvm-overflow m) 1) 0 n))))

(define-spv-finish)

(defun spv-ssbo-ptr-type (m t-u32 sc block-dec ro)
  "Emit decorated u32[] storage-buffer struct and pointer type in M -> OpTypePointer id."
  (declare (type spv-module m) (type (unsigned-byte 32) t-u32 sc block-dec ro))
  (let* ((rt (spv-op m OpTypeRuntimeArray :new t-u32))
         (st (spv-op m OpTypeStruct :new rt))
         (p (spv-op m OpTypePointer :new sc st)))
    (declare (type (unsigned-byte 32) rt st p))
    (spv-op m OpDecorate rt 'ArrayStride 4)
    (spv-op m OpMemberDecorate st 0 'Offset 0)
    (when (/= ro 0) (spv-op m OpMemberDecorate st 0 'NonWritable))
    (spv-op m OpDecorate st block-dec)
    p))

(defun spv-ssbo-var (m ptr-ty sc dset dbind)
  "Emit a storage-buffer OpVariable of PTR-TY in M with DescriptorSet DSET and Binding DBIND -> variable id."
  (declare (type spv-module m) (type (unsigned-byte 32) ptr-ty sc dset dbind))
  (let ((v (spv-op-in m :types OpVariable ptr-ty :new sc)))
    (declare (type (unsigned-byte 32) v))
    (spv-op m OpDecorate v 'DescriptorSet dset)
    (spv-op m OpDecorate v 'Binding dbind)
    v))

(defun spv-clamped-load (m t-u32 t-bool p-sb-u32 v dw len zero)
  "Emit bounds-clamped u32 load from storage buffer V at dword index DW against LEN, returning ZERO past LEN."
  (declare (type spv-module m) (type (unsigned-byte 32) t-u32 t-bool p-sb-u32 v dw len zero))
  (let* ((in (spv-op m OpULessThan t-bool :new dw len))
         (at (spv-op m OpSelect t-u32 :new in dw zero))
         (ptr (spv-op m OpAccessChain p-sb-u32 :new v zero at))
         (val (spv-op m OpLoad t-u32 :new ptr)))
    (declare (type (unsigned-byte 32) in at ptr val))
    (spv-op m OpSelect t-u32 :new in val zero)))

(defun spv-priv-array-var (m t-u32 n-id)
  "Emit zero-initialized Private u32[N-ID] OpVariable in M -> variable id."
  (declare (type spv-module m) (type (unsigned-byte 32) t-u32 n-id))
  (let* ((ar (spv-op m OpTypeArray :new t-u32 n-id))
         (pt (spv-op m OpTypePointer :new 'Private ar))
         (z (spv-op m OpConstantNull ar :new)))
    (declare (type (unsigned-byte 32) ar pt z))
    (spv-op-in m :types OpVariable pt :new 'Private z)))

(defun spv-const-array-var (m t-u32 n-id n ids)
  "Emit Private u32[N] OpVariable initialized by OpConstantComposite of IDS[0..N-1] -> variable id."
  (declare (type spv-module m) (type (unsigned-byte 32) t-u32 n-id n)
           (type (simple-array (unsigned-byte 32) (1024)) ids))
  (let* ((ar (spv-op m OpTypeArray :new t-u32 n-id))
         (pt (spv-op m OpTypePointer :new 'Private ar))
         (cid (spv-id m))
         (at (spv-open m :types OpConstantComposite)))
    (declare (type (unsigned-byte 32) ar pt cid at))
    (spv-put m :types ar)
    (spv-put m :types cid)
    (dotimes (k n) (spv-put m :types (aref ids k)))
    (spv-close m :types at)
    (spv-op-in m :types OpVariable pt :new 'Private cid)))
