;;;; cs.lisp - the command stream instructions (CSF, v10 on) and the job chains (job manager), both ways.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A CSF queue's ring holds 64-bit instructions ([MESAPAN] genxml v10.xml on, "CS ..." structs): the
;;;; opcode is bits 56..63 (the enum "CS Opcode"); the struct of an opcode is the one whose Opcode field
;;;; defaults to it (names can differ: opcode ADD_IMMEDIATE32 is "CS ADD_IMM32"). Some opcodes have several
;;;; structs, told apart by an enum field's default (v11's LOGIC_OP32 by Mode: AND32, XOR32, MOVE_REG32;
;;;; later ones' ARITH_IMM32 by Sub Opcode); one with no such default reads the values none names.
;;;;
;;;;   (mali-cs-forms)                    ((struct opcode keys) ...), the arch's
;;;;   (mali-cs-struct-of word)           compile time: the struct of WORD, or nil
;;;;   (mali-cs-read word)                compile time: (struct (field value) ...), or nil
;;;;   (mali-cs name (field value) ...)   the 64-bit word: constants packed now, forms' low bits put in
;;;;   (mali-cs-decode word)              run time: the index of WORD's struct in (mali-cs-forms), or -1
;;;;   (mali-cs-say index)                writes its name
;;;;
;;;; A job-manager chain is job headers ("Job Header": Type, Index, Dependency 1 and 2, Next, the address of
;;;; the next job's header, 0 ending it) in GPU memory; each job is its header and its payload.
;;;;
;;;;   (mali-jm-chain memory head)        compile time: ((address type index dep1 dep2) ...) following Next
;;;;                                      through MEMORY, ((address . words) ...); a loop is refused
;;;;   (mali-jm-header (field value) ...) the header's words (mali-pack "Job Header")

(in-package :isa.mali)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mali-csf-p (&optional (arch (mali-arch)))
    (mali-enum-p "CS Opcode" arch))

  (defun mali-cs-keys (s arch)
    "struct S's enum fields with a default but its Opcode: ((low width value name) ...)"
    (loop for f in (mali-spec-fields s)
          when (and (getf (nthcdr 4 f) :default) (not (string= (first f) "Opcode")) (mali-enum-p (fourth f) arch))
            collect (list (second f) (1+ (- (third f) (second f)))
                          (mali-enum-value-of (fourth f) (getf (nthcdr 4 f) :default) arch) (first f))))

  (defvar *mali-cs-cache* nil "((arch count . forms) ...): MALI-CS-FORMS made once per arch and table size")

  (defun mali-cs-forms (&optional (arch (mali-arch)))
    (let ((c (assoc arch *mali-cs-cache*)))
      (if (and c (= (second c) (length *mali-structs*)))
          (cddr c)
          (let ((forms (mali-cs-forms-make arch)))
            (push (list* arch (length *mali-structs*) forms) *mali-cs-cache*)
            forms))))

  (defun mali-cs-forms-make (arch)
    "every CS struct of ARCH with its opcode and the fields that tell it from the others of that opcode:
     (struct opcode ((low width value field) ...)). A key is an enum field with a default whose value
     differs among them (or is absent from one: v11's LOGIC_OP32 is AND32, XOR32, MOVE_REG32 ... by Mode).
     The ones with more keys first: one with none reads what no other names."
    (unless (mali-csf-p arch)
      (error "v~D has no command stream frontend (CSF is v10 on): its jobs are job-manager chains" arch))
    (let ((all nil))
      (dolist (s (mali-forms-on :struct arch))
        (let ((op (find "Opcode" (mali-spec-fields s) :key #'first :test #'string=)))
          (when (and op (string= (fourth op) "CS Opcode") (getf (nthcdr 4 op) :default) (= (second op) 56))
            (push (list (first s) (mali-enum-value-of "CS Opcode" (getf (nthcdr 4 op) :default) arch)
                        (mali-cs-keys s arch))
                  all))))
      (setq all (reverse all))
      (let ((out (mapcar (lambda (e)
                           (let ((group (remove-if-not (lambda (o) (= (second o) (second e))) all)))
                             (list (first e) (second e)
                                   (remove-if-not
                                    (lambda (k)
                                      (some (lambda (o) (not (member k (third o) :test #'equal))) group))
                                    (third e)))))
                         all)))
        (stable-sort out #'> :key (lambda (e) (length (third e)))))))

  (defun mali-cs-keys-match-p (keys word)
    (every (lambda (k) (= (ldb (byte (second k) (first k)) word) (third k))) keys))

  (defun mali-cs-index-of (word &optional (arch (mali-arch)))
    (position-if (lambda (f) (and (= (ldb (byte 8 56) word) (second f)) (mali-cs-keys-match-p (third f) word)))
                 (mali-cs-forms arch)))

  (defun mali-cs-struct-of (word &optional (arch (mali-arch)))
    (let ((k (mali-cs-index-of word arch))) (and k (first (nth k (mali-cs-forms arch))))))

  (defun mali-cs-read (word &optional (arch (mali-arch)))
    (let ((s (mali-cs-struct-of word arch)))
      (and s (cons s (mali-unpack s (list (ldb (byte 32 0) word) (ldb (byte 32 32) word)) :arch arch)))))

  (defun mali-jm-chain (memory head &optional (arch (mali-arch)))
    "the jobs from HEAD: ((address type index dep1 dep2) ...)"
    (let ((out nil) (seen nil))
      (loop until (= head 0)
            do (when (member head seen) (error "the job chain loops at ~X" head))
               (push head seen)
               (let ((w (cdr (assoc head memory))))
                 (unless w (error "no job header at ~X (MEMORY has ~{~X~^ ~})" head (mapcar #'car memory)))
                 (let ((f (mali-unpack "Job Header" w :arch arch)))
                   (flet ((v (n) (second (assoc n f :test #'string=))))
                     (push (list head (v "Type") (v "Index") (v "Dependency 1") (v "Dependency 2")) out)
                     (setq head (v "Next"))))))
      (reverse out))))

(defmacro mali-cs (name &rest values)
  "instruction NAME's 64-bit word with VALUES ((field value) ...)"
  (let* ((spec (mali-struct-spec name))
         (consts (remove-if-not (lambda (v) (or (integerp (second v)) (stringp (second v)))) values))
         (forms (remove-if (lambda (v) (or (integerp (second v)) (stringp (second v)))) values))
         (word (mali-pack-bits spec consts (mali-arch) t))
         (terms nil))
    (unless (= (mali-struct-words spec) 2) (error "~A is no command stream instruction (~D words)" name
                                                  (mali-struct-words spec)))
    (dolist (v forms)
      (destructuring-bind (fname lo hi type &rest plist) (mali-field-spec spec (first v))
        (declare (ignore type))
        (when (getf plist :modifier)
          (error "~A.~A has the modifier ~S: give it as a constant" name fname (getf plist :modifier)))
        (setq word (logandc2 word (ash (1- (ash 1 (1+ (- hi lo)))) lo)))
        (push `(ash (ldb (byte ,(1+ (- hi lo)) 0) ,(second v)) ,lo) terms)))
    (if terms `(logior ,word ,@(reverse terms)) word)))

(defmacro mali-jm-header (&rest values)
  `(quote ,(mali-pack "Job Header" values)))

(defstruct mali-cs-state
  (pc 0 :type u64))

(defisa mali-csf :width 64 :endian :little :state mali-cs-state :insn-bytes 8
  :doc "Arm Mali CSF 64-bit command stream instructions (v10+)")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mali-csf-symbol (name)
    (intern (substitute #\- #\Space (string-upcase name)) :isa.mali))

  (defun mali-csf-encoding-string (form)
    "64-bit MSB-first core:definsn encoding string for CSF form (name opcode keys)"
    (let ((s (make-string 64 :initial-element #\-))
          (op (second form)))
      (dotimes (b 8)
        (setf (char s (- 63 (+ 56 b))) (if (logbitp b op) #\1 #\0)))
      (dolist (k (third form) s)
        (destructuring-bind (low width val field) k
          (declare (ignore field))
          (dotimes (b width)
            (setf (char s (- 63 (+ low b))) (if (logbitp b val) #\1 #\0))))))))

(defmacro define-mali-cs-decoder ()
  (when (mali-csf-p)
    (let ((forms (mali-cs-forms)))
      `(progn
         ,@(loop for f in forms
                 collect `(definsn mali-csf ,(mali-csf-symbol (first f)) ,(mali-csf-encoding-string f)
                            (:doc ,(first f))
                            nil))
         (define-decoder mali-cs-decode mali-csf)
         (defun mali-cs-say (index)
           (declare (type (signed-byte 32) index))
           (case index
             ,@(loop for f in forms for k from 0 collect `(,k (host-write-string ,(first f))))
             (otherwise (host-write-string "?")))
           nil)))))

(declaim (notinline mali-cs-say))
(define-mali-cs-decoder)
