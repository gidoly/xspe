;;;; opts.lisp - the reader of the command line's table (optab.lisp, optnames.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The build makes one record of each spelling, sorted by its bytes, so that the run finds an option by halving:
;;;; the longest spelling that the argument starts with, and whose form fits, is the option. An argument that is none
;;;; is looked for again without the "no-" of -fno-, -mno- or -Wno-. The linker's and the assembler's options are
;;;; records of the same table whose spelling starts with '~' and with '%'.
;;;;
;;;; A warning or an error of a class is not given where the option is read: a later option of the same key can take
;;;; it back. What stands at the end is judged by main.lisp (OPT-VERDICT).

(in-package :xcc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +of-none+ 0)
  (defconstant +of-sep+ 1)
  (defconstant +of-both+ 2)
  (defconstant +of-joined+ 3)
  (defconstant +of-maybe+ 4)
  (defconstant +of-long+ 5)
  (defconstant +oc-do+ 0)
  (defconstant +oc-quiet+ 1)
  (defconstant +oc-warn+ 2)
  (defconstant +oc-error+ 3)
  (defconstant +oc-none+ 4 "no such negative")
  (defconstant +oc-bad+ 5 "a value that the option does not have")

  (defun opt-form-code (form name)
    "FORM's number; a spelling that ends in '=' or '-' has its argument joined"
    (let ((c (char name (- (length name) 1))))
      (cond ((and (member form '(nil :long)) (> (length name) 3) (or (char= c #\=) (char= c #\-))) +of-joined+)
            ((null form) +of-none+)
            (t (ecase form (:sep +of-sep+) (:both +of-both+) (:joined +of-joined+) (:maybe +of-maybe+) (:long +of-long+))))))

  (defun opt-class-code (class)
    (ecase class (:do +oc-do+) (:quiet +oc-quiet+) (:warn +oc-warn+) (:error +oc-error+) (:none +oc-none+)))

  (defun opt-stem (name)
    "NAME without the '=' at its end: the key of both forms of an option"
    (let ((n (length name)))
      (if (char= (char name (- n 1)) #\=) (subseq name 0 (- n 1)) name)))

  ;; a record: spelling, form, class, the negative's class, what it does, what the negative does, why, key, link,
  ;; unless, the bits of a warning
  (defun opt-rec (prefix name form class ncls do undo why key link unless bits)
    (list (concatenate 'string prefix name) (opt-form-code form name) class ncls do undo why
          (concatenate 'string prefix key) (if link 1 0) unless bits))

  (defun opt-entry-recs (prefix e)
    "the records of the entry E of a table"
    (destructuring-bind (names form class aliases &key do undo (no :quiet) why key link unless values other doc) e
      (declare (ignore doc))
      (let ((names (if (listp names) names (list names))) (out '()) (ncls (opt-class-code no)))
        (flet ((add (name form key)
                 (push (opt-rec prefix name form
                                (cond ((eq other :warn) +oc-warn+) ((eq other :error) +oc-error+) (other +oc-quiet+)
                                      (values +oc-bad+) (t (opt-class-code class)))
                                ncls do undo why key link unless 0)
                       out)
                 (dolist (v values)
                   (dolist (w (rest v))
                     (push (opt-rec prefix (concatenate 'string name w) nil (opt-class-code (first v)) +oc-none+
                                    (if (eq (first v) :do) do nil) nil why key link unless 0)
                           out)))))
          (let ((first-key (or key (opt-stem (first names)))))
            (dolist (n names) (add n form (or key (opt-stem n))))
            (dolist (a aliases)
              (if (listp a) (add (first a) (second a) first-key) (add a form first-key)))))
        out)))

  (defun opt-table-recs (prefix table)
    (let ((out '()))
      (dolist (e table) (unless (eq (first e) :section) (setq out (append (opt-entry-recs prefix e) out))))
      out))

  (defun opt-feat-closure (name)
    "the features of the option NAME of *opts-feat* and of those it asks for, as a mask"
    (let* ((e (find name *opts-feat* :key #'first :test #'string=)) (m (ash 1 (feat-index (second e)))))
      (dolist (n (cddr e) m) (setq m (logior m (opt-feat-closure n))))))

  (defun opt-feat-recs ()
    (loop for (name feat) in *opts-feat*
          collect (let ((bit (ash 1 (feat-index feat))) (off 0))
                    (dolist (o *opts-feat*)
                      (when (/= (logand bit (opt-feat-closure (first o))) 0)
                        (setq off (logior off (ash 1 (feat-index (second o)))))))
                    (opt-rec "" name nil +oc-do+ +oc-do+ `((feat-on ,(opt-feat-closure name))) `((feat-off ,off))
                             nil name nil nil 0))))

  (defun opt-name-recs (dash names have)
    "a quiet record of each of NAMES after DASH; one that HAVE says is in a table already is that one's"
    (let ((out '()))
      (dolist (n names out)
        (let ((s (concatenate 'string dash n)))
          (unless (member s have :test #'string=)
            (push (opt-rec "" s nil +oc-quiet+ +oc-quiet+ nil nil nil (opt-stem s) nil nil 0) out))))))

  (defun opt-rec< (a b)
    (or (string< (first a) (first b)) (and (string= (first a) (first b)) (< (second a) (second b)))))

  (defparameter *opt-recs*
    (let* ((main (append (opt-table-recs "" *opts-run*) (opt-feat-recs)))
           (warns (loop for (n bits) in *opts-warn*
                        collect (opt-rec "" (concatenate 'string "-W" n) nil +oc-quiet+ +oc-quiet+ nil nil nil
                                         (concatenate 'string "-W" n) nil nil bits)))
           (wnames (mapcar #'first (append warns (remove-if-not (lambda (r) (string= (subseq (first r) 0 2) "-W")) main))))
           (all (append main warns
                        (opt-name-recs "-f" *quiet-f* nil) (opt-name-recs "-m" *quiet-m* nil)
                        (opt-name-recs "-W" *quiet-w* wnames) (opt-name-recs "" *quiet-any* nil)
                        (loop for g in (cons "-g" *debug-g*)
                              collect (opt-rec "" g nil +oc-do+ +oc-none+ '((setf (mn debug-info) 1)) nil nil "-g" nil nil 0))
                        (list (opt-rec "" "-g0" nil +oc-do+ +oc-none+ '((setf (mn debug-info) 0)) nil nil "-g" nil nil 0))
                        (opt-table-recs "~" *opts-ld*) (opt-table-recs "%" *opts-as*)))
           (sorted (sort all #'opt-rec<)))
      (loop for (a b) on sorted
            do (when (and b (string= (first a) (first b)) (= (second a) (second b)))
                 (error "optab.lisp: ~A is there twice" (first a))))
      sorted))

  (defun opt-distinct (f)
    "the distinct values other than NIL of F on the records, in the table's order"
    (let ((out '()))
      (dolist (r *opt-recs* (nreverse out))
        (let ((v (funcall f r))) (when v (setq out (adjoin v out :test #'equal)))))))

  (defparameter *opt-acts* (opt-distinct #'fifth))
  (defparameter *opt-undos* (opt-distinct #'sixth))
  (defparameter *opt-whys* (opt-distinct #'seventh))
  (defparameter *opt-unless* (opt-distinct (lambda (r) (nth 9 r))))
  (defparameter *opt-keys* (sort (opt-distinct #'eighth) #'string<))

  (defun opt-index (v list)
    "1 + the place of V in LIST, 0 for NIL"
    (if v (+ 1 (position v list :test #'equal)) 0))

  (defun opt-blob (strings)
    "(BYTES OFFSETS): the bytes of STRINGS one after the other, and the start of each and the end of the last"
    (let ((bytes '()) (offs (list 0)) (n 0))
      (dolist (s strings (list (nreverse bytes) (nreverse offs)))
        (loop for c across s do (push (char-code c) bytes))
        (setq n (+ n (length s)))
        (push n offs))))

  (defun opt-field (k) (mapcar (lambda (r) (nth k r)) *opt-recs*))

  ;; ---- --help and options.md, as text
  (defun opt-arg-text (form name)
    (let ((f (opt-form-code form name)))
      (cond ((= f +of-sep+) " ARG") ((= f +of-both+) " ARG") ((= f +of-long+) "=ARG") ((= f +of-joined+) "ARG")
            ((= f +of-maybe+) "[ARG]") (t ""))))

  (defun opt-md (s)
    "S with the '|' of a table's cell escaped"
    (let ((out '()))
      (loop for c across s do (when (char= c #\|) (push #\\ out)) (push c out))
      (coerce (nreverse out) 'string)))

  (defun opt-help-text ()
    (let ((out (list (format nil "usage: xcc [options] file...~%Options that xcc acts on (every one: --help=options):~%"))))
      (dolist (e *opts-run*)
        (if (eq (first e) :section)
            (push (format nil "~%~A:~%" (second e)) out)
            (destructuring-bind (names form class aliases &key doc &allow-other-keys) e
              (declare (ignore aliases))
              (when (eq class :do)
                (let* ((n (if (listp names) (first names) names)) (s (concatenate 'string n (opt-arg-text form n))))
                  (push (format nil "  ~A~A~A~%" s
                                (make-string (if (< (length s) 30) (- 30 (length s)) 1) :initial-element #\Space) doc)
                        out))))))
      (apply #'concatenate 'string (nreverse out))))

  (defun opt-class-text (class)
    (ecase class (:do "done") (:quiet "no effect") (:warn "warning") (:error "refused")))

  (defun opt-table-md (table)
    "the rows of TABLE, a heading for each section"
    (let ((out '()))
      (dolist (e table)
        (if (eq (first e) :section)
            (push (format nil "~%## ~A~%~%| Option | Class | Meaning |~%|---|---|---|~%" (second e)) out)
            (destructuring-bind (names form class aliases &key doc why values other &allow-other-keys) e
              (let ((cell '()))
                (dolist (n (if (listp names) names (list names)))
                  (push (format nil "`~A~A`" n (opt-arg-text form n)) cell))
                (dolist (a aliases)
                  (push (if (listp a) (format nil "`~A~A`" (first a) (opt-arg-text (second a) (first a))) (format nil "`~A`" a))
                        cell))
                (setq cell (nreverse cell))
                (push "| " out)
                (loop for (c more) on cell do (push c out) (when more (push ", " out)))
                (push (format nil " | ~A | ~A"
                              (if (and values (/= (length values) 1)) "by value" (opt-class-text (or (and values (not other) (first (first values))) class)))
                              (opt-md doc))
                      out)
                (dolist (v values)
                  (push (format nil "; ~A:" (opt-class-text (first v))) out)
                  (dolist (w (rest v)) (push (format nil " `~A`" w) out)))
                (when other (push (format nil "; any other: ~A" (opt-class-text other)) out))
                (when why (push (format nil " (~A)" (opt-md why)) out))
                (push (format nil " |~%") out)))))
      (nreverse out)))

  (defun opt-names-md (title names dash)
    (let ((out (list (format nil "~%## ~A~%~%" title))) (col 0))
      (dolist (n names)
        (let ((w (concatenate 'string dash n)))
          (when (> (+ col (length w) 3) 118) (push (string #\Newline) out) (setq col 0))
          (when (> col 0) (push " " out) (setq col (+ col 1)))
          (push (format nil "`~A`" w) out)
          (setq col (+ col (length w) 2))))
      (push (string #\Newline) out)
      (nreverse out)))

  (defun opt-md-text ()
    (apply #'concatenate 'string
           (append
            (list (format nil "# xcc's options~%~%Written by `xcc --help=options` from tools/xcc/src/optab.lisp and optnames.lisp: do not edit.~%")
                  (format nil "tools/xcc/README.md, \"The options of GCC and Clang\", says what the classes mean.~%"))
            (opt-table-md *opts-run*)
            (list (format nil "~%## The features of an x86 CPU~%~%Each is done, and so is its `-mno-`: the macros of the feature, and its~%instructions at the link.~%~%"))
            (loop for (n) in *opts-feat* append (list (format nil "`~A`~%" n)))
            (opt-names-md "Debug information: all one in xcc" (cons "-g" *debug-g*) "")
            (opt-table-md *opts-ld*) (opt-table-md *opts-as*)
            (list (format nil "~%## Warnings that xcc gives~%~%"))
            (loop for (n) in *opts-warn* append (list (format nil "`-W~A`~%" n)))
            (opt-names-md "No effect: -f" *quiet-f* "-f")
            (opt-names-md "No effect: -m" *quiet-m* "-m")
            (opt-names-md "No effect: others" *quiet-any* "")
            (opt-names-md "No effect: -W" *quiet-w* "-W"))))

  (defparameter *opt-text* (opt-blob (append *opt-whys* (list (opt-help-text) (opt-md-text)))))
  (defparameter *opt-spells* (opt-blob (opt-field 0))))

(defconstant +nopts+ #.(length *opt-recs*))
(defconstant +nopt-keys+ #.(length *opt-keys*))
(defconstant +opt-longest+ #.(reduce #'max (mapcar #'length (opt-field 0))) "the bytes of the longest spelling")
(defconstant +opt-text-help+ #.(length *opt-whys*) "--help's text in *opt-text*, after the reasons; options.md's is the next")

(defmacro def-opt-array (name bits values)
  "NAME, an array of the BITS-bit numbers of the list VALUES"
  (let ((n (length values)))
    `(progn
       (defparameter ,name (make-array ,n :element-type '(unsigned-byte ,bits) :initial-contents ',values))
       (declaim (type (simple-array (unsigned-byte ,bits) (,n)) ,name)))))

(def-opt-array *os-bytes* 8 #.(first *opt-spells*))
(def-opt-array *os-off* 32 #.(second *opt-spells*))
(def-opt-array *ot-bytes* 8 #.(first *opt-text*))
(def-opt-array *ot-off* 32 #.(second *opt-text*))
(def-opt-array *o-form* 8 #.(opt-field 1))
(def-opt-array *o-class* 8 #.(opt-field 2))
(def-opt-array *o-nclass* 8 #.(opt-field 3))
(def-opt-array *o-act* 32 #.(mapcar (lambda (v) (opt-index v *opt-acts*)) (opt-field 4)))
(def-opt-array *o-undo* 32 #.(mapcar (lambda (v) (opt-index v *opt-undos*)) (opt-field 5)))
(def-opt-array *o-why* 32 #.(mapcar (lambda (v) (opt-index v *opt-whys*)) (opt-field 6)))
(def-opt-array *o-key* 32 #.(mapcar (lambda (v) (- (opt-index v *opt-keys*) 1)) (opt-field 7)))
(def-opt-array *o-link* 8 #.(opt-field 8))
(def-opt-array *o-unless* 8 #.(mapcar (lambda (v) (opt-index v *opt-unless*)) (opt-field 9)))
(def-opt-array *o-bits* 32 #.(opt-field 10))

(defconstant +opt-unk-cap+ 64 "the unknown -Wno- names that are kept for a note")

(defstore op *op*
  ;; the option OPT-FIND found: its record, where its argument is (0 none, #xFFFFFFFF the next, else 1 + the byte
  ;; it starts at), 1 for a negative; a record that lacks its argument (1 + its index)
  (rec) (arg) (neg) (miss)
  ;; the last option of each key that is of the class :warn or :error: its string (0: none), its record and its space
  (pend +nopt-keys+) (prec +nopt-keys+) (pns +nopt-keys+)
  ;; the exit status an option asks for (#xFFFFFFFF: none), the space of the one being read
  (exit) (ns)
  ;; the -Wno- names that xcc does not know
  (nunk) (unk +opt-unk-cap+))
(defaccess op *op*)

(defun opt-at (h ns i)
  "byte I of the argument H in the space NS: 0, or the byte that the space's spellings start with"
  (declare (type (unsigned-byte 32) h ns i))
  (cond
    ((= ns 0) (st-at h i))
    ((= i 0) ns)
    (t (st-at h (- i 1)))))

(defun opt-order (k h ns len)
  "the order of record K's spelling and the first LEN bytes of H -> 0 before, 1 equal, 2 after"
  (declare (type (unsigned-byte 32) k h ns len))
  (let* ((s (aref *os-off* k)) (n (- (aref *os-off* (+ k 1)) s)) (i 0))
    (declare (type (unsigned-byte 32) s n i))
    (loop while (and (< i n) (< i len) (= (aref *os-bytes* (+ s i)) (opt-at h ns i))) do (setq i (+ i 1)))
    (cond ((and (= i n) (= i len)) 1)
          ((= i n) 0)
          ((= i len) 2)
          ((< (aref *os-bytes* (+ s i)) (opt-at h ns i)) 0)
          (t 2))))

(defun opt-find (h ns)
  "the option that the argument H is, in the space NS, into (OP REC) and (OP ARG) -> 1, or 0"
  (declare (type (unsigned-byte 32) h ns))
  (let* ((n (+ (st-length h) (if (= ns 0) 0 1))) (len (min n +opt-longest+)))
    (declare (type (unsigned-byte 32) n len))
    (setf (op miss) 0)
    (loop while (> len 0)
          do (let ((lo 0) (hi +nopts+))
               (declare (type (unsigned-byte 32) lo hi))
               (loop while (< lo hi)
                     do (let ((mid (ash (+ lo hi) -1)))
                          (declare (type (unsigned-byte 32) mid))
                          (if (= (opt-order mid h ns len) 0) (setq lo (+ mid 1)) (setq hi mid))))
               (loop while (and (< lo +nopts+) (= (opt-order lo h ns len) 1))
                     do (let ((f (aref *o-form* lo)) (arg #xFFFFFFFE))
                          (declare (type (unsigned-byte 32) f arg))
                          (cond
                            ((= len n)
                              (cond ((or (= f +of-none+) (= f +of-maybe+)) (setq arg 0))
                                    ((= f +of-joined+) (when (= (op miss) 0) (setf (op miss) (+ lo 1))))
                                    (t (setq arg #xFFFFFFFF))))
                            ((or (= f +of-both+) (= f +of-joined+) (= f +of-maybe+))
                              (setq arg (+ len (if (= ns 0) 1 0))))
                            ((and (= f +of-long+) (= (opt-at h ns len) 61))
                              (setq arg (+ len (if (= ns 0) 2 1)))))
                          (when (/= arg #xFFFFFFFE)
                            (setf (op rec) lo (op arg) arg)
                            (return-from opt-find 1)))
                        (setq lo (+ lo 1))))
             (setq len (- len 1)))
    0))

(defun opt-positive (h)
  "H, which is -fno-X, -mno-X or -Wno-X, as -fX, -mX or -WX -> a string, 0 for another"
  (declare (type (unsigned-byte 32) h))
  (let ((c (st-at h 1)))
    (declare (type (unsigned-byte 32) c))
    (if (and (= (st-at h 0) 45) (or (= c 102) (= c 109) (= c 87)) (= (st-at h 2) 110) (= (st-at h 3) 111) (= (st-at h 4) 45)
             (> (st-length h) 5))
        (let ((b (st-begin)))
          (declare (type (unsigned-byte 32) b))
          (st-byte 45) (st-byte c)
          (loop for k from 5 below (st-length h) do (st-byte (st-at h k)))
          (st-end b))
        0)))

(defun msg-opt-text (k)
  "text K (from 0) of *opt-text* after the message's"
  (declare (type (unsigned-byte 32) k))
  (loop for i from (aref *ot-off* k) below (aref *ot-off* (+ k 1)) do (msg-byte (aref *ot-bytes* i))))

(defun opt-help (which)
  "--help's text (WHICH 0) or options.md's (1), to stdout"
  (declare (type (unsigned-byte 32) which))
  (let ((k (+ +opt-text-help+ which)))
    (declare (type (unsigned-byte 32) k))
    (setf (tx nout) 0)
    (loop for i from (aref *ot-off* k) below (aref *ot-off* (+ k 1)) do (out-byte (aref *ot-bytes* i)))
    (write-out-stdout)))

(defmacro def-opt-acts (fn list)
  "FN K V H JOINED: run the forms K (from 1) of LIST, a parameter of the build; one function each, so that no one
   form is large"
  (let ((names (loop for f in (symbol-value list) for i from 1 collect (intern (format nil "~A-~D" (symbol-name fn) i)))))
    `(progn
       ,@(loop for forms in (symbol-value list) for name in names
               collect `(defun ,name (v h joined)
                          (declare (type (unsigned-byte 32) v h joined) (ignorable v h joined))
                          (macrolet ((stop (n) `(setf (op exit) ,n)))
                            ,@forms)
                          0))
       (defun ,fn (k v h joined)
         (declare (type (unsigned-byte 32) k v h joined))
         (case k ,@(loop for name in names for i from 1 collect `((,i) (,name v h joined))) (t 0))))))

(defmacro def-opt-unless ()
  "OPT-UNLESS-P K: does the condition K (from 1) of a record hold, so that its class does not"
  `(defun opt-unless-p (k)
     (declare (type (unsigned-byte 32) k))
     (case k ,@(loop for f in *opt-unless* for i from 1 collect `((,i) (if ,f 1 0))) (t 0))))
