;;;; sm53low.lisp - SM53's generated translator lowered to C (lower_sm53spv): its modules' sizes and hashes, and what it refuses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The programs of sm53xl.lisp translated in the test harness and as a
;;;; stage with no harness, one of them with MaximallyReconvergesKHR, then
;;;; programs the translator refuses, one for each reason it can give here:
;;;; a branch out of the program (flow), an EXIT under a predicate that
;;;; runs on past the last word and no EXIT before the last word (open), a
;;;; constant word past the uniform range, an instruction with no plan for
;;;; its fields, an instruction outside the translator's names (unlisted),
;;;; a float instruction with no plan under mle's policy (MUFU,
;;;; an approximation; FFMA in a directed rounding, step 9's Q3), JMP
;;;; (flow: not described), a BRX whose register comes from the inputs
;;;; (brx), a SYNC with no token and a push past the stack's size (crs), a
;;;; target from a constant buffer (trap), and a word that no encoding
;;;; matches. Then KIL's programs in the harness, as a vertex stage (refused:
;;;; flow) and as a fragment stage (HARNESS 4), SM53XLA's programs (hle's
;;;; policy), and SM53XLF's (the fused hosts: FFMA as OpFmaKHR). Prints each module's
;;;; word count, why it failed (0: it did not) and at which word, the float
;;;; environment it took (ENV, its place in the host list), if it has float
;;;; instructions (FLOATS), how many instructions it relaxed (RELAXED),
;;;; which fallback it took (0: none, 2: an irreducible graph, 5: a dynamic
;;;; stack), and an FNV-1a hash of its words; evaluated, (MAIN) prints the
;;;; same.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun low-xl-programs ()
    "(name harness . items): the tests' programs, then the refused ones, then KIL's (in the harness, as a
     vertex stage and as a fragment stage: harness 4), then SM53XLA's (harness 2), then SM53XLF's (harness 3)"
    (append (mapcar (lambda (p) (list* (car p) 1 (cdr p))) (xl-programs))
            (mapcar (lambda (p) (list* (concatenate 'string (car p) "-stage") 0 (cdr p))) (xl-programs))
            (list (list* "flow" 1 '((mov32i :rd 1 :imm32 1) (bra :target 8) (exit)))
                  (list* "end" 1 '((mov32i :rd 1 :imm32 1) (exit :pred 0)))
                  (list* "open" 1 '((mov32i :rd 1 :imm32 1) (iadd-r :rd 2 :ra 1 :rb 1)))
                  (list* "range" 1 '((mov-c :rd 1 :cbuf-bank 0 :cbuf-offset 5000 :mask 15) (exit)))
                  (list* "plan" 1 '((iadd-r :rd 1 :ra 2 :rb 3 :avg 1 :x 1 :cc 1) (exit)))
                  (list* "unlisted" 1 '((bfe-r :rd 1 :ra 2 :rb 3) (exit)))
                  (list* "mufu-exact" 1 '((mufu :rd 1 :ra 2 :fn 3) (exit)))
                  (list* "ffma-rz" 1 '((ffma-r :rd 1 :ra 2 :rb 3 :rc 4 :rnd 3) (exit)))
                  (list* "jmp" 1 '((jmp :addr 0) (exit)))
                  (list* "brx-unknown" 1 '(:s (brx :ra 9 :target (:to :s)) (exit)))
                  (list* "crs" 1 '((sync) (exit)))
                  (list* "crs-deep" 1 (append (loop repeat 17 collect '(ssy :target (:to :e))) '(:e (exit))))
                  (list* "trap" 1 '((bra :target 0 :cbuf-form 1) (exit))))
            (loop for p in (xlk-programs)
                  collect (list* (car p) 1 (cdr p))
                  collect (list* (concatenate 'string (car p) "-stage") 0 (cdr p))
                  collect (list* (concatenate 'string (car p) "-fragment") 4 (cdr p)))
            (mapcar (lambda (p) (list* (car p) 2 (cdr p))) (xla-programs))
            (mapcar (lambda (p) (list* (car p) 3 (cdr p))) (xlf-programs))))
  (defun low-xl-words ()
    "each program's words, then a program whose second word no encoding matches, one list"
    (append (loop for p in (low-xl-programs) append (xl-program (cddr p)))
            (list 0 #xFFFFFFFFFFFFFFFF (xl-asm 'exit))
            (loop for p in (xl-io-programs) append (xl-program (third p)) append (and (fourth p) (xl-program (fourth p)))))))

(defparameter *low-xl-words* (xl-array (low-xl-words)))
(defmacro low-xl-declaim ()
  `(declaim (type (simple-array (unsigned-byte 64) (,(length (low-xl-words)))) *low-xl-words*)))
(low-xl-declaim)
(defvar *low-xl* (make-sm53xl-xl))
(declaim (type sm53xl-xl *low-xl*))
(defvar *low-xla* (make-sm53xla-xl))
(declaim (type sm53xla-xl *low-xla*))
(defvar *low-xlf* (make-sm53xlf-xl))
(declaim (type sm53xlf-xl *low-xlf*))
(defvar *low-io* (make-sm53io-xl))
(declaim (type sm53io-xl *low-io*))

(defmacro def-low-xl-report ()
  "LOW-XL-REPORT: a translator's module words are an array of the builder's size"
  `(defun low-xl-report (name n words why pc env floats relaxed fallback)
    (declare (type u32 n why pc env floats relaxed fallback)
             (type (simple-array (unsigned-byte 32) (,(isa.spirv::spv-total-words))) words))
    (let ((h #xCBF29CE484222325))
      (declare (type (unsigned-byte 64) h))
      (dotimes (i n) (setq h (wrap 64 (* (logxor h (aref words i)) #x100000001B3))))
      (host-write-string name)
      (host-write-string " words ")
      (host-write-dec n)
      (host-write-string " why ")
      (host-write-dec why)
      (host-write-string " at ")
      (host-write-dec pc)
      (host-write-string " env ")
      (host-write-dec env)
      (host-write-string " floats ")
      (host-write-dec floats)
      (host-write-string " relaxed ")
      (host-write-dec relaxed)
      (host-write-string " fallback ")
      (host-write-dec fallback)
      (host-write-string " hash ")
      (host-write-hex h 16)
      (host-newline))))
(def-low-xl-report)

(defun low-xl-run (name at n harness)
  "the program of N words from word AT of *LOW-XL-WORDS*, translated: by SM53XL in the harness
   (HARNESS 1) or as a stage (0, a vertex stage; 4, a fragment stage), by SM53XLA in the harness (2), by
   SM53XLF in the harness (3)"
  (declare (type u32 at n harness))
  (cond
    ((= harness 2)
      (let ((x *low-xla*))
        (dotimes (i n) (setf (aref (sm53xla-code x) i) (aref *low-xl-words* (+ at i))))
        (let ((m (sm53xla-translate x n 0 1)))
          (low-xl-report name m (sm53xla-words x) (sm53xla-why x) (sm53xla-fail-pc x) (sm53xla-env x)
                         (sm53xla-floats x) (sm53xla-relaxed x) (sm53xla-fallback x)))))
    ((= harness 3)
      (let ((x *low-xlf*))
        (dotimes (i n) (setf (aref (sm53xlf-code x) i) (aref *low-xl-words* (+ at i))))
        (let ((m (sm53xlf-translate x n 0 1)))
          (low-xl-report name m (sm53xlf-words x) (sm53xlf-why x) (sm53xlf-fail-pc x) (sm53xlf-env x)
                         (sm53xlf-floats x) (sm53xlf-relaxed x) (sm53xlf-fallback x)))))
    (t
      (let ((x *low-xl*))
        (dotimes (i n) (setf (aref (sm53xl-code x) i) (aref *low-xl-words* (+ at i))))
        (setf (sm53xl-stage x) (if (= harness 4) (gfx-code shade-stage fragment) (gfx-code shade-stage vertex)))
        (let ((m (sm53xl-translate x n 0 (if (= harness 1) 1 0))))
          (setf (sm53xl-stage x) (gfx-code shade-stage vertex))
          (low-xl-report name m (sm53xl-words x) (sm53xl-why x) (sm53xl-fail-pc x) (sm53xl-env x)
                         (sm53xl-floats x) (sm53xl-relaxed x) (sm53xl-fallback x)))))))

(defun low-xl-reconverge (name at n)
  "the program of N words from word AT, a stage that declares MaximallyReconvergesKHR"
  (declare (type u32 at n))
  (setf (sm53xl-reconverge *low-xl*) 1)
  (low-xl-run name at n 0)
  (setf (sm53xl-reconverge *low-xl*) 0)
  nil)

;; each id's defining instruction, for LOW-CLAMPED: 1 OpArrayLength, 2 OpULessThan against one, 3 OpSelect on one
(declaim (type (simple-array (unsigned-byte 8) (65536)) *low-def*))
(defvar *low-def* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))

(defmacro def-low-clamped ()
  "LOW-CLAMPED: a translator's module words are an array of the builder's size"
  `(defun low-clamped (words n var)
    "the OpAccessChains on the variable VAR (the storage table) in the module's N WORDS, and how many of them take
     an index that is clamped: an OpSelect whose condition compares with the buffer's OpArrayLength (spvxl.lisp's
     STORAGE-AT) -> (+ (* 65536 chains) clamped); 0 for a module whose ids pass 16 bits (its bound, word 3)"
    (declare (type (simple-array (unsigned-byte 32) (,(isa.spirv::spv-total-words))) words) (type u32 n var))
    (dotimes (i 65536) (setf (aref *low-def* i) 0))
    (let ((at 5) (chains 0) (clamped 0))
      (declare (type u32 at chains clamped))
      (when (or (< n 5) (> (aref words 3) 65536)) (return-from low-clamped 0))
      (loop
        (when (>= at n) (return))
        (let* ((w (aref words at)) (len (ash w -16)) (op (logand w #xFFFF)))
          (declare (type u32 w len op))
          (when (= len 0) (return))
          (when (< (+ at 4) n)
            ;; the ids are below the bound, so below 2^16
            (let ((id (logand (aref words (+ at 2)) #xFFFF)) (a (logand (aref words (+ at 3)) #xFFFF)))
              (declare (type u32 id a))
              (cond ((= op 68) (setf (aref *low-def* id) 1))
                    ((and (= op 176) (= (aref *low-def* (logand (aref words (+ at 4)) #xFFFF)) 1))
                     (setf (aref *low-def* id) 2))
                    ((and (= op 169) (= (aref *low-def* a) 2)) (setf (aref *low-def* id) 3))
                    ((and (= op 65) (= (aref words (+ at 3)) var) (>= len 6))
                     (setq chains (+ chains 1))
                     (when (= (aref *low-def* (logand (aref words (+ at 5)) #xFFFF)) 3)
                       (setq clamped (+ clamped 1)))))))
          (setq at (+ at len))))
      (+ (* 65536 chains) clamped))))
(def-low-clamped)

(defun low-io-run (name at na nb stage)
  "SM53IO's program of NA words from word AT of *LOW-XL-WORDS* (and a second part of NB words after it, when NB is
   not 0) as STAGE (0 vertex, 1 fragment), with XL-IO-SETUP's interface"
  (declare (type u32 at na nb stage))
  (let ((x *low-io*))
    (xl-io-setup x stage)
    (dotimes (i (+ na nb)) (setf (aref (sm53io-code x) i) (aref *low-xl-words* (+ at i))))
    (setf (sm53io-parts x) (if (= nb 0) 1 2)
          (aref (sm53io-part-entry x) 0) 0 (aref (sm53io-part-end x) 0) na
          (aref (sm53io-part-entry x) 1) na (aref (sm53io-part-end x) 1) (+ na nb))
    (let ((m (sm53io-translate-parts x 0)))
      (low-xl-report name m (sm53io-words x) (sm53io-why x) (sm53io-fail-pc x) (sm53io-env x)
                     (sm53io-floats x) (sm53io-relaxed x) (sm53io-fallback x))
      (host-write-string "  banks ")
      (host-write-hex (sm53io-bank-mask x) 16)
      ;; each load of the storage table at an index clamped to the buffer
      (let ((c (low-clamped (sm53io-words x) m (sm53io-sbuf x))))
        (declare (type u32 c))
        (host-write-string " storage loads ")
        (host-write-dec (ash c -16))
        (host-write-string " clamped ")
        (host-write-dec (logand c #xFFFF)))
      (host-write-string " units ")
      (host-write-hex (sm53io-tex-used x) 8)
      (dotimes (u 4)
        (host-write-string " ")
        (host-write-hex (aref (sm53io-tex-word x) u) 8))
      (host-newline))))

(defmacro low-xl-calls ()
  "a LOW-XL-RUN for each program, at its words"
  (let ((at 0) (calls nil))
    (dolist (p (low-xl-programs))
      (let ((n (length (xl-program (cddr p)))))
        (push `(low-xl-run ,(car p) ,at ,n ,(cadr p)) calls)
        (when (string= (car p) "ifelse-stage")
          (push `(low-xl-reconverge "ifelse-reconverge" ,at ,n) calls))
        (incf at n)))
    (push `(low-xl-run "encoding" ,at 3 1) calls)
    (incf at 3)
    (dolist (p (xl-io-programs))
      (let ((na (length (xl-program (third p)))) (nb (if (fourth p) (length (xl-program (fourth p))) 0)))
        (push `(low-io-run ,(first p) ,at ,na ,nb ,(second p)) calls)
        (incf at (+ na nb))))
    `(progn ,@(reverse calls))))

(define-entry main "main" ()
  (low-xl-calls))
