;;;; rowsjudge.lisp - the graph of a machine's picture against the processor's, on the lines that the machine kept.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; For any machine that keeps its lines with LIB:DEFINE-PICTURE-ROWS (so with DEFINE-LAYER-ROWS) and has random states
;;;; (picstates.lisp). Loaded after judge.lisp and the pixel search:
;;;;
;;;;   (define-rows-judge vdp-judge :rows sys.sms::vdp-rows :states sys.sms::sms-picture)
;;;;
;;;; (VDP-JUDGE), and the program's entry, makes *ROWS-PICTURES* of the states, and of each eight draws at random places: the draw's program as a graph, its
;;;; registers the line's row, its memories read through the line's bands and their copies, as the presenter reads them
;;;; (present/pixelpicture.lisp). What the processor makes of the same lines, tools/ci/picture-sweep.py has judged.
;;;;
;;;; A picture that changed more pages than there is room for is the processor's alone (*NAME-PARTLY*, lib/picrows.lisp), and
;;;; what its first lines saw is gone: such a state is passed over, and counted. Where the picture is narrower than its :SIZE,
;;;; the pixels past its last one are asked as that one.

(in-package :isel)

(declaim (type u32 *rows-y* *rows-draw*))
(defparameter *rows-y* 0 "the line that is judged")
(defparameter *rows-draw* 0)

(defmacro judge-gives (nodes *nodes* register node)
  "NODE into the REGISTER of the program NODES, when an instruction of it reads one: what depends on the line's number may all be in the row"
  (let ((at (position register (third (assoc nodes core::*pixel-programs*)) :test (lambda (r it) (and (core::same-name-p r (car it)) (null (cdr it)))))))
    (when at `(setf (aref ,*nodes* ,at) ,node))))

(defmacro define-rows-judge (name &key rows states (pictures *rows-pictures*))
  (let* ((r (cdr (or (assoc rows lib::*picture-rows*) (error "define-rows-judge ~S: no DEFINE-PICTURE-ROWS ~S is loaded" name rows)))) (isa (getf r :isa)) (memories (getf r :memories))
         (paged (remove-if-not (lambda (m) (getf m :page)) memories)) (np (length paged)) (stride (getf r :stride))
         (now (when (symbolp (first (getf r :now))) (first (getf r :now)))) (text (string-downcase (symbol-name name)))) ; NOW: the picture's pixels a line, when it is no constant
    (labels ((sym (fmt) (intern (string-upcase (format nil fmt name)) :isel))
             (rows-sym (fmt) (intern (string-upcase (format nil fmt rows)) (symbol-package rows)))
             (row (i) `(aref ,(getf r :rows) (+ (* *rows-y* ,stride) ,i))))
      (let ((nodes (sym "~A-nodes")) (*nodes* (sym "*~A-nodes*")) (read (sym "~A-read")) (graph (sym "~A-graph"))
            (next (sym "*~A-next*")) (over (sym "*~A-over*")) (take (sym "~A-take")))
        `(progn
           ;; address: a memory's number and 1 above bit 27, 0 for the row, which has the line's number and its last pixel's after the
           ;; values; then the word's place, four bytes each
           (defun judge-memory (addr)
             (declare (type u32 addr))
             (let ((at (ash (logand addr #x0FFFFFFF) -2)))
               (declare (type u32 at))
               (case (ash addr -28)
                 (0 (cond ((= at ,stride) *rows-y*) ,@(when now `(((= at ,(+ stride 1)) (- ,now 1)))) (t ,(row 'at))))
                 ,@(loop for m in memories for k from 1
                         collect
                         (list k
                               (if (getf m :page)
                                   `(let ((c (aref ,(getf m :table) (+ (* ,(row (position m paged)) ,(getf m :pages)) (floor at ,(getf m :page))))) (in (mod at ,(getf m :page))))
                                      (declare (type u32 c in))
                                      (if (= c 0)
                                          #xDEADBEEF   ; a page that the line did not keep
                                          (logand (ash (aref ,(getf m :pool) (+ (* (- c 1) ,(/ (getf m :page) (getf m :per))) (floor in ,(getf m :per))))
                                                       (- (* (mod in ,(getf m :per)) ,(floor 32 (getf m :per)))))
                                                  ,(1- (ash 1 (getf m :width))))))
                                   `(let ((,(getf m :var) at)) (declare (type u32 ,(getf m :var))) ,(getf m :form)))))
                 (t #xDEADBEEF))))
           (defmacro ,read (memory place)
             (let ((k (position memory ',(mapcar (lambda (m) (getf m :file)) memories) :test #'core::same-name-p)))
               (unless k (error "define-rows-judge ~S: ~S is no memory of ~S" ',name memory ',rows))
               `(judge-load (grv "add" (grv "const" :imm ,(ash (1+ k) 28)) (grv "shl" ,place (grv "const" :imm 2))))))
           (define-pixel-nodes ,nodes ,isa :read ,read)
           (defvar ,*nodes* (make-array (pixel-registers ,nodes) :element-type 'u32 :initial-element 0))
           (defun ,graph ()
             "the graph of the draw's program -> the colour's node"
             (pixel-begin)
             (dotimes (k (length ,*nodes*)) (setf (aref ,*nodes* k) (pixel-const 0)))
             (setf (aref ,*nodes* (pixel-register ,nodes ,(getf r :x))) 
                   ,(if now
                        `(let ((last (judge-load (grv "const" :imm ,(* 4 (+ stride 1)))))) (declare (type u32 last)) (grv "select" (grv "ult" (judge-x) last) (judge-x) last))
                        '(judge-x)))
             (judge-gives ,nodes ,*nodes* ,(getf r :y) (judge-load (grv "const" :imm ,(* 4 stride))))
             ,@(loop for v in (getf r :values) for i from np
                     collect `(setf (aref ,*nodes* (pixel-register ,nodes ,@(if (consp v) v (list v)))) (judge-load (grv "const" :imm ,(* 4 i)))))
             (dotimes (k ,(getf r :words)) (,nodes (aref ,(getf r :program) (+ (* *rows-draw* ,(getf r :words)) k)) ,*nodes*))
             (unless (= *pixel-why* 0) (host-write-string ,(format nil "~A: the program is no graph, " text)) (host-write-udec *pixel-why*) (host-newline))
             (aref ,*nodes* (pixel-register ,nodes ,(getf r :colour))))
           (declaim (type u32 ,next ,over))
           (defparameter ,next 0 "the state that comes")
           (defparameter ,over 0 "the states passed over")
           (defun ,take ()
             "the next state's picture, one that a graphics chip would draw"
             (loop
               (,(intern (format nil "~A-MAKE" states) (symbol-package states)) ,next) (,(rows-sym "~A-finish"))
               (setq ,next (+ ,next 1))
               (when (= ,(getf r :partly) 0) (return nil))
               (setq ,over (+ ,over 1))
               (when (> ,over ,(* 4 pictures)) (return nil))))
           (define-judge ,name :size ,(getf r :size) :states ,(* 8 pictures) :lines 3
             :state ((when (= n 0) (setq ,next 0 ,over 0))
                     (when (= (logand n 7) 0) (,take))
                     (when (= n ,(1- (* 8 pictures)))
                       (host-write-string ,(format nil "~A: ~D pictures, passed over: " text pictures)) (host-write-udec ,over) (host-newline))
                     (setq *rows-draw* (judge-below ,(getf r :draws))))
             :line ((y) (let ((a (aref ,(getf r :first) *rows-draw*)) (b (aref ,(getf r :first) (+ *rows-draw* 1)))) (declare (type u32 a b)) (setq *rows-y* (+ a (mod y (- b a))))))
             :today ((x y) (,(rows-sym "~A-pixel") ,(if now `(min x (- ,now 1)) 'x) *rows-y*))
             :graph ((,graph))
             :say ((host-write-string "  line ") (host-write-udec *rows-y*) (host-newline)))
           (define-entry main "main" ()
             (let ((bad (,name)))
               (declare (type u32 bad))
               (when (> ,over ,(* 4 pictures)) (host-write-string ,(format nil "~A: too few states have a picture that a graphics chip draws" text)) (host-newline) (setq bad 1))
               (if (= bad 0) 0 1))))))))
